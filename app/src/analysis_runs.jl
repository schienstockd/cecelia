# analysis_runs.jl — the per-RUN delete: list the analysis runs an image carries, delete one.
#
# WHY THIS EXISTS. Between "delete the label set" and "delete all analysis" there was nothing: a
# mistaken tracking run (a whole-segmentation run that should have been `/qc`), a stray HMM column or a
# clustering suffix could only go by wiping the image's analysis. This is the middle scope the
# Manage-images Delete dialog's "Runs" tab offers (docs/todo/IMAGE_DELETE_PLAN.md → Decision 14).
#
# ONE REGISTRY, ONE ROW PER RUN KIND. `RUN_KINDS` is the single list: each kind names the task funs
# that produce it, how to LIST its runs from disk (presence is the record — obs columns, sidecars,
# files; nothing is registered in ccid.json for most of these), and how to DELETE one. The
# `run-kind coverage ratchet` testset holds every registered task fun to either a kind here or a
# reasoned entry in `NOT_RUN_TASKS`, so a new run-producing task cannot ship without a delete.
#
# WHAT A DELETE TAKES. Only what that run wrote — with one exception, tracks, whose delete leaves the
# table exactly as a re-run of that source would (see the `tracks` kind). Never gating: gate and
# population definitions are user work (IMAGE_DELETE_PLAN Decision 13), and a re-run under the same
# name makes them apply again. Never `runlog.json` / `funParams` (history, Decision 8). Derived card
# caches (`analysis/*_cards`) are left: they are stamp-validated against the tables this edits.

"""
One deletable run on one image. Identity is `(kind, key, value_name)`; `value_name` is `""` for a
run that spans segmentations (a joint clustering, an HMM run) or is image-level (a neighbour graph),
in which case `value_names` lists the segmentations it touches on this image.
"""
Base.@kwdef struct AnalysisRun
    kind::String
    key::String
    value_name::String = ""
    label::String
    detail::String = ""
    value_names::Vector{String} = String[]
    invalidates::Vector{String} = String[]   # other runs this delete takes with it ("HMM movement")
end

"""
A run family. `funs` are the task fun_names that produce it (the coverage ratchet's join key);
`list(img) -> Vector{AnalysisRun}`; `delete(img, run; on_log)` removes one run's outputs.
"""
struct RunKind
    kind::String
    label::String
    funs::Vector{String}
    list::Function
    delete::Function
end

# ── shared readers ──────────────────────────────────────────────────────────────────────────────

_run_obs_cols(path::AbstractString)::Vector{String} =
    isfile(path) ? col_names(label_props(path); data_type = :obs) : String[]

_run_segs(img::CciaImage)::Vector{String} = String.(img_value_names(img))

# Group (value_name, key) hits into one run per key that spans every segmentation carrying it.
function _cross_seg_runs(kind::AbstractString, hits::Vector{Tuple{String,String}};
                         label = k -> k)::Vector{AnalysisRun}
    by_key = Dict{String,Vector{String}}()
    order  = String[]
    for (vn, k) in hits
        haskey(by_key, k) || (by_key[k] = String[]; push!(order, k))
        vn in by_key[k] || push!(by_key[k], vn)
    end
    [AnalysisRun(; kind = String(kind), key = k, label = label(k),
                   detail = join(by_key[k], ", "), value_names = by_key[k]) for k in sort(order)]
end

# `_obs_suffixes` (label_props.jl) and `_rm_if` (discard.jl) live beside what they wrap: tasks call them too.


# ── clustering-family runs (cell clusters, track clusters, regions) ────────────────────────────
# One column family on one table per kind; the run is joint across segmentations. Cell clusters and
# regions share the `X_umap.{suffix}` embedding key on the cell table, so a delete leaves the embedding
# when the OTHER family still has that suffix there.

function _clust_list(kind, img, family, table)
    hits = Tuple{String,String}[]
    for vn in _run_segs(img)
        p = table === :track ? img_track_props_path(img, vn) : img_label_props_path(img, vn)
        for s in _obs_suffixes(_run_obs_cols(p), family * ".")
            push!(hits, (vn, s))
        end
    end
    _cross_seg_runs(kind, hits)
end

# What one clustering run owns on one table: `(obs columns, obsm keys)` to drop. Pure, so the
# ownership rules are unit-tested without writing embeddings. `shared` = the OTHER family (cell
# clusters ↔ regions) has this suffix on the same cell table, so the `X_umap.{suffix}` stays.
# `owned` = a region run's columns from its record (`_region_owned_cols`); run and population names may
# both hold dots, so the record says which `spatial.comp.*` columns are this run's, not the name.
function _clust_run_keys(family, table, s, cols, shared::Bool; owned = nothing)
    drops = ["$family.$s"]
    if family == "regions"
        append!(drops, owned === nothing ?
            # a run with no record (written before records existed): fall back to the name
            [c for c in cols if startswith(c, "spatial.comp.") && endswith(c, ".$s")] :
            [c for c in cols if c in owned])
    end
    embeds = shared ? String[] : ["X_umap.$s"]
    # a track cluster run's behaviour axes: path position + diffusion embedding (never shared)
    if family == "clusters" && table === :track
        "path.$s" in cols && push!(drops, "path.$s")
        push!(embeds, "X_diffmap.$s")
    end
    drops, embeds
end

function _clust_delete!(img, run, family, table, fun; on_log = _ -> nothing)
    s = run.key
    other = family == "regions" ? "clusters" : "regions"
    for vn in run.value_names
        p = table === :track ? img_track_props_path(img, vn) : img_label_props_path(img, vn)
        isfile(p) || continue
        cols   = _run_obs_cols(p)
        shared = "$other.$s" in cols
        owned  = family == "regions" ? _region_owned_cols(p, s) : nothing
        drops, embeds = _clust_run_keys(family, table, s, cols, shared; owned = owned)
        on_log("[INFO] $(run.label): dropping $(join(drops, ", ")) from $(basename(p))")
        label_props(p) |> drop_obs(drops) |> drop_obsm(embeds) |> save!
        # the legacy family-less sidecar key matches every family — only take it when nothing else uses it
        drop_props_sidecar_keys!(_clustfeatures_path(p), _clustfeatures_raw(p),
                            shared ? [_clustfeatures_key(s, family)] : [_clustfeatures_key(s, family), s])
        _rm_if(qc_path(img, fun, "$vn.$s"); on_log)
        # QC banked before it was keyed per run sits under the bare `vn` (write_cluster_qc!), written by
        # whichever run finished last — it may describe a surviving run, so it goes only with the last one
        any(c -> startswith(c, family * "."), _run_obs_cols(p)) || _rm_if(qc_path(img, fun, vn); on_log)
    end
end

# ── tracks: one run per (segmentation, track_source) ───────────────────────────────────────────

function _track_source_label(src::AbstractString, m)
    src == WHOLE_SEG_TRACK_SOURCE && return " (all cells)"
    isempty(src) && return " (unattributed)"
    p = m === nothing ? nothing : pop_path_by_uid(m, src)
    p === nothing ? " (deleted population)" : p
end

function _tracks_list(img)
    out = AnalysisRun[]
    for vn in _run_segs(img)
        "track_id" in _run_obs_cols(img_label_props_path(img, vn)) || continue
        cells = label_track_sources(img, vn)
        isempty(cells) && continue
        n = Dict{String,Int}()
        for src in values(cells)
            k = something(src, "")
            n[k] = get(n, k, 0) + 1
        end
        m = try; load_pop_tree(img; value_name = vn, pop_type = "flow"); catch; nothing; end
        for k in sort(collect(keys(n)))
            push!(out, AnalysisRun(; kind = "tracks", key = k, value_name = vn,
                                     label = vn * _track_source_label(k, m),
                                     detail = "$(n[k]) tracked cells", value_names = [vn]))
        end
    end
    out
end

# The params `vn`'s track measures were last computed with, from either the standalone step or the
# composite, whichever ran last for `vn`. Never the flat last-run blob: that may be another
# segmentation's run, and rebuilding B with T's `dims` measures B differently from how it was measured.
#
# Answers `nothing` when the record is unknowable: no done run for `vn` in the log, but a failed,
# cancelled or still-running one. `funParamsByName` is written at dispatch whatever the outcome, so
# it then holds that run's params, not those of the run that produced the output. An empty Dict means
# no record at all (output older than the log and the by-name record): the task's defaults apply.
#
# A by-name record with no non-legacy log entry for `vn` is ALSO `nothing`, never trusted: the run log
# recorded params before `funParamsByName` existed, so every by-name record was logged with them, and
# one the log cannot vouch for means the log lost it (a corrupt `runlog.json` reads as empty; a
# ccid.json copied without its runlog). The record may then be a failed run's, so the caller falls
# back to the measures QC, which is written only once that run's output is.
const _TRACK_MEASURE_FUNS = ("tracking.bayesian_track_measures", "tracking.track_measures")
function _last_track_measures_params(ccid_dir::AbstractString, vn::AbstractString)::Union{Dict{String,Any},Nothing}
    unfinished = false
    for e in Iterators.reverse(read_run_log_history(ccid_dir))   # newest first, archive included
        r = run_log_row(e)
        r.fn in _TRACK_MEASURE_FUNS && task_params_name(r.fn, r.params) == vn || continue
        r.status == "done" || (unfinished = true; continue)
        r.legacy || return r.params
    end
    unfinished && return nothing
    # a by-name record the log has no entry for: unverifiable (see above), never the flat blob either
    any(f -> !isnothing(read_module_fun_params_by_name(String(ccid_dir), f, vn)), _TRACK_MEASURE_FUNS) &&
        return nothing
    Dict{String,Any}()
end

# The params to rebuild `vn`'s track measures with — its `dims` and tracklet `windowMinutes`: the run
# record's, else what the existing measures were computed with, as banked by the measures run's QC
# (`motionDims`; `windowMinutes`, absent when off) — written only once that run's output is — else
# `nothing` (unknown).
function _track_measures_rebuild_params(img, vn::AbstractString)::Union{Dict{String,Any},Nothing}
    p = Dict{String,Any}("valueName" => vn, "forceRecompute" => true)
    last = _last_track_measures_params(img._dir, vn)
    if last !== nothing
        p["dims"] = string(get(last, "dims", "auto"))
        haskey(last, "windowMinutes") && (p["windowMinutes"] = last["windowMinutes"])
        return p
    end
    qc = read_qc(img, "tracking.track_measures", vn)
    m  = qc === nothing ? Dict() : get(qc, :metrics, Dict())
    d  = get(m, :motionDims, nothing)
    d in (2, 3) || return nothing
    p["dims"] = "$(d)D"
    p["windowMinutes"] = something(get(m, :windowMinutes, nothing), 0)
    p
end

# Deleting a track set IS a re-run of its source with no tracks: the tracker's own lineage merge
# deletes the rows, compacts the surviving ids and invalidates every track-derived `live.*` column
# (speed/angle, HMM states, live contacts). Then the per-track table is rebuilt for what survives —
# the second half of the `bayesian_track_measures` composite — or removed with its sidecar when
# nothing does. Same end state a re-run leaves, so a delete has no rules of its own to drift.
# The rebuild's params are resolved and validated BEFORE anything is deleted, so an unknowable or
# invalid one refuses cleanly instead of leaving the track table stale.
function _tracks_delete!(img, run; on_log = _ -> nothing)
    vn = run.value_name
    props = img_label_props_path(img, vn)
    survivors = any(s -> something(s, "") != run.key, values(label_track_sources(img, vn)))
    rebuild = nothing
    if survivors
        rebuild = _track_measures_rebuild_params(img, vn)
        rebuild === nothing && error("can't tell which settings $vn's track measures were computed with: " *
                                     "its last track-measures run did not finish. Re-run track measures for $vn, then delete")
        rebuild = resolve_run_params(TrackMeasures(), rebuild, img)
        validate_params(TrackMeasures(), rebuild)
    end
    ok = run_py("tasks/tracking/delete_track_source_run.py",
                (; propsPath = props, trackSource = run.key), task_run_dir(img._dir); on_log = on_log)
    ok || error("deleting track set '$(run.label)' failed — see the log")
    prune_stale_hmmfit!(props; on_log)   # the HMM state columns went with the track-derived `live.*`
    prune_stale_hmm_qc!(img, vn; on_log) # … and so did those runs: their QC goes too
    _tracks_qc_after_delete!(img, vn, props, run.key; on_log)
    if isempty(label_track_sources(img, vn))
        _rm_if(img_track_props_path(img, vn); on_log)
        _rm_if(_clustfeatures_path(img_track_props_path(img, vn)); on_log)
        return
    end
    rebuild === nothing && error("track set deleted, but $vn still has tracks from other sources — re-run track measures")
    # logged as its own track-measures run: the record then says when the track table was last written,
    # and with what, like every other writer of it
    res = run_task_logged!(TrackMeasures(), img, "tracking.track_measures", vn, rebuild;
                           id_prefix = "tracks-delete-rebuild", on_log)
    res === nothing && error("track set deleted, but rebuilding track measures for $vn failed — re-run track measures")
end

# The segmentation's tracking QC after one track set goes. Its cohort `metrics` count the whole table
# (`_tracking_qc!`), so they are recounted for what survives, or the record goes with the last track.
# When the deleted set was one of the sources the record's `run` describes, that run is recomputed for
# its remaining sources; with none left, its counts and finding go. Advisory: never fails the delete.
function _tracks_qc_after_delete!(img, vn, props, removed::AbstractString; on_log = _ -> nothing)
    fun = "tracking.bayesian_tracking"
    doc = read_qc(img, fun, vn)
    doc === nothing && return
    isempty(label_track_sources(img, vn)) && return _rm_if(qc_path(img, fun, vn); on_log)
    run  = get(doc, :run, nothing)
    srcs = run === nothing ? String[] : String.(collect(get(run, :trackSources, String[])))
    keep = filter(!=(removed), srcs)
    if removed in srcs && !isempty(keep)
        m = try; load_pop_tree(img; value_name = vn, pop_type = "flow"); catch; nothing; end
        names = Dict(s => something(m === nothing ? nothing : pop_path_by_uid(m, s), s) for s in keep)
        return _tracking_qc!(img, vn, props, keep; names, on_log)
    end
    try
        tids = (label_props(props) |> select_cols(["track_id"]) |> as_df).track_id
        removed in srcs ? write_qc(img, fun, vn, Any[]; metrics = track_qc_counts(tids)) :
            write_qc(img, fun, vn, collect(get(doc, :findings, Any[])); metrics = track_qc_counts(tids),
                     (run === nothing ? (;) : (; run))...)
    catch e
        on_log("[QC] could not recount tracking QC: $e")
    end
end

# ── HMM: one run per colName, across segmentations ─────────────────────────────────────────────

const _HMM_STATE_PREFIX = "live.cell.hmm.state."   # also read by plot_data.jl, hmm_fit_curve.jl, ai/behaviour_clusters.jl
const _HMM_TRANS_PREFIX = "live.cell.hmm.transitions."

function _hmm_list(img)
    hits = Tuple{String,String}[]
    for vn in _run_segs(img)
        cols = _run_obs_cols(img_label_props_path(img, vn))
        for c in unique([_obs_suffixes(cols, _HMM_STATE_PREFIX); _obs_suffixes(cols, _HMM_TRANS_PREFIX)])
            push!(hits, (vn, c))
        end
    end
    _cross_seg_runs("hmm", hits)
end

# `prune_stale_hmmfit!` lives beside `hmm_fit_path` (tasks/behaviour/hmm_fit_records.jl).

function _hmm_delete!(img, run; on_log = _ -> nothing)
    for vn in run.value_names
        p = img_label_props_path(img, vn)
        isfile(p) || continue
        on_log("[INFO] HMM $(run.key): dropping state + transition columns from $(basename(p))")
        label_props(p) |> drop_obs([_HMM_STATE_PREFIX * run.key, _HMM_TRANS_PREFIX * run.key]) |> save!
        sidecar = hmm_fit_path(p)
        drop_props_sidecar_keys!(sidecar, read_props_sidecar(sidecar), [run.key])
    end
    # per-run QC (`{vn}.{colName}`, hmm_states.jl / hmm_transitions.jl) — checked separately: the
    # table can be gone
    for vn in run.value_names, fun in _HMM_QC_FUNS
        _rm_if(qc_path(img, fun, "$vn.$(run.key)"); on_log)
    end
    # QC banked before it was keyed per run sits under the bare `vn`, written by whichever HMM run
    # finished last. It may describe a surviving run, so it goes only with the last HMM run on `vn`.
    for vn in run.value_names
        prune_stale_hmm_qc!(img, vn; on_log)
    end
end

# ── spatial: neighbour graphs + stats (image-level files), contacts + aggregates (obs) ─────────

_file_runs(kind, suffixes) =
    [AnalysisRun(; kind = kind, key = s, label = s) for s in suffixes]

function _graph_delete!(img, run; on_log = _ -> nothing)
    _rm_if(img_spatial_graph_path(img, run.key); on_log)
    _rm_if(qc_path(img, "spatialAnalysis.cellNeighbours", run.key); on_log)
end

function _stats_delete!(img, run; on_log = _ -> nothing)
    _rm_if(img_stats_path(img, run.key); on_log)
    _rm_if(qc_path(img, "spatialAnalysis.neighbourStats", run.key); on_log)
end

function _patterns_delete!(img, run; on_log = _ -> nothing)
    _rm_if(img_pattern_path(img, run.key); on_log)
    _rm_if(qc_path(img, "spatialAnalysis.spatialPattern", run.key); on_log)
end

# The ROI set only. Its reviews (`roiReviews/`) are user work, like gates (`ANALYSIS_KEEP`), and a
# re-run under the same name re-attaches them by ROI id (ROI_TRIAGE_PLAN Decisions 5–6).
function _proximity_delete!(img, run; on_log = _ -> nothing)
    _rm_if(img_proximity_path(img, run.key); on_log)
    _rm_if(qc_path(img, "spatialAnalysis.proximityProfile", run.key); on_log)
end

# A region-edge run: its boundary and shape files + QC, and its columns in whichever cell table carries them.
function _region_edge_delete!(img, run; on_log = _ -> nothing)
    _rm_if(img_region_edge_path(img, run.key); on_log)
    _rm_if(img_region_edge_mask_path(img, run.key); on_log)
    _rm_if(qc_path(img, "spatialAnalysis.regionEdge", run.key); on_log)
    for vn in _run_segs(img)
        p = img_label_props_path(img, vn)
        cols = region_edge_stale_cols(_run_obs_cols(p), run.key)
        isempty(cols) && continue
        label_props(p) |> drop_obs(cols) |> save!
        on_log("[INFO] region edge $(run.key): dropped $(join(cols, ", ")) from $(basename(p))")
    end
end

function _rois_delete!(img, run; on_log = _ -> nothing)
    _rm_if(img_rois_path(img, run.key); on_log)
    _rm_if(qc_path(img, "spatialAnalysis.roiDiscovery", run.key); on_log)
end

# `{pt}.cell.contact#{target}` (+ min_distance / contact_id, and the mesh route's optional
# contained_by / contains_n) — one run per (segmentation, pt, target). Points and mesh contacts share
# the columns, so one run covers both tasks.
const _CONTACT_RE = contact_col_regex("contact")
_contact_cols(pt, t) = vcat(["$pt.cell.$(k)#$t" for k in ("contact", "min_distance", "contact_id", CONTAINMENT_COLS...)],
                            approach_cell_col(pt, t))   # derived by trackMeasures — goes with its source

function _contacts_list(img)
    out = AnalysisRun[]
    for vn in _run_segs(img), c in _run_obs_cols(img_label_props_path(img, vn))
        mt = match(_CONTACT_RE, c)
        mt === nothing && continue
        pt, t = String(mt.captures[1]), String(mt.captures[2])
        push!(out, AnalysisRun(; kind = "contacts", key = "$pt#$t", value_name = vn,
                                 label = "$vn → $t", detail = pt, value_names = [vn]))
    end
    out
end

function _contacts_delete!(img, run; on_log = _ -> nothing)
    pt, t = split(run.key, "#"; limit = 2)
    label_props(img_label_props_path(img, run.value_name)) |> drop_obs(_contact_cols(pt, t)) |> save!
    tp = img_track_props_path(img, run.value_name)
    approach_track_col(pt, t) in _run_obs_cols(tp) &&
        (label_props(tp) |> drop_obs([approach_track_col(pt, t)]) |> save!)
    on_log("[INFO] contacts $(run.label): dropped")
end

# Lens score columns — one run per name (`clustRegions.lensQuery` → `spatial.lens.<name>`, `lens_score_col`),
# joint across the segmentations that carry it. A filter population on the column stays (gating is never
# deleted; it applies again on a re-run under the same name).
# A lens whose region run was re-run since (`lens_score_stale`) lists as stale — its scores stay.
function _lens_scores_list(img)
    hits = [(vn, n) for vn in _run_segs(img) for n in _obs_suffixes(_run_obs_cols(img_label_props_path(img, vn)), LENS_SCORE_PREFIX)]
    stale = Set(n for (vn, n) in hits if lens_score_stale(img_label_props_path(img, vn), n) !== nothing)
    _cross_seg_runs("lensScores", hits; label = k -> k in stale ? "$k (stale — re-run Find similar)" : k)
end

function _lens_scores_delete!(img, run; on_log = _ -> nothing)
    col = LENS_SCORE_PREFIX * run.key
    for vn in run.value_names
        p = img_label_props_path(img, vn)
        drop_lens_record!(p, run.key)
        col in _run_obs_cols(p) || continue
        label_props(p) |> drop_obs([col]) |> save!
        on_log("[INFO] lens score $(run.key): dropped $col from $(basename(p))")
    end
    # lensQuery banks its QC under the bare `vn`, written by whichever lens finished last — so it may
    # describe a surviving lens, and goes only with the last lens score column on `vn`
    for vn in run.value_names
        any(c -> startswith(c, LENS_SCORE_PREFIX), _run_obs_cols(img_label_props_path(img, vn))) && continue
        _rm_if(qc_path(img, "clustRegions.lensQuery", vn); on_log)
    end
end

"""
    drop_lens_scores!(img, key, value_name; on_log) -> nothing

Drop one lens's score column (`spatial.lens.<key>`) from ONE segmentation — a lens figure's delete: its
query scored that segmentation only, so another segmentation's lens of the same name keeps its scores.
"""
drop_lens_scores!(img, key::AbstractString, value_name::AbstractString; on_log::Function = _ -> nothing) =
    (_lens_scores_delete!(img, (; key = String(key), value_names = [String(value_name)]); on_log); nothing)

# Aggregate runs — one per (segmentation, pt, name): `{pt}.cell.is.aggregate#{name}` and the rest of
# the run's family (`aggregate_run_cols`). A column without `#{name}` predates named runs and lists as
# the unnamed run. Its auto-created filter pops stay (gating is never deleted — they apply again on a
# re-run under the same name). Both aggregate routes write the same family, so one kind covers both.
const _AGGREGATE_RE = r"^([^.]+)\.cell\.is\.aggregate(?:#(.+))?$"
const _AGGREGATE_QC_FUNS = ("spatialAnalysis.detectAggregates", "spatialAnalysis.aggregatesMeshes")

function _aggregates_list(img)
    out = AnalysisRun[]
    for vn in _run_segs(img), c in _run_obs_cols(img_label_props_path(img, vn))
        mt = match(_AGGREGATE_RE, c)
        mt === nothing && continue
        pt, name = String(mt.captures[1]), String(something(mt.captures[2], ""))
        push!(out, AnalysisRun(; kind = "aggregates", key = isempty(name) ? pt : "$pt#$name", value_name = vn,
                                 label = isempty(name) ? vn : "$vn → $name", detail = pt, value_names = [vn]))
    end
    out
end

function _aggregates_delete!(img, run; on_log = _ -> nothing)
    pt, name = occursin("#", run.key) ? split(run.key, "#"; limit = 2) : (run.key, "")
    p = img_label_props_path(img, run.value_name)
    label_props(p) |> drop_obs(aggregate_run_cols(pt, name)) |> save!
    for fun in _AGGREGATE_QC_FUNS
        isempty(name) || _rm_if(qc_path(img, fun, aggregate_qc_key(run.value_name, name)); on_log)
    end
    # QC banked before runs had names sits under the bare `vn`, written by whichever unnamed run (one
    # per pt) finished last — so it goes with the last unnamed run on `vn`. Named runs never wrote it.
    any(c -> (m = match(_AGGREGATE_RE, c); m !== nothing && m.captures[2] === nothing), _run_obs_cols(p)) && return
    for fun in _AGGREGATE_QC_FUNS
        _rm_if(qc_path(img, fun, run.value_name); on_log)
    end
end

# ── motifs: singleton per segmentation ─────────────────────────────────────────────────────────

const _MOTIF_CELL_COLS = [MOTIF_CLASS_COL, MOTIF_DISTANCE_COL, MOTIF_INSTANCE_ID_COL]

_motifs_list(img) =
    [AnalysisRun(; kind = "motifs", key = vn, value_name = vn, label = vn, value_names = [vn])
     for vn in _run_segs(img) if MOTIF_CLASS_COL in _run_obs_cols(img_label_props_path(img, vn))]

function _motifs_delete!(img, run; on_log = _ -> nothing)
    vn = run.value_name
    p  = img_label_props_path(img, vn)
    label_props(p) |> drop_obs(_MOTIF_CELL_COLS) |> save!
    tp = img_track_props_path(img, vn)
    MOTIF_SEQUENCE_COL in _run_obs_cols(tp) && (label_props(tp) |> drop_obs([MOTIF_SEQUENCE_COL]) |> save!)
    sidecar = _motiffeatures_path(p)
    drop_props_sidecar_keys!(sidecar, read_props_sidecar(sidecar), [vn])
    _rm_if(qc_path(img, "behaviour.motif_discovery", vn); on_log)
end

# ── branching: one run per output value_name (independent of its input segmentation) ───────────

_branching_list(img) =
    [AnalysisRun(; kind = "branching", key = b, value_name = b, label = b, value_names = [b])
     for b in img_branch_value_names(img)]

function _branching_delete!(img, run; on_log = _ -> nothing)
    b = run.key
    entry = get(img.branch_labels, b, nothing)
    if entry !== nothing
        for leaf in version_leaves(entry), fn in (leaf isa AbstractVector ? leaf : [string(leaf)])
            _rm_if(joinpath(img_branch_labels_dir(img), string(fn)); on_log)
        end
    end
    _rm_if(joinpath(img_label_props_dir(img), b * BRANCH_PROPS_SUFFIX * ".h5ad"); on_log)
    _rm_if(qc_path(img, "segment.branching", b); on_log)
    commit_state!(img) do raw
        entries = get(raw, "branch_labels", Dict{String,Any}())
        raw["branch_labels"] = Dict{String,Any}(String(k) => v for (k, v) in entries if string(k) != b)
    end
end

# ── the registry ────────────────────────────────────────────────────────────────────────────────

"""
Every run family, in the order the Delete dialog lists them. Add a kind here when a task starts
producing a new kind of named output; the coverage ratchet fails until its fun is listed here or
in `NOT_RUN_TASKS`.
"""
const RUN_KINDS = RunKind[
    RunKind("tracks", "Tracks",
            ["tracking.bayesian_tracking", "tracking.bayesian_track_measures", "tracking.track_measures"],
            _tracks_list, _tracks_delete!),
    RunKind("hmm", "HMM",
            ["behaviour.hmm", "behaviour.hmm_states", "behaviour.hmm_transitions"],
            _hmm_list, _hmm_delete!),
    RunKind("motifs", "Motifs", ["behaviour.motif_discovery"], _motifs_list, _motifs_delete!),
    RunKind("clusters", "Cell clusters", ["clustPops.cluster"],
            img -> _clust_list("clusters", img, "clusters", :cell),
            (img, run; on_log = _ -> nothing) -> _clust_delete!(img, run, "clusters", :cell, "clustPops.cluster"; on_log)),
    RunKind("trackClusters", "Track clusters", ["clustTracks.cluster"],
            img -> _clust_list("trackClusters", img, "clusters", :track),
            (img, run; on_log = _ -> nothing) -> _clust_delete!(img, run, "clusters", :track, "clustTracks.cluster"; on_log)),
    RunKind("regions", "Regions", ["clustRegions.cluster"],
            img -> _clust_list("regions", img, "regions", :cell),
            (img, run; on_log = _ -> nothing) -> _clust_delete!(img, run, "regions", :cell, "clustRegions.cluster"; on_log)),
    RunKind("graphs", "Neighbour graphs", ["spatialAnalysis.cellNeighbours"],
            img -> _file_runs("graphs", img_spatial_graph_suffixes(img)), _graph_delete!),
    RunKind("stats", "Neighbour stats", ["spatialAnalysis.neighbourStats"],
            img -> _file_runs("stats", img_stats_suffixes(img)), _stats_delete!),
    RunKind("patterns", "Spatial patterns", ["spatialAnalysis.spatialPattern"],
            img -> _file_runs("patterns", img_pattern_suffixes(img)), _patterns_delete!),
    RunKind("proximity", "Proximity profiles", ["spatialAnalysis.proximityProfile"],
            img -> _file_runs("proximity", img_proximity_suffixes(img)), _proximity_delete!),
    RunKind("regionEdges", "Region edges", ["spatialAnalysis.regionEdge"],
            img -> _file_runs("regionEdges", img_region_edge_suffixes(img)), _region_edge_delete!),
    RunKind("rois", "ROI sets", ["spatialAnalysis.roiDiscovery"],
            img -> _file_runs("rois", img_rois_suffixes(img)), _rois_delete!),
    RunKind("contacts", "Contacts", ["spatialAnalysis.cellContacts", "spatialAnalysis.contactsMeshes"],
            _contacts_list, _contacts_delete!),
    RunKind("aggregates", "Aggregates", ["spatialAnalysis.detectAggregates", "spatialAnalysis.aggregatesMeshes"],
            _aggregates_list, _aggregates_delete!),
    RunKind("branching", "Branching", ["segment.branching"], _branching_list, _branching_delete!),
    RunKind("lensScores", "Lens scores", ["clustRegions.lensQuery"], _lens_scores_list, _lens_scores_delete!),
]

"""
Registered task funs that produce NO deletable run, each with why. The other half of the coverage
ratchet: a fun must be here or in a `RUN_KINDS` entry.
"""
const NOT_RUN_TASKS = Dict{String,String}(
    # new image versions → the dialog's Versions scope
    "cleanupImages.afCorrect" => "image version", "cleanupImages.denoise" => "image version",
    "cleanupImages.driftCorrect" => "image version", "cleanupImages.flowRegister" => "image version",
    "cleanupImages.smooth" => "image version", "cleanupImages.stackAlign" => "image version",
    "editImages.bin" => "image version", "editImages.cropImage" => "new image",
    "editImages.splitTissues" => "new image",
    "editImages.copyImage" => "new image", "editImages.dtype" => "image version",
    "editImages.flip" => "image version", "editImages.register" => "image version",
    "editImages.resampleZ" => "image version", "editImages.tProject" => "image version",
    "editImages.zProject" => "image version",
    "importImages.omezarr" => "image import", "importImages.migrateLegacy" => "image import",
    "importImages.immunemap" => "image import", "importImages.immunemapFetch" => "image import",
    "importImages.remove" => "deletes, produces nothing",
    "importImages.measureSignal" => "image metadata (the import probe), not a run",
    "gate.manual_gate" => "copies gates — user work, never a run's to delete",
    "exportImages.ome_tiff" => "writes outside the project",
    # new label sets → the dialog's Label sets scope
    "segment.cellpose" => "label set", "segment.cellposeMeasure" => "label set",
    "segment.coastal" => "label set", "segment.coastalMeasure" => "label set",
    "segment.ridges" => "label set", "segment.ridgesMeasure" => "label set",
    "segment.measureLabels" => "the label set's base table",
    "segment.afCells" => "af_ columns in the label set's base table; a re-run replaces them",
    "segment.importLabels" => "label set", "segment.importLabelsMeasure" => "label set",
    # in-place corrections — edits, not outputs; undone in the correction cockpit
    "segment.correct" => "in-place label correction", "segment.correct_measures" => "in-place label correction",
    "segment.correct_carryover_snapshot" => "transient correction scratch",
    "segment.correct_carryover_restore" => "transient correction scratch",
    "segment.staleness_report" => "advisory report", "tracking.staleness_report" => "advisory report",
    "tracking.correct" => "in-place track correction", "tracking.correct_measures" => "in-place track correction",
    # models live in the machine-local model vault, not the project
    "opticalFlow.train" => "vault model", "opticalFlow.trainSupportDenoise" => "vault model",
    "testTasks.image_task" => "test task", "testTasks.set_task" => "test task",
    "testTasks.incremental_plot_task" => "test task",
)

_run_kind(kind::AbstractString) =
    something(findfirst(k -> k.kind == kind, RUN_KINDS), 0) |> i -> i == 0 ? nothing : RUN_KINDS[i]

"""
    list_analysis_runs(img) -> Vector{AnalysisRun}

Every deletable run on one image, in `RUN_KINDS` order. A kind whose reader fails (a truncated table)
is skipped with a warning rather than hiding every other kind.
"""
function list_analysis_runs(img::CciaImage)::Vector{AnalysisRun}
    out = AnalysisRun[]
    for k in RUN_KINDS
        try
            append!(out, k.list(img))
        catch e
            @warn "listing $(k.kind) runs failed" image = img.uid exception = (e, catch_backtrace())
        end
    end
    [r.kind == "tracks" ? _with_track_dependents(r, out) : r for r in out]
end

# What a track-set delete takes on its segmentation besides the tracks — the runs built on track
# ids or on the `live.cell.*` measures its lineage merge invalidates (see `_tracks_delete!`). Named
# so the dialog can say so before the confirm: on a joint run it means re-running that run.
function _with_track_dependents(r::AnalysisRun, all_runs::Vector{AnalysisRun})::AnalysisRun
    vn = r.value_name
    deps = String[]
    for o in all_runs
        hit = o.kind in ("hmm", "trackClusters") ? vn in o.value_names :
              o.kind in ("contacts", "aggregates") ? (o.value_name == vn && o.detail == "live") : false
        hit && push!(deps, "$(_run_kind(o.kind).label) $(o.label)")
    end
    AnalysisRun(; kind = r.kind, key = r.key, value_name = r.value_name, label = r.label,
                  detail = r.detail, value_names = r.value_names, invalidates = deps)
end

"""
    delete_analysis_run!(img, kind, key, value_name = ""; on_log) -> Bool

Delete one run if THIS image carries it (`false` when it doesn't — a multi-image selection applies
a run where present and skips the rest, IMAGE_DELETE_PLAN Decision 6). Resolved from the image's own
listing, so a cross-segmentation run takes exactly the segmentations it spans here.
"""
function delete_analysis_run!(img::CciaImage, kind::AbstractString, key::AbstractString,
                              value_name::AbstractString = ""; on_log::Function = _ -> nothing)::Bool
    k = _run_kind(kind)
    k === nothing && throw(ArgumentError("unknown run kind: $kind"))
    runs = k.list(img)
    i = findfirst(r -> r.key == key && r.value_name == value_name, runs)
    i === nothing && return false
    k.delete(img, runs[i]; on_log = on_log)
    true
end
