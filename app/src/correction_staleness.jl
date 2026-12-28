# correction_staleness.jl — enumerate downstream artefacts made stale by a label/track correction
# (docs/todo/CORRECTION_PLAN.md, P3 / Decision 5), and — at the bottom — outputs made stale by an
# upstream re-run, read from the run log's `inputs` / `replaces` (`stale_outputs_for`).
#
# WHY THIS EXISTS. A correction rewrites labels or tracks; several SEPARATE artefacts derived from
# that row set are then silently stale — the per-track table, cluster runs, gating populations, the
# spatial neighbour graph. Old R shipped them without a peep. Decision 5: "This is the one place
# where Feijoa must beat old R rather than match it." Report, don't auto-delete.
#
# WHAT IT IS. A pure enumerator: given (image, value_name, changed), list what NOW sits on disk that
# was derived from the pre-correction row set. Presence is the signal — we don't attempt to reason
# about which specific rows are affected (a label.merge changes cluster assignments for the merged
# cell; a label.remove drops it entirely from cluster runs; a track.join stitches lineage across two
# clusterings) because "beat old R" is met by *any* surfacing. The task shells around this helper
# bank the finding through `write_qc` (advisory) and mirror the list into a sidecar for the cockpit.
#
# VOCABULARY. Uses the ANALYSIS_KEEP list from `storage.jl:144` as its reverse contract — every dir
# that is NOT in KEEP is derived output, and this helper enumerates the specific classes of it. If a
# new derived class ships, add it here alongside its detection.

using JSON3

const _STALE_KIND_TRACKS         = "tracks_h5ad"
const _STALE_KIND_CLUSTERS       = "cluster_runs"
const _STALE_KIND_GATING         = "gating_pops"
const _STALE_KIND_SPATIAL_GRAPH  = "spatial_graph"
const _STALE_KIND_CELL_CARDS     = "cell_cards"
const _STALE_KIND_ROI_SETS       = "roi_sets"

"""
    stale_artefacts_for(img, value_name; changed, rebuilt = String[]) -> Vector{Dict{String,Any}}

Enumerate downstream artefacts that were derived from the pre-correction row set for `value_name`.
`changed` is `:labels` (a `segment.correct` run) or `:tracks` (a `tracking.correct` run).

Each element carries `kind` (a stable slug — one of `_STALE_KIND_*`), a repo-relative `path` (for
the cockpit's inline list), and `detail` with a count when the class supports one. The list is
ordered coarsest → finest so the QC finding's `detail.kinds` reads naturally.

`:labels` triggers every class (a label edit invalidates trackings on those labels, cluster runs on
those labels, gating pops keyed on labels, and the spatial neighbour graph over labels). `:tracks`
is narrower: the per-cell tables, per-label gates and the spatial graph are unchanged; only track-
derived artefacts (`{vn}__tracks.h5ad`, trackclust runs, `__tracks` gating pops) are stale.

Detection is disk-presence — if the file exists, it's on the list, unless the run that asks wrote it anew
itself: `rebuilt` names those kinds. See the file-level comment for
why we deliberately don't try to reason about per-row impact.
"""
function stale_artefacts_for(img::CciaImage, value_name::AbstractString;
                             changed::Symbol, rebuilt::Vector{String} = String[])::Vector{Dict{String,Any}}
    changed in (:labels, :tracks) ||
        throw(ArgumentError("stale_artefacts_for: `changed` must be :labels or :tracks, got $changed"))
    vn = String(value_name)
    out = Dict{String,Any}[]

    tracks_path = img_track_props_path(img, vn)
    if isfile(tracks_path) && !(_STALE_KIND_TRACKS in rebuilt)
        push!(out, _stale_entry(_STALE_KIND_TRACKS, tracks_path, img._dir;
                                summary = "per-track table ($(vn)__tracks.h5ad)"))
    end

    # Cluster runs live inside the CELL table (obs cols starting `clusters.` — see
    # `image.jl:161` img_cluster_suffixes). A track-only correction leaves per-cell clustering alone,
    # so this class only fires on :labels — the trackclust analogue on the tracks h5ad is folded into
    # the tracks entry above (dropping that file makes trackclust runs unreachable).
    if changed === :labels
        cluster_sfxs = try
            img_cluster_suffixes(img, vn; family = "clusters")
        catch
            String[]
        end
        if !isempty(cluster_sfxs)
            push!(out, _stale_entry(_STALE_KIND_CLUSTERS, img_label_props_path(img, vn), img._dir;
                                    summary = "$(length(cluster_sfxs)) cluster run(s) on $(vn)",
                                    detail  = Dict{String,Any}("suffixes" => cluster_sfxs,
                                                               "count"    => length(cluster_sfxs))))
        end
    end

    # Gating: flow pops (`gating/{vn}.json`) are label-keyed → stale on :labels; track pops
    # (`gating/{vn}__tracks.json`) are track_id-keyed → stale on :tracks. Filter pops (clusters,
    # regions, branches) re-derive from their column on read, so only the gate-drawn types go stale.
    for pop_type in GATING_POP_TYPES
        (is_track_grained(pop_type) ? changed === :tracks : changed === :labels) || continue
        gpath = gating_path(img._dir, vn; pop_type = pop_type)
        isfile(gpath) || continue
        n_pops = _gating_pop_count(gpath)
        n_pops == 0 && continue                       # a file without a gate in it
        push!(out, _stale_entry(_STALE_KIND_GATING, gpath, img._dir;
                                summary = "$(n_pops) $(pop_type) gating population(s) on $(vn)",
                                detail  = Dict{String,Any}("pop_type" => pop_type,
                                                           "count"    => n_pops)))
    end

    # Cell-cards sidecars (`analysis/cell_cards/{vn}__{suffix}.json`) depend on trackclust cluster
    # membership + the medoid track's centroid — either a `:labels` change (cluster runs may rerun)
    # or a `:tracks` change (medoid track ids may shift, per-track centroids move) invalidates them.
    # See docs/todo/CELL_CARDS_PLAN.md Decision 8. Report presence; the route rebuilds on next call.
    cc_dir = joinpath(img._dir, "analysis", "cell_cards")
    if isdir(cc_dir)
        # Any sidecar named `{vn}__*.json` under this image is derived from this value_name's cluster
        # runs. Match on the vn-prefix so a cell-cards sidecar for a sibling value_name isn't listed.
        prefix = "$(vn)__"
        for f in readdir(cc_dir; join = true)
            (endswith(f, ".json") && startswith(basename(f), prefix)) || continue
            push!(out, _stale_entry(_STALE_KIND_CELL_CARDS, f, img._dir;
                                    summary = "cell-cards ($(basename(f)))"))
        end
    end

    # ROI sets (`rois/{suffix}.json`, ROI_TRIAGE_PLAN) score ONE segmentation's objects — the set
    # records it as `valueName` — so a `:labels` change to that segmentation leaves its boxes and object
    # tables describing labels that may no longer exist. The REVIEWS are user work and are not listed:
    # a re-run keeps those whose ROI id recurs and reports the rest as orphaned.
    if changed === :labels
        for suffix in roi_suffixes_on(img, vn)
            push!(out, _stale_entry(_STALE_KIND_ROI_SETS, img_rois_path(img, suffix), img._dir;
                                    summary = "ROI set ($(suffix))",
                                    detail  = Dict{String,Any}("suffix" => suffix)))
        end
    end

    # Spatial neighbour graphs are POP-AGNOSTIC and pool across segmentations (`image.jl:125`), so
    # they aren't keyed by value_name. A `:labels` change to ANY segmentation that fed a graph
    # invalidates it; we can't cheaply verify which graphs did — list all present and let the user
    # decide. `:tracks` leaves the graph alone (label positions unchanged).
    if changed === :labels
        for suffix in img_spatial_graph_suffixes(img)
            gpath = img_spatial_graph_path(img, suffix)
            push!(out, _stale_entry(_STALE_KIND_SPATIAL_GRAPH, gpath, img._dir;
                                    summary = "spatial neighbour graph ($(suffix))",
                                    detail  = Dict{String,Any}("suffix" => suffix)))
        end
    end

    out
end

# One entry shape — one place that keys it, so a rename doesn't drift between the helper and the
# task shells that write the sidecar/QC.
function _stale_entry(kind::AbstractString, abs_path::AbstractString, task_dir::AbstractString;
                      summary::AbstractString, detail = nothing)::Dict{String,Any}
    rel = try
        relpath(abs_path, task_dir)
    catch
        abs_path
    end
    e = Dict{String,Any}("kind" => String(kind), "path" => String(rel), "summary" => String(summary))
    isnothing(detail) || (e["detail"] = detail)
    e
end

# Count leaf pops in a gating sidecar without instantiating the PopulationTree struct — the map's own
# constructor runs UID backfill + a save (`load_pop_tree`), which the enumerator MUST NOT trigger on a
# read-only staleness scan. Falls back to 0 on any parse error (the report is advisory; a truncated
# gating file is a separate issue). The tree layout is `pops: {path: Population}` (see
# `population_manager.jl:96`).
function _gating_pop_count(gating_json::AbstractString)::Int
    try
        doc = JSON3.read(read(gating_json, String), Dict{String,Any})
        pops = get(doc, "pops", nothing)
        pops isa AbstractDict ? length(pops) : 0
    catch
        0
    end
end

# ── Sidecar path ───────────────────────────────────────────────────────────────
#
# One durable location for the enumerated set — peer to `corrections/labels_{vn}.json` and
# `corrections/tracks_{vn}.json` (`label_correction.jl` / `track_correction.jl`), so a chain reader
# or the cockpit finds it without a new dir. Overwritten on each report (previous run's staleness is
# no longer authoritative once a new correction has run — the QC finding is the durable history).
staleness_sidecar_path(task_dir::AbstractString, value_name::AbstractString) =
    joinpath(task_dir, "corrections", "$(value_name).staleness.json")

# ── Task shells ────────────────────────────────────────────────────────────────
#
# Two typed tasks so each composite invokes its own `changed` scope (the composite executor threads
# ONE params dict through every step — a shared task keyed by a `stalenessScope` param would work
# but adds a param whose only correct values are set by the composite itself, which is worse UX than
# a task per scope). Both share `_run_task_staleness_report` below.

struct SegmentStalenessReport <: CciaTask end
struct TrackingStalenessReport <: CciaTask end

_staleness_changed(::SegmentStalenessReport)  = :labels
_staleness_changed(::TrackingStalenessReport) = :tracks

_staleness_fun_name(::SegmentStalenessReport)  = "segment.staleness_report"
_staleness_fun_name(::TrackingStalenessReport) = "tracking.staleness_report"

function _run_task(task::Union{SegmentStalenessReport,TrackingStalenessReport},
                   img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)
    # after `tracking.track_measures` in the composite, the per-track table is of the corrected tracks: a correction
    # drops the cells' track measures, so they are only there when the tracks were measured since
    vn = string(get(params, "valueName", VERSIONED_DEFAULT_VAL))
    rebuilt = task isa TrackingStalenessReport && _tracks_were_measured(img, vn) ? [_STALE_KIND_TRACKS] : String[]
    _run_task_staleness_report(task, img, params; on_log, on_progress, rebuilt)
end

function _run_task_staleness_report(task, img::CciaImage, params::Dict{String,Any};
                                    on_log::Function, on_progress::Function, rebuilt::Vector{String} = String[])
    value_name = string(get(params, "valueName", VERSIONED_DEFAULT_VAL))
    changed    = _staleness_changed(task)
    fun_name   = _staleness_fun_name(task)

    on_progress(1, 2)
    artefacts = stale_artefacts_for(img, value_name; changed = changed, rebuilt)
    on_progress(2, 2)

    # Sidecar: one file, always written — the empty case is meaningful ("we checked and nothing was
    # stale"), and overwriting a previous non-empty report on a subsequent clean run stops stale
    # findings from lingering.
    sidecar = staleness_sidecar_path(img._dir, value_name)
    mkpath(dirname(sidecar))
    write_json_atomic(sidecar, Dict{String,Any}(
        "valueName" => value_name,
        "changed"   => String(changed),
        "artefacts" => artefacts,
    ))

    # QC: one `warn` finding when there IS something stale — advisory, no gating. When the list is
    # empty we still call `write_qc` with an empty findings vector so a previous warning clears on a
    # follow-up run (`qc.jl:328` explicitly documents that shape).
    findings = _staleness_findings(artefacts, changed)
    metrics  = Dict{String,Any}("nArtefacts" => length(artefacts),
                                "byKind"     => _count_by_kind(artefacts))
    try
        write_qc(img, fun_name, value_name, findings; metrics = metrics)
    catch e
        on_log("[QC] could not write staleness QC: $e")
    end

    if isempty(artefacts)
        on_log("[INFO] No stale downstream artefacts for $value_name.")
    else
        on_log("[WARN] $(length(artefacts)) downstream artefact(s) now predate this correction:")
        for a in artefacts
            on_log("       - $(a["summary"]) — $(a["path"])")
        end
        on_log("[WARN] Re-run the affected tasks (see the QC finding on $fun_name).")
    end

    Dict{String,Any}("valueName"   => value_name,
                     "changed"     => String(changed),
                     "nArtefacts"  => length(artefacts),
                     "sidecarPath" => sidecar)
end

function _staleness_findings(artefacts::Vector{Dict{String,Any}}, changed::Symbol)
    isempty(artefacts) && return Vector{Dict{String,Any}}()
    kinds = unique(String[a["kind"] for a in artefacts])
    scope = changed === :labels ? "labels" : "tracks"
    [qc_finding("warn", "correction.stale_artefacts";
                detail = Dict{String,Any}("changed"   => scope,
                                          "artefacts" => artefacts,
                                          "kinds"     => kinds),
                n = length(artefacts), scope = scope)]
end

function _count_by_kind(artefacts::Vector{Dict{String,Any}})::Dict{String,Int}
    counts = Dict{String,Int}()
    for a in artefacts
        k = String(a["kind"])
        counts[k] = get(counts, k, 0) + 1
    end
    counts
end

# ── Run-record staleness: an output whose producing run read an input since replaced ──────────────────
#
# The second staleness question, answered from the run log instead of disk presence. `run_provenance`
# stamps each run's `inputs` (name + version read) and `replaces` (the output it overwrote); a re-run
# upstream therefore leaves, in the record, a `replaces` naming what a downstream run read. Here the
# downstream output is the one whose CURRENT maker (the newest `done` run that wrote it) read an input a
# later `done` run replaced — directly, or through an upstream run that is itself stale. A run with no
# `inputs` for a task that reads names was logged before inputs were recorded: its output, and anything
# made from it, is `unknown`, never guessed stale or clean — as is a read whose version has several
# possible makers that disagree (see `upstream`). A `replaces` with a version matches a read of that version only, so re-running
# `default` v2 does not stale a step pinned to v1. Report, don't auto-delete — as for corrections.

# ("name", "ns") of one `{name, ns?, version?}` record, and its version ("" = not recorded)
_stale_ref(d) = (_rl_str(d, "name"), _rl_str(d, "ns"))
_stale_ver(d) = _rl_str(d, "version")

# one run of a task: its id and its start
_stale_run_key(e) = (_rl_str(e, "taskId"), _rl_str(e, "at"))

# the run an entry is, as the chain names it
_stale_run(e) = Dict{String,Any}("fun" => _rl_str(e, "fun"), "taskId" => _rl_str(e, "taskId"), "at" => _rl_str(e, "at"))

# Does the task read any name? Only then can missing `inputs` mean "not recorded" rather than "none".
_stale_reads_names(leaves) =
    leaves !== nothing && any(l -> l.type == "valueNameSelection" && !l.writes, values(leaves))

"""
    stale_outputs_for(img) -> (; stale, unknown, out_of_step, out_of_step_runs)

Outputs on `img` whose producing run read an input that has since been replaced, from the run log
(archive included). `stale` = `[{name, ns?, into?, run: {fun, taskId, at}, because: [link…], summary}]`,
where each link is `{read: {name, ns?, version?}, replacedBy: {fun, taskId, at}}` (the input was
overwritten by that later run) or `{read, madeBy: {fun, taskId, at}}` (the input's maker is itself
stale; the next link says why). `unknown` = `[{name, ns?, into?, run, reason}]` — the maker, or the
maker of something it read, predates recorded inputs, or the version it read has several possible
makers (several logged writers, or a pinned version its one logged writer may not have made) that
disagree. An output no longer on the image is left out. A link may instead be `{gate: {valueName, path,
popType?}, changed: "moved"|"removed"}`: a gate the run read (its stamped hash) has moved or gone since.
`out_of_step` = the task ids of every run that wrote an output and whose own record says its result no
longer stands: stale (current maker or not), or the current maker of an output now gone. A run merely
followed by a later one of the same output name is not in it, nor is an `unknown` one.
`out_of_step_runs` = the same runs by `_stale_run_key`: a restarted task keeps its id, so a stale run and
the restart that replaced it differ only in when they started. Read-only.
"""
function stale_outputs_for(img::CciaImage)
    entries = [e for e in read_run_log_history(img) if e isa AbstractDict]
    leaves  = Dict{String,Any}()
    lv(fn)  = get!(() -> _history_leaves(fn), leaves, fn)
    done    = Int[]                                     # indices of done runs with params
    ident   = Dict{Int,Tuple{String,String,Bool}}()     # i => (name, ns, into) it wrote
    for (i, e) in enumerate(entries)
        run_entry_status(e) == "done" || continue
        _rl_get(e, "params", nothing) isa AbstractDict || continue
        run_entry_can_be_maker(e) || continue           # nor a writer or replacer
        push!(done, i)
        r = run_log_row(e)
        l = lv(r.fn); l === nothing && continue
        id = try _run_output_identity(r.fn, r.params, l) catch; ("", "", false) end
        isempty(id[1]) || (ident[i] = id)
    end
    # A run that writes INTO what it reads (tracking or a re-measure, into its label set) reads what the
    # label set's plain writer made, not an earlier write-into: an earlier track run is never the maker of
    # what it read (`upstream`), and a later write-into of ITS OWN KIND (sharing a step — the `_run_maker`
    # rule, as in `current` below) is not a replaced input, or every re-track would stale the one before.
    # A later write-into of another kind replaced the input only when it REBUILDS the label set's table:
    # a re-measure or a label correction with measures (its `replaces` leads back to the plain segment +
    # measure run) rebuilds the centroids tracking linked on — a plain re-measure also drops the track
    # columns, a correction carries them over un-relinked — so it stales earlier tracks; a re-track (its `replaces`
    # only ever names track runs) adds track columns and leaves a re-measure's output as it was.
    # Deliberate asymmetries: (1) for a write-into, `upstream` names a rebuilding write-into as the MAKER
    # only when the run reads the label set's TABLE through a gated population on it (`reads_table`:
    # tracking limited to `popsToTrack`) — whole-segmentation tracking links on label-geometry centroids
    # that don't depend on a re-measure's intensity image, so it reads clean after a stale re-measure, while
    # gated tracking picked its cells with gates on those intensities and is flagged through it. A PLAIN
    # reader of the label set reads every column on it: its makers are the newest writer and each write-into
    # before it back to the newest that rebuilt the table, so a track run in between hides no stale
    # re-measure. (2) A bare `segment.correct` (labels only, no measures) rewrites the pixels in place
    # (`rewritesInPlace`: it records a `replaces` of the label set, dropped when no pixel changed): a reader
    # of the pixels (branching) is flagged, but no write-into of that label set is — the h5ad and the
    # centroids tracks linked on are unchanged — and the next re-measure stales the tracks.
    # docs/SCHEDULER.md → *What is stale downstream*.
    steps = Dict{String,Set{String}}()
    st(i) = (fn = _rl_str(entries[i], "fun"); get!(() -> _run_step_funs(fn), steps, fn))
    into_self(i, ref) = haskey(ident, i) && ident[i][3] && (ident[i][1], ident[i][2]) == ref
    writes_into(j)    = haskey(ident, j) && ident[j][3]
    same_into(i, j)   = writes_into(j) && !isdisjoint(st(i), st(j))
    # a replacer that rewrote the label set in place (`rewritesInPlace`, a bare `segment.correct`): the
    # pixels changed, the table and its centroids did not
    in_place(j)       = !haskey(ident, j) && !isempty(task_rewrites_in_place_key(_rl_str(entries[j], "fun")))
    # a run that changes only the tracks (tracking, their correction or measures): what a reader of the
    # label set reads, its mask (branching) or the cells' measures, is as it was
    function only_tracks(j)
        writes_into(j) && !("segment.measureLabels" in st(j)) || return false
        r = run_log_row(entries[j])
        _TRACK_MEASURE_STEP in st(j) || last(something(run_on_tracks(r.fn, r.params), ("", :none))) in (:made, :corrected)
    end
    # does run `i` read the table of label set `ref` through a gated population on it (`popsToTrack`)?
    function reads_table(i, ref)
        ref[2] == "labels" || return false
        r = run_log_row(entries[i]); l = lv(r.fn)
        l === nothing && return false
        refs = try gated_pop_refs(r.params, l; all_pickers = true) catch; Tuple{String,String}[] end
        any(p -> first(p) == ref[1], refs)
    end
    # What run `j` replaced. A label correction with measures logged before it was named by the set it
    # corrected carries no `replaces`, or one of another set: it replaced that set, made by the newest run
    # before it that `_run_maker` finds — what `run_replaces` would have stamped.
    reps = Dict{Int,Any}()
    corrects(j) = !isempty(task_corrected_key(_rl_str(entries[j], "fun")))
    function replaces_of(j)
        get!(reps, j) do
            rep = _rl_get(entries[j], "replaces", nothing)
            rep = rep isa AbstractDict ? rep : nothing
            # a branch network's run logged before its output was told apart from the label set of its name
            (rep !== nothing && haskey(ident, j) && ident[j][2] == "branch_labels") &&
                return merge(Dict{String,Any}(String(k) => v for (k, v) in pairs(rep)), Dict{String,Any}("ns" => ident[j][2]))
            (haskey(ident, j) && ident[j][3] && corrects(j)) || return rep
            (name, ns, _) = ident[j]
            rep !== nothing && _stale_ref(rep) == (name, ns) && return rep
            m = _run_maker(view(entries, 1:(j - 1)), _rl_str(entries[j], "fun"), name, ns, true, leaves)
            merge(Dict{String,Any}("name" => name, "ns" => ns), m === nothing ? Dict{String,Any}() : _stale_run(m))
        end
    end
    by_task = Dict{String,Int}(_rl_str(entries[j], "taskId") => j for j in done if !isempty(_rl_str(entries[j], "taskId")))
    # does write-into `j` rebuild what a plain writer made? A correction does: it rewrote the set. Else follow its `replaces` chain back by taskId; a
    # chain that ends at nothing, or at a run not in the log, is not known to rebuild and is skipped.
    function rebuilds(j)
        seen = Set{Int}()
        while !(j in seen)
            push!(seen, j)
            haskey(ident, j) && (!ident[j][3] || corrects(j)) && return true
            rep = replaces_of(j)
            rep === nothing && return false
            j = get(by_task, _rl_str(rep, "taskId"), 0)
            j == 0 && return false
        end
        false
    end
    # a later done run that replaced (name, ns) at the version `i` read
    function replaced_after(i, inp)
        ref, ver = _stale_ref(inp), _stale_ver(inp)
        skip_into = into_self(i, ref)
        for j in done
            j > i || continue
            (skip_into && writes_into(j) && (same_into(i, j) || !rebuilds(j))) && continue
            (skip_into && in_place(j)) && continue
            only_tracks(j) && continue
            rep = replaces_of(j)
            rep !== nothing && _stale_ref(rep) == ref || continue
            rv = _stale_ver(rep)
            (isempty(ver) || isempty(rv) || rv == ver) && return j
        end
        nothing
    end
    # The maker of the version run `i` read: the newest done run before `i` that wrote (name, ns), as a
    # write or a write-into. It is taken at its word when the read names no version, when the newest
    # PLAIN writer overwrote exactly the version read (`replaces`), or when it is the only plain writer of
    # a read that follows the latest (a write-into mints no version, so it never makes the choice
    # ambiguous). Otherwise (several plain writers, or a pinned read) the record cannot say which run made
    # the version read — a run minting a version records no `replaces`, and one before the log is not in
    # it — so all candidates are asked: all clean is clean, and any stale one makes the answer `:unknown`.
    #
    # A write-into's maker is the label set's plain writer, never an earlier write-into — unless it reads
    # the table through a gated population (`reads_table`), when a rebuilding write-into of another kind
    # counts too. A plain reader's makers are the newest writer AND each write-into before it back to the
    # newest that rebuilt the table (a track run adds columns, the re-measure under it made the rest);
    # the oldest stale one is reported.
    function upstream(i, inp)
        ref, ver = _stale_ref(inp), _stale_ver(inp)
        skip_into = into_self(i, ref)
        table = skip_into && reads_table(i, ref)
        ks = Int[j for j in done if j < i && haskey(ident, j) && (ident[j][1], ident[j][2]) == ref &&
                                    !(skip_into && writes_into(j) && (!table || same_into(i, j) || !rebuilds(j)))]
        isempty(ks) && return (nothing, 0)
        k   = last(ks)
        # which run made the VERSION read is a question for the plain writers: a write-into changes the
        # label set in place and mints none (its `replaces` carries no version)
        ps  = filter(j -> !writes_into(j), ks)
        vs  = isempty(ps) ? ks : ps
        rep = replaces_of(last(vs))
        pinned = _rl_get(inp, "pinned", false) === true
        if isempty(ver) || (rep isa AbstractDict && _stale_ver(rep) == ver) || (length(vs) == 1 && !pinned)
            m = length(ks)
            skip_into || while m > 1 && writes_into(ks[m]) && !rebuilds(ks[m]); m -= 1; end
            unk = false
            for j in ks[m:end]
                c = chain(j)
                c isa AbstractVector && return (c, j)
                c === :unknown && (unk = true)
            end
            return (unk ? :unknown : nothing, k)
        end
        rs = Any[chain(j) for j in ks]
        all(isnothing, rs) ? (nothing, k) : (:unknown, k)
    end
    # The gates a run read (`gates`, stamped at open with each one's content hash, `run_gates`), against
    # the sidecar now: a gate moved or removed since leaves the run's result describing cells the gate no
    # longer holds. Found by the stamped uid (a rename keeps uid and hash), else by path for a pre-uid
    # stamp. A label set with no sidecar now, or a stamp with no hash, cannot be judged and is passed.
    trees = Dict{Tuple{String,String},Any}()
    function gate_now(vn, pt)
        get!(trees, (vn, pt)) do
            isfile(gating_path(img._dir, vn; pop_type = pt)) || return nothing
            m = try load_pop_tree(img._dir, vn; pop_type = pt, backfill_save = false) catch; nothing end
            m === nothing ? nothing : (m, pop_gate_hashes(m))
        end
    end
    function gate_changed(i)
        gs = _rl_get(entries[i], "gates", nothing)
        gs isa AbstractVector || return nothing
        for g in gs
            g isa AbstractDict || continue
            h = _rl_str(g, "hash"); isempty(h) && continue
            vn, pt = _rl_str(g, "valueName"), _rl_str(g, "popType")
            now = gate_now(vn, isempty(pt) ? "flow" : pt)
            now === nothing && continue
            m, hs = now
            uid = _rl_str(g, "uid")
            path = isempty(uid) ? _rl_str(g, "path") : something(pop_path_by_uid(m, uid), "")
            cur = isempty(path) ? nothing : get(hs, path, nothing)
            cur == h && continue
            gate = Dict{String,Any}("valueName" => vn, "path" => isempty(path) ? _rl_str(g, "path") : path)
            isempty(pt) || (gate["popType"] = pt)
            return Dict{String,Any}("gate" => gate, "changed" => cur === nothing ? "removed" : "moved")
        end
        nothing
    end
    # why run `i` is stale (the chain of links), `:unknown` (its record, or an input's maker's, predates
    # recorded inputs), or nothing. A moved gate, or stale on any input, beats unknown on another.
    memo = Dict{Int,Any}()
    function chain(i)
        haskey(memo, i) && return memo[i]
        memo[i] = nothing                               # indices only decrease below; this is a guard
        gl = gate_changed(i)
        gl === nothing || return memo[i] = Any[gl]
        e = entries[i]
        inputs = _rl_get(e, "inputs", nothing)
        inputs isa AbstractVector ||
            return memo[i] = (_stale_reads_names(lv(_rl_str(e, "fun"))) ? :unknown : nothing)
        unk = false
        for inp in run_entry_inputs(e)
            read = Dict{String,Any}("name" => _rl_str(inp, "name"))
            isempty(_rl_str(inp, "ns")) || (read["ns"] = _rl_str(inp, "ns"))
            isempty(_stale_ver(inp)) || (read["version"] = _stale_ver(inp))
            j = replaced_after(i, inp)
            j === nothing ||
                return memo[i] = Any[Dict{String,Any}("read" => read, "replacedBy" => _stale_run(entries[j]))]
            up, k = upstream(i, inp)
            up isa AbstractVector &&
                return memo[i] = vcat(Any[Dict{String,Any}("read" => read, "madeBy" => _stale_run(entries[k]))], up)
            up === :unknown && (unk = true)
        end
        memo[i] = unk ? :unknown : nothing
    end
    # The current makers: each done run that wrote something, minus those a later run superseded. A
    # plain write is superseded by a later plain write of the same (name, ns). A write-into is superseded
    # by a later run of the same (name, ns), plain or into, that SHARES A STEP with it (the `_run_maker`
    # rule): a re-segment + measure supersedes a lone re-measure, a re-track a track correction — but a
    # re-measure never supersedes the tracks written into the same label set, so stale tracks stay visible.
    cur = Int[]
    for i in done
        haskey(ident, i) || continue
        (name, ns, into) = ident[i]
        filter!(cur) do k
            (n2, ns2, into2) = ident[k]
            (n2, ns2) == (name, ns) || return true
            into2 ? isdisjoint(st(k), st(i)) : into
        end
        push!(cur, i)
    end
    current = [(ident[i], i) for i in cur]
    stale, unknown = Any[], Any[]
    # Out of step = the run's OWN record says its result no longer stands: stale (a moved gate, a replaced
    # input), or a current maker whose output is gone. Not "superseded by a later run of the same output":
    # an output identity can omit the label set (a cluster suffix), so a later run on another set would
    # look like a redo of this one.
    gone_ids = Set{Int}()
    for ((name, ns, into), i) in current
        if !into && _run_has_output(img, name, ns) === false
            push!(gone_ids, i)
            continue
        end
        why = chain(i)
        e = entries[i]
        d = Dict{String,Any}("name" => name, "run" => _stale_run(e))
        isempty(ns) || (d["ns"] = ns)
        into && (d["into"] = true)
        why === nothing && continue
        if why === :unknown
            d["reason"] = _rl_get(e, "inputs", nothing) isa AbstractVector ?
                "the record cannot say whether what it read is current (an older maker, or a version " *
                "the log does not say who made)" :
                "made by a run from before inputs were recorded"
            push!(unknown, d)
            continue
        end
        d["because"] = why
        d["summary"] = _stale_summary(name, e, why)
        push!(stale, d)
    end
    out_of_step_runs = Set(_stale_run_key(entries[i]) for i in keys(ident)
                           if i in gone_ids || chain(i) isa AbstractVector)
    out_of_step = delete!(Set{String}(first(k) for k in out_of_step_runs), "")
    (; stale, unknown, out_of_step, out_of_step_runs)
end

# "B (segment.cellposeMeasure, 2026-…) read 'default' v2, which cleanupImages.smooth replaced at …"
function _stale_summary(name, e, why)
    parts = String[]
    for l in why
        if haskey(l, "gate")
            push!(parts, "read gate '$(l["gate"]["path"])' on '$(l["gate"]["valueName"])', since $(l["changed"])")
            continue
        end
        r = l["read"]
        v = haskey(r, "version") ? " $(r["version"])" : ""
        if haskey(l, "replacedBy")
            push!(parts, "read '$(r["name"])'$v, since replaced by $(l["replacedBy"]["fun"]) at $(l["replacedBy"]["at"])")
        else
            push!(parts, "read '$(r["name"])'$v made by $(l["madeBy"]["fun"]) at $(l["madeBy"]["at"]), which")
        end
    end
    "'$name' ($(_rl_str(e, "fun")) at $(_rl_str(e, "at"))) " * join(parts, " ")
end
