# Behaviour + cluster summaries for the read-only observer (Slice D of OBSERVER_DATA_ACCESS_PLAN.md).
# Two tools, one file (shared distribution helper):
#   behaviour_summary — HMM state distribution (fraction per state) + transition counts, from the
#     per-cell obs columns `live.cell.hmm.state.*` / `live.cell.hmm.transitions.*`.
#   cluster_summary   — per clustering run (`clusters.{suffix}`): n clusters, sizes, largest fraction,
#     the feature list — cell obs for clustPops, track obs for clustTracks — and each run's PROFILE
#     (the cluster heatmap's numbers: per cluster, the z-scored mean of every feature).
# READ-ONLY, summary-level. Reads obs through the canonical `pop_df` (mtime-cached) — distributions,
# never raw rows. `category_dist_metrics` (qc.jl) only returns aggregates, so we compute the per-category
# breakdown here (same null/NaN filtering).

# A categorical obs column → its distribution: total n (non-null), distinct count, and the top-N
# categories by frequency (`value, n, fraction`). `cap` bounds the list (transitions can be many).
function _category_distribution(vals; cap::Int = 50)
    counts = Dict{Any,Int}(); n = 0
    for v in vals
        (v === nothing || ismissing(v)) && continue
        (v isa Real && isnan(v)) && continue
        counts[v] = get(counts, v, 0) + 1; n += 1
    end
    n == 0 && return (; n = 0, nDistinct = 0, top = NamedTuple[])
    ranked = sort(collect(counts); by = last, rev = true)
    top = [(; value = string(k), n = c, fraction = round(c / n; digits = 4))
           for (k, c) in ranked[1:min(end, cap)]]
    (; n = n, nDistinct = length(counts), top = top)
end

# An h5ad's obs table (label + all obs, no X) via the canonical reader — the HMM/cluster columns are obs,
# and pop_df's "labels" pop DROPS obs while its gated paths add cost/quirks we don't need for a whole-
# column distribution. obs is narrow, so a direct read is both correct and cheap. nothing if absent.
_read_obs(path::AbstractString) =
    isfile(path) ? (try as_df(label_props(path); include_x = false, include_obs = true) catch; nothing end) : nothing

# The run's fit record, trimmed to what compares runs (log-likelihood elbow across numStates) — `nothing`
# for runs fitted before the record existed. Same numbers on every image of the run (one joint fit).
function _hmm_fit_summary(props::AbstractString, col_name::AbstractString)
    e = hmm_fit_entry(props, col_name); e === nothing && return nothing
    (; numStates = get(e, "numStates", nothing), modelMeasurements = get(e, "modelMeasurements", String[]),
       logLik = get(e, "logLik", nothing), aic = get(e, "aic", nothing), bic = get(e, "bic", nothing),
       nObs = get(e, "nObs", nothing), converged = get(e, "converged", nothing))
end

# One image's HMM behaviour: the distribution of each state column + the transition counts. HMM runs on
# tracked cells, so untracked cells carry a missing state and drop out of the distribution (⇒ n = decoded).
function _behaviour_image(img::CciaImage)
    out = Any[]
    for vn in sort(img_value_names(img))
        props = img_label_props_path(img, vn)
        df = _read_obs(props); df === nothing && continue
        for c in names(df)
            if startswith(c, "live.cell.hmm.state.")
                d = _category_distribution(df[!, c]); d.n == 0 && continue
                push!(out, (; valueName = vn, kind = "state", column = c,
                             n = d.n, nStates = d.nDistinct, distribution = d.top,
                             fit = _hmm_fit_summary(props, c[ncodeunits(_HMM_STATE_PREFIX)+1:end])))
            elseif startswith(c, "live.cell.hmm.transitions.")
                d = _category_distribution(df[!, c]; cap = 15); d.n == 0 && continue
                push!(out, (; valueName = vn, kind = "transitions", column = c,
                             n = d.n, nDistinct = d.nDistinct, distribution = d.top))
            end
        end
    end
    (; _observer_image_header(img)..., behaviour = out)
end

# Collect the `clusters.{suffix}` distributions from one table's obs (cell props = clustPops, track props
# = clustTracks) into `out`. A run's feature list is recorded ONCE in the top-level `featuresByRun` (built
# from `_cluster_runs`) rather than repeated on every entry — that repetition was the bulk of a set-scoped
# payload. `run_of` names each entry's run there; an entry carries `run` when that is not its bare suffix.
function _collect_cluster_cols!(out, run_of::AbstractDict, uid::AbstractString, vn::AbstractString,
                                props::AbstractString, gran::Symbol)
    df = _read_obs(props); df === nothing && return
    for c in names(df)
        startswith(c, "clusters.") || continue
        d = _category_distribution(df[!, c]); d.n == 0 && continue
        suffix = c[ncodeunits("clusters.")+1:end]
        e = (; valueName = vn, suffix = suffix, granularity = string(gran),
             nClusters = d.nDistinct, n = d.n,
             largestFrac = isempty(d.top) ? 0.0 : d.top[1].fraction, sizes = d.top)
        key = get(run_of, (String(uid), String(vn), suffix, gran), suffix)
        push!(out, key == suffix ? e : (; e..., run = key))
    end
end

# One image's clustering runs: cell-level (clustPops) + track-level (clustTracks) cluster distributions.
function _cluster_image(img::CciaImage, run_of::AbstractDict)
    out = Any[]
    for vn in sort(img_value_names(img))
        _collect_cluster_cols!(out, run_of, img.uid, vn, img_label_props_path(img, vn), :cell)
        _collect_cluster_cols!(out, run_of, img.uid, vn, img_track_props_path(img, vn), :track)
    end
    (; _observer_image_header(img)..., clusters = out)
end

"""
    behaviour_summary(proj; image_uid="", set_uid="") -> NamedTuple

Per image, the HMM behaviour distribution — fraction per state and transition counts — over the tracked
cells. Reads the `live.cell.hmm.*` obs columns via `pop_df`. Slice D of OBSERVER_DATA_ACCESS_PLAN.md.
"""
behaviour_summary(proj::CciaProject; image_uid::AbstractString = "", set_uid::AbstractString = "") =
    observer_image_summary(proj, _behaviour_image; image_uid = image_uid, set_uid = set_uid)

# ── Clustering RUNS — one identity for profiles, feature lists and lineage ──────────
# A run is the set of (image, segmentation) tables it wrote (`cluster_run_tables`: the same `at`, each
# naming the other's image in `partOf`). The suffix alone is not one: two segmentations clustered
# SEPARATELY under one suffix share it — and the images — but not clusters (cf. `cluster_run_id`, which
# puts the segmentation in the run for the same reason), and a member re-clustered alone since carries
# the suffix with other cluster ids. A joint run over B and T is one run; two separate runs are two.

# Every run any in-scope table took part in, once each, in first-seen order: `anchor`/`vn` are the table
# it was first seen on, `tables` its `(uid, segmentation)` members, `part`/`valueNames` their images and
# segmentations, `features` its feature list (empty for a legacy entry with none).
function _cluster_runs(by_uid::AbstractDict, scope_imgs)
    runs = NamedTuple[]; seen = Set{Any}()
    for img in scope_imgs, vn in sort(img_value_names(img))
        for (gran, path) in ((:cell, img_label_props_path(img, vn)), (:track, img_track_props_path(img, vn)))
            isfile(path) || continue
            for sfx in sort!(collect(_clustfeatures_suffixes(path)))
                part = _clustfeatures_part_of(_clustfeatures_entry(path, sfx), img.uid)
                cand = vcat([img], CciaImage[by_uid[u] for u in part if u != img.uid && haskey(by_uid, u)])
                tables = sort!([(String(cand[i].uid), v) for (i, v) in
                                cluster_run_tables(cand, sfx, img, vn; granularity = gran)])
                key = (sfx, gran, tables)
                key in seen && continue
                push!(seen, key)
                feats = _clustfeatures_features(path, sfx; chans_of = run_channel_names(img, vn), own_uid = img.uid)
                push!(runs, (; suffix = sfx, granularity = gran, tables = tables,
                             part = sort!(unique(first.(tables))), valueNames = sort!(unique(last.(tables))),
                             features = feats, anchor = img, vn = vn, props = path))
            end
        end
    end
    runs
end

# Each run's key in the summary's maps: its bare suffix while no other run in scope shares it (what
# every single-run project has always read), else qualified `suffix@granularity:segmentations@images`.
function _cluster_run_keys(runs)
    n = Dict{String,Int}()
    for r in runs; n[r.suffix] = get(n, r.suffix, 0) + 1; end
    [n[r.suffix] == 1 ? r.suffix :
     string(r.suffix, "@", r.granularity, ":", join(r.valueNames, "+"), "@", join(r.part, ","))
     for r in runs]
end

# (image uid, segmentation, suffix, granularity) → the key of the run that table belongs to.
function _cluster_run_of(runs, keys)
    out = Dict{Tuple{String,String,String,Symbol},String}()
    for (r, k) in zip(runs, keys), (u, v) in r.tables
        get!(out, (u, v, r.suffix, r.granularity), k)
    end
    out
end

# ── Cluster PROFILES — what defines each cluster ─────────────────────────────────
# Sizes say how the points landed, not what a cluster IS. The profile is the per-cluster heatmap's
# matrix (ClusterHeatmapPanel: matrix/profile over `clusters.{suffix}`, root pop, z-scored), produced by
# the SAME `plot_summary_data` call the panel's request reaches — so what an agent reads is what the user
# sees, and there is no second aggregation to drift. One per RUN (`_cluster_runs`); its segmentations are
# pooled by `plot_summary_data` itself, from the run's own tables. Run-wide even when the
# summary is scoped to one image: a cluster's definition belongs to the run, and the z-score is across
# the run's clusters.

const _PROFILE_DIGITS = 2

_round_or_null(v) = (v isa Real && isfinite(v)) ? round(Float64(v); digits = _PROFILE_DIGITS) : nothing

# One run's profile — `features` as rows (`z` parallel to `clusters`), `n` the rows per cluster. A run
# whose matrix cannot be built (a stale sidecar naming a column the table lost) reports `error` rather
# than failing the whole summary.
function _cluster_profile(by_uid::AbstractDict, run, key::AbstractString)
    sfx, gran, feats = run.suffix, run.granularity, run.features
    imgs = CciaImage[by_uid[u] for u in run.part if haskey(by_uid, u)]
    head = (; run = String(key), suffix = String(sfx), granularity = string(gran),
            imageUids = [im.uid for im in imgs], valueNames = run.valueNames)
    isempty(imgs) && return (; head..., error = "none of the run's images are in this project")
    pop_type = gran === :track ? "trackclust" : "clust"
    # pooled from the first image's table of the run: `plot_summary_data` resolves the run's tables from it
    vn = first(v for (u, v) in run.tables if u == imgs[1].uid)
    r = try
        plot_summary_data(imgs, [im.uid for im in imgs], pop_type,
                          ["root"], "matrix"; scope = :summarised, granularity = gran,
                          value_name = vn, matrix_mode = "profile", measures = feats,
                          category = _cluster_measure_prefix(pop_type) * sfx,
                          zscore = true, cluster_suffix = sfx)
    catch e
        return (; head..., error = first(sprint(showerror, e), 200))
    end
    clusters = String.(r["xLabels"])
    val = Dict((String(c["x"]), String(c["y"])) => c["value"] for c in r["cells"])
    rows = [(; feature = String(m), z = [_round_or_null(get(val, (k, String(m)), nothing)) for k in clusters])
            for m in r["yLabels"]]
    (; head..., clusters = clusters, n = Int.(r["xCounts"]), features = rows,
       missingFeatures = setdiff(feats, String.(r["yLabels"])))
end

"""
    cluster_summary(proj; image_uid="", set_uid="") -> NamedTuple

Per image, each clustering run (`clusters.{suffix}`): n clusters, cluster sizes, largest fraction (cell
obs for clustPops, track obs for clustTracks) — plus a top-level `featuresByRun` (`{run => features}`)
holding each run's feature list ONCE instead of on every per-image entry, and `profiles`: per RUN
(suffix × granularity × the images it pooled × the segmentations clustered together) the cluster
heatmap's matrix — `clusters` (ids), `n` (rows per cluster), `features: [{feature, z}]` with `z` the
z-scored per-cluster mean (across the run's clusters, `nothing` where undefined), rounded. Computed by
`plot_summary_data`, the heatmap's own aggregation. Slice D of OBSERVER_DATA_ACCESS_PLAN.md. `runs`: per
cell run its params (resolution, …) and, for a refine run, what it refines (`_cluster_runs_lineage`).
A run's key is its suffix; when two runs share a suffix (segmentations clustered separately, a cell and a
track run) each is qualified `suffix@granularity:segmentations@images`, and the per-image entries and
profiles carry that key as `run`.
"""
function cluster_summary(proj::CciaProject; image_uid::AbstractString = "", set_uid::AbstractString = "")
    scope = _observer_scope_images(proj, image_uid, set_uid)
    by_uid = Dict(im.uid => im for im in images(proj))
    for im in scope; by_uid[im.uid] = im; end
    runs = _cluster_runs(by_uid, scope); keys = _cluster_run_keys(runs)
    run_of = _cluster_run_of(runs, keys)
    feats = Dict{String,Vector{String}}(k => r.features for (r, k) in zip(runs, keys) if !isempty(r.features))
    (; projectUid = proj.uid, images = [_cluster_image(img, run_of) for img in scope], featuresByRun = feats,
       profiles = [_cluster_profile(by_uid, r, k) for (r, k) in zip(runs, keys) if !isempty(r.features)],
       runs = _cluster_runs_lineage(runs, keys))
end

# Per CELL clustering run: the params it was made with and, for a refine run, the population and run it
# refines and why it is stale — `{run => {params, refines?: {pop, run}, stale?}}`, from the image +
# segmentation the run was first seen on (docs/todo/CLUSTER_REFINE_PLAN.md). The run tree the cluster
# page shows, so an agent reads the levels the user built.
function _cluster_runs_lineage(runs, keys)::Dict{String,Any}
    out = Dict{String,Any}(); trees = Dict{Tuple{String,String},Any}()
    for (r, k) in zip(runs, keys)
        r.granularity === :cell || continue
        m = get!(() -> load_pop_tree(r.anchor; value_name = r.vn, pop_type = "clust", backfill_save = false),
                 trees, (r.anchor.uid, r.vn))
        run = cluster_run_info(r.anchor, r.vn, r.props, r.suffix; m = m)
        run === nothing || (out[k] = run)
    end
    out
end

# Over a scope of images directly (the cluster page's run tree for those images).
_cluster_runs_lineage(scope) = (rs = _cluster_runs(Dict(im.uid => im for im in scope), scope);
                                _cluster_runs_lineage(rs, _cluster_run_keys(rs)))
