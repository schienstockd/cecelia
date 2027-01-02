# ── clustTracks.cluster — Leiden clustering of TRACKS across a set ───────────────
#
# Set-scope task (port of clusterTracks `clusterTracks`): pools the selected track populations
# across ALL the set's images/segmentations and clusters them ONCE, so cluster IDs are comparable
# across the whole set. The track analogue of `clustPops` — same shape, one feature unit per TRACK
# instead of per cell.
#
# Division of labour (docs/ARCHITECTURE.md boundaries):
#   • Julia resolves membership (`pop_df_multi(:track)` over `popsToCluster`) AND builds the per-track
#     feature matrix via `track_props` — motility (stored in `{vn}__tracks.h5ad`) ⊕ on-read
#     aggregates of per-cell measures (HMM-state / transition frequencies, intensity / morphology
#     means). These aggregates are compute-on-read (nothing persisted — `track_props.jl`), so ONLY
#     Julia can produce them; we therefore hand Python the feature MATRIX inline rather than a path.
#     (Contrast `clustPops`, whose features are stored cell columns Python reads itself. The
#     divergence is forced by the data model, not duplication — the shared pieces are the scanpy
#     engine `find_populations` and the write-back `split_back_and_write`.)
#   • Python (`clustTracks/cluster_run.py`) runs the shared scanpy engine and writes
#     `clusters.{suffix}` (integer-code obs) + `obsm['X_umap.{suffix}']` back into each
#     segmentation's per-TRACK table (label == track_id). Those flow through `track_props`
#     automatically → gateable as `trackclust`.
#
# Why on-read (not stored) aggregates: HMM (and transitions) is computed AFTER track_measures by a
# separate task, so persisting it per-track would couple independent tasks and go stale when cell
# measures change. Computing it on the fly is a columnar read + one groupby — negligible next to the
# Leiden/UMAP that follow. See docs/todo/CLUSTERING_PLAN.md (Decision 9).

using DataFrames: nrow, groupby, names

struct ClustTracks <: CciaTask end
register_builtin_task!("clustTracks.cluster", ClustTracks(); spec = joinpath(@__DIR__, "cluster.json"))

# Typed shape of what `_run_task(::ClustTracks, …)` reads from `params`. Same clustering-engine
# shape as `ClustPops`, plus track-specific `minTracklength`.
Base.@kwdef struct ClustTracksParams
    popsToCluster::Vector{String}      = String[]
    valueNameSuffix::String            = "default"
    clusterMeasures::Vector{String}    = String[]
    minTracklength::Int                = 5
    resolution::Float64                = 1.0
    normaliseAxis::String              = "channels"
    normaliseToMedian::Bool            = false
    maxFraction::Float64               = 0.0
    normalisePercentile::Float64       = 99.8
    normalisePercentileBottom::Float64 = 0.0
    transformation::String             = "NONE"
    logBase::Int                       = 0
    transformMeasures::Vector{String}  = String[]
    createUmap::Bool                    = true
    usePaga::Bool                      = false
    pagaThreshold::Float64             = 0.1
    reversePath::Bool                  = false
end

function parse_clust_tracks_params(d::AbstractDict)::ClustTracksParams
    ClustTracksParams(;
        popsToCluster              = _str_list(d, "popsToCluster"),
        valueNameSuffix            = string(get(d, "valueNameSuffix", "default")),
        clusterMeasures            = _str_list(d, "clusterMeasures"),
        minTracklength             = Int(get(d, "minTracklength", 5)),
        resolution                 = Float64(get(d, "resolution", 1.0)),
        normaliseAxis              = string(get(d, "normaliseAxis", "channels")),
        normaliseToMedian          = Bool(get(d, "normaliseToMedian", false)),
        maxFraction                = Float64(get(d, "maxFraction", 0.0)),
        normalisePercentile        = Float64(get(d, "normalisePercentile", 99.8)),
        normalisePercentileBottom  = Float64(get(d, "normalisePercentileBottom", 0.0)),
        transformation             = string(get(d, "transformation", "NONE")),
        logBase                    = _int_param(d, "logBase", 0),
        transformMeasures          = _str_list(d, "transformMeasures"),
        createUmap                  = Bool(get(d, "createUmap", true)),
        usePaga                    = Bool(get(d, "usePaga", false)),
        pagaThreshold              = Float64(get(d, "pagaThreshold", 0.1)),
        reversePath                = Bool(get(d, "reversePath", false)))
end

function _run_task(::ClustTracks, imgs::Vector{CciaImage}, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)
    isempty(imgs) && (on_log("[ERROR] clustTracks: no images"); return nothing)

    p = parse_clust_tracks_params(params)
    isempty(p.popsToCluster) && (on_log("[ERROR] clustTracks: select at least one track population"); return nothing)
    isempty(p.clusterMeasures) &&
        (on_log("[ERROR] clustTracks: select feature columns (motility / HMM / aggregates) to cluster on"); return nothing)

    # intensity bases by channel NAME (a legacy raw pick named against the first segment): each image
    # aggregates its own column and the matrix pools `CD4.mean`, one marker per column whatever the
    # channel order — docs/todo/CHANNEL_NAMES_PLAN.md
    popfrac = filter(is_pop_fraction, p.clusterMeasures)     # "Populations": a track's share in a pop
    bouts = filter(is_bout_feature, p.clusterMeasures)       # "Bouts": how often and how long a track was in it
    is_token(m) = is_pop_fraction(m) || is_bout_feature(m)   # built below, not a column of any table
    ch = pooled_channel_columns(imgs, p.popsToCluster, filter(!is_token, p.clusterMeasures),
                                filter(!is_token, p.transformMeasures))
    isempty(ch.problems) ||
        (on_log("[ERROR] clustTracks: channels don't match across images — $(join(ch.problems, "; "))"); return nothing)
    p = parse_clust_tracks_params(merge(params, Dict{String,Any}(
        "clusterMeasures" => ch.cols[1], "transformMeasures" => vcat(ch.cols[2], filter(is_token, p.transformMeasures)))))

    on_log("[INFO] clustTracks: $(length(imgs)) image(s), pops=$(p.popsToCluster), " *
           "features=$(p.clusterMeasures), suffix=$(p.valueNameSuffix)")
    on_progress(1, 4)

    uids = [img.uid for img in imgs]

    # The picker sends BARE base measures (like the old R): whole-track motility (used directly) and
    # cell measures (vars / obs) that `track_props` aggregates to ALL per-track stats — numeric →
    # `{base}.mean/.median/.sum/.qUp/.qLow/.sd`, categorical (HMM state / transitions) →
    # `{base}.{category}` within-track frequencies. So the cell bases to aggregate = the non-motility
    # selections; the motility set is what any segmentation of the run holds in its track table (one
    # without tracks has none, and is skipped below).
    mot_set = Set{String}()
    for (img, vn) in pop_segments(imgs, p.popsToCluster)
        path = img_track_props_path(img, vn)
        isfile(path) && union!(mot_set, col_names(label_props(path); data_type = :vars))
    end
    cell_measures = String[f for f in p.clusterMeasures if !(f in mot_set)]

    # ── pooled per-track features: one row per track tagged with uID + value_name + track_id ──
    # mixed-type read at :track — a `_tracked` set (cell membership → its tracks) and a per-track gate /
    # track cluster (gated on the per-track table) give the same `track_props` row shape (motility ⊕
    # on-read aggregates), one point per track; pop_df_multi resolves each to its own pop_type.
    df = pop_df_multi(imgs, uids, p.popsToCluster;
                granularity = :track, cell_measures = cell_measures, pop_cols = String[])
    nrow(df) == 0 && (on_log("[ERROR] clustTracks: no tracks for pops=$(p.popsToCluster)"); return nothing)
    on_progress(2, 4)

    # min track length: drop short tracks (num_cells = per-track cell count from track_props)
    if p.minTracklength > 1 && "num_cells" in names(df)
        df = df[df.num_cells .>= p.minTracklength, :]
        nrow(df) == 0 &&
            (on_log("[ERROR] clustTracks: no tracks with ≥ $(p.minTracklength) cells (minTracklength)"); return nothing)
    end

    # expand each selected feature to its produced matrix column(s): a motility measure is used
    # directly; a cell base expands to the columns whose base it is (`track_aggregate_base` — the rule
    # plots use to map them back; a bare prefix match would also claim a base `{f}.x`'s columns).
    sel_bases = Set(cell_measures); present_cols = String[]
    fill_absent_level_shares!(df, sel_bases, mot_set)   # a level absent on an image is a 0 share
    fill_unseen_level_shares!(df, imgs)                 # …also on an image where no level occurs
    cols_of = Dict{String,Vector{String}}(f => [f] for f in popfrac)   # each pick → the columns it produced
    for f in p.clusterMeasures
        cols = f in mot_set ? (f in names(df) ? [f] : String[]) :
               String[c for c in names(df) if track_aggregate_base(c, mot_set; cell_cols=sel_bases) == f]
        cols_of[f] = cols
        append!(present_cols, cols)
    end
    gaps = add_track_pop_fractions!(df, imgs, popfrac)       # a missing pop would read as 0 %: refuse
    isempty(gaps) || (on_log("[ERROR] clustTracks: population shares — $(join(gaps, "; "))"); return nothing)
    append!(present_cols, popfrac)
    merge!(cols_of, add_track_bouts!(df, imgs, bouts))
    foreach(t -> append!(present_cols, cols_of[t]), bouts)
    present_cols = unique(present_cols)
    # the Methods text names every pick, so one that gives no column stops the run
    absent = filter(f -> isempty(cols_of[f]), vcat(p.clusterMeasures, bouts))
    isempty(absent) ||
        (on_log("[ERROR] clustTracks: no track has $(join(absent, ", ")) — run the step that makes it, or take it off the list"); return nothing)
    tf = cluster_transform_cols(p.transformation, p.transformMeasures, vcat(p.clusterMeasures, popfrac, bouts),
                                m -> get(cols_of, m, String[]))
    tf.error === nothing || (on_log("[ERROR] clustTracks: $(tf.error)"); return nothing)

    # ── build the inline feature matrix (rows tagged by segment + track_id; NaN → JSON null) ──
    # `label` is the track table's obs index (== track_id), so the write-back aligns by it.
    rows_uid   = String[string(r) for r in df.uID]
    rows_vn    = String[string(r) for r in df.value_name]
    rows_label = Int[Int(r) for r in df.label]
    X = Vector{Vector{Any}}(undef, nrow(df))
    for (i, row) in enumerate(eachrow(df))
        X[i] = Any[_jsonsafe(row[c]) for c in present_cols]
    end

    # ── one segment per (uID, value_name): its per-TRACK table path (write-back target) ──
    img_by_uid = Dict(img.uid => img for img in imgs)
    segments = Vector{Dict{String,Any}}()
    for g in groupby(df, [:uID, :value_name])
        uid = string(first(g.uID)); vn = string(first(g.value_name))
        img = get(img_by_uid, uid, nothing); img === nothing && continue
        push!(segments, Dict{String,Any}(
            "uID" => uid, "valueName" => vn,
            "propsPath" => img_track_props_path(img, vn)))
    end
    isempty(segments) && (on_log("[ERROR] clustTracks: no segments resolved"); return nothing)
    on_log("[INFO] $(length(segments)) segment(s), $(nrow(df)) tracks, $(length(present_cols)) features")
    skipped = unclustered_images(imgs, segments, p.popsToCluster; unit = "tracks", on_log = on_log)
    clustered = [uid for uid in uids if !haskey(skipped, uid)]

    # ── hand off to the Python engine runner (inline matrix; cf. module docstring) ──
    task_params = Dict{String,Any}(
        "suffix" => p.valueNameSuffix, "segments" => segments,
        "featureCols" => present_cols,
        "uIDs" => rows_uid, "valueNames" => rows_vn, "labels" => rows_label, "X" => X,
        "resolution" => p.resolution,
        "normaliseAxis" => p.normaliseAxis,
        "normaliseToMedian" => p.normaliseToMedian,
        "maxFraction" => p.maxFraction,
        "normalisePercentile" => p.normalisePercentile,
        "normalisePercentileBottom" => p.normalisePercentileBottom,
        "transformation" => p.transformation,
        "logBase" => p.logBase,
        "transformCols" => tf.cols,
        "createUmap" => p.createUmap,
        "usePaga" => p.usePaga,
        "pagaThreshold" => p.pagaThreshold,
        "reversePath" => p.reversePath,
        "randomState" => _CLUSTER_SEED)
    # QC (advisory): the runner writes the per-segment cluster distribution here; banked below.
    qc_out_path = joinpath(task_run_dir(imgs[1]._dir), "cluster_qc.json")
    task_params["qcOutPath"] = qc_out_path
    # behaviour axes (axis names + path root) — recorded on the run's sidecar entry below
    axes_out_path = joinpath(task_run_dir(imgs[1]._dir), "behaviour_axes.json")
    rm(axes_out_path; force = true)     # a stale file from an earlier run must not label this one
    task_params["axesOutPath"] = axes_out_path
    on_progress(3, 4)

    ok = run_py("tasks/clustTracks/cluster_run.py", task_params, task_run_dir(imgs[1]._dir);
                on_log = on_log, on_progress = on_progress, on_process = on_process)
    ok || (on_log("[ERROR] clustTracks: Python runner failed"); return nothing)
    # record the feature list + the clustered-together uIDs (partOf) + the behaviour axes per
    # segment's sidecar (docs/todo/TRACK_BEHAVIOUR_AXES_PLAN.md, Decision 4)
    axes = isfile(axes_out_path) ? JSON3.read(read(axes_out_path, String), Dict{String,Any}) : nothing
    at = string(Dates.now())                  # one stamp for the whole run
    labels = merge(pop_fraction_labels(popfrac),
                   Dict(c => bout_col_label(c, bout_feature_measure(t)) for t in bouts for c in cols_of[t]))
    for seg in segments
        _write_clust_features!(seg["propsPath"], p.valueNameSuffix, present_cols, clustered;
                               behaviour_axes = axes, at = at, labels = labels,
                               pop_fractions = pop_fraction_record(df, seg["uID"], seg["valueName"], popfrac),
                               transform_cols = tf.cols)
    end
    # bank per-image cluster QC (track counts + cluster distribution + degenerate-run findings)
    write_cluster_qc!(imgs, "clustTracks.cluster", qc_out_path; unit = "tracks", suffix = p.valueNameSuffix, on_log = on_log)
    on_progress(4, 4)

    on_log("[INFO] clustTracks done → clusters.$(p.valueNameSuffix) (per-track)")
    Dict{String,Any}("suffix" => p.valueNameSuffix, "segments" => length(segments),
                     "tracks" => nrow(df), "features" => length(present_cols),
                     "runEnv" => _cluster_run_env(qc_out_path),   # device + seed → run log `env`
                     "skipped" => skipped)                        # images with no tracks → run log
end
