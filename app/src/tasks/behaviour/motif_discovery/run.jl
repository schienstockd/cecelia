function parse_motif_discovery_params(d::AbstractDict)::MotifDiscoveryParams
    MotifDiscoveryParams(;
        pops              = _motif_pops(d),
        hmmState          = _str_list(d, "hmmState"),
        topK              = Int(get(d, "topK", 100)),
        numClasses        = Int(get(d, "numClasses", 3)),
        resolutionLocked  = Bool(get(d, "resolutionLocked", false)))
end

function _run_task(task::MotifDiscovery, imgs::Vector{CciaImage}, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)
    isempty(imgs) && (on_log("[ERROR] Motif discovery: no images"); return nothing)

    p = parse_motif_discovery_params(params)
    isempty(p.pops) &&
        (on_log("[ERROR] Motif discovery: select at least one tracked population/segmentation"); return nothing)
    window, note = _motif_window(task, params, [img_physical_sizes(img)[2] for img in imgs])
    isnothing(window) && (on_log("[ERROR] Motif discovery: $note"); return nothing)
    on_log("[INFO] $note")
    p = _with_frames(p; windowSize = window)
    p.windowSize >= 3 ||
        (on_log("[ERROR] Motif discovery: the window must be 3 frames or more (got $(p.windowSize))"); return nothing)
    p.topK >= 2 ||
        (on_log("[ERROR] Motif discovery: topK must be >= 2 (got $(p.topK))"); return nothing)

    on_log("[INFO] Motif discovery: $(length(imgs)) image(s), pops=$(p.pops), " *
           "window=$(p.windowSize), topK=$(p.topK), numClasses=$(p.numClasses)")
    on_progress(1, 5)

    default_vn = get(imgs[1].label_props, VERSIONED_ACTIVE_KEY, VERSIONED_DEFAULT_VAL)
    # Derive the output suffix from the source pops' value_name: motif columns land on the
    # segmentation the pops belong to, so the two must match. Prevents the "pops on flowTom,
    # valueName=default → columns land on default.h5ad which has no tracked cells" footgun.
    vn_groups = _group_pops_by_value_name(p.pops, default_vn)
    length(vn_groups) == 1 ||
        (on_log("[ERROR] Motif discovery: all populations must come from a single segmentation (got value_names $(sort(collect(keys(vn_groups)))))"); return nothing)
    suffix = first(keys(vn_groups))
    _, tcol = _motif_temporal(imgs, p.pops, default_vn)
    isnothing(tcol) &&
        (on_log("[ERROR] No temporal column in the selected segmentation(s) — motif discovery needs a timecourse"); return nothing)

    # any image's columns: the first may have no states, and is then left out of the pool
    obs = String[]
    for (img, vn) in pop_segments(imgs, p.pops)
        path = img_label_props_path(img, vn)
        isfile(path) && union!(obs, col_names(label_props(path); data_type = :obs))
    end
    hmm_col, err = _motif_hmm_col(p.hmmState, obs)
    isnothing(hmm_col) && (on_log("[ERROR] Motif discovery: $err"); return nothing)
    on_log("[INFO] Motif discovery: HMM state column $(hmm_col)")
    feature_cols = vcat(_MOTIF_MOTION_COLS, [hmm_col])

    uids     = [img.uid for img in imgs]
    pop_cols = unique(vcat(feature_cols, ["track_id", tcol]))
    # mixed-type read: every pop the picker `accepts` (`_tracked`, track gates, track clusters)
    # resolves to its member cells
    df = pop_df_multi(imgs, uids, p.pops; pop_cols=pop_cols, granularity=:cell)
    nrow(df) == 0 && (on_log("[ERROR] Motif discovery: no cells for pops=$(p.pops)"); return nothing)
    missing_cols = setdiff(feature_cols, names(df))
    isempty(missing_cols) ||
        (on_log("[ERROR] Motif discovery: pooled frame is missing $(missing_cols) — run HMM states / track measures first"); return nothing)
    skipped = unpooled_images(imgs, df, p.pops; on_log = on_log)
    pooled  = contributing_uids(uids, df, feature_cols; on_log = on_log)
    on_log("[INFO] Pooled $(nrow(df)) cells across the set")
    on_progress(2, 5)

    task_params = _motif_task_params(df, p, suffix, feature_cols, tcol, hmm_col)

    task_dir     = task_run_dir(imgs[1]._dir)
    results_path = joinpath(task_dir, "motif_discovery_results.$(string(rand(UInt32); base=16)).json")
    task_params["resultsOutPath"] = results_path

    on_progress(3, 5)
    ok = run_py("tasks/behaviour/motif_discovery_run.py", task_params, task_dir;
                on_log = on_log, on_progress = on_progress, on_process = on_process)
    ok || (on_log("[ERROR] Motif discovery: Python runner failed"); return nothing)

    isfile(results_path) ||
        (on_log("[ERROR] Motif discovery: results file missing: $results_path"); return nothing)
    result = JSON3.read(read(results_path, String), Dict{String,Any})
    # Materialise JSON3 arrays into concrete Vector{Any} for DataFrame column assignment.
    class_by_cell       = Any[c === nothing ? nothing : String(c) for c in get(result, "class_by_cell", Any[])]
    distance_by_cell    = Any[d === nothing ? nothing : Float64(d) for d in get(result, "distance_by_cell", Any[])]
    instance_id_by_cell = Any[i === nothing ? nothing : Int(i)     for i in get(result, "instance_id_by_cell", Any[])]
    class_names         = String[string(c) for c in get(result, "class_names", String[])]
    run_stats           = Dict{String,Any}(String(k) => v for (k, v) in get(result, "run_stats", Dict{String,Any}()))
    length(class_by_cell) == nrow(df) ||
        (on_log("[ERROR] Motif discovery: runner returned $(length(class_by_cell)) rows for $(nrow(df)) cells"); return nothing)
    on_log("[INFO] Motif discovery: $(length(class_names)) class(es) covering " *
           "$(count(!isnothing, instance_id_by_cell)) / $(nrow(df)) cells")
    on_progress(4, 5)

    class_col, distance_col, instance_col = _MOTIF_CELL_COLS
    sequence_col = MOTIF_SEQUENCE_COL

    df[!, :_motif_class]       = class_by_cell
    df[!, :_motif_distance]    = distance_by_cell
    df[!, :_motif_instance_id] = instance_id_by_cell

    resolved_at = p.resolutionLocked ?
        Dates.format(Dates.now(Dates.UTC), Dates.dateformat"yyyy-mm-ddTHH:MM:SSZ") : nothing

    n_ok = 0
    for img in imgs
        sub = df[df.uID .== img.uid, :]
        nrow(sub) == 0 && continue
        for vn in unique(sub.value_name)
            vsub = sub[sub.value_name .== vn, :]
            cell_props_path = img_label_props_path(img, string(vn))
            isfile(cell_props_path) || (on_log("[WARN] no labelProps: $cell_props_path — skipped"); continue)
            # numeric obs (distance, instance_id) via the Julia writer chain — NaN for unlabelled cells.
            # `drop_obs` cleans up any legacy `motif.distance.{vn}` / `motif.instance_id.{vn}` columns
            # from pre-2026-09-19 runs on this h5ad; names absent from the file are silently ignored.
            dist_vals = Float64[x === nothing ? NaN : Float64(x) for x in vsub._motif_distance]
            inst_vals = Float64[x === nothing ? NaN : Float64(x) for x in vsub._motif_instance_id]
            cell_num_df = DataFrame("label" => Int.(vsub.label),
                                    distance_col => dist_vals,
                                    instance_col => inst_vals)
            try
                label_props(cell_props_path) |>
                    drop_obs(_legacy_motif_cell_cols(string(vn))) |>
                    add_obs(cell_num_df) |> save!
            catch e
                on_log("[WARN] numeric obs write failed: $(img.uid)/$vn — $e"); continue
            end
            # categorical obs (class name) via the Python-backed writer; missing → left unset.
            # Legacy `motif.class.{vn}` name dropped in the same call for the same reason as above.
            cat_values = Any[x === nothing ? nothing : String(x) for x in vsub._motif_class]
            ok_cat = write_categorical_obs(cell_props_path,
                [(name = class_col, labels = Int.(vsub.label), values = cat_values)];
                drop = vcat([class_col], String["$(class_col).$(vn)"]),
                on_log = on_log, on_process = on_process)
            ok_cat || (on_log("[WARN] categorical class write failed: $(img.uid)/$vn"); continue)
            sidecar = _motiffeatures_path(cell_props_path)
            !(img.uid in pooled) ? drop_props_sidecar_keys!(sidecar, read_props_sidecar(sidecar), [suffix]) :
                _write_motif_features!(cell_props_path, suffix, feature_cols, pooled; resolution_locked_at = resolved_at)

            # per-track sequence: order each track's cells by t, drop unassigned, join with "_".
            track_path = img_track_props_path(img, string(vn))
            if isfile(track_path)
                # ordered per (track_id, t); tracks with no assigned cells get no entry (left unset).
                sorted = sort(vsub, tcol)
                seq_by_track = Dict{Int,String}()
                for g in groupby(sorted, :track_id)
                    tid_raw = first(g.track_id)
                    (tid_raw === missing || (tid_raw isa Number && (isnan(tid_raw) || tid_raw <= 0))) && continue
                    tid  = Int(tid_raw)
                    parts = String[string(x) for x in g._motif_class if x !== nothing]
                    isempty(parts) && continue
                    seq_by_track[tid] = join(parts, "_")
                end
                if !isempty(seq_by_track)
                    tk_labels = Int[k for k in keys(seq_by_track)]
                    tk_values = Any[seq_by_track[k] for k in tk_labels]
                    ok_seq = write_categorical_obs(track_path,
                        [(name = sequence_col, labels = tk_labels, values = tk_values)];
                        drop = vcat([sequence_col], String["$(sequence_col).$(vn)"]),
                        on_log = on_log, on_process = on_process)
                    ok_seq || on_log("[WARN] track sequence write failed: $(img.uid)/$vn")
                end
            end

            # advisory QC (Decision 8): record the resolution choice + confidence stats. Best-effort.
            try
                finite_d = Float64[d for d in dist_vals if !isnan(d)]
                median_conf = isempty(finite_d) ? NaN : sort(finite_d)[cld(length(finite_d), 2)]
                boundary_frac = length(class_names) < 2 ? NaN :
                    count(x -> x !== nothing, vsub._motif_instance_id) / max(nrow(vsub), 1)
                write_qc(img, "behaviour.motif_discovery", string(vn),
                         [qc_finding("info", "motif.resolution_choice";
                                     numClasses = length(class_names),
                                     resolution = 0.5,
                                     medianConfidence = isnan(median_conf) ? -1.0 : round(median_conf; digits = 4),
                                     boundaryFraction = isnan(boundary_frac) ? -1.0 : round(boundary_frac; digits = 4))];
                         metrics = Dict{String,Any}(
                            "nCells"            => nrow(vsub),
                            "nAssignedCells"    => count(x -> x !== nothing, vsub._motif_instance_id),
                            "nClasses"          => length(class_names),
                            "medianConfidence"  => isnan(median_conf) ? nothing : round(median_conf; digits = 4)))
            catch e
                on_log("[WARN] QC write skipped: $(img.uid)/$vn — $e")
            end
            n_ok += 1
        end
    end
    on_progress(5, 5)
    on_log("[INFO] Motif discovery done → $class_col ($n_ok image-segmentations written)")

    Dict{String,Any}("suffix"     => suffix,
                     "images"     => length(pooled),
                     "skipped"    => skipped,   # images with no cells → run log
                     "cells"      => nrow(df),
                     "classes"    => length(class_names),
                     "topK"       => p.topK,
                     "windowSize" => p.windowSize,
                     "runStats"   => run_stats,
                     "runEnv"     => Dict{String,Any}("seed" => _CLUSTER_SEED))   # Leiden seed → run log `env`
end
