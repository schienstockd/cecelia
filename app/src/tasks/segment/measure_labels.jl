struct MeasureLabels <: CciaTask end
register_builtin_task!("segment.measureLabels", MeasureLabels(); spec = joinpath(@__DIR__, "measure_labels.json"))

Base.@kwdef struct MeasureLabelsParams
    outputValueName::String    = VERSIONED_DEFAULT_VAL
    intensityValueName::String = VERSIONED_DEFAULT_VAL
    intensityMeasure::String   = "mean"
    gaussianFilter::Float64    = 0.0
    extendedMeasures::Bool     = false
    version::Union{String,Nothing} = nothing   # P3 chain-pinning (docs/todo/VN_VERSIONING_PLAN.md)
    by::String                     = ""        # scheduler-injected `_by` (jobs.jl) — stamps a re-applied afCells run
    by_ai::Bool                    = false     # scheduler-injected `_via` is an AI (`run_by_ai`): leave `_active` alone
end

function parse_measure_labels_params(d::AbstractDict)::MeasureLabelsParams
    MeasureLabelsParams(;
        outputValueName    = string(get(d, "outputValueName", VERSIONED_DEFAULT_VAL)),
        intensityValueName = string(get(d, "intensityValueName", VERSIONED_DEFAULT_VAL)),
        intensityMeasure   = string(get(d, "intensityMeasure", "mean")),
        gaussianFilter     = Float64(get(d, "gaussianFilter", 0.0)),
        extendedMeasures   = Bool(get(d, "extendedMeasures", false)),
        version = parse_version_pin(d),
        by      = string(get(d, "_by", "")),
        by_ai   = run_by_ai(d))
end

function _run_task(task::MeasureLabels, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)

    p                    = parse_measure_labels_params(params)
    if p.by_ai && last(label_props_active_pin(loaded_label_props(img)))   # also refused before launch
        on_log("[ERROR] Claude can't measure here: this image has no default segmentation recorded, and " *
               "Cecelia's pages disagree on which it is. Leave this image out of Claude's run, or star its " *
               "default label set in the Image metadata dialog first.")
        return nothing
    end
    task_dir             = img._dir
    ccid                 = state_file(task_dir)
    raw                  = read_ccid_raw(ccid)
    assert_unversioned_field(raw, "label_props", p.outputValueName)   # before the runner overwrites it

    # Resolve the intensity image path
    im_filename = versioned_get_field_at(raw, "filepath", p.intensityValueName; version = p.version)
    if isnothing(im_filename)
        on_log("[ERROR] No filepath for intensityValueName='$(p.intensityValueName)'")
        return nothing
    end
    im_path  = joinpath(img_zero_dir(img), string(im_filename))
    if !ispath(im_path)
        on_log("[ERROR] Intensity image not found: $im_path")
        return nothing
    end

    # Resolve label zarr paths from the labels dict
    labels_dict_raw = get(raw, "labels", Dict{String,Any}())
    label_entry = get(labels_dict_raw, p.outputValueName,
                      get(labels_dict_raw, Symbol(p.outputValueName), nothing))
    if isnothing(label_entry)
        on_log("[ERROR] No labels registered for outputValueName='$(p.outputValueName)'")
        return nothing
    end
    label_entry = unversion_value(label_entry)   # a versioned entry → its `_latest` leaf
    label_files = label_entry isa AbstractVector ?
                  collect(String, label_entry) : [string(label_entry)]
    label_dir   = joinpath(task_dir, "labels")

    on_log("[INFO] Labels: $(join(label_files, ", "))")
    on_log("[INFO] Image:  $im_path")
    on_log("[INFO] Output: $(joinpath(task_dir, "labelProps", p.outputValueName)).h5ad")

    # Intra-task workers capped at the CPU pool's current headroom: for a scheduled job, which
    # already holds a slot, `limit - in_flight + 1`; for a run outside the scheduler, what is free
    # (`with_run_cpu_budget`, run_usage.jl). Racy
    # (read as the job starts; a peer may submit before the workers spawn), but the cap moves down when the user
    # tightens the PoolThrottle. Also capped at 8: each worker is a process holding one block
    # (~0.4 GB measured), and more would just steal from peers. No tiling params: the block is a
    # fixed, chunk-aligned size in `measure_utils` (docs/todo/MEASURE_TILING_PLAN.md, Decision 8).
    # On a cluster the job's own allocation is the budget, not this machine's pool (HPC_PLAN code reality 7).
    # Both are bound as `RUN_CPU_BUDGET` (run_usage.jl): `with_run_cpu_budget`, then the HPC dispatch.
    n_threads = run_cpu_threads(; cap = 8)
    h5ad_path = joinpath(task_dir, "labelProps", "$(p.outputValueName).h5ad")
    had_af    = af_cells_had_columns(h5ad_path)   # the rebuilt table drops them; put back after
    # Per-cell clipping, at the import probe's ceiling — only when measuring the store it probed
    # (`measure_clip_ceilings`, qc/clipped_cells.jl).
    ceilings  = measure_clip_ceilings(raw, im_filename)
    isempty(ceilings) && !isempty(clip_ceilings(get(raw, "meta", Dict{String,Any}()))) &&
        on_log("[INFO] Clipped cells not counted: the clipping ceiling is known for the default image only.")

    ok = run_py("tasks/segment/measure_labels_run.py",
        (; imPath            = im_path,
           taskDir           = task_dir,
           outputValueName   = p.outputValueName,
           labelDir          = label_dir,
           labelFiles        = label_files,
           intensityMeasure  = p.intensityMeasure,
           gaussianFilter    = p.gaussianFilter,
           extendedMeasures  = p.extendedMeasures,
           clipCeilings      = Dict(string(c) => v for (c, v) in ceilings),
           nThreads          = n_threads),
        task_run_dir(task_dir);
        reads  = vcat([im_path], [joinpath(label_dir, f) for f in label_files]),
        writes = [h5ad_path],
        on_log = on_log, on_progress = on_progress, on_process = on_process)
    ok || return nothing

    on_log("[INFO] Measurement complete.")

    h5ad_filename = "$(p.outputValueName).h5ad"
    # The table is new: cell clusterings / regions / HMM runs on the old one are gone with it — drop
    # their sidecar entries. Always, even inside the correction composite: its snapshot phase keeps a
    # copy of these records and the restore puts back the ones whose columns it brings back
    # (`_carryover_restore_sidecars!`).
    new_props = joinpath(task_dir, "labelProps", h5ad_filename)
    prune_stale_clustfeatures!(new_props; on_log = on_log)
    prune_stale_hmmfit!(new_props; on_log = on_log)
    # …and those runs' QC. Not inside the composite that snapshotted them: QC has no copy, so its
    # restore prunes once it knows which columns came back (carry_over.jl)
    _carryover_from_this_run(task_dir, params) || prune_stale_cell_run_qc!(img, p.outputValueName; on_log = on_log)

    # QC (advisory): bank the objective cell count so cohort stats can later flag anomalies. A count
    # of 0 (measured nothing) is the one unambiguous problem → an advisory finding. Read the count
    # from the just-written .h5ad by path (img.label_props in-memory isn't refreshed here yet).
    try
        h5ad_path = joinpath(task_dir, "labelProps", h5ad_filename)
        lp = label_props(h5ad_path)
        n = n_obs(lp)
        findings = n == 0 ?
            [qc_finding("warn", "measure.no_cells", "No cells measured",
                "The segmentation produced no measurable objects — check the segmentation and re-run this step.")] :
            Dict{String,Any}[]
        clip_findings, clip_metrics = clipped_cells_qc(count_clipped_cells(lp), n,
            something(channel_names(img; value_name = p.intensityValueName), String[]);
            checked = clip_check_applies(raw, im_filename))
        append!(findings, clip_findings)
        write_qc(img, "segment.measureLabels", p.outputValueName, findings;
                 metrics = merge(Dict{String,Any}("nCells" => n), clip_metrics))
        on_log("[QC] measured $n cell(s).")
        foreach(f -> on_log("[QC] " * f["short"]), clip_findings)
    catch e
        on_log("[QC] could not compute measure QC: $e")
    end

    commit_state!(img) do raw
        # the segmentation just measured becomes the active label_props version, so gating (and any
        # value_name fallback) defaults to the most recently produced segmentation. Not Claude's: its
        # set lands beside the user's, and the user picks it to use it (`run_by_ai`). The set the images
        # open on now — the state as the image loader reads it, key order included — is pinned, so a
        # table with no `_active` cannot fall back to Claude's (`label_props_active_pin`).
        keep = p.by_ai ? first(label_props_active_pin(loaded_label_props(img))) : ""
        unversioned_set_field!(raw, "label_props", h5ad_filename, p.outputValueName; set_active = !p.by_ai)
        isempty(keep) || (raw["label_props"][VERSIONED_ACTIVE_KEY] = keep)
    end
    # Corrected intensities are built from this table; a gate or clustering on `af_CD4` would lose its
    # column. Redo them from the new values, as the last correction run did (`af_cells_reapply!`).
    had_af && af_cells_reapply!(img, p.outputValueName; by = p.by, on_log, on_process)

    Dict{String,Any}("outputValueName" => p.outputValueName,
                     "labelValueName"  => p.outputValueName,
                     "h5adFile"        => h5ad_filename)
end
