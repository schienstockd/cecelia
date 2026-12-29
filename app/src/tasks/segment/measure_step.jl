# measure_step.jl — measuring a label set into a cell table, wherever that table is written.
#
# `segment.measureLabels` writes it at the image's own table; *Update measures* (update_measures.jl)
# measures a corrected mask into its working folder first. Both must measure alike, so both come here.

"""
    measure_label_files(img, raw, p; label_dir, label_files, out_dir, timepoints, on_log, on_progress, on_process) -> Bool

Measure `label_files` (in `label_dir`) with the settings `p` (`MeasureLabelsParams`) into
`out_dir/labelProps/{p.outputValueName}.h5ad`. `raw` is the image's `ccid.json`. With `timepoints`
(0-based) only the cells of those, and no table when there are none.
"""
function measure_label_files(img::CciaImage, raw, p; label_dir::AbstractString, label_files,
                             out_dir::AbstractString, timepoints::Union{Nothing,Vector{Int}} = nothing, on_log::Function, on_progress::Function,
                             on_process::Function)::Bool
    im_filename = versioned_get_field_at(raw, "filepath", p.intensityValueName; version = p.version)
    if isnothing(im_filename)
        on_log("[ERROR] No filepath for intensityValueName='$(p.intensityValueName)'")
        return false
    end
    im_path = joinpath(img_zero_dir(img), string(im_filename))
    if !ispath(im_path)
        on_log("[ERROR] Intensity image not found: $im_path")
        return false
    end
    h5ad_path = joinpath(out_dir, "labelProps", "$(p.outputValueName).h5ad")
    on_log("[INFO] Labels: $(join(label_files, ", "))")
    on_log("[INFO] Image:  $im_path")
    on_log("[INFO] Output: $h5ad_path")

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
    # Per-cell clipping, at the import probe's ceiling — only when measuring the store it probed
    # (`measure_clip_ceilings`, qc/clipped_cells.jl).
    ceilings = measure_clip_ceilings(raw, im_filename)
    isempty(ceilings) && !isempty(clip_ceilings(get(raw, "meta", Dict{String,Any}()))) &&
        on_log("[INFO] Clipped cells not counted: the clipping ceiling is known for the default image only.")

    run_py("tasks/segment/measure_labels_run.py",
        (; imPath            = im_path,
           taskDir           = out_dir,
           outputValueName   = p.outputValueName,
           labelDir          = label_dir,
           labelFiles        = label_files,
           intensityMeasure  = p.intensityMeasure,
           gaussianFilter    = p.gaussianFilter,
           extendedMeasures  = p.extendedMeasures,
           clipCeilings      = Dict(string(c) => v for (c, v) in ceilings),
           nThreads          = n_threads,
           timepoints),
        task_run_dir(img._dir);
        reads  = vcat([im_path], [joinpath(label_dir, f) for f in label_files]),
        writes = [h5ad_path],
        on_log = on_log, on_progress = on_progress, on_process = on_process)
end

"""
    measured_cells_qc(img, raw, p, h5ad_path) -> (; findings, metrics)

What `segment.measureLabels` banks about a table it wrote: the cell count, so cohort stats can flag an
image that stands out, the clipped cells, and intensities still scaled by smoothing. A count of 0 is the one unambiguous problem.
"""
function measured_cells_qc(img::CciaImage, raw, p, h5ad_path::AbstractString)
    lp = label_props(h5ad_path)
    n = n_obs(lp)
    findings = n == 0 ?
        [qc_finding("warn", "measure.no_cells", "No cells measured",
            "The segmentation produced no measurable objects — check the segmentation and re-run this step.")] :
        Dict{String,Any}[]
    im_filename = versioned_get_field_at(raw, "filepath", p.intensityValueName; version = p.version)
    clip_findings, clip_metrics = clipped_cells_qc(count_clipped_cells(lp), n,
        something(channel_names(img; value_name = p.intensityValueName), String[]);
        checked = clip_check_applies(raw, im_filename))
    append!(findings, smooth_gain_findings(img, p.intensityValueName, joinpath(img_zero_dir(img), string(im_filename))))
    (; findings = append!(findings, clip_findings), metrics = merge(Dict{String,Any}("nCells" => n), clip_metrics))
end
