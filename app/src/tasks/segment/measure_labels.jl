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

    h5ad_path = joinpath(task_dir, "labelProps", "$(p.outputValueName).h5ad")
    had_af    = af_cells_had_columns(h5ad_path)   # the rebuilt table drops them; put back after
    ok = measure_label_files(img, raw, p; label_dir, label_files, out_dir = task_dir,
                             on_log, on_progress, on_process)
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

    # QC (advisory; img.label_props in-memory isn't refreshed here yet, so by path)
    try
        qc = measured_cells_qc(img, raw, p, new_props)
        write_qc(img, "segment.measureLabels", p.outputValueName, qc.findings; metrics = qc.metrics)
        on_log("[QC] measured $(qc.metrics["nCells"]) cell(s).")
        foreach(f -> on_log("[QC] " * f["short"]), qc.findings)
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
