# correct.jl — manual label correction (docs/todo/CORRECTION_PLAN.md, P2)
#
# Rewrites the labels store `<vn>.zarr` per an op list — `label.merge` folds ids, `label.remove`
# zeros them, both frame-local (Decision 6b). The engine (`app/src/label_correction.jl`) is pure and
# unit-tested; this file is the task shell around it (params, IO, journal, QC) plus the delegation
# to Python for the actual array mutation and staged-store write.
#
# WHY A TASK AND NOT A BUTTON. Same as tracking.correct (Decision 1): a correction that lives only
# in a Vue click cannot be replayed, logged or audited. As a task it gets the scheduler's log file,
# resource pool and QC banking, and runs identically from the REPL:
#
#     run_task(SegmentCorrect(), img, Dict{String,Any}(
#         "valueName" => "memTom",
#         "labelOps"  => [Dict("op" => "label.merge", "t" => 0,
#                              "ids" => [3, 5], "into" => 3)]))
#
# WHY PYTHON DOES THE WRITE. The labels store is a zarr, its writer path is
# `zarr_utils.staged_store` + `store_compressor('labels')` + `create_multiscales`, and per-frame
# numpy assignment is the natural mutation. Julia stays with the ops, journal and QC; the runner
# receives the pre-folded rewrite table (`build_rewrite`) so its own per-t loop is one array pass
# per touched frame.
#
# WHAT THIS DOES NOT DO. It does NOT recompute measures. `segment.measureLabels` does, and the
# composite `segment.correct_measures` chains them + carries obs across the re-measure
# (Decision 4b). Running this task alone leaves the labelProps h5ad describing the PRE-correction
# row set — surfaced with a warn line so the user sees the staleness, since not everyone will run
# the composite from the REPL.

using JSON3

struct SegmentCorrect <: CciaTask end
register_builtin_task!("segment.correct", SegmentCorrect(); spec = joinpath(@__DIR__, "correct.json"))
register_builtin_task!("segment.staleness_report", SegmentStalenessReport(); spec = joinpath(@__DIR__, "staleness_report.json"))

# Typed shape of what `_run_task(::SegmentCorrect, …)` reads from `params`. `labelOps` is
# normalised by `parse_label_ops` (Vector | JSON string) — a separate helper because it throws
# `ParamValidationError` on malformed input; the struct just carries the normalised vector.
Base.@kwdef struct SegmentCorrectParams
    valueName::String                    = VERSIONED_DEFAULT_VAL
    labelOps::Vector{Dict{String,Any}}   = Dict{String,Any}[]
    version::Union{String,Nothing} = nothing   # P3 chain-pinning (docs/todo/VN_VERSIONING_PLAN.md)
    # scheduler-injected (`_task_id` / `_by`, jobs.jl) — stamped onto the journal entries
    taskId::Union{String,Nothing}  = nothing
    by::String                     = ""
end

function parse_segment_correct_params(d::AbstractDict)::SegmentCorrectParams
    SegmentCorrectParams(;
        valueName = string(get(d, "valueName", VERSIONED_DEFAULT_VAL)),
        labelOps  = parse_label_ops(get(d, "labelOps", nothing)),
        version = parse_version_pin(d),
        taskId  = (t = get(d, "_task_id", nothing); t === nothing ? nothing : string(t)),
        by      = string(get(d, "_by", "")))
end

"""
    parse_label_ops(value) -> Vector{Dict{String,Any}}

Normalise the `labelOps` param into a list of op dicts, from either a Vector (REPL/API/chain) or a
JSON string (the form). Throws `ParamValidationError` on any malformed entry — an unknown op kind,
missing field, wrong types — same reasoning as `parse_track_ops`: failing here costs nothing while
the alternative is a task that opens the labels store before discovering the ops are nonsense.

**Empty is legal and means "no correction".** The package suite requires every task's own spec
defaults to validate, so `""` / `nothing` / `[]` all parse to no ops and `_run_task` reports that
and writes nothing.
"""
function parse_label_ops(value)::Vector{Dict{String,Any}}
    raw = value
    isnothing(raw) && return Dict{String,Any}[]
    if raw isa AbstractString
        s = strip(String(raw))
        isempty(s) && return Dict{String,Any}[]
        raw = try
            JSON3.read(s, Vector{Dict{String,Any}})
        catch e
            throw(ParamValidationError("'labelOps' is not a JSON array of ops: $e"))
        end
    end
    raw isa AbstractVector ||
        throw(ParamValidationError("'labelOps' must be a list of ops, got: $(typeof(raw))"))

    ops = Dict{String,Any}[]
    for (i, o) in enumerate(raw)
        o isa AbstractDict ||
            throw(ParamValidationError("'labelOps'[$i] must be an object, got: $(typeof(o))"))
        d = Dict{String,Any}(string(k) => v for (k, v) in pairs(o))
        try
            validate_label_op(d)
        catch e
            msg = e isa ArgumentError ? e.msg : sprint(showerror, e)
            throw(ParamValidationError("'labelOps'[$i]: $msg"))
        end
        push!(ops, d)
    end
    ops
end

# Spec validation + the ops check — a malformed op is a ParamValidationError at submit time, not a
# stack trace mid-run. `kwargs...` accept-and-forward for the same reason as tracking.correct
# (chain/composite paths pass keywords; a keyword-less method silently falls through to the
# ::CciaTask fallback without running our own validation).
function validate_params(task::SegmentCorrect, params::Dict{String,Any}; kwargs...)
    invoke(validate_params, Tuple{CciaTask, Dict{String,Any}}, task, params; kwargs...)
    parse_label_ops(get(params, "labelOps", nothing))
    nothing
end

function _run_task(task::SegmentCorrect, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)

    p          = parse_segment_correct_params(params)
    task_dir   = img._dir
    ccid       = state_file(task_dir)
    raw        = read_ccid_raw(ccid)

    ops = p.labelOps
    if isempty(ops)
        on_log("[INFO] No correction ops — nothing to do.")
        # nothing written: logged `unchanged`, so its in-place `replaces` stales no pixel reader — and,
        # as for a no-op below, the composite stops here (`skipDownstream`): a re-measure would have
        # nothing new to read, and without the forwarded `outputValueName` it measured `default`
        return Dict{String,Any}("valueName" => p.valueName, "outputValueName" => p.valueName,
                                "nOps" => 0, "skipDownstream" => true, "unchanged" => true)
    end
    on_log("[INFO] $(length(ops)) label correction op(s) on $(p.valueName)")
    on_progress(1, 5)

    # Resolve the labels zarr — same lookup measure_labels uses. Ops name cells by the PRIMARY
    # `<vn>.zarr`; the segmentation's other stores (`<vn>_nuc.zarr`, `<vn>_halo.zarr`) carry the same
    # ids, so the runner rewrites them onto the corrected ids in the same pass — else the viewer draws a
    # deleted cell's halo ring and Measure reads halo / nuc values under ids that are gone. A halo is
    # DERIVED from the base (each pixel follows its nearest base pixel), a nucleus MATCHED to it (goes
    # whole to the part holding most of it): `label_sibling_utils.carry_label_rewrite`.
    labels_dict_raw = get(raw, "labels", Dict{String,Any}())
    label_entry = get(labels_dict_raw, p.valueName,
                      get(labels_dict_raw, Symbol(p.valueName), nothing))
    if isnothing(label_entry)
        on_log("[ERROR] No labels registered for valueName='$(p.valueName)'")
        return nothing
    end
    label_entry = unversion_value(label_entry)   # a versioned entry → its `_latest` leaf
    label_files = label_entry isa AbstractVector ?
                  collect(String, label_entry) : [string(label_entry)]
    isempty(label_files) && begin
        on_log("[ERROR] labels entry for '$(p.valueName)' is empty")
        return nothing
    end
    labels_dir  = joinpath(task_dir, "labels")
    labels_path = joinpath(labels_dir, first(label_files))
    ispath(labels_path) ||
        (on_log("[ERROR] Labels store not found: $labels_path"); return nothing)

    # Edits drawn in the viewer sit in a log over this very mask; rewriting it under them would drop them.
    n_drawn = pending_label_edits(task_dir, p.valueName, labels_path)
    n_drawn == 0 || begin
        on_log("[ERROR] '$(p.valueName)' has $n_drawn edit(s) drawn in the viewer that are not in the mask " *
               "yet. Press Update measures in the viewer's Edit mode, or undo them, first.")
        return nothing
    end

    # The labels store has no OME-XML of its own; the Python runner reads dims from the intensity
    # image (same rule measure_labels_run.py follows). Resolve the active image path here so the
    # runner is thin — it just uses what Julia hands it.
    im_filename = versioned_get_field_at(raw, "filepath", VERSIONED_DEFAULT_VAL; version = p.version)
    if isnothing(im_filename)
        on_log("[ERROR] No image filepath registered — cannot derive dims for labels correction")
        return nothing
    end
    im_path  = joinpath(img_zero_dir(img), string(im_filename))
    ispath(im_path) ||
        (on_log("[ERROR] Image not found: $im_path"); return nothing)

    on_log("[INFO] Labels: $labels_path")
    on_log("[INFO] Image:  $im_path")
    on_progress(2, 5)

    on_progress(3, 5)

    # ── Run the writer ─────────────────────────────────────────────────────────
    #
    # Python opens the labels zarr, applies ops in order per touched frame (op-by-op, not folded, so
    # per-op pixel counts are the pixels THAT OP saw when it fired — a merge queued after another
    # merge that already touched those pixels reports the pixels it moved, not the historical ones),
    # stages the result via `zarr_utils.staged_store` + `store_compressor('labels')`, swaps
    # atomically at the end, and writes `<taskDir>/labels_correction_result.json` — a
    # `{perOpPixels: [ints], nLabelsBefore: int, nLabelsAfter: int}` blob we read back for QC.
    result_file = joinpath(task_run_dir(task_dir), "labels_correction_result.json")
    isfile(result_file) && rm(result_file; force = true)

    siblings = correction_sibling_stores(img, p.valueName)
    isempty(siblings) || on_log("[INFO] Also rewriting: $(join([basename(s.path) for s in siblings], ", "))")

    ok = run_py("tasks/segment/correct_run.py",
        (; taskDir     = task_dir,
           imPath      = im_path,
           labelsPath  = labels_path,
           valueName   = p.valueName,
           ops         = ops,
           siblings    = siblings,
           resultFile  = result_file),
        task_run_dir(task_dir);
        on_log = on_log, on_progress = on_progress, on_process = on_process)
    ok || return nothing
    on_log("[INFO] Corrected labels written.")
    on_progress(4, 5)

    # ── Journal (Decision 3/7) ────────────────────────────────────────────────
    #
    # Read the runner's result blob for the per-op pixel counts + label counts. Journal every op
    # that ran — even if the pixel count is 0 (the id wasn't in the frame), because a "no-op" for
    # an id the user believed was there is itself an interesting audit trail.
    per_op_pixels = Int[]
    n_before, n_after = 0, 0
    counted = false        # the pixel counts were read: only then can "0 rewritten" mean unchanged
    try
        if isfile(result_file)
            r = JSON3.read(read(result_file, String), Dict{String,Any})
            per_op_pixels = [Int(x) for x in get(r, "perOpPixels", Int[])]
            n_before = Int(get(r, "nLabelsBefore", 0))
            n_after  = Int(get(r, "nLabelsAfter",  0))
            counted = true
        end
    catch e
        on_log("[WARN] could not read the runner's result blob: $e")
    end

    entries = Dict{String,Any}[]
    for (i, op) in enumerate(ops)
        rec = Dict{String,Any}(k => v for (k, v) in op)
        rec["nPixels"] = i <= length(per_op_pixels) ? per_op_pixels[i] : 0
        push!(entries, rec)
    end
    journal = try
        append_label_corrections!(task_dir, p.valueName, entries; run_id = p.taskId, by = p.by)
    catch e
        on_log("[WARN] could not write the label correction journal: $e")
        nothing
    end
    isnothing(journal) || on_log("[INFO] Journalled $(length(entries)) op(s) → $journal")

    # ── QC (Decision 8) ───────────────────────────────────────────────────────
    metrics = label_correction_metrics(ops, per_op_pixels;
                                       n_labels_before = n_before, n_labels_after = n_after)
    try
        write_qc(img, "segment.correct", p.valueName,
                 label_correction_qc_findings(metrics); metrics = metrics)
        on_log("[QC] $(metrics["nLabelsRemoved"]) label(s) removed across " *
               "$(metrics["nFramesTouched"]) frame(s); $(metrics["nPixelsRewritten"]) pixel(s) rewritten.")
    catch e
        on_log("[QC] could not compute correction QC: $e")
    end

    # If not a single pixel changed (every op resolved to a no-op — id not in frame, split failed to
    # divide, etc.) the labels store is byte-identical to what it was before. Signal that to the
    # composite executor so it can skip the re-measure + carry-over + staleness steps: there is
    # nothing to re-measure, nothing to reconcile, and the staleness warning would be a lie.
    # Otherwise call out the staleness plainly — running this task alone (REPL escape hatch) leaves
    # the h5ad describing the PRE-correction row set; the composite (segment.correct_measures) is
    # what chains the re-measure + obs carry-over.
    noop = label_correction_noop(counted, metrics)
    if noop
        on_log("[INFO] No pixels rewritten — labels store unchanged; downstream composite steps skipped.")
    else
        counted || on_log("[WARN] the runner's pixel counts could not be read — treating the labels as changed.")
        on_log("[WARN] labelProps h5ad still describes the pre-correction labels — run " *
               "segment.correct_measures (composite) to re-measure with obs carry-over, or " *
               "segment.measureLabels manually.")
    end
    on_progress(5, 5)

    # Return BOTH `valueName` and `outputValueName` — the correction rewrites the labels store IN
    # PLACE (input vn == output vn), and downstream composite steps split on which key they read:
    # `measureLabels` reads `outputValueName` (default = "default") and would otherwise re-measure
    # the wrong segmentation, silently reverting the composite to the default vn's shape (see
    # measureLabels.jl:8). Producer tasks (cellpose, coastal) return the same shape.
    #
    # `skipDownstream` is honoured by the composite executor (`task.jl` → CompositeTask) to stop the
    # chain cleanly after this step when the correction was a no-op. Not a failure — the run is
    # complete, there just isn't anything for the follow-up steps to do.
    Dict{String,Any}("valueName"       => p.valueName,
                     "outputValueName" => p.valueName,
                     "nOps"            => length(ops),
                     "metrics"         => metrics,
                     "skipDownstream"  => noop,
                     # …and the run log records the run as `unchanged` (no `replaces`), so the tracks
                     # and measures on this label set are not reported stale by a no-op (`run_unchanged`)
                     "unchanged"       => noop)
end

# Did the correction rewrite no pixel? Only when the runner's counts were read (`counted`): a missing or
# unreadable result blob says nothing, so the labels are treated as changed — the composite re-measures
# and the run log keeps its `replaces`.
label_correction_noop(counted::Bool, metrics::AbstractDict)::Bool =
    counted && Int(get(metrics, "nPixelsRewritten", 0)) == 0
