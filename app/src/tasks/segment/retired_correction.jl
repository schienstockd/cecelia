# retired_correction.jl — the correction cockpit's label tasks, which no longer run.
#
# Cells are corrected in the viewer's Edit mode, whose *Update measures* (`segment.update_measures`)
# writes the edits into the mask. A project corrected before that still names these tasks in its run
# logs and saved chains, so they stay registered with their specs: the name, the label set and the
# in-place rewrite of an old run are read from there (run log, Methods, staleness). Running one is
# refused before it touches anything, so a saved chain says why instead of "unknown task".
# QC-EXEMPT: nothing runs.

"""A label task of the retired correction cockpit. `F` is its fun name: a spec is found by task TYPE."""
struct RetiredLabelCorrection{F} <: CciaTask end

const RETIRED_LABEL_CORRECTION_MSG =
    "Correcting labels as a task was removed. Correct cells in the viewer's Edit mode, then press Update measures."

for (fn, spec) in (("segment.correct", "correct.json"),
                   ("segment.correct_carryover_snapshot", "carry_over_snapshot.json"),
                   ("segment.correct_carryover_restore", "carry_over_restore.json"))
    register_builtin_task!(fn, RetiredLabelCorrection{Symbol(fn)}(); spec = joinpath(@__DIR__, spec))
end

# `segment.correct_measures` (a composite of these) is refused by its first step.
validate_params(::RetiredLabelCorrection, ::Dict{String,Any}; kwargs...) =
    throw(ParamValidationError(RETIRED_LABEL_CORRECTION_MSG))

function _run_task(::RetiredLabelCorrection, ::CciaImage, ::Dict{String,Any};
                   on_log::Function = println, kwargs...)
    on_log("[ERROR] " * RETIRED_LABEL_CORRECTION_MSG)
    nothing
end
