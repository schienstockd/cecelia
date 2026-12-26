# ── waiting_edits — which runs may not start while hand edits wait in the log ────────────────────
#
# Edits drawn or linked in the viewer wait in a log until *Update measures* (`label_edits.jl`). A run that replaces the
# tracks would leave them on tracks that are gone, so the scheduler asks here before it starts a job, and the viewer
# asks which of these runs is on before it saves a track edit. docs/todo/TRACK_DIRECT_PLAN.md → *Refusals*.

# The segmentation whose tracks a run replaces, and whether it does so by measuring the cells again; `nothing` for
# any other run. A tracker is known by the population it makes, so a custom one counts too. Not a run that writes
# the mask as well: the edits then belong to a mask that is gone, which `label_edits_match` tells.
function _tracks_replaced(fn::AbstractString, params::Dict{String,Any})::Union{Tuple{String,Bool},Nothing}
    leaves = _history_leaves(String(fn))
    (leaves === nothing || run_writes_pixels(fn, params, leaves) !== nothing) && return nothing
    steps = _run_step_funs(fn)
    tracks = "tracking.correct" in steps || any(l -> l.yields == "_tracked", values(leaves))
    (tracks || "segment.measureLabels" in steps) || return nothing
    first(_run_output_identity(fn, params, leaves)), !tracks
end

"""
    track_task_running(img, value_name) -> Bool

Is a running task replacing the tracks of `value_name`: tracking them, correcting them, or measuring the cells again?
"""
track_task_running(img::CciaImage, value_name::AbstractString)::Bool =
    any(_running_entries(img)) do e
        hit = _tracks_replaced(_rl_str(e, "fun"), run_log_row(e).params)
        hit !== nothing && first(hit) == value_name
    end

"""
    waiting_edits_refusal(img, value_name; measuring = false) -> Union{String,Nothing}

Why the tracks of `value_name` can't be replaced now, worded for the user, or `nothing`. Any edit that waits is a
reason. For `measuring` its cells again only one made on the present tracks is: that run drops them, but keeps the
outlines. No exception for a table that no longer matches the mask: a track edit is only accepted when they match, and
a mask written since leaves the log behind (`label_edits_match`).
"""
function waiting_edits_refusal(img::CciaImage, value_name::AbstractString; measuring::Bool = false)::Union{String,Nothing}
    st, store = load_label_edits(img._dir, value_name), img_labels_path(img, value_name)
    (st === nothing || isempty(st.edits) || !label_edits_match(st, store)) && return nothing
    n = length(st.edits)
    if measuring
        frame = any(e -> e.track !== nothing, st.edits) ? load_track_frame(img_label_props_path(img, value_name)) : nothing
        frame === nothing && return nothing
        stamp = track_stamp(frame)
        n = count(e -> e.track !== nothing && e.track.stamp == stamp, st.edits)
        n == 0 && return nothing
    end
    "'$value_name' has $n $(measuring ? "track edit" : "edit")$(n == 1 ? "" : "s") waiting in the viewer. " *
        "In its Edit mode, press Update measures or undo $(n == 1 ? "it" : "them") first."
end

"""As `waiting_edits_refusal`, for a run of `fun_name` with `params`."""
function waiting_edits_refusal(img::CciaImage, fun_name::AbstractString, params::Dict{String,Any})::Union{String,Nothing}
    hit = _tracks_replaced(fun_name, params)
    hit === nothing ? nothing : waiting_edits_refusal(img, first(hit); measuring = last(hit))
end
