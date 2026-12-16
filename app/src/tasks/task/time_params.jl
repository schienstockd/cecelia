# Time params: settings entered in minutes (`"unit": "min"`) or as a speed (`"unit": "um/min"`) that a
# task runs as frames, converted per image at its own frame interval. One converter, so every task
# rounds, floors, caps and honours a pre-minutes saved value the same way.
# Design + decisions: docs/todo/TIME_PARAMS_PLAN.md; field reference: docs/MODULES.md → *Time params*.

# What a duration counts once it is frames — each changes the conversion (`time_param_frames`):
#   "interval" — a frame difference (btrack's time threshold: 1 ≤ Δt ≤ n)            n = frames_in
#   "missed"   — consecutive unobserved frames (btrack's max_lost: a gap of g intervals is g − 1 missed)
#   "points"   — a count of detections; N points span N − 1 intervals
const TIME_AS = ("interval", "missed", "points")

# A param of `task`'s spec by key, sections and groups included; `nothing` when none declares it.
function _spec_param(task::CciaTask, key::AbstractString)::Union{Dict{String,Any},Nothing}
    spec = _task_spec(task)
    spec === nothing && return nothing
    find(ps) = begin
        for p in ps
            p isa AbstractDict || continue
            string(get(p, "type", "")) in ("section", "group") &&
                ((hit = find(get(p, "params", []))) === nothing || return hit; continue)
            string(get(p, "key", "")) == key && return p
        end
        nothing
    end
    find(get(spec, "params", []))
end

# "15 s" / "2 min" — a frame interval given in minutes, for log lines.
_interval_label(time_step::Real) =
    time_step < 1 ? "$(round(time_step * 60; digits = 2) |> _trim_num) s" : "$(_trim_num(round(time_step; digits = 3))) min"
_trim_num(x::Real) = isinteger(x) ? string(Int(x)) : string(x)

_param_number(params::AbstractDict, key::AbstractString, default) =
    (v = get(params, key, default); v isa Real ? Float64(v) : something(tryparse(Float64, string(v)), Float64(default)))

"""
    time_param_frames(task_or_spec, key, params, time_step) -> (; frames::Int, note::String)

The frame count a `"unit": "min"` param runs with on an image `time_step` min/frame apart.

- A value saved before the param was in minutes — under the spec's `framesKey` — runs **as stored**,
  in frames: a chain node or history re-run gives the frame count it gave before, on every image.
- Otherwise the minutes value (or the spec default) becomes whole intervals (`frames_in`, rounded down),
  adjusted by the spec's `timeAs`, then held to `minFrames` (the fewest the setting means anything at)
  and `maxFrames` (the most the tool accepts).

`note` is the log line: the minutes, the frames, the interval, and any floor or cap that applied.
"""
function time_param_frames(task::CciaTask, key::AbstractString, params::AbstractDict, time_step::Real)
    p = _spec_param(task, key)
    p === nothing && throw(ArgumentError("$(typeof(task)) declares no param '$key'"))
    time_param_frames(p, params, time_step)
end

function time_param_frames(p::AbstractDict, params::AbstractDict, time_step::Real)
    key   = string(p["key"])
    label = string(get(p, "label", key))
    lo    = get(p, "minFrames", nothing)
    hi    = get(p, "maxFrames", nothing)
    old   = get(p, "framesKey", nothing)
    if old !== nothing && haskey(params, string(old))
        n = round(Int, _param_number(params, string(old), 0))
        capped = hi !== nothing && n > hi
        capped && (n = Int(hi))
        return (; frames = n,
                  note = "$label: $n frames (saved as `$old` before it was in minutes)" *
                         (capped ? " — capped at $hi" : ""))
    end
    minutes = _param_number(params, key, get(p, "default", 0))
    kind = string(get(p, "timeAs", "interval"))
    kind in TIME_AS || throw(ArgumentError("'$key': timeAs \"$kind\" is not one of $(TIME_AS)"))
    n = frames_in(minutes, time_step)
    n = kind == "missed" ? max(n - 1, 0) : kind == "points" ? n + 1 : n
    tag = ""
    lo !== nothing && n < lo && (n = Int(lo); tag = " — raised to the floor of $lo")
    hi !== nothing && n > hi && (n = Int(hi); tag = " — capped at $hi")
    (; frames = n,
       note = "$label: $(_trim_num(minutes)) min → $n frames at $(_interval_label(time_step))/frame$tag")
end

"""
    speed_param_distance(task_or_spec, key, params, time_step) -> (; distance::Float64, note::String)

The per-frame distance (µm) a `"unit": "um/min"` param allows on an image `time_step` min/frame apart:
speed × interval. A value saved before the param was a speed — under the spec's `framesKey`, µm per
frame — runs as stored.
"""
function speed_param_distance(task::CciaTask, key::AbstractString, params::AbstractDict, time_step::Real)
    p = _spec_param(task, key)
    p === nothing && throw(ArgumentError("$(typeof(task)) declares no param '$key'"))
    speed_param_distance(p, params, time_step)
end

function speed_param_distance(p::AbstractDict, params::AbstractDict, time_step::Real)
    key   = string(p["key"])
    label = string(get(p, "label", key))
    old   = get(p, "framesKey", nothing)
    if old !== nothing && haskey(params, string(old))
        d = _param_number(params, string(old), 0)
        return (; distance = d, note = "$label: $(_trim_num(d)) µm/frame (saved as `$old` before it was a speed)")
    end
    speed = _param_number(params, key, get(p, "default", 0))
    d = speed * time_step
    (; distance = d,
       note = "$label: $(_trim_num(speed)) µm/min → $(_trim_num(round(d; digits = 2))) µm/frame at $(_interval_label(time_step))/frame")
end
