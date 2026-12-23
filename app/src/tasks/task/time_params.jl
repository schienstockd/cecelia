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

# ── Values saved before a setting was in minutes (`framesKey`) ───────────────────────────────────
#
# Each setting says for itself how it runs: from its old key when the record holds one, else in minutes.
# A record saved before the change left some old settings out (Advanced ones, µm defaults), which ran at
# the OLD default: `complete_old_frames!` writes those down as `OLD_DEFAULT`, so from then on an edit or
# a run override of one setting cannot move another. Such a record is a chain without the
# `timeInMinutes` stamp (chain/persistence.jl), or any that holds old keys and none of the new ones.

# An old key's value meaning "the default it had then": `framesDefault`, a radius scaled to the image.
const OLD_DEFAULT = "old-default"

# The old setting behind param `p`, as a spec of its own: µm per frame for a speed (so its default
# scales with the image, as it did), a frame count for a duration. Sign-only bounds, like any unit.
_old_frames_spec(p::AbstractDict)::Dict{String,Any} = Dict{String,Any}(
    "key" => string(p["framesKey"]), "label" => string(p["framesKey"]), "type" => "float", "min" => 1,
    "unit" => get(p, "unit", "") == "um/min" ? "um" : "min", "step" => 1,
    "default" => get(p, "framesDefault", nothing))

# Every param of `spec` that names an old key, sections included.
function _frames_params(spec)::Vector{Any}
    out = Any[]
    walk(ps) = for p in something(ps, Any[])
        p isa AbstractDict || continue
        get(p, "framesKey", nothing) === nothing || push!(out, p)
        get(p, "type", "") == "section" && walk(get(p, "params", nothing))
    end
    spec === nothing || walk(get(spec, "params", nothing))
    out
end

"""
    _fill_old_frames(spec, params; um_scale, only) -> (params, held)

Flat `params` with each `OLD_DEFAULT` replaced by that old default, after completing a caller's record
in frames (a REPL script's `maxLost` alone ran the other old defaults). `held` = the settings that run from
an old key, whose minutes default must not be filled in beside it. `um_scale = nothing` (no image in
hand) leaves an old µm default out, as `_apply_spec_defaults` does.
"""
function _fill_old_frames(spec, params::Dict{String,Any}; um_scale::Union{Real,Nothing} = 1.0,
                          only::Function = _ -> true)
    held = Set{String}(); out = params
    omitted = _omitted_old_frames((spec,), params)
    isempty(omitted) || (out = merge(params, Dict{String,Any}(k => OLD_DEFAULT for k in omitted)))
    for p in _frames_params(spec)
        old = _old_frames_spec(p); fk = old["key"]
        haskey(out, fk) || continue
        push!(held, string(p["key"]))
        (out[fk] == OLD_DEFAULT && only(old)) || continue
        out === params && (out = copy(params))
        um_scale === nothing && _scales_with_image(old) ? delete!(out, fk) :
            (out[fk] = _scaled_default(old, old["default"], something(um_scale, 1.0)))
    end
    out, held
end

"""
    complete_old_frames!(params, task; unstamped = false) -> Bool

Write `OLD_DEFAULT` for every old key a record from before the change left out; whether anything changed.
From before: it holds an old key and no new one — or, in an `unstamped` chain, any unless it holds only
new ones (a node added since). A setting it holds in minutes stays.
"""
function complete_old_frames!(params::AbstractDict, task::CciaTask; unstamped::Bool = false)::Bool
    flat = _flatten_sections(task, Dict{String,Any}(string(k) => v for (k, v) in params))
    todo = _omitted_old_frames(_task_specs(task), flat; unstamped)
    foreach(k -> params[k] = OLD_DEFAULT, todo)
    !isempty(todo)
end

# The old keys flat `params` left out, when it is from before the change (`complete_old_frames!`).
function _omitted_old_frames(specs, params::AbstractDict; unstamped::Bool = false)::Vector{String}
    ps = Any[p for sp in specs for p in _frames_params(sp)]
    old, new = any(p -> haskey(params, _time_keys(p)[1]), ps), any(p -> haskey(params, _time_keys(p)[2]), ps)
    (unstamped ? old || !new : old && !new) || return String[]
    [_time_keys(p)[1] for p in ps if !_holds_time(params, p)]
end

# A time setting's two spellings: (its old key in frames, its key in minutes).
_time_keys(p::AbstractDict)::Tuple{String,String} = (string(p["framesKey"]), string(p["key"]))
# Does flat `params` set it, in either?
_holds_time(params::AbstractDict, p::AbstractDict)::Bool = any(k -> haskey(params, k), _time_keys(p))

# A task's specs, a composite's steps first.
_task_specs(task::CciaTask)::Vector{Any} =
    task isa CompositeTask ? push!(Any[_task_spec(s) for s in _composite_steps(task)], _task_spec(task)) : Any[_task_spec(task)]

# `params` (a node's stored bag) with every time setting it leaves out written down in the unit it runs
# in — `OLD_DEFAULT` in a record saved in frames, else the minutes default — so merging an override in
# one unit cannot change what the settings beside it mean.
function _settle_frames(task::CciaTask, params::Dict{String,Any})::Dict{String,Any}
    out = copy(params)
    complete_old_frames!(out, task)
    flat = _flatten_sections(task, out)
    for sp in _task_specs(task), p in _frames_params(sp)
        _holds_time(flat, p) && continue
        haskey(p, "default") && (out[string(p["key"])] = p["default"])
    end
    out
end

# Does `ov` set a time setting, in frames or in minutes?
function _names_time_setting(task::CciaTask, ov::Dict{String,Any})::Bool
    flat = _flatten_sections(task, ov)
    any(_holds_time(flat, p) for sp in _task_specs(task) for p in _frames_params(sp))
end

# `params` (a node's stored bag, sections maybe nested) less every time setting `given` sets, under
# both its keys. An old key wins over minutes, and a flat value over one nested in its section, so a
# value left behind in either form would make the override do nothing.
function _drop_overridden_frames(task::CciaTask, params::Dict{String,Any}, given::AbstractDict)::Dict{String,Any}
    set = _flatten_sections(task, Dict{String,Any}(string(k) => v for (k, v) in given))
    drop = Set{String}(k for sp in _task_specs(task) for p in _frames_params(sp) if _holds_time(set, p)
                       for k in _time_keys(p))
    isempty(drop) && return params
    keep(d) = Dict{String,Any}(string(k) => v for (k, v) in d if !(string(k) in drop))
    Dict{String,Any}(k => (v isa AbstractDict ? keep(v) : v) for (k, v) in keep(params))
end

# A typed params struct with the frame fields a run converted: `p` as it is but for `kw`.
_with_frames(p; kw...) = typeof(p)(; (k => getfield(p, k) for k in fieldnames(typeof(p)))..., kw...)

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
        n = round(Int, _param_number(params, string(old), something(get(p, "framesDefault", nothing), 0)))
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
frame — runs as stored, and `stored` says so: a caller that applies a minimum to the speed's distance
(Bayesian tracking's `minSearchRadius`) leaves a stored one as it was.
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
        d = _param_number(params, string(old), something(get(p, "framesDefault", nothing), 0))
        return (; distance = d, stored = true,
                  note = "$label: $(_trim_num(d)) µm/frame (saved as `$old` before it was a speed)")
    end
    speed = _param_number(params, key, get(p, "default", 0))
    d = speed * time_step
    (; distance = d, stored = false,
       note = "$label: $(_trim_num(speed)) µm/min → $(_trim_num(round(d; digits = 2))) µm/frame at $(_interval_label(time_step))/frame")
end
