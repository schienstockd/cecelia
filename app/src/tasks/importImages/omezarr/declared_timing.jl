# The DECLARED frame-interval tier (Immunemap, import only) and how it ranks against the file's nominal
# step: whether a declaration was measured (`_declared_measured`), whether it agrees with the step within
# its stamps' rounding (`_declared_agrees`), and applying it (`_apply_declared_time_increment!`). Called
# from `_fill_source_time_increment!` (`source_timing.jl`).

"""
    _declared_measured(img_meta) -> Bool

Whether the declared interval was MEASURED (Immunemap timestamps) rather than a nominal frame rate:
`declaredTimeIncrement["measured"]`, or — for a declaration registered before that key existed — its
source naming timestamps (`immunemap_declared_interval`'s `"… (timestamps)"`). Pure.
"""
function _declared_measured(img_meta::AbstractDict)::Bool
    d = get(img_meta, "declaredTimeIncrement", nothing)
    d isa AbstractDict || return false
    m = get(d, "measured", nothing)
    m isa Bool && return m
    endswith(string(get(d, "source", "")), "(timestamps)")
end

"""
    _declared_irregular_throughout(img_meta) -> Bool

Whether the declaration says the measured timestamps are irregular with no steady part (`irregular =
true`, no `value`): there is no single interval, so a nominal one describes no stretch of the movie. Pure.
"""
function _declared_irregular_throughout(img_meta::AbstractDict)::Bool
    d = get(img_meta, "declaredTimeIncrement", nothing)
    d isa AbstractDict && get(d, "irregular", nothing) === true
end

"""
    _declared_agrees(img_meta, step, size_t) -> Bool

Whether a measured declared interval is consistent with the file's nominal `step` (seconds) within its
own `uncertainty` — `resolution / gaps`, the most a span of stamps rounded to `resolution` can be off
per frame (Immunemap stamps whole seconds, `immunemap.time_step_uncertainty`). Then the measurement
confirms the step rather than contradicting it, and the step is the more precise number. A declaration
registered before `uncertainty` existed gets the same bound from what it does carry: 1 s over its
steady part's gaps (`irregular.steadyFrames`), else over the `size_t - 1` gaps of the whole series.
`false` with no declaration or no bound. Pure.
"""
function _declared_agrees(img_meta::AbstractDict, step::Real, size_t::Integer)::Bool
    d = get(img_meta, "declaredTimeIncrement", nothing)
    d isa AbstractDict || return false
    v, u = get(d, "value", nothing), get(d, "uncertainty", nothing)
    if !(u isa Real)
        steady = get(something(get(d, "irregular", nothing), Dict()), "steadyFrames", nothing)
        gaps = (steady isa AbstractVector && length(steady) == 2) ? steady[2] - steady[1] : size_t - 1
        u = gaps > 0 ? 1.0 / gaps : nothing
    end
    (v isa Real && u isa Real && u > 0) || return false
    abs(v - step) < u
end

"""
    _apply_declared_time_increment!(zarr_meta, img_meta; on_log) -> Bool

A frame interval DECLARED at registration by whoever published the data, for a source that carries
no measured timing of its own (Imaris files often have none). `img_meta["declaredTimeIncrement"]` is
`{"value", "unit", "source", "measured", "uncertainty"}` — set today only by Import from Immunemap, from the
acquisition's timestamps (`measured`) or frame rate, or with no `value` when the timestamps have no
single interval (`_declared_irregular_throughout`; nothing to apply). Applies only when nothing measured was read from
the store or the file; a measured declaration also outranks the file's nominal step
(`_fill_source_time_increment!`). Records the source as `TimeIncrementDeclared` (cleared on re-import with the other
derived keys) so the image says where its interval came from. Pure — no IO.
"""
function _apply_declared_time_increment!(zarr_meta::Dict{String,Any}, img_meta::AbstractDict;
                                         on_log::Function = _ -> nothing)::Bool
    d = get(img_meta, "declaredTimeIncrement", nothing)
    d isa AbstractDict || return false
    v = get(d, "value", nothing)
    (v isa Real && v > 0) || return false
    unit = string(get(d, "unit", "second"))
    zarr_meta["TimeIncrement"]         = Float64(v)
    zarr_meta["TimeIncrementUnit"]     = unit
    zarr_meta["TimeIncrementDeclared"] = string(get(d, "source", "declared at registration"))
    on_log("[INFO] Frame interval $(Float64(v)) $unit from $(zarr_meta["TimeIncrementDeclared"]) — " *
           "the file has none")
    # Declared from irregular timestamps' steady part (Immunemap `timeStepsSteady`): flag the rest.
    irr = _irregular_marker(get(d, "irregular", nothing))
    if !isnothing(irr)
        zarr_meta["TimeIncrementIrregular"] = irr
        on_log(_irregular_interval_log(irr))
    end
    true
end
