# The frame-interval rule for per-frame timestamps — the Julia port of Python's `ims_meta`
# (`summarise_gaps`, `_rounded_uniform`, `steady_interval`, `deviating_frames`, `gap_timing`), for the
# OME per-plane `DeltaT` reader (`_delta_t_fallback`, delta_t.jl). Pinned to the Python by one
# hand-worked table, `app/test/golden/steady_interval.json` (`app/test/suite/steady_interval.jl` and
# `python/cecelia/tests/test_steady_interval_golden.py`): change both or neither.

"""
    _summarise_gaps(gaps; tol = DELTA_T_UNIFORM_TOL, resolution = 0.0) -> (interval, uniform, spread)

Port of `ims_meta.summarise_gaps` (Python): the median of `gaps` (the MEAN for stamps rounded to
`resolution` seconds), whether every gap is within `tol` of it (or, rounded, whether the stamps fit
one steady interval — `_rounded_uniform`), and the largest fractional deviation. `(nothing, false,
nothing)` for no gaps or a non-positive median. Pinned to the Python by
`app/test/golden/steady_interval.json` — change both or neither. Pure.
"""
function _summarise_gaps(gaps::AbstractVector{<:Real}; tol::Real = DELTA_T_UNIFORM_TOL,
                         resolution::Real = 0.0)
    isempty(gaps) && return (nothing, false, nothing)
    o = sort(Float64.(gaps)); n = length(o)
    med = isodd(n) ? o[n ÷ 2 + 1] : (o[n ÷ 2] + o[n ÷ 2 + 1]) / 2
    med > 0 || return (nothing, false, nothing)
    spread = maximum(abs(g - med) for g in gaps) / med
    if resolution > 0
        mean = foldl(+, Float64.(gaps)) / n       # left to right, as Python's `sum`
        return (mean, spread <= tol || _rounded_uniform(gaps, mean, tol, resolution), spread)
    end
    (med, spread <= tol, spread)
end

"""Port of `ims_meta._rounded_uniform`: whether stamps rounded to `resolution` could come from one
steady series, every true gap within `tol / 2` of `interval`. Pure."""
function _rounded_uniform(gaps, interval::Real, tol::Real, resolution::Real)::Bool
    lo_step, hi_step = interval * (1 - tol / 2), interval * (1 + tol / 2)
    lo, hi, at = 0.0, Float64(resolution), 0.0
    for g in gaps
        at += g
        lo, hi = max(lo + lo_step, at), min(hi + hi_step, at + resolution)
        lo > hi && return false
    end
    true
end

"""
    _steady_interval(gaps; tol, resolution) -> Union{NamedTuple, Nothing}

Port of `ims_meta.steady_interval` (Python; the definition lives in its docstring): an IRREGULAR
series' steady part as `(; interval, run = (start, stop), deviating)` — `run` the longest uniform run
of gaps (0-based, half-open), `deviating` the 0-based gap indices that don't fit — or `nothing` when
no interval covers more than half the gaps. Pinned to the Python by
`app/test/golden/steady_interval.json`. Pure.
"""
function _steady_interval(gaps::AbstractVector{<:Real}; tol::Real = DELTA_T_UNIFORM_TOL,
                          resolution::Real = 0.0)
    n = length(gaps)
    n < 2 && return nothing
    run_of(a, b) = _summarise_gaps(view(gaps, a+1:b); tol, resolution)   # gaps[a:b) 0-based
    # Maximal uniform runs by two pointers; the earliest start per stop is the longest run ending there.
    runs = Tuple{Int,Int,Float64}[]
    seen = Set{Int}()
    stop = 0
    for start in 0:n-2
        stop = max(stop, start + 1)
        while stop < n && run_of(start, stop + 1)[2]
            stop += 1
        end
        if stop - start >= 2 && !(stop in seen) && run_of(start, stop)[2]
            push!(seen, stop)
            push!(runs, (start, stop, run_of(start, stop)[1]))
        end
    end
    isempty(runs) && return nothing
    best = runs[1]           # the longest; the earliest on a tie
    for r in runs
        len, blen = r[2] - r[1], best[2] - best[1]
        (len > blen || (len == blen && r[1] < best[1])) && (best = r)
    end
    start, stop, interval = best
    covered = falses(n)
    for (a, b, other) in runs
        abs(other - interval) <= tol * interval || continue
        for i in a+1:b
            covered[i] |= abs(gaps[i] - interval) <= tol * interval + resolution
        end
    end
    2 * count(covered) <= n && return nothing
    deviating = [i - 1 for i in 1:n if !covered[i]]
    # all covered, yet irregular by the whole-series rule: flag the gaps outside the steady run
    isempty(deviating) && (deviating = [i for i in 0:n-1 if !(start <= i < stop)])
    (; interval, run = (start, stop), deviating)
end

"""Port of `ims_meta.deviating_frames`: 0-based gap indices → 0-based frame ranges `[first, last]`,
consecutive gaps merged. Pure."""
function _deviating_frames(deviating)::Vector{Vector{Int}}
    out = Vector{Int}[]
    for i in deviating
        !isempty(out) && out[end][2] == i ? (out[end][2] = i + 1) : push!(out, [i, i + 1])
    end
    out
end

"""
    _gap_timing(gaps; tol, resolution) -> Union{Dict{String,Any}, Nothing}

Port of `ims_meta.gap_timing` — the one rule for per-frame timestamps, same keys: uniform →
`TimeIncrement`, `uniform = true`, `spread`; irregular with a steady part (`_steady_interval`) →
its `TimeIncrement`, `uniform = false`, `spread`, `steadyFrames`, `irregularFrames`; irregular with
none → `uniform = false`, `spread`, `median`, `reason` and no `TimeIncrement`. `nothing` for no or
degenerate gaps. Pure.
"""
function _gap_timing(gaps::AbstractVector{<:Real}; tol::Real = DELTA_T_UNIFORM_TOL,
                     resolution::Real = 0.0)::Union{Dict{String,Any},Nothing}
    interval, uniform, spread = _summarise_gaps(gaps; tol, resolution)
    isnothing(interval) && return nothing
    uniform && return Dict{String,Any}("TimeIncrement" => interval, "uniform" => true, "spread" => spread)
    steady = _steady_interval(gaps; tol, resolution)
    isnothing(steady) && return Dict{String,Any}(
        "uniform" => false, "spread" => spread, "median" => interval,
        "reason" => "gaps vary by $(round(spread * 100; digits = 1))% — no steady interval")
    Dict{String,Any}("TimeIncrement" => steady.interval, "uniform" => false, "spread" => spread,
                     "steadyFrames" => collect(steady.run),
                     "irregularFrames" => _deviating_frames(steady.deviating))
end
