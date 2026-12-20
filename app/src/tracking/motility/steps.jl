# steps.jl — the step table of one track, and the per-cell values read off it.
#
# Definitions: docs/TRACKING.md → *Track measure definitions* (Notation; Per-step values). Step `i`
# is `sᵢ = pᵢ₊₁ − pᵢ`; every per-track measure (`measures.jl`) and per-cell value here derives from
# the same steps, so 2D-vs-3D is decided once, by the columns of `Track.coords`.

using LinearAlgebra: norm

"""
    StepTable

The `n − 1` steps of a track with `n` positions in `d` dimensions: `vectors` (`(n−1) × d`, row `i`
is `sᵢ = pᵢ₊₁ − pᵢ`), their Euclidean `lengths`, time deltas `dt` (`tᵢ₊₁ − tᵢ`) and `gap`: true where
the step is not one frame long — it bridges a missing frame, or joins two positions at one frame. A
track with fewer than two positions has an empty table.
"""
struct StepTable
    vectors::Matrix{Float64}
    lengths::Vector{Float64}
    dt::Vector{Float64}
    gap::BitVector
end

# A step is not one frame long when its time differs from the frame interval by more than the relative
# tolerance (`t` is frame × interval in floating point): longer bridges a missing frame, shorter joins
# two positions at one frame. An unknown interval (NaN, or not positive) marks no step.
_is_gap_step(dt::Real, frame_interval::Real)::Bool =
    isfinite(frame_interval) && frame_interval > 0 &&
    abs(dt - frame_interval) > frame_interval * _FRAME_TOL

"""
    step_table(tr::Track) -> StepTable

The steps of `tr` (docs/TRACKING.md → *Track measure definitions*, Notation).
"""
function step_table(tr::Track)::StepTable
    n, d = size(tr.coords)
    m = max(n - 1, 0)
    vectors = Matrix{Float64}(undef, m, d)
    lengths = Vector{Float64}(undef, m)
    dt = Vector{Float64}(undef, m)
    gap = falses(m)
    @inbounds for i in 1:m
        s2 = 0.0
        for j in 1:d
            v = tr.coords[i + 1, j] - tr.coords[i, j]
            vectors[i, j] = v
            s2 += v * v
        end
        lengths[i] = sqrt(s2)
        dt[i] = tr.t[i + 1] - tr.t[i]
        gap[i] = _is_gap_step(dt[i], tr.frame_interval)
    end
    StepTable(vectors, lengths, dt, gap)
end

n_step_rows(st::StepTable) = length(st.lengths)

"""
    vec_angle(a, b) -> Float64

The angle between vectors `a` and `b` in radians, `acos(clamp(â · b̂, −1, 1))` with `â = a/|a|`;
`NaN` when either has zero length. docs/TRACKING.md → *Track measure definitions* (Notation); the
turning-angle convention of Beltman et al. 2009, doi:10.1038/nri2638.
"""
function vec_angle(a::AbstractVector{<:Real}, b::AbstractVector{<:Real})::Float64
    na = norm(a); nb = norm(b)
    (na == 0 || nb == 0) && return NaN
    c = 0.0
    @inbounds for j in eachindex(a, b)
        c += (a[j] / na) * (b[j] / nb)
    end
    acos(clamp(c, -1.0, 1.0))
end

# The angle between steps `i` and `k` of a table, in radians (NaN when either has zero length).
function _step_angle(st::StepTable, i::Int, k::Int)::Float64
    (st.lengths[i] == 0 || st.lengths[k] == 0) && return NaN
    c = 0.0
    @inbounds for j in axes(st.vectors, 2)
        c += (st.vectors[i, j] / st.lengths[i]) * (st.vectors[k, j] / st.lengths[k])
    end
    acos(clamp(c, -1.0, 1.0))
end

_vec_angle_deg(a, b) = rad2deg(vec_angle(a, b))

# The turn between consecutive steps `i` and `i + 1`, in radians: NaN when either has zero length or is
# not one frame long (a turn across a gap is measured over another time than one frame interval).
_turn_angle(st::StepTable, i::Int)::Float64 =
    (st.gap[i] || st.gap[i + 1]) ? NaN : _step_angle(st, i, i + 1)

"""
    step_speeds(tr::Track) -> Vector{Float64}

`live.cell.speed`: one value per position, belonging to the cell where the step ends. Entry 1 is
`NaN`; entry `i ≥ 2` is `|sᵢ₋₁| / (tᵢ − tᵢ₋₁)`, `NaN` when the two times are equal. A missing frame
lengthens the time delta, so speed across a gap is distance over real time. docs/TRACKING.md →
*Track measure definitions* (Per-step values); Beltman et al. 2009, doi:10.1038/nri2638.
"""
function step_speeds(tr::Track)::Vector{Float64}
    st = step_table(tr)
    out = fill(NaN, n_steps(tr))
    for i in 1:n_step_rows(st)
        st.dt[i] == 0 || (out[i + 1] = st.lengths[i] / st.dt[i])
    end
    out
end

"""
    step_turning_angles(tr::Track) -> Vector{Float64}

`live.cell.angle`, degrees: one value per position. Entries 1 and 2 are `NaN`; entry `i ≥ 3` is the
angle between `sᵢ₋₂` and `sᵢ₋₁` — the turn made at cell `i − 1`, given to cell `i` so it lines up with
the step ending there. `NaN` when either step has zero length or is not one frame long (it bridges
a missing frame, or joins two positions at one frame).
docs/TRACKING.md → *Track measure definitions* (Per-step values); Beltman et al. 2009,
doi:10.1038/nri2638.
"""
function step_turning_angles(tr::Track)::Vector{Float64}
    st = step_table(tr)
    out = fill(NaN, n_steps(tr))
    for i in 3:n_steps(tr)
        out[i] = rad2deg(_turn_angle(st, i - 2))
    end
    out
end

# ── Steps of a time-sorted path (the ensemble diagnostics) ──────────────────────
#
# A path is one value of `_track_paths` (`track_correction.jl`): `(frame, position)` tuples sorted by
# frame. Two positions are consecutive when their frames differ by 1, to `_FRAME_TOL`.

const _FRAME_TOL = 1e-6

_frames_apart(f1::Real, f2::Real, k::Real)::Bool = abs(f2 - f1 - k) <= _FRAME_TOL

"""The steps between consecutive positions of a path, in time order: `(start frame, start position,
step vector)`."""
function _consecutive_steps(path::AbstractVector)
    out = Tuple{Float64,Vector{Float64},Vector{Float64}}[]
    for i in 1:(length(path) - 1)
        (f1, p1) = path[i]; (f2, p2) = path[i + 1]
        _frames_apart(f1, f2, 1) && push!(out, (f1, p1, p2 .- p1))
    end
    out
end

"""For each position of a time-sorted path, the index of its contiguous run: a run continues while
each position is exactly one frame after the one before it, so a missing frame or two positions at
one frame start a new run."""
function _contiguous_runs(path::AbstractVector)::Vector{Int}
    run = ones(Int, length(path))
    for i in 2:length(path)
        run[i] = run[i - 1] + (_frames_apart(path[i - 1][1], path[i][1], 1) ? 0 : 1)
    end
    run
end
