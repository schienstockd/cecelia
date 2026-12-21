# measures.jl — the per-track motility measures (`live.track.*`).
#
# Definitions, units and every "can't compute" value: docs/TRACKING.md → *Track measure definitions*
# (Per-track measures). The methods are those surveyed by Beltman, Marée & de Boer 2009
# (doi:10.1038/nri2638) and implemented in celltrackR (Wortel et al. 2021,
# doi:10.1016/j.immuno.2021.100003); asphericity is Rudnick & Gaspari 1986
# (doi:10.1088/0305-4470/19/4/004).

using LinearAlgebra: Symmetric, eigvals
using Statistics: cov, mean

_disp_from_first(tr::Track, i::Int)::Float64 =
    sqrt(sum(j -> (tr.coords[i, j] - tr.coords[1, j])^2, axes(tr.coords, 2); init = 0.0))

"""
    track_length(tr::Track) -> Float64

`trackLength`: the path length `Σ|sᵢ|` (µm). `NaN` with no positions, 0 with one.
docs/TRACKING.md → *Track measure definitions*; Beltman et al. 2009, doi:10.1038/nri2638.
"""
function track_length(tr::Track)::Float64
    n_steps(tr) == 0 && return NaN
    sum(step_table(tr).lengths; init = 0.0)
end

"""
    track_duration(tr::Track) -> Float64

`duration`: `tₙ − t₁`, in the track's time unit. 0 for one position, `NaN` for none.
docs/TRACKING.md → *Track measure definitions*; Beltman et al. 2009, doi:10.1038/nri2638.
"""
track_duration(tr::Track)::Float64 = n_steps(tr) == 0 ? NaN : tr.t[end] - tr.t[1]

"""
    track_speed(tr::Track) -> Float64

`speed`: trackLength / duration. `NaN` when the duration is 0 (under two positions, or repeated
timestamps) or unknown (no positions). docs/TRACKING.md → *Track measure definitions*; Beltman et
al. 2009, doi:10.1038/nri2638.
"""
function track_speed(tr::Track)::Float64
    d = track_duration(tr)
    (isnan(d) || d == 0) ? NaN : track_length(tr) / d
end

"""
    track_displacement(tr::Track) -> Float64

`displacement`: `|pₙ − p₁|` (µm). 0 for one position, `NaN` for none.
docs/TRACKING.md → *Track measure definitions*; Beltman et al. 2009, doi:10.1038/nri2638.
"""
track_displacement(tr::Track)::Float64 =
    n_steps(tr) == 0 ? NaN : _disp_from_first(tr, n_steps(tr))

"""
    max_displacement(tr::Track) -> Float64

The largest distance from the first position, `maxᵢ |pᵢ − p₁|` (µm). 0 for one position, `NaN`
for none. docs/TRACKING.md → *Track measure definitions*; Wortel et al. 2021,
doi:10.1016/j.immuno.2021.100003.
"""
function max_displacement(tr::Track)::Float64
    n_steps(tr) == 0 && return NaN
    m = 0.0
    for i in 2:n_steps(tr)
        m = max(m, _disp_from_first(tr, i))
    end
    m
end

"""
    track_straightness(tr::Track) -> Float64

`straightness`: displacement / trackLength — Beltman et al. 2009's meandering index
(doi:10.1038/nri2638). `NaN` with no positions and when trackLength is 0 (one position, or a cell
that never moved: 0/0 has no straightness). docs/TRACKING.md → *Track measure definitions*.
"""
function track_straightness(tr::Track)::Float64
    n_steps(tr) == 0 && return NaN
    len = track_length(tr)
    len == 0 ? NaN : track_displacement(tr) / len
end

"""
    track_displacement_ratio(tr::Track) -> Float64

`displacementRatio`: displacement / maxDisplacement. `NaN` with no positions or when
maxDisplacement is 0. docs/TRACKING.md → *Track measure definitions*; Wortel et al. 2021,
doi:10.1016/j.immuno.2021.100003.
"""
function track_displacement_ratio(tr::Track)::Float64
    n_steps(tr) == 0 && return NaN
    m = max_displacement(tr)
    m == 0 ? NaN : track_displacement(tr) / m
end

"""
    track_outreach_ratio(tr::Track) -> Float64

`outreachRatio`: maxDisplacement / trackLength. `NaN` with no positions or when trackLength is 0.
docs/TRACKING.md → *Track measure definitions*; Wortel et al. 2021, doi:10.1016/j.immuno.2021.100003.
"""
function track_outreach_ratio(tr::Track)::Float64
    n_steps(tr) == 0 && return NaN
    len = track_length(tr)
    len == 0 ? NaN : max_displacement(tr) / len
end

"""
    track_overall_angle(tr::Track) -> Float64

`overallAngle`, degrees: the angle between the first and the last step, `angle(s₁, sₙ₋₁)`. `NaN`
under three positions (one step has nothing to turn from) and when either step has zero length.
docs/TRACKING.md → *Track measure definitions*; Beltman et al. 2009, doi:10.1038/nri2638.
"""
function track_overall_angle(tr::Track)::Float64
    n = n_steps(tr)
    n < 3 && return NaN
    rad2deg(_step_angle(step_table(tr), 1, n - 1))
end

"""
    track_mean_turning_angle(tr::Track) -> Float64

`meanTurningAngle`, degrees: the mean of `angle(sᵢ, sᵢ₊₁)` over `i = 1 … n−2`, taken in radians and
converted to degrees. Angles at a zero-length step or a step that is not one frame long (`NaN`) are
left out; `NaN` when every angle is `NaN`, or under three positions. docs/TRACKING.md → *Track
measure definitions*; Beltman et al. 2009, doi:10.1038/nri2638.
"""
function track_mean_turning_angle(tr::Track)::Float64
    n = n_steps(tr)
    n < 3 && return NaN
    st = step_table(tr)
    s = 0.0; k = 0
    for i in 1:(n - 2)
        a = _turn_angle(st, i)
        isnan(a) && continue
        s += a; k += 1
    end
    k == 0 ? NaN : rad2deg(s / k)
end

"""
    track_asphericity(tr::Track) -> Float64

`asphericity`: `Σⱼ(λⱼ − λ̄)² / (d(d−1)λ̄²)` over the eigenvalues `λ` of the sample covariance
(`n − 1` denominator) of the positions, `λ̄` their mean — Rudnick & Gaspari 1986,
doi:10.1088/0305-4470/19/4/004. 0 for an isotropic cloud, 1 for points on a line (so 1 for two
distinct positions). `NaN` for a one-dimensional track, for one position (no covariance), and when
`λ̄ = 0` (no spread).
docs/TRACKING.md → *Track measure definitions*.
"""
function track_asphericity(tr::Track)::Float64
    d = size(tr.coords, 2)
    (d == 1 || n_steps(tr) < 2) && return NaN
    λ = eigvals(Symmetric(cov(tr.coords)))
    λ̄ = mean(λ)
    λ̄ == 0 && return NaN
    sum(l -> (l - λ̄)^2, λ) / (d * (d - 1) * λ̄^2)
end
