# Ported from celltrackR (Wortel et al. 2021, ImmunoInformatics 1–2:100003,
# doi:10.1016/j.immuno.2021.100003; https://github.com/ingewortel/celltrackR), which is GPL-2 only.
# This directory holds ONLY code derived from celltrackR, and is being replaced by a clean-room
# rewrite (docs/todo/MOTILITY_REWRITE_PLAN.md). Do not add to it; do not read it if you are
# implementing the rewrite.
#
# The ensemble diagnostics: mean squared displacement, velocity autocorrelation, step angle to a
# boundary plane, and the whole-field drift test. Their constants and the roll-up that reads them are
# in tracking/track_diagnostics.jl.

using HypothesisTests: OneSampleHotellingT2Test, pvalue

# ── Mean squared displacement ──────────────────────────────────────────────────

"""
    track_msd(df, spatial; max_lag = 10) -> (lag, msd, sem, n)

Mean squared displacement against time lag, in µm² against FRAMES (the caller multiplies the lag by
the frame interval — this file never guesses a time unit).

Ports celltrackR's `aggregate(tracks, squareDisplacement, subtrack.length = 1:max_lag)`: every
OVERLAPPING pair of positions `lag` frames apart in every track contributes, which is what makes the
estimate usable on the short tracks real movies produce.

**A time gap is not a lag.** celltrackR's subtracks are contiguous by construction; our tables are
not — btrack leaves a track's frames non-consecutive when a detection drops out, and indexing by
position would then average a 1-frame displacement together with a 4-frame one and quietly flatten the
curve. Only pairs whose FRAME difference equals the lag are counted.

Returns empty vectors when nothing is tracked. `sem` is `NaN` where a lag has fewer than two samples.
"""
function track_msd(df::DataFrame, spatial::Vector{String}; max_lag::Int = 10)
    max_lag = max(max_lag, 1)
    sums = zeros(Float64, max_lag)
    sqs  = zeros(Float64, max_lag)
    ns   = zeros(Int, max_lag)

    for (_, p) in _track_paths(df, spatial)
        np = length(p)
        for lag in 1:min(max_lag, np - 1), i in 1:(np - lag)
            isapprox(p[i + lag][1] - p[i][1], Float64(lag); atol = 1e-6) || continue
            d2 = sum((p[i + lag][2] .- p[i][2]) .^ 2)
            sums[lag] += d2
            sqs[lag]  += d2^2
            ns[lag]   += 1
        end
    end

    keep = findall(>(0), ns)
    lag  = Float64.(keep)
    msd  = [sums[k] / ns[k] for k in keep]
    sem  = [_sem_from_moments(sums[k], sqs[k], ns[k]) for k in keep]
    (lag = lag, msd = msd, sem = sem, n = ns[keep])
end

# ── Velocity autocorrelation ───────────────────────────────────────────────────

"""
    track_autocorrelation(df, spatial; max_lag = 10) -> (lag, acor, sem, n)

Directional persistence: the mean cosine between two steps of the same track `lag` steps apart, for
`lag = 0, 1, …`. Ports celltrackR's `aggregate(tracks, overallNormDot, …)`, which dots the FIRST and
LAST step of each subtrack after normalising both — so this is the NORMALISED autocorrelation, in
`[-1, 1]`, and lag 0 is exactly 1.

How to read it: the decay is the cell's directional memory. Slow decay = persistent migration;
immediate collapse to ~0 = a random walk; a dip to NEGATIVE values means steps systematically reverse,
which for a whole image usually means jitter or a segmentation flickering between two objects rather
than biology.

Only steps between CONSECUTIVE frames are used, and only pairs whose spans are contiguous — the same
gap rule as [`track_msd`], for the same reason.
"""
function track_autocorrelation(df::DataFrame, spatial::Vector{String}; max_lag::Int = 10)
    max_lag = max(max_lag, 0)
    sums = zeros(Float64, max_lag + 1)      # index l+1 holds lag l
    sqs  = zeros(Float64, max_lag + 1)
    ns   = zeros(Int, max_lag + 1)

    for (_, p) in _track_paths(df, spatial)
        # unit step vectors between consecutive FRAMES, with the frame each starts at
        starts = Float64[]; units = Vector{Float64}[]
        for i in 1:(length(p) - 1)
            isapprox(p[i + 1][1] - p[i][1], 1.0; atol = 1e-6) || continue
            v = p[i + 1][2] .- p[i][2]
            nrm = sqrt(sum(v .^ 2))
            nrm > 0 || continue            # a stationary step has no direction to correlate
            push!(starts, p[i][1]); push!(units, v ./ nrm)
        end
        for k in 1:length(units), l in 0:min(max_lag, length(units) - k)
            # contiguous span only: step k and step k+l must be l frames apart
            isapprox(starts[k + l] - starts[k], Float64(l); atol = 1e-6) || continue
            c = clamp(sum(units[k] .* units[k + l]), -1.0, 1.0)
            sums[l + 1] += c
            sqs[l + 1]  += c^2
            ns[l + 1]   += 1
        end
    end

    keep = findall(>(0), ns)
    (lag  = Float64.(keep .- 1),
     acor = [sums[k] / ns[k] for k in keep],
     sem  = [_sem_from_moments(sums[k], sqs[k], ns[k]) for k in keep],
     n    = ns[keep])
end

# ── Step angle to a boundary plane (3D only) ───────────────────────────────────

"""
    plane_angle_profile(df, spatial; plane_z = nothing) -> DataFrame

Per-step angle to a horizontal reference plane against the step's distance from it: columns
`distance` (µm) and `angle` (degrees, 0–90). Ports celltrackR `angleToPlane` / `distanceToPlane`
(3D only — an empty frame for 2D data, not an error).

`plane_z` defaults to the LOWER z bound of the data, i.e. the bottom of the imaging volume, which is
where the artefact this looks for lives.

The plot to make is angle against distance, with a line at `PLANE_ANGLE_UNBIASED` (32.7°, Beltman
2009). Unbiased 3D motion sits on that line at every distance. Angles that sag below it only for the
steps NEAREST the plane mean the tracking is being pulled along the boundary — cells clipped by the
volume edge, or a reflection being tracked.
"""
function plane_angle_profile(df::DataFrame, spatial::Vector{String};
                             plane_z::Union{Nothing,Real} = nothing)::DataFrame
    length(spatial) >= 3 || return DataFrame(distance = Float64[], angle = Float64[])
    paths = _track_paths(df, spatial)
    isempty(paths) && return DataFrame(distance = Float64[], angle = Float64[])

    z0 = plane_z === nothing ?
         minimum(c[3] for (_, p) in paths for (_, c) in p) : Float64(plane_z)

    dist, ang = Float64[], Float64[]
    # sorted track order — these rows reach a CSV export, and "whatever the Dict yielded" is not a
    # row order anyone can diff between two runs
    for tid in sort!(collect(keys(paths))), i in 1:(length(paths[tid]) - 1)
        p = paths[tid]
        isapprox(p[i + 1][1] - p[i][1], 1.0; atol = 1e-6) || continue
        v = p[i + 1][2] .- p[i][2]
        nrm = sqrt(sum(v .^ 2))
        nrm > 0 || continue
        # angle to the plane = 90° − angle to its normal; the normal here is ẑ, so the numerator is
        # simply the step's z component
        a = asind(clamp(abs(v[3]) / nrm, 0.0, 1.0))
        push!(dist, abs(p[i][2][3] - z0))
        push!(ang, a)
    end
    DataFrame(distance = dist, angle = ang)
end

# ── Whole-field drift (Hotelling's T²) ────────────────────────────────────────

"""
    drift_test(df, spatial; step_spacing = DRIFT_STEP_SPACING) -> NamedTuple

Is the whole field moving together? Hotelling's one-sample T² on step displacement vectors against a
zero mean (celltrackR `hotellingsTest`), returning
`(p, statistic, n, mean_step, drifting, step_spacing)`.

`step_spacing` is the reason this test is trustworthy: consecutive steps of a persistent cell are
correlated, so using every step makes the test significant for essentially every real dataset. It
counts the frames SKIPPED between sampled steps, so the stride is `step_spacing + 1` — celltrackR's
own definition (`overlap = -step.spacing`), and `0` means every step there and here.

One deliberate difference: celltrackR strides by row INDEX, this strides by FRAME NUMBER. They agree
on contiguous tracks and disagree where a detection dropped out, and the frame is the honest reading —
an index stride over a gappy track samples steps that are further apart in time than asked.

`spatial` chooses the dimensions tested; the roll-up passes **x and y only**, matching celltrackR's
`dim = c("x","y")` default. Stage drift is an xy phenomenon; adding z would fold focus drift into the
same verdict.

A significant result is NOT automatically an artefact: real chemotaxis moves a whole field too. It
says the field has a net direction; deciding between stage drift and biology is the user's call, and
the repair for the former is `cleanupImages.driftCorrect`, not a track edit.

`p` is `NaN` when there are too few decorrelated samples for the test (it needs more samples than
dimensions), which is the common case on short movies and must read as "not assessed".
"""
function drift_test(df::DataFrame, spatial::Vector{String}; step_spacing::Int = DRIFT_STEP_SPACING)
    dims = length(spatial)
    steps = Vector{Float64}[]
    for (_, p) in _track_paths(df, spatial)
        last_t = -Inf
        for i in 1:(length(p) - 1)
            isapprox(p[i + 1][1] - p[i][1], 1.0; atol = 1e-6) || continue
            p[i][1] - last_t >= step_spacing + 1 || continue
            push!(steps, p[i + 1][2] .- p[i][2])
            last_t = p[i][1]
        end
    end
    n = length(steps)
    mean_step = n == 0 ? fill(NaN, dims) : [mean(s[d] for s in steps) for d in 1:dims]
    # T² needs more samples than dimensions to have a covariance to invert at all
    n > dims + 1 || return (p = NaN, statistic = NaN, n = n, mean_step = mean_step,
                            drifting = false, step_spacing = step_spacing)
    m = Matrix{Float64}(undef, n, dims)
    for (i, s) in enumerate(steps), d in 1:dims
        m[i, d] = s[d]
    end
    try
        t = OneSampleHotellingT2Test(m)          # HypothesisTests — not a hand-rolled T²
        pv = pvalue(t)
        (p = pv, statistic = t.T², n = n, mean_step = mean_step,
         drifting = pv < DRIFT_ALPHA, step_spacing = step_spacing)
    catch e
        # a singular covariance (every sampled step identical, or a dimension that never varies —
        # a 3-D table whose z never moves) is "cannot assess", not a failure
        @debug "Hotelling T² unavailable" exception = e
        (p = NaN, statistic = NaN, n = n, mean_step = mean_step,
         drifting = false, step_spacing = step_spacing)
    end
end
