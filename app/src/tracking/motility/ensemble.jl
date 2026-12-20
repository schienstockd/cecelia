# ensemble.jl — motility statistics over a whole cell table: MSD, step autocorrelation, the angle to a
# boundary plane, the drift test, and the cell-pair analysis with the duplicate finder built on it.
#
# Definitions, return shapes and row orders: docs/TRACKING.md → *Track measure definitions*
# (Ensemble diagnostics). The input is a cell table with `track_id`, `centroid_t` in frames and
# centroids in µm, grouped into time-sorted paths by `_track_paths` (`track_correction.jl`). Only
# contiguous spans of frames count as lags (`_frames_apart`, `steps.jl`). The methods are those of
# Beltman et al. 2009 (doi:10.1038/nri2638), Textor et al. 2011 (doi:10.1073/pnas.1102288108) and
# Hotelling 1931 (doi:10.1214/aoms/1177732979), as collected in celltrackR (Wortel et al. 2021,
# doi:10.1016/j.immuno.2021.100003).

using DataFrames: DataFrame, nrow
using HypothesisTests: OneSampleHotellingT2Test, pvalue
using LinearAlgebra: dot, norm
using Statistics: mean, quantile

_sorted_paths(df::DataFrame, spatial::Vector{String}) =
    (paths = _track_paths(df, spatial); [(id, paths[id]) for id in sort!(collect(keys(paths)))])

# Per-lag running sums → the `(lag, value, sem, n)` shape, lags with no sample left out.
function _lag_summary(lags, s::Vector{Float64}, s2::Vector{Float64}, cnt::Vector{Int})
    keep = findall(>(0), cnt)
    (Float64.(collect(lags)[keep]), s[keep] ./ cnt[keep],
     Float64[_sem_from_moments(s[k], s2[k], cnt[k]) for k in keep], cnt[keep])
end

"""
    track_msd(df, spatial; max_lag = 10) -> (lag, msd, sem, n)

Mean squared displacement per lag `L = 1 … max_lag` frames (`max_lag` raised to at least 1): every
pair of positions of one track that spans `L` contiguous frames (each position one frame after the
one before it, `_contiguous_runs`) contributes `|pₖ₊L − pₖ|²`, all
overlapping pairs of every track pooled. `msd` is their mean, `n` their count, `sem` from
`_sem_from_moments` (NaN under 2 samples). Lags with no pair are left out; no tracks → four empty
vectors. docs/TRACKING.md → *Track measure definitions* (Ensemble diagnostics); MSD as the
displacement measure: Beltman et al. 2009, doi:10.1038/nri2638.
"""
function track_msd(df::DataFrame, spatial::Vector{String}; max_lag::Int = 10)
    L = max(max_lag, 1)
    s = zeros(L); s2 = zeros(L); cnt = zeros(Int, L)
    for (_, path) in _sorted_paths(df, spatial)
        n = length(path)
        run = _contiguous_runs(path)
        for k in 1:(n - 1), lag in 1:min(L, n - k)
            run[k] == run[k + lag] || continue
            (_, pa) = path[k]; (_, pb) = path[k + lag]
            x = sum(j -> (pb[j] - pa[j])^2, eachindex(pa, pb); init = 0.0)
            s[lag] += x; s2[lag] += x * x; cnt[lag] += 1
        end
    end
    lag, msd, sem, nn = _lag_summary(1:L, s, s2, cnt)
    (lag = lag, msd = msd, sem = sem, n = nn)
end

"""
    track_autocorrelation(df, spatial; max_lag = 10) -> (lag, acor, sem, n)

Step-direction autocorrelation per lag `L = 0 … max_lag` (`max_lag` raised to at least 0). Per track,
the steps between consecutive positions, zero-length ones dropped, as unit vectors `ûₖ`; every pair
`(ûₖ, ûₖ₊L)` in one contiguous run (`_contiguous_runs`) whose start frames differ by exactly `L`
contributes `clamp(ûₖ · ûₖ₊L, −1, 1)`. `acor`
is the mean (lag 0 is 1), `sem` and `n` as for [`track_msd`], lags with no pair left out.
docs/TRACKING.md → *Track measure definitions* (Ensemble diagnostics); Beltman et al. 2009,
doi:10.1038/nri2638.
"""
function track_autocorrelation(df::DataFrame, spatial::Vector{String}; max_lag::Int = 10)
    L = max(max_lag, 0)
    s = zeros(L + 1); s2 = zeros(L + 1); cnt = zeros(Int, L + 1)
    for (_, path) in _sorted_paths(df, spatial)
        run = _contiguous_runs(path)
        starts = Float64[]; runs = Int[]; units = Vector{Float64}[]
        for i in 1:(length(path) - 1)
            run[i] == run[i + 1] || continue                 # not one frame apart
            v = path[i + 1][2] .- path[i][2]
            len = norm(v)
            len == 0 && continue
            push!(starts, path[i][1]); push!(runs, run[i]); push!(units, v ./ len)
        end
        m = length(units)
        for k in 1:m, lag in 0:min(L, m - k)
            runs[k] == runs[k + lag] && _frames_apart(starts[k], starts[k + lag], lag) || continue
            x = clamp(dot(units[k], units[k + lag]), -1.0, 1.0)
            s[lag + 1] += x; s2[lag + 1] += x * x; cnt[lag + 1] += 1
        end
    end
    lag, acor, sem, nn = _lag_summary(0:L, s, s2, cnt)
    (lag = lag, acor = acor, sem = sem, n = nn)
end

"""
    plane_angle_profile(df, spatial; plane_z = nothing) -> DataFrame(distance, angle)

3D only: per step between consecutive positions with non-zero length, its START position's distance
to a horizontal plane at `z₀` (`plane_z`, or the lowest z of any track position when `nothing`) and
its angle to that plane, `asin(|v_z| / |v|)` in degrees. Tracks in ascending `track_id`, steps in
time order. Fewer than 3 `spatial` columns, or no tracks → an empty frame with the two columns.
Unbiased 3D motion averages 32.7° (Beltman et al. 2009, doi:10.1038/nri2638). docs/TRACKING.md →
*Track measure definitions* (Ensemble diagnostics).
"""
function plane_angle_profile(df::DataFrame, spatial::Vector{String}; plane_z = nothing)::DataFrame
    distance = Float64[]; angle = Float64[]
    length(spatial) < 3 && return DataFrame(distance = distance, angle = angle)
    paths = _sorted_paths(df, spatial)
    isempty(paths) && return DataFrame(distance = distance, angle = angle)
    z0 = plane_z === nothing ? minimum(p[3] for (_, path) in paths for (_, p) in path) : Float64(plane_z)
    for (_, path) in paths, (_, p, v) in _consecutive_steps(path)
        len = norm(v)
        len == 0 && continue
        push!(distance, abs(p[3] - z0))
        push!(angle, rad2deg(asin(clamp(abs(v[3]) / len, 0.0, 1.0))))
    end
    DataFrame(distance = distance, angle = angle)
end

"""
    drift_test(df, spatial; step_spacing = DRIFT_STEP_SPACING)
        -> (p, statistic, n, mean_step, drifting, step_spacing)

Is the mean step non-zero — is the whole field moving together? Per track, walks the steps between
consecutive positions in time order and keeps one when its start frame is at least
`step_spacing + 1` frames after the last kept step's (the first always qualifies; `step_spacing`
counts frames skipped, 0 keeps every step). `n` is the number kept, `mean_step` their per-axis mean
(NaN-filled when `n = 0`). With `n ≤ d + 1` (`d = length(spatial)`), or when the test cannot be
computed (a singular covariance), `p` and `statistic` are NaN and `drifting` false. Otherwise
Hotelling's one-sample T² of the `n × d` step matrix against a zero mean (Hotelling 1931,
doi:10.1214/aoms/1177732979), via HypothesisTests' `OneSampleHotellingT2Test`;
`drifting = p < DRIFT_ALPHA`. docs/TRACKING.md → *Track measure definitions* (Ensemble diagnostics).
"""
function drift_test(df::DataFrame, spatial::Vector{String}; step_spacing::Int = DRIFT_STEP_SPACING)
    d = length(spatial)
    kept = Vector{Float64}[]
    for (_, path) in _sorted_paths(df, spatial)
        last_start = -Inf
        for (f, _, v) in _consecutive_steps(path)
            f - last_start >= step_spacing + 1 - _FRAME_TOL || continue
            push!(kept, v); last_start = f
        end
    end
    n = length(kept)
    mean_step = n == 0 ? fill(NaN, d) : [mean(v[j] for v in kept) for j in 1:d]
    untested = (p = NaN, statistic = NaN, n = n, mean_step = mean_step, drifting = false,
                step_spacing = step_spacing)
    n <= d + 1 && return untested
    X = Matrix{Float64}(undef, n, d)
    for (i, v) in enumerate(kept), j in 1:d
        X[i, j] = v[j]
    end
    test = try
        OneSampleHotellingT2Test(X, zeros(d))
    catch
        return untested
    end
    p = pvalue(test)
    (p = p, statistic = test.T², n = n, mean_step = mean_step, drifting = p < DRIFT_ALPHA,
     step_spacing = step_spacing)
end

# ── Cell pairs (Textor et al. 2011) ────────────────────────────────────────────

# One position per integer frame of a time-sorted path, the later in time winning a shared frame.
function _frame_positions(path)
    frames = Int[]; pos = Vector{Float64}[]
    for (f, p) in path
        r = Int(round(f))
        if !isempty(frames) && frames[end] == r
            pos[end] = p
        else
            push!(frames, r); push!(pos, p)
        end
    end
    frames, pos
end

# (count, minimum distance) over the frames two tracks share; NaN distance when they share none.
function _shared_min_dist(fa::Vector{Int}, pa, fb::Vector{Int}, pb)
    i = 1; j = 1; n = 0; best = Inf
    while i <= length(fa) && j <= length(fb)
        if fa[i] == fb[j]
            n += 1; best = min(best, _dist(pa[i], pb[j])); i += 1; j += 1
        elseif fa[i] < fb[j]
            i += 1
        else
            j += 1
        end
    end
    n, n == 0 ? NaN : best
end

"""
    analyze_cell_pairs(df, spatial) -> DataFrame(track1, track2, angle, distance, n_shared)

One row per pair of tracks, `track1 < track2`, in ascending `(track1, track2)` order. `angle` is the
angle in degrees between the two tracks' displacement vectors (last position − first), NaN when
either is zero. Shared timepoints are the frame numbers, rounded to integers, at which both tracks
have a position (a track with two positions at one rounded frame keeps the later); `n_shared` is
their count and `distance` the minimum separation over them, NaN when there are none. The cell-pair
analysis of Textor et al. 2011, doi:10.1073/pnas.1102288108. docs/TRACKING.md → *Track measure
definitions* (Ensemble diagnostics).
"""
function analyze_cell_pairs(df::DataFrame, spatial::Vector{String})::DataFrame
    paths = _sorted_paths(df, spatial)
    ids = first.(paths)
    disp = [path[end][2] .- path[1][2] for (_, path) in paths]
    fp = [_frame_positions(path) for (_, path) in paths]
    m = length(paths)
    np = m * (m - 1) ÷ 2
    t1 = Vector{Int}(undef, np); t2 = Vector{Int}(undef, np)
    ang = Vector{Float64}(undef, np); dist = Vector{Float64}(undef, np)
    ns = Vector{Int}(undef, np)
    r = 0
    for a in 1:m, b in (a + 1):m
        r += 1
        t1[r] = ids[a]; t2[r] = ids[b]
        ang[r] = _vec_angle_deg(disp[a], disp[b])
        ns[r], dist[r] = _shared_min_dist(fp[a][1], fp[a][2], fp[b][1], fp[b][2])
    end
    DataFrame(track1 = t1, track2 = t2, angle = ang, distance = dist, n_shared = ns)
end

"""
    find_duplicate_tracks(df, spatial; angle_deg = TRACK_DUP_ANGLE_DEG, dist_um = TRACK_DUP_DIST_UM,
                          min_shared = TRACK_DUP_MIN_SHARED, pairs = nothing) -> Vector{TrackIssue}

Pairs of tracks that are likely one cell tracked twice: neither angle nor distance NaN,
`angle ≤ angle_deg`, `distance ≤ dist_um` and `n_shared ≥ min_shared` (`pairs` defaults to
[`analyze_cell_pairs`]). Each is a `"duplicate"` issue whose op removes the higher track id, placed at
that track's first position, with `severity = (dist_um − distance)/dist_um + (angle_deg − angle)/angle_deg`;
sorted by descending severity, ties in pair order. Empty for an empty `spatial`. Built on the pair
analysis of Textor et al. 2011, doi:10.1073/pnas.1102288108. docs/TRACKING.md → *Track measure
definitions* (Ensemble diagnostics).
"""
function find_duplicate_tracks(df::DataFrame, spatial::Vector{String};
                               angle_deg::Real = TRACK_DUP_ANGLE_DEG, dist_um::Real = TRACK_DUP_DIST_UM,
                               min_shared::Integer = TRACK_DUP_MIN_SHARED,
                               pairs::Union{Nothing,DataFrame} = nothing)::Vector{TrackIssue}
    isempty(spatial) && return TrackIssue[]
    prs = pairs === nothing ? analyze_cell_pairs(df, spatial) : pairs
    paths = _track_paths(df, spatial)
    out = TrackIssue[]
    for row in eachrow(prs)
        a = Float64(row.angle); d = Float64(row.distance)
        (isnan(a) || isnan(d)) && continue
        (a <= angle_deg && d <= dist_um && row.n_shared >= min_shared) || continue
        keep, drop = minmax(Int(row.track1), Int(row.track2))
        t, pos = paths[drop][1]
        severity = (dist_um - d) / dist_um + (angle_deg - a) / angle_deg
        short = "moves with track $keep — $(round(a; digits = 1))° apart, " *
                "≤$(round(d; digits = 1)) µm for $(row.n_shared) frames"
        long = "Likely one cell tracked twice. Check them, then remove track $drop."
        push!(out, TrackIssue("duplicate", Dict{String,Any}("op" => "track.remove", "trackIds" => [drop]),
                              [keep, drop], t, copy(pos), severity, short, long))
    end
    sort!(out; by = i -> i.severity, rev = true, alg = MergeSort)
end

"""
    track_pair_drift(pairs; far_quantile = 0.75, angle_thresh = 80.0) -> (mean_angle_far, n_far, drifting)

Over the pairs where neither angle nor distance is NaN: the far pairs are those at or beyond the
`far_quantile` (clamped to [0, 1]) of the distances; `mean_angle_far` is their mean angle, `n_far`
their count and `drifting = mean_angle_far < angle_thresh`. Far-apart cells moving independently
average 90° (Textor et al. 2011, doi:10.1073/pnas.1102288108). No usable pair → `(NaN, 0, false)`.
docs/TRACKING.md → *Track measure definitions* (Ensemble diagnostics).
"""
function track_pair_drift(pairs::DataFrame; far_quantile::Real = 0.75, angle_thresh::Real = 80.0)
    ok = [!isnan(a) && !isnan(d) for (a, d) in zip(pairs.angle, pairs.distance)]
    angles = Float64.(pairs.angle[ok]); dists = Float64.(pairs.distance[ok])
    isempty(dists) && return (mean_angle_far = NaN, n_far = 0, drifting = false)
    cut = quantile(dists, clamp(far_quantile, 0, 1))
    far = dists .>= cut
    m = mean(angles[far])
    (mean_angle_far = m, n_far = count(far), drifting = m < angle_thresh)
end
