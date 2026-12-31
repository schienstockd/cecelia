# Track DIAGNOSTICS — the quality-control battery over a whole image.
#
# The per-track MEASURES (speed, straightness, …) are one number per track, for gating and plotting.
# These are the other half: the diagnostics that ask whether the tracking result can be trusted at
# all, and what kind of motion it contains. They are curves and verdicts over the WHOLE image, not
# per-track columns, which is why they are not in the measures task. The curves themselves (MSD,
# autocorrelation, plane angle, drift test, cell pairs) are defined in docs/TRACKING.md → *Track
# measure definitions*; this file reads them, judges them, and rolls them up.
#
# Sources:
#   • celltrackR — Wortel et al. (2021), ImmunoInformatics 1–2:100003.
#     doi:10.1016/j.immuno.2021.100003. The reference the golden values come from.
#   • Beltman, Marée & de Boer (2009), Analysing immune cell migration.
#     Nature Reviews Immunology 9:789–798. doi:10.1038/nri2638, PMID 19834485.
#     Source of the 32.7° expected step-angle-to-plane for unbiased 3D motion.
#
# WHY THESE ARE HERE AND NOT ONLY IN A PLOT. The pair diagnostics ported earlier
# (`analyze_cell_pairs`, `track_pair_drift`) shipped exported and reachable
# from nothing at all — no task, no route, no view. A diagnostic nobody runs is a diagnostic nobody
# has. So everything here is reached two ways from ONE roll-up (`track_diagnostics`): the plot a person
# opens, and the QC findings a tracking run banks whether or not anyone opens anything.
#
# All of it consumes the SAME shape as the rest of this directory — a label-keyed frame with `label`,
# `track_id`, `centroid_t` and the spatial centroid columns ALREADY IN µm (`scale_centroids!`).

using Statistics: cor, std

# ── Expected values, and what a deviation means ────────────────────────────────

# Log-log slope of MSD against time lag. Brownian/random walk = 1, ballistic/perfectly directed = 2.
# Sub-1 means confined (a cell rattling inside a niche, or a stationary object being tracked).
const MSD_SLOPE_RANDOM   = 1.0
const MSD_SLOPE_DIRECTED = 2.0
# How far from 1.0 counts as a real departure from a random walk. Deliberately wide: this is a
# description of the motion, not a fault, and the only thing worth a QC line is a slope so low that
# the "tracks" are unlikely to be moving cells at all.
const MSD_SLOPE_CONFINED = 0.5

# Velocity autocorrelation is 1 at lag 0 by construction. The persistence lag is where it decays to
# 1/e — the standard reading of a decorrelation time, and the one number that makes an
# autocorrelation curve comparable between two movies.
const ACOR_PERSIST_LEVEL = exp(-1)

# Mean angle between a step and a reference PLANE for unbiased 3D motion: 32.7° (Beltman 2009 — not a
# number to re-derive or round to 30). Systematically lower angles CLOSE to a boundary plane of the
# imaging volume are the signature of a tracking artefact there.
const PLANE_ANGLE_UNBIASED = 32.7
# A deficit this many degrees below 32.7, among the steps nearest the plane, is worth reporting.
const PLANE_ANGLE_DEFICIT = 6.0
# "Near the plane" = this quantile of the step-to-plane distances.
const PLANE_NEAR_QUANTILE = 0.25

# Hotelling's T² on step displacement vectors tests whether the MEAN step is non-zero — i.e. whether
# the whole field is moving together. `step_spacing` is the number of frames SKIPPED between the steps
# sampled from one track, a stride of `step_spacing + 1`; 0 means every step. It matters because
# consecutive steps of a persistent cell are correlated: on the golden fixture, every step gives
# p = 5.2e-4 and spacing 3 gives p = 0.11 — the same dataset, "drifting" or not depending only on this
# one argument.
const DRIFT_STEP_SPACING = 10
const DRIFT_ALPHA        = 0.05

# The pair half of the battery is O(tracks²) in the min-distance-over-shared-timepoints scan, and it
# DOMINATES. Measured (synthetic, 30 frames/track):
#
#   374 tracks (70k pairs)     1.1 s      curves 0.45 s of it
#   1000 tracks (500k pairs)   7.1 s
#   2000 tracks (2M pairs)    27.9 s      of which the pair scan alone is 25.3 s
#
# `track_measures` banks these findings on every run, so an unguarded scan would quietly add half a
# minute to a big movie's QC. Above this many tracks the pair diagnostics are SKIPPED and the roll-up
# says so (`summary.pairsSkipped`), rather than stalling the run. The curves cost 0.45 s at 2000 tracks and always run.
const PAIR_SCAN_MAX_TRACKS = 800

# Fürth fit needs this many MSD lags: three parameters (M, P, σ) and at least one degree of freedom.
const FURTH_MIN_LAGS = 4

# Track-length bias (Beltman, Marée & de Boer 2009): the imaging window drops fast, straight cells
# sooner, so their tracks are short — whole-track speeds then partly measure track LENGTH. Spearman ρ
# of per-track speed against duration flags it. Only speed: straightness falls with duration for ANY
# random walk, so a straightness correlation would fire on every image. |ρ| ≥ 0.3 is the conventional
# "moderate" correlation; below 30 tracks a rank correlation is too noisy to report.
const DURATION_BIAS_RHO      = 0.3
const DURATION_BIAS_MIN_TRACKS = 30

# ── Mean squared displacement: what the curve says ─────────────────────────────

# standard error from running sums, so a big table is never held in memory twice
function _sem_from_moments(s::Float64, s2::Float64, n::Int)::Float64
    n < 2 && return NaN
    v = (s2 - s^2 / n) / (n - 1)
    sqrt(max(v, 0.0) / n)
end

"""
    msd_log_slope(lag, msd) -> Float64

Least-squares slope of `log(msd)` against `log(lag)` — the number the log-log MSD plot exists to
show. `≈1` random walk, `≈2` perfectly directed, `<1` confined (`MSD_SLOPE_*`).

`NaN` with fewer than two usable points. Non-positive values are dropped rather than clamped: a zero
MSD is a real answer (nothing moved) and `log(0)` is not.
"""
function msd_log_slope(lag::AbstractVector{<:Real}, msd::AbstractVector{<:Real})::Float64
    x = Float64[]; y = Float64[]
    for (l, m) in zip(lag, msd)
        (l > 0 && m > 0 && isfinite(l) && isfinite(m)) || continue
        push!(x, log(l)); push!(y, log(m))
    end
    length(x) < 2 && return NaN
    x̄, ȳ = mean(x), mean(y)
    den = sum((x .- x̄) .^ 2)
    den == 0 && return NaN
    sum((x .- x̄) .* (y .- ȳ)) / den
end

"""
    msd_motion_kind(slope) -> String

The log-log MSD slope as the one word it stands for: `"directed"`, `"random walk"`, `"confined"`, or
`"unknown"`. Description, never a fault — a confined slope is the expected answer for cells in a
niche, and only becomes a QC line at `MSD_SLOPE_CONFINED`.
"""
function msd_motion_kind(slope::Real)::String
    isfinite(slope) || return "unknown"
    slope < MSD_SLOPE_CONFINED && return "confined"
    slope >= 1.5 && return "directed"
    "random walk"
end

"""
    persistence_lag(lag, acor) -> Float64

The lag, in frames, at which the autocorrelation first falls to `1/e` — linearly interpolated between
the bracketing lags, so the answer is not quantised to whole frames.

`NaN` when the curve never gets there within `max_lag`, which is itself the finding: the persistence
time is longer than the window measured, so report the window rather than a number.
"""
function persistence_lag(lag::AbstractVector{<:Real}, acor::AbstractVector{<:Real})::Float64
    length(lag) == length(acor) || throw(ArgumentError("lag and acor must be the same length"))
    for i in 2:length(acor)
        a0, a1 = acor[i - 1], acor[i]
        (isfinite(a0) && isfinite(a1)) || continue
        if a0 >= ACOR_PERSIST_LEVEL && a1 < ACOR_PERSIST_LEVEL
            f = (a0 - ACOR_PERSIST_LEVEL) / (a0 - a1)      # a0 > a1 here, so this is in (0, 1]
            return lag[i - 1] + f * (lag[i] - lag[i - 1])
        end
    end
    NaN
end

# ── Fürth fit: motility coefficient, persistence time, localisation noise ──────

# Fürth's persistent-random-walk MSD shape, without its 2·N·M prefactor.
_furth_shape(τ::Real, P::Real) = τ - P * (1 - exp(-τ / P))

"""
    msd_furth_fit(lag, msd, n_dims; weights = nothing) -> (M, P, sigma, rss, ok, n_dims, p_bound)

Fits the persistent-random-walk MSD to the curve from [`track_msd`]:

    MSD(τ) = 2·N·M·(τ − P·(1 − e^(−τ/P))) + 2·N·σ²

`M` is the motility coefficient (µm² per frame — the diffusion-coefficient analogue), `P` the
persistence time (frames), `σ` the static localisation noise per axis (µm), `N` = `n_dims`. Unlike the
log-log slope, M and P do not depend on track length; σ is the noise floor detection jitter puts under
every speed and turning angle.

Sources: Fürth (1920), Z. Phys. 2:244–256 — the PRW term. Michalet (2010), Phys. Rev. E 82:041914,
doi:10.1103/PhysRevE.82.041914 — the constant `2·N·σ²` offset for static localisation error.
Thomas et al. (2020), Physica A 550:124493, modify Fürth differently (a short-time diffusive term for
cells whose instantaneous velocity is ill-defined); that variant is NOT what is fitted here.

For fixed P the model is linear in `(2·N·M, 2·N·σ²)`, so those come from a weighted least-squares
solve and only P is searched (log grid, then golden-section) — no optimiser dependency, and no local
minimum in the linear pair. Both are constrained ≥ 0. `weights` defaults to equal; pass the per-lag
sample counts to trust short lags (many samples) over long ones.

`ok = false` (all NaN) with fewer than `FURTH_MIN_LAGS` finite lags or a flat curve.

P is only measured INSIDE the fitted lags; `p_bound` says when it is not:
- `:below` — P shorter than the shortest lag (one frame). The curve is straight from the first lag
  on, so P is unresolved ("< 1 frame"), but M and σ are still the pure-diffusion fit: `ok` stays true.
- `:above` — P longer than the longest lag. The motion is ballistic over the whole window and M and
  P trade off along a ridge (any large P fits, each with its own M), so `ok = false`. σ is kept: the ballistic term vanishes as τ² toward the short lags,
  so the offset under them is still pinned.
- `:none` — resolved.
"""
function msd_furth_fit(lag::AbstractVector{<:Real}, msd::AbstractVector{<:Real}, n_dims::Integer;
                       weights::Union{Nothing,AbstractVector{<:Real}} = nothing)
    fail = (M = NaN, P = NaN, sigma = NaN, rss = NaN, ok = false, n_dims = Int(n_dims), p_bound = :none)
    w0 = weights === nothing ? ones(length(lag)) : Float64.(weights)
    keep = [i for i in eachindex(lag) if isfinite(lag[i]) && lag[i] > 0 && isfinite(msd[i]) && w0[i] > 0]
    length(keep) < FURTH_MIN_LAGS && return fail
    τ = Float64.(lag[keep]); y = Float64.(msd[keep]); w = w0[keep]
    maximum(y) > 0 || return fail

    # weighted least squares of y ≈ a·f + b, with a, b ≥ 0; returns (a, b, rss)
    function _solve(P)
        f = _furth_shape.(τ, P)
        sw = sum(w); fm = sum(w .* f) / sw; ym = sum(w .* y) / sw
        sff = sum(w .* (f .- fm) .^ 2)
        a = sff > 0 ? sum(w .* (f .- fm) .* (y .- ym)) / sff : 0.0
        b = ym - a * fm
        if a < 0                       # no motility: constant only
            a = 0.0; b = ym
        end
        if b < 0                       # no noise floor: through the origin
            b = 0.0; sf2 = sum(w .* f .^ 2)
            a = sf2 > 0 ? max(sum(w .* f .* y) / sf2, 0.0) : 0.0
        end
        (a, b, sum(w .* (y .- (a .* f .+ b)) .^ 2))
    end

    lo, hi = log(1e-3), log(10 * maximum(τ))
    grid = range(lo, hi; length = 121)
    rss  = [_solve(exp(g))[3] for g in grid]
    k = argmin(rss)
    # golden-section on log P inside the bracketing grid cells
    a_, b_ = grid[max(k - 1, 1)], grid[min(k + 1, length(grid))]
    φ = (sqrt(5) - 1) / 2
    c_, d_ = b_ - φ * (b_ - a_), a_ + φ * (b_ - a_)
    for _ in 1:60
        if _solve(exp(c_))[3] < _solve(exp(d_))[3]
            b_ = d_
        else
            a_ = c_
        end
        c_, d_ = b_ - φ * (b_ - a_), a_ + φ * (b_ - a_)
    end
    P = exp((a_ + b_) / 2)
    a, b, r = _solve(P)
    p_bound = P < minimum(τ) ? :below : P > maximum(τ) ? :above : :none
    (M = a / (2 * n_dims), P = P, sigma = sqrt(b / (2 * n_dims)), rss = r, ok = p_bound !== :above,
     n_dims = Int(n_dims), p_bound = p_bound)
end

# ── Track-length (selection) bias ──────────────────────────────────────────────

# average ranks (ties share the mean rank) — what Spearman's ρ is Pearson's r of
function _avg_ranks(x::AbstractVector{<:Real})::Vector{Float64}
    o = sortperm(x); r = zeros(Float64, length(x))
    i = 1
    while i <= length(o)
        j = i
        while j < length(o) && x[o[j + 1]] == x[o[i]]; j += 1; end
        r[o[i:j]] .= (i + j) / 2
        i = j + 1
    end
    r
end

function _spearman(x::AbstractVector{<:Real}, y::AbstractVector{<:Real})::Float64
    length(x) < 3 && return NaN
    rx, ry = _avg_ranks(x), _avg_ranks(y)
    sx, sy = std(rx), std(ry)
    (sx > 0 && sy > 0) || return NaN
    cor(rx, ry)
end

"""
    track_duration_bias(df, spatial) -> (rho, n, biased, speed, duration)

Spearman ρ between each track's mean speed (path length ÷ frame span, µm/frame) and its duration
(frame span). The speed is `live.track.speed` (`track_speed`) in frame units —
pinned equal by a test; ρ is rank-based, so the time unit cannot change the verdict. Tracks with fewer than two positions are skipped.

Why it matters (Beltman, Marée & de Boer 2009, Nat. Rev. Immunol. 9:789, doi:10.1038/nri2638): cells
leave a finite imaging volume, the fast and straight ones soonest, so they end up with short tracks.
A per-track measure averaged over tracks of mixed length then partly measures track length, and two
conditions can differ only because one was imaged in a thinner volume. Fragmented tracking pushes the
same way — short fragments carry more detection jitter, which reads as speed. Either way the fix is to
compare like-length tracks (the windowed measures), not to drop short tracks, which makes it worse.

`biased` = `|ρ| ≥ DURATION_BIAS_RHO` with at least `DURATION_BIAS_MIN_TRACKS` tracks. `speed` and
`duration` are returned per track so the panel can draw the scatter the verdict is about.
"""
function track_duration_bias(df::DataFrame, spatial::Vector{String})
    speed = Float64[]; dur = Float64[]
    for (_, p) in _track_paths(df, spatial)
        length(p) < 2 && continue
        span = p[end][1] - p[1][1]
        span > 0 || continue
        len = sum(sqrt(sum((p[i + 1][2] .- p[i][2]) .^ 2)) for i in 1:(length(p) - 1))
        push!(speed, len / span); push!(dur, span)
    end
    n = length(speed)
    rho = _spearman(speed, dur)
    (rho = rho, n = n,
     biased = n >= DURATION_BIAS_MIN_TRACKS && isfinite(rho) && abs(rho) >= DURATION_BIAS_RHO,
     speed = speed, duration = dur)
end

# ── Order index over time ──────────────────────────────────────────────────────

# Γ((d+1)/2) / Γ(d/2) for the two spatial dimensionalities a track has — the chi-distribution mean
# factor in `order_chance`, spelled out rather than taking a SpecialFunctions dependency for two numbers
const _ORDER_CHI = Dict(1 => sqrt(2 / pi), 2 => sqrt(pi) / 2, 3 => 2 / sqrt(pi))

"""
    order_chance(sum_m, sum_m2, d) -> Float64

The φ that `d`-dimensional steps of lengths `m` reach with NO shared direction: E|Σ mᵢ uᵢ| / Σ mᵢ for
random unit `uᵢ`. Each component of Σ mᵢ uᵢ has variance Σ mᵢ² / d, so its length is a scaled chi with
`d` degrees of freedom — mean `Γ((d+1)/2)/Γ(d/2) · √(2 Σmᵢ² / d)`. That is the large-n (Gaussian)
limit; at two equal steps it is within 2% of the exact value (2D 0.627 vs 2/π = 0.637, 3D 0.651 vs
2/3). Deterministic, and it uses the frame's OWN step lengths: uneven speeds raise the chance level
(one fast cell dominates the sum), which a `1/√n` rule would miss.
"""
order_chance(sum_m::Real, sum_m2::Real, d::Integer)::Float64 =
    sum_m > 0 ? _ORDER_CHI[d] * sqrt(2 * sum_m2 / d) / sum_m : NaN

"""
    track_order_index(df, spatial) -> (t, phi, n, chance)

Per frame, the order parameter φ = |Σ vᵢ| / Σ |vᵢ| over every step that STARTS at that frame
(consecutive frames only, the battery's gap rule). 1 = every cell moving the same way, 0 = no shared
direction. Vicsek & Zafeiris (2012), Phys. Rep. 517:71–140, doi:10.1016/j.physrep.2012.03.004.

Read as a curve over time: a step up is a field-wide event (chemokine release, tissue damage, or the
stage moving). Random directions do NOT give 0: a frame with few steps reads high by chance (three
steps reach ≈ 0.5), so `chance` is that frame's no-alignment level ([`order_chance`]) and φ is read
against it, never against 0. Frames with fewer than two steps are omitted.
"""
function track_order_index(df::DataFrame, spatial::Vector{String})
    acc = Dict{Float64,Tuple{Vector{Float64},Float64,Float64,Int}}()
    for (_, p) in _track_paths(df, spatial), i in 1:(length(p) - 1)
        _frames_apart(p[i][1], p[i + 1][1], 1) || continue
        v = p[i + 1][2] .- p[i][2]
        m = sqrt(sum(v .^ 2))
        m > 0 || continue
        s, tot, tot2, k = get(acc, p[i][1], (zeros(length(v)), 0.0, 0.0, 0))
        acc[p[i][1]] = (s .+ v, tot + m, tot2 + m^2, k + 1)
    end
    ts = sort([t for (t, a) in acc if a[4] >= 2])
    (t = ts,
     phi = [(a = acc[t]; sqrt(sum(a[1] .^ 2)) / a[2]) for t in ts],
     n = [acc[t][4] for t in ts],
     chance = [(a = acc[t]; order_chance(a[2], a[3], length(a[1]))) for t in ts])
end

# ── Step angle to a boundary plane: the verdict ────────────────────────────────

"""
    plane_artefact(profile; near_quantile, expected) -> NamedTuple

Verdict over [`plane_angle_profile`] output: `(mean_angle_near, mean_angle_far, n_near, suspect)`.

`suspect` is true only when the steps NEAREST the plane sit more than `PLANE_ANGLE_DEFICIT` below the
unbiased 32.7° **and** below the far steps. Both halves matter: a whole-image deviation is a
directional bias (chemotaxis, flow), while a deficit that appears only at the boundary is the
imaging artefact this is looking for.
"""
function plane_artefact(profile::DataFrame; near_quantile::Real = PLANE_NEAR_QUANTILE,
                        expected::Real = PLANE_ANGLE_UNBIASED,
                        deficit::Real = PLANE_ANGLE_DEFICIT)
    nrow(profile) == 0 && return (mean_angle_near = NaN, mean_angle_far = NaN,
                                  n_near = 0, suspect = false)
    cut  = quantile(profile.distance, clamp(Float64(near_quantile), 0.0, 1.0))
    near = profile.angle[profile.distance .<= cut]
    far  = profile.angle[profile.distance .>  cut]
    isempty(near) && return (mean_angle_near = NaN, mean_angle_far = NaN,
                             n_near = 0, suspect = false)
    mn = mean(near)
    mf = isempty(far) ? NaN : mean(far)
    (mean_angle_near = mn, mean_angle_far = mf, n_near = length(near),
     suspect = mn < expected - deficit && (isnan(mf) || mn < mf))
end

# ── Pooling several images into ONE reading ────────────────────────────────────
#
# A cohort plot compares CONDITIONS, not files: "WT vs MerTK", each arm pooling its replicates. Every
# diagnostic in this file except one is per-track or per-step arithmetic, so pooling is exactly a
# concatenation of the frames — MSD at a lag IS the mean over every segment of that lag, from whichever
# movie it came. Combining per-image CURVES afterwards would mean re-deriving that weighted mean (and
# its SEM) here, i.e. a second, quietly different definition of the same number.
#
# The exception is the PAIR scan: an angle-and-distance between two tracks in DIFFERENT movies is not a
# quantity — the two cells were never in the same field — and letting those pairs in would drag the
# far-pair angle straight to a meaningless average. So the pooled frame carries a group column and the
# scan runs within each group; `group_col` on `track_diagnostics` is that, and nothing else.

_empty_pairs() = DataFrame(track1 = Int[], track2 = Int[], angle = Float64[],
                           distance = Float64[], n_shared = Int[])

# The pair scan, restricted to WITHIN-group pairs (`group_col = nothing` → one group, today's behaviour).
function _pairs_within_groups(df::DataFrame, spatial::Vector{String},
                              group_col::Union{Nothing,Symbol})::DataFrame
    _has_groups(df, group_col) || return analyze_cell_pairs(df, spatial)
    frames = DataFrame[]
    for g in unique(df[!, group_col])
        sub = df[df[!, group_col] .== g, :]
        nrow(sub) == 0 && continue
        push!(frames, analyze_cell_pairs(sub, spatial))
    end
    isempty(frames) ? _empty_pairs() : reduce(vcat, frames)
end

_has_groups(df, group_col) = !(group_col === nothing || !(String(group_col) in names(df)))

# What the O(n²) guard has to be measured against: the LARGEST group, not the total.
#
# The scan runs per group, so pooling four 300-track movies costs 4 × 300² and not 1200² — guarding on
# the total would skip the pair half for every pooled condition (three ordinary movies already exceed
# `PAIR_SCAN_MAX_TRACKS`) and the panel would report "not checked" for exactly the comparison the pooling
# was for.
function _pair_scan_size(df::DataFrame, group_col::Union{Nothing,Symbol})::Int
    _has_groups(df, group_col) || return length(track_ids_present(df))
    n = 0
    for g in unique(df[!, group_col])
        sub = df[df[!, group_col] .== g, :]
        n = max(n, length(track_ids_present(sub)))
    end
    n
end

"""
    pooled_track_frame(frames; group_col = :__pool_grp) -> DataFrame

Several images' cell frames as ONE frame ready for [`track_diagnostics`]: `track_id`s made unique
across the inputs, and a `group_col` naming which input each row came from.

Track ids are per-image, so a plain `vcat` merges two different cells into one track and invents steps
between them — every curve in the battery would then be measured over a path that never happened. Each
frame is therefore offset by a common stride (one past the largest id in the whole set), which keeps the
ids readable (`1_000_017` is image 1's track 17) and cannot collide.

Pass the returned frame with `group_col = ` to `track_diagnostics` so the pair scan stays within images.
"""
function pooled_track_frame(frames::AbstractVector{<:DataFrame};
                            group_col::Symbol = :__pool_grp)::DataFrame
    # `group_col` is the frame's index in `frames` (not among the usable ones), so a caller can map a
    # per-group result — the per-movie headings — back to the source it came from
    use = _poolable(frames)
    isempty(use) && return DataFrame()
    length(use) == 1 && return (d = copy(use[1][2]); d[!, group_col] = fill(use[1][1], nrow(d)); d)
    stride = _pool_stride(use)
    out = DataFrame[]
    for (i, d) in use
        e = copy(d)
        # untracked stays untracked (NaN) — offsetting a 0 would MINT a track out of a cell that has none
        e[!, :track_id] = Float64[_is_untracked(v) ? NaN : Float64(v) + (i - 1) * stride
                                  for v in e.track_id]
        e[!, group_col] = fill(i, nrow(e))
        push!(out, e)
    end
    reduce((a, b) -> vcat(a, b; cols = :union), out)
end

_poolable(frames) = [(i, d) for (i, d) in enumerate(frames) if nrow(d) > 0 && "track_id" in names(d)]
# a round decimal stride: readable in a CSV
function _pool_stride(use)::Int
    maxid = maximum(isempty(track_ids_present(d)) ? 0 : maximum(track_ids_present(d)) for (_, d) in use)
    10^max(3, ndigits(max(maxid, 1)))
end

"""
    pooled_track_owner(frames) -> (pooled id -> (frame index, its own track id))

The way back from [`pooled_track_frame`]'s ids: which input a track came from, and what it is called there.
"""
function pooled_track_owner(frames::AbstractVector{<:DataFrame})
    use = _poolable(frames)
    length(use) <= 1 && return (i = isempty(use) ? 1 : use[1][1]; id -> (i, Int(id)))
    stride = _pool_stride(use)
    id -> (Int(id) ÷ stride + 1, Int(id) % stride)
end

# ── What the pair and step plots draw ─────────────────────────────────────────
#
# Both clouds are too big to send whole (374 tracks are ~70k pairs), and the few dots worth a look are the ones an even
# sample leaves out. So the flagged ones are drawn whatever the limit. Nothing else is favoured: the dots are exported
# too, and a mean over them should be the mean over all.
_plot_sample(flagged::AbstractVector{Bool}, cap::Int)::Vector{Int} =
    sort!(union(findall(flagged), _downsample_keep(length(flagged), cap)))

"""
    track_pair_points(df, prs, flag; limit = 5000) -> (track, other, t, angle, distance, flagged)

The pairs `prs` ([`analyze_cell_pairs`]) to draw. `flag(a, b)` gives `(track, other, t)` for two tracks the viewer's
*Next* asks about as one cell tracked twice (the extra one first), else `nothing`. Of a pair not flagged, `track` is the
shorter and `t` the first frame both have. A pair that shares no frame has no distance and is left out.
"""
function track_pair_points(df::DataFrame, prs, flag::Function; limit::Int = 5000)
    use = findall(isfinite, prs.distance)
    asked = [flag(prs.track1[r], prs.track2[r]) for r in use]
    frames = Dict{Int,Set{Int}}()
    for (id, t) in zip(df[!, :track_id], df[!, :centroid_t])
        _is_untracked(id) || push!(get!(frames, Int(round(Float64(id))), Set{Int}()), Int(round(Float64(t))))
    end
    out = (track = Int[], other = Int[], t = Int[], angle = Float64[], distance = Float64[], flagged = Bool[])
    for k in _plot_sample(asked .!== nothing, limit)
        r, x = use[k], asked[k]
        a, b = prs.track1[r], prs.track2[r]
        track, other, t = if x === nothing
            (length(frames[a]) < length(frames[b]) ? (a, b) : (b, a))..., minimum(intersect(frames[a], frames[b]))
        else
            x
        end
        push!(out.track, track); push!(out.other, other); push!(out.t, t)
        push!(out.angle, prs.angle[r]); push!(out.distance, prs.distance[r]); push!(out.flagged, x !== nothing)
    end
    out
end

"""
    pair_angle_trend(angle, distance; bins = 20) -> (distance, angle)

The line drawn through the pair cloud: mean angle against mean distance in `bins` runs of equally many pairs, nearest
first. Over EVERY pair, not the dots drawn.
"""
function pair_angle_trend(angle::AbstractVector{<:Real}, distance::AbstractVector{<:Real}; bins::Int = 20)
    rows = findall(i -> isfinite(angle[i]) && isfinite(distance[i]), eachindex(angle, distance))
    out = (distance = Float64[], angle = Float64[])
    isempty(rows) && return out
    sort!(rows; by = i -> distance[i])
    for r in Iterators.partition(rows, cld(length(rows), bins))
        push!(out.distance, sum(i -> distance[i], r) / length(r)); push!(out.angle, sum(i -> angle[i], r) / length(r))
    end
    out
end

# ── The one roll-up both the plot and the QC read ──────────────────────────────

"""
    track_diagnostics(df, spatial; max_lag, step_spacing) -> NamedTuple

Every diagnostic in this file, computed once: `(msd, acor, plane, drift, pairs, duplicates, furth,
durationBias, order, headings, summary)` — `headings` is one [`heading_test`] per movie (`group_col`
value), from `track_headings.jl`.

ONE entry point on purpose. The plot a person opens and the QC a tracking run banks read the same
object, so the panel and the finding can never disagree about whether an image drifts — and the
diagnostics cannot go back to being exported functions with no caller.

`summary` carries the readable scalars: `msdSlope`, `motionKind`, `persistenceLag`, `driftP`,
`planeAngleNear`, `nDuplicatePairs`, `nTracks`.

`group_col` names a column of a POOLED frame (see [`pooled_track_frame`]) and restricts the O(n²) pair
scan to pairs within one group. Every other diagnostic here is per-track or per-step, so pooling them is
just the concatenation; two tracks from different movies have no distance between them.
"""
function track_diagnostics(df::DataFrame, spatial::Vector{String};
                           max_lag::Int = 10, step_spacing::Int = DRIFT_STEP_SPACING,
                           max_pair_tracks::Int = PAIR_SCAN_MAX_TRACKS,
                           group_col::Union{Nothing,Symbol} = nothing)
    msd  = track_msd(df, spatial; max_lag = max_lag)
    acor = track_autocorrelation(df, spatial; max_lag = max_lag)
    prof = plane_angle_profile(df, spatial)
    pl   = plane_artefact(prof)
    # xy only: stage drift is an xy phenomenon; z would fold focus drift into the same verdict
    dr   = drift_test(df, first(spatial, min(2, length(spatial))); step_spacing = step_spacing)

    # the pair half, guarded — see PAIR_SCAN_MAX_TRACKS for the measurements. The guard is on the biggest
    # GROUP (`_pair_scan_size`), since that is what the quadratic cost is in.
    n_tracks = length(track_ids_present(df))
    skip_pairs = _pair_scan_size(df, group_col) > max_pair_tracks
    prs = skip_pairs ? _empty_pairs() : _pairs_within_groups(df, spatial, group_col)
    dup  = _twice_tracked(df, spatial; group_col = group_col)      # the pairs the viewer's Next asks about; not quadratic
    pdr  = track_pair_drift(prs)

    slope = msd_log_slope(msd.lag, msd.msd)
    # weighted by samples per lag: short lags carry most of the data and the least noise
    fur = msd_furth_fit(msd.lag, msd.msd, length(spatial); weights = msd.n)
    dbias = track_duration_bias(df, spatial)
    ord = track_order_index(df, spatial)
    # per MOVIE, never pooled: a bearing means nothing across images (`track_headings.jl` header)
    hdg = track_headings(df, spatial; group_col = group_col)
    (msd = msd, acor = acor, plane = (profile = prof, verdict = pl),
     drift = (test = dr, pairs = pdr), pairs = prs, duplicates = dup,
     furth = fur, durationBias = dbias, order = ord, headings = hdg,
     summary = (msdSlope = slope, motionKind = msd_motion_kind(slope),
                persistenceLag = persistence_lag(acor.lag, acor.acor),
                # a bounded P is not a number to compare across images (`msd_furth_fit`), and past
                # the lags M trades off against it — the cohort sees NaN, the panel sees the bound
                furthM = fur.ok ? fur.M : NaN, furthP = fur.p_bound === :none ? fur.P : NaN,
                furthSigma = fur.sigma, furthPBound = fur.p_bound,
                durationRho = dbias.rho,
                orderMean = isempty(ord.phi) ? NaN : sum(ord.phi .* ord.n) / sum(ord.n),
                orderChance = isempty(ord.chance) ? NaN : sum(ord.chance .* ord.n) / sum(ord.n),
                driftP = dr.p, driftMeanStep = dr.mean_step,
                pairAngleFar = pdr.mean_angle_far, pairsSkipped = skip_pairs,
                planeAngleNear = pl.mean_angle_near, planeAngleFar = pl.mean_angle_far,
                # without sizes nobody looked, which is not 0
                nDuplicatePairs = "volume" in names(df) ? length(dup) : nothing, nTracks = n_tracks))
end

"""
    track_diagnostic_findings(diag) -> Vector{Dict{String,Any}}

The diagnostics as QC findings (`write_qc` shape: `kind`, `short`, `long`). Advisory only — every one
of these can be the correct biology, so none is ever an `error`.

This is what makes the battery routine: a tracking run banks these whether or not anyone opens the
plot, which is the difference between a diagnostic that exists and one that gets used.
"""
function track_diagnostic_findings(diag)::Vector{Dict{String,Any}}
    out = Dict{String,Any}[]
    s = diag.summary

    # Text lives in `QC_TEXT` (app/src/qc/text.jl), not here — same rule as every other findings function,
    # so the wording can be reviewed as a set and re-rendered at read time.
    diag.drift.test.drifting &&
        push!(out, qc_finding("warn", "tracking.field_drift";
                              value = string(round(diag.drift.test.p; sigdigits = 2)),
                              detail = "mean step $(round.(diag.drift.test.mean_step; digits = 3)) µm " *
                                       "over $(diag.drift.test.n) steps " *
                                       "$(diag.drift.test.step_spacing) frames apart"))

    (isfinite(s.msdSlope) && s.msdSlope < MSD_SLOPE_CONFINED) &&
        push!(out, qc_finding("warn", "tracking.msd_confined";
                              value = string(round(s.msdSlope; digits = 2)),
                              detail = "motion reads as $(s.motionKind)"))

    diag.plane.verdict.suspect &&
        push!(out, qc_finding("warn", "tracking.plane_artefact";
                              value = string(round(s.planeAngleNear; digits = 1)),
                              detail = "$(diag.plane.verdict.n_near) steps nearest the plane; " *
                                       "farther steps average $(round(s.planeAngleFar; digits = 1))°"))

    diag.durationBias.biased &&
        push!(out, qc_finding("warn", "tracking.duration_bias";
                              value = string(round(diag.durationBias.rho; digits = 2)),
                              detail = "Spearman ρ of per-track speed vs duration over " *
                                       "$(diag.durationBias.n) tracks"))

    something(s.nDuplicatePairs, 0) > 0 &&
        push!(out, qc_finding("warn", "tracking.duplicate_tracks"; count = string(s.nDuplicatePairs)))
    out
end

"""
    track_diagnostics_for(props_path, pixel_res; kwargs...) -> Union{Nothing,NamedTuple}

[`track_diagnostics`] straight from a `labelProps` file: reads the columns, scales the centroids to µm
through the ONE shared conversion, and returns `nothing` when the segmentation has no tracks or no
time axis.

The loader exists so the two callers cannot load differently — the tracking task (which banks the
findings as QC) and `GET /api/tracking/diagnostics` (which draws them). Mirrors
[`track_issues_for`].
"""
function track_diagnostics_for(props_path::AbstractString, pixel_res::AbstractVector{<:Real};
                               kwargs...)
    lp = label_props(props_path)
    ("track_id" in col_names(lp; data_type = :obs)) || return nothing
    spatial  = centroid_columns(lp; order = [:x, :y, :z])
    temporal = temporal_columns(lp)
    (isempty(spatial) || isempty(temporal)) && return nothing
    select_cols(lp, vcat(spatial, temporal, ["track_id"]))
    df = as_df(lp; include_x = false, include_obs = true)
    scale_centroids!(df, pixel_res)          # µm, via the ONE shared conversion
    t_col = first(temporal)
    t_col == "centroid_t" || (df[!, :centroid_t] = df[!, Symbol(t_col)])
    add_cell_volumes!(df, props_path, pixel_res)
    track_diagnostics(df, spatial; kwargs...)
end
