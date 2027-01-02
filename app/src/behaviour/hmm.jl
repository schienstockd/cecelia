# ── hmm.jl — Gaussian HMM over track measurements ────────────────────────────────
#
# Gaussian HMM over per-track measurements. One sequence per track, diagonal-Gaussian emissions
# with an owned weighted M-step (HiddenMarkovModels.jl's Distributions refit has no `suffstats`
# for a diagonal MvNormal, and owning it keeps the independent-per-measurement semantics exact).
# HiddenMarkovModels.jl handles forward-backward, transition re-estimation, and Viterbi.
#
# Per-cell semantics: a track's first cell has no speed and its first two have no angle (see
# track_measures.jl — those land as NaN), nor do cells whose turn touches a missing frame or a
# step of zero length have an angle. Such cells are dropped before fitting and returned as `missing` on join-back. A mid-track drop
# is treated as if its neighbours were contiguous — the fit introduces no state boundary across the
# gap, while `hmm_transitions` records no transition into or out of a cell without a state.
#
# Pure functions over a pooled per-cell DataFrame (built by `pop_df(imgs, uids, …)`); no I/O, no
# HTTP — headless-testable. See docs/MODULES.md (behaviour tasks).

using HiddenMarkovModels: HMM, baum_welch, viterbi
import StatsAPI
import DensityInterface
using DensityInterface: HasDensity
using Random: AbstractRNG, randn
using Statistics: mean, std, median
using DataFrames: DataFrame, nrow

# ── Diagonal-Gaussian emission (independent Normal per measurement) ───────────────

mutable struct DiagGaussEmission
    mu::Vector{Float64}
    sd::Vector{Float64}
end

DensityInterface.DensityKind(::DiagGaussEmission) = HasDensity()
Base.length(d::DiagGaussEmission) = length(d.mu)

function DensityInterface.logdensityof(d::DiagGaussEmission, x)
    s = 0.0
    @inbounds for i in eachindex(x)
        z = (x[i] - d.mu[i]) / d.sd[i]
        s += -0.5 * log(2π) - log(d.sd[i]) - 0.5 * z * z
    end
    s
end

function Base.rand(rng::AbstractRNG, d::DiagGaussEmission)
    [d.mu[i] + d.sd[i] * randn(rng) for i in eachindex(d.mu)]
end

# Weighted MLE (the HMM M-step). `x` = vector of observation vectors, `w` = posterior weights.
# Variance floored to keep states from collapsing onto a single point (degenerate emission).
const _SD_FLOOR = 1e-6
function StatsAPI.fit!(d::DiagGaussEmission, x, w)
    D = length(d.mu)
    W = sum(w)
    fill!(d.mu, 0.0)
    @inbounds for (xi, wi) in zip(x, w), k in 1:D
        d.mu[k] += wi * xi[k]
    end
    d.mu ./= W
    s2 = zeros(D)
    @inbounds for (xi, wi) in zip(x, w), k in 1:D
        s2[k] += wi * (xi[k] - d.mu[k])^2
    end
    s2 ./= W
    @. d.sd = sqrt(max(s2, _SD_FLOOR))
    d
end

# ── Preprocessing helpers ─────────────────────────────────────────────────────────

# Centered running mean over a sequence of observation vectors (per measurement), `k ÷ 2` samples either
# side, so an even `k` spans `k + 1`.
# Edge windows shrink to the available samples (no padding).
function _running_mean_vecs(M::Vector{Vector{Float64}}, k::Int)
    k <= 1 && return M
    n = length(M)
    D = length(first(M))
    h = k ÷ 2
    out = [zeros(D) for _ in 1:n]
    for i in 1:n
        lo = max(1, i - h); hi = min(n, i + h)
        cnt = hi - lo + 1
        @inbounds for d in 1:D
            s = 0.0
            for j in lo:hi
                s += M[j][d]
            end
            out[i][d] = s / cnt
        end
    end
    out
end

# Global per-measurement normalisation (÷ a summary stat) then scaling (÷ sd, no centering),
# applied across all observations in place. `normalise`: measure => "min"|"max"|"median"|"mean".
# `scale_measures`: measures to divide by their (uncentered) standard deviation.
# `measures`/`scale_measures` accept any string vector (an empty selection from the GUI arrives as
# `Vector{Union{}}`, which is not `Vector{String}` — keep the signature abstract to match the public
# `hmm_fit_states`).
function _normalise_scale!(obs::Vector{Vector{Float64}}, measures::AbstractVector{<:AbstractString},
                           normalise::AbstractDict, scale_measures::AbstractVector{<:AbstractString})
    pos = Dict(m => i for (i, m) in enumerate(measures))
    for (m, how) in normalise
        haskey(pos, m) || continue
        d = pos[m]
        col = [o[d] for o in obs]
        v = how == "min"    ? minimum(col) :
            how == "max"    ? maximum(col) :
            how == "median" ? median(col)  : mean(col)
        (v == 0 || !isfinite(v)) && continue
        for o in obs
            o[d] /= v
        end
    end
    for m in scale_measures
        haskey(pos, m) || continue
        d = pos[m]
        col = [o[d] for o in obs]
        s = std(col; corrected=true)
        (s == 0 || !isfinite(s)) && continue
        for o in obs
            o[d] /= s
        end
    end
    obs
end

# Windowed-mode smoothing of a decoded state sequence (per track), `iters` passes, centered
# window of `w ÷ 2` cells either side (an even `w` spans `w + 1`; shorter at the ends).
# Ties broken by smallest state ID for reproducibility.
function _mode_smooth(seq::Vector{Int}, w::Int, iters::Int)
    (w <= 1 || isempty(seq)) && return seq
    n = length(seq)
    h = w ÷ 2
    cur = copy(seq)
    for _ in 1:iters
        nxt = similar(cur)
        for i in 1:n
            lo = max(1, i - h); hi = min(n, i + h)
            counts = Dict{Int,Int}()
            for j in lo:hi
                counts[cur[j]] = get(counts, cur[j], 0) + 1
            end
            best = cur[i]; bestc = -1
            for (s, c) in counts
                if c > bestc || (c == bestc && s < best)
                    best = s; bestc = c
                end
            end
            nxt[i] = best
        end
        cur = nxt
    end
    cur
end

# Deterministic HMM initialisation: order observations by measurement `m`, split into K
# contiguous quantile bins, seed each state's emission from its bin's mean/sd. Transition matrix
# is diagonal-heavy (0.9 self), initial distribution uniform. One `m` can end in a poorer local optimum
# than another, so `_fit_best_start` tries each.
function _init_hmm(obs::Vector{Vector{Float64}}, K::Int, m::Int)
    N = length(obs)
    D = length(first(obs))
    perm = sortperm([o[m] for o in obs])
    bins = [Int[] for _ in 1:K]
    for (rank, idx) in enumerate(perm)
        b = min(K, 1 + (rank - 1) * K ÷ N)
        push!(bins[b], idx)
    end
    dists = DiagGaussEmission[]
    for b in 1:K
        members = isempty(bins[b]) ? collect(1:N) : bins[b]
        mu = [mean(obs[i][d] for i in members) for d in 1:D]
        sd = [max(std([obs[i][d] for i in members]; corrected=false), 1e-3) for d in 1:D]
        push!(dists, DiagGaussEmission(mu, sd))
    end
    init  = fill(1.0 / K, K)
    # 0.9 self-transition, the rest shared out; a single state keeps all of it (a 1-state model is the
    # baseline a log-likelihood comparison across state counts starts from)
    stay  = K == 1 ? 1.0 : 0.9
    off   = (1.0 - stay) / max(K - 1, 1)
    trans = fill(off, K, K)
    for i in 1:K
        trans[i, i] = stay
    end
    HMM(init, trans, dists)
end

# ── Fit statistics ───────────────────────────────────────────────────────────────

# Baum–Welch's own stopping rule (HiddenMarkovModels.jl `baum_welch`, default `atol = 1e-5`): it stops
# once an iteration improves the log-likelihood by less than `atol`. Re-applied to the returned
# trajectory, so "converged" means the optimiser stopped by its own rule, not by running out of
# iterations — a fit that hit `max_iter` still climbing is not a finished fit.
const _BW_ATOL = 1e-5
_bw_converged(evo::AbstractVector) = length(evo) >= 2 && (evo[end] - evo[end-1]) < _BW_ATOL

# Baum–Welch from one start per measurement; the fit with the highest log-likelihood is kept. Fits within
# `_START_TIE` of each other are one optimum reached twice: the earlier start stays, so rounding never picks.
# A start can fail (a state left without cells) where another fits, so only all of them failing is an error.
const _START_TIE = 1e-2
function _fit_best_start(obs::Vector{Vector{Float64}}, K::Int; seq_ends, max_iter::Int)
    best = nothing; failure = nothing
    for m in 1:(K == 1 ? 1 : length(first(obs)))      # every start of a 1-state model is the same
        try
            est, evo = baum_welch(_init_hmm(obs, K, m), obs;
                                  seq_ends=seq_ends, max_iterations=max_iter, atol=_BW_ATOL)
            # the trajectory's last entry is the likelihood BEFORE the final M-step — score the estimate itself
            ll = DensityInterface.logdensityof(est, obs; seq_ends=seq_ends)
            isfinite(ll) || error("HMM fit: the log-likelihood is not finite")
            (best === nothing || ll > best.ll + _START_TIE) && (best = (; est, evo, ll))
        catch e
            e isa Union{ArgumentError,ErrorException} || rethrow()
            failure === nothing && (failure = e)
        end
    end
    best === nothing && throw(failure)
    best
end

"""
    hmm_n_params(K, D) -> Int

Free parameters of a K-state HMM with D-dimensional diagonal-Gaussian emissions: the initial
distribution (K−1), the transition rows (K(K−1)) and a mean + sd per state per measure (2KD).
"""
hmm_n_params(K::Integer, D::Integer) = (K - 1) + K * (K - 1) + 2 * K * D

"""
    hmm_fit_stats(loglik, K, D, n_obs; iterations, converged) -> NamedTuple

Information criteria for one fit (PURE → unit-tested). AIC = 2p − 2LL (Akaike 1974,
doi:10.1109/TAC.1974.1100705); BIC = p·ln(n) − 2LL (Schwarz 1978, doi:10.1214/aos/1176344136), n =
decoded timepoints. Timepoints within a track are not independent, so n overstates the evidence;
both criteria keep falling with K on real movement data (Pohle et al. 2017, doi:10.1007/s13253-017-0283-8)
— they are recorded for comparison, never used to pick K. See docs/todo/HMM_FIT_QUALITY_PLAN.md.
"""
function hmm_fit_stats(loglik::Real, K::Integer, D::Integer, n_obs::Integer;
                       iterations::Integer, converged::Bool)
    p = hmm_n_params(K, D)
    (; logLik = Float64(loglik), nParams = p, nObs = Int(n_obs),
       aic = 2p - 2loglik, bic = p * log(n_obs) - 2loglik,
       iterations = Int(iterations), converged = converged)
end

# ── Fit states ─────────────────────────────────────────────────────────────────

"""
    hmm_fit_states(df, measures; num_states, time_col,
                   group_cols=["uID","value_name","track_id"],
                   noise_filter=0, normalise=Dict(), scale_measures=String[],
                   max_iter=200, return_fit=false) -> Vector{Union{Int,Missing}}

Fit one Gaussian HMM over the `measures` columns of pooled per-cell `df` (one sequence per track,
identified by `group_cols`, ordered within a track by `time_col`) and return a per-row state vector
**aligned to `df`'s rows**. Rows with a `missing`/non-finite value in any measure (track-start cells
with no speed/angle) are excluded from the fit and returned as `missing`.

Preprocessing order: order-within-track → drop NA/Inf → per-track noise filter (running mean) →
global normalise → global scale → fit (best of one start per measure) → Viterbi decode. The order of
`measures` changes nothing.

`return_fit=true` returns `(; states, fit)` instead, `fit` = `hmm_fit_stats` of the final estimate
(`nothing` when nothing was fitted). The log-likelihood is of the PREPROCESSED observations, so two
fits compare only when their measures, filters and normalisation match.
"""
# Fail LOUDLY at the boundary rather than late with `KeyError`, so an upstream rename in `pop_df`
# or a caller feeding the wrong table names — not just its data — the missing columns in one shot.
# (`what` labels the caller so a hmm_states / hmm_transitions mix-up doesn't mislead the reader.)
function _require_cols(df::DataFrame, cols::AbstractVector{<:AbstractString}, what::AbstractString)
    have = Set(names(df))
    miss = [c for c in cols if !(c in have)]
    isempty(miss) && return
    # a missing column is usually a missing STEP — name the task that makes it, since the bare
    # column list reads like a bad param
    is_state(c)  = startswith(c, "live.cell.hmm.")
    is_motion(c) = (startswith(c, "live.cell.") || startswith(c, "live.track.")) && !is_state(c)
    hint = any(is_state, miss) ?
        " — HMM state columns come from behaviour.hmm_states (or behaviour.hmm); run it first" :
        any(is_motion, miss) ?
        " — motion measures come from tracking.track_measures (or tracking.bayesian_track_measures, " *
        "which links and measures in one step); run it on this label set first" : ""
    error("$what: DataFrame is missing column(s) [", join(miss, ", "),
          "] — got [", join(names(df), ", "), "]", hint)
end

function hmm_fit_states(df::DataFrame, measures::AbstractVector{<:AbstractString};
                        num_states::Int,
                        time_col::AbstractString,
                        group_cols::AbstractVector{<:AbstractString}=["uID", "value_name", "track_id"],
                        noise_filter::Int=0,
                        normalise::AbstractDict=Dict{String,String}(),
                        scale_measures::AbstractVector{<:AbstractString}=String[],
                        post_filter::Int=0, post_iterations::Int=1,
                        max_iter::Int=200, return_fit::Bool=false)
    # One fixed order, so the pick order can't reach the fit. Speed first: states are numbered by the first
    # measure's mean, so 1 = slowest whatever else is modelled.
    measures = sort(String.(collect(measures)); by = m -> (m != "live.cell.speed", m))
    _require_cols(df, vcat(measures, String[String(time_col)], String.(group_cols)),
                  "hmm_fit_states")
    n = nrow(df)
    states = Vector{Union{Int,Missing}}(missing, n)
    _out(fit) = return_fit ? (; states, fit) : states
    n == 0 && return _out(nothing)

    _finite(v) = !(v === missing) && v isa Number && isfinite(Float64(v))

    # valid rows: finite in every measure
    valid = trues(n)
    for m in measures
        col = df[!, m]
        @inbounds for i in 1:n
            valid[i] &= _finite(col[i])
        end
    end

    # group valid rows, preserving first-seen group order
    gcols = [df[!, c] for c in group_cols]
    tcol  = df[!, time_col]
    groups = Dict{Tuple,Vector{Int}}()
    order  = Tuple[]
    for i in 1:n
        valid[i] || continue
        key = ntuple(c -> gcols[c][i], length(group_cols))
        haskey(groups, key) || (groups[key] = Int[]; push!(order, key))
        push!(groups[key], i)
    end
    isempty(order) && return _out(nothing)

    seqs    = Vector{Vector{Float64}}[]   # per-track obs vectors
    seq_idx = Vector{Int}[]               # original row indices, aligned
    mcols = [_col_or(df[!, m], NaN) for m in measures]   # each measure once (only valid rows are read), never `df[i, m]` per cell
    for key in order
        idxs = sort(groups[key]; by=i -> Float64(tcol[i]))
        M = [Float64[mc[i] for mc in mcols] for i in idxs]
        noise_filter > 1 && (M = _running_mean_vecs(M, noise_filter))
        push!(seqs, M)
        push!(seq_idx, idxs)
    end

    obs = reduce(vcat, seqs)
    _normalise_scale!(obs, measures, normalise, scale_measures)
    seq_ends = cumsum(length.(seqs))

    est, evo, ll = _fit_best_start(obs, num_states; seq_ends=seq_ends, max_iter=max_iter)
    fit = return_fit ? hmm_fit_stats(ll, num_states, length(measures), length(obs);
                                     iterations=length(evo), converged=_bw_converged(evo)) : nothing
    q = viterbi(est, obs; seq_ends=seq_ends)
    q = q isa Tuple ? first(q) : q
    # number the states by their mean of the first measure (then the next), whichever start won
    number = invperm(sortperm([d.mu for d in est.dists]))
    q = [number[Int(k)] for k in q]

    # scatter per sequence (so post-filter smoothing stays within a track)
    start = 1
    for (s, idxs) in enumerate(seq_idx)
        stop = seq_ends[s]
        seg = Int[Int(q[k]) for k in start:stop]
        post_filter > 1 && (seg = _mode_smooth(seg, post_filter, max(post_iterations, 1)))
        @inbounds for (j, i) in enumerate(idxs)
            states[i] = seg[j]
        end
        start = stop + 1
    end
    _out(fit)
end

# ── Transitions ──────────────────────────────────────────────────────────────────

# State columns arrive here two ways: as Ints from an in-memory fresh fit, or as Strings read back
# from a categorical obs column (composite hmm_states → hmm_transitions). Normalise ONCE at the
# read boundary — one canonical `Vector{Union{String,Missing}}` — so the transition loop only asks
# "missing or not?". The audit called out the scattered Int-vs-String defensive checks; this is
# where they belonged all along.
function _normalise_state_col(col)::Vector{Union{String,Missing}}
    out = Vector{Union{String,Missing}}(missing, length(col))
    @inbounds for i in eachindex(col)
        v = col[i]
        v === missing && continue
        if v isa Number
            isfinite(Float64(v)) || continue                 # NaN/Inf → missing
            out[i] = string(v isa Integer ? v : Int(round(v)))
        else
            s = strip(string(v))
            isempty(s) && continue                           # ""/whitespace → missing
            out[i] = String(s)
        end
    end
    out
end

"""
    hmm_transitions(df, state_cols; time_col, group_cols=["uID","value_name","track_id"],
                    include_start=false, include_self=true) -> Vector{Union{String,Missing}}

Per-cell HMM transition labels. First the **hybrid** state is formed by pasting `state_cols` with
`.` (combining several independently-fit models — the cross-model hybrid). Then, within each track
(ordered by `time_col`), the lagged transition `"<prev>_<cur>"` is emitted per cell:

- a cell with any `missing`/NaN state column has a `missing` hybrid → `missing` transition;
- `include_start` labels a cell with no state before it — a track's first, or the first after a cell
  without one — `"NA_<cur>"`, only together with `include_self`;
- `include_self` keeps self-transitions (`prev == cur`).
"""
function hmm_transitions(df::DataFrame, state_cols::AbstractVector{<:AbstractString};
                         time_col::AbstractString,
                         group_cols::AbstractVector{<:AbstractString}=["uID", "value_name", "track_id"],
                         include_start::Bool=false, include_self::Bool=true)
    state_cols = String.(collect(state_cols))
    _require_cols(df, vcat(state_cols, String[String(time_col)], String.(group_cols)),
                  "hmm_transitions")
    n = nrow(df)
    trans = Vector{Union{String,Missing}}(missing, n)
    n == 0 && return trans

    # hybrid per row (missing if any state col is absent)
    hybrid = Vector{Union{String,Missing}}(missing, n)
    norm_cols = [_normalise_state_col(df[!, c]) for c in state_cols]
    for i in 1:n
        ok = true
        parts = String[]
        for c in 1:length(state_cols)
            v = norm_cols[c][i]
            if v === missing
                ok = false
                break
            end
            push!(parts, v)
        end
        ok && (hybrid[i] = join(parts, "."))
    end

    # group, order by time, lag within track
    gcols = [df[!, c] for c in group_cols]
    tcol  = df[!, time_col]
    groups = Dict{Tuple,Vector{Int}}()
    order  = Tuple[]
    for i in 1:n
        key = ntuple(c -> gcols[c][i], length(group_cols))
        haskey(groups, key) || (groups[key] = Int[]; push!(order, key))
        push!(groups[key], i)
    end

    for key in order
        idxs = sort(groups[key]; by=i -> Float64(tcol[i]))
        prev = missing                       # lag = shift(hybrid) — includes missing values
        for i in idxs
            cur = hybrid[i]
            if cur === missing
                prev = cur
                continue
            end
            if prev === missing
                # track start, or after a cell without a state
                include_start && include_self && (trans[i] = "NA_" * cur)
            elseif include_self || prev != cur
                trans[i] = prev * "_" * cur
            end
            prev = cur
        end
    end
    trans
end
