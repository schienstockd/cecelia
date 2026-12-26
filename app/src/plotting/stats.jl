# Between-group hypothesis tests for summary plots.
#
# Pure module: input is `label => Vector{Float64}`, output is a `StatsResult` that travels through
# `POST /api/plot_data` as the `comparisons` field. The plot layer decides whether to render it —
# stats.jl only computes. Rendering conventions (bracket geometry, p-value format, star ladder)
# are locked in docs/todo/STATS_ANNOTATIONS_PLAN.md → S0.
#
# No `write_qc` — cross-series, ephemeral, no `value_name`. See STATS_ANNOTATIONS_PLAN.md → D10.
# Its QC rides the result instead: `stats_qc_findings` (below) → `comparisons.findings`, catalog
# text like every other finding, shown under the test name in the plot options.
#
# Test selection follows Prism defaults (non-parametric):
#   2 groups   → Mann-Whitney U (`:mannwhitney`); Welch's t-test (`:ttest`) opt-in.
#   >2 groups  → Kruskal-Wallis   (`:kruskal`);    one-way ANOVA (`:anova`) opt-in.
# Pairwise post-hoc uses the same test as the omnibus, Bonferroni-adjusted (uncontroversial, no
# extra dep). Dunn/Tukey deferred.

using HypothesisTests
using Statistics: mean, median
using Distributions: Chisq, FDist, ccdf

struct StatsResult
    test::Symbol                       # :ttest, :mannwhitney, :anova, :kruskal
    groups::Vector{String}             # stable order (insertion order of the input dict)
    n::Vector{Int}
    means::Vector{Float64}
    medians::Vector{Float64}
    statistic::Float64                 # omnibus test statistic (NaN if a test type exposes none)
    p_value::Float64                   # omnibus p (two-tailed for 2-group tests)
    significance::String               # ns / * / ** / *** / ****   (GP-style ladder)
    method_note::String                # human-readable, e.g. "Mann-Whitney U (two-sided)"
    auto_reason::String                # why `:auto` chose this test; "" when the caller named it
    comparison_pairs::Vector{Tuple{String,String,Float64,String}}  # (a, b, p_adj, significance)
    letters::Vector{String}            # compact letter display, per group (parallel to `groups`)
end

# GP-style star ladder — STATS_ANNOTATIONS_PLAN.md → S0-1.
function _significance(p::Real)::String
    isnan(p)      && return ""
    p > 0.05      && return "ns"
    p > 0.01      && return "*"
    p > 0.001     && return "**"
    p > 0.0001    && return "***"
    return "****"
end

# Bonferroni: multiply each p by the number of tests, clamp to [0, 1].
_bonferroni(ps::Vector{<:Real}) = clamp.(ps .* length(ps), 0.0, 1.0)

# Holm's step-down adjustment: the k-th smallest of m p values times (m − k + 1), never below an earlier
# one, clamped to 1. Holds the family-wise error like Bonferroni and is never stricter. Holm 1979, Scand J
# Stat 6(2):65–70 (jstor.org/stable/4615733); the values of R's `p.adjust(p, "holm")`.
function _holm(ps::Vector{<:Real})::Vector{Float64}
    m = length(ps)
    out = Vector{Float64}(undef, m)
    worst = 0.0
    for (k, i) in enumerate(sortperm(ps))
        worst = max(worst, min(1.0, (m - k + 1) * ps[i]))
        out[i] = worst
    end
    out
end

# Which test we run when the caller says `:auto`.
_auto_test(n_groups::Int)::Symbol = n_groups == 2 ? :mannwhitney : :kruskal

# …and WHY, stated by the side that decides. The UI showed the resolved test name but never its basis
# ("why that test?"), and deriving the explanation in the frontend would fork the rule: change
# `_auto_test` and the tooltip would quietly start lying. Both non-parametric, hence "(rank-based)" —
# `:auto` never assumes normality, so it is safe on the distributions we plot without a normality check.
_auto_reason(n_groups::Int)::String =
    n_groups == 2 ? "2 groups → Mann-Whitney U (rank-based)" :
                    "$(n_groups) groups → Kruskal-Wallis (rank-based)"

# Extract the "the statistic" scalar. HypothesisTests hides these under differently named fields
# per test — grab whatever's there; NaN if the field is missing (StatsResult.statistic is
# diagnostic, not load-bearing).
function _stat_of(r)::Float64
    for f in (:U, :t, :F, :H, :W, :Z, :z)
        hasfield(typeof(r), f) && return float(getfield(r, f))
    end
    NaN
end

"""
    run_stats(groups; test=:auto) -> StatsResult

Compute between-group significance testing. `groups` is any iterable of `label => values` pairs
(Vector, tuple, or `AbstractDict` — plain `Dict` iteration order is implementation-defined, so
pass a Vector of Pairs or an `OrderedDict` when order matters).

Errors if any group is empty, if fewer than two groups are passed, or if a two-group test is
requested with a different group count.
"""
function run_stats(groups; test::Symbol=:auto)::StatsResult
    labels = String[]
    values = Vector{Float64}[]
    for p in groups
        push!(labels, String(first(p)))
        push!(values, Float64.(collect(last(p))))
    end

    n_groups = length(labels)
    n_groups < 2 && throw(ArgumentError("run_stats needs ≥2 groups (got $n_groups)"))
    for (lbl, v) in zip(labels, values)
        isempty(v) && throw(ArgumentError("group \"$lbl\" is empty"))
    end

    auto_reason = test === :auto ? _auto_reason(n_groups) : ""
    test = test === :auto ? _auto_test(n_groups) : test

    ns      = length.(values)
    means   = mean.(values)
    medians = median.(values)

    stat, p, note = _run_omnibus(test, values)
    pairs        = _pairwise(values, labels, test)
    letters      = _cld_letters(labels, pairs)

    StatsResult(test, labels, ns, means, medians, stat, p, _significance(p), note, auto_reason,
                pairs, letters)
end

"""
    stats_qc_findings(n, n_images; test = :mannwhitney) -> Vector{Dict}

PURE. QC for a between-group test, from each group's value count `n`, the number of distinct images its
values came from `n_images` (parallel vectors), and the test that ran. The replicate is the image:
- `stats.cells_as_replicates` — some group has more values than images, so the test counts cells or
  tracks (not images) as independent samples;
- `stats.few_replicates` (2 groups) — with this many images per group the exact rank test can't reach
  `CLAIM_ALPHA` (`claim_min_p_unpaired`, the claim recital's S2 rule), whatever the data;
- `stats.few_replicates_pairs` (>2 groups) — no bracket on the smallest group can reach it: the best
  floor over its pairs, times the number of pairs (the Bonferroni factor `_pairwise` applies to the
  brackets). The omnibus test still can be significant.
The floor binds only an EXACT rank test, so it is claimed only when `test` is a rank test
(`:mannwhitney`, `:kruskal`), `exact` (every pair on the smallest group ran exact — `rank_tests_exact`; the
tie-corrected approximation HypothesisTests switches to has no such floor), and every value is an image
(with pooled cells the test's n is cells, and `stats.cells_as_replicates` already says to fix that
first). No thresholds of its own: the floor and alpha are the claim checks'.
"""
function stats_qc_findings(n::AbstractVector{<:Integer}, n_images::AbstractVector{<:Integer};
                           test::Symbol = :mannwhitney, exact::Bool = true)
    findings = Any[]
    k = length(n)
    k >= 2 && k == length(n_images) || return findings
    units = [min(a, b) for (a, b) in zip(n, n_images)]
    if any(n_images .< n)
        push!(findings, qc_finding("warn", "stats.cells_as_replicates";
            detail = Dict{String,Any}("n" => collect(n), "nImages" => collect(n_images))))
        return findings
    end
    (exact && test in (:mannwhitney, :kruskal)) || return findings
    # the smallest group's brackets: the best any of them can reach, Bonferroni included
    s = argmin(units)
    npairs = k == 2 ? 1 : k * (k - 1) ÷ 2
    floor = min(1.0, minimum(claim_min_p_unpaired(units[s], units[j]) for j in 1:k if j != s) * npairs)
    floor > CLAIM_ALPHA && push!(findings, qc_finding("warn",
        k == 2 ? "stats.few_replicates" : "stats.few_replicates_pairs";
        n = units[s], p = round(floor; sigdigits = 3),
        detail = Dict{String,Any}("units" => units, "minP" => floor, "nPairs" => npairs,
                                  "alpha" => CLAIM_ALPHA)))
    findings
end

# Values without any spread leave a t or F undefined (HypothesisTests throws, or answers 0 or NaN): no
# difference at all is p = 1, and constants that differ have no p.
_no_spread_p(same::Bool)::Float64 = same ? 1.0 : NaN
# A spread this small next to the values is rounding, not spread (0.4 − 0.1 and 0.5 − 0.2 differ in the last bit).
const _SPREAD_EPS = 1e-12
_no_spread(v; scale = maximum(abs, v))::Bool = maximum(v) - minimum(v) <= _SPREAD_EPS * scale

# Welch's t-test as (statistic, p).
function _welch(a::Vector{Float64}, b::Vector{Float64})
    _no_spread(a) && _no_spread(b) && return (NaN, _no_spread_p(_no_spread(vcat(a, b))))
    r = UnequalVarianceTTest(a, b)
    (_stat_of(r), pvalue(r))
end

function _run_omnibus(test::Symbol, vals::Vector{Vector{Float64}})
    n = length(vals)
    if test === :ttest
        n == 2 || throw(ArgumentError("ttest requires 2 groups (got $n)"))
        return (_welch(vals[1], vals[2])..., "Welch's t-test (two-sided)")
    elseif test === :mannwhitney
        n == 2 || throw(ArgumentError("mannwhitney requires 2 groups (got $n)"))
        r = MannWhitneyUTest(vals[1], vals[2])
        return (_stat_of(r), pvalue(r), "Mann-Whitney U (two-sided)")
    elseif test === :anova
        n >= 2 || throw(ArgumentError("anova requires ≥2 groups (got $n)"))
        all(_no_spread, vals) && return (NaN, _no_spread_p(_no_spread(first.(vals))), "One-way ANOVA")
        r = OneWayANOVATest(vals...)
        return (_stat_of(r), pvalue(r), "One-way ANOVA")
    elseif test === :kruskal
        n >= 2 || throw(ArgumentError("kruskal requires ≥2 groups (got $n)"))
        allequal(Iterators.flatten(vals)) && return (NaN, _no_spread_p(true), "Kruskal-Wallis")
        r = KruskalWallisTest(vals...)
        return (_stat_of(r), pvalue(r), "Kruskal-Wallis")
    else
        throw(ArgumentError("unknown test: $(test)"))
    end
end

# Compact Letter Display (Piepho 2004 insert-and-absorb). Given the pairwise-significance verdicts,
# assign each group a set of letters such that two groups SHARE a letter iff their pairwise test was
# NOT significant. Groups that share no letter are significantly different. Standard post-hoc
# reporting convention in biology journals; scales to N groups without the pairwise-bracket stack.
# Empty input (2-group tests carry no `pairs`) → one letter per group (all "a") is meaningless, so
# return `""` per group and let the caller decide whether to render.
#
# Piepho, H.-P. (2004). "An algorithm for a letter-based representation of all-pairwise comparisons."
# Journal of Computational and Graphical Statistics, 13(2): 456-466.
function _cld_letters(labels::Vector{String},
                     pairs::Vector{Tuple{String,String,Float64,String}};
                     alpha::Float64 = 0.05)::Vector{String}
    n = length(labels)
    (n == 0 || isempty(pairs)) && return fill("", n)
    idx = Dict(l => i for (i, l) in enumerate(labels))
    # Insert-and-absorb: start with one column (all groups share letter "a"); for each SIGNIFICANT
    # pair (i,j), split every column that contains both i and j into two — one with j removed, one
    # with i removed — then absorb subset-dominated columns. What's left are the maximal cliques of
    # the "not-significantly-different" graph.
    cols = BitVector[trues(n)]
    for (a, b, p_adj, _sig) in pairs
        (p_adj <= alpha) || continue
        (haskey(idx, a) && haskey(idx, b)) || continue
        i = idx[a]; j = idx[b]
        new_cols = BitVector[]
        for c in cols
            if c[i] && c[j]
                c1 = copy(c); c1[j] = false; any(c1) && push!(new_cols, c1)
                c2 = copy(c); c2[i] = false; any(c2) && push!(new_cols, c2)
            else
                push!(new_cols, c)
            end
        end
        cols = _cld_absorb(new_cols)
    end
    # Stable letter order: column with the earliest (lowest-index) member gets 'a', next 'b', …
    sort!(cols; by = c -> findfirst(identity, c) === nothing ? typemax(Int) : findfirst(identity, c))
    out = fill("", n)
    for (k, c) in enumerate(cols), i in 1:n
        c[i] && (out[i] *= _cld_letter(k))
    end
    out
end

# 1 → "a", 2 → "b", …, 26 → "z", 27 → "aa", 28 → "ab", … (base-26, lowercase; sufficient for any
# real group count — 15 groups worst case with 15 pairwise-distinct clusters = "o").
function _cld_letter(k::Int)::String
    k = k - 1
    s = ""
    while k >= 0
        s = string(Char('a' + k % 26)) * s
        k = div(k, 26) - 1
    end
    s
end

# Absorb: drop any column that is a PROPER subset of another (its clique is not maximal). Also
# dedup exact duplicates (keep the first). O(K^2) columns; K ≤ number of pairwise-distinct maximal
# cliques ≤ N, so this is safely small for our group counts.
function _cld_absorb(cols::Vector{BitVector})::Vector{BitVector}
    keep = trues(length(cols))
    for i in eachindex(cols), j in eachindex(cols)
        (i == j || !keep[i]) && continue
        # cols[i] ⊆ cols[j]?
        subset = true
        for k in eachindex(cols[i])
            if cols[i][k] && !cols[j][k]; subset = false; break; end
        end
        if subset
            # equal? keep the earlier index only
            equal = cols[i] == cols[j]
            if equal && i > j; keep[i] = false
            elseif !equal;      keep[i] = false
            end
        end
    end
    cols[keep]
end

# Pairwise post-hoc between every pair of groups, Bonferroni-corrected. For a 2-group test the
# omnibus IS the pair, so this returns [].
"""
    rank_tests_exact(vals) -> Bool

Whether every Mann-Whitney on the SMALLEST group (fewest values) runs EXACT — the brackets the
replicate floor in `stats_qc_findings` speaks about — by HypothesisTests' own choice (`MannWhitneyUTest`
picks the exact test at ≤10 values, or ≤50 with no ties; otherwise the tie-corrected normal
approximation, which no exact floor binds). Pairs between other groups don't matter: the floor says
nothing about them.
"""
function rank_tests_exact(vals::AbstractVector)::Bool
    length(vals) >= 2 || return false
    s = argmin(length.(vals))
    all(MannWhitneyUTest(vals[s], vals[j]) isa ExactMannWhitneyUTest for j in eachindex(vals) if j != s)
end

function _pairwise(vals::Vector{Vector{Float64}}, labels::Vector{String}, test::Symbol)
    n = length(vals)
    n == 2 && return Tuple{String,String,Float64,String}[]

    pair_test = test in (:ttest, :anova) ? :ttest : :mannwhitney
    raw_ps  = Float64[]
    ab_list = Tuple{String,String}[]
    for i in 1:n-1, j in i+1:n
        push!(raw_ps, pair_test === :ttest ? _welch(vals[i], vals[j])[2] :
                                             pvalue(MannWhitneyUTest(vals[i], vals[j])))
        push!(ab_list, (labels[i], labels[j]))
    end
    adj = _bonferroni(raw_ps)
    [(ab_list[k][1], ab_list[k][2], adj[k], _significance(adj[k])) for k in eachindex(ab_list)]
end

# ── Paired (within-unit) comparison ────────────────────────────────────────────────────────────────
# When every unit (an image, or the design's replicate) carries a value in every compared group — the
# populations of one image — the unit is a block and the test compares the groups WITHIN it, which an
# unpaired test can't: it treats the populations of one image as independent samples and loses the
# image-to-image spread it should cancel. Lord et al. 2020, SuperPlots, J Cell Biol 219(6):e202001064,
# doi:10.1083/jcb.202001064. The unpaired test names map to their paired forms, so the Test menu keeps
# one meaning per entry (rank-based or parametric):
#   2 groups   → Wilcoxon signed-rank (`:signedrank`); paired t-test (`:pairedttest`) for `:ttest`.
#   >2 groups  → Friedman (`:friedman`); repeated-measures ANOVA (`:rmanova`) for `:anova`.
# Pairwise post-hoc: signed-rank (rank family) or paired t (parametric), Bonferroni-adjusted.
function _paired_test(test::Symbol, k::Int)::Symbol
    test === :auto        && return k == 2 ? :signedrank : :friedman
    test === :mannwhitney && return :signedrank
    test === :kruskal     && return :friedman
    test === :ttest       && return :pairedttest
    test === :anova       && return :rmanova
    throw(ArgumentError("unknown test: $(test)"))
end

_paired_auto_reason(k::Int)::String =
    k == 2 ? "2 groups, paired → Wilcoxon signed-rank (rank-based)" :
             "$(k) groups, paired → Friedman (rank-based)"

# average ranks within one vector (ties share the mean of their positions) and the tie sizes
function _tied_ranks(v::AbstractVector{<:Real})
    p = sortperm(v); r = similar(v, Float64); ties = Int[]
    i = 1
    while i <= length(v)
        j = i
        while j < length(v) && v[p[j+1]] == v[p[i]]; j += 1; end
        r[p[i:j]] .= (i + j) / 2
        j > i && push!(ties, j - i + 1)
        i = j + 1
    end
    r, ties
end

"""
    friedman_test(m) -> (Q, p)

Friedman's rank test for `m` (rows = blocks/units, columns = groups), tie-corrected, p from the
χ²(k−1) approximation — Friedman, M. (1937), JASA 32(200):675–701, doi:10.1080/01621459.1937.10503522;
tie correction as R's `friedman.test` (Hollander & Wolfe 1973). Golden values from R in the test suite.
"""
function friedman_test(m::AbstractMatrix{<:Real})
    n, k = size(m)
    (n >= 2 && k >= 2) || throw(ArgumentError("friedman needs ≥2 units and ≥2 groups (got $n×$k)"))
    R = zeros(k); tiesum = 0.0
    for i in 1:n
        r, ties = _tied_ranks(view(m, i, :))
        R .+= r
        tiesum += sum(t^3 - t for t in ties; init = 0)
    end
    Q = 12 / (n * k * (k + 1)) * sum(abs2, R) - 3n * (k + 1)
    C = 1 - tiesum / (n * (k^3 - k))
    C <= 0 && return (NaN, _no_spread_p(true))      # every unit ties every group: nothing differs
    Q /= C
    (Q, ccdf(Chisq(k - 1), Q))
end

"""
    rm_anova(m) -> (F, p)

One-way repeated-measures ANOVA for `m` (rows = units, columns = groups): the unit's own level is
removed from the error term, F = MS_groups / MS_residual on (k−1, (k−1)(n−1)) df. No sphericity
correction. Golden values from R `aov(y ~ g + Error(unit/g))` in the test suite.
"""
function rm_anova(m::AbstractMatrix{<:Real})
    n, k = size(m)
    (n >= 2 && k >= 2) || throw(ArgumentError("rmanova needs ≥2 units and ≥2 groups (got $n×$k)"))
    g = mean(m)
    units, groups = mean(m; dims = 2), mean(m; dims = 1)
    ss_grp  = n * sum(abs2, groups .- g)
    ss_err  = sum(abs2, m .- units .- groups .+ g)
    df1, df2 = k - 1, (k - 1) * (n - 1)
    all(allequal, eachrow(m)) && return (NaN, _no_spread_p(true))
    ss_err <= (_SPREAD_EPS * maximum(abs, m))^2 * n * k && return (NaN, _no_spread_p(false))
    F = (ss_grp / df1) / (ss_err / df2)
    (F, ccdf(FDist(df1, df2), F))
end

function _paired_two(test::Symbol, a::Vector{Float64}, b::Vector{Float64})
    note = test === :pairedttest ? "Paired t-test (two-sided)" : "Wilcoxon signed-rank (two-sided)"
    d = a .- b
    all(iszero, d) && return (NaN, 1.0, note)      # no unit differs: neither statistic is defined
    test === :pairedttest && _no_spread(d; scale = max(maximum(abs, a), maximum(abs, b))) && return (NaN, _no_spread_p(false), note)
    r = test === :pairedttest ? OneSampleTTest(a, b) : SignedRankTest(a, b)
    (_stat_of(r), pvalue(r), note)
end

"""
    run_stats_paired(labels, m; test=:auto) -> StatsResult

The paired counterpart of `run_stats`: `m` holds one row per unit and one column per group (`labels`),
complete cases only — the caller keeps the units every group holds (`replicate_pairing`'s `shared`).
`test` is the Test menu's name (`:auto`, `:mannwhitney`, `:ttest`, `:kruskal`, `:anova`), mapped to its
paired form by `_paired_test`.
"""
function run_stats_paired(labels::Vector{String}, m::AbstractMatrix{<:Real}; test::Symbol = :auto)::StatsResult
    n, k = size(m)
    k == length(labels) || throw(ArgumentError("$(length(labels)) labels for $k groups"))
    k < 2 && throw(ArgumentError("run_stats_paired needs ≥2 groups (got $k)"))
    n < 2 && throw(ArgumentError("run_stats_paired needs ≥2 paired units (got $n)"))
    auto_reason = test === :auto ? _paired_auto_reason(k) : ""
    t = _paired_test(test, k)
    # two groups: the omnibus IS the pair, so the k-group names fall to their 2-group form
    k == 2 && (t = t in (:pairedttest, :rmanova) ? :pairedttest : :signedrank)
    cols = [Float64.(m[:, j]) for j in 1:k]
    stat, p, note = if t in (:signedrank, :pairedttest)
        k == 2 || throw(ArgumentError("$t requires 2 groups (got $k)"))
        _paired_two(t, cols[1], cols[2])
    elseif t === :friedman
        (friedman_test(m)..., "Friedman")
    else
        (rm_anova(m)..., "Repeated-measures ANOVA")
    end
    pair_test = t in (:pairedttest, :rmanova) ? :pairedttest : :signedrank
    pairs = Tuple{String,String,Float64,String}[]
    if k > 2
        raw = Float64[]; ab = Tuple{String,String}[]
        for i in 1:k-1, j in i+1:k
            push!(raw, _paired_two(pair_test, cols[i], cols[j])[2]); push!(ab, (labels[i], labels[j]))
        end
        adj = _bonferroni(raw)
        pairs = [(ab[q][1], ab[q][2], adj[q], _significance(adj[q])) for q in eachindex(ab)]
    end
    StatsResult(t, labels, fill(n, k), mean.(cols), median.(cols), stat, p, _significance(p),
                note * " — paired by unit", auto_reason, pairs, _cld_letters(labels, pairs))
end

"""
    stats_paired_qc_findings(n_units, k, n_all; test) -> Vector{Dict}

PURE. QC for a paired comparison over `n_units` complete units (of `n_all` units in the plot) and `k`
groups: `stats.partly_paired` when units without every group were left out; `stats.few_replicates` /
`stats.few_replicates_pairs` when an exact signed-rank (2/2ⁿ, `claim_min_p_paired`) can't reach
`CLAIM_ALPHA` — for >2 groups the floor times the Bonferroni factor of the brackets.
"""
function stats_paired_qc_findings(n_units::Integer, k::Integer, n_all::Integer; test::Symbol = :signedrank)
    findings = Any[]
    n_all > n_units && push!(findings, qc_finding("info", "stats.partly_paired"; n = n_units, total = n_all,
        detail = Dict{String,Any}("units" => n_units, "unitsAll" => n_all)))
    test in (:signedrank, :friedman) || return findings
    npairs = k == 2 ? 1 : k * (k - 1) ÷ 2
    floor = min(1.0, claim_min_p_paired(n_units) * npairs)
    floor > CLAIM_ALPHA && push!(findings, qc_finding("warn",
        k == 2 ? "stats.few_replicates" : "stats.few_replicates_pairs";
        n = n_units, p = round(floor; sigdigits = 3),
        detail = Dict{String,Any}("units" => n_units, "minP" => floor, "nPairs" => npairs,
                                  "alpha" => CLAIM_ALPHA, "paired" => true)))
    findings
end
