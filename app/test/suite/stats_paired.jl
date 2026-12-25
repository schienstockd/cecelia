# Paired (within-unit) comparison — stats.jl `run_stats_paired`, plot_data.jl `_stats_from_series(paired)`.
# Golden values from R 4.x on the same matrix (rows = images, columns = populations; row 5 ties):
#   friedman.test(m)                                → Q = 8.315789, p = 0.01564045
#   summary(aov(y ~ g + Error(b/g)))                → F = 64.75 on (2, 8), p = 1.15e-05
#   wilcox.test(m[,1], m[,3], paired = TRUE)        → V = 0, p = 0.0625 (exact)
#   t.test(m[,1], m[,3], paired = TRUE)             → t = -10.67642, p = 0.0004359797

const _PAIRED_M = [2.1 1.7 4.8; 2.4 2.0 5.5; 1.9 2.2 4.1; 3.0 2.5 5.9; 2.6 2.6 4.4]

@testset "paired tests match R" begin
    Q, p = Cecelia.friedman_test(_PAIRED_M)
    @test isapprox(Q, 8.315789; atol = 1e-6) && isapprox(p, 0.01564045; atol = 1e-7)
    F, pf = Cecelia.rm_anova(_PAIRED_M)
    @test isapprox(F, 64.75; atol = 0.01) && isapprox(pf, 1.15e-5; rtol = 0.01)
    _, pw, _ = Cecelia._paired_two(:signedrank, _PAIRED_M[:, 1], _PAIRED_M[:, 3])
    @test isapprox(pw, 0.0625; atol = 1e-9)
    t, pt, _ = Cecelia._paired_two(:pairedttest, _PAIRED_M[:, 1], _PAIRED_M[:, 3])
    @test isapprox(t, -10.67642; atol = 1e-4) && isapprox(pt, 0.0004359797; rtol = 1e-5)
end

@testset "run_stats_paired: test names map to their paired forms" begin
    L = ["a", "b", "c"]
    @test Cecelia.run_stats_paired(L, _PAIRED_M).test === :friedman
    @test Cecelia.run_stats_paired(L, _PAIRED_M; test = :anova).test === :rmanova
    r2 = Cecelia.run_stats_paired(L[1:2], _PAIRED_M[:, 1:2]; test = :kruskal)
    @test r2.test === :signedrank && isempty(r2.comparison_pairs)
    @test Cecelia.run_stats_paired(L[1:2], _PAIRED_M[:, 1:2]; test = :ttest).test === :pairedttest
    r = Cecelia.run_stats_paired(L, _PAIRED_M)
    # 3 pairs of 5 units: exact signed-rank floor 2/2^5 = 0.0625, × 3 (Bonferroni) → clamped 0.1875
    @test length(r.comparison_pairs) == 3 && all(x[3] >= 0.1875 - 1e-12 for x in r.comparison_pairs)
    @test r.n == [5, 5, 5]
    @test_throws ArgumentError Cecelia.run_stats_paired(L, _PAIRED_M[1:1, :])
end

@testset "_stats_from_series: pairs on the units every series holds" begin
    # one value per image per population (image as the unit); image i5 lacks population c
    mk(vals, ids) = DataFrame(uID = ids, v = vals)
    ids = ["i$k" for k in 1:5]
    g = [(uid = "", vn = "B", sid = "B/a", grp = "", sub = mk(_PAIRED_M[:, 1], ids)),
         (uid = "", vn = "B", sid = "B/b", grp = "", sub = mk(_PAIRED_M[:, 2], ids)),
         (uid = "", vn = "B", sid = "B/c", grp = "", sub = mk(_PAIRED_M[1:4, 3], ids[1:4]))]
    un = Cecelia._stats_from_series(g, "v", :auto)
    @test un["test"] == "kruskal" && un["pairing"] == "partial" && !haskey(un, "paired")
    pr = Cecelia._stats_from_series(g, "v", :auto; paired = true)
    @test pr["test"] == "friedman" && pr["paired"] == true && pr["n"] == [4, 4, 4]
    Q, p = Cecelia.friedman_test(_PAIRED_M[1:4, :])
    @test pr["pValue"] ≈ p
    codes = [f["code"] for f in pr["findings"]]
    @test "stats.partly_paired" in codes && "stats.few_replicates_pairs" in codes
    # cells, not units (two rows per image): nothing pairs, the request falls back to unpaired
    cells = [(uid = "", vn = "B", sid = "B/$s", grp = "", sub = mk([1.0, 2.0, 3.0, 4.0] .+ k, ["i1", "i1", "i2", "i2"]))
             for (k, s) in enumerate(("a", "b"))]
    rc = Cecelia._stats_from_series(cells, "v", :auto; paired = true)
    @test rc["pairing"] == "none" && rc["test"] == "mannwhitney"
    @test "stats.not_paired" in [f["code"] for f in rc["findings"]]
end

@testset "_stats_within_pops: attribute groups never pair, and a Paired request says so" begin
    mk(vals, ids) = DataFrame(uID = ids, v = vals)
    # two populations × two attribute groups (WT: images w1-w3, KO: k1-k3)
    g = [(uid = "WT", vn = "B", sid = "B/a", grp = "", sub = mk([1.0, 2.0, 3.0], ["w1", "w2", "w3"])),
         (uid = "KO", vn = "B", sid = "B/a", grp = "", sub = mk([4.0, 5.0, 6.0], ["k1", "k2", "k3"])),
         (uid = "WT", vn = "B", sid = "B/b", grp = "", sub = mk([1.5, 2.5, 3.5], ["w1", "w2", "w3"])),
         (uid = "KO", vn = "B", sid = "B/b", grp = "", sub = mk([4.5, 5.5, 6.5], ["k1", "k2", "k3"]))]
    r = Cecelia._stats_within_pops(g, "v", :auto; paired = true)
    @test r["test"] == "mannwhitney" && !haskey(r, "paired")
    @test count(f -> f["code"] == "stats.not_paired", r["findings"]) == 1
end

@testset "tests on values with no spread: no p is not a significant p" begin
    # every unit the same in both groups: nothing differs
    r = Cecelia.run_stats_paired(["a", "b"], [1.0 1.0; 2.0 2.0; 3.0 3.0]; test = :ttest)
    @test r.p_value == 1.0 && r.significance == "ns"
    r = Cecelia.run_stats(["a" => [0.0, 0.0, 0.0], "b" => [0.0, 0.0]]; test = :ttest)
    @test r.p_value == 1.0 && r.significance == "ns"
    # two constants that differ: Welch's t is undefined, so there is no p and no stars label
    r = Cecelia.run_stats(["a" => [1.0, 1.0, 1.0], "b" => [2.0, 2.0, 2.0]]; test = :ttest)
    @test isnan(r.p_value) && r.significance == ""
    # the same shift in every unit: no spread between the units, so no p
    @test isnan(Cecelia.run_stats_paired(["a", "b"], [1.0 2.0; 2.0 3.0; 3.0 4.0]; test = :ttest).p_value)
    # three groups: the brackets of two constant groups, and an ANOVA with no spread at all
    r = Cecelia.run_stats(["a" => [0.0, 0, 0], "b" => [0.0, 0, 0], "c" => [1.0, 2, 3]]; test = :anova)
    @test r.p_value < 0.05 && [q[3] for q in r.comparison_pairs if q[1:2] == ("a", "b")] == [1.0]
    flat(xs...) = Cecelia.run_stats([string(i) => fill(x, 3) for (i, x) in enumerate(xs)]; test = :anova)
    @test flat(1.0, 1.0, 1.0).p_value == 1.0 && isnan(flat(1.0, 2.0, 3.0).p_value)
    # nothing differs between three groups, paired or not, whatever the test
    same = repeat([1.0, 2.0, 3.0, 4.0], 1, 3)
    @test all(t -> Cecelia.run_stats_paired(["a", "b", "c"], same; test = t).p_value == 1.0, (:anova, :kruskal))
    @test Cecelia.run_stats([string(i) => ones(3) for i in 1:3]; test = :kruskal).p_value == 1.0
    # a constant shift is no spread, also when it is only constant up to rounding
    shift = [0.1, 0.2, 0.3, 0.7] .+ [0.0 0.3 0.8]
    @test isnan(Cecelia.run_stats_paired(["a", "b", "c"], shift; test = :anova).p_value)
    @test isnan(Cecelia.run_stats_paired(["a", "b"], shift[:, 1:2]; test = :ttest).p_value)
    @test isnan(Cecelia.run_stats(["a" => [0.1 + 0.2, 0.3, 0.3], "b" => fill(0.5, 3)]; test = :ttest).p_value)
    @test isnan(Cecelia.run_stats(["a" => [0.1 + 0.2, 0.3, 0.3], "b" => fill(0.5, 3), "c" => fill(0.7, 3)]; test = :anova).p_value)
    # one group with spread is an ordinary test (scipy ttest_ind(equal_var = False): p = 0.0350987)
    @test isapprox(Cecelia.run_stats(["a" => [1.0, 2, 3], "b" => [5.0, 5, 5]]; test = :ttest).p_value, 0.0350987; atol = 1e-6)
end
