# ── plot suite testsets ───────────────────────────────────────────────
# 12 sections covering the plot family: branch/track value_names come from the sidecars,
# plot groupBy (generic categorical sub-axis), plot percent (% positive of a 0/1 measure),
# plot count (raw + proportion normalize) population summary, plot raw (per-datapoint
# export), plot statUnit=image (per-image mean), plot matrix (heatmap: profile + crosstab),
# plot attribute grouping (compare by attr), plot_summary_data cross-image,
# plot_summary_data multi-segmentation targets, plot_summary_data helpers. Extracted from
# suite.jl to keep it small enough to merge without EOF conflicts on every append. The
# extracted file loads inside this file's aggregating testset scope, so any helpers defined
# earlier in suite.jl are still in scope (lexical include).

@testset "branch value_names come from the sidecars" begin
    proj = create_project!(name="bvn-$(rand(1000:9999))")
    s = add_set!(proj; name="set-A")
    img = add_image!(s; name="img-a")
    dir = img_label_props_dir(img); mkpath(dir)
    @test img_branch_value_names(img) == String[]          # nothing banked yet
    for f in ("SHG__branch.h5ad", "DCs__branch.h5ad", "B.h5ad", "B__tracks.h5ad")
        touch(joinpath(dir, f))
    end
    # only the __branch sidecars, and NOT the cell/track tables that sit beside them
    @test img_branch_value_names(img) == ["DCs", "SHG"]
    @test img_branch_props_path(img, "SHG") == joinpath(dir, "SHG__branch.h5ad")
end

# The same question for tracks, and the reason it needs its own answer: "is this image tracked" was
# being asked of the RUN LOG (does a `tracking.*` entry exist), which a project migrated from the R
# version answers "no" for while its `{vn}__tracks.h5ad` sits on disk — so the guide picker declared
# "needs a tracked image" over a project whose tracks had already been clustered. The sidecar is the
# state; the run log is only the provenance of runs this app happened to execute.
@testset "track value_names come from the sidecars" begin
    proj = create_project!(name="tvn-$(rand(1000:9999))")
    s = add_set!(proj; name="set-A")
    # Explicit uid: `@testset` reseeds the RNG, so `gen_uid` would hand this image the SAME uid — and
    # the same directory — as the branch testset above, whose sidecars are already sitting in it
    # (docs/DEV.md → the `@testset` reseeds the global RNG trap; this test hit it on the first run).
    img = add_image!(s; name="img-a", uid="tvnImgA")
    dir = img_label_props_dir(img); mkpath(dir)
    @test img_track_value_names(img) == String[]           # nothing banked yet
    for f in ("B__tracks.h5ad", "T__tracks.h5ad", "B.h5ad", "T.h5ad", "SHG__branch.h5ad")
        touch(joinpath(dir, f))
    end
    # only the __tracks sidecars, and NOT the cell/branch tables that sit beside them
    @test img_track_value_names(img) == ["B", "T"]
    @test img_track_props_path(img, "B") == joinpath(dir, "B__tracks.h5ad")
    # and it does NOT consult the run log: no tracking entry was ever written above
    @test isempty(read_run_log(img))
end

# "Is this image gated" for the sidebar's flow rail (FLOW_RAIL_PLAN decision G): gating is not a task,
# so the run log can't say. The state is a cell-gate map with a population below the root.
@testset "gated value_names come from the cell-gate maps" begin
    proj = create_project!(name="gvn-$(rand(1000:9999))")
    s = add_set!(proj; name="set-A")
    img = add_image!(s; name="img-a", uid="gvnImgA")   # explicit uid: `@testset` reseeds the RNG
    @test img_gated_value_names(img) == String[]           # no gating dir yet
    img.label_props = Dict("T" => "T.h5ad", "B" => "B.h5ad", "A" => "A.h5ad", "S" => "S.h5ad")
    t = PopulationTree(pop_type = "flow", value_name = "T")
    add_pop!(t, "live"; gate = RectangleGate("x", "y", 0.0, 1.0, 0.0, 1.0))
    save_pop_tree!(t, img._dir)
    save_pop_tree!(PopulationTree(pop_type = "flow", value_name = "B"), img._dir)    # root only
    tr = PopulationTree(pop_type = "track", value_name = "S")                        # a track gate
    add_pop!(tr, "fast"; gate = RectangleGate("x", "y", 0.0, 1.0, 0.0, 1.0))
    save_pop_tree!(tr, img._dir)
    write(joinpath(gating_dir(img._dir), "bad.json"), "{ not json")                  # half-written
    # an aggregate run on the all-cells root writes its reserved `_` pops with no gate drawn
    a = PopulationTree(pop_type = "flow", value_name = "A")
    add_pop!(a, "_aggregated"; filter_measure = "is.aggregate", filter_fun = "gt", filter_values = [0], reserved_ok = true)
    save_pop_tree!(a, img._dir)
    # only T: B holds just the root, A only a task's pop, S is not a cell gate, a corrupt map never
    # fails the listing
    @test img_gated_value_names(img) == ["T"]
end

@testset "plot groupBy (generic categorical sub-axis)" begin
    # split a numeric measure by a categorical column (the hmmPlotParams port): each (pop × level)
    # becomes its own series tagged with `group`. Deterministic synthetic frame — no fixture.
    df = DataFrame("value_name" => fill("A", 7), "pop" => fill("/p", 7),
                   "m"  => [1.0, 2.0, 3.0, 10.0, 11.0, 12.0, 99.0],
                   "st" => [1.0, 1.0, 1.0, 2.0,  2.0,  2.0,  NaN])   # last row: missing group → dropped
    r = Cecelia._summary_agg(df, "boxplot"; measure="m", granularity=:cell, nbins=10,
                             normalize=:none, by_image=false, group_by="st")
    @test r["groupBy"] == "st"
    @test length(r["series"]) == 2                                  # two states, NaN-group row dropped
    @test Set(s["group"] for s in r["series"]) == Set(["1", "2"])
    byg = Dict(s["group"] => s for s in r["series"])
    @test byg["1"]["median"] == 2.0 && byg["2"]["median"] == 11.0   # NaN row excluded from state 2
    @test byg["2"]["n"] == 3
    # no group_by → single series, empty group label (back-compat)
    r0 = Cecelia._summary_agg(df, "boxplot"; measure="m", granularity=:cell, nbins=10,
                              normalize=:none, by_image=false)
    @test length(r0["series"]) == 1 && r0["series"][1]["group"] == "" && r0["groupBy"] === nothing

    # collapse_series: pool across pops/segmentations/images → series by groupBy level only. Two
    # pops, two value_names, but collapse + group_by="st" still yields exactly two series (1, 2).
    dfc = DataFrame("value_name" => ["A","A","B","B","A","B"], "pop" => ["/p","/q","/p","/q","/p","/q"],
                    "uID" => ["x","x","y","y","x","y"],
                    "m"  => [1.0, 2.0, 3.0, 10.0, 11.0, 12.0],
                    "st" => [1.0, 1.0, 1.0, 2.0,  2.0,  2.0])
    rc = Cecelia._summary_agg(dfc, "boxplot"; measure="m", granularity=:cell, nbins=10,
                              normalize=:none, by_image=true, group_by="st", collapse_series=true)
    @test length(rc["series"]) == 2
    @test Set(s["group"] for s in rc["series"]) == Set(["1", "2"])
    @test all(s["pop"] == "" && s["value_name"] == "" && s["uID"] == "" for s in rc["series"])
    @test Dict(s["group"] => s["n"] for s in rc["series"]) == Dict("1" => 3, "2" => 3)
    # collapse with no group_by → one pooled series over everything
    rc0 = Cecelia._summary_agg(dfc, "bar"; measure="m", granularity=:cell, nbins=10,
                               normalize=:none, by_image=true, collapse_series=true)
    @test length(rc0["series"]) == 1 && rc0["series"][1]["n"] == 6
end

@testset "plot percent (% positive of a 0/1 measure)" begin
    # "% of B cells in contact with a T cell" (`…cell.contact#…`) and "how many T cells are
    # clustered" (`…cell.is.aggregate`) are ONE question: the fraction of a population whose 0/1
    # measure is positive. Both were previously only reachable as a `bar` of the MEAN — an
    # unlabelled 0..1 fraction.

    # ── the detector: a property of the data, not a list of blessed column names ──
    @test Cecelia._is_boolean_measure([0, 1, 1, 0])
    @test Cecelia._is_boolean_measure([0.0, 1.0])
    @test Cecelia._is_boolean_measure([1, missing, NaN, 0])      # missing/non-finite ignored
    @test Cecelia._is_boolean_measure([0, 0, 0])                 # all-negative is still boolean
    @test !Cecelia._is_boolean_measure([0, 1, 2])
    @test !Cecelia._is_boolean_measure([0.0, 0.5, 1.0])
    @test !Cecelia._is_boolean_measure(["a", "b"])               # categorical, not boolean
    @test !Cecelia._is_boolean_measure(Float64[])                # nothing to judge
    @test !Cecelia._is_boolean_measure([missing, NaN])

    # ── Wilson score interval (Wilson 1927), against published values ──
    lo, hi = Cecelia._wilson_ci(5, 10)
    @test isapprox(lo, 0.23659, atol = 1e-4) && isapprox(hi, 0.76341, atol = 1e-4)
    # the case Wald gets WRONG: 0 of 10 → Wald says [0,0] ("certainly never"), Wilson keeps width
    lo0, hi0 = Cecelia._wilson_ci(0, 10)
    @test lo0 == 0.0 && isapprox(hi0, 0.27753, atol = 1e-4)
    # …and at p=1 the interval's exact upper bound IS 1 (float arithmetic lands 1 ulp short)
    lo1, hi1 = Cecelia._wilson_ci(10, 10)
    @test isapprox(lo1, 0.72247, atol = 1e-4) && isapprox(hi1, 1.0)
    @test all(isnan, Cecelia._wilson_ci(0, 0))                   # no data → no interval
    # symmetric about 0.5 (a sanity property of the interval, not of our arithmetic)
    @test isapprox(1 - Cecelia._wilson_ci(3, 10)[2], Cecelia._wilson_ci(7, 10)[1], atol = 1e-12)

    # ── the aggregation ──
    df = DataFrame("value_name" => fill("B", 10), "pop" => fill("/qc", 10),
                   "contact" => [1, 1, 1, 0, 0, 0, 0, 0, 0, 0])
    r = Cecelia._summary_agg(df, "percent"; measure="contact", granularity=:cell, nbins=10,
                             normalize=:none, by_image=false)
    @test r["chartType"] == "percent"
    @test r["valueLabel"] == "% positive"
    @test r["measureBoolean"] === true
    s = only(r["series"])
    @test s["value"] == 30.0 && s["n"] == 10 && s["nPositive"] == 3
    # bounds are the Wilson ones (as percentages) and BRACKET the estimate asymmetrically
    wl, wh = Cecelia._wilson_ci(3, 10)
    @test isapprox(s["lower"], 100wl) && isapprox(s["upper"], 100wh)
    @test s["lower"] < s["value"] < s["upper"]
    @test !isapprox(s["value"] - s["lower"], s["upper"] - s["value"])   # asymmetric — hence 2 bounds
    @test isapprox(s["ci95"], 100 * max(wh - 0.3, 0.3 - wl))            # the wider half-width

    # a percent chart must NOT carry rank/ANOVA comparisons — 0/1 data needs a proportion test
    df2 = vcat(df, DataFrame("value_name" => fill("T", 6), "pop" => fill("/qc", 6),
                             "contact" => [1, 1, 1, 1, 1, 0]))
    r2 = Cecelia._summary_agg(df2, "percent"; measure="contact", granularity=:cell, nbins=10,
                              normalize=:none, by_image=false, stats_enabled=true)
    @test !haskey(r2, "comparisons")
    byvn = Dict(s["value_name"] => s for s in r2["series"])
    @test byvn["B"]["value"] == 30.0
    @test isapprox(byvn["T"]["value"], 500 / 6)

    # an all-missing series reports no percentage rather than a spurious 0%
    dfe = DataFrame("value_name" => fill("T", 3), "pop" => fill("/qc", 3),
                    "contact" => [NaN, NaN, NaN])
    se = only(Cecelia._summary_agg(dfe, "percent"; measure="contact", granularity=:cell, nbins=10,
                                   normalize=:none, by_image=false)["series"])
    @test isnan(se["value"]) && se["n"] == 0

    # ── measureBoolean rides along on the ORDINARY charts, so the panel can offer % positive ──
    rb = Cecelia._summary_agg(df, "bar"; measure="contact", granularity=:cell, nbins=10,
                              normalize=:none, by_image=false)
    @test rb["measureBoolean"] === true
    rn = Cecelia._summary_agg(DataFrame("value_name" => fill("B", 3), "pop" => fill("/qc", 3),
                                        "dist" => [1.5, 20.0, 3.25]), "bar";
                              measure="dist", granularity=:cell, nbins=10,
                              normalize=:none, by_image=false)
    @test rn["measureBoolean"] === false
    # a POPULATION SUMMARY substitutes a synthetic per-image count; counts of 0/1 are not a boolean
    # MEASURE, and offering "% positive" on them would be nonsense.
    dfp = DataFrame("value_name" => ["B", "T"], "pop" => ["/qc", "/qc"], "uID" => ["i1", "i1"])
    rp = Cecelia._summary_agg(dfp, "bar"; measure=nothing, granularity=:cell, nbins=10,
                              normalize=:none, by_image=true)
    @test rp["measureBoolean"] === false
end

@testset "plot count (raw + proportion normalize) — population summary" begin
    # two pops in two images; count → raw row counts; normalize=:fraction → each pop's share of
    # its image's plotted total (the population-summary plot). Deterministic frame — no fixture.
    df = DataFrame("value_name" => fill("A", 10),
                   "pop" => ["/p","/p","/p","/q","/q", "/p","/q","/q","/q","/p"],
                   "uID" => ["x","x","x","x","x",       "y","y","y","y","y"])
    # image x: /p=3, /q=2 (total 5); image y: /p=2, /q=3 (total 5)
    bykey(r) = Dict((s["uID"], s["pop"]) => s["value"] for s in r["series"])
    raw = Cecelia._summary_agg(df, "count"; measure=nothing, granularity=:cell, nbins=0,
                               normalize=:none, by_image=true)
    @test raw["chartType"] == "count"
    rk = bykey(raw)
    @test rk[("x","A/p")] == 3.0 && rk[("x","A/q")] == 2.0
    @test rk[("y","A/p")] == 2.0 && rk[("y","A/q")] == 3.0
    prop = Cecelia._summary_agg(df, "count"; measure=nothing, granularity=:cell, nbins=0,
                                normalize=:fraction, by_image=true)
    @test prop["normalize"] == "fraction"
    pk = bykey(prop)
    @test pk[("x","A/p")] ≈ 0.6 && pk[("x","A/q")] ≈ 0.4     # 3/5, 2/5
    @test pk[("y","A/p")] ≈ 0.4 && pk[("y","A/q")] ≈ 0.6     # 2/5, 3/5
    @test Dict((s["uID"], s["pop"]) => s["n"] for s in prop["series"])[("x","A/p")] == 3

    # no measure + a DISTRIBUTION chart → each IMAGE is a point (its pop count), grouped by pop:
    # boxplot/beeswarm show within-pop variability and compare pops. A/p counts = [3(x),2(y)],
    # A/q = [2(x),3(y)] → each pop has 2 points (images), median 2.5.
    bx = Cecelia._summary_agg(df, "boxplot"; measure=nothing, granularity=:cell, nbins=10,
                              normalize=:none, by_image=true)
    @test bx["chartType"] == "boxplot"
    bybp = Dict(s["pop"] => s for s in bx["series"])
    @test Set(keys(bybp)) == Set(["A/p", "A/q"])
    @test bybp["A/p"]["n"] == 2 && bybp["A/p"]["median"] == 2.5
    # bar over the same per-image counts → mean (A/p mean of [3,2] = 2.5)
    br = Cecelia._summary_agg(df, "bar"; measure=nothing, granularity=:cell, nbins=10,
                              normalize=:none, by_image=true)
    @test Dict(s["pop"] => s["value"] for s in br["series"])["A/p"] == 2.5

    # A SYNTHETIC METRIC IS NUMERIC BY CONSTRUCTION — never sniffed.
    #
    # `_is_categorical_col` guesses from the values, and a per-image count is a handful of small
    # integers, which its integer-level heuristic reads as CATEGORICAL. The panel then intersected
    # the spec's numeric charts with the categorical set and everything except `count` (kept
    # explicitly as measure-independent) disappeared — "population summary always defaults back to
    # count and you cannot select anything else", on the FIRST render, since the spec's first chart
    # is boxplot. The gate is "did the user name this column", so it covers `proportion` and any
    # later synthetic metric with no new name to remember.
    # backend chart names — the frontend's strip/violin both map onto `points` (backendChart)
    for (ct, nrm) in (("boxplot", :none), ("bar", :none), ("points", :none),
                      ("count", :none), ("bar", :fraction))
        r = Cecelia._summary_agg(df, ct; measure=nothing, granularity=:cell, nbins=10,
                                 normalize=nrm, by_image=true)
        @test r["measureType"] == "numeric"
        @test r["measureBoolean"] === false     # counts that happen to be 0/1 are not a boolean measure
    end
    # counts of exactly 1 are the worst case for the heuristic (a single integer level)
    df1 = DataFrame("value_name" => ["A","A"], "pop" => ["/p","/q"], "uID" => ["x","x"])
    @test Cecelia._summary_agg(df1, "boxplot"; measure=nothing, granularity=:cell, nbins=10,
                               normalize=:none, by_image=true)["measureType"] == "numeric"
    # …and a REAL categorical measure is still detected as categorical (the gate must not blanket
    # everything to numeric)
    dfc = DataFrame("value_name" => fill("A", 4), "pop" => fill("/p", 4),
                    "live.cell.hmm.state.movement" => [1.0, 2.0, 1.0, 2.0])
    @test Cecelia._summary_agg(dfc, "frequency"; measure="live.cell.hmm.state.movement",
                               granularity=:cell, nbins=10, normalize=:none,
                               by_image=false)["measureType"] == "categorical"

    # SPLIT BY POPULATION: two tracked pops (value_names B, T) each with clusters — proportion is
    # normalised WITHIN each value_name per image, not pooled across B+T.
    df2 = DataFrame("value_name" => ["B","B","B","T","T", "B","B","T","T","T"],
                    "pop" => ["/Dir","/Dir","/Mea","/Dir","/Mea", "/Dir","/Mea","/Dir","/Mea","/Mea"],
                    "uID" => ["x","x","x","x","x",              "y","y","y","y","y"])
    pr2 = Cecelia._summary_agg(df2, "count"; measure=nothing, granularity=:cell, nbins=0,
                               normalize=:fraction, by_image=true)
    p2 = Dict((s["uID"], s["pop"]) => s["value"] for s in pr2["series"])
    @test p2[("x","B/Dir")] ≈ 2/3 && p2[("x","B/Mea")] ≈ 1/3   # within B (image x: B tot 3)
    @test p2[("x","T/Dir")] ≈ 1/2 && p2[("x","T/Mea")] ≈ 1/2   # within T (image x: T tot 2)
    @test p2[("y","B/Dir")] ≈ 1/2 && p2[("y","T/Mea")] ≈ 2/3   # within B / T (image y)

    # COMPLETE CASES (R tidyr::complete): image y has no /q — it must still contribute a 0 to /q's
    # distribution, not be dropped. Without completion /q would have n=1 (only x) and median 1.
    df3 = DataFrame("value_name" => fill("A", 5),
                    "pop" => ["/p","/p","/q", "/p","/p"],
                    "uID" => ["x","x","x",    "y","y"])          # x: p=2 q=1 ; y: p=2 q=0 (missing)
    bx3 = Cecelia._summary_agg(df3, "boxplot"; measure=nothing, granularity=:cell, nbins=10,
                               normalize=:none, by_image=true)
    by3 = Dict(s["pop"] => s for s in bx3["series"])
    @test by3["A/q"]["n"] == 2 && by3["A/q"]["median"] == 0.5    # /q points [1(x), 0(y)]
    @test by3["A/p"]["n"] == 2 && by3["A/p"]["median"] == 2.0
    # proportion completes too: /q in image y = 0 / (y's A total 2) = 0 → points [1/3, 0]
    pr3 = Cecelia._summary_agg(df3, "boxplot"; measure=nothing, granularity=:cell, nbins=10,
                               normalize=:fraction, by_image=true)
    by3f = Dict(s["pop"] => s for s in pr3["series"])
    @test by3f["A/q"]["n"] == 2 && by3f["A/q"]["median"] ≈ 1/6

    # BY ATTRIBUTE (compareMode='by_attr'): with `attr_map`, each per-image row must be RELABELLED by
    # its attribute value and pooled per (attr, pop) — one series per (attr, pop), points = images.
    # Before this pin the substitution forced `by_image=false`, `_series_groups` ignored the attr map,
    # and the frontend showed a single boxplot per pop no matter what the attribute picker was set to.
    df4 = DataFrame("value_name" => fill("A", 10),
                    "pop" => ["/p","/p","/p","/q","/q","/p","/p","/q","/q","/q"],
                    "uID" => ["x1","x1","x1","x1","x1","x2","x2","x2","y1","y1"])
    amap = Dict("x1"=>"WT", "x2"=>"WT", "y1"=>"KO")
    bx4 = Cecelia._summary_agg(df4, "boxplot"; measure=nothing, granularity=:cell, nbins=10,
                                normalize=:none, by_image=false, attr_map=amap)
    seriesk = Set((s["uID"], s["pop"]) for s in bx4["series"])
    # /p exists under WT (images x1, x2) but NOT KO (y1 has 0 /p rows completed → 0 data point in KO)
    # /q exists under WT (x1, x2) AND KO (y1)
    @test ("WT", "A/p") in seriesk && ("WT", "A/q") in seriesk && ("KO", "A/q") in seriesk
    # WT points for /p: [3(x1), 2(x2)] → n=2 median=2.5; KO for /q: [2(y1)] → n=1 median=2
    byattr = Dict((s["uID"], s["pop"]) => s for s in bx4["series"])
    @test byattr[("WT","A/p")]["n"] == 2 && byattr[("WT","A/p")]["median"] == 2.5
    @test byattr[("KO","A/q")]["n"] == 1 && byattr[("KO","A/q")]["median"] == 2.0
end

@testset "plot count over time — per-frame proportion + zero frames" begin
    # Populations over time: count split by `centroid_t`. Image x, segmentation A:
    #   frame 0: /p=3 /q=1  (total 4) · frame 1: /p=2 /q=0 (total 2) · frame 2: /p=1 /q=1 (total 2)
    df = DataFrame("value_name" => fill("A", 8),
                   "pop" => ["/p","/p","/p","/q", "/p","/p", "/p","/q"],
                   "uID" => fill("x", 8),
                   "centroid_t" => [0, 0, 0, 0, 1, 1, 2, 2])
    key(r) = Dict((s["pop"], s["group"]) => s["value"] for s in r["series"])
    prop = Cecelia._summary_agg(df, "count"; measure=nothing, granularity=:cell, nbins=0,
                                normalize=:fraction, by_image=true, group_by="centroid_t")
    k = key(prop)
    # the denominator is the FRAME's plotted cells, not the image's across all frames (8)
    @test k[("A/p","0")] ≈ 3/4 && k[("A/q","0")] ≈ 1/4
    @test k[("A/p","2")] ≈ 1/2 && k[("A/q","2")] ≈ 1/2
    # frame 1 has no /q: an explicit 0, so the line dips instead of bridging frame 0 → 2
    @test k[("A/p","1")] ≈ 1.0 && k[("A/q","1")] == 0.0
    # every frame's shares sum to 1 (mutually exclusive pops)
    for t in ("0","1","2"); @test k[("A/p",t)] + k[("A/q",t)] ≈ 1.0; end
    raw = key(Cecelia._summary_agg(df, "count"; measure=nothing, granularity=:cell, nbins=0,
                                   normalize=:none, by_image=true, group_by="centroid_t"))
    @test raw[("A/q","1")] == 0.0 && raw[("A/p","0")] == 3.0
    # the raw CSV export carries the same per-frame numbers (not one per-image total)
    ex = Cecelia._summary_agg(df, "count"; measure=nothing, granularity=:cell, nbins=0,
                              normalize=:fraction, by_image=true, group_by="centroid_t", raw=true)
    @test ex["chartType"] == "raw" && ex["groupBy"] == "centroid_t" && ex["measure"] == "proportion"
    er = Dict((r["pop"], r["group"]) => r["value"] for r in ex["rows"])
    @test length(er) == 6 && er[("/q","1")] == 0.0 && er[("/p","0")] ≈ 3/4
    @test all(r["value_name"] == "A" && r["uID"] == "x" for r in ex["rows"])
    # a CATEGORICAL split keeps the image-wide denominator: one pop split by state reads as its
    # state distribution, not 1.0 per state — and nothing is zero-filled
    dfc = DataFrame("value_name" => fill("A", 4), "pop" => fill("/p", 4), "uID" => fill("x", 4),
                    "live.cell.hmm.state.movement" => ["1", "1", "1", "2"])
    kc = key(Cecelia._summary_agg(dfc, "count"; measure=nothing, granularity=:cell, nbins=0,
                                  normalize=:fraction, by_image=true,
                                  group_by="live.cell.hmm.state.movement"))
    @test kc[("A/p","1")] ≈ 3/4 && kc[("A/p","2")] ≈ 1/4
    @test length(kc) == 2
end

@testset "plot raw (per-datapoint export)" begin
    # raw=true → one tidy row per datapoint (identity + value) for re-plotting externally, instead of
    # collapsing to box stats. Deterministic frame with label + a groupBy column; last row NaN measure.
    df = DataFrame("value_name" => fill("A", 5), "pop" => fill("/p", 5),
                   "uID" => ["x","x","y","y","y"], "label" => [1, 2, 3, 4, 5],
                   "m"  => [1.0, 2.0, 3.0, 4.0, NaN],
                   "st" => [1.0, 1.0, 2.0, 2.0, 2.0])
    r = Cecelia._summary_agg(df, "boxplot"; measure="m", granularity=:cell, nbins=10,
                             normalize=:none, by_image=true, group_by="st", raw=true)
    @test r["chartType"] == "raw" && r["measure"] == "m" && r["groupBy"] == "st"
    @test r["series"] == []                            # present-but-empty: the frontend type requires it
    @test length(r["rows"]) == 4                       # the NaN-measure row is dropped
    row1 = r["rows"][1]
    @test row1["uID"] == "x" && row1["label"] == "1" && row1["value_name"] == "A"
    @test row1["pop"] == "/p" && row1["value"] == 1.0 && row1["group"] == "1"
    @test [rw["value"] for rw in r["rows"]] == [1.0, 2.0, 3.0, 4.0]
    @test [rw["group"] for rw in r["rows"]] == ["1", "1", "2", "2"]

    # measure-less count chart → raw collapses to per-(image, pop) counts (no label column populated)
    dfc = DataFrame("value_name" => fill("A", 5), "pop" => ["/p","/p","/p","/q","/q"],
                    "uID" => ["x","x","x","x","x"])
    rc = Cecelia._summary_agg(dfc, "count"; measure=nothing, granularity=:cell, nbins=0,
                              normalize=:none, by_image=true, raw=true)
    @test rc["chartType"] == "raw" && rc["measure"] == "count" && rc["series"] == []
    cbyp = Dict(rw["pop"] => rw["value"] for rw in rc["rows"])
    @test cbyp["/p"] == 3.0 && cbyp["/q"] == 2.0 && all(!haskey(rw, "label") for rw in rc["rows"])

    # TRACK granularity: `label` duplicates `track_id` in the track table → drop it, keep track_id.
    dft = DataFrame("value_name" => fill("A", 3), "pop" => fill("/_tracked", 3),
                    "uID" => ["x","x","y"], "label" => [10, 11, 12], "track_id" => [10, 11, 12],
                    "m" => [1.0, 2.0, 3.0])
    rt = Cecelia._summary_agg(dft, "boxplot"; measure="m", granularity=:track, nbins=10,
                              normalize=:none, by_image=true, raw=true)
    @test all(!haskey(rw, "label") for rw in rt["rows"])            # no meaningless label
    @test [rw["track_id"] for rw in rt["rows"]] == ["10", "11", "12"]

    # groupBy that ISN'T applied (its column isn't in the frame) → groupBy null + no group column,
    # so the export never carries an empty, misleading category column.
    rna = Cecelia._summary_agg(df, "boxplot"; measure="m", granularity=:cell, nbins=10,
                               normalize=:none, by_image=true, group_by="not_a_column", raw=true)
    @test rna["groupBy"] === nothing && all(!haskey(rw, "group") for rw in rna["rows"])
end

@testset "plot statUnit=image (per-image mean = each dot an image)" begin
    # collapse each image to its mean, then plot those per-image means (n = #images). Deterministic
    # frame: image x cells [1,3,5] (mean 3), image y cells [10,20,30] (mean 20).
    df = DataFrame("value_name" => fill("A", 6), "pop" => fill("/p", 6),
                   "uID" => ["x","x","x","y","y","y"], "m" => [1.0, 3.0, 5.0, 10.0, 20.0, 30.0])
    r = Cecelia._summary_agg(df, "boxplot"; measure="m", granularity=:cell, nbins=10,
                             normalize=:none, by_image=true, stat_unit=:image)
    @test length(r["series"]) == 1                     # images pooled into ONE box
    @test r["series"][1]["n"] == 2                      # two datapoints = two images
    @test r["series"][1]["median"] == 11.5 && r["series"][1]["mean"] == 11.5   # of [3, 20]
    # default (individual) + per-image scope → one box PER image, each over its own cells (n = 3);
    # image-mean instead pools those into a single box whose points are the two image means.
    r0 = Cecelia._summary_agg(df, "boxplot"; measure="m", granularity=:cell, nbins=10,
                              normalize=:none, by_image=true)
    @test length(r0["series"]) == 2 && all(s["n"] == 3 for s in r0["series"])
    # bar over per-image means → mean of the image means
    rb = Cecelia._summary_agg(df, "bar"; measure="m", granularity=:cell, nbins=10,
                              normalize=:none, by_image=true, stat_unit=:image)
    @test rb["series"][1]["value"] == 11.5 && rb["series"][1]["n"] == 2

    # with groupBy: per-image mean WITHIN each level → each level's points are its image means.
    df2 = DataFrame("value_name" => fill("A", 8), "pop" => fill("/p", 8),
                    "uID" => ["x","x","y","y","x","x","y","y"],
                    "m"  => [2.0, 4.0, 6.0, 8.0, 20.0, 20.0, 30.0, 10.0],
                    "st" => [1.0, 1.0, 1.0, 1.0, 2.0,  2.0,  2.0,  2.0])
    r2 = Cecelia._summary_agg(df2, "boxplot"; measure="m", granularity=:cell, nbins=10,
                              normalize=:none, by_image=true, group_by="st", stat_unit=:image)
    byg = Dict(s["group"] => s for s in r2["series"])
    @test byg["1"]["n"] == 2 && byg["1"]["median"] == 5.0     # st1: x[2,4]→3, y[6,8]→7 → [3,7]
    @test byg["2"]["n"] == 2 && byg["2"]["median"] == 20.0    # st2: x[20,20]→20, y[30,10]→20

    # with attr_map: one series PER ATTRIBUTE value, points = the images in it.
    dfa = DataFrame("value_name" => fill("A", 6), "pop" => fill("/p", 6),
                    "uID" => ["x","x","y","y","z","z"], "m" => [2.0, 4.0, 6.0, 8.0, 100.0, 100.0])
    am = Dict("x" => "ctrl", "y" => "ctrl", "z" => "treat")
    ra = Cecelia._summary_agg(dfa, "boxplot"; measure="m", granularity=:cell, nbins=10,
                              normalize=:none, by_image=true, stat_unit=:image, attr_map=am)
    bya = Dict(s["uID"] => s for s in ra["series"])
    @test Set(keys(bya)) == Set(["ctrl", "treat"])
    @test bya["ctrl"]["n"] == 2 && bya["ctrl"]["median"] == 5.0   # images x(3), y(7) → [3,7]
    @test bya["treat"]["n"] == 1                                  # image z only

    # raw export honours it too: rows are the per-image means (label empty, value = the mean)
    rr = Cecelia._summary_agg(df, "boxplot"; measure="m", granularity=:cell, nbins=10,
                              normalize=:none, by_image=true, stat_unit=:image, raw=true)
    @test [rw["value"] for rw in rr["rows"]] == [3.0, 20.0]
    @test all(!haskey(rw, "label") for rw in rr["rows"]) && Set(rw["uID"] for rw in rr["rows"]) == Set(["x","y"])

    # image_agg=:median collapses each image by MEDIAN, not mean — distinguishable on skewed images:
    # x cells [1,2,9] (mean 4, median 2), y [10,20,90] (mean 40, median 20).
    dfs = DataFrame("value_name" => fill("A", 6), "pop" => fill("/p", 6),
                    "uID" => ["x","x","x","y","y","y"], "m" => [1.0, 2.0, 9.0, 10.0, 20.0, 90.0])
    rmean = Cecelia._summary_agg(dfs, "bar"; measure="m", granularity=:cell, nbins=10,
                                 normalize=:none, by_image=true, stat_unit=:image, image_agg=:mean)
    rmed  = Cecelia._summary_agg(dfs, "bar"; measure="m", granularity=:cell, nbins=10,
                                 normalize=:none, by_image=true, stat_unit=:image, image_agg=:median)
    @test rmean["series"][1]["value"] == 22.0   # mean of image means [4, 40]
    @test rmed["series"][1]["value"] == 11.0    # mean of image medians [2, 20]
    rmedraw = Cecelia._summary_agg(dfs, "boxplot"; measure="m", granularity=:cell, nbins=10,
                                   normalize=:none, by_image=true, stat_unit=:image, image_agg=:median, raw=true)
    @test [rw["value"] for rw in rmedraw["rows"]] == [2.0, 20.0]   # per-image medians
end

@testset "plot matrix (heatmap: profile + crosstab + composition)" begin
    # PROFILE: rows = measures, cols = category levels; cell = mean(measure | level). Pools the whole
    # frame into one grid (no series). Deterministic synthetic frame — no fixture.
    df = DataFrame("value_name" => fill("A", 6), "pop" => fill("/p", 6),
                   "speed" => [1.0, 3.0, 10.0, 12.0, NaN, 5.0],
                   "angle" => [0.1, 0.3, 0.9, 1.1, 0.5, 0.5],
                   "st"    => [1.0, 1.0, 2.0,  2.0,  2.0, NaN])   # last row: NaN level → dropped
    pr = Cecelia._summary_agg(df, "matrix"; measure=nothing, granularity=:cell, nbins=0,
                              normalize=:none, by_image=false,
                              matrix_mode="profile", measures=["speed", "angle"], category="st")
    @test pr["matrixMode"] == "profile"
    @test pr["xLabels"] == ["1", "2"] && pr["yLabels"] == ["speed", "angle"]
    cell(r, x, y) = first(c for c in r["cells"] if c["x"] == x && c["y"] == y)
    @test cell(pr, "1", "speed")["value"] == 2.0           # mean(1,3)
    @test cell(pr, "2", "speed")["value"] == 11.0          # mean(10,12); NaN excluded
    @test cell(pr, "2", "speed")["n"] == 2
    # `xCounts` = rows per level (the cluster's size), NOT the per-cell finite count: level 2 has 3
    # rows though only 2 are finite in speed
    @test pr["xCounts"] == [2, 3]
    @test isempty(pr["series"])

    # z-score standardises each row across its levels (mean 0) — the comparable "signature"
    prz = Cecelia._summary_agg(df, "matrix"; measure=nothing, granularity=:cell, nbins=0,
                               normalize=:none, by_image=false, zscore=true,
                               matrix_mode="profile", measures=["speed", "angle"], category="st")
    @test prz["zscore"] == true && prz["valueLabel"] == "z-score"
    zs = [c["value"] for c in prz["cells"] if c["y"] == "speed"]
    @test isapprox(sum(zs), 0.0; atol=1e-9) && all(isfinite, zs)

    # More levels than a heatmap can draw is refused with the count, not built: a region run with
    # thousands of clusters otherwise freezes the page that draws its heatmap.
    nmax = Cecelia.MATRIX_MAX_LEVELS
    dfl = DataFrame("value_name" => fill("A", nmax + 1), "pop" => fill("/p", nmax + 1),
                    "speed" => ones(nmax + 1), "st" => Float64.(1:nmax + 1))
    toomany = try
        Cecelia._summary_agg(dfl, "matrix"; measure=nothing, granularity=:cell, nbins=0,
                             normalize=:none, by_image=false,
                             matrix_mode="profile", measures=["speed"], category="st")
        ""
    catch e
        sprint(showerror, e)
    end
    @test occursin("st has $(nmax + 1) values", toomany)
    atmax = Cecelia._summary_agg(dfl[1:nmax, :], "matrix"; measure=nothing, granularity=:cell, nbins=0,
                                 normalize=:none, by_image=false,
                                 matrix_mode="profile", measures=["speed"], category="st")
    @test length(atmax["xLabels"]) == nmax && atmax["xCounts"] == ones(Int, nmax)

    # CROSSTAB: a "from_to" categorical → transition matrix; the hybrid uses '.', so the first '_'
    # splits prev|cur ("1.2_3.4" → from "1.2", to "3.4"). Row-normalise → P(to|from).
    dft = DataFrame("value_name" => fill("A", 5), "pop" => fill("/p", 5),
                    "tr" => ["1_1", "1_2", "1_2", "2_1", "x"])   # "x" has no sep → ignored
    ct = Cecelia._summary_agg(dft, "matrix"; measure=nothing, granularity=:cell, nbins=0,
                              normalize=:none, by_image=false,
                              matrix_mode="crosstab", category="tr")
    @test ct["matrixMode"] == "crosstab"
    @test ct["yLabels"] == ["1", "2"] && ct["xLabels"] == ["1", "2"]
    ctc(x, y) = first(c for c in ct["cells"] if c["x"] == x && c["y"] == y)
    @test ctc("1", "1")["value"] == 1.0 && ctc("2", "1")["value"] == 2.0   # counts
    # row-normalised: from state 1 → {1:1, 2:2} → P(2|1) = 2/3
    ctr = Cecelia._summary_agg(dft, "matrix"; measure=nothing, granularity=:cell, nbins=0,
                               normalize=:none, by_image=false,
                               matrix_mode="crosstab", category="tr", matrix_normalize=:row)
    @test ctr["valueLabel"] == "P(to|from)"
    ctrc(x, y) = first(c for c in ctr["cells"] if c["x"] == x && c["y"] == y)
    @test isapprox(ctrc("2", "1")["value"], 2/3; atol=1e-9)
    @test isapprox(ctrc("1", "1")["value"], 1/3; atol=1e-9)

    # COMPOSITION: population × the levels of a categorical column (spatial regions) — a crosstab of
    # `pop` against `category`, both on the same cell row. Synthetic: B = 3 cells in r1 + 1 in r2,
    # T = 1 in r1 + 3 in r2, one cell with no region (dropped).
    dfc = DataFrame("value_name" => fill("A", 9), "pop" => [fill("/B", 5); fill("/T", 4)],
                    "regions.x" => [1.0, 1.0, 1.0, 2.0, NaN, 1.0, 2.0, 2.0, 2.0])
    comp(nrm) = Cecelia._summary_agg(dfc, "matrix"; measure=nothing, granularity=:cell, nbins=0,
                                     normalize=:none, by_image=false, pop_order=["/T", "/B"],
                                     matrix_mode="composition", category="regions.x",
                                     matrix_normalize=nrm)
    cc(r, x, y) = first(c for c in r["cells"] if c["x"] == x && c["y"] == y)
    cn = comp(:none)
    @test cn["matrixMode"] == "composition" && cn["valueLabel"] == "count"
    @test cn["yLabels"] == ["/T", "/B"]                         # the picker's order, not alphabetical
    @test cn["xLabels"] == ["1", "2"] && cn["xCounts"] == [4, 4]
    @test cc(cn, "1", "/B")["value"] == 3.0 && cc(cn, "2", "/T")["count"] == 3
    # % of region: region 1 = 3 B + 1 T
    @test cc(comp(:col), "1", "/B")["value"] ≈ 0.75 && comp(:col)["valueLabel"] == "fraction of region"
    # % of population: B = 3 of 4 in region 1 (the NaN-region cell is not counted)
    @test cc(comp(:row), "1", "/B")["value"] ≈ 0.75
    @test cc(comp(:row), "2", "/T")["value"] ≈ 0.75
    # log2 enrichment: observed 3 vs expected 4 × 4 / 8 = 2 → log2(1.5)
    @test cc(comp(:enrichment), "1", "/B")["value"] ≈ log2(1.5)
    @test cc(comp(:enrichment), "2", "/B")["value"] ≈ log2(0.5)
    # a zero count has no log → null (the renderer leaves the tile blank; the count stays 0)
    dfz = DataFrame("value_name" => fill("A", 3), "pop" => ["/B", "/T", "/T"], "regions.x" => [1.0, 1.0, 2.0])
    ez = Cecelia._summary_agg(dfz, "matrix"; measure=nothing, granularity=:cell, nbins=0, normalize=:none,
                              by_image=false, matrix_mode="composition", category="regions.x",
                              matrix_normalize=:enrichment)
    @test cc(ez, "2", "/B")["value"] === nothing && cc(ez, "2", "/B")["count"] == 0
    # more regions than a heatmap can draw is refused, as profile/crosstab are
    dfr = DataFrame("value_name" => fill("A", nmax + 1), "pop" => fill("/B", nmax + 1),
                    "regions.x" => Float64.(1:nmax + 1))
    @test_throws ErrorException Cecelia._summary_agg(dfr, "matrix"; measure=nothing, granularity=:cell,
        nbins=0, normalize=:none, by_image=false, matrix_mode="composition", category="regions.x")
    # a composition never takes the per-cluster root pooling (that is the profile heatmap's path)
    @test Cecelia._cluster_matrix_suffix("matrix", "regions.x", "composition") === nothing
    @test Cecelia._cluster_matrix_suffix("matrix", "regions.x", "profile") == "x"

    # error cases: unknown mode, missing category, profile with no present measure column
    @test_throws ErrorException Cecelia._summary_agg(df, "matrix"; measure=nothing, granularity=:cell,
        nbins=0, normalize=:none, by_image=false, matrix_mode="bogus", category="st")
    @test_throws ErrorException Cecelia._summary_agg(df, "matrix"; measure=nothing, granularity=:cell,
        nbins=0, normalize=:none, by_image=false, matrix_mode="profile", measures=["speed"], category="nope")

    # all-NaN / empty level → JSON-null value (NOT NaN — JSON3 rejects NaN; the renderer skips null)
    dfn = DataFrame("value_name" => fill("A", 3), "pop" => fill("/p", 3),
                    "speed" => [1.0, 2.0, NaN], "st" => [1.0, 1.0, 2.0])
    prn = Cecelia._summary_agg(dfn, "matrix"; measure=nothing, granularity=:cell, nbins=0,
                               normalize=:none, by_image=false, matrix_mode="profile",
                               measures=["speed"], category="st")
    c2 = first(c for c in prn["cells"] if c["x"] == "2")
    @test c2["value"] === nothing && c2["n"] == 0     # state 2 has only a NaN → null cell

    # EMPTY FRAME (a population with no rows in this image) → an empty GRID, never an error. pop_df
    # returns a frame with no columns at all, which used to trip the category check and print
    # "matrix needs a `category` column present in the data" into the panel — the failure a per-image
    # board of cluster pops hits whenever one cluster is absent from one image. Every other chart type
    # answers this with an empty series; the response keys must match the populated ones so the
    # renderer's empty state fires instead of breaking.
    for (mode, extra) in (("crosstab", "normalize"), ("profile", "zscore"), ("composition", "normalize"))
        e = Cecelia._summary_agg(DataFrame(), "matrix"; measure=nothing, granularity=:cell, nbins=0,
                                 normalize=:none, by_image=false, matrix_mode=mode,
                                 measures=["speed"], category="tr")
        @test e["chartType"] == "matrix" && e["matrixMode"] == mode && e["category"] == "tr"
        @test isempty(e["cells"]) && isempty(e["xLabels"]) && isempty(e["yLabels"])
        @test haskey(e, extra) && haskey(e, "valueLabel")   # same shape as the populated response
    end
    # …but an unknown mode is still an error, empty frame or not
    @test_throws ErrorException Cecelia._summary_agg(DataFrame(), "matrix"; measure=nothing,
        granularity=:cell, nbins=0, normalize=:none, by_image=false, matrix_mode="bogus", category="tr")
end

@testset "plot attribute grouping (compare by attr)" begin
    # group cross-image series by an image attribute: images sharing a value pool into one series
    # labelled by the value; an image with no value falls back to its uID. No fixture.
    df = DataFrame("value_name" => fill("A", 6), "pop" => fill("/p", 6),
                   "uID" => ["x1","x1","x2","x2","y1","y1"],
                   "m"   => [1.0, 2.0, 3.0, 4.0, 10.0, 12.0])
    amap = Dict("x1"=>"T", "x2"=>"T", "y1"=>"C")
    r = Cecelia._summary_agg(df, "bar"; measure="m", granularity=:cell, nbins=0,
                             normalize=:none, by_image=true, attr_map=amap)
    @test length(r["series"]) == 2
    @test Set(s["uID"] for s in r["series"]) == Set(["T", "C"])
    byu = Dict(s["uID"] => s for s in r["series"])
    @test byu["T"]["n"] == 4 && byu["C"]["n"] == 2          # x1+x2 pooled under "T"
    # image missing the attribute → falls back to its uID
    r2 = Cecelia._summary_agg(df, "bar"; measure="m", granularity=:cell, nbins=0,
                              normalize=:none, by_image=true, attr_map=Dict("x1"=>"T", "x2"=>"T"))
    @test Set(s["uID"] for s in r2["series"]) == Set(["T", "y1"])
    # no attr_map → group by image as before (3 images)
    r3 = Cecelia._summary_agg(df, "bar"; measure="m", granularity=:cell, nbins=0,
                              normalize=:none, by_image=true)
    @test length(r3["series"]) == 3

    # SERIES AXIS is category-sorted (`_sort_cats`): a multi-attribute cross like "Treatment.Mouse"
    # reads by category ("MerTK.M1", "MerTK.M2", "WT.M1", "WT.M2") instead of image insertion order
    # ("WT.M2", "MerTK.M1", "WT.M1", …). The colour legend + x-axis both inherit this ordering.
    df_sorted = DataFrame("value_name" => fill("A", 4), "pop" => fill("/p", 4),
                          "uID" => ["u2", "u4", "u1", "u3"],   # deliberately scrambled uID order
                          "m"   => [1.0, 2.0, 3.0, 4.0])
    amap_sorted = Dict("u2"=>"WT.M2", "u4"=>"MerTK.M1", "u1"=>"WT.M1", "u3"=>"MerTK.M2")
    rs = Cecelia._summary_agg(df_sorted, "bar"; measure="m", granularity=:cell, nbins=0,
                              normalize=:none, by_image=true, attr_map=amap_sorted)
    @test [s["uID"] for s in rs["series"]] == ["MerTK.M1", "MerTK.M2", "WT.M1", "WT.M2"]
end

# ── cross-image (set-level) aggregation: pool pop_df across images by uID ──
@testset "plot_summary_data cross-image" begin
    h5  = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    trk = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B__tracks.h5ad")
    if !have_fixture(h5) || !have_fixture(trk)
        @test_skip "plot_summary_data cross-image (fixture missing)"
    else
        # two images that DISAGREE: uX is KDIeEm's B, uY is KDIeEx (a known third of the tracks gone,
        # speed doubled). Two copies of one table could not tell a swapped or doubled read apart.
        mk = function (uid, distinct)
            td = mktempdir(); mkpath(joinpath(td, "labelProps"))
            if distinct
                distinct_image!(td)
            else
                cp(h5,  joinpath(td, "labelProps", "B.h5ad"))
                cp(trk, joinpath(td, "labelProps", "B__tracks.h5ad"))
            end
            img = CciaImage(uid=uid, dir=td)
            img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"
            img
        end
        imgs = [mk("uX", false), mk("uY", true)]; uids = ["uX", "uY"]
        # expectations from B's own track table and the KDIeEx rule, not from the code under test
        spB = distinct_track_speeds(trk)
        spX = Dict(t => DISTINCT_SCALE * v for (t, v) in spB if distinct_keeps_track(t))
        nB, nX = length(spB), length(spX)
        @test nX < nB

        # pop_df set-level: uID column tags each image; rows = each image's own tracks
        one = pop_df(imgs[1], "live", ["B/_tracked"]; granularity=:track)
        both = pop_df(imgs, uids, "live", ["B/_tracked"]; granularity=:track)
        @test "uID" in names(both)
        @test nrow(one) == nB
        @test count(==("uX"), both.uID) == nB && count(==("uY"), both.uID) == nX

        # boxplot per_image → one box per image, each with its own numbers, + scope field
        sp = plot_summary_data(imgs, uids, "live", ["B/_tracked"], "boxplot";
                               measure="live.track.speed", granularity=:track, scope=:per_image)
        @test sp["scope"] == "per_image" && sp["chartType"] == "boxplot"
        @test length(sp["series"]) == 2
        by = Dict(s["uID"] => s for s in sp["series"])
        @test Set(keys(by)) == Set(uids)
        @test Set(keys(by["uX"])) ⊇ Set(["q1","median","q3","lower","upper","mean","n"])
        @test by["uX"]["n"] == nB && by["uY"]["n"] == nX
        @test by["uX"]["median"] ≈ distinct_median(values(spB))
        @test by["uY"]["median"] ≈ distinct_median(values(spX))
        @test by["uX"]["q1"] <= by["uX"]["median"] <= by["uX"]["q3"]

        # summarised → one pooled box across both images
        ss = plot_summary_data(imgs, uids, "live", ["B/_tracked"], "boxplot";
                               measure="live.track.speed", granularity=:track, scope=:summarised)
        @test length(ss["series"]) == 1 && ss["series"][1]["n"] == nB + nX
        @test ss["series"][1]["median"] ≈ distinct_median(vcat(collect(values(spB)), collect(values(spX))))

        # SAME data source, different chart type (bar of mean ± sd) — chart ⊥ data source
        br = plot_summary_data(imgs, uids, "live", ["B/_tracked"], "bar";
                               measure="live.track.speed", granularity=:track, scope=:per_image)
        @test br["chartType"] == "bar" && length(br["series"]) == 2
        bb = Dict(s["uID"] => s for s in br["series"])
        @test Set(keys(bb["uX"])) ⊇ Set(["value", "sd", "n"])
        @test bb["uX"]["value"] ≈ sum(values(spB)) / nB
        @test bb["uY"]["value"] ≈ sum(values(spX)) / nX

        # histogram per_image → 2 overlay series sharing bin edges, each summing to its own tracks
        hh = plot_summary_data(imgs, uids, "live", ["B/_tracked"], "histogram";
                               measure="live.track.speed", granularity=:track, scope=:per_image, nbins=10)
        @test length(hh["series"]) == 2 && length(hh["binEdges"]) == 11
        @test sort([sum(s["counts"]) for s in hh["series"]]) == sort([nB, nX])
    end
end

# ── track-grained plots return the per-track AGGREGATE columns they name ───────
# A track-cluster run's features (its clustfeatures sidecar → the heatmap's rows) are EXPANDED names —
# `live.cell.hmm.state.movement.1` — which exist only once `track_props` aggregates their base cell
# measure. pop_df must derive those bases from the requested columns; before it did, every HMM row of
# the cluster heatmap was silently dropped (only the motility rows came back) and a `live` per-track
# plot of an HMM frequency errored "column … not found".
@testset "track-grained plots return the aggregates they name" begin
    h5  = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    trk = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B__tracks.h5ad")
    cf  = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B__tracks.clustfeatures.json")
    if !have_fixture(h5) || !have_fixture(trk) || !have_fixture(cf)
        @test_skip "track aggregates in plots (fixture missing)"
    else
        td = mktempdir(); mkpath(joinpath(td, "labelProps"))
        for f in (h5, trk, cf); cp(f, joinpath(td, "labelProps", basename(f))); end
        img = CciaImage(uid="KDIeEm", dir=td)
        img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"
        # a per-cell HMM state (integer code set → categorical → per-track `{base}.{state}` frequencies)
        cells = label_props(img; value_name="B") |> select_cols(["track_id"]) |> as_df
        label_props(img_label_props_path(img, "B")) |>
            add_obs(DataFrame("label" => cells.label,
                              "live.cell.hmm.state.movement" => [Float64(l % 3 + 1) for l in cells.label])) |> save!

        hmm = ["live.cell.hmm.state.movement.$k" for k in 1:3]
        feats = vcat("live.track.speed", hmm, "live.cell.speed.mean")   # motility, frequencies, a numeric mean
        # the request ClusterHeatmapPanel builds (utils/clusterHeatmapBody.ts): profile over the run column
        r = plot_summary_data(img, "trackclust", ["root"], "matrix"; granularity=:track,
                              matrix_mode="profile", measures=feats, category="clusters.movement",
                              zscore=true, cluster_suffix="movement")
        @test r["yLabels"] == feats                                  # every requested row, in order
        ntr = nrow(track_props(img; value_name="B"))
        @test sum(r["xCounts"]) == ntr && length(r["xLabels"]) == 3  # every track in one of 3 clusters
        @test all(c -> c["value"] !== nothing, r["cells"])           # each row varies across clusters

        # the same frequency through a per-track `live` plot (the cell-properties panel at track grain)
        b = plot_summary_data(img, "live", ["B/_tracked"], "boxplot"; granularity=:track, measure=hmm[1])
        @test length(b["series"]) == 1 && b["series"][1]["n"] == ntr
        @test 0.0 <= b["series"][1]["median"] <= 1.0                  # a within-track frequency

        # a cell-grained track read naming a per-CELL column derives no phantom base (no unknown-column
        # warning from the reader) and still carries the column
        d = @test_logs min_level=Logging.Warn pop_df(img, "trackclust", ["root"]; value_name="B",
                       granularity=:cell, pop_cols=["live.cell.hmm.state.movement"])
        @test "live.cell.hmm.state.movement" in names(d)
    end
end

# ── a track-cluster frequency reads the cluster NAMES (track_cluster_frequency.json) ─────────────
# "What fraction of each gated population's tracks is Directed?" — the IDs a cluster population claims
# pool under its name and colour; an ID nobody named keeps its number; no names → the raw IDs.
@testset "track-cluster frequency pools named clusters" begin
    h5  = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    trk = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B__tracks.h5ad")
    if !have_fixture(h5) || !have_fixture(trk)
        @test_skip "track-cluster frequency (fixture missing)"
    else
        td = mktempdir(); mkpath(joinpath(td, "labelProps"))
        for f in (h5, trk); cp(f, joinpath(td, "labelProps", basename(f))); end
        img = CciaImage(uid="KDIeEm", dir=td)
        img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"
        ids = track_props(img; value_name="B")[!, "clusters.movement"]
        n(k) = count(v -> !ismissing(v) && isfinite(v) && Int(v) == k, ids)
        req() = plot_summary_data(img, "live", ["B/_tracked"], "frequency"; granularity=:track,
                                  measure="clusters.movement")
        raw = req()
        @test raw["categories"] == ["0", "1", "2"] && !haskey(raw, "categoryMembers")
        tc = PopulationTree(pop_type="trackclust", value_name="B")
        add_pop!(tc, "Directed"; filter_measure="clusters.movement", filter_fun="in",
                 filter_values=[0, 2], colour="#c061cb")
        save_pop_tree!(tc, img)
        r = req()
        @test r["categories"] == ["1", "Directed"]
        @test r["series"][1]["counts"] == [n(1), n(0) + n(2)]       # IDs 0 and 2 pooled
        @test sum(r["series"][1]["counts"]) == sum(raw["series"][1]["counts"])
        # a non-cluster categorical measure is untouched
        @test Cecelia._cluster_category_names([img], [""], ["B"], "track_state", :track) === nothing

        # the same measure on a BOXPLOT is the per-image composition: one series per (pop, category),
        # each point an image's fraction — named, pooled, and still reported categorical
        b = plot_summary_data(img, "live", ["B/_tracked"], "boxplot"; granularity=:track,
                              measure="clusters.movement", raw_points=true, composition=true)
        # without the opt-in the same request is an ordinary box of the raw codes
        @test plot_summary_data(img, "live", ["B/_tracked"], "boxplot"; granularity=:track,
                                measure="clusters.movement")["groupBy"] === nothing
        @test b["measureType"] == "categorical" && b["groupBy"] == "clusters.movement"
        @test [s["group"] for s in b["series"]] == ["1", "Directed"]
        tot = n(0) + n(1) + n(2)
        @test b["series"][2]["median"] ≈ (n(0) + n(2)) / tot && b["series"][1]["n"] == 1
        @test !haskey(b, "categoryClaims")                          # a population lends its name, not its colour
        @test r["categoryMembers"] == Dict("|B" => Dict("Directed" => ["0", "2"]))

        # PER IMAGE names: a second image clustered in another run, with no names of its own, keeps its
        # raw IDs — image 1's "0 = Directed" must not relabel image 2's unrelated ID 0
        td2 = mktempdir(); mkpath(joinpath(td2, "labelProps"))
        for f in (h5, trk); cp(f, joinpath(td2, "labelProps", basename(f))); end
        img2 = CciaImage(uid="KDIeE2", dir=td2)
        img2.label_props["B"] = "B.h5ad"; img2.label_props["_active"] = "B"
        m = plot_summary_data([img, img2], ["KDIeEm", "KDIeE2"], "live", ["B/_tracked"], "frequency";
                              scope=:per_image, granularity=:track, measure="clusters.movement")
        cats = m["categories"]
        @test Set(cats) == Set(["0", "1", "2", "Directed"])
        s2 = only(s for s in m["series"] if s["uID"] == "KDIeE2")
        @test s2["counts"][findfirst(==("Directed"), cats)] == 0
        @test s2["counts"][findfirst(==("0"), cats)] == n(0)
        @test !haskey(m["categoryMembers"], "KDIeE2|B")
        # a legacy joint run (no recorded members) is ONE scope: complete cases across both images, no
        # per-image run labels
        cl = plot_summary_data([img, img2], ["KDIeEm", "KDIeE2"], "live", ["B/_tracked"], "boxplot";
                               scope=:per_image, granularity=:track, measure="clusters.movement",
                               raw_points=true, composition=true)
        @test Set(s["group"] for s in cl["series"]) == Set(["0", "1", "2", "Directed"])
        # a legacy image beside an image whose entry RECORDS its own run: that run names its members and
        # image 1 is not one, so the two images' unnamed IDs are two runs' clusters, not one box
        write(joinpath(td2, "labelProps", "B__tracks.clustfeatures.json"),
              JSON3.write(Dict("clusters.movement" => Dict("features" => String[], "partOf" => ["KDIeE2"]))))
        lr = plot_summary_data([img, img2], ["KDIeEm", "KDIeE2"], "live", ["B/_tracked"], "boxplot";   # MAINT-EXEMPT: uid strings of the images above, no fixture read
                               scope=:per_image, granularity=:track, measure="clusters.movement",
                               raw_points=true, composition=true)
        @test Set(s["group"] for s in lr["series"]) ==
              Set(["Directed", "1 (unrecorded run)", "0 (run KDIeE2)", "1 (run KDIeE2)", "2 (run KDIeE2)"])
        @test all(s -> s["n"] == 1, lr["series"])
        # …but an image that plots NO cluster ID (never clustered for the column: its rows are missing) is
        # no run at all — the one recorded run keeps its plain IDs
        nc = DataFrame(uID = ["KDIeE2", "KDIeE2", "KDIeEm"], value_name = ["B", "B", "B"],   # MAINT-EXEMPT: uid strings of the images above, no fixture read
                       var"clusters.movement" = Union{Missing,Float64}[0.0, 1.0, missing])
        out, _ = Cecelia._named_cluster_frame(nc, [img, img2], ["KDIeEm", "KDIeE2"], ["B"], "clusters.movement",   # MAINT-EXEMPT: uid strings, no fixture read
                                              :track, "boxplot"; composition = true)
        @test isequal(out[!, "clusters.movement"], Union{Missing,String}["0", "1", missing])
        # two RECORDED runs, one per image
        for (d, u) in ((td, "KDIeEm"), (td2, "KDIeE2"))
            write(joinpath(d, "labelProps", "B__tracks.clustfeatures.json"),
                  JSON3.write(Dict("clusters.movement" => Dict("features" => String[], "partOf" => [u]))))
        end
        # …and on the per-image COMPOSITION two runs' categories are not one set: image 2 (whose run named
        # nothing) gives no Directed point rather than a false 0, image 1 no false 0 for the IDs it pooled,
        # and an unnamed ID is its own run's cluster, not the other run's ID of that number
        cb = plot_summary_data([img, img2], ["KDIeEm", "KDIeE2"], "live", ["B/_tracked"], "boxplot";
                               scope=:per_image, granularity=:track, measure="clusters.movement",
                               raw_points=true, composition=true)
        grp(g) = only(s for s in cb["series"] if s["group"] == g)
        @test Set(s["group"] for s in cb["series"]) ==
              Set(["Directed", "1 (run KDIeEm)", "0 (run KDIeE2)", "1 (run KDIeE2)", "2 (run KDIeE2)"])
        @test grp("Directed")["n"] == 1 && grp("Directed")["median"] ≈ (n(0) + n(2)) / (n(0) + n(1) + n(2))
        @test all(s -> s["n"] == 1, cb["series"])
        @test cb["categoryMembers"]["KDIeE2|B"]["0 (run KDIeE2)"] == ["0"]   # a brush chip still finds ID 0
        # the FREQUENCY chart reads the same levels: run 1's ID 1 and run 2's ID 1 are two categories
        fr = plot_summary_data([img, img2], ["KDIeEm", "KDIeE2"], "live", ["B/_tracked"], "frequency";   # MAINT-EXEMPT: uid strings of the images above, no fixture read
                               scope=:per_image, granularity=:track, measure="clusters.movement")
        @test Set(fr["categories"]) == Set(["Directed", "1 (run KDIeEm)", "0 (run KDIeE2)", "1 (run KDIeE2)", "2 (run KDIeE2)"])
        f2 = only(s for s in fr["series"] if s["uID"] == "KDIeE2")
        @test f2["counts"][findfirst(==("1 (run KDIeEm)"), fr["categories"])] == 0
        @test f2["counts"][findfirst(==("1 (run KDIeE2)"), fr["categories"])] == n(1)
        # …and so does the composition HEATMAP, whose columns are the category's levels
        hm = DataFrame(uID = ["KDIeEm", "KDIeE2"], value_name = ["B", "B"],   # MAINT-EXEMPT: uid strings, no fixture read
                       var"clusters.movement" = [1.0, 1.0])
        ho, _ = Cecelia._named_cluster_frame(hm, [img, img2], ["KDIeEm", "KDIeE2"], ["B"], nothing,   # MAINT-EXEMPT: uid strings, no fixture read
                                             :track, "matrix"; matrix_mode = "composition", category = "clusters.movement")
        @test ho[!, "clusters.movement"] == ["1 (run KDIeEm)", "1 (run KDIeE2)"]

        # …but an image of the SAME run (clustfeatures `partOf`) without its own copy of the names
        # reads the run's — else its Directed tracks would count as a false 0
        part = Dict("clusters.movement" => Dict("features" => String[], "partOf" => ["KDIeEm", "KDIeE2"]))
        for d in (td, td2)
            write(joinpath(d, "labelProps", "B__tracks.clustfeatures.json"), JSON3.write(part))
        end
        m2 = plot_summary_data([img, img2], ["KDIeEm", "KDIeE2"], "live", ["B/_tracked"], "frequency";
                               scope=:per_image, granularity=:track, measure="clusters.movement")
        @test Set(m2["categories"]) == Set(["1", "Directed"])
        @test m2["categoryMembers"]["KDIeE2|B"] == Dict("Directed" => ["0", "2"])
        # PER ID: image 2 now names ID 1 itself but not 0/2 — those still read the run's "Directed"
        t2 = PopulationTree(pop_type="trackclust", value_name="B")
        add_pop!(t2, "Slow"; filter_measure="clusters.movement", filter_fun="in", filter_values=[1], colour="#111111")
        save_pop_tree!(t2, img2)
        m3 = plot_summary_data([img, img2], ["KDIeEm", "KDIeE2"], "live", ["B/_tracked"], "frequency";
                               scope=:per_image, granularity=:track, measure="clusters.movement")
        @test m3["categoryMembers"]["KDIeE2|B"] == Dict("Directed" => ["0", "2"], "Slow" => ["1"])
        # …and image 1, which never named ID 1, reads the run's "Slow" for it
        @test m3["categoryMembers"]["KDIeEm|B"] == Dict("Directed" => ["0", "2"], "Slow" => ["1"])
        # an image's OWN name is never widened by the run's: image 2 calls ID 1 "Directed" itself
        t3 = PopulationTree(pop_type="trackclust", value_name="B")
        add_pop!(t3, "Directed"; filter_measure="clusters.movement", filter_fun="in", filter_values=[1], colour="#222222")
        save_pop_tree!(t3, img2)
        m4 = plot_summary_data([img, img2], ["KDIeEm", "KDIeE2"], "live", ["B/_tracked"], "frequency";
                               scope=:per_image, granularity=:track, measure="clusters.movement")
        @test m4["categoryMembers"]["KDIeE2|B"] == Dict("Directed" => ["1"])
        # …nor when it is a SUBSET of the run's: image 2's "Directed = 0" against image 1's "0, 2" may
        # be a deliberate narrowing, and image 2's own population excludes ID 2 — so its ID 2 stays a
        # number, matching what image 2's Directed population holds. The drift is logged.
        t4 = PopulationTree(pop_type="trackclust", value_name="B")
        add_pop!(t4, "Directed"; filter_measure="clusters.movement", filter_fun="in", filter_values=[0], colour="#333333")
        save_pop_tree!(t4, img2)
        m5 = @test_logs (:warn, r"name clusters.movement differently") match_mode=:any plot_summary_data(
            [img, img2], ["KDIeEm", "KDIeE2"], "live", ["B/_tracked"], "frequency";
            scope=:per_image, granularity=:track, measure="clusters.movement")
        @test m5["categoryMembers"]["KDIeE2|B"] == Dict("Directed" => ["0"])
        s5 = only(s for s in m5["series"] if s["uID"] == "KDIeE2")
        @test s5["counts"][findfirst(==("Directed"), m5["categories"])] == n(0)
        @test s5["counts"][findfirst(==("2"), m5["categories"])] == n(2)
        # image 1 keeps its own wider "Directed = 0, 2"
        @test m5["categoryMembers"]["KDIeEm|B"]["Directed"] == ["0", "2"]
    end
end

# ── the per-image composition frame: images are the points, an absent category is a 0 ─────────────
@testset "composition frame — per-image fractions, complete cases" begin
    df = DataFrame("value_name" => fill("T", 7), "pop" => ["OTI", "OTI", "OTI", "OTI", "OTI", "gBT", "gBT"],
                   "uID" => ["m1", "m1", "m1", "m2", "m2", "m1", "m1"],
                   "clusters.movement" => Union{Missing,String}["Directed", "Confined", "Directed",
                                                                "Confined", missing, "Confined", "Confined"])
    f = Cecelia._composition_frame(df, "clusters.movement")
    at(p, u, k) = only(f.proportion[(f.pop .== p) .& (f.uID .== u) .& (f[!, "clusters.movement"] .== k)])
    @test at("OTI", "m1", "Directed") ≈ 2 / 3 && at("OTI", "m1", "Confined") ≈ 1 / 3
    @test at("OTI", "m2", "Directed") == 0.0          # absent in m2 → a 0, not a missing point
    @test at("OTI", "m2", "Confined") == 1.0          # the missing row has no category → no denominator
    @test at("gBT", "m1", "Directed") == 0.0
    @test nrow(f) == 6                                 # 3 (pop, image) units × 2 categories
    # grouped by an image attribute: one series per (attribute, pop, category), images as points
    r = Cecelia._summary_agg(df, "points"; measure="clusters.movement", granularity=:track,
                             nbins=30, normalize=:none, by_image=true, composition=true,
                             attr_map=Dict("m1" => "WT", "m2" => "WT"))
    oti_dir = only(s for s in r["series"] if s["pop"] == "OTI" && s["group"] == "Directed")
    @test sort(oti_dir["points"]) ≈ [0.0, 2 / 3]       # both mice, one point each
    # "pool populations": each image's fraction of the POOLED tracks, not each pop's side by side
    c = Cecelia._summary_agg(df, "points"; measure="clusters.movement", granularity=:track,
                             nbins=30, normalize=:none, by_image=false, composition=true, collapse_series=true)
    dir = only(s for s in c["series"] if s["group"] == "Directed")
    @test sort(dir["points"]) ≈ [0.0, 2 / 5]            # m1: 2 of 5 pooled tracks; m2: 0 of 1
    # SCOPED (two clustering runs of one segmentation): complete cases within a run only — m2's run has
    # no "Directed", so no 0 for it; m1 pooled its IDs, so no 0 for "0"
    ds = DataFrame("value_name" => fill("T", 4), "pop" => fill("OTI", 4), "uID" => ["m1", "m1", "m2", "m2"],
                   "clusters.movement" => ["Directed", "1", "0", "1"])
    fs = Cecelia._composition_frame(ds, "clusters.movement"; scope = ["r1", "r1", "r2", "r2"])
    @test nrow(fs) == 4
    @test Set(zip(fs.uID, fs[!, "clusters.movement"])) == Set([("m1", "Directed"), ("m1", "1"), ("m2", "0"), ("m2", "1")])
end

# ── the state-signature heatmap follows its HMM run (docs/todo/HMM_FIT_QUALITY_PLAN.md) ─────────
# Rows = the measures the run was FITTED on, then the requested extras; the response carries the fit.
# A run with no fit record (fitted before it existed) keeps exactly the requested rows.
@testset "state signature rows follow the HMM fit record" begin
    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    if !have_fixture(h5)
        @test_skip "state signature fit (fixture missing)"
    else
        td = mktempdir(); mkpath(joinpath(td, "labelProps"))
        cp(h5, joinpath(td, "labelProps", "B.h5ad"))
        img = CciaImage(uid="KDIeEm", dir=td)
        img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"
        props = img_label_props_path(img, "B")
        cells = label_props(props) |> select_cols(["label"]) |> as_df
        label_props(props) |> add_obs(DataFrame("label" => cells.label,
            "live.cell.hmm.state.mv" => [Float64(l % 2 + 1) for l in cells.label])) |> save!
        req = (; granularity=:cell, matrix_mode="profile", category="live.cell.hmm.state.mv")
        extra = ["live.cell.angle"]

        r0 = plot_summary_data(img, "live", ["B/_tracked"], "matrix"; req..., measures=extra)
        @test r0["yLabels"] == extra && !haskey(r0, "fit")             # no record → unchanged

        Cecelia.put_props_sidecar_entry!(Cecelia.hmm_fit_path(props), "mv",
            Dict("modelMeasurements" => ["live.cell.speed", "live.cell.angle"], "numStates" => 2,
                 "logLik" => -12.5, "bic" => 40.0, "converged" => true, "nObs" => 99))
        r = plot_summary_data(img, "live", ["B/_tracked"], "matrix"; req..., measures=extra)
        @test r["yLabels"] == ["live.cell.speed", "live.cell.angle"]   # modelled first, no duplicate
        @test r["fit"]["numStates"] == 2 && r["fit"]["logLik"] == -12.5 && !haskey(r["fit"], "nObs")
        # the (value_name, pop) target form and the multi-image form resolve the same record
        rt = plot_summary_data([img], ["KDIeEm"], "live", [("B", "_tracked")], "matrix"; req..., measures=extra)
        @test rt["yLabels"] == r["yLabels"] && rt["fit"]["numStates"] == 2
        # images holding DIFFERENT runs under the column (re-run on a subset): no record speaks for the
        # pooled rows — no caption, the requested rows, and the response says the column mixes runs
        td2 = mktempdir(); mkpath(joinpath(td2, "labelProps"))
        cp(props, joinpath(td2, "labelProps", "B.h5ad"))
        img2 = CciaImage(uid="KDIeE2", dir=td2)
        img2.label_props["B"] = "B.h5ad"; img2.label_props["_active"] = "B"
        props2 = img_label_props_path(img2, "B")
        rec(ll; at = "2026-11-01T10:00:00") = Dict("modelMeasurements" => ["live.cell.speed", "live.cell.angle"],
            "numStates" => 2, "logLik" => ll, "bic" => 40.0, "converged" => true, "nObs" => 99, "at" => at)
        Cecelia.put_props_sidecar_entry!(Cecelia.hmm_fit_path(props), "mv", rec(-12.5))
        Cecelia.put_props_sidecar_entry!(Cecelia.hmm_fit_path(props2), "mv", rec(-7.0))
        rm2 = plot_summary_data([img, img2], ["KDIeEm", "KDIeE2"], "live", ["B/_tracked"], "matrix"; req..., measures=extra)
        @test !haskey(rm2, "fit") && rm2["fitMixed"] == true && rm2["yLabels"] == extra
        # …the same joint run, stamped at another moment on each image, is still one record
        Cecelia.put_props_sidecar_entry!(Cecelia.hmm_fit_path(props2), "mv", rec(-12.5; at = "2026-11-01T10:00:09"))
        rs2 = plot_summary_data([img, img2], ["KDIeEm", "KDIeE2"], "live", ["B/_tracked"], "matrix"; req..., measures=extra)
        @test rs2["fit"]["logLik"] == -12.5 && !haskey(rs2, "fitMixed")
        # an image holding DECODED states with no record (the column predates records) beside a recorded
        # one: no record describes its states, so the recorded run must not caption the pooled rows
        Cecelia.drop_props_sidecar_keys!(Cecelia.hmm_fit_path(props2),
            Cecelia.read_props_sidecar(Cecelia.hmm_fit_path(props2)), ["mv"])
        ru = plot_summary_data([img, img2], ["KDIeEm", "KDIeE2"], "live", ["B/_tracked"], "matrix"; req..., measures=extra)   # MAINT-EXEMPT: uid strings of the images above, no fixture read
        @test !haskey(ru, "fit") && ru["fitMixed"] == true && ru["yLabels"] == extra
        # …but a re-run that decoded NOTHING there (all-NaN column, record dropped) plots no state from it:
        # the recorded run is the only one drawn, and keeps its caption
        cells2 = label_props(props2) |> select_cols(["label"]) |> as_df
        label_props(props2) |> add_obs(DataFrame("label" => cells2.label,
            "live.cell.hmm.state.mv" => fill(NaN, nrow(cells2)))) |> save!
        rn = plot_summary_data([img, img2], ["KDIeEm", "KDIeE2"], "live", ["B/_tracked"], "matrix"; req..., measures=extra)   # MAINT-EXEMPT: uid strings of the images above, no fixture read
        @test rn["fit"]["logLik"] == -12.5 && !haskey(rn, "fitMixed")
        # not an HMM column → untouched
        rc = plot_summary_data(img, "live", ["B/_tracked"], "matrix"; granularity=:cell,
                               matrix_mode="crosstab", category="live.cell.hmm.state.mv")
        @test !haskey(rc, "fit")
    end
end

# ── the HMM state-count elbow (docs/todo/HMM_FIT_QUALITY_PLAN.md, P3) ─────────
# Runs that differ only in numStates are one curve; any other difference (pops, measures,
# preprocessing) is another. The gain is what the reader compares — it must be against the previous K.
@testset "HMM fit curves (state-count elbow)" begin
    fam(run, k, ll; ms = ["live.cell.speed", "live.cell.angle"], pops = ["T/_tracked"], at = "2026-11-02T10:00:00") =
        Dict{String,Any}("run" => run, "numStates" => k, "logLik" => ll, "bic" => -2ll + k, "aic" => -2ll,
                         "converged" => true, "nObs" => 100, "modelMeasurements" => ms, "pops" => pops,
                         "preprocessing" => Dict("noiseFilterMeasurements" => 5), "at" => at)
    runs = [fam("k3", 3, -900.0), fam("k2", 2, -1000.0), fam("k4", 4, -880.0), fam("k3b", 3, -905.0),
            fam("shape3", 3, -50.0; ms = ["volume"]),
            fam("k2B", 2, -10.0; pops = ["B/_tracked"]),
            Dict{String,Any}("run" => "legacy")]                       # no numbers → no point
    cs = Cecelia.hmm_fit_curves(runs)
    @test length(cs) == 3
    mv = only(filter(c -> c["modelMeasurements"] == ["live.cell.speed", "live.cell.angle"] &&
                          c["pops"] == ["T/_tracked"], cs))
    @test [p["k"] for p in mv["points"]] == [2, 3, 3, 4]
    @test mv["points"][1]["gain"] === nothing
    @test mv["points"][2]["gain"] ≈ 100.0 && mv["points"][3]["gain"] ≈ 95.0   # both K=3 runs vs K=2
    @test mv["points"][4]["gain"] ≈ 20.0                                      # vs the better K=3
    @test mv["label"] == "speed, angle · T/_tracked"
    @test Cecelia._hmm_family_key(fam("a", 2, 0.0; pops = ["B", "A"])) ==
          Cecelia._hmm_family_key(fam("b", 5, 1.0; pops = ["A", "B"]))       # pop order is not a difference
    # nor is the order of the measures, in the model or in Normalise and Scale: one curve, with its gain
    S, A = "live.cell.speed", "live.cell.angle"
    ordered(run, k, ll, ms) = (e = fam(run, k, ll; ms = ms); e["preprocessing"] =
        Dict("normaliseTo" => "max", "normaliseMeasurements" => ms, "scaleMeasurements" => ms); e)
    one = only(Cecelia.hmm_fit_curves([ordered("k2", 2, -1000.0, [S, A]), ordered("k3", 3, -900.0, [A, S])]))
    @test one["points"][2]["gain"] ≈ 100.0
    @test length(Cecelia.hmm_fit_curves([ordered("k2", 2, -1000.0, [S, A]), ordered("k3", 3, -900.0, [S])])) == 2

    # one run name across images: the same fit (only `at` differs) is one point; a subset re-run (or
    # another segmentation's run) under the name is a different fit — each is kept, flagged as mixed
    rec(k, ll, at; kw...) = (e = fam("k", k, ll; at = at, kw...); delete!(e, "run"); e)
    same = Cecelia._hmm_merge_runs(["k" => rec(3, -900.0, "2026-11-02T10:00:00"),
                                    "k" => rec(3, -900.0, "2026-11-02T10:00:05")])
    @test !haskey(only(same), "mixed")
    ms = Cecelia._hmm_merge_runs(["k" => rec(3, -900.0, "2026-11-02T10:00:00"),
                                  "k" => rec(4, -700.0, "2026-11-03T10:00:00"),
                                  "k" => rec(3, -900.0, "2026-11-02T10:00:09")])
    @test [m["numStates"] for m in ms] == [3, 4] && all(m -> m["mixed"] === true, ms)
    @test all(p -> p["mixed"] === true, only(Cecelia.hmm_fit_curves(ms))["points"])
    # …and their log-likelihoods are of different observations: no gain between them, nor from one
    @test all(p -> p["gain"] === nothing, only(Cecelia.hmm_fit_curves(ms))["points"])
    k5 = fam("k5", 5, -650.0)
    @test only(p for p in only(Cecelia.hmm_fit_curves(vcat(ms, [k5])))["points"] if p["k"] == 5)["gain"] === nothing
    # two segmentations' own runs under one colName: two families, neither dropped
    seg = Cecelia._hmm_merge_runs(["k" => rec(3, -900.0, "2026-11-02T10:00:00"),
                                   "k" => rec(3, -50.0, "2026-11-04T10:00:00"; pops = ["B/_tracked"])])
    @test length(Cecelia.hmm_fit_curves(seg)) == 2
    @test all(p -> p["mixed"] === false, mv["points"])
    # two segmentations' numStates sweeps both write k2…k4: each family keeps its own K→K+1 gains
    sweep(pops, lls) = ["k$k" => (e = fam("k$k", k, ll; pops = pops); delete!(e, "run"); e)
                        for (k, ll) in zip(2:4, lls)]
    two = Cecelia.hmm_fit_curves(Cecelia._hmm_merge_runs(vcat(sweep(["T/_tracked"], [-1000.0, -900.0, -880.0]),
                                                              sweep(["B/_tracked"], [-500.0, -450.0, -440.0]))))
    @test length(two) == 2
    gains(p) = [q["gain"] for q in only(filter(c -> c["pops"] == p, two))["points"]]
    @test isequal(gains(["T/_tracked"]), [nothing, 100.0, 20.0])
    @test isequal(gains(["B/_tracked"]), [nothing, 50.0, 10.0])
    @test all(c -> all(p -> p["mixed"] === false, c["points"]), two)

    # read through the records on disk, deduplicated by run, via the plot route's entry point
    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    if have_fixture(h5)
        td = mktempdir(); mkpath(joinpath(td, "labelProps"))
        cp(h5, joinpath(td, "labelProps", "B.h5ad"))
        img = CciaImage(uid="KDIeEm", dir=td)
        img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"
        props = img_label_props_path(img, "B")
        sc = Cecelia.hmm_fit_path(props)
        for e in runs[1:3]; Cecelia.put_props_sidecar_entry!(sc, e["run"], e); end
        # a record whose state column is gone (the table was rebuilt) is a run that no longer exists
        Cecelia.put_props_sidecar_entry!(sc, "gone", fam("gone", 5, -870.0))
        labs = (label_props(props) |> select_cols(["label"]) |> as_df).label
        label_props(props) |> add_obs(DataFrame("label" => labs,
            ["live.cell.hmm.state.$k" => ones(length(labs)) for k in ("k3", "k2", "k4")]...)) |> save!
        r = plot_summary_data([img], ["KDIeEm"], "live", Tuple{String,String}[], "elbow"; scope = :summarised)
        @test r["chartType"] == "elbow" && isempty(r["series"]) && r["scope"] == "summarised"
        @test [p["k"] for p in only(r["curves"])["points"]] == [2, 3, 4]   # no K=5 from "gone"
        @test plot_summary_data(img, "live", Tuple{String,String}[], "elbow")["curves"] == r["curves"]
        @test isempty(Cecelia.hmm_fit_curve_data(CciaImage[])["curves"])
    else
        @test_skip "HMM fit curves on disk (fixture missing)"
    end
end

# ── multiple SEGMENTATIONS on one plot: (value_name, pop) targets ─────────
@testset "plot_summary_data multi-segmentation targets" begin
    h5  = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    trk = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B__tracks.h5ad")
    if !have_fixture(h5) || !have_fixture(trk)
        @test_skip "plot_summary_data multi-segmentation (fixture missing)"
    else
        # one image with the same data exposed under TWO segmentations (B, B2) — exercises the
        # targets path: a (value_name, pop) per series, vcat across segmentations.
        td = mktempdir(); mkpath(joinpath(td, "labelProps"))
        cp(h5,  joinpath(td, "labelProps", "B.h5ad"))
        cp(trk, joinpath(td, "labelProps", "B__tracks.h5ad"))
        distinct_image!(td; value_name = "B2")   # B2 disagrees with B (KDIeEx), so a swap shows
        img = CciaImage(uid="uM", dir=td)
        img.label_props["B"] = "B.h5ad"; img.label_props["B2"] = "B2.h5ad"
        img.label_props["_active"] = "B"

        targets = [("B", "/_tracked"), ("B2", "/_tracked")]
        # single image, two segmentations → one series per (segmentation, pop), distinct vn ids
        bp = plot_summary_data(img, "live", targets, "boxplot";
                               measure="live.track.speed", granularity=:track)
        @test bp["chartType"] == "boxplot" && length(bp["series"]) == 2
        @test Set(s["value_name"] for s in bp["series"]) == Set(["B", "B2"])
        @test Set(s["pop"] for s in bp["series"]) == Set(["B/_tracked", "B2/_tracked"])
        spB = distinct_track_speeds(trk)
        spX = Dict(t => DISTINCT_SCALE * v for (t, v) in spB if distinct_keeps_track(t))
        bv = Dict(s["value_name"] => s for s in bp["series"])
        @test bv["B"]["n"] == length(spB) && bv["B2"]["n"] == length(spX)
        @test bv["B"]["median"] ≈ distinct_median(values(spB))
        @test bv["B2"]["median"] ≈ distinct_median(values(spX))

        # cross-image AND cross-segmentation: 2 images × 2 segmentations → 4 per_image series
        # uN has its OWN dir with the two tables the other way round (B = KDIeEx, B2 = KDIeEm's B), so
        # reading uM's tables for uN, or swapping the images, changes the per-series values below
        td2 = mktempdir()
        distinct_image!(td2; value_name = "B")
        cp(h5, joinpath(td2, "labelProps", "B2.h5ad")); cp(trk, joinpath(td2, "labelProps", "B2__tracks.h5ad"))
        img2 = CciaImage(uid="uN", dir=td2)
        img2.label_props["B"] = "B.h5ad"; img2.label_props["B2"] = "B2.h5ad"
        img2.label_props["_active"] = "B"
        xp = plot_summary_data([img, img2], ["uM", "uN"], "live", targets, "bar";
                               measure="live.track.speed", granularity=:track, scope=:per_image)
        @test xp["scope"] == "per_image" && length(xp["series"]) == 4
        @test Set((s["uID"], s["value_name"]) for s in xp["series"]) ==
              Set([("uM","B"), ("uM","B2"), ("uN","B"), ("uN","B2")])
        xv = Dict((s["uID"], s["value_name"]) => s for s in xp["series"])
        meanB, meanX = sum(values(spB)) / length(spB), sum(values(spX)) / length(spX)
        @test xv[("uM", "B")]["value"] ≈ meanB && xv[("uM", "B2")]["value"] ≈ meanX
        @test xv[("uN", "B")]["value"] ≈ meanX && xv[("uN", "B2")]["value"] ≈ meanB
    end
end

# ── summary-plot aggregation: pure helpers (no fixture) ───────────────────
@testset "plot_summary_data helpers" begin
    @test Cecelia._hist_edges(Float64[], 10) == Float64[]            # no data → no edges
    @test length(Cecelia._hist_edges([5.0], 4)) == 5                 # single value → 1-wide bin
    let edges = Cecelia._hist_edges([0.0, 10.0], 10)
        @test Cecelia._hist_counts([0.0, 5.0, 9.99, NaN, 10.0], edges) |> sum == 4  # NaN skipped
    end
    @test Cecelia._catkey(2.0) == "2" && Cecelia._catkey(1.5) == "1.5"
    @test Cecelia._sort_cats(["10", "2", "1"]) == ["1", "2", "10"]   # numeric, not lexical
    @test Cecelia._sort_cats(["b", "a"]) == ["a", "b"]               # lexical fallback
    # derived-pop registry is generic: /_tracked is a `live` derived pop, none for `flow`
    @test derived_pop_paths("live") == ["/_tracked"]
    @test isempty(derived_pop_paths("flow"))
end

@testset "series follow the populations' pick order, images stay category-sorted" begin
    # rows arrive image-major; the picked order is /T/CD8 before /B — the reverse of by-name
    df = DataFrame(uID = ["u2", "u2", "u1", "u1"], value_name = fill("cpSAM", 4),
                   pop = ["/B", "/T/CD8", "/B", "/T/CD8"], m = [1.0, 2.0, 3.0, 4.0])
    picked = [("cpSAM", "/T/CD8"), ("cpSAM", "/B")]
    g = Cecelia._series_groups(df; by_image = true, pop_order = picked)
    @test [(x.uid, x.sid) for x in g] ==
          [("u1", "cpSAM/T/CD8"), ("u1", "cpSAM/B"), ("u2", "cpSAM/T/CD8"), ("u2", "cpSAM/B")]
    # bare pop paths (a one-segmentation request) rank the same; nothing picked = by name
    @test [x.sid for x in Cecelia._series_groups(df; pop_order = ["/T/CD8", "/B"])] == ["cpSAM/T/CD8", "cpSAM/B"]
    @test [x.sid for x in Cecelia._series_groups(df)] == ["cpSAM/B", "cpSAM/T/CD8"]
    # a series nobody picked sorts after every picked one
    @test [x.sid for x in Cecelia._series_groups(df; pop_order = ["/B"])] == ["cpSAM/B", "cpSAM/T/CD8"]
    @test [x.sid for x in Cecelia._series_groups(df; pop_order = ["/T/CD8"])] == ["cpSAM/T/CD8", "cpSAM/B"]
end

@testset "attribute groups follow the user's order, the rest category-sorted after" begin
    df = DataFrame(uID = ["u1", "u2", "u3", "u4"], value_name = fill("cpSAM", 4),
                   pop = fill("/B", 4), m = [1.0, 2.0, 3.0, 4.0])
    amap = Dict("u1" => "1", "u2" => "2", "u3" => "10", "u4" => "WT")
    grp(o) = [x.uid for x in Cecelia._series_groups(df; by_image = true, attr_map = amap, attr_order = o)]
    @test grp(nothing) == ["1", "10", "2", "WT"]                     # mixed → lexical fallback
    @test grp(["WT", "2"]) == ["WT", "2", "1", "10"]                 # named first, the rest sorted after
    @test grp(["gone", "10"]) == ["10", "1", "2", "WT"]              # a stale value is ignored
    @test Cecelia._ordered_cats(["3", "1", "2"], String[]) == ["1", "2", "3"]   # empty = category sort
end

@testset "heatmap across images pools each channel by name" begin
    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    trk = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B__tracks.h5ad")
    if !have_fixture(h5) || !have_fixture(trk)
        @test_skip "heatmap channel names (fixture missing)"
    else
        mk = function (uid, chans)
            td = mktempdir(); mkpath(joinpath(td, "labelProps"))
            cp(h5, joinpath(td, "labelProps", "B.h5ad")); cp(trk, joinpath(td, "labelProps", "B__tracks.h5ad"))
            img = CciaImage(uid=uid, dir=td)
            img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"
            img.im_channel_names = Dict{String,Any}("default" => chans, "_active" => "default")
            img
        end
        x, y = mk("uX", ["CD4", "CD8", "GFP", "TOM"]), mk("uY", ["CD8", "CD4", "GFP", "TOM"])
        # same tables under both uids, channels swapped on uY: the CD4 row (asked for by a legacy raw
        # name, `mean_intensity_0`, named against the first image) must average uX's column 0 with uY's
        # column 1 — and comes back keyed by the channel NAME (docs/todo/CHANNEL_NAMES_PLAN.md)
        raw = pop_df(x, "live", ["B/_tracked"]; pop_cols=["mean_intensity_0", "mean_intensity_1"], raw_channel_names=true)
        want = (sum(raw.mean_intensity_0) + sum(raw.mean_intensity_1)) / (2 * nrow(raw))
        cellv(r, m) = first(c["value"] for c in r["cells"] if c["y"] == m)
        kw = (; matrix_mode="profile", measures=["mean_intensity_0"], category="pop")
        r = plot_summary_data([x, y], ["uX", "uY"], "live", ["B/_tracked"], "matrix"; kw...)
        @test cellv(r, "CD4") ≈ want
        @test cellv(plot_summary_data([x, y], ["uX", "uY"], "live", ["B/_tracked"], "matrix";
                                      kw..., measures=["CD4"]), "CD4") ≈ want      # asked for by name
        # the targets form, likewise
        rt = plot_summary_data([x, y], ["uX", "uY"], "live", [("B", "/_tracked")], "matrix"; kw...)
        @test cellv(rt, "CD4") ≈ want
        # same order → each image's own column 0, as before
        y.im_channel_names = Dict{String,Any}("default" => ["CD4", "CD8", "GFP", "TOM"], "_active" => "default")
        r0 = plot_summary_data([x, y], ["uX", "uY"], "live", ["B/_tracked"], "matrix"; kw...)
        @test cellv(r0, "CD4") ≈ sum(raw.mean_intensity_0) / nrow(raw)
        # unresolvable: CD4 not on uY → refused, naming it
        y.im_channel_names = Dict{String,Any}("default" => ["CD8", "GFP", "TOM", "x"], "_active" => "default")
        err = try plot_summary_data([x, y], ["uX", "uY"], "live", ["B/_tracked"], "matrix"; kw...); nothing
              catch e; e end
        @test err isa ArgumentError && occursin("uY/B: CD4 not on this image", err.msg) &&
              occursin("uY", err.msg)
        # a column that has to stay RAW is read raw on every image, never renamed on the ones with names:
        # no names on the first image → pooled by index, both images' cells in the row
        celln(r, m) = first(c["n"] for c in r["cells"] if c["y"] == m)
        x.im_channel_names = Dict{String,Any}()
        y.im_channel_names = Dict{String,Any}("default" => ["CD4", "CD8", "GFP", "TOM"], "_active" => "default")
        ru = plot_summary_data([x, y], ["uX", "uY"], "live", ["B/_tracked"], "matrix"; kw...)
        @test celln(ru, "mean_intensity_0") == 2 * nrow(raw)
        # a name on two channels (case aside) can't be a name → the single-image row reads the raw column
        x.im_channel_names = Dict{String,Any}("default" => ["CD4", "cd4", "GFP", "TOM"], "_active" => "default")
        rd = plot_summary_data(x, "live", ["B/_tracked"], "matrix"; kw...)
        @test cellv(rd, "mean_intensity_0") ≈ sum(raw.mean_intensity_0) / nrow(raw)
    end
end

@testset "grouped by image attribute — stats test the groups within each population" begin
    # Two populations × WT/KO, cells counted per image. /a is fully separated (WT 1,2,3 vs KO 10,11,12);
    # /b overlaps (WT 4,6,8 vs KO 5,7,9). Plotted alone, each is an exact two-sided Mann-Whitney 3 vs 3:
    # /a p = 2/C(6,3) = 0.1, /b U = 3 → p = 0.7. One Kruskal over all four boxes would instead compare
    # /a in WT with /b in KO and Bonferroni-adjust six pairs.
    cnt = Dict(("/a", "w1") => 1, ("/a", "w2") => 2, ("/a", "w3") => 3,
               ("/a", "k1") => 10, ("/a", "k2") => 11, ("/a", "k3") => 12,
               ("/b", "w1") => 4, ("/b", "w2") => 6, ("/b", "w3") => 8,
               ("/b", "k1") => 5, ("/b", "k2") => 7, ("/b", "k3") => 9)
    rows = [(p, u) for ((p, u), n) in sort(collect(cnt)) for _ in 1:n]
    df = DataFrame("value_name" => fill("A", length(rows)), "pop" => first.(rows),
                   "uID" => last.(rows), "label" => 1:length(rows))
    am = Dict(u => startswith(u, "w") ? "WT" : "KO" for u in ("w1", "w2", "w3", "k1", "k2", "k3"))
    r = Cecelia._summary_agg(df, "boxplot"; measure = nothing, granularity = :cell, nbins = 10,
                             normalize = :none, by_image = false, attr_map = am, stats_enabled = true)
    c = r["comparisons"]
    pairs = Dict(Set([p["a"], p["b"]]) => p["pAdj"] for p in c["comparisonPairs"])
    @test length(pairs) == 2
    @test pairs[Set(["WT · a", "KO · a"])] ≈ 0.1
    @test pairs[Set(["WT · b", "KO · b"])] ≈ 0.7
    # no omnibus across populations; each population's two boxes get letters from their one pair —
    # neither pair is significant (0.1, 0.7), so both boxes of a population share a letter
    @test isnan(c["pValue"])
    @test c["lettersScope"] == "population"
    lt = Dict(zip(c["groups"], c["letters"]))
    @test !isempty(intersect(lt["WT · a"], lt["KO · a"])) && !isempty(intersect(lt["WT · b"], lt["KO · b"]))
    @test occursin("within each population", c["methodNote"])

    # a group_by level (an HMM state) splits the same way: one population, two states, WT vs KO per state
    st = DataFrame("value_name" => fill("A", 12), "pop" => fill("/p", 12),
                   "uID" => repeat(["w1", "w2", "w3", "k1", "k2", "k3"], 2),
                   "m" => [1.0, 2.0, 3.0, 10.0, 11.0, 12.0, 5.0, 7.0, 9.0, 4.0, 6.0, 8.0],
                   "s" => vcat(fill(1, 6), fill(2, 6)))
    rs = Cecelia._summary_agg(st, "boxplot"; measure = "m", granularity = :cell, nbins = 10,
                              normalize = :none, by_image = true, stat_unit = :image, group_by = "s",
                              attr_map = am, stats_enabled = true)
    cs = rs["comparisons"]
    @test length(cs["comparisonPairs"]) == 2
    @test sort([p["pAdj"] for p in cs["comparisonPairs"]]) ≈ [0.1, 0.7]
    @test occursin("within each population and level", cs["methodNote"])

    # pooled populations never carry the attribute (the series are the groupBy levels alone), so the
    # levels are compared with one test, as before — not split into one-series families that test nothing
    rc = Cecelia._summary_agg(st, "boxplot"; measure = "m", granularity = :cell, nbins = 10,
                              normalize = :none, by_image = true, stat_unit = :image, group_by = "s",
                              attr_map = am, collapse_series = true, stats_enabled = true)
    @test haskey(rc, "comparisons") && rc["comparisons"]["groups"] == ["1", "2"]

    # an attribute sent with summarised (by_image=false) cell values never reaches the series either:
    # each population is one box, so the populations are compared, not dropped
    cells = DataFrame("value_name" => fill("A", 8), "pop" => repeat(["/a", "/b"], inner = 4),
                      "uID" => repeat(["w1", "k1"], 4), "m" => [1.0, 2.0, 3.0, 4.0, 10.0, 11.0, 12.0, 13.0])
    rb = Cecelia._summary_agg(cells, "boxplot"; measure = "m", granularity = :cell, nbins = 10,
                              normalize = :none, by_image = false, attr_map = am, stats_enabled = true)
    @test haskey(rb, "comparisons") && length(rb["comparisons"]["groups"]) == 2

    # without an attribute the populations ARE the comparison: one test across them, as before
    rp = Cecelia._summary_agg(df, "boxplot"; measure = nothing, granularity = :cell, nbins = 10,
                              normalize = :none, by_image = false, stats_enabled = true)
    @test !isnan(rp["comparisons"]["pValue"])

    # cells as replicates in every population: ONE note, not one per population (each population's
    # copy carries its own cell counts, so they are not equal and `unique` kept them all)
    nc = 40
    pc = DataFrame("value_name" => fill("A", 2nc), "pop" => vcat(fill("/a", nc + 8), fill("/b", nc - 8)),
                   "uID" => repeat(["w1", "w2", "k1", "k2"], nc ÷ 2), "m" => Float64.(1:2nc))
    am2 = Dict(u => startswith(u, "w") ? "WT" : "KO" for u in ("w1", "w2", "k1", "k2"))
    rr = Cecelia._summary_agg(pc, "boxplot"; measure = "m", granularity = :cell, nbins = 10,
                              normalize = :none, by_image = true, stat_unit = :cell, attr_map = am2,
                              stats_enabled = true)
    @test length(rr["comparisons"]["groups"]) == 4
    @test [f["code"] for f in rr["comparisons"]["findings"]] == ["stats.cells_as_replicates"]
    # the replicate floor keeps the population that binds hardest (highest minP)
    fl(p) = Dict{String,Any}("code" => "stats.few_replicates", "short" => "p=$p",
                             "detail" => Dict{String,Any}("minP" => p))
    @test [f["short"] for f in Cecelia._merge_part_findings([fl(0.1), fl(0.4), fl(0.2)])] == ["p=0.4"]
end

@testset "grouped by image attribute — compact letters within each population" begin
    # Two populations × three attribute groups, five images each, one value per image. By design:
    #   /a: G1 = 1..5, G2 = 1.5..5.5 (interleaved, not different), G3 = 100..104 (above both)
    #   /b: G1 = 100..104 (above both), G2 = 1..5, G3 = 1.5..5.5
    # Fully separated 5 vs 5 is an exact Mann-Whitney p = 2/C(10,5) ≈ 0.0079, ×3 pairs ≈ 0.024 < 0.05;
    # the interleaved pair is far from significant. A compact letter display gives two groups a common
    # letter iff they are NOT significantly different — so within /a, G1 and G2 share a letter and G3
    # shares none; within /b, G2 and G3 share and G1 shares none.
    vals = Dict(("/a", "G1") => 1.0:5.0, ("/a", "G2") => 1.5:5.5, ("/a", "G3") => 100.0:104.0,
                ("/b", "G1") => 100.0:104.0, ("/b", "G2") => 1.0:5.0, ("/b", "G3") => 1.5:5.5)
    uids = ["$(g)_$(k)" for g in ("G1", "G2", "G3") for k in 1:5]
    am = Dict(u => first(split(u, "_")) for u in uids)
    rows = [(p, u, vals[(p, am[u])][parse(Int, last(split(u, "_")))]) for p in ("/a", "/b") for u in uids]
    df = DataFrame("value_name" => fill("A", length(rows)), "pop" => getindex.(rows, 1),
                   "uID" => getindex.(rows, 2), "m" => getindex.(rows, 3), "label" => 1:length(rows))
    r = Cecelia._summary_agg(df, "boxplot"; measure = "m", granularity = :cell, nbins = 10,
                             normalize = :none, by_image = true, stat_unit = :image,
                             attr_map = am, stats_enabled = true)
    c = r["comparisons"]
    @test length(c["letters"]) == length(c["groups"]) == 6
    @test all(!isempty, c["letters"])
    @test c["lettersScope"] == "population"
    lt = Dict(zip(c["groups"], c["letters"]))
    share(x, y) = !isempty(intersect(lt[x], lt[y]))
    @test share("G1 · a", "G2 · a") && !share("G1 · a", "G3 · a") && !share("G2 · a", "G3 · a")
    @test share("G2 · b", "G3 · b") && !share("G1 · b", "G2 · b") && !share("G1 · b", "G3 · b")
    # the letters follow the pairs the result itself reports: within a population, a pair shares a
    # letter exactly when it is not significant
    for p in c["comparisonPairs"]
        @test share(p["a"], p["b"]) == (p["pAdj"] > 0.05)
    end
    # every pair stays within one population — the letters never claim a cross-population comparison
    @test all(p -> last(split(p["a"], " · ")) == last(split(p["b"], " · ")), c["comparisonPairs"])

    # one population: the plain test, no scope — letters compare every box with every other
    r1 = Cecelia._summary_agg(df[df.pop .== "/a", :], "boxplot"; measure = "m", granularity = :cell,
                              nbins = 10, normalize = :none, by_image = true, stat_unit = :image,
                              attr_map = am, stats_enabled = true)
    @test !haskey(r1["comparisons"], "lettersScope") && all(!isempty, r1["comparisons"]["letters"])
end
