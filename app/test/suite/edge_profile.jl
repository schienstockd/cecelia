# ── Measure along the edge (app/src/plotting/edge_profile.jl): bands, track weighting, categorical shares ──
# Expected values are worked by hand from the band rule: band k holds |d| ∈ [k·w, (k+1)·w), inside negative.

using DataFrames: DataFrame

@testset "edge_band: symmetric bands from the edge" begin
    @test Cecelia.edge_band(0.0, 10) == 0 && Cecelia.edge_band(9.99, 10) == 0 && Cecelia.edge_band(15.0, 10) == 1
    @test Cecelia.edge_band(-0.0, 10) == -1          # an inside cell on the edge stays inside
    @test Cecelia.edge_band(-9.99, 10) == -1 && Cecelia.edge_band(-10.0, 10) == -2
    @test Cecelia.edge_band(NaN, 10) === nothing
end

@testset "edge_profile_numeric: cell vs track weighting" begin
    b = Cecelia.edge_profile_numeric([-15.0, -5.0, -2.0, 3.0, 12.0], [1.0, 2.0, 4.0, 10.0, 20.0], nothing; width = 10)
    @test [x["x"] for x in b] == [-15.0, -5.0, 5.0, 15.0]
    @test [x["mean"] for x in b] == [1.0, 3.0, 10.0, 20.0]
    @test b[2]["sd"] ≈ sqrt(2) && b[2]["n"] == 2 && isnan(b[1]["sd"])
    @test b[2]["lo"] == -10.0 && b[2]["hi"] == 0.0
    # a dweller: track a has two frames at 2, track b one at 8 — cells average 4, tracks 5
    d = [-5.0, -4.0, -3.0]; v = [2.0, 2.0, 8.0]; u = [:a, :a, :b]
    @test only(Cecelia.edge_profile_numeric(d, v, nothing; width = 10))["mean"] == 4.0
    t = only(Cecelia.edge_profile_numeric(d, v, u; width = 10))
    @test t["mean"] == 5.0 && t["n"] == 2 && t["nObs"] == 3 && t["sd"] ≈ sqrt(18)
    # max distance per side; NaN distance and NaN value are dropped
    m = Cecelia.edge_profile_numeric([-15.0, -5.0, NaN, 3.0, 12.0], [1.0, 2.0, 3.0, NaN, 20.0], nothing;
                                     width = 10, max_dist = 10)
    @test [x["x"] for x in m] == [-5.0]
end

@testset "edge_profile_numeric: a cap clips the outermost band" begin
    # width 10, max 15: band 1 holds only 10–15 µm, so it is drawn at 10–15 (centre 12.5), not 10–20
    r = Cecelia.edge_profile_numeric([-12.0, -3.0, 4.0, 11.0, 14.0, 18.0], [1.0, 1.0, 1.0, 2.0, 4.0, 9.0], nothing;
                                     width = 10, max_dist = 15)
    out = only(x for x in r if x["band"] == 1)
    @test (out["lo"], out["hi"], out["x"], out["mean"]) == (10.0, 15.0, 12.5, 3.0)   # 18 µm is past the cap
    inn = only(x for x in r if x["band"] == -2)
    @test (inn["lo"], inn["hi"], inn["x"]) == (-15.0, -10.0, -12.5)
    # width 10, max 10: a cell exactly at the cap belongs to the last band inside it, not a band past it
    e = Cecelia.edge_profile_numeric([5.0, 10.0, -10.0], [1.0, 3.0, 7.0], nothing; width = 10, max_dist = 10)
    @test sort([x["band"] for x in e]) == [-1, 0]
    @test only(x for x in e if x["band"] == 0)["mean"] == 2.0
    @test only(x for x in e if x["band"] == -1)["mean"] == 7.0 && all(abs(x["hi"]) <= 10 && abs(x["lo"]) <= 10 for x in e)
end

@testset "edge_profile_categorical: shares per band, track weighted" begin
    d = [-5.0, -4.0, -3.0, 5.0]; c = ["1", "1", "2", "2"]
    cell = Cecelia.edge_profile_categorical(d, c, nothing; width = 10, categories = ["1", "2"])
    @test cell[1]["fractions"] ≈ [2 / 3, 1 / 3] && cell[2]["fractions"] == [0.0, 1.0]
    trk = Cecelia.edge_profile_categorical(d, c, [:a, :a, :b, :c]; width = 10, categories = ["1", "2"])
    @test trk[1]["fractions"] == [0.5, 0.5] && trk[1]["n"] == 2 && trk[1]["nObs"] == 3
    # one track split across states counts by its own share
    mix = only(Cecelia.edge_profile_categorical([-1.0, -2.0, -3.0], ["1", "1", "2"], [:a, :a, :a];
                                                width = 10, categories = ["1", "2"]))
    @test mix["fractions"] ≈ [2 / 3, 1 / 3] && sum(mix["fractions"]) ≈ 1
    @test isempty(Cecelia.edge_profile_categorical(d, [nothing, nothing, nothing, nothing], nothing;
                                                   width = 10, categories = ["1", "2"]))
end

@testset "edge_profile_summary: a synthetic edge with a known step" begin
    dists = collect(-49.5:1.0:49.5)    # 100 cell-frames, none on a band boundary
    df = DataFrame(pop = fill("/T", 100), value_name = fill("B", 100), uID = repeat(["u1", "u2"], 50),
                   track_id = repeat(1:10, inner = 10), speed = [d < 0 ? 1.0 : 5.0 for d in dists],
                   state = [d < 0 ? 1 : 2 for d in dists])
    df[!, Cecelia.EDGE_SIGNED_COL] = dists
    r = Cecelia.edge_profile_summary(df; measure = "speed", width = 10, var_cols = Set(["speed"]))
    @test r["measureType"] == "numeric" && r["weighting"] == "track" && length(r["series"]) == 1
    bands = only(r["series"])["edgeBands"]
    @test [b["x"] for b in bands] == [-45.0, -35.0, -25.0, -15.0, -5.0, 5.0, 15.0, 25.0, 35.0, 45.0]
    @test all(b["mean"] == (b["x"] < 0 ? 1.0 : 5.0) for b in bands)
    # per image: one series per uID, each with the same step
    pi = Cecelia.edge_profile_summary(df; measure = "speed", width = 25, by_image = true, var_cols = Set(["speed"]))
    @test sort([s["uID"] for s in pi["series"]]) == ["u1", "u2"]
    @test all(b["mean"] == (b["x"] < 0 ? 1.0 : 5.0) for s in pi["series"] for b in s["edgeBands"])
    # by attribute: both images share one group, so they pool into one series
    ba = Cecelia.edge_profile_summary(df; measure = "speed", width = 25, by_image = true,
                                      attr_map = Dict("u1" => "WT", "u2" => "WT"), var_cols = Set(["speed"]))
    @test [s["uID"] for s in ba["series"]] == ["WT"]
    # categorical: state 1 inside, 2 outside
    c = Cecelia.edge_profile_summary(df; measure = "state", width = 25)
    @test c["measureType"] == "categorical" && c["categories"] == ["1", "2"]
    @test all(b["fractions"] == (b["x"] < 0 ? [1.0, 0.0] : [0.0, 1.0]) for b in only(c["series"])["edgeBands"])
    # a dweller: track 1 sits 9 frames at speed 10, track 2 one frame at 0 — tracks weigh equally
    dw = DataFrame(pop = fill("/T", 10), value_name = fill("B", 10), track_id = [fill(1, 9); 2],
                   speed = [fill(10.0, 9); 0.0])
    dw[!, Cecelia.EDGE_SIGNED_COL] = fill(3.0, 10)
    V = Set(["speed"])
    @test only(only(Cecelia.edge_profile_summary(dw; measure = "speed", width = 10, var_cols = V)["series"])["edgeBands"])["mean"] == 5.0
    cw = Cecelia.edge_profile_summary(dw; measure = "speed", width = 10, weighting = :cell, var_cols = V)
    @test only(only(cw["series"])["edgeBands"])["mean"] == 9.0 && cw["weighting"] == "cell"
    # static data has no track_id: track weighting falls back to cells, and says so
    st = Cecelia.edge_profile_summary(dw[:, [:pop, :value_name, :speed, Symbol(Cecelia.EDGE_SIGNED_COL)]];
                                      measure = "speed", width = 10, var_cols = V)
    @test st["weighting"] == "cell" && only(only(st["series"])["edgeBands"])["mean"] == 9.0
end

@testset "edge profile: bad params" begin
    df = DataFrame(pop = ["/T"], value_name = ["B"], speed = [1.0])
    df[!, Cecelia.EDGE_SIGNED_COL] = [1.0]
    @test_throws ArgumentError Cecelia.edge_profile_summary(df; measure = "speed", width = 0)
    @test_throws ArgumentError Cecelia.edge_profile_summary(df; measure = "speed", width = 10, max_dist = -5)
    @test_throws ArgumentError Cecelia.edge_profile_summary(df; measure = "speed", width = 10, weighting = :image)
    # the run lookup itself (namespace preference) is pinned in region_edge_axis.jl
    @test Cecelia.region_edge_columns(["flow.cell.edge_dist#gc", "live.cell.edge_dist#gc", "live.cell.inside#gc"],
                                      "gc"; prefer_ns = "live") == ("live.cell.edge_dist#gc", "live.cell.inside#gc")
end

@testset "edge profile on a real calibrated timecourse" begin
    fx = fixture_for(:cells, :movie, :calibrated)
    if fx === nothing
        @test_skip "edge profile end to end (calibrated fixture missing)"
    else
        img = Cecelia._load_image(fx.dir)
        res = Cecelia._run_task(RegionEdge(), img, Dict{String,Any}("regionPops" => ["B/"], "closeRadius" => 20.0);
                                on_log = _ -> nothing)
        @test res !== nothing
        r = edge_profile_data([img], [img.uid], "flow", [("B", "/")]; measure = "mean_intensity_0",
                              band_width = 5.0, scope = :summarised)
        @test r["suffix"] == "tissue" && r["suffixes"] == ["tissue"] && r["nSkipped"] == 0
        @test r["measureType"] == "numeric" && length(r["series"]) == 1
        bands = only(r["series"])["edgeBands"]
        @test !isempty(bands) && all(b["x"] < 0 for b in bands)     # the tissue: every cell is inside
        @test r["weighting"] == ("track_id" in col_names(label_props(img; value_name = "B"); data_type = :obs) ? "track" : "cell")
        # a run the image lacks: skipped, nothing drawn
        n = edge_profile_data([img], [img.uid], "flow", [("B", "/")]; edge = "nope", measure = "mean_intensity_0",
                              band_width = 5.0)
        @test n["nSkipped"] == 1 && isempty(n["series"])
        @test_throws ArgumentError edge_profile_data([img], [img.uid], "flow", [("B", "/")]; measure = "mean_intensity_0",
                                                     band_width = -1.0)
    end
end
