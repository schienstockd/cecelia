# ── Proximity profile from a region edge — signed bands, wave statistics, the task on a movie ──
# Expected values come from the definitions (band edges, share-weighted midpoints, half-maximum run,
# 10% cumulative share), worked by hand in the comments — never from the code under test.

@testset "proximity edge source — params + validation" begin
    p = Cecelia.parse_proximity_profile_params(Dict{String,Any}())
    @test p.distanceSource == "structure" && p.edgeName == "" && p.maxInside == 0.0 && p.maxOutside == 0.0
    edge = Dict{String,Any}("distanceSource" => "regionEdge", "edgeName" => "follicle", "pops" => ["B/T"])
    # no structure needed for an edge run: the param is ruled out by its showIf
    @test begin validate_params(ProximityProfile(), edge); true end
    # an edge run without the edge is refused, by name
    @test_throws ParamValidationError validate_params(ProximityProfile(), delete!(copy(edge), "edgeName"))
    @test_throws ParamValidationError validate_params(ProximityProfile(), merge(edge, Dict{String,Any}("maxInside" => -5)))
    # the structure source still requires its structure (a request without distanceSource = structure)
    @test_throws ParamValidationError validate_params(ProximityProfile(), Dict{String,Any}("pops" => ["B/T"]))
end

@testset "proximity edge bands + signed band index" begin
    b = Cecelia.proximity_edge_bands(15, 2)
    @test [x.label for x in b] == ["<−30 µm", "−30 to −15 µm", "−15 to 0 µm", "0 to 15 µm", "15 to 30 µm", ">30 µm"]
    @test [x.side for x in b] == ["inside", "inside", "inside", "outside", "outside", "outside"]
    @test isinf(b[1].lo) && b[1].hi == -30.0 && b[3].lo == -15.0 && b[3].hi == 0.0 && b[4].lo == 0.0 && isinf(b[6].hi)
    @test b[2].lo == -30.0 && b[2].hi == -15.0 && b[5].hi == 30.0 && b[6].lo == 30.0
    idx(s) = Cecelia.proximity_edge_band_index(s, 15.0, 2)
    @test idx(-0.0) == 3 && idx(0.0) == 4        # an edge cell stays on its own side
    @test idx(-15.0) == 3 && idx(-15.01) == 2 && idx(-30.0) == 2 && idx(-31.0) == 1 && idx(-1e6) == 1
    @test idx(15.0) == 4 && idx(16.0) == 5 && idx(30.0) == 5 && idx(31.0) == 6
    @test idx(NaN) == 0

    # each side capped: 40 µm inside = 3 bands, the last clipped; 20 µm outside = 2 bands; no open bands
    c = Cecelia.proximity_edge_bands(15, 2; max_inside = 40, max_outside = 20)
    @test [x.label for x in c] == ["−40 to −30 µm", "−30 to −15 µm", "−15 to 0 µm", "0 to 15 µm", "15 to 20 µm"]
    cdx(s) = Cecelia.proximity_edge_band_index(s, 15.0, 2; max_inside = 40, max_outside = 20)
    @test cdx(-40.0) == 1 && cdx(-31.0) == 1 && cdx(-41.0) == 0      # beyond the maximum: left out
    @test cdx(-1.0) == 3 && cdx(1.0) == 4 && cdx(20.0) == 5 && cdx(20.5) == 0
    # one side capped, the other open
    m = Cecelia.proximity_edge_bands(10, 1; max_inside = 10)
    @test [x.label for x in m] == ["−10 to 0 µm", "0 to 10 µm", ">10 µm"]
    @test Cecelia.proximity_edge_band_index(-5.0, 10.0, 1; max_inside = 10) == 1
    @test Cecelia.proximity_edge_band_index(25.0, 10.0, 1; max_inside = 10) == 3

    # sub-µm widths and caps: a cap below 1 µm still caps (no open band), and a 1 µm edge reads "1"
    @test [x.label for x in Cecelia.proximity_edge_bands(1, 1)] == ["<−1 µm", "−1 to 0 µm", "0 to 1 µm", ">1 µm"]
    s = Cecelia.proximity_edge_bands(0.25, 5; max_inside = 0.5, max_outside = 0.4)
    @test length(s) == 4 && all(x -> isfinite(x.lo) && isfinite(x.hi), s)
    @test s[1].lo == -0.5 && s[end].lo == 0.25 && s[end].hi == 0.4            # last outside band clipped at 0.4
    # a sub-µm inside cap that is not a multiple of the width clips the deepest band: −0.4…−0.25
    s4 = Cecelia.proximity_edge_bands(0.25, 5; max_inside = 0.4)
    @test s4[1].lo == -0.4 && s4[1].hi == -0.25
    # a label says its band's own edges, every decimal of them
    @test [x.label for x in s4[1:3]] == ["−0.4 to −0.25 µm", "−0.25 to 0 µm", "0 to 0.25 µm"]
    @test [x.label for x in Cecelia.proximity_edge_bands(5, 1; max_inside = 7.25, max_outside = 2.25)] ==
          ["−7.25 to −5 µm", "−5 to 0 µm", "0 to 2.25 µm"]
    # sub-µm labels: a positive edge reads unsigned, a negative one with U+2212 — never "−-0.5"
    @test [x.label for x in Cecelia.proximity_edge_bands(0.5, 1)] == ["<−0.5 µm", "−0.5 to 0 µm", "0 to 0.5 µm", ">0.5 µm"]
    # sub-µm cap inside (0.5 µm, width 0.25): bands −0.5…−0.25, −0.25…0, 0…0.25, 0.25…0.5, >0.5 — no open
    # inside band, so the inside cells take positions 1–2 and the outside ones start at 3
    sdx(x) = Cecelia.proximity_edge_band_index(x, 0.25, 2; max_inside = 0.5)
    @test sdx(-0.4) == 1 && sdx(-0.1) == 2 && sdx(0.1) == 3 && sdx(0.3) == 4 && sdx(0.6) == 5 && sdx(-0.6) == 0
    # a cell exactly at a side's maximum is in that side's last (clipped) band, even when the maximum over
    # the width sits a rounding step above a whole number (0.1 + 0.2 = 0.30000000000000004 over 0.1):
    # bands <−0.1, −0.1…0, 0…0.1, 0.1…0.2, 0.2…0.3 → the 5th
    cap = 0.1 + 0.2
    @test length(Cecelia.proximity_edge_bands(0.1, 1; max_outside = cap)) == 5
    @test Cecelia.proximity_edge_band_index(cap, 0.1, 1; max_outside = cap) == 5

    # an edge band record says its side; an open inside band has no lo (JSON has no -Inf)
    recs = Cecelia.proximity_records(["A"], Dict("A" => Dict(("B", 1) => 1)), Dict(("B", 1) => 1), b)
    @test recs[1]["lo"] === nothing && recs[1]["side"] == "inside" && recs[4]["side"] == "outside"
    # a structure run's records are unchanged: no side key
    @test !haskey(only(Cecelia.proximity_records(["A"], Dict("A" => Dict(("B", 1) => 1)), Dict(("B", 1) => 1),
                                                 Cecelia.proximity_bands(10, 0))), "side")
end

@testset "proximity wave statistics — worked by hand" begin
    # closed bands −30…−15, −15…0, 0…15, 15…30 (midpoints −22.5, −7.5, 7.5, 22.5) + two open bands
    bands = [(nothing, -30.0, "<−30"), (-30.0, -15.0, "a"), (-15.0, 0.0, "b"), (0.0, 15.0, "c"),
             (15.0, 30.0, "d"), (30.0, nothing, ">30")]
    rec(pop, i, f; n = 1) = Dict{String,Any}("pop" => pop, "band" => bands[i][3], "lo" => bands[i][1],
                                             "hi" => bands[i][2], "fraction" => f, "n" => n)
    # A: shares 0.2, 0.6, 0.2, 0 — and a big share in an open band, which must not count
    # B: shares 0, 0.1, 0.5, 0.4 (the first band has no reference cells: nothing → 0)
    recs = vcat([rec("A", i, f) for (i, f) in zip(1:6, [0.9, 0.2, 0.6, 0.2, 0.0, 0.9])],
                [rec("B", i, f) for (i, f) in zip(1:6, [0.0, nothing, 0.1, 0.5, 0.4, 0.0])],
                [rec("C", i, f; n = 0) for (i, f) in zip(1:6, [0.0, 0.0, 0.0, 0.0, 0.0, nothing])])
    w = Dict(x["pop"] => x for x in Cecelia.proximity_wave_stats(["B", "A", "C"], recs))
    # A: peak −15…0; centroid (−22.5·0.2 − 7.5·0.6 + 7.5·0.2) / 1 = −7.5; half max 0.3 → only the peak
    # band → FWHM 15; onset: the first band already holds 0.2 ≥ 0.1 → −30 + (0.1 / 0.2)·15 = −22.5
    @test w["A"]["peakBand"] == "b" && w["A"]["peakLo"] == -15.0 && w["A"]["peakHi"] == 0.0
    @test w["A"]["centroid"] ≈ -7.5 && w["A"]["fwhm"] ≈ 15.0 && w["A"]["onset"] ≈ -22.5 && w["A"]["peakShare"] ≈ 0.6
    # B: peak 0…15; centroid (−7.5·0.1 + 7.5·0.5 + 22.5·0.4) / 1 = 12; half max 0.25 → bands c, d → 0…30 = 30;
    # onset: 0 after band a, exactly 0.1 at the end of band b → −15 + (0.1 / 0.1)·15 = 0
    @test w["B"]["peakBand"] == "c" && w["B"]["centroid"] ≈ 12.0 && w["B"]["fwhm"] ≈ 30.0 && w["B"]["onset"] ≈ 0.0
    # order by centroid, whatever order the populations were given in
    @test w["A"]["rank"] == 1 && w["B"]["rank"] == 2
    # no share anywhere → no statistics, no rank — never zeros
    @test all(w["C"][k] === nothing for k in ("peakBand", "centroid", "fwhm", "onset", "rank")) && w["C"]["nCells"] == 0
    # FWHM counts a neighbour at exactly half the peak: 0.25 | 0.5 | 0.25 over a, b, c → −30…15 = 45
    half = only(Cecelia.proximity_wave_stats(["H"], [rec("H", 2, 0.25), rec("H", 3, 0.5), rec("H", 4, 0.25)]))
    @test half["fwhm"] ≈ 45.0
    # onset with a share BEFORE its band: 0.05 | 0.1 | 0.85 over a, b, c (total 1) → 0.05 after band a, 0.15
    # after b, so the 10% falls in b: −15 + ((0.1 − 0.05) / 0.1)·15 = −7.5
    ons = only(Cecelia.proximity_wave_stats(["O"], [rec("O", 2, 0.05), rec("O", 3, 0.1), rec("O", 4, 0.85)]))
    @test ons["onset"] ≈ -7.5
    # an open band written as ±Inf (not nothing) is still open: its share never counts
    inf = Dict{String,Any}("pop" => "I", "band" => "<−30", "lo" => -Inf, "hi" => -30.0, "fraction" => 0.9, "n" => 1)
    @test only(Cecelia.proximity_wave_stats(["I"], [inf, rec("I", 3, 0.1)]))["peakBand"] == "b"
    # a tie goes to the innermost band
    tie = Cecelia.proximity_wave_stats(["T"], [rec("T", 2, 0.5), rec("T", 3, 0.5)])
    @test only(tie)["peakBand"] == "a" && only(tie)["fwhm"] ≈ 30.0 && only(tie)["centroid"] ≈ -15.0
end

@testset "proximity band area + density — worked by hand" begin
    # a 2D region shape on a 10 µm grid, 4 × 4 cells, image 35 µm wide in x (the last column is half in
    # it) and 40 µm in y. Signed distances by column: −15, −5, +5, +15 (inside left, outside right).
    sgn = Float32[-15 -5 5 15; -15 -5 5 15; -15 -5 5 15; -15 -5 5 15]
    shape(signed; from_image = true, t = [-1]) =
        (; t, step = 10.0, axes = ["y", "x"], extent = [40.0, 35.0], extent_from_image = from_image,
           inside = reshape(signed .< 0, 1, size(signed)...), signed = reshape(signed, 1, size(signed)...),
           piece = ones(Int32, 1, size(signed)...))
    bands = Cecelia.proximity_edge_bands(10.0, 1; max_inside = 20.0, max_outside = 20.0)   # −20…−10 … 10…20
    band_of(s) = Cecelia.proximity_edge_band_index(s, 10.0, 1; max_inside = 20.0, max_outside = 20.0)
    areas, problem = Cecelia.proximity_band_areas(shape(sgn), nothing, length(bands), band_of)
    # every band is one column of 4 cells (100 µm² each); the last column is clipped to half
    @test problem === nothing && areas ≈ [400.0, 400.0, 400.0, 200.0]
    # a tissue outline on a 20 µm grid covering only the top half (y < 20 µm): half of every band
    tis = (; t = [-1], step = 20.0, axes = ["y", "x"], extent = [40.0, 35.0], extent_from_image = true,
           inside = reshape(Bool[1 1; 0 0], 1, 2, 2), signed = zeros(Float32, 1, 2, 2), piece = ones(Int32, 1, 2, 2))
    areas_t, _ = Cecelia.proximity_band_areas(shape(sgn), tis, length(bands), band_of)
    @test areas_t ≈ [200.0, 200.0, 200.0, 100.0]
    # an outline covering only the top left (y < 20, x < 20 µm): two rows of the two inside columns
    # (2 × 100 µm² each), and no area in the outside bands, which lie at x ≥ 20
    corner = (; tis..., inside = reshape(Bool[1 0; 0 0], 1, 2, 2))
    @test first(Cecelia.proximity_band_areas(shape(sgn), corner, length(bands), band_of)) ≈ [200.0, 200.0, 0.0, 0.0]
    # cells beyond a side's maximum (the last column, +15 past a maximum of 10) are in no band's area
    cap10(x) = Cecelia.proximity_edge_band_index(x, 10.0, 1; max_inside = 20.0, max_outside = 10.0)
    @test first(Cecelia.proximity_band_areas(shape(sgn), nothing, 3, cap10)) ≈ [400.0, 400.0, 400.0]
    # a movie of 2 frames: area summed over frames; a still tissue outline stands for both
    two = (; shape(sgn)..., t = [0, 1], inside = repeat(shape(sgn).inside, 2), signed = repeat(shape(sgn).signed, 2))
    @test first(Cecelia.proximity_band_areas(two, tis, length(bands), band_of)) ≈ 2 .* areas_t
    # the padding of a drift-corrected frame is no area: frame 0's image is x 10–35, y 0–40, frame 1's x 0–15,
    # y 0–20 µm, so per column 0 + 200, 400 + 100, 400 + 0, 200 + 0
    box = permutedims(cat([0.0 40.0; 10.0 35.0], [0.0 20.0; 0.0 15.0]; dims = 3), (3, 1, 2))
    @test first(Cecelia.proximity_band_areas((; two..., box), nothing, length(bands), band_of)) ≈ [200.0, 500.0, 400.0, 200.0]
    # no area to report: a guessed extent, a tissue outline on other axes, one missing a frame
    @test last(Cecelia.proximity_band_areas(shape(sgn; from_image = false), nothing, 4, band_of)) == "extent"
    @test last(Cecelia.proximity_band_areas(shape(sgn), (; tis..., axes = ["z", "y", "x"]), 4, band_of)) == "axes"
    @test last(Cecelia.proximity_band_areas(two, (; tis..., t = [0]), 4, band_of)) == "frames"

    # density: cells per mm²; a band with no area has none
    recs = [Dict{String,Any}("pop" => "A", "n" => n) for n in (4, 2, 0, 1)]
    Cecelia.proximity_add_density!(recs, [400.0, 400.0, 0.0, 200.0], 2)
    @test [r["area"] for r in recs] == [400.0, 400.0, 0.0, 200.0]
    @test recs[1]["density"] ≈ 4 / 400 * 1e6 && recs[3]["density"] === nothing && recs[4]["density"] ≈ 5000.0
end

@testset "proximity waves read density when the run measured band areas" begin
    # two closed bands: the share peaks in a (a dense core: everything else reads depleted there) but
    # the density, over a band of a quarter the area, peaks in b
    rec(b, lo, hi, f, n, area) = Dict{String,Any}("pop" => "P", "band" => b, "lo" => lo, "hi" => hi,
                                                  "fraction" => f, "n" => n, "area" => area,
                                                  "density" => area > 0 ? n / area * 1e6 : nothing)
    recs = [rec("a", -10.0, 0.0, 0.6, 6, 400.0), rec("b", 0.0, 10.0, 0.3, 3, 100.0)]
    w = only(Cecelia.proximity_wave_stats(["P"], recs; value = "density"))
    @test w["waveValue"] == "density" && w["peakBand"] == "b"
    @test w["peakShare"] ≈ 0.3 && w["peakDensity"] ≈ 30000.0
    # share by default, areas or not (density over the whole image would count empty slide as area)
    w0 = only(Cecelia.proximity_wave_stats(["P"], recs))
    @test w0["waveValue"] == "share" && w0["peakBand"] == "a" && w0["peakShare"] ≈ 0.6 && w0["peakDensity"] === nothing
    @test_throws ArgumentError Cecelia.proximity_wave_stats(["P"], recs; value = "count")
end

# End to end on a real tracked movie (every row a cell-frame). The edge columns are WRITTEN BY THE TEST,
# so each population's distance is known by construction: dim cells sit 16–25 µm inside, middle cells
# 2–11 µm outside, bright cells 17–26 µm outside. The wave order must come out dim < middle < bright, and
# every cell-frame of a population must be counted once (pooled over frames).
@testset "proximityProfile from a region edge on a movie — order known by construction" begin
    fx = fixture_for(:cells, :movie, :calibrated)
    if fx === nothing
        @test_skip "proximity edge source end to end (calibrated movie fixture missing)"
    else
        img = Cecelia._load_image(fx.dir)
        path = img_label_props_path(img, "B")
        full = label_props(img; value_name = "B") |> select_cols(["mean_intensity_0"]) |> as_df
        @test length(unique(full.label)) == nrow(full)          # one label per cell-frame
        v = sort(full.mean_intensity_0); t1 = v[cld(nrow(full), 3)]; t2 = v[cld(2 * nrow(full), 3)]
        m = PopulationTree(pop_type = "flow", value_name = "B")
        band(lo, hi) = RectangleGate("mean_intensity_0", "mean_intensity_1", lo, hi, -1e12, 1e12)
        add_pop!(m, "dim"; gate = band(-1e12, t1 - 1e-9)); add_pop!(m, "mid"; gate = band(t1, t2 - 1e-9))
        add_pop!(m, "bright"; gate = band(t2, 1e12))
        add_pop!(m, "one"; gate = band(-1e12, v[1]))                     # the dimmest cell-frame alone
        save_pop_tree!(m, img)
        jit(l) = (l % 10)                                       # 0–9 µm, deterministic
        signed = [x < t1 ? -(16.0 + jit(l)) : x < t2 ? 2.0 + jit(l) : 17.0 + jit(l)
                  for (l, x) in zip(full.label, full.mean_intensity_0)]
        label_props(path) |> lp -> add_obs(lp, DataFrame(:label => full.label,
                Symbol("flow.cell.edge_dist#line") => abs.(signed),
                Symbol("flow.cell.inside#line") => Float64.(signed .< 0),
                Symbol("flow.cell.edge_dist#tissue") => abs.(signed))) |> save!

        # the lookup: signed by `inside`; a tissue run (no inside column) reads every cell as inside
        lk = Cecelia.proximity_edge_lookup(img, "B", "line")
        @test all(lk[l] == s for (l, s) in zip(full.label, signed))
        @test all(<(0), values(Cecelia.proximity_edge_lookup(img, "B", "tissue")))
        @test Cecelia.proximity_edge_lookup(img, "B", "nope") === nothing

        params = Dict{String,Any}("distanceSource" => "regionEdge", "edgeName" => "line",
                                  "pops" => ["B/bright", "B/dim", "B/mid"], "bandWidth" => 15.0, "nBands" => 2,
                                  "proximitySuffix" => "waves")
        res = Cecelia._run_task(ProximityProfile(), img, params; on_log = _ -> nothing)
        @test res !== nothing
        run = only(Cecelia._collect_proximity_stats(img))
        @test run.distanceSource == "regionEdge" && run.edgeName == "line"
        @test run.bands == ["<−30 µm", "−30 to −15 µm", "−15 to 0 µm", "0 to 15 µm", "15 to 30 µm", ">30 µm"]
        n_of(pop, b) = Int(only(r for r in run.records if r[:pop] == "B/$(pop)" && r[:band] == b)[:n])
        size_of(pop) = nrow(pop_df_multi([img], [img.uid], ["B/$(pop)"]; granularity = :cell))
        # a population of one cell is placed, not skipped as empty
        if count(==(v[1]), v) == 1
            one = Cecelia.proximity_edge_placer(img, Cecelia.parse_proximity_profile_params(params))("B/one")
            @test size_of("one") == 1 && only(values(one)) == 2                # 16–25 µm inside → −30…−15
        end
        # every cell-frame counted once, all in the band its distance was built for
        @test n_of("dim", "−30 to −15 µm") == size_of("dim") > 0
        @test n_of("mid", "0 to 15 µm") == size_of("mid") > 0
        @test n_of("bright", "15 to 30 µm") == size_of("bright") > 0
        # the reference is every cell of B (no structure to leave out): the bands hold every row
        @test sum(Int(r[:nBand]) for r in run.records if r[:pop] == "B/dim") == nrow(full)
        r1 = first(r for r in run.records)
        @test r1[:image] == img.uid && r1[:region] == "line" && r1[:side] == "inside"
        w = Dict(String(x[:pop]) => x for x in run.waves)
        @test [w["B/$(p)"][:rank] for p in ("dim", "mid", "bright")] == [1, 2, 3]
        @test w["B/dim"][:peakBand] == "−30 to −15 µm" && w["B/bright"][:peakBand] == "15 to 30 µm"
        @test w["B/dim"][:centroid] < 0 < w["B/mid"][:centroid] < w["B/bright"][:centroid]
        qc = Cecelia.read_qc(img, "spatialAnalysis.proximityProfile", "waves")
        @test qc["metrics"]["nPlaced"] == qc["metrics"]["nCounted"] == nrow(full)
        # these columns were written by hand, so the edge run saved no shape: no band area, share only
        @test "proximity.band_area_noShape" in [f["code"] for f in qc["findings"]]
        @test run.densityUnit === nothing && !haskey(r1, :density) && w["B/dim"][:waveValue] == "share"

        # the heatmap/wave response: signed axis, band positions, shares
        mx = Cecelia._proximity_matrix([img]; suffix = "waves")
        @test mx["signed"] == true && mx["bandLo"][2] == -30.0 && mx["bandHi"][3] == 0.0 && mx["bandLo"][1] === nothing
        @test only(c for c in mx["cells"] if c["y"] == "B/dim" && c["x"] == "−30 to −15 µm")["share"] > 0.5
        # the order plot: one row per population, rank as a per-image metric
        df, sfx, _ = image_metric_frame([img], [img.uid], "proximityWaves"; suffix = "waves")
        @test sfx == "waves" && sort(df.pop) == ["B/bright", "B/dim", "B/mid"]
        @test only(df[df.pop .== "B/mid", :rank]) == 2.0
        # waves read off density and off share are not pooled as one quantity: the order plot's signature
        # says which (the records' does not, so share plots keep every image)
        sig_share = Cecelia._proximity_wave_signature(img, "waves")
        @test sig_share[end-1:end] == ("share", nothing)
        sp = img_proximity_path(img, "waves")
        d = JSON3.read(read(sp, String), Dict{String,Any})
        d["densityUnit"] = "cells/mm²"; foreach(w -> (w["waveValue"] = "density"), d["waves"])
        write(sp, JSON3.write(d))
        @test Cecelia._proximity_wave_signature(img, "waves")[end-1:end] == ("density", "cells/mm²")
        @test Cecelia._proximity_signature(img, "waves") == sig_share[1:end-2]

        # an edge this segmentation has no run for: nothing placed → the QC says so
        Cecelia._run_task(ProximityProfile(), img, merge(params, Dict{String,Any}("edgeName" => "nope",
                          "proximitySuffix" => "none")); on_log = _ -> nothing)
        codes = [f["code"] for f in Cecelia.read_qc(img, "spatialAnalysis.proximityProfile", "none")["findings"]]
        @test "proximity.no_edge_distance" in codes && !("proximity.no_structure" in codes)
        rm(fx.project; recursive = true)
    end
end

@testset "proximity — a sidecar from before the distance source reads unchanged" begin
    td = mktempdir()
    try
        img = CciaImage(; uid = "old1", dir = td)
        mkpath(img_proximity_dir(img))
        recs = [Dict("pop" => "T", "band" => "0–15 µm", "lo" => 0.0, "hi" => 15.0, "n" => 10,
                     "nBand" => 40, "fraction" => 0.25, "log2Enrichment" => 1.0)]
        write(img_proximity_path(img, "gc"), JSON3.write(Dict("structurePops" => ["B/gc"], "pops" => ["T"],
              "bands" => ["0–15 µm", ">15 µm"], "bandWidth" => 15.0, "records" => recs)))
        run = only(Cecelia._collect_proximity_stats(img))
        @test run.distanceSource == "structure" && run.edgeName == "" && isempty(run.waves)
        @test run.structurePops == ["B/gc"] && length(run.records) == 1
        mx = Cecelia._proximity_matrix([img]; suffix = "gc")
        @test mx["signed"] == false && only(mx["cells"])["value"] == 1.0 && only(mx["cells"])["share"] == 0.25
        # no wave statistics on an old run: the order plot has no rows, not zeros
        df, _, _ = image_metric_frame([img], ["old1"], "proximityWaves"; suffix = "gc")
        @test nrow(df) == 0
    finally
        rm(td; recursive = true, force = true)
    end
end

@testset "proximity per-image plots — hold a band or a population, compare the other" begin
    tds = [mktempdir() for _ in 1:4]
    try
        uids = ["a1", "a2", "b1", "b2"]
        imgs = [CciaImage(; uid = u, dir = d) for (u, d) in zip(uids, tds)]
        bands = ["−30 to −15 µm", "−15 to 0 µm", "0 to 15 µm"]
        # T sits inside in group A, B outside everywhere; enrichment = 10·image + band index (+100 for B)
        val(i, pop, b) = 10.0 * i + b + (pop == "B" ? 100.0 : 0.0)
        for (i, img) in enumerate(imgs)
            mkpath(img_proximity_dir(img))
            recs = [Dict("pop" => p, "band" => bands[b], "n" => 5, "fraction" => 0.1,
                         "log2Enrichment" => val(i, p, b)) for p in ("T", "B") for b in 1:3]
            waves = [Dict("pop" => "T", "peakLo" => -30.0, "peakHi" => -15.0, "centroid" => -20.0, "rank" => 1),
                     Dict("pop" => "B", "peakLo" => 0.0, "peakHi" => nothing, "centroid" => 5.0, "rank" => 2)]
            write(img_proximity_path(img, "e"), JSON3.write(Dict("pops" => ["T", "B"], "bands" => bands,
                  "edgeName" => "gc", "records" => recs, "waves" => waves)))
        end
        attr = Dict("a1" => "A", "a2" => "A", "b1" => "B", "b2" => "B")
        vals(r, pop, grp) = sort(only(s for s in r["series"] if s["pop"] == pop && s["uID"] == grp)["points"])

        # a band held, every population on x, one series per (population, group); a dot per image
        r = image_metric_summary(imgs, uids, "proximityProfile", "points"; measure = "log2Enrichment",
                                 at = "−15 to 0 µm", attr_map = attr)
        @test r["compare"] == "pops" && r["at"] == "−15 to 0 µm" && r["atOptions"] == bands
        @test r["pops"] == ["T", "B"] && length(r["series"]) == 4
        @test vals(r, "T", "A") ≈ [12.0, 22.0] && vals(r, "B", "B") ≈ [132.0, 142.0]
        # a population held, its bands on x in AXIS order (inside → outside), not sorted as text
        rb = image_metric_summary(imgs, uids, "proximityProfile", "points"; measure = "log2Enrichment",
                                  compare = "slices", at = "B", attr_map = attr)
        @test rb["compare"] == "slices" && rb["at"] == "B" && rb["atOptions"] == ["T", "B"]
        @test rb["pops"] == bands
        @test vals(rb, "0 to 15 µm", "A") ≈ [113.0, 123.0]
        # a stale held value (a band from another run) falls back to the first, never draws nothing
        rs = image_metric_summary(imgs, uids, "proximityProfile", "points"; measure = "log2Enrichment",
                                  compare = "slices", at = "−60 to −45 µm")
        @test rs["at"] == "T" && rs["pops"] == bands
        # the CSV export: one row per image at the held value
        raw = image_metric_summary(imgs, uids, "proximityProfile", "points"; measure = "log2Enrichment",
                                   at = bands[1], raw = true)
        @test length(raw["rows"]) == 8
        # RESULT-REVIEW result-3e825c82: each exported row says which band it is for, in both modes
        @test all(r -> r["slice"] == bands[1], raw["rows"])
        rawb = image_metric_summary(imgs, uids, "proximityProfile", "points"; measure = "log2Enrichment",
                                    compare = "slices", at = "T", raw = true)
        @test all(r -> r["pop"] == "T" && r["slice"] in bands, rawb["rows"])

        # the wave statistics: every population on x, no held dimension; peak = the peak band's middle
        w = image_metric_summary(imgs, uids, "proximityWaves", "points"; measure = "peak", attr_map = attr)
        @test w["pops"] == ["T", "B"] && !haskey(w, "atOptions")
        @test vals(w, "T", "A") ≈ [-22.5, -22.5]
        @test all(s -> isempty(s["points"]), filter(s -> s["pop"] == "B", w["series"]))   # open peak band: a gap, not 0
        wr = image_metric_summary(imgs, uids, "proximityWaves", "points"; measure = "rank")
        @test sort([s["pop"] for s in wr["series"]]) == ["B", "T"]
        # sources without a second dimension keep their frame: `slice` is empty
        df, _, _ = image_metric_frame(imgs, uids, "proximityWaves")
        @test all(isempty, df.slice) && nrow(df) == 8
    finally
        foreach(d -> rm(d; recursive = true, force = true), tds)
    end
end
