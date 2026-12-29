# The experiment design record (app/src/experiment_design.jl): stored on the set, every change in its
# history with a content hash, shape errors refused, and the grid placing images by their attributes.
# The grid's set is shaped like the intravital T cell set the plan works through: two panels imaged on
# different days, mouse names restarting each day, a movie per position, one file not yet named.

@testset "Experiment design — record and history" begin
    proj = create_project!(name = "xd-test-$(rand(1000:9999))")
    s    = add_set!(proj; name = "T cell types")
    @test experiment_design(s) === nothing                       # the no-design state
    @test experiment_design_version(s) == 0

    d = experiment_design_from(Dict("question" => "Do the two panels find the same T cell types?",
                                    "group" => ["Panel"], "unit" => ["Movie"], "parents" => ["Date", "Mouse"],
                                    "plannedParents" => 3))
    @test d.mode == Cecelia.DESIGN_DESIGNED && d.status == Cecelia.DESIGN_INFERRED   # defaults
    set_experiment_design!(proj, s.uid, d; change = "suggested")
    reloaded = init_object(proj.uid, s.uid)
    @test experiment_design(reloaded) == d                       # persisted, round-trips
    @test reloaded.meta["experiment_design"]["mode"] == "designed"   # enums stored by name
    @test reloaded.name == "T cell types"                        # one-field commit

    # an unchanged write records nothing; a change appends version 2 with a new hash
    set_experiment_design!(proj, s.uid, d)
    @test experiment_design_version(reloaded) == 1
    confirmed = experiment_design_from(merge(experiment_design_dict(d), Dict("status" => "confirmed")))
    set_experiment_design!(proj, s, confirmed; change = "confirmed")
    h = experiment_design_history(reloaded)
    @test [e["version"] for e in h] == [1, 2]
    @test h[2]["change"] == "confirmed" && h[2]["design"]["status"] == "confirmed"
    @test h[1]["hash"] == experiment_design_hash(d) != h[2]["hash"] == experiment_design_hash(confirmed)
    @test haskey(h[2]["by"], "profile") && h[2]["by"]["via"] == "app"

    # the hash covers meaning, not dict order
    @test experiment_design_hash(experiment_design_from(Dict("parents" => ["Date", "Mouse"], "unit" => "Movie",
            "group" => "Panel", "question" => d.question, "plannedParents" => "3"))) == experiment_design_hash(d)

    set_experiment_design!(proj, s.uid, nothing; change = "cleared")
    @test experiment_design(init_object(proj.uid, s.uid)) === nothing
    @test experiment_design_history(s)[end]["design"] === nothing
    @test experiment_design_version(s) == 3

    @test_throws ErrorException set_experiment_design!(proj, "nosuchset", d)
    rm(proj.root; recursive = true)
end

@testset "Experiment design — shape errors" begin
    @test_throws ErrorException experiment_design_from(Dict("group" => ["Panel"], "unit" => ["Panel"]))   # two roles
    @test_throws ErrorException experiment_design_from(Dict("parents" => ["Mouse", "Mouse"]))             # twice in one
    @test_throws ErrorException experiment_design_from(Dict("group" => [" "]))                            # blank name
    @test_throws ErrorException experiment_design_from(Dict("mode" => "confirmatory"))
    @test_throws ErrorException experiment_design_from(Dict("expect" => "up"))
    @test_throws ErrorException experiment_design_from(Dict("plannedUnits" => 0))
    @test experiment_design_from(Dict("plannedUnits" => "")).planned_units === nothing
    @test experiment_design_from(Dict("mode" => " Exploratory ")).mode == Cecelia.DESIGN_EXPLORATORY
    # four answers to "what do you expect": not sure is the default and differs from "no difference"
    @test experiment_design_from(Dict()).expect == Cecelia.EXPECT_UNSURE
    @test experiment_design_from(Dict("expect" => "same")).expect == Cecelia.EXPECT_SAME
    up = experiment_design_from(Dict("expect" => "higher", "expectIn" => " B "))
    @test up.expect == Cecelia.EXPECT_HIGHER && up.expect_in == "B"
    @test experiment_design_from(Dict("expect" => "same", "expectIn" => "B")).expect_in == ""   # only with a direction
end

@testset "Experiment design — grid" begin
    proj = create_project!(name = "xd-grid-$(rand(1000:9999))")
    s    = add_set!(proj; name = "T cell types")
    attr(p, day, m, mv) = Dict("Panel" => p, "Date" => day, "Mouse" => m, "Movie" => mv)
    add_image!(s; name = "M1-1", attr = attr("A", "25 Nov", "M1", "M1-1"))
    add_image!(s; name = "M1-2", attr = attr("A", "25 Nov", "M1", "M1-2"))
    add_image!(s; name = "M2-1", attr = attr("A", "25 Nov", "M2", "M2-1"))
    add_image!(s; name = "M1-1b", attr = attr("B", "1 Dec", "M1", "M1-1"))   # M1 again: another day, another mouse
    add_image!(s; name = "M2-1c", attr = Dict("Panel" => "B", "Date" => "1 Dec"))   # mouse not named yet
    d = experiment_design_from(Dict("group" => "Panel", "unit" => "Movie", "parents" => ["Date", "Mouse"],
                                    "plannedParents" => 3))

    g = experiment_design_grid(s, d)
    @test [(c["group"], c["parent"], length(c["units"])) for c in g["cells"]] ==
          [(["A"], ["25 Nov", "M1"], 2), (["A"], ["25 Nov", "M2"], 1), (["B"], ["1 Dec", "M1"], 1)]
    @test [(x["group"], x["nParents"], x["nUnits"], x["nImages"]) for x in g["groups"]] == [(["A"], 2, 3, 3), (["B"], 1, 1, 1)]
    @test [(u["name"], u["missing"]) for u in g["unassigned"]] == [("M2-1c", ["Mouse", "Movie"])]
    @test isempty(g["missingAttrs"]) && g["planned"]["parents"] == 3
    # each panel imaged on its own day: Date is confounded with Panel; Mouse (M1 in both) is not
    @test g["confounded"] == ["Date"]
    @test isempty(g["paired"])            # no date and no mouse holds both panels

    # values the dialog has not written yet place the image without touching it
    uid = s._images[end].uid
    g2 = experiment_design_grid(s, d; attrs = Dict(uid => Dict("Mouse" => "M2", "Movie" => "M2-1")))
    @test isempty(g2["unassigned"]) && g2["groups"][2]["nParents"] == 2
    @test !haskey(s._images[end].attr, "Mouse")

    # no unit attribute: each image is its own unit; two images of one movie count once with one
    rerun = add_image!(s; name = "M1-2_0002", attr = attr("A", "25 Nov", "M1", "M1-2"))
    @test experiment_design_grid(s, d)["groups"][1]["nUnits"] == 3          # same movie, one unit
    by_image = experiment_design_from(Dict("group" => "Panel", "parents" => ["Date", "Mouse"]))
    @test experiment_design_grid(s, by_image)["groups"][1]["nUnits"] == 4

    # a design set up before any image carries its attributes: named, not refused
    early = experiment_design_from(Dict("group" => "Tissue", "parents" => "Donor"))
    ge = experiment_design_grid(s, early)
    @test ge["missingAttrs"] == ["Tissue", "Donor"] && length(ge["unassigned"]) == 6 && isempty(ge["cells"])

    # an attribute shared across groups is not confounded; one group alone has nothing to confound
    add_image!(s; name = "M3-1", attr = attr("B", "25 Nov", "M3", "M3-1"))
    @test isempty(experiment_design_grid(s, d)["confounded"])
    @test isempty(experiment_design_grid(s._images[1:3], d)["confounded"])
    rm(proj.root; recursive = true)
end

@testset "Experiment design — paired and blocked levels" begin
    # every mouse carries both conditions → paired on Mouse; every day images both, but each mouse one
    # condition → blocked on Date, not paired on Date × Mouse
    proj = create_project!(name = "xd-paired-$(rand(1000:9999))")
    s    = add_set!(proj; name = "pairs")
    for (m, c) in (("M1", "ctrl"), ("M1", "drug"), ("M2", "ctrl"), ("M2", "drug"))
        add_image!(s; name = "$(m)-$(c)", attr = Dict("Cond" => c, "Mouse" => m, "Date" => "d1"))
    end
    by_mouse = experiment_design_from(Dict("group" => "Cond", "parents" => "Mouse"))
    @test experiment_design_grid(s, by_mouse)["paired"] == ["Mouse"]

    t = add_set!(proj; name = "blocks")
    for (d, m, c) in (("d1", "M1", "ctrl"), ("d1", "M2", "drug"), ("d2", "M1", "ctrl"), ("d2", "M2", "drug"))
        add_image!(t; name = "$(d)$(m)", attr = Dict("Cond" => c, "Mouse" => m, "Date" => d))
    end
    nested = experiment_design_from(Dict("group" => "Cond", "parents" => ["Date", "Mouse"]))
    gt = experiment_design_grid(t, nested)
    @test gt["paired"] == ["Date"]
    # each mouse holds one condition: nested by design, so the replicate is not reported as confounded
    @test isempty(gt["confounded"])
    # one group: nothing to pair
    @test isempty(experiment_design_grid(t._images[[1, 3]], nested)["paired"])
    rm(proj.root; recursive = true)
end

@testset "design replicate as the plot unit" begin
    # design_replicates: every parent needed — Mouse 1 with no date is no replicate, never "M1"
    mk(ps...) = (; attr = Dict{String,Any}(ps...))
    imgs = [mk("Date" => "D1", "Mouse" => "M1"), mk("Date" => "D2", "Mouse" => "M1"), mk("Mouse" => "M1")]
    reps = design_replicates(imgs, ["a", "b", "c"], ["Date", "Mouse"])
    @test reps == Dict("a" => "D1 × M1", "b" => "D2 × M1")              # same mouse number, two dates: two mice; the claim check's key
    @test isempty(design_replicates(imgs, ["a", "b", "c"], String[]))

    # four images: u1 + u2 are one mouse (M1) in panel A, u3 is M2 in A, u4 is M1 again in panel B;
    # u5 has no replicate and stays its own unit. Expected values from the definition — one value per
    # replicate per group, the mean over all that replicate's cells (Lord et al. 2020).
    df = DataFrame("value_name" => fill("A", 10), "pop" => fill("/p", 10),
                   "uID" => ["u1", "u1", "u2", "u3", "u3", "u3", "u4", "u4", "u5", "u5"],
                   "m"   => [1.0, 3.0, 5.0, 10.0, 10.0, 10.0, 2.0, 4.0, 7.0, 9.0])
    unit_map = Dict("u1" => "D1 × M1", "u2" => "D1 × M1", "u3" => "D1 × M2", "u4" => "D1 × M1")
    attr_map = Dict("u1" => "A", "u2" => "A", "u3" => "A", "u4" => "B", "u5" => "B")
    r = Cecelia._summary_agg(df, "boxplot"; measure = "m", granularity = :cell, nbins = 10,
                             normalize = :none, by_image = true, stat_unit = :image,
                             unit_map = unit_map, attr_map = attr_map, stats_enabled = true)
    byg = Dict(s["uID"] => s for s in r["series"])
    @test byg["A"]["n"] == 2 && byg["A"]["median"] == (3.0 + 10.0) / 2  # M1 = mean(1,3,5) = 3, M2 = 10
    @test byg["B"]["n"] == 2 && byg["B"]["median"] == (3.0 + 8.0) / 2   # M1 in B = mean(2,4); u5 = mean(7,9)
    codes = [f["code"] for f in r["comparisons"]["findings"]]
    @test !("stats.cells_as_replicates" in codes)                      # n counts mice, not cells
    # the same frame with cells as the unit: the finding is there
    r0 = Cecelia._summary_agg(df, "boxplot"; measure = "m", granularity = :cell, nbins = 10,
                              normalize = :none, by_image = true, attr_map = attr_map, stats_enabled = true)
    @test "stats.cells_as_replicates" in [f["code"] for f in r0["comparisons"]["findings"]]

    # a plot with NO measure (the population summary: each image's share of its cells): the replicate
    # is the point too. Shares by definition: u1 /a = 1 of 4 = 0.25, u2 /a = 1 of 2 = 0.5 (both M1),
    # u3 /a = 2 of 4 = 0.5 (M2). M1 = mean(0.25, 0.5) = 0.375 (pooling M1's cells would give 2/6), M2 = 0.5.
    pdf = DataFrame("value_name" => fill("A", 10),
                    "pop" => ["/a", "/b", "/b", "/b", "/a", "/b", "/a", "/a", "/b", "/b"],
                    "uID" => ["u1", "u1", "u1", "u1", "u2", "u2", "u3", "u3", "u3", "u3"])
    pmap = Dict("u1" => "D1 × M1", "u2" => "D1 × M1", "u3" => "D1 × M2")
    pattr = Dict("u1" => "A", "u2" => "A", "u3" => "A")
    rpop = Cecelia._summary_agg(pdf, "boxplot"; measure = nothing, granularity = :cell, nbins = 10,
                                normalize = :fraction, by_image = true, stat_unit = :image,
                                unit_map = pmap, attr_map = pattr, raw_points = true)
    sa = only(s for s in rpop["series"] if s["pop"] == "A/a")
    @test sa["n"] == 2                                                  # mice, not the 3 images
    @test sort(sa["points"]) == [0.375, 0.5]
    # a count may be a mouse's total (u1 + u2 = 1 + 1 for M1); a share asked to sum takes the mean instead
    psum(norm) = only(s for s in Cecelia._summary_agg(pdf, "boxplot"; measure = nothing, granularity = :cell, nbins = 10,
                         normalize = norm, by_image = true, stat_unit = :image, unit_map = pmap, attr_map = pattr,
                         image_agg = :sum, raw_points = true)["series"] if s["pop"] == "A/a")["points"]
    @test sort(psum(:none)) == [2.0, 2.0]
    @test sort(psum(:fraction)) == [0.375, 0.5]
    # without a replicate map the images stay the points
    rimg = Cecelia._summary_agg(pdf, "boxplot"; measure = nothing, granularity = :cell, nbins = 10,
                                normalize = :fraction, by_image = true, stat_unit = :image, attr_map = pattr,
                                raw_points = true)
    @test only(s for s in rimg["series"] if s["pop"] == "A/a")["n"] == 3

    # the SuperPlot layer: each replicate mean with its unit, and the cells under it with theirs, so
    # the renderer can colour a cell by the mean it went into (Lord et al. 2020)
    for chart in ("boxplot", "points")
        rp = Cecelia._summary_agg(df, chart; measure = "m", granularity = :cell, nbins = 10, normalize = :none,
                                  by_image = true, stat_unit = :image, unit_map = unit_map, attr_map = attr_map,
                                  raw_points = true)
        a = only(s for s in rp["series"] if s["uID"] == "A")
        @test a["points"] == [3.0, 10.0]
        @test a["pointUnits"] == ["D1 × M1 | A", "D1 × M2 | A"]
        @test a["cellPoints"] == [1.0, 3.0, 5.0, 10.0, 10.0, 10.0]
        @test a["cellUnits"] == ["D1 × M1 | A", "D1 × M1 | A", "D1 × M1 | A", "D1 × M2 | A", "D1 × M2 | A", "D1 × M2 | A"]
        b = only(s for s in rp["series"] if s["uID"] == "B")
        @test Set(b["cellUnits"]) == Set(b["pointUnits"])               # every cell's replicate is a dot
    end
    # the raw export: one row per replicate, written as the replicate and the images it pools — the
    # "D1 × M1 | A" key is no image's uID, so it never lands in the uID column; u5 (no replicate) keeps its own
    rr = Cecelia._summary_agg(df, "boxplot"; measure = "m", granularity = :cell, nbins = 10, normalize = :none,
                              by_image = true, stat_unit = :image, unit_map = unit_map, attr_map = attr_map, raw = true)
    rows = Dict((rw["uID"], get(rw, "replicate", ""), get(rw, "imageUids", String[])) => rw for rw in rr["rows"])
    @test Set(keys(rows)) == Set([("", "D1 × M1", ["u1", "u2"]), ("", "D1 × M2", ["u3"]), ("", "D1 × M1", ["u4"]),
                                  ("u5", "", String[])])
    @test rows[("", "D1 × M1", ["u1", "u2"])]["value"] == 3.0 && rows[("", "D1 × M1", ["u1", "u2"])]["n_images"] == 2
    @test rows[("", "D1 × M1", ["u4"])]["value"] == 3.0 && rows[("u5", "", String[])]["value"] == 8.0
    @test !any(rw -> occursin(" | ", rw["uID"]), rr["rows"])
    # cells as the unit, or images as the unit: no layer
    r1 = Cecelia._summary_agg(df, "boxplot"; measure = "m", granularity = :cell, nbins = 10, normalize = :none,
                              by_image = true, stat_unit = :image, attr_map = attr_map, raw_points = true)
    @test !any(s -> haskey(s, "cellPoints"), r1["series"])

    # every point names its unit (`unitKeys`), so the panel can count the replicates behind it: each
    # image (its uid), or each design unit — the parents' values, then the unit's (Location), keyed as
    # a replicate is. u1 + u2 are one location of M1, so they pool; u5 has no location and stays itself.
    ri = Cecelia._summary_agg(df, "boxplot"; measure = "m", granularity = :cell, nbins = 10, normalize = :none,
                              by_image = true, stat_unit = :image, attr_map = attr_map, raw_points = true)
    @test Dict(s["uID"] => s["unitKeys"] for s in ri["series"]) == Dict("A" => ["u1", "u2", "u3"], "B" => ["u4", "u5"])
    limgs = [mk("Date" => "D1", "Mouse" => "M1", "Location" => "L1"), mk("Date" => "D1", "Mouse" => "M1", "Location" => "L1"),
             mk("Date" => "D1", "Mouse" => "M2", "Location" => "L1"), mk("Date" => "D1", "Mouse" => "M1", "Location" => "L2"),
             mk("Date" => "D1", "Mouse" => "M1")]
    loc_map = design_replicates(limgs, ["u1", "u2", "u3", "u4", "u5"], ["Date", "Mouse", "Location"])
    @test loc_map == Dict("u1" => "D1 × M1 × L1", "u2" => "D1 × M1 × L1", "u3" => "D1 × M2 × L1", "u4" => "D1 × M1 × L2")
    for chart in ("boxplot", "points", "bar")
        ru = Cecelia._summary_agg(df, chart; measure = "m", granularity = :cell, nbins = 10, normalize = :none,
                                  by_image = true, stat_unit = :image, unit_map = loc_map, attr_map = attr_map,
                                  raw_points = true)
        @test Dict(s["uID"] => s["unitKeys"] for s in ru["series"]) ==
              Dict("A" => ["D1 × M1 × L1 | A", "D1 × M2 × L1 | A"], "B" => ["D1 × M1 × L2 | B", "u5"])
    end
    # cells as the unit: no keys (nothing to count against the replicate)
    @test !any(s -> haskey(s, "unitKeys"), r0["series"])
end

@testset "Replicate means — images that hold only some of the populations" begin
    # two mice, two movies each. In a movie, /a and /b move alike; /b is missing from the fast movie of
    # each mouse (x2, y2). Shared movies only: no difference. All movies: /a reads faster in both mice.
    df = DataFrame("value_name" => fill("A", 6), "pop" => ["/a", "/b", "/a", "/a", "/b", "/a"],
                   "uID" => ["x1", "x1", "x2", "y1", "y1", "y2"], "m" => [10.0, 10.0, 14.0, 20.0, 20.0, 24.0])
    mice = Dict("x1" => "X", "x2" => "X", "y1" => "Y", "y2" => "Y")
    plot(d; chart = "boxplot", measure = "m", kw...) = Cecelia._summary_agg(d, chart; measure, granularity = :cell,
        nbins = 10, normalize = :none, by_image = false, stat_unit = :image, unit_map = mice, raw_points = true, kw...)
    pts(r) = Dict(s["pop"] => s["points"] for s in r["series"])
    flag(r) = get(r, "unevenImages", nothing)
    for chart in ("boxplot", "points")
        r = plot(df; chart)
        @test pts(r) == Dict("A/a" => [12.0, 22.0], "A/b" => [10.0, 20.0])
        @test flag(r) == Dict("images" => ["x2", "y2"], "leftOut" => false)
        r = plot(df; chart, shared_images = true)
        @test pts(r) == Dict("A/a" => [10.0, 20.0], "A/b" => [10.0, 20.0])
        @test flag(r) == Dict("images" => ["x2", "y2"], "leftOut" => true)
        @test all(s -> length(s["cellPoints"]) == 2, r["series"])        # the cells beneath go with them
    end
    # the export holds the plotted values
    @test sort([rw["value"] for rw in plot(df; raw = true, shared_images = true)["rows"]]) == [10.0, 10.0, 20.0, 20.0]
    # a value that is missing counts as absent
    nan = copy(df); push!(nan, ("A", "/b", "x2", NaN))
    @test flag(plot(nan))["images"] == ["x2", "y2"]

    # nothing to flag: one population, the populations pooled, a total (an absent population adds nothing), or
    # a population a whole mouse lacks, which has no second mean there to compare
    @test flag(plot(df[df.pop .== "/a", :])) === nothing
    @test flag(plot(df; collapse_series = true)) === nothing
    @test flag(plot(df; image_agg = :sum)) === nothing
    @test length(plot(df; collapse_series = true, shared_images = true, raw = true)["rows"]) == 4     # so the export keeps every image
    @test 12.0 in [rw["value"] for rw in plot(df; collapse_series = true, shared_images = true, raw = true)["rows"]]
    @test flag(plot(df[df.uID .!= "x1", :]))["images"] == ["y2"]                # only Y still mixes
    # split by a level, a series is the population AT that level: x2 has no cell in state 2, so state 1 alone
    # would read the fast movie. Pooled populations leave the levels, compared the same way.
    st = DataFrame("value_name" => fill("A", 3), "pop" => fill("/a", 3), "uID" => ["x1", "x1", "x2"],
                   "m" => [10.0, 10.0, 14.0], "state" => [1.0, 2.0, 1.0])
    for pooled in (false, true)
        @test flag(plot(st; group_by = "state", collapse_series = pooled)) == Dict("images" => ["x2"], "leftOut" => false)
        r = plot(st; group_by = "state", collapse_series = pooled, shared_images = true)
        @test sort([(s["group"], s["points"]) for s in r["series"]]) == [("1", [10.0]), ("2", [10.0])]
    end
    # by attribute the unit is the mouse within its group: one movie each, so nothing is mixed
    split = Dict("x1" => "s", "y1" => "s", "x2" => "f", "y2" => "f")
    @test flag(plot(df; attr_map = split)) === nothing

    # the population summary: a movie without /b's segmentation has no count of it, not a zero
    seg = DataFrame("value_name" => ["A", "B", "A", "A"], "pop" => fill("/p", 4), "uID" => ["x1", "x1", "x2", "x2"])
    @test flag(plot(seg; measure = nothing)) == Dict("images" => ["x2"], "leftOut" => false)
    r = plot(seg; measure = nothing, shared_images = true)
    @test Dict(s["value_name"] => s["points"] for s in r["series"]) == Dict("A" => [1.0], "B" => [1.0])
    @test flag(plot(df; measure = nothing)) === nothing                  # one segmentation: absent is a real 0
end

@testset "Experiment design — what an exported figure records" begin
    proj = create_project!(name = "xd-fig-$(rand(1000:9999))")
    s  = add_set!(proj; name = "T cell types")
    s2 = add_set!(proj; name = "No design")
    a  = add_image!(s; name = "a", meta = Dict{String,Any}("ori_path" => "/tmp/a.tif"))
    b  = add_image!(s2; name = "b", meta = Dict{String,Any}("ori_path" => "/tmp/b.tif"))
    @test isempty(board_designs(proj, [a.uid, b.uid]))                 # no design anywhere: nothing recorded
    d = experiment_design_from(Dict("group" => ["Panel"], "parents" => ["Date", "Mouse"]))
    set_experiment_design!(proj, s.uid, d; change = "suggested")
    rec = only(board_designs(proj, [a.uid, b.uid]))                    # the undesigned set is left out
    @test rec["setUid"] == s.uid && rec["setName"] == "T cell types"
    @test rec["version"] == 1 && rec["hash"] == experiment_design_hash(d)
    @test rec["status"] == "inferred" && rec["group"] == ["Panel"] && rec["parents"] == ["Date", "Mouse"]
    @test isempty(board_designs(proj, [b.uid]))                        # a figure of set 2 only: none
    # the design changes after the figure: a new version and hash, which is how a reader tells
    confirmed = experiment_design_from(merge(experiment_design_dict(d), Dict("status" => "confirmed")))
    set_experiment_design!(proj, s.uid, confirmed; change = "confirmed")
    now = only(board_designs(proj, [a.uid]))
    @test now["version"] == 2 && now["hash"] != rec["hash"]
    @test haskey(board_export_provenance(proj, [a.uid]), "designs")
    rm(proj.root; recursive = true)
end
