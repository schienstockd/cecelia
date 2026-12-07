# Each image's TOTAL (`image_agg = :sum`) and a value PER ANOTHER POPULATION (`per`): "specks in contact
# per nucleus", "contact area per nucleus" (plot_data.jl `_per_population_frame`, docs/PLOTS.md →
# *Statistical unit*). Expected values are worked by hand from the frames below, never read off the code.

@testset "plot statUnit=image + imageAgg=sum — each image's total" begin
    # x cells [1,2,9] (total 12), y [10,20,90] (total 120)
    df = DataFrame("value_name" => fill("A", 6), "pop" => fill("/p", 6),
                   "uID" => ["x","x","x","y","y","y"], "m" => [1.0, 2.0, 9.0, 10.0, 20.0, 90.0])
    r = Cecelia._summary_agg(df, "boxplot"; measure="m", granularity=:cell, nbins=10,
                             normalize=:none, by_image=true, stat_unit=:image, image_agg=:sum, raw=true)
    @test sort([rw["value"] for rw in r["rows"]]) == [12.0, 120.0]
    rb = Cecelia._summary_agg(df, "bar"; measure="m", granularity=:cell, nbins=10,
                              normalize=:none, by_image=true, stat_unit=:image, image_agg=:sum)
    @test rb["series"][1]["value"] == 66.0 && rb["series"][1]["n"] == 2    # mean of [12, 120]
end

@testset "plot per population — counts and totals over another population's count" begin
    # specks in contact (/c) per image: x has 3 (areas 1,2,9), y has none, z has 2 (areas 5,5).
    # nuclei per image: x 4, y 2, z none (so z has no ratio).
    specks = DataFrame("value_name" => fill("specs", 5), "pop" => fill("/c", 5),
                       "uID" => ["x","x","x","z","z"], "area" => [1.0, 2.0, 9.0, 5.0, 5.0])
    nuclei = Dict("x" => 4, "y" => 2)
    vals(r) = Dict(rw["uID"] => rw["value"] for rw in r["rows"])

    # count per nucleus: x 3/4, y 0/2 (no specks touching is a 0, not a missing dot); z dropped
    rc = Cecelia._summary_agg(specks, "boxplot"; measure=nothing, granularity=:cell, nbins=10,
                              normalize=:none, by_image=true, per_counts=nuclei, raw=true)
    @test vals(rc) == Dict("x" => 0.75, "y" => 0.0)
    bc = Cecelia._summary_agg(specks, "boxplot"; measure=nothing, granularity=:cell, nbins=10,
                              normalize=:none, by_image=true, per_counts=nuclei)
    @test bc["series"][1]["n"] == 2 && bc["series"][1]["median"] == 0.375

    # total area per nucleus: x 12/4 = 3, y 0/2 = 0; z (no nuclei) dropped
    rs = Cecelia._summary_agg(specks, "boxplot"; measure="area", granularity=:cell, nbins=10,
                              normalize=:none, by_image=true, stat_unit=:image, image_agg=:sum,
                              per_counts=nuclei, raw=true)
    @test vals(rs) == Dict("x" => 3.0, "y" => 0.0)

    # by attribute: each group's points are its images' ratios
    am = Dict("x" => "ctrl", "y" => "ctrl", "z" => "treat")
    ra = Cecelia._summary_agg(specks, "boxplot"; measure="area", granularity=:cell, nbins=10,
                              normalize=:none, by_image=true, stat_unit=:image, image_agg=:sum,
                              per_counts=nuclei, attr_map=am)
    bya = Dict(s["uID"] => s for s in ra["series"])
    @test collect(keys(bya)) == ["ctrl"] && bya["ctrl"]["n"] == 2 && bya["ctrl"]["median"] == 1.5

    # replicate as the unit: x and y are one mouse — its total area over its total nuclei,
    # (12 + 0) / (4 + 2) = 2, not the mean of the images' ratios (1.5). No cells beneath a total.
    rr = Cecelia._summary_agg(specks, "boxplot"; measure="area", granularity=:cell, nbins=10,
                              normalize=:none, by_image=true, stat_unit=:image, image_agg=:sum,
                              per_counts=nuclei, unit_map=Dict("x" => "M1", "y" => "M1", "z" => "M2"))
    @test rr["series"][1]["n"] == 1 && rr["series"][1]["median"] == 2.0
    @test !haskey(rr["series"][1], "cellPoints")
end

@testset "plot per population — the response names the denominator" begin
    r = Cecelia._attach_per!(Dict{String,Any}("measure" => "count", "series" => Any[]), ("nuclei", "/nuc"))
    @test r["measure"] == "count per nuclei/nuc"
    @test r["per"] == Dict{String,Any}("valueName" => "nuclei", "pop" => "/nuc")
    @test Cecelia._attach_per!(Dict{String,Any}("measure" => "count"), nothing)["measure"] == "count"
end

@testset "plot per population on a real cell table" begin
    fx = fixture_for(:cells)
    if fx === nothing
        @test_skip "per population end to end (cells fixture missing)"
    else
        img = Cecelia._load_image(fx.dir); vn = fx.value_name
        # a population per itself is 1 in every image
        rc = plot_summary_data([img], [img.uid], "flow", [(vn, "/")], "boxplot"; per = (vn, "/"), raw = true)
        @test [rw["value"] for rw in rc["rows"]] == [1.0]
        @test rc["per"]["valueName"] == vn && rc["measure"] == "count per $(vn)/"
        # and its total area per itself is its mean area, read here straight from the table
        areas = filter(isfinite, Float64.(as_df(select_cols(label_props(img; value_name = vn), ["area"])).area))
        rs = plot_summary_data([img], [img.uid], "flow", [(vn, "/")], "boxplot"; measure = "area",
                               stat_unit = :image, image_agg = :sum, per = (vn, "/"), raw = true)
        @test only(rw["value"] for rw in rs["rows"]) ≈ sum(areas) / length(areas)
    end
end
