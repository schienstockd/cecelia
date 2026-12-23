# RESULT-REVIEW: result-ce6e8e4d
# An image whose metadata records no time axis can still have a time column in its cells, and then its
# aggregates link. The gap the user set must reach the linking, or the run says why it cannot.
@testset "aggregate linking uses the set gap when the image records no T axis" begin
    fx = fixture_for(:cells, :movie, :calibrated)
    if fx === nothing
        @test_skip "aggregate linking without a T axis (fixture missing)"
    else
        img = Cecelia._load_image(fx.dir)
        foreach(k -> delete!(img.meta, k), ("SizeT", "TimeIncrement"))
        @test !(:T in Cecelia.img_axes(img))
        m = PopulationTree(pop_type="flow", value_name="B")
        add_pop!(m, "all"; gate=RectangleGate("mean_intensity_0", "mean_intensity_1", -1e12, 1e12, -1e12, 1e12))
        save_pop_tree!(m, img)
        lines = String[]
        run(ps...) = Cecelia._run_task(DetectAggregates(), img, Dict{String,Any}("pops" => ["B/all"], "linkEvents" => true, ps...);
                                       on_log = l -> push!(lines, l))
        @test run("linkFrames" => 8, "precededFrames" => 4) !== nothing
        @test any(l -> occursin("8 frames (saved as `linkFrames`", l), lines)
        # in minutes there is no interval to convert with: refused, not run at 3 and 12 frames
        @test run("linkGapMin" => 2.0) === nothing && occursin("no frame interval", last(lines))
    end
end
