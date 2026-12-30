# Region composition per mm² of region (`app/src/plotting/region_area.jl`): a region's area is the tissue
# outline's grid cells whose nearest cell carries that region.

@testset "region areas — Voronoi inside a tissue outline, worked by hand" begin
    # a 2D outline on a 10 µm grid, 4 × 4 cells, all inside; image 40 µm in y, 35 µm in x (the last
    # column of grid cells is half in it). Cell centres at x 5, 15, 25, 35.
    tissue(; inside = trues(1, 4, 4), t = [-1], from_image = true) =
        (; t, step = 10.0, axes = ["y", "x"], extent = [40.0, 35.0], extent_from_image = from_image,
           inside, signed = zeros(Float32, size(inside)), piece = ones(Int32, size(inside)))
    # two cells on the y = 20 line at x = 10 (A) and x = 30 (B): the grid splits at x = 20 —
    # columns 1–2 → A (4 rows × 2 × 100 µm²), columns 3–4 → B (4 × (100 + 50))
    coords = [20.0 10.0; 20.0 30.0]
    a, problem = Cecelia.region_areas(tissue(), coords, ["A", "B"], [-1, -1])
    @test problem === nothing && a["A"] ≈ 800.0 && a["B"] ≈ 600.0
    # an unlabelled cell claims its space for no region: at x = 30 it takes B's columns
    a, _ = Cecelia.region_areas(tissue(), [20.0 10.0; 20.0 30.0; 20.0 31.0], ["A", nothing, nothing], [-1, -1, -1])
    @test a == Dict("A" => 800.0)
    # outside the outline is no area: drop the bottom two rows
    ins = trues(1, 4, 4); ins[1, 3:4, :] .= false
    a, _ = Cecelia.region_areas(tissue(inside = ins), coords, ["A", "B"], [-1, -1])
    @test a["A"] ≈ 400.0 && a["B"] ≈ 300.0
    # a movie of two frames under a still outline: each frame's cells tile it, areas add up
    a, _ = Cecelia.region_areas(tissue(), [20.0 10.0; 20.0 30.0; 20.0 30.0; 20.0 10.0], ["A", "B", "A", "B"], [0, 0, 1, 1])
    @test a["A"] ≈ 800.0 + 600.0 && a["B"] ≈ 600.0 + 800.0
    # the padding of a drift-corrected movie is no area: with the image from x = 10 µm on, A keeps one column
    box = permutedims(cat([0.0 40.0; 10.0 35.0]; dims = 3), (3, 1, 2))
    a, _ = Cecelia.region_areas((; tissue()..., box), coords, ["A", "B"], [-1, -1])
    @test a["A"] ≈ 400.0 && a["B"] ≈ 600.0
    # no area to report
    @test last(Cecelia.region_areas(tissue(from_image = false), coords, ["A", "B"], [-1, -1])) == "extent"
    @test last(Cecelia.region_areas(tissue(), [1.0 2.0 3.0], ["A"], [-1])) == "axes"
    @test last(Cecelia.region_areas(tissue(t = [0]), coords, ["A", "B"], [0, 1])) == "frames"
end

@testset "region composition per mm² of region — end to end on a movie" begin
    fx = fixture_for(:cells, :movie, :calibrated)
    if fx === nothing
        @test_skip "region density end to end (calibrated movie fixture missing)"
    else
        img = Cecelia._load_image(fx.dir)
        path = img_label_props_path(img, "B")
        full = label_props(img; value_name = "B") |> select_cols(["mean_intensity_0"]) |> as_df
        # a hand-made region column: bright half / dim half
        cut = sort(full.mean_intensity_0)[cld(nrow(full), 2)]
        label_props(path) |> lp -> add_obs(lp, DataFrame(:label => full.label,
            Symbol("regions.test") => Float64.(full.mean_intensity_0 .>= cut))) |> save!
        # the tissue outline: every cell
        @test Cecelia._run_task(RegionEdge(), img, Dict{String,Any}("regionPops" => ["B/"], "closeRadius" => 40.0);
                                on_log = _ -> nothing) !== nothing
        plot(n) = plot_summary_data(img, "flow", ["B/"], "matrix"; value_name = "B", matrix_mode = "composition",
                                    category = "regions.test", matrix_normalize = n)
        counts = plot(:none)
        r = plot(:density)
        sh = Cecelia.region_edge_shape(img, "B", "tissue")
        if !sh.extent_from_image
            # this fixture ships no image store, so the outline's extent was guessed: no density, and why
            @test r["densityProblems"] == Dict("extent" => [img.uid]) && r["densityUnit"] === nothing
            @test all(c -> c["value"] === nothing, r["cells"])
            @test r["tissueEdges"] == ["tissue"]
            # mark the extent as read, as a run with the image would: the areas then tile the outline
            Cecelia._with_h5(img_region_edge_mask_path(img, "B", "tissue"), "r+") do f
                Cecelia.HDF5.attrs(f)["extentFromImage"] = true
            end
            r = plot(:density)
            sh = Cecelia.region_edge_shape(img, "B", "tissue")
        end
        @test isempty(r["densityProblems"]) && r["densityUnit"] == "cells/mm³"
        # an outline around a population is not a tissue: refused, and not offered
        m = PopulationTree(pop_type = "flow", value_name = "B")
        add_pop!(m, "hi"; gate = RectangleGate("mean_intensity_0", "mean_intensity_1", cut, 1e12, -1e12, 1e12))
        save_pop_tree!(m, img)
        @test Cecelia._run_task(RegionEdge(), img, Dict{String,Any}("regionPops" => ["B/hi"], "edgeName" => "pop",
                                "closeRadius" => 40.0); on_log = _ -> nothing) !== nothing
        @test Cecelia.is_tissue_edge(img, "tissue") && !Cecelia.is_tissue_edge(img, "pop") && !Cecelia.is_tissue_edge(img, "nope")
        @test Cecelia.region_edge_shape(img, "B", "tissue").whole === true && Cecelia.region_edge_shape(img, "B", "pop").whole === false
        # a run of the tissue's name redone on a population: the shape says so, whatever the tables keep
        Cecelia._run_task(RegionEdge(), img, Dict{String,Any}("regionPops" => ["B/hi"], "edgeName" => "tissue2",
                          "closeRadius" => 40.0); on_log = _ -> nothing)
        @test !Cecelia.is_tissue_edge(img, "tissue2")
        rp = plot_summary_data(img, "flow", ["B/"], "matrix"; value_name = "B", matrix_mode = "composition",
                               category = "regions.test", matrix_normalize = :density, tissue_edge = "pop")
        @test rp["densityProblems"] == Dict("notTissue" => [img.uid]) && all(c -> c["value"] === nothing, rp["cells"])
        @test rp["tissueEdges"] == ["tissue"]
        # the run segmentations: the plotted one carries the column
        @test Cecelia._region_run_segmentations(img, "regions.test", ["B"]) == ["B"]
        @test Cecelia._region_run_segmentations(img, "regions.test", Any[nothing]) == (Cecelia.resolve_value_name(img, nothing) == "B" ? ["B"] : String[])
        # the two regions' areas add up to the outline's inside, summed over frames and clipped to the image
        frac = [Cecelia.region_edge_cell_fractions(sh, f) for f in axes(sh.inside, 1)]
        total = sum(sh.inside[f, I] ? prod(frac[f][a][I[a]] for a in 1:3) * sh.step^3 : 0.0
                    for f in axes(sh.inside, 1) for I in CartesianIndices(size(sh.inside)[2:end]))
        @test sum(x for x in r["xAreas"] if x !== nothing) * 1e9 ≈ total rtol = 1e-6
        # each value is the region's count over its area
        for (c, k) in zip(r["cells"], counts["cells"])
            i = findfirst(==(c["x"]), r["xLabels"])
            @test c["count"] == k["count"] && c["value"] ≈ k["count"] / r["xAreas"][i]
        end
        rm(fx.project; recursive = true)
    end
end
