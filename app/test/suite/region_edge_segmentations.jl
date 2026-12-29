# One Distance-to-region-edge name on two segmentations (#3435): each keeps its own outline, and a profile is
# divided by the areas of the outline its own distances are to. Planted: segmentation "A" fills a 200 µm square,
# "B" a 100 µm one in its corner, cells every 10 µm. An outline sits at most two grid steps outside its cells.

@testset "one region edge name on two segmentations — areas, lines, old files, rename, deletion" begin
    td = mktempdir()
    img = CciaImage(uid = "tiny", dir = td)
    merge!(img.meta, Dict("PhysicalSizeX" => "1.0", "PhysicalSizeY" => "1.0"))
    square(n) = [(100 + 10i, 100 + 10j) for i in 0:n for j in 0:n]
    for (vn, n) in (("A", 20), ("B", 10))
        at = square(n)
        write_tiny_table(joinpath(td, "labelProps", "$vn.h5ad"), [(l, 0, 0) for l in eachindex(at)];
                         place = l -> (at[l]..., l))
        # the runner rewrites the table through anndata, which reads a table by these marks
        Cecelia.HDF5.h5open(joinpath(td, "labelProps", "$vn.h5ad"), "r+") do f
            f["var/unit"] = [0.0]; Cecelia.HDF5.attrs(f["var"])["column-order"] = ["unit"]
            for g in ("obs", "var"), (k, v) in ("_index" => "_index", "encoding-type" => "dataframe", "encoding-version" => "0.2.0")
                Cecelia.HDF5.attrs(f[g])[k] = v
            end
        end
        img.label_props[vn] = "$vn.h5ad"
        m = PopulationTree(pop_type = "flow", value_name = vn)
        add_pop!(m, "all"; filter_measure = "area", filter_fun = "gt", filter_values = 0.0)
        add_pop!(m, "none"; filter_measure = "area", filter_fun = "gt", filter_values = 1e9)
        save_pop_tree!(m, img)
    end
    img.label_props["_active"] = "A"
    # no image store, so the outline's extent is a guess: marked as read, as a run with the image would be
    edge!(vn) = begin
        @test Cecelia._run_task(RegionEdge(), img, Dict{String,Any}("regionPops" => ["$vn/"], "closeRadius" => 45.0);
                                on_log = _ -> nothing) !== nothing
        Cecelia._with_h5(img_region_edge_mask_path(img, vn, "tissue"), "r+") do f
            Cecelia.HDF5.attrs(f)["extentFromImage"] = true
        end
    end
    profile(pops, more...) = begin
        @test Cecelia._run_task(ProximityProfile(), img, Dict{String,Any}("distanceSource" => "regionEdge",
            "edgeName" => "tissue", "pops" => pops, "bandWidth" => 20.0, "nBands" => 3, more...);
            on_log = _ -> nothing) !== nothing
        run = only(Cecelia._collect_proximity_stats(img))
        qc = Cecelia.read_qc(img, "spatialAnalysis.proximityProfile", "default")
        inside(pop) = sum(Float64(r[:area]) for r in run.records if r[:pop] == pop && r[:side] == "inside")
        (; run, inside, codes = [String(f["code"]) for f in qc["findings"]])
    end
    edge!("A"); edge!("B")
    # by the layout: the square plus at most 2 steps (6 µm) on each side
    in_A(a) = 200.0^2 <= a <= 212.0^2
    in_B(a) = 100.0^2 <= a <= 112.0^2
    for (pop, fits) in (("A/all", in_A), ("B/all", in_B))
        p = profile([pop])
        @test p.run.densityUnit == "cells/mm²" && fits(p.inside(pop))
    end
    both = profile(["A/all", "B/all"])
    @test in_A(both.inside("A/all")) && in_B(both.inside("B/all"))
    # inside a tissue outline: each its own segmentation's
    both = profile(["A/all", "B/all"], "densityArea" => "tissue", "tissueEdge" => "tissue")
    @test in_A(both.inside("A/all")) && in_B(both.inside("B/all"))
    # a reader with no segmentation of its own can't tell which of the two is meant
    @test Cecelia.region_edge_outline(img, "tissue") == (nothing, "severalOutlines")
    @test first(Cecelia.region_edge_outline(img, "tissue"; prefer = ["B"])).inside ==
          Cecelia.region_edge_shape(img, "B", "tissue").inside

    # both outlines are drawn: A's right side is at 300 µm, B's at 200
    s = region_edge_segments(img, "tissue")
    @test any(x -> 300 <= x <= 306, s.x0) && any(x -> 200 <= x <= 206, s.x0)

    # an empty population changes nobody's reference (#3447): still every cell of both segmentations
    p = profile(["A/all", "B/none"])
    @test p.run.referencePops == ["A/root", "B/root"] && p.run.nReference == 21^2 + 11^2
    @test in_A(p.inside("A/all"))

    # files from before outlines were kept per segmentation: they are the segmentation's whose distances they give
    for path_of in (img_region_edge_path, img_region_edge_mask_path)
        mv(path_of(img, "B", "tissue"), path_of(img, "", "tissue"))
    end
    rm(img_region_edge_dir(img, "A"); recursive = true)
    @test Cecelia.region_edge_shape(img, "A", "tissue") === nothing !== Cecelia.region_edge_shape(img, "B", "tissue")
    @test "proximity.band_area_noShape" in profile(["A/all"]).codes
    # nor is the old boundary drawn under a name whose distances are all another segmentation's
    right_sides() = (s = region_edge_segments(img, "tissue"); s === nothing ? nothing : maximum(s.x0))
    @test 200 <= right_sides() <= 206                            # B's, while B has its distances
    tables = [vn => read(img_label_props_path(img, vn)) for vn in ("A", "B")]
    strip!(vn) = label_props(img_label_props_path(img, vn)) |>
        drop_obs(filter(endswith("#tissue"), col_names(label_props(img; value_name = vn); data_type = :obs))) |> save!
    strip!("B")
    @test right_sides() === nothing                              # only A has them now, and it isn't A's
    # the same for a boundary saved as another segmentation's own
    old_files = [path_of(img, "", "tissue") for path_of in (img_region_edge_path, img_region_edge_mask_path)]
    mkpath(img_region_edge_dir(img, "B"))
    own_files = [path_of(img, "B", "tissue") for path_of in (img_region_edge_path, img_region_edge_mask_path)]
    foreach(mv, old_files, own_files)
    @test right_sides() === nothing
    foreach(mv, own_files, old_files); rm(img_region_edge_dir(img, "B"))
    strip!("A")
    @test 200 <= right_sides() <= 206                            # nobody has: the leftover is drawn
    foreach(((vn, bytes),) -> write(img_label_props_path(img, vn), bytes), tables)
    dist = filter(endswith("#tissue"), col_names(label_props(img; value_name = "A"); data_type = :obs))
    label_props(img_label_props_path(img, "A")) |> drop_obs(dist) |> save!
    @test Cecelia.region_edge_shape(img, "B", "tissue") !== nothing
    # redone on A: the old files are B's, and go to it
    edge!("A")
    @test isfile(img_region_edge_mask_path(img, "B", "tissue")) && !isfile(img_region_edge_mask_path(img, "", "tissue"))
    @test in_A(profile(["A/all"]).inside("A/all")) && in_B(profile(["B/all"]).inside("B/all"))
    # a movie's outline from before its image box was saved may count padding: no density over the image
    Cecelia._with_h5(img_region_edge_mask_path(img, "B", "tissue"), "r+") do f
        Cecelia.HDF5.delete_object(f, "box")
    end
    @test "proximity.band_area_oldOutline" in profile(["B/all"]).codes
    # an outline that doesn't say what it was drawn from is read off its own segmentation's columns, not another's
    @test Cecelia._run_task(RegionEdge(), img, Dict{String,Any}("regionPops" => ["A/all"], "closeRadius" => 45.0);
                            on_log = _ -> nothing) !== nothing
    for vn in ("A", "B")
        Cecelia._with_h5(f -> Cecelia.HDF5.delete_attribute(f, "wholeTissue"), img_region_edge_mask_path(img, vn, "tissue"), "r+")
    end
    @test Cecelia.is_tissue_edge(img, "tissue"; prefer = ["B"]) && !Cecelia.is_tissue_edge(img, "tissue"; prefer = ["A"])

    # a renamed segmentation keeps its outline
    Cecelia._rename_region_edges!(img, "B", "C", _ -> nothing)
    @test isfile(img_region_edge_mask_path(img, "C", "tissue")) && !isdir(img_region_edge_dir(img, "B"))
    # deleting the run takes every segmentation's
    kind = only(k for k in Cecelia.RUN_KINDS if k.kind == "regionEdges")
    kind.delete(img, only(kind.list(img)))
    @test isempty(img_region_edge_suffixes(img)) && !isfile(img_region_edge_mask_path(img, "A", "tissue"))
    rm(td; recursive = true)
end
