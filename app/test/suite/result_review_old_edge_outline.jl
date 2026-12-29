# RESULT-REVIEW: result-74065c98
# An outline saved before outlines were kept per segmentation (`regionEdges/<name>.h5`), drawn from "A". Once A's
# distances are gone, B is the only one left with that name: A's outline must not pass for B's, in a profile, as a
# tissue outline, or when the name is run on a third segmentation. Planted as in region_edge_segmentations.jl.
@testset "an old region edge outline of a segmentation that is gone is not another's" begin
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
    edge!("B"); edge!("A")
    # the old layout: one file for the name, the last run's (A)
    for path_of in (img_region_edge_path, img_region_edge_mask_path)
        mv(path_of(img, "A", "tissue"), path_of(img, "", "tissue"))
    end
    rm(img_region_edge_dir(img, "B"); recursive = true)
    @test Cecelia.region_edge_shape(img, "A", "tissue") !== nothing === Cecelia.region_edge_shape(img, "B", "tissue")
    dist = filter(endswith("#tissue"), col_names(label_props(img; value_name = "A"); data_type = :obs))
    label_props(img_label_props_path(img, "A")) |> drop_obs(dist) |> save!
    @test Cecelia.region_edge_segmentations(img, "tissue") == ["B"]
    @test Cecelia.region_edge_shape(img, "B", "tissue") === nothing
    @test Cecelia.region_edge_outline(img, "tissue") == (nothing, "noShape") && !Cecelia.is_tissue_edge(img, "tissue")
    for more in ((), ("densityArea" => "tissue", "tissueEdge" => "tissue"))
        p = profile(["B/all"], more...)
        @test p.run.densityUnit === nothing && "proximity.band_area_noShape" in p.codes
    end
    # the name run again elsewhere: A's file goes to nobody
    edge!("A")
    @test !isfile(img_region_edge_mask_path(img, "B", "tissue")) && !isfile(img_region_edge_mask_path(img, "", "tissue"))
    rm(td; recursive = true)
end
