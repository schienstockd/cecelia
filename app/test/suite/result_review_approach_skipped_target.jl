# RESULT-REVIEW: result-4e1a7dce
# Contacts for two targets, the pixel size corrected, contacts again when one target has no cells left: the
# run skips it and keeps its old distances, which must not pass for distances at the new pixel size.
@testset "track measures: a target the contacts re-run skipped keeps no approach measures" begin
    fx = fixture_for(:cells, :tracked, :real, Symbol("3d")); vn = fx.value_name
    img = _tm_settings_image(fx)          # track_measures_settings.jl
    merge!(img.meta, Dict("PhysicalSizeX" => 1.0, "PhysicalSizeY" => 1.0))      # Z is 5
    area = sort((label_props(img; value_name = vn) |> select_cols(["area"]) |> as_df).area)
    gates!(small) = begin
        m = PopulationTree(pop_type = "flow", value_name = vn)
        add_pop!(m, "all"; filter_measure = "area", filter_fun = "gt", filter_values = -1.0)
        add_pop!(m, "big"; filter_measure = "area", filter_fun = "gt", filter_values = area[end - 100])
        add_pop!(m, "small"; filter_measure = "area", filter_fun = "lt", filter_values = small)
        save_pop_tree!(m, img)
    end
    contacts!() = Cecelia.run_task_logged!(CellContacts(), img, "spatialAnalysis.cellContacts", vn,
        Dict{String,Any}("popsA" => ["$vn/all"], "popsB" => ["$vn/big", "$vn/small"], "maxContactDist" => 10.0);
        on_log = _ -> nothing)
    approach() = sort!(filter(contains(".track.approachIndex#"),
                              col_names(label_props(img_track_props_path(img, vn)); data_type = :obs)))
    measure() = (_tm_settings_run(img, vn; dims = "3D", forceRecompute = false); approach())

    gates!(area[100]); contacts!()
    @test length(measure()) == 2
    merge!(img.meta, Dict("PhysicalSizeX" => 2.0, "PhysicalSizeY" => 2.0, "PhysicalSizeZ" => 10.0))
    gates!(-1.0); contacts!()             # "small" is empty now
    @test occursin("big", only(measure()))
    @test occursin("small", only(Cecelia.old_scale_distances(img, vn)))
    contacts!()                           # skipped twice in a row
    @test occursin("small", only(Cecelia.old_scale_distances(img, vn)))
end
