# RESULT-REVIEW: result-6195383d
# Contacts and track measures at one pixel size, the pixel size corrected, track measures alone again: the
# approach index divided distances at the old scale by a path at the new one, and was then taken as current.
@testset "track measures: no approach measures from distances at an earlier pixel size" begin
    fx = fixture_for(:cells, :tracked, :real, Symbol("3d")); vn = fx.value_name
    img = _tm_settings_image(fx)          # track_measures_settings.jl
    merge!(img.meta, Dict("PhysicalSizeX" => 1.0, "PhysicalSizeY" => 1.0))      # Z is 5
    m = PopulationTree(pop_type = "flow", value_name = vn)
    labels = (label_props(img; value_name = vn) |> select_cols(["area"]) |> as_df)
    cut = sort(labels.area)[end - 100]
    add_pop!(m, "big"; filter_measure = "area", filter_fun = "gt", filter_values = cut)
    add_pop!(m, "rest"; filter_measure = "area", filter_fun = "lte", filter_values = cut)
    save_pop_tree!(m, img)
    contacts!() = Cecelia.run_task_logged!(CellContacts(), img, "spatialAnalysis.cellContacts", vn,
        Dict{String,Any}("popsA" => ["$vn/rest"], "popsB" => ["$vn/big"], "maxContactDist" => 10.0); on_log = _ -> nothing)
    obs(path) = col_names(label_props(path); data_type = :obs)
    cells, tracks = img_label_props_path(img, vn), img_track_props_path(img, vn)
    has() = (any(contains(".cell.approach#"), obs(cells)), any(contains(".track.approachIndex#"), obs(tracks)))
    measure(force) = _tm_settings_run(img, vn; dims = "3D", forceRecompute = force)
    codes() = [f.code for f in read_qc(img, "tracking.track_measures", vn).findings]

    contacts!(); measure(true)
    @test has() == (true, true) && !("tracking.approach_old_scale" in codes())
    col = only(filter(contains(".track.approachIndex#"), obs(tracks)))
    before = _tm_settings_col(img, vn, col)
    # a new frame interval leaves the distances as they are
    merge!(img.meta, Dict("TimeIncrement" => 120.0, "TimeIncrementUnit" => "s"))
    measure(false)
    @test isequal(_tm_settings_col(img, vn, col), before)

    merge!(img.meta, Dict("PhysicalSizeX" => 2.0, "PhysicalSizeY" => 2.0, "PhysicalSizeZ" => 10.0))
    for force in (false, true)
        @test !haskey(measure(force), "cached")
        @test has() == (false, false) && "tracking.approach_old_scale" in codes()
        @test haskey(measure(false), "cached")          # nothing changed since
    end
    # contacts again: every axis doubled, so the ratio is what it was
    contacts!()
    @test !haskey(measure(false), "cached")
    after = _tm_settings_col(img, vn, col); ok = isfinite.(before)
    @test count(ok) > 20 && isapprox(after[ok], before[ok]; rtol = 1e-5)
    @test !("tracking.approach_old_scale" in codes())
end
