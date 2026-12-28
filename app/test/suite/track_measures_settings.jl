# What `tracking.track_measures` does with its settings: Force recompute off after a settings change, and
# approach measures beside motility measured in 2D.

# a temp image holding the real tracked movie's cell table
function _tm_settings_image(fx)
    vn = fx.value_name
    img = CciaImage(uid = fx.uid, dir = mktempdir())
    mkpath(img_label_props_dir(img))
    cp(fixture_table(fx), joinpath(img_label_props_dir(img), "$vn.h5ad"))
    img.label_props[vn] = "$vn.h5ad"; img.label_props["_active"] = vn
    img.meta["PhysicalSizeZ"] = 5.0
    img
end
_tm_settings_run(img, vn; kw...) = Cecelia._run_task(Cecelia.TrackMeasures(), img,
    merge(Dict{String,Any}("valueName" => vn), Dict{String,Any}(string(k) => v for (k, v) in kw)); on_log = _ -> nothing)
_tm_settings_col(img, vn, col) =
    sort!(label_props(img_track_props_path(img, vn)) |> select_cols([col]) |> as_df, :label)[!, col]

@testset "track measures: Force recompute off reuses only the same settings" begin
    fx = fixture_for(:cells, :tracked, :real, Symbol("3d")); vn = fx.value_name
    img = _tm_settings_image(fx)
    speed() = _tm_settings_col(img, vn, "live.track.speed")
    cached(; kw...) = get(_tm_settings_run(img, vn; forceRecompute = false, kw...), "cached", false)

    @test !cached(dims = "3D")                     # measures on disk, but no record of their settings
    v3 = speed()
    @test cached(dims = "3D")
    @test !cached(dims = "2D")                     # Motion dimensions changed
    v2 = speed()
    @test !isequal(v2, v3)
    @test read_qc(img, "tracking.track_measures", vn).metrics.motionDims == 2
    @test cached(dims = "2D") && isequal(speed(), v2)
    @test cached(dims = "auto")                    # auto resolves to 2D at this Z step
    @test !cached(dims = "2D", windowMinutes = 5.0)   # Window changed, then switched off
    @test cached(dims = "2D", windowMinutes = 5.0)
    @test !cached(dims = "2D")
    # a run that stopped before it banked its QC leaves settings unknown
    rm(qc_path(img, "tracking.track_measures", vn))
    @test !cached(dims = "2D")
    # a contacts run measures a target, and later measures it again, which drops the approach columns
    path = img_label_props_path(img, vn)
    lab = (label_props(path) |> select_cols(["track_id"]) |> as_df).label
    for k in (1, 2)
        label_props(path) |> add_obs(DataFrame("label" => lab, "live.cell.min_distance#T" => k .* Float64.(lab))) |> save!
        Cecelia.drop_stale_approach!(img, vn, "live", ["T"])
        @test !cached(dims = "2D")
        @test any(isfinite, _tm_settings_col(img, vn, "live.track.approachIndex#T"))
        @test cached(dims = "2D")
    end
end

@testset "track measures: the approach index divides a 3D distance by the 3D path" begin
    fx = fixture_for(:cells, :tracked, :real, Symbol("3d")); vn = fx.value_name
    img = _tm_settings_image(fx)
    path = img_label_props_path(img, vn)
    cells = label_props(path) |> select_cols(["centroid_z", "centroid_t", "track_id"]) |> as_df
    # a target plane far above the stack: the distance changes along Z only
    cells.d = 1000.0 .- 5.0 .* cells.centroid_z
    label_props(path) |> add_obs(DataFrame("label" => cells.label, "live.cell.min_distance#T" => cells.d)) |> save!

    index(dims) = (_tm_settings_run(img, vn; dims); _tm_settings_col(img, vn, "live.track.approachIndex#T"))
    in3d = index("3D")
    len3d = _tm_settings_col(img, vn, "live.track.trackLength")
    tids = sort!(label_props(img_track_props_path(img, vn)) |> select_cols(["live.track.trackLength"]) |> as_df, :label).label
    want = map(tids, len3d) do id, len
        t = sort(cells[isequal.(cells.track_id, id), :], :centroid_t)
        (t.d[1] - t.d[end]) / len
    end
    ok = isfinite.(want)
    @test count(ok) > 20 && maximum(abs, want[ok]) > 0.05
    @test isapprox(in3d[ok], want[ok]; rtol = 1e-6)      # Float32 on disk
    in2d = index("2D")
    @test _tm_settings_col(img, vn, "live.track.trackLength") != len3d      # motility is in the plane …
    @test isapprox(in2d[ok], want[ok]; rtol = 1e-6)                         # … the index is not
end
