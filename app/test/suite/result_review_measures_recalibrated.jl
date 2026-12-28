# RESULT-REVIEW: result-556c3dc7
# A pixel size or frame interval corrected after measuring: with Force recompute off the speeds at the old
# scale were kept.
@testset "track measures: Force recompute off measures again after a calibration change" begin
    fx = fixture_for(:cells, :tracked, :real, Symbol("3d")); vn = fx.value_name
    img = _tm_settings_image(fx)          # track_measures_settings.jl
    speed() = _tm_settings_col(img, vn, "live.track.speed")
    cached() = haskey(_tm_settings_run(img, vn; dims = "3D", forceRecompute = false), "cached")
    @test !cached()
    @test cached()
    v = speed(); ok = isfinite.(v)
    merge!(img.meta, Dict("PhysicalSizeX" => 2.0, "PhysicalSizeY" => 2.0, "PhysicalSizeZ" => 10.0))
    @test !cached()
    @test isapprox(speed()[ok], 2 .* v[ok]; rtol = 1e-6)
    merge!(img.meta, Dict("TimeIncrement" => 120.0, "TimeIncrementUnit" => "s"))     # was 1 min per frame
    @test !cached()
    @test isapprox(speed()[ok], v[ok]; rtol = 1e-6)
    @test cached()
end
