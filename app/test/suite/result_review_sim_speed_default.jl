# RESULT-REVIEW: result-c655b91e
# A speed belongs to the cells, not the pixel size (TIME_PARAMS_PLAN Decision 4): the default radius of a
# NEW run is the same µm (above the minimum radius) on super-resolution and 2P data at one interval, while a radius saved, or left
# at its default, before the change keeps the image-scaled value it ran with.
@testset "the default search radius is a speed; a saved one keeps its image-scaled radius" begin
    t = Cecelia.BayesianTracking()
    radius(params, scale, ts = 0.25) = (p = Cecelia.resolve_params_unscoped(t, params; um_scale = scale);
                             Cecelia._at_interval(t, Cecelia.parse_bayesian_tracking_params(p), p, ts).maxSearchRadius)
    @test radius(Dict{String,Any}(), 0.1) == radius(Dict{String,Any}(), 1.0) == 20.0
    # …until the minimum radius, a length, decides: 80 µm/min × 2 s = 2.67 µm, under 5 µm on 2P only
    @test radius(Dict{String,Any}(), 0.1, 2 / 60) ≈ 80 * 2 / 60 && radius(Dict{String,Any}(), 1.0, 2 / 60) == 5.0
    @test radius(Dict{String,Any}("maxSearchRadius" => Cecelia.OLD_DEFAULT), 0.1) == 2.0
    @test radius(Dict{String,Any}("maxSearchRadius" => 2.0), 1.0) == 2.0
end
