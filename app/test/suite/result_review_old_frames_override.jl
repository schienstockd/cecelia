# RESULT-REVIEW: result-c7911af8
# Overriding settings in minutes on a chain saved in frames changes those settings only: the radius and
# the time threshold nobody named keep running at the old defaults.
@testset "a run override in minutes moves only the settings it names" begin
    doc = Dict{String,Any}("name" => "c", "edges" => [], "startTargets" => ["t"], "umScaled" => true,
        "nodes" => [Dict{String,Any}("id" => "t", "fn" => "tracking.bayesian_track_measures",
                                     "params" => Dict{String,Any}("maxLost" => 3, "minTimepoints" => 5))])
    t = chain_template_from_raw(doc); n = only(t.nodes)
    step = Cecelia.BayesianTracking()
    ran(ov) = (p = Cecelia.resolve_params_unscoped(step, Cecelia._apply_overrides(n, Dict{String,Any}("t" => ov)); um_scale = 1.0);
               q = Cecelia._at_interval(step, Cecelia.parse_bayesian_tracking_params(p), p, 2.0);
               (q.maxSearchRadius, q.maxLost, q.minTimepoints, q.timeThresh))
    # 4 min = 2 intervals → 1 missed; 8 min = 4 intervals → 5 detections; 10 µm/min × 2 min
    @test ran(Dict{String,Any}("maxGapMin" => 4.0, "minDurationMin" => 8.0)) == (20.0, 1, 5, 5)
    @test ran(Dict{String,Any}("maxSpeed" => 30.0)) == (60.0, 3, 5, 5)
    @test ran(Dict{String,Any}("dims" => "2D")) == (20.0, 3, 5, 5)
    # nested under its section too, and the stored node is untouched
    stored = Dict{String,Any}("advanced" => Dict{String,Any}("timeThresh" => 7, "noiseInital" => 200))
    p = Cecelia._apply_overrides(stored, "t", Dict{String,Any}("t" => Dict{String,Any}("timeThreshMin" => 4.0)); task = step)
    @test p["advanced"] == Dict{String,Any}("noiseInital" => 200) && p["timeThreshMin"] == 4.0
    @test all(k -> p[k] == Cecelia.OLD_DEFAULT, ("maxLost", "minTimepoints", "maxSearchRadius"))
    @test stored["advanced"]["timeThresh"] == 7
    # a replay's override in minutes replaces a recorded one in frames
    @test Cecelia._merge_overrides(Dict("t" => Dict("maxLost" => 2, "dims" => "2D")), Dict("t" => Dict("maxGapMin" => 4.0)), t) ==
          Dict{String,Any}("t" => Dict{String,Any}("dims" => "2D", "maxGapMin" => 4.0))
end
