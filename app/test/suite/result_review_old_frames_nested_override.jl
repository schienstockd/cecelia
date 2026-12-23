# RESULT-REVIEW: result-81912702
# An override nested under its section, as the whiteboard stores one, sets the time threshold: no flat
# value the merge wrote (or the node held) wins over it.
@testset "a time override nested in its section is what runs" begin
    step = Cecelia.BayesianTracking()
    ran(node, ov) = (p = Cecelia._apply_overrides(Dict{String,Any}(node), "t", Dict{String,Any}("t" => Dict{String,Any}(ov)); task = step);
                     p = Cecelia.resolve_params_unscoped(step, p; um_scale = 1.0);
                     q = Cecelia._at_interval(step, Cecelia.parse_bayesian_tracking_params(p), p, 0.25);
                     (q.maxSearchRadius, q.maxLost, q.minTimepoints, q.timeThresh))
    minutes = ["advanced" => Dict{String,Any}("timeThreshMin" => 4.0)]
    frames  = ["advanced" => Dict{String,Any}("timeThresh" => 9)]
    # 4 min at 15 s = 16 frames; everything else at its default
    @test ran([], minutes) == (20.0, 3, 5, 16)
    @test ran(["maxLost" => 3], frames) == (20.0, 3, 5, 9)
    @test ran([], frames) == (20.0, 3, 5, 9)
    for held in ("timeThreshMin" => 2.0, "timeThresh" => 7)
        @test ran([held], minutes) == (20.0, 3, 5, 16)
        @test ran([held], frames) == (20.0, 3, 5, 9)
    end
end
