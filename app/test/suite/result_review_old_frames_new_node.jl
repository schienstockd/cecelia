# RESULT-REVIEW: result-3579dbef
# An override in frames (an old script's `maxLost`) on a chain in minutes changes that setting only.
@testset "a frames override on a node in minutes moves only the setting it names" begin
    n = only(chain_template_from_raw(Dict{String,Any}("name" => "c", "edges" => [], "startTargets" => ["t"],
        "umScaled" => true, "timeInMinutes" => true,
        "nodes" => [Dict{String,Any}("id" => "t", "fn" => "tracking.bayesian_track_measures", "params" => Dict{String,Any}())])).nodes)
    step = Cecelia.BayesianTracking()
    ran(ov) = (p = Cecelia.resolve_params_unscoped(step, Cecelia._apply_overrides(n, Dict{String,Any}("t" => ov)); um_scale = 1.0);
               q = Cecelia._at_interval(step, Cecelia.parse_bayesian_tracking_params(p), p, 2.0);
               (q.maxSearchRadius, q.maxLost, q.minTimepoints, q.timeThresh))
    @test ran(Dict{String,Any}()) == (160.0, 1, 3, 1)
    @test ran(Dict{String,Any}("maxLost" => 2)) == (160.0, 2, 3, 1)
    # an override of something else leaves the params, and the resume hash, alone
    @test Cecelia._apply_overrides(n, Dict{String,Any}("t" => Dict{String,Any}("dims" => "2D"))) == Dict{String,Any}("dims" => "2D")
end

# The same in reverse on an inline template, which no file read completes first.
@testset "a minutes override on an old script's inline node leaves its frames" begin
    n = chain_node("tracking.bayesian_track_measures"; id = "t", params = Dict{String,Any}("maxLost" => 3, "minTimepoints" => 5))
    p = Cecelia._apply_overrides(n, Dict{String,Any}("t" => Dict{String,Any}("maxGapMin" => 4.0)))
    @test p["maxGapMin"] == 4.0 && !haskey(p, "maxLost") && p["minTimepoints"] == 5
    @test p["timeThresh"] == p["maxSearchRadius"] == Cecelia.OLD_DEFAULT && !haskey(p, "maxSpeed")
end
