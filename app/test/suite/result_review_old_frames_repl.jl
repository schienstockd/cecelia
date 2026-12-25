# RESULT-REVIEW: result-6a619957
# A REPL script written while tracking took frames builds its chain with old keys only. The settings it
# leaves out ran at the old defaults, and must on a rebuilt, stamped chain too.
@testset "a chain rebuilt by an old script runs in frames throughout" begin
    proj = create_project!(name = "oldscript-$(rand(1000:9999))")
    make_chain(proj, "c", [chain_node("tracking.bayesian_track_measures"; id = "t",
                                      params = Dict{String,Any}("maxLost" => 3, "minTimepoints" => 4))])
    step = Cecelia.BayesianTracking()
    ran(params) = (p = Cecelia.resolve_params_unscoped(step, params; um_scale = 1.0);
                   q = Cecelia._at_interval(step, Cecelia.parse_bayesian_tracking_params(p), p, 2.0);
                   (q.maxSearchRadius, q.maxLost, q.minTimepoints, q.timeThresh))
    @test ran(only(load_chain_template(proj, "c").nodes).params) == (20.0, 3, 4, 5)
    # the same script calling the task itself
    @test ran(Dict{String,Any}("maxLost" => 3, "minTimepoints" => 4)) == (20.0, 3, 4, 5)
    rm(proj.root; recursive = true)
end
