# RESULT-REVIEW: result-0dd5009f
# A chain saved in frames left its µm radius and Advanced time threshold out (the whiteboard does not
# store them). They ran at the defaults of the time — 20 µm (× the image's µm factor) and 5 frames —
# and must still, not at today's minutes defaults beside the stored frames.

_of_doc(params; kw...) = Dict{String,Any}("name" => "c", "edges" => [], "startTargets" => ["t"], "umScaled" => true,
    "nodes" => [Dict{String,Any}("id" => "t", "fn" => "tracking.bayesian_track_measures", "params" => params)],
    (string(k) => v for (k, v) in kw)...)
# what btrack gets for `params` on an image `ts` min/frame apart, at µm factor `scale`
function _of_ran(params, ts; scale = 1.0)
    p = Cecelia.resolve_params_unscoped(Cecelia._task_from_fun_name("tracking.bayesian_track_measures"), params; um_scale = scale)
    q = Cecelia._at_interval(Cecelia.BayesianTracking(), Cecelia.parse_bayesian_tracking_params(p), p, ts)
    (q.maxSearchRadius, q.maxLost, q.minTimepoints, q.timeThresh)
end
_of_node(doc) = only(chain_template_from_raw(doc).nodes)

@testset "a chain saved in frames runs the settings it left out at their old defaults" begin
    n = _of_node(_of_doc(Dict{String,Any}("maxLost" => 3, "minTimepoints" => 5)))
    @test _of_ran(n.params, 2.0) == (20.0, 3, 5, 5)
    @test _of_ran(n.params, 2.0; scale = 0.1)[1] == 2.0           # the old radius default scaled with the image
    # a node that stored none of them ran all four at the old defaults too
    @test _of_ran(_of_node(_of_doc(Dict{String,Any}("distThresh" => 8))).params, 2.0) == (20.0, 3, 5, 5)
    # a chain written since is in minutes, and one from before µm defaults scaled keeps its ×1 radius
    @test _of_ran(_of_node(_of_doc(Dict{String,Any}(); timeInMinutes = true)).params, 2.0) == (160.0, 1, 3, 1)
    @test _of_ran(_of_node(_of_doc(Dict{String,Any}("maxLost" => 3); umScaled = false)).params, 2.0; scale = 0.1)[1] == 20.0
    # written out and read back (the run cache), it is the same chain
    t = chain_template_from_raw(_of_doc(Dict{String,Any}("maxLost" => 3)))
    @test only(chain_template_from_raw(JSON3.read(Cecelia._template_json(t))).nodes).params == only(t.nodes).params
    # a step finished before the change is not re-run by a resume: same resume hash
    @test Cecelia._params_hash(n.params) == Cecelia._params_hash(Dict{String,Any}("maxLost" => 3, "minTimepoints" => 5))
    # no image in hand: the image-scaled default is left out, not stated at ×1, nor replaced by a speed
    p = Cecelia.resolve_params_unscoped(Cecelia.BayesianTracking(), n.params; um_scale = nothing)
    @test !haskey(p, "maxSearchRadius") && !haskey(p, "maxSpeed") && p["timeThresh"] == 5
    @test begin validate_params(Cecelia.BayesianTracking(), merge(n.params, Dict{String,Any}("popsToTrack" => []))); true end
end

@testset "a node added in minutes to a chain saved in frames stays in minutes" begin
    n = _of_node(_of_doc(Dict{String,Any}("maxSpeed" => 80, "maxGapMin" => 1, "minDurationMin" => 1)))
    @test _of_ran(n.params, 2.0) == (160.0, 1, 3, 1)
end
