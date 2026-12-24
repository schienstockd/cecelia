# RESULT-REVIEW: result-f32469f4
# A chain node whose order chips drop pass "0" ran pass "1" with the later-pass starts for what the node
# left out. The chain suggested from that run record must replay with the same settings.
@testset "a chain suggested from a run record replays a reordered pass with the starts it ran with" begin
    proj, imgs = _um_history_project("twoP" => 0.33)
    img = imgs["twoP"]; task = Cecelia.CoastalSegment()
    for order in (["1"], ["1", "0"])
        t = chain_template_from_raw(Dict{String,Any}("name" => "c", "edges" => [], "startTargets" => ["s"], "umScaled" => true,
            "nodes" => [Dict{String,Any}("id" => "s", "fn" => "segment.coastal", "params" => Dict{String,Any}(
                "models" => Dict{String,Any}("0" => Dict{String,Any}("model" => "a"), "1" => Dict{String,Any}("model" => "b")),
                "modelsOrder" => order))]))
        run_dir = joinpath(Cecelia._runs_dir(proj), "rid"); mkpath(run_dir)
        done = Dict(img.uid => Dict("s" => Cecelia.ImageNodeState(Cecelia.NODE_DONE, nothing, nothing, nothing)))
        Cecelia._save_run!(Cecelia.ChainRun("rid", "c", proj.uid, [img.uid], t, Cecelia._cache_template!(proj, t), done,
                                            time(), "", "", Dict{String,String}(), run_dir, ReentrantLock(),
                                            Dict{String,Base.Event}(), Dict{String,Bool}()))
        ran = Cecelia.resolve_run_params(task, t.nodes[1].params, img)["models"]
        node = only(n for n in chain_from_history(proj, [img.uid])["template"]["nodes"] if n["fn"] == "segment.coastal")
        replay = Cecelia.resolve_run_params(task, Dict{String,Any}(node["params"]), img)["models"]
        @test ran["0"]["model"] == "b"
        @test ran["0"]["seedSize"] == 2.65                 # a later pass's start, not the first's 4
        @test replay == ran
    end
    rm(proj.root; recursive = true)
end
