# RESULT-REVIEW: result-9513d329
# A chain run record stores a section's values nested, as the whiteboard saved them. The history reads
# the time threshold the run used, not the old default beside it.
@testset "a chain record's nested frame setting is the one its history reports" begin
    proj, imgs = _um_history_project("twoP" => 0.33)
    img = imgs["twoP"]
    t = chain_template_from_raw(Dict{String,Any}("name" => "c", "edges" => [], "startTargets" => ["t"], "umScaled" => true,
        "nodes" => [Dict{String,Any}("id" => "t", "fn" => "tracking.bayesian_track_measures", "params" => Dict{String,Any}(
            "maxLost" => 2, "minTimepoints" => 5, "advanced" => Dict{String,Any}("timeThresh" => 9)))]))
    run_dir = joinpath(Cecelia._runs_dir(proj), "rid"); mkpath(run_dir)
    done = Dict(img.uid => Dict("t" => Cecelia.ImageNodeState(Cecelia.NODE_DONE, nothing, nothing, nothing)))
    Cecelia._save_run!(Cecelia.ChainRun("rid", "c", proj.uid, [img.uid], t, Cecelia._cache_template!(proj, t), done,
                                        time(), "", "", Dict{String,String}(), run_dir, ReentrantLock(),
                                        Dict{String,Base.Event}(), Dict{String,Bool}()))
    row = only(r for r in Cecelia._history_rows(proj, [img.uid]) if r.fn == "tracking.bayesian_track_measures")
    @test row.params["timeThresh"] == 9 && row.params["maxLost"] == 2
    @test row.params["maxSearchRadius"] == 20            # left out: the old default, as this image ran it
    rm(proj.root; recursive = true)
end
