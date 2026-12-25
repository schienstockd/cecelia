# A chain run record keeps every stored pass plus the order chips. The run made only the passes the
# chips list, so the history (settings, citations) must show only those, as a run-log row does.
@testset "a chain record's history leaves out a pass the order chips switched off" begin
    proj, imgs = _um_history_project("twoP" => 0.33)
    img = imgs["twoP"]
    pass(m) = Dict{String,Any}("model" => m, "matchAs" => "base", "cellDiameter" => 8)
    t = chain_template_from_raw(Dict{String,Any}("name" => "c", "edges" => [], "startTargets" => ["s"], "umScaled" => true,
        "nodes" => [Dict{String,Any}("id" => "s", "fn" => "segment.cellpose", "params" => Dict{String,Any}(
            "models" => Dict{String,Any}("0" => pass("cyto2"), "1" => pass("cpsam_v2")), "modelsOrder" => ["1"]))]))
    run_dir = joinpath(Cecelia._runs_dir(proj), "rid"); mkpath(run_dir)
    done = Dict(img.uid => Dict("s" => Cecelia.ImageNodeState(Cecelia.NODE_DONE, nothing, nothing, nothing)))
    Cecelia._save_run!(Cecelia.ChainRun("rid", "c", proj.uid, [img.uid], t, Cecelia._cache_template!(proj, t), done,
                                        time(), "", "", Dict{String,String}(), run_dir, ReentrantLock(),
                                        Dict{String,Base.Event}(), Dict{String,Bool}()))
    row = only(r for r in Cecelia._history_rows(proj, [img.uid]) if r.fn == "segment.cellpose")
    @test [m["model"] for m in values(row.params["models"])] == ["cpsam_v2"]
    @test row.group_keys == Dict("models" => ["1"])          # the entry it was filled from
    @test !haskey(row.params, "modelsOrder") && !haskey(row.params, "_groupKeys")
    @test Cecelia._hp_cite(row.fn, [row.params]) == "10.1038/s41592-026-03283-8"
    rm(proj.root; recursive = true)
end
