# RESULT-REVIEW: result-fdb64f77
# A chain run's record holds only what its nodes set: a method that ran at its default is cited all the same. A run
# log is stamped with every default, so there a missing setting is one the run predates.
@testset "a chain record's row cites the methods its step ran at their defaults" begin
    proj = create_project!(name = "chain-cite-$(rand(1000:9999))")
    s = add_set!(proj; name = "s")
    a, b = add_image!(s; name = "a"), add_image!(s; name = "b")
    function record!(rid, fn, params, uids, at)
        t = chain_template_from_raw(Dict{String,Any}("name" => rid, "edges" => [], "startTargets" => ["s"], "umScaled" => true,
            "nodes" => [Dict{String,Any}("id" => "s", "fn" => fn, "params" => params)]))
        dir = joinpath(Cecelia._runs_dir(proj), rid); mkpath(dir)
        done = Dict(u => Dict("s" => Cecelia.ImageNodeState(Cecelia.NODE_DONE, nothing, nothing, nothing)) for u in uids)
        Cecelia._save_run!(Cecelia.ChainRun(rid, rid, proj.uid, uids, t, Cecelia._cache_template!(proj, t), done, at, "", "",
                                            Dict{String,String}(), dir, ReentrantLock(), Dict{String,Base.Event}(), Dict{String,Bool}()))
    end
    row(fn, uids) = only(r for r in history_params_table(proj, uids) if r["task"] == fn)
    now_ = datetime2unix(DateTime(2026, 12, 20))
    record!("d", "cleanupImages.driftCorrect", Dict{String,Any}("driftChannel" => ["SHG"]), [a.uid], now_)
    @test row("cleanupImages.driftCorrect", [a.uid])["cite"] == "10.7717/peerj.453"
    region = Dict{String,Any}("basisPops" => ["B/a"], "valueNameSuffix" => "r")
    record!("r", "clustRegions.cluster", region, [a.uid], now_)
    cite = row("clustRegions.cluster", [a.uid])["cite"]
    @test all(d -> occursin(d, cite), ("10.1038/s41598-019-41695-z", "10.1186/s13059-017-1382-0", "10.2307/1934352"))
    # a citation's `from`, in the table itself (a board's parameter CSV reads it): local diversity came with 0.2.14
    old = merge(Cecelia._spec_field_by_key(Cecelia._fn_specs("clustRegions.cluster"), "default"), region)
    log!(img, fn, p, v) = write(Cecelia.run_log_path(img._dir), JSON3.write([Dict{String,Any}("taskId" => "x", "fun" => fn,
        "status" => "done", "at" => "2026-12-21T12:00:00", "params" => p, "ceceliaVersion" => v)]))
    log!(b, "clustRegions.cluster", old, "0.2.13")
    @test !occursin("10.2307/1934352", row("clustRegions.cluster", [b.uid])["cite"])
    log!(b, "clustRegions.cluster", old, "0.2.14")
    @test occursin("10.2307/1934352", row("clustRegions.cluster", [b.uid])["cite"])
    # one image known by a chain record, one by its log, neither with Cellpose's threshold: both ran it at 0
    pass = Dict{String,Any}("0" => merge(Cecelia._hp_entry_defaults(Cecelia._history_param_defaults("segment.cellpose")["models"], 0),
                                         Dict{String,Any}("model" => "cyto2")))
    delete!(pass["0"], "cellprobThreshold")
    record!("c", "segment.cellpose", Dict{String,Any}("models" => pass, "outputValueName" => "S"), [a.uid], now_)
    log!(b, "segment.cellpose", Dict{String,Any}("models" => pass, "outputValueName" => "S"), "0.2.14")
    @test !occursin("cellprobThreshold", row("segment.cellpose", [a.uid, b.uid])["conflicts"])
    rm(proj.root; recursive = true)
end
