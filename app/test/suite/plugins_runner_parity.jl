# The API process and the detached task runner must agree on WHICH handler a custom fun_name runs,
# and neither may delete a plugin's files under work it still has to do.
#
# The runner outlives backend restarts and loads modules one reload at a time, while a restarted API
# process loads everything fresh. Every testset here is one way the two drifted apart with no error:
# a clash winner chosen by load history, an updated module the runner kept the old handler for, and a
# plugin deleted or replaced under a running chain or task. See docs/RUNNER.md, docs/CUSTOM_MODULES.md.

@testset "fun_name clash: the winner is the earlier path, whatever the load order" begin
    cfg  = mktempdir()
    mods = joinpath(cfg, "modules")
    spec = joinpath(mods, "spec.json"); mkpath(mods)
    write(spec, JSON3.write(Dict("fun_name" => "x", "label" => "x",
                                 "resource_pool" => "cpu", "scope" => "image", "params" => [])))
    alpha = joinpath(mods, "plugins", "alpha", "cat", "x.jl")
    zeta  = joinpath(mods, "plugins", "zeta",  "cat", "x.jl")
    for p in (alpha, zeta); mkpath(dirname(p)); write(p, "# placeholder\n"); end
    function _as(fn, path, plugin, task)
        Cecelia._LOADING_SOURCE[] = (; path, tier = Cecelia.TIER_PLUGIN, plugin)
        try register_task!(fn, task; spec = spec) finally Cecelia._LOADING_SOURCE[] = nothing end
    end
    # A fresh process loads path-sorted: alpha, then zeta.
    fresh = "parity.fresh$(rand(1000:9999))"
    _as(fresh, alpha, "alpha", _TestCustomTask())
    _as(fresh, zeta,  "zeta",  _TestCustomTask2())
    @test _task_from_fun_name(fresh) isa _TestCustomTask
    # A long-lived runner that loaded zeta first and alpha on a later reload must agree.
    longlived = "parity.long$(rand(1000:9999))"
    _as(longlived, zeta,  "zeta",  _TestCustomTask2())
    _as(longlived, alpha, "alpha", _TestCustomTask())
    @test _task_from_fun_name(longlived) isa _TestCustomTask
    # …and the clash list names zeta as the loser, alpha as the winner — no stale record of alpha losing.
    c = filter(c -> c.funName == longlived, custom_task_clashes())
    @test length(c) == 1 && only(c).path == zeta && only(c).winner == alpha
    for fn in (fresh, longlived); Cecelia._unregister_task!(fn); end
end

@testset "a name taken over by a later-loaded file is attributed to its new owner" begin
    # The loader used to attribute names by diffing the registry around an `include`, so a takeover
    # (no new key) stayed attributed to the loser: deleting the LOSER then unregistered the winner.
    cfg  = mktempdir()
    fn   = "parityOwn.x$(rand(1000:9999))"
    spec = joinpath(cfg, "modules", "spec.json"); mkpath(dirname(spec))
    write(spec, JSON3.write(Dict("fun_name" => fn, "label" => "x",
                                 "resource_pool" => "cpu", "scope" => "image", "params" => [])))
    module_src(T) = """
        struct $T <: Cecelia.CciaTask end
        Cecelia.register_task!($(repr(fn)), $T(); spec = $(repr(spec)))
        """
    zeta  = joinpath(Cecelia.plugins_dir(cfg), "zeta", "cat", "x.jl")
    alpha = joinpath(Cecelia.plugins_dir(cfg), "alpha", "cat", "x.jl")
    T1 = "_ParityZeta$(rand(1000:9999))"; T2 = "_ParityAlpha$(rand(1000:9999))"
    mkpath(dirname(zeta)); write(zeta, module_src(T1))
    load_custom_modules!(; dev_dir = cfg)                     # the runner starts with zeta only
    mkpath(dirname(alpha)); write(alpha, module_src(T2))
    load_custom_modules!(; dev_dir = cfg)                     # alpha arrives on a later reload
    @test nameof(typeof(_task_from_fun_name(fn))) == Symbol(T2)
    rep = Dict(m.path => m.funNames for m in custom_modules_report())
    @test rep[alpha] == [fn] && isempty(rep[zeta])
    rm(zeta); load_custom_modules!(; dev_dir = cfg)           # deleting the loser keeps the winner
    @test nameof(typeof(_task_from_fun_name(fn))) == Symbol(T2)
    rm(alpha); load_custom_modules!(; dev_dir = cfg)          # deleting the winner drops it
    @test_throws Exception _task_from_fun_name(fn)
end

@testset "a module updated after loading is refused at dispatch, not run with its old handler" begin
    cfg  = mktempdir()
    fn   = "parityStale.x$(rand(1000:9999))"
    T    = "_ParityStale$(rand(1000:9999))"
    dir  = joinpath(cfg, "modules", "parityStale"); mkpath(dir)
    spec = joinpath(dir, "x.json")
    write(spec, JSON3.write(Dict("fun_name" => fn, "label" => "x",
                                 "resource_pool" => "cpu", "scope" => "image", "params" => [])))
    jl = joinpath(dir, "x.jl")
    write(jl, """
        struct $T <: Cecelia.CciaTask end
        Cecelia.register_task!($(repr(fn)), $T(); spec = $(repr(spec)))
        """)
    # A custom COMPOSITE whose one step is that task: the composite's own file is not stale, its step is.
    cfn   = "parityStale.c$(rand(1000:9999))"
    cspec = joinpath(dir, "c.json")
    write(cspec, JSON3.write(Dict("fun_name" => cfn, "label" => "c", "resource_pool" => "cpu",
                                  "scope" => "set", "composite" => [fn])))
    cjl = joinpath(dir, "c.jl")
    write(cjl, "Cecelia.register_task!($(repr(cfn)), Cecelia.CompositeTask($(repr(cfn))); spec = $(repr(cspec)))\n")
    try
        load_custom_modules!(; dev_dir = cfg)
        @test custom_task_stale_error(fn) === nothing
        @test Cecelia._task_to_run(fn) isa CciaTask
        @test jl ∉ custom_modules_stale()
        # The plugin is updated in place (wind the recorded mtime back — see the STALE testset in
        # plugins.jl for why not the file's forward).
        Cecelia._CUSTOM_MODULES_MTIME[jl] -= 5
        msg = custom_task_stale_error(fn)
        @test msg isa String && occursin(fn, msg) && occursin("restart", msg)
        @test jl ∈ custom_modules_stale()                     # what the runner reports on reload
        @test_throws ErrorException Cecelia._task_to_run(fn)
        @test _task_from_fun_name(fn) isa CciaTask            # the form/spec side is unaffected
        # execute_task fails with the reason instead of running the old handler.
        lines = String[]; statuses = String[]
        st = Cecelia.execute_task(TaskRequest(; task_id = "t-stale", fun_name = fn, project_uid = "p",
                                              image_uid = "i");
                                  on_log = l -> push!(lines, l), on_status = (s, _, _, _) -> push!(statuses, s))
        @test st === :failed && statuses == ["failed"]
        @test any(l -> occursin("restart", l) && occursin(fn, l), lines)
        # The runner refuses it at submit, so the API server runs it with ITS (current) handler.
        r = Cecelia._runner_submit(Vector{UInt8}(JSON3.write(Dict("taskId" => "t-stale", "funName" => fn,
                                                                  "projectUid" => "p", "imageUid" => "i"))))
        body = JSON3.read(r[2], Dict{String,Any})          # `_json` → (status, body)
        @test r[1] == 200 && body["ok"] === false && occursin("restart", body["error"])
        # …and reports it on reload, which a fresh one does not.
        rr = JSON3.read(Cecelia._runner_modules_reload()[2], Dict{String,Any})
        @test jl in rr["stale"]
        # A composite runs each step's handler itself — a stale step is refused there too.
        clines = String[]
        @test Cecelia._run_task(Cecelia.CompositeTask(cfn), CciaImage[], Dict{String,Any}();
                                on_log = l -> push!(clines, l)) === nothing
        @test any(l -> occursin("restart", l), clines)
        # A parked manual step continued from disk runs the task's own check code — refused too.
        proj = create_project!(name = "parity-stale-$(rand(1000:9999))")
        try
            tpl = ChainTemplate("parity", [ChainNode(id = "n1", fn = fn, params = Dict{String,Any}())], ChainEdge[])
            st1 = Dict("img" => Dict("n1" => Cecelia.ImageNodeState()))
            st1["img"]["n1"].status = NODE_WAITING
            run = Cecelia.ChainRun("ridst", "parity", proj.uid, ["img"], tpl, Cecelia._cache_template!(proj, tpl), st1, time(), "", "",
                                   joinpath(Cecelia._runs_dir(proj), "ridst"), ReentrantLock(),
                                   Dict{String,Channel{Nothing}}(), Dict{String,Channel{Nothing}}())
            Cecelia._save_run!(run)
            err = try Cecelia.continue_parked_on_disk!(proj, "ridst", "n1"); "" catch e sprint(showerror, e) end
            @test occursin("restart", err)
        finally
            rm(proj.root; recursive = true, force = true)
        end
    finally
        rm(jl; force = true); rm(cjl; force = true); load_custom_modules!(; dev_dir = cfg)
    end
end

# A ChainRun held in memory — `active_chain_funs` reads only its template and node states.
function _parity_chain_run(fns::Vector{String}; status = NODE_PENDING)
    nodes = [ChainNode(id = "n$i", fn = f, params = Dict{String,Any}()) for (i, f) in enumerate(fns)]
    edges = [ChainEdge("n$(i-1)", "n$i") for i in 2:length(fns)]
    tpl   = ChainTemplate("parity", nodes, edges)
    states = Dict("img" => Dict(n.id => Cecelia.ImageNodeState() for n in nodes))
    for n in nodes; states["img"][n.id].status = status; end
    Cecelia.ChainRun("rid-$(rand(1000:9999))", "parity", "p", ["img"], tpl, "hash", states, time(), "", "",
                     mktempdir(), ReentrantLock(), Dict{String,Channel{Nothing}}(), Dict{String,Channel{Nothing}}())
end

@testset "a running chain's unreached steps hold their fun_names" begin
    run = _parity_chain_run(["importImages.remove", "parityChain.later"])
    run.image_states["img"]["n1"].status = NODE_RUNNING
    Cecelia._register_active_chain!(run)
    try
        @test "parityChain.later" in Cecelia.active_chain_funs()          # not submitted yet, still held
        @test Cecelia.plugin_busy_funs(["parityChain.later", "other.x"]) == ["parityChain.later"]
        # The runner serves it, so the API process can ask before removing a plugin.
        resp = Cecelia._runner_handler(Cecelia.HTTP.Request("GET", "/chains"), UInt8[])
        @test "parityChain.later" in JSON3.read(resp[2], Dict{String,Any})["funs"]
        # A step settled on every image no longer holds its name.
        run.image_states["img"]["n2"].status = NODE_DONE
        @test "parityChain.later" ∉ Cecelia.active_chain_funs()
    finally
        Cecelia._unregister_active_chain!(run)
    end
    @test isempty(filter(==("parityChain.later"), Cecelia.active_chain_funs()))
end

@testset "a plugin is not removed or replaced while a chain still has to run its task" begin
    cfg = mktempdir()
    res = Cecelia.plugin_install_local!("ccia-importTracks"; dev_dir = cfg)
    @test res.ok
    mine = Cecelia.plugin_fun_names("ccia-importTracks"; dev_dir = cfg)
    @test "tracking.importCsvTracks" in mine
    run = _parity_chain_run(["importImages.remove", "tracking.importCsvTracks"])
    Cecelia._register_active_chain!(run)
    try
        # remove refuses…
        rm_res = Cecelia.plugin_remove!("ccia-importTracks"; dev_dir = cfg)
        @test !rm_res.ok && occursin("still running", rm_res.error) && isdir(res.dir)
        # …and so does an UPDATE, which deletes the same folder.
        marker = joinpath(res.dir, "marker.txt"); write(marker, "old")
        up = Cecelia.plugin_install_local!("ccia-importTracks"; dev_dir = cfg,
                                           busy_funs = Cecelia.plugin_busy_funs)
        @test !up.ok && occursin("still running", up.error)
        @test isfile(marker)                                  # the folder was left alone
    finally
        Cecelia._unregister_active_chain!(run)
    end
    up = Cecelia.plugin_install_local!("ccia-importTracks"; dev_dir = cfg, busy_funs = Cecelia.plugin_busy_funs)
    @test up.ok && !isfile(joinpath(res.dir, "marker.txt"))   # idle → replaced
end

@testset "a plugin whose helper file changed is stale, not only its registering file" begin
    # Every `.jl` in a plugin is `include`d, so a helper that registers nothing is still the task's code.
    cfg  = mktempdir()
    fn   = "parityHelper.x$(rand(1000:9999))"
    T    = "_ParityHelper$(rand(1000:9999))"
    pdir = joinpath(Cecelia.plugins_dir(cfg), "helperPlug")
    cat  = joinpath(pdir, "parityHelper"); mkpath(cat)
    write(joinpath(pdir, Cecelia.PLUGIN_MANIFEST), JSON3.write(Dict("name" => "helperPlug")))
    spec = joinpath(cat, "x.json")
    write(spec, JSON3.write(Dict("fun_name" => fn, "label" => "x",
                                 "resource_pool" => "cpu", "scope" => "image", "params" => [])))
    helper = joinpath(cat, "a_helper.jl")
    write(helper, "_parity_helper_$(rand(1000:9999))() = 1\n")
    jl = joinpath(cat, "x.jl")
    write(jl, """
        struct $T <: Cecelia.CciaTask end
        Cecelia.register_task!($(repr(fn)), $T(); spec = $(repr(spec)))
        """)
    try
        load_custom_modules!(; dev_dir = cfg)
        @test custom_task_stale_error(fn) === nothing
        Cecelia._CUSTOM_MODULES_MTIME[helper] -= 5                 # only the helper changed
        msg = custom_task_stale_error(fn)
        @test msg isa String && occursin("a_helper.jl", msg)
        @test_throws ErrorException Cecelia._task_to_run(fn)
    finally
        rm(pdir; recursive = true, force = true); load_custom_modules!(; dev_dir = cfg)
    end
end

@testset "clash winner: a plugin name that prefixes another wins, as the form resolver picks" begin
    # `plugins/ccia/` vs `plugins/ccia-x/`: as strings '-' < '/' puts ccia-x first, but the form
    # (`user_task_specs`) walks directory levels in order and takes ccia. Dispatch must agree.
    cfg = mktempdir()
    fn  = "parityPrefix.x$(rand(1000:9999))"
    for p in ("ccia", "ccia-x")
        d = joinpath(Cecelia.plugins_dir(cfg), p, "parityPrefix"); mkpath(d)
        write(joinpath(Cecelia.plugins_dir(cfg), p, Cecelia.PLUGIN_MANIFEST), JSON3.write(Dict("name" => p)))
        write(joinpath(d, "x.json"), JSON3.write(Dict("fun_name" => fn, "label" => p,
                                     "resource_pool" => "cpu", "scope" => "image", "params" => [])))
        T = "_ParityPrefix_$(replace(p, "-" => "_"))$(rand(1000:9999))"
        write(joinpath(d, "x.jl"), """
            struct $T <: Cecelia.CciaTask end
            Cecelia.register_task!($(repr(fn)), $T(); spec = $(repr(joinpath(d, "x.json"))))
            """)
    end
    try
        load_custom_modules!(; dev_dir = cfg)
        form = only(filter(e -> e.fun_name == fn, Cecelia.user_task_specs(; dev_dir = cfg)))
        @test form.plugin == "ccia"
        @test Cecelia._CUSTOM_TASK_SOURCE[fn].plugin == "ccia"
    finally
        rm(Cecelia.plugins_dir(cfg); recursive = true, force = true); load_custom_modules!(; dev_dir = cfg)
    end
end
