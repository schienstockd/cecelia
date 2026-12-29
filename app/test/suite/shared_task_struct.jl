# Two module files that define the SAME task struct share one Julia type, so the file loaded last
# supplies the methods for both — while the form and the run record name one of them. Running such a
# task is refused, with both files named (`custom_task_conflict_error`).

@testset "two modules defining one task struct are refused, not run with the other's code" begin
    tag(p) = "$(p)$(rand(100000:999999))"
    # one module file: a task `fn` on struct `T` whose run returns `who`
    function put(cfg, plugin, fn, T, who)
        d = joinpath(Cecelia.plugins_dir(cfg), plugin, "sharedCat"); mkpath(d)
        spec = joinpath(d, "x.json")
        write(spec, JSON3.write(Dict("fun_name" => fn, "label" => who, "resource_pool" => "cpu",
                                     "scope" => "image", "params" => [])))
        jl = joinpath(d, "x.jl")
        write(jl, """
            struct $T <: Cecelia.CciaTask end
            Cecelia.register_task!($(repr(fn)), $T(); spec = $(repr(spec)))
            Cecelia._run_task(::$T, img::Cecelia.CciaImage, params::Dict{String,Any}; kw...) =
                Dict{String,Any}("who" => $(repr(who)))
            """)
        jl
    end
    runs(fn) = Base.invokelatest(Cecelia._run_task, _task_from_fun_name(fn), CciaImage(uid = "i"),
                                 Dict{String,Any}())["who"]
    clean(cfg) = (rm(Cecelia.plugins_dir(cfg); recursive = true, force = true); load_custom_modules!(; dev_dir = cfg))

    # a fork beside the original: same task name, same struct
    cfg = mktempdir(); fn = tag("sharedCat.x"); T = tag("_SharedStruct")
    try
        orig = put(cfg, "alpha", fn, T, "alpha")
        load_custom_modules!(; dev_dir = cfg)
        @test custom_task_refusal(fn) === nothing && Cecelia._task_to_run(fn) isa CciaTask
        fork = put(cfg, "beta", fn, T, "beta")
        load_custom_modules!(; dev_dir = cfg)
        # the harm being refused: alpha holds the name, beta's code would run
        @test Cecelia._CUSTOM_TASK_SOURCE[fn].plugin == "alpha" && runs(fn) == "beta"
        msg = something(custom_task_refusal(fn), "")
        @test all(s -> occursin(s, msg), (orig, fork, T, "rename"))
        @test_throws ErrorException Cecelia._task_to_run(fn)
        lines = String[]
        @test Cecelia.execute_task(TaskRequest(; task_id = "t-shared", fun_name = fn, project_uid = "p",
                                               image_uid = "i"); on_log = l -> push!(lines, l)) === :failed
        @test any(contains("rename the struct"), lines)
        r = Cecelia._runner_submit(Vector{UInt8}(JSON3.write(Dict("taskId" => "t-shared", "funName" => fn,
                                                                  "projectUid" => "p", "imageUid" => "i"))))
        @test JSON3.read(r[2], Dict{String,Any})["ok"] === false
        # deleting the fork leaves its methods loaded: still refused until a restart
        rm(fork); load_custom_modules!(; dev_dir = cfg)
        @test runs(fn) == "beta" && custom_task_refusal(fn) isa String
    finally
        clean(cfg)
    end

    # different task names, one struct: both are refused
    cfg = mktempdir(); f1 = tag("sharedCat.a"); f2 = tag("sharedCat.b"); T = tag("_SharedStruct")
    try
        put(cfg, "alpha", f1, T, "alpha"); put(cfg, "beta", f2, T, "beta")
        load_custom_modules!(; dev_dir = cfg)
        @test custom_task_refusal(f1) isa String && custom_task_refusal(f2) isa String
    finally
        clean(cfg)
    end

    # a plugin directory renamed: the old file is gone when the new one registers, so it is one module
    cfg = mktempdir(); fn = tag("sharedCat.m"); T = tag("_SharedStruct")
    try
        put(cfg, "before", fn, T, "before"); load_custom_modules!(; dev_dir = cfg)
        rm(joinpath(Cecelia.plugins_dir(cfg), "before"); recursive = true)
        put(cfg, "after", fn, T, "after"); load_custom_modules!(; dev_dir = cfg)
        @test custom_task_refusal(fn) === nothing && runs(fn) == "after"
    finally
        clean(cfg)
    end
end

@testset "a module redefining a built-in's struct stops the built-in; reusing its type does not" begin
    # a throwaway type stands in for the built-in, so no real task's methods are replaced
    T = "_SharedBuiltin$(rand(100000:999999))"; bfn = "sharedCat.builtin$(rand(1000:9999))"
    cfg = mktempdir(); d = joinpath(cfg, "modules", "sharedCat"); mkpath(d)
    spec = joinpath(d, "x.json")
    write(spec, JSON3.write(Dict("fun_name" => "x", "label" => "x", "resource_pool" => "cpu",
                                 "scope" => "image", "params" => [])))
    src = """
        struct $T <: Cecelia.CciaTask end
        Cecelia._run_task(::$T, img::Cecelia.CciaImage, params::Dict{String,Any}; kw...) = nothing
        """
    base = joinpath(cfg, "builtin.jl"); write(base, src)
    Base.include(Cecelia, base)
    inst = Base.invokelatest(() -> getfield(Cecelia, Symbol(T))())
    Cecelia.register_builtin_task!(bfn, inst; spec = spec)
    reuse = "sharedCat.reuse$(rand(1000:9999))"; copyfn = "sharedCat.copy$(rand(1000:9999))"
    try
        write(joinpath(d, "reuse.jl"), "Cecelia.register_task!($(repr(reuse)), Cecelia.$T(); spec = $(repr(spec)))\n")
        load_custom_modules!(; dev_dir = cfg)
        @test custom_task_refusal(bfn) === nothing && custom_task_refusal(reuse) === nothing
        jl = joinpath(d, "tcopy.jl")
        write(jl, src * "Cecelia.register_task!($(repr(copyfn)), $T(); spec = $(repr(spec)))\n")
        load_custom_modules!(; dev_dir = cfg)
        for fn in (bfn, copyfn)
            msg = something(custom_task_refusal(fn), "")
            @test occursin(jl, msg) && occursin("built-in", msg)
        end
    finally
        rm(d; recursive = true, force = true); load_custom_modules!(; dev_dir = cfg)
        Cecelia._unregister_builtin_task!(bfn)
    end
end
