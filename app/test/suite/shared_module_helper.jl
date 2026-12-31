# Two module files with a top-level helper or constant of the same name share it: which file's version a
# task gets depends on load order. A fork whose struct is renamed but whose edited helper is not would
# change the original task's numbers, under the original's name. Both are refused until one is renamed,
# as with a shared STRUCT (shared_task_struct.jl).

@testset "a helper or constant two modules define differently is refused" begin
    # the fork edits the helper (mean 4 → median 2)
    h = module_tag("_helper")
    with_module_files(
        "plugins/a/c/x.jl" => ("$h(x) = sum(x) / length(x)", "$h([1, 2, 9])"),
        "plugins/b/c/x.jl" => ("\"Fork.\"\nfunction $h(y)\n    sort(y)[2]\nend", "$h([1, 2, 9])")) do (a, b), cfg
        @test a.run() == 2                                  # the harm being refused
        for t in (a, b)
            @test all(s -> occursin(s, something(t.refusal(), "")), (h, a.path, b.path, "rename"))
            @test_throws ErrorException Cecelia._task_to_run(t.fn)
        end
        rm(b.path); load_custom_modules!(; dev_dir = cfg)
        @test a.refusal() isa String                        # the fork's code stays loaded until a restart
    end

    # …or a constant, alone or in a pair
    c = module_tag("_CUTOFF")
    for (one, two, value) in (("const $c = 10", "const $c = 20", c),
                              ("const $(c)a, $(c)b = 1, 10", "const $(c)a, $(c)b = 1, 20", "$(c)b"))
        with_module_files("plugins/a/c/x.jl" => (one, value), "plugins/b/c/x.jl" => (two, value)) do (a, b), _
            @test a.run() == 10 || occursin(c, something(a.refusal(), ""))
        end
    end
end

@testset "modules that share a name without sharing its code still run" begin
    # an identical copy (comments aside), and a method on argument types that never meet
    h1, h2 = module_tag("_helper"), module_tag("_other")
    with_module_files(
        "plugins/a/c/x.jl" => ("$h1(x) = x + 1\n$h2(x::Int) = 1", "$h1(1) + $h2(1)"),
        "plugins/b/c/x.jl" => ("# copied\n$h1(x) = x + 1\n$h2(x::String) = 2", "$h1(1) + $h2(\"\")")) do (a, b), _
        @test a.refusal() === nothing && a.run() == 3
        @test b.refusal() === nothing && b.run() == 4
    end
end

@testset "a module file moved and edited, then reloaded" begin
    h = module_tag("_helper")
    conflict(path) = Cecelia._definition_conflict((; path, plugin = nothing))
    # `old` is deleted before `new` loads: the same signature is `new`'s now, but a narrower one of the
    # deleted file still answers some of its calls
    for (oldsig, newsig, refused) in (("x", "x", false), ("x::Int", "x", true))
        with_module_files("m/old.jl" => ("$h$refused($oldsig) = 1", nothing)) do (old,), cfg
            rm(old.path)
            new = joinpath(dirname(old.path), "new.jl")
            write(new, "$h$refused($newsig) = 2\n")
            load_custom_modules!(; dev_dir = cfg)
            @test (conflict(new) !== nothing) == refused
        end
    end
end

@testset "the shipped example beside a fork of it with an edited helper" begin
    src = joinpath(@__DIR__, "..", "..", "..", "docs", "examples", "custom-modules", "customExamples", "trackContext.jl")
    defs = Cecelia._module_definitions(src)
    @test Set([:_trackctx_mean, :TrackContext, :_run_task]) ⊆ keys(defs)
    fork = joinpath(mktempdir(), "fork.jl")
    write(fork, replace(read(src, String), "NaN : mean(v)" => "NaN : maximum(v)", "TrackContext" => "TrackContextFork"))
    @test defs[:_trackctx_mean] != Cecelia._module_definitions(fork)[:_trackctx_mean]
end
