# RESULT-REVIEW: result-b8e2bc5b
#
# A copied helper or constant with the same text that names its own folder (`@__DIR__`): the copy's folder
# is another one, so the original would read the fork's templates or run the fork's script.
@testset "an identical helper that reads its own folder is refused" begin
    n = module_tag("_dir")
    for (code, value) in (("$n() = joinpath(@__DIR__, \"x_run.py\")", "$n()"),
                          ("const $n = joinpath(@__DIR__, \"x_run.py\")", n),
                          ("$n() = @__FILE__", "$n()"))
        name = module_tag(n)                                # its own name in each round
        code, value = replace(code, n => name), replace(value, n => name)
        with_module_files("plugins/a/c/x.jl" => (code, value), "plugins/b/c/x.jl" => (code, value)) do (a, b), _
            @test startswith(a.run(), dirname(a.path)) || occursin(name, something(a.refusal(), ""))
            @test startswith(b.run(), dirname(b.path)) || occursin(name, something(b.refusal(), ""))
        end
    end
    # two files of one folder mean the same folder, and a task's own `_run_task` may name it
    h = module_tag("_dir"); code = "$h() = @__DIR__"
    with_module_files("plugins/a/c/x.jl" => (code, "$h()"), "plugins/a/c/y.jl" => (code, "$h()"),
                      "plugins/b/c/x.jl" => ("", "@__DIR__")) do tasks, _
        @test all(t -> t.refusal() === nothing && t.run() == dirname(t.path), tasks)
    end
end
