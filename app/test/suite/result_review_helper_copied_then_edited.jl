# RESULT-REVIEW: result-cd8ed2eb
#
# The original, a copy with the helper unchanged, then a fork with it edited: the copy took over the
# method, so the original has none of its own left to lose. The fork's still runs for all three.
@testset "a helper copied unchanged, then edited in a third module, is refused in all" begin
    h = module_tag("_mean"); mean3 = "$h(x) = sum(x) / length(x)"
    with_module_files("plugins/a/c/x.jl" => (mean3, "$h([1, 2, 9])"),
                      "plugins/b/c/x.jl" => (mean3, "$h([1, 2, 9])"),
                      "plugins/c/c/x.jl" => ("$h(x) = sort(x)[2]", "$h([1, 2, 9])")) do tasks, _
        @test tasks[1].run() == 2                           # not its own mean, 4
        @test all(t -> occursin(h, something(t.refusal(), "")), tasks)
    end
end
