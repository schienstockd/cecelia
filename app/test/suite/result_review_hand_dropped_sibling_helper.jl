# RESULT-REVIEW: result-a17a96b7
#
# A hand-dropped task keeps its helper in a sibling file, and a plugin defines an edited version of it.
# The task's own file is untouched, but the code it runs isn't.
@testset "a hand-dropped task whose helper sits in a sibling file is refused" begin
    h, g = module_tag("_mean"), module_tag("_unshared")
    with_module_files(
        "m/helpers.jl"     => ("$h(x) = sum(x) / length(x)", nothing),
        "m/other.jl"       => ("$g(x) = 7", "$g(1)"),
        "m/x.jl"           => ("", "$h([1, 2, 9])"),
        "plugins/p/c/x.jl" => ("$h(x) = sort(x)[2]", "$h([1, 2, 9])")) do (helpers, other, x, p), _
        @test x.run() == 2                                  # not its own mean, 4
        @test occursin(helpers.path, something(x.refusal(), ""))
        @test other.refusal() === nothing && other.run() == 7   # uses nothing of that file
    end
end
