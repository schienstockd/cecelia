# RESULT-REVIEW: result-f8a26797
#
# A constant that names a library function (`const AGG = sum`) and the fork's names another. Neither file
# defines a method, so only the bound value tells them apart.
@testset "a constant naming another function in the fork is refused" begin
    c = module_tag("_AGG")
    with_module_files("plugins/a/c/x.jl" => ("const $c = sum", "$c([1, 2, 9])"),
                      "plugins/b/c/x.jl" => ("const $c = maximum", "$c([1, 2, 9])")) do (a, b), _
        # a Julia that won't redefine a constant fails to load the fork, and the original keeps its sum
        @test a.run() == 12 || occursin(c, something(a.refusal(), ""))
    end
end
