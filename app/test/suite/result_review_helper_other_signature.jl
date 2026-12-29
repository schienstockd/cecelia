# RESULT-REVIEW: result-b60f06dc
#
# A fork edits a helper AND its argument types. Both methods stay, and Julia calls the narrower one for
# both tasks: the wider file's task would return the other's number under its own name.
@testset "a helper whose fork narrows or loosens its argument types is refused" begin
    for (orig, fork) in (("x", "x::AbstractVector"), ("x::AbstractVector", "x"))
        h = module_tag("_mean")
        with_module_files(
            "plugins/a/c/x.jl" => ("$h($orig) = sum(x) / length(x)", "$h([1, 2, 9])"),
            "plugins/b/c/x.jl" => ("$h($fork) = sort(x)[2]", "$h([1, 2, 9])")) do (a, b), _
            @test a.run() == b.run()                        # one helper serves both: mean 4 or median 2
            @test occursin(h, something(a.refusal(), ""))
            @test occursin(h, something(b.refusal(), ""))
        end
    end
end
