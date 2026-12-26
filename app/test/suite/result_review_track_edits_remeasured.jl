# RESULT-REVIEW: result-58f1c799
# Measuring the labels again drops the tracks, a label correction keeps them. Helpers: applied_track_edits.jl.
@testset "track edits at risk: measuring the labels again drops the tracks, a label correction keeps them" begin
    img = _te_image("trkEdRvF")
    out = Dict{String,Any}("outputValueName" => "B")
    _te_track!(img, "t1"); _te_edit!(img, "e1", 2)
    _te_ran!(img, "segment.correct_measures", "c1", out)
    @test _te_asked(img) == 2
    _te_ran!(img, "segment.measureLabels", "m1", out)
    @test _te_asked(img) == 0
end
