# RESULT-REVIEW: result-700ce080
# A tracking run that failed may have written tracks before it stopped. Helpers: applied_track_edits.jl.
@testset "track edits at risk: a tracking run that failed may have written tracks before it stopped" begin
    img = _te_image("trkEdRvG")
    _te_track!(img, "a1", "B/a"); _te_track!(img, "b1", "B/b"; status = "failed"); _te_edit!(img, "e1", 2)
    @test _te_asked(img, "B/a") == 2 && _te_asked(img, "B/b") == 2 && _te_asked(img, "B/c") == 0
end
