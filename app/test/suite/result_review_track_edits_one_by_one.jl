# RESULT-REVIEW: result-af87bc84
# Populations tracked again one at a time replace the edits as one run over both does. Helpers: applied_track_edits.jl.
@testset "track edits at risk: populations tracked again one at a time replace the edits as one run over both does" begin
    img = _te_image("trkEdRvE")
    _te_track!(img, "a1", "B/a"); _te_track!(img, "b1", "B/b"); _te_edit!(img, "e1", 2)
    _te_track!(img, "a2", "B/a")
    @test _te_asked(img, "B/b") == 2
    _te_track!(img, "b2", "B/b")
    @test _te_asked(img, "B/a") == 0 && _te_asked(img) == 0
end
