# RESULT-REVIEW: result-82e5a0d5
# A bare path (`/a`) and the picker's `B/a` are one population. Helpers: applied_track_edits.jl.
@testset "track edits at risk: a bare path (/a) and the picker's B/a are one population" begin
    img = _te_image("trkEdRvC")
    _te_track!(img, "t1", "/a"); _te_edit!(img, "e1", 2)
    @test _te_asked(img, "B/a") == 2
    @test _te_asked(img, "B/b") == 0
end
