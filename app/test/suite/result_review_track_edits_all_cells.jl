# RESULT-REVIEW: result-242f8049
# The all-cells pick (`B/`) tracks the whole segmentation, as an empty pick does. Helpers: applied_track_edits.jl.
@testset "track edits at risk: the all-cells pick (B/) tracks the whole segmentation, as an empty pick does" begin
    img = _te_image("trkEdRvA")
    _te_track!(img, "t1", "B/"); _te_edit!(img, "e1", 2)
    @test _te_asked(img, "B/a") == 2          # a's cells carry whole-segmentation tracks
    img = _te_image("trkEdRvB")
    _te_track!(img, "t1"); _te_edit!(img, "e1", 2); _te_track!(img, "t2", "B/")
    @test _te_asked(img) == 0
end
