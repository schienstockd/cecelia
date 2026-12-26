# RESULT-REVIEW: result-b0dd8962
# Renaming a segmentation takes its edit journal along. Helpers: applied_track_edits.jl.
@testset "track edits at risk: renaming a segmentation takes its edit journal along" begin
    img = _te_image("trkEdRvD")
    img.labels = Dict("B" => ["B.zarr"]); save!(img)
    _te_track!(img, "t1"); _te_edit!(img, "e1", 2)
    @test _te_asked(img) == 2
    rename_value_name!(img, "B", "T")
    @test _te_asked(img; vn = "T") == 2
end
