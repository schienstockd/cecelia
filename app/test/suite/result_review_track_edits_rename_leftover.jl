# RESULT-REVIEW: result-eeb9ebc3
# A segmentation renamed to a deleted one's name does not take over its edits. Helpers: applied_track_edits.jl.
@testset "track edits at risk: a segmentation renamed to a deleted one's name does not take over its edits" begin
    img = _te_image("trkEdRvH")
    img.labels = Dict("C" => ["C.zarr"]); save!(img)
    append_corrections!(img._dir, "B", [Dict("op" => "track.join")]; run_id = "gone")   # B was deleted since
    rename_value_name!(img, "C", "B")
    @test _te_asked(img) == 0 && isempty(load_corrections(img._dir, "B")["entries"])
end
