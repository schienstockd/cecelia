# RESULT-REVIEW: result-7c7808e7
# A track and its granddaughter are one family: swapping them would make the track between them the mother of its
# own mother, so the edit is refused at any depth.

@testset "track.swap refuses a track and any of its descendants" begin
    rows = [(2, 0:7, 2, 2, 0), (4, 8:10, 2, 2, 1), (6, 8:10, 2, 2, 1), (5, 11:13, 4, 2, 2)]
    df = DataFrame([(; track_id = Float64(id), centroid_t = Float64(t), track_parent = Float64(p),
                       track_root = Float64(r), track_generation = Float64(g)) for (id, ts, p, r, g) in rows for t in ts])
    df.label = Float64.(1:nrow(df))
    @test_throws ErrorException Cecelia.apply_track_op!(df, Dict("op" => "track.swap", "trackIds" => [2, 5], "atT" => 4))
    @test_throws ErrorException Cecelia.apply_track_op!(df, Dict("op" => "track.swap", "trackIds" => [5, 2], "atT" => 4))
end
