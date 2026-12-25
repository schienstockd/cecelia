# RESULT-REVIEW: result-62d51ad3
# Track 2 divided at t=6 into 4 and 5; the user undid half of it by joining 4 back. A later swap trades only the
# cells from t=12 on, so daughter 5, born from the part that stays, keeps its mother.

@testset "track.swap leaves daughters born before the swap frame" begin
    rows = [(2, 0:5, 2, 2, 0), (3, 0:15, 3, 3, 0), (4, 6:15, 2, 2, 1), (5, 6:10, 2, 2, 1)]
    df = DataFrame([(; track_id = Float64(id), centroid_t = Float64(t), track_parent = Float64(p),
                       track_root = Float64(r), track_generation = Float64(g)) for (id, ts, p, r, g) in rows for t in ts])
    df.label = Float64.(1:nrow(df))
    Cecelia.apply_track_ops!(df, [Dict("op" => "track.join", "trackIds" => [2, 4]),
                                  Dict("op" => "track.swap", "trackIds" => [2, 3], "atT" => 12)])
    d = df[df.track_id .== 5, :]
    @test all(==(2), d.track_parent) && all(==(2), d.track_root) && all(==(1), d.track_generation)
end
