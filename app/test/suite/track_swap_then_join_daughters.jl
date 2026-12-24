# RESULT-REVIEW: result-6e845141
# The repair the touching-cells flag advises, on a track that divides afterwards: swap [2,3], then join [1,3].
# The cell that divided is track 1 in the end, so its daughters must name track 1, not the track the join used up.

@testset "track.swap then track.join keep the daughters of the cell that divided" begin
    rows = [(1, 0:4, 1, 1, 0), (2, 0:11, 2, 2, 0), (3, 8:13, 3, 3, 0), (4, 12:15, 2, 2, 1), (5, 12:15, 2, 2, 1)]
    df = DataFrame([(; track_id = Float64(id), centroid_t = Float64(t), track_parent = Float64(p),
                       track_root = Float64(r), track_generation = Float64(g)) for (id, ts, p, r, g) in rows for t in ts])
    df.label = Float64.(1:nrow(df))
    Cecelia.apply_track_ops!(df, [Dict("op" => "track.swap", "trackIds" => [2, 3], "atT" => 8),
                                  Dict("op" => "track.join", "trackIds" => [1, 3])])
    for id in (4, 5)
        d = df[df.track_id .== id, :]
        @test all(==(1), d.track_parent) && all(==(1), d.track_root) && all(==(1), d.track_generation)
    end
    @test issubset(unique(df.track_parent), track_ids_present(df))
end
