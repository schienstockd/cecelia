# RESULT-REVIEW: result-7397ff20
# Track 2 divides into 4 and 6, and 4 into 5. Putting 2's cells into her own daughter 4 leaves no mother to read
# 4's family from, so it is refused; the other order says the same thing and works.

@testset "track.join of a mother and her daughter: the mother first" begin
    rows = [(2, 0:7, 2, 2, 0), (4, 8:10, 2, 2, 1), (6, 8:10, 2, 2, 1), (5, 11:13, 4, 2, 2)]
    df = DataFrame([(; track_id = Float64(id), centroid_t = Float64(t), track_parent = Float64(p),
                       track_root = Float64(r), track_generation = Float64(g)) for (id, ts, p, r, g) in rows for t in ts])
    df.label = Float64.(1:nrow(df))
    join(ids) = (d = copy(df); Cecelia.apply_track_op!(d, Dict("op" => "track.join", "trackIds" => ids)); d)
    @test_throws ErrorException join([4, 2])
    d = join([2, 4])
    of(id) = only(unique(collect(zip(d.track_parent, d.track_root, d.track_generation))[d.track_id .== id]))
    @test of(2) == (2, 2, 0)
    @test of(5) == (2, 2, 1) && of(6) == (2, 2, 1)
end
