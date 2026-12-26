# RESULT-REVIEW: result-eb469f28
# As above, but the mother has a mother of her own (1). Neither a join nor points.add may cut the branch off from 1.

@testset "folding a mother into her daughter cannot cut the branch off" begin
    rows = [(1, 0:4, 1, 1, 0), (2, 5:7, 1, 1, 1), (3, 5:7, 1, 1, 1), (4, 8:10, 2, 1, 2), (6, 8:10, 2, 1, 2), (5, 11:13, 4, 1, 3)]
    df = DataFrame([(; track_id = Float64(id), centroid_t = Float64(t), track_parent = Float64(p),
                       track_root = Float64(r), track_generation = Float64(g)) for (id, ts, p, r, g) in rows for t in ts])
    df.label = Float64.(1:nrow(df))
    edit(op) = (d = copy(df); Cecelia.apply_track_op!(d, op); d)
    @test_throws ErrorException edit(Dict("op" => "track.join", "trackIds" => [4, 2]))
    @test_throws ErrorException edit(Dict("op" => "points.add", "labels" => df.label[df.track_id .== 2], "trackId" => 4))
    d = edit(Dict("op" => "track.join", "trackIds" => [2, 4]))
    of(id) = only(unique(collect(zip(d.track_parent, d.track_root, d.track_generation))[d.track_id .== id]))
    @test of(2) == (1, 1, 1) && of(3) == (1, 1, 1)
    @test of(5) == (2, 1, 2) && of(6) == (2, 1, 2)
end
