# RESULT-REVIEW: result-31ecf04d
# RESULT-REVIEW: result-2fd3f7dc
# RESULT-REVIEW: result-0b2510c2
# Links among the tracks of one family. Each is asked about the tracks as they are when it is made, so an earlier
# Link counts: whoever is the mother then is the one who loses a daughter.
@testset "Link inside a family names the mother that loses a daughter" begin
    cells(id, ts, mother = id, root = id, gen = 0) = [(; label = Float64(100id + t), centroid_t = Float64(t),
        track_id = Float64(id), track_parent = Float64(mother), track_root = Float64(root), track_state = 0.0,
        track_generation = Float64(gen), cell_id = 0.0) for t in ts]
    link!(df, track, label) = (m = track_link_mothers(df, track, label); apply_track_ops!(df, track_link_ops(df, track, label)); m)
    daughters(df, m) = sort(unique(Int.(df.track_id[(df.track_parent .== m) .& (df.track_id .!= m)])))

    # a daughter onto her sister, one after the other, then both alive at once
    df = DataFrame([cells(9, 0:3); cells(2, 4:6, 9, 9, 1); cells(3, 7:9, 9, 9, 1)])
    @test link!(df, 2, 307) == (joined = 9, cut = 0) && daughters(df, 9) == [2]
    df = DataFrame([cells(9, 0:3); cells(2, 4:9, 9, 9, 1); cells(3, 5:9, 9, 9, 1)])
    @test link!(df, 2, 305) == (joined = 9, cut = 9) && daughters(df, 9) == [2]

    # the dividing end of 9 went to track 1, which is the mother from then on
    df = DataFrame([cells(1, 0:1); cells(9, 0:3); cells(2, 4:6, 9, 9, 1); cells(3, 4:9, 9, 9, 1)])
    @test link!(df, 1, 902) == (joined = 0, cut = 0) && daughters(df, 1) == [2, 3]
    @test link!(df, 9, 204) == (joined = 1, cut = 0) && daughters(df, 1) == [3]

    # 9 went on with her daughter 2, so 2's daughters 5 and 6 are hers; then 3 takes 5
    df = DataFrame([cells(9, 0:3); cells(2, 4:9, 9, 9, 1); cells(3, 4:9, 9, 9, 1); cells(5, 10:14, 2, 9, 2); cells(6, 10:14, 2, 9, 2)])
    @test link!(df, 9, 204) == (joined = 0, cut = 0) && daughters(df, 9) == [3, 5, 6]
    @test link!(df, 3, 510) == (joined = 9, cut = 0) && daughters(df, 9) == [3, 6]
end
