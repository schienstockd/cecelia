# RESULT-REVIEW: result-4e7905a6
# Two tracked cells share one outline for several frames: every one of those frames is flagged.
@testset "two cells in one outline: a flag in every frame they share it" begin
    for n in 1:4
        shared = 6:(5 + n)
        rows = [(id, t) for id in 1:2 for t in 0:15 if !(id == 2 && t in shared)]
        df = DataFrame(label = eachindex(rows), track_id = Float64.(first.(rows)), centroid_t = Float64.(last.(rows)),
                       centroid_x = [id == 2 ? 15.0 : 0.0 for (id, _) in rows], centroid_y = 0.0,
                       volume = [id == 2 ? 150.0 : t in shared ? 250.0 : 100.0 for (id, t) in rows])
        flags = filter(i -> i.kind == "merged", find_track_issues(df, ["centroid_x", "centroid_y"]))
        @test sort([Int(i.at_t) for i in flags]) == collect(shared)
    end
end
