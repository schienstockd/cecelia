# RESULT-REVIEW: result-17437dcb
# The neighbour's track breaks, but its cell is still drawn at the same place, in no track or a new one: it is not in
# the big cell's outline.
@testset "two cells in one outline: not when the neighbour's cell is there under another track" begin
    flagged(track_at) = begin
        rows = [(id, t) for id in 1:2 for t in 0:12]
        df = DataFrame(label = eachindex(rows), track_id = [id == 1 ? 1.0 : track_at(t) for (id, t) in rows],
                       centroid_t = Float64.(last.(rows)), centroid_x = [id == 2 ? 15.0 : 0.0 for (id, _) in rows],
                       centroid_y = 0.0, volume = [id == 2 ? 150.0 : t == 6 ? 250.0 : 100.0 for (id, t) in rows])
        filter(i -> i.kind == "merged", find_track_issues(df, ["centroid_x", "centroid_y"]))
    end
    @test isempty(flagged(t -> t == 6 ? NaN : 2.0))     # taken out of its track in that frame
    @test isempty(flagged(t -> t < 6 ? 2.0 : 3.0))      # goes on as another track
end
