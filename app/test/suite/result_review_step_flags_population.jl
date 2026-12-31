# RESULT-REVIEW: result-c399be13
# Step size of a population whose cells come and go along a track: a run of missing cells is not a step. What is drawn
# and flagged is the whole track's, as the viewer's Next sees it.
@testset "Step size of a population that holds part of each track" begin
    xy = ["centroid_x", "centroid_y"]
    # 60 steady tracks, 1 µm a frame; the population has every cell but frames 10 to 14
    rows = [(id, t) for id in 1:60 for t in 0:29]
    whole = DataFrame(label = Float64.(eachindex(rows)), track_id = Float64.(first.(rows)), centroid_t = Float64.(last.(rows)),
                      centroid_x = Float64.(last.(rows)), centroid_y = 100.0 .* first.(rows), volume = fill(1.0, length(rows)))
    part = whole[[!(10 <= t <= 14) for t in whole.centroid_t], :]
    source(pop, d) = Cecelia.TrackPlotSource("a", nothing, "seg", pop, d, xy)
    g = Cecelia.TrackPlotGroup("g", "", "live", [source("/P", part)], xy, NaN)
    steps = track_group_points(g, track_group_diagnostics(g; max_lag = 3); whole = _ -> source("", whole)).steps
    @test !any(steps.flagged)
    @test all(==(1.0), steps.step)                              # also into frame 15, after the missing ones
    @test Set(steps.t) == Set([1:9; 15:29])                     # only steps into a cell of the population
end
