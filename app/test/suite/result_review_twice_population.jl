# RESULT-REVIEW: result-421cb750
# A population can hold a long track in only some of its frames. Which of two tracks is the extra one is
# asked of the whole tracks: track 1 has 20 frames, 6 of them in the population, track 2 has 8.
@testset "one cell tracked twice, in a population: the longer track stays" begin
    xy = ["centroid_x", "centroid_y"]
    whole = _issue_df([(1, 0, 20, 0.0, 2.0), (2, 4, 8, 13.0, 2.0)])
    whole[!, :volume] = fill(100.0, nrow(whole))
    pop = whole[(whole.track_id .== 2) .| (5 .<= whole.centroid_t .<= 10), :]
    frames = Dict(1 => collect(0:19), 2 => collect(4:11))
    removed(df; kw...) = only(filter(i -> i.kind == "duplicate", find_track_issues(df, xy; kw...))).op["trackIds"]
    @test removed(whole) == [2]
    @test removed(pop; whole = frames) == [2]

    # the route reads them from the cell table
    p = Cecelia.label_props(fixture_table(fixture_for(:cells, :movie, Symbol("3d"), :calibrated)))
    d = Cecelia.as_df(p; include_x = false, include_obs = true)
    got = track_frames(fixture_table(fixture_for(:cells, :movie, Symbol("3d"), :calibrated)))
    ids = [Cecelia._is_untracked(x) ? 0 : Int(x) for x in d.track_id]
    want = Dict(k => sort(Int.(d.centroid_t[ids .== k])) for k in unique(ids) if k > 0)
    @test !isempty(want) && got == want
end
