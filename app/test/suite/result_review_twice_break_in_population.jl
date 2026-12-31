# RESULT-REVIEW: result-2cd5d193
# The later track leaves the population for five frames just as the earlier one ends. The break belongs where the
# track goes on, not where the population sees it again.
@testset "one cell tracked twice, in a population: broken where the other track ends" begin
    xy = ["centroid_x", "centroid_y"]
    all_cells = _issue_df([(1, 0, 25, 0.0, 2.0), (2, 15, 30, 33.0, 2.0)])
    all_cells[!, :volume] = fill(100.0, nrow(all_cells))
    frames = Dict(1 => collect(0:24), 2 => collect(15:44))
    pop = all_cells[.!((all_cells.track_id .== 2) .& (25 .<= all_cells.centroid_t .<= 29)), :]
    at(df; kw...) = only(filter(i -> i.kind == "duplicate", find_track_issues(df, xy; kw...))).op["atT"]
    @test at(all_cells) == at(pop; whole = frames) == 25.0

    # nor is a track that only leaves the population one that ended, or too short to measure
    out = _issue_df([(1, 0, 20, 0.0, 1.0), (2, 0, 20, 0.0, 1.0)]); out.centroid_y[out.track_id .== 2] .= 3.0
    seen = out[((out.track_id .== 1) .& (out.centroid_t .<= 5)) .| ((out.track_id .== 2) .& (7 .<= out.centroid_t .<= 9)), :]
    kinds(; kw...) = sort([i.kind for i in find_track_issues(seen, xy; gap_steps = 5.0, min_len = 5, kw...)])
    @test kinds() == ["gap", "short"]
    @test isempty(kinds(; whole = Dict(1 => collect(0:19), 2 => collect(0:19))))
end
