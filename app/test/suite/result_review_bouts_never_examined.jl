# RESULT-REVIEW: result-c6e6f367
# A track with no value in a column of names was not looked at, so it has no bout count. A 0 would be clustered
# as "never in it".
@testset "level bouts — a track without a value has no bouts, not 0" begin
    K = "live.cell.kind"
    cells = DataFrame("track_id" => repeat([1, 2], inner = 4), "centroid_t" => repeat(0:3, 2), "label" => 1:8,
                      K => ["a", "b", "b", "a", missing, missing, missing, missing])
    n = Cecelia.track_bout_table(cells, ["$K.b.nBouts"]; time_col = "centroid_t", time_step = 1.0)[!, 2]
    @test n[1] == 1 && isnan(n[2])
end
