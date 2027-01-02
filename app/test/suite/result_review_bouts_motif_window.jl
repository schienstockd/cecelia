# RESULT-REVIEW: result-54564b05
# Motif discovery marks the best-matching windows of one fixed length, so the length of a run follows that
# setting and how many windows are kept. It is no duration, and nothing offers or gives it as one.
@testset "motif bouts — a motif's run is made of windows, not a duration" begin
    M = Cecelia.MOTIF_CLASS_COL; H = "live.cell.hmm.state.m"
    @test Cecelia.bout_measures([M, H]) == [H]
    cells = DataFrame("track_id" => fill(1, 6), "centroid_t" => 0:5, "label" => 1:6, H => [1.0, 1, 2, 2, 2, 1],
                      M => [missing, "Motif 1", "Motif 1", missing, missing, missing])
    out = Cecelia.track_bout_table(cells, ["$M.Motif 1.boutMean", "$H.2.boutMean"]; time_col = "centroid_t", time_step = 1.0)
    @test names(out) == ["track_id", "$H.2.boutMean"] && out[1, 2] == 3
    @test_throws ArgumentError Cecelia.bout_duration_data(CciaImage[], String[], "track", [("flow", "/_tracked")]; measure = M)
end
