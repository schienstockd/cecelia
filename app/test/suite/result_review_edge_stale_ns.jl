# RESULT-REVIEW: result-d5ef0a5e
# A regionEdge re-run under the same name on another population type (flow → live) must clear the old
# namespace's columns: otherwise `region_edge_columns` (first by name) hands Proximity profile the old
# run's `flow.cell.edge_dist#f`, with no `inside`, and every cell is signed inside.
@testset "regionEdge re-run clears the name's columns in every namespace" begin
    obs = ["label", "flow.cell.edge_dist#f", "live.cell.edge_dist#f", "live.cell.inside#f",
           "live.cell.edge_dist#g", "live.cell.speed"]
    @test sort(Cecelia.region_edge_stale_cols(obs, "f")) ==
          ["flow.cell.edge_dist#f", "live.cell.edge_dist#f", "live.cell.inside#f"]
    left = setdiff(obs, Cecelia.region_edge_stale_cols(obs, "f"))
    push!(left, "live.cell.edge_dist#f", "live.cell.inside#f")        # what the live re-run writes
    @test Cecelia.region_edge_columns(left, "f") == ("live.cell.edge_dist#f", "live.cell.inside#f")
    @test Cecelia.region_edge_stale_cols(obs, "absent") == String[]
end
