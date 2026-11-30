# RESULT-REVIEW: result-6193daa7
# The edge profile reads a run's columns by name (`region_edge_columns`); a marker measure has no
# namespace to prefer, so with run `f` left in two namespaces it read the old one. A regionEdge re-run
# under a name now clears that name's columns in every namespace, so only the current run is there to read.
@testset "edge profile: a re-run leaves one namespace for the measure to read" begin
    obs = ["label", "flow.cell.edge_dist#f", "flow.cell.inside#f", "mean_intensity_0"]
    left = setdiff(obs, Cecelia.region_edge_stale_cols(obs, "f"))
    push!(left, "live.cell.edge_dist#f")                                 # the tissue re-run's column
    @test Cecelia.region_edge_columns(left, "f") == ("live.cell.edge_dist#f", nothing)
    obs2 = ["label", "flow.cell.edge_dist#f", "mean_intensity_0"]          # stale tissue run, then a region run
    left2 = vcat(setdiff(obs2, Cecelia.region_edge_stale_cols(obs2, "f")), ["live.cell.edge_dist#f", "live.cell.inside#f"])
    @test Cecelia.region_edge_columns(left2, "f") == ("live.cell.edge_dist#f", "live.cell.inside#f")
end
