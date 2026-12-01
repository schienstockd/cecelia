@testset "signed_edge_distance: negative inside, positive outside" begin
    # region run: the inside flag decides the sign
    @test Cecelia.signed_edge_distance([5.0, 3.0, 0.0], [1, 0, 1]) == [-5.0, 3.0, -0.0]
    # tissue run: no inside column, every cell is inside
    @test Cecelia.signed_edge_distance([2.0, 7.5], nothing) == [-2.0, -7.5]
    # no boundary in view stays unmeasured
    r = Cecelia.signed_edge_distance([NaN, missing, 4.0], [1, 1, missing])
    @test isnan(r[1]) && isnan(r[2]) && r[3] == 4.0
    @test_throws ArgumentError Cecelia.signed_edge_distance([1.0, 2.0], [1])
end

@testset "region_edge_columns: one lookup, namespace preference" begin
    obs = ["label", "flow.cell.edge_dist#f", "live.cell.edge_dist#f", "live.cell.inside#f", "live.cell.edge_dist#tissue"]
    @test Cecelia.region_edge_columns(obs, "f"; prefer_ns = "live") == ("live.cell.edge_dist#f", "live.cell.inside#f")
    @test Cecelia.region_edge_columns(obs, "f"; prefer_ns = "flow") == ("flow.cell.edge_dist#f", nothing)
    @test Cecelia.region_edge_columns(obs, "f") == ("flow.cell.edge_dist#f", nothing)   # first by name
    @test Cecelia.region_edge_columns(obs, "tissue") == ("live.cell.edge_dist#tissue", nothing)
    @test Cecelia.region_edge_columns(obs, "absent") === nothing
end
