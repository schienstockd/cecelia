# RESULT-REVIEW: result-760d44d3
# The cluster heatmap shows the values the clusters were built on: a track never in contact counts as 0 min.
@testset "cluster heatmap — a track without a bout counts as 0 min" begin
    C = "live.cell.contact#flow./DC"
    # cluster 1: five tracks, one with a 10 min contact. Cluster 2: never in contact. Cluster 3: never measured
    df = DataFrame("clusters.b" => [1, 1, 1, 1, 1, 2, 2, 3], C * ".nBouts" => [1, 0, 0, 0, 0, 0, 0, NaN],
                   C * ".boutMean" => [10; fill(NaN, 7)])
    r = Cecelia._matrix_agg(df; mode = "profile", measures = [C * ".boutMean"], category = "clusters.b", granularity = :track)
    @test [c["value"] for c in r["cells"]] == [2.0, 0.0, nothing]
    # the count column travels with a length asked for alone
    @test C * ".nBouts" in Cecelia._matrix_cols([C * ".boutMean"], nothing, "clusters.b")
end
