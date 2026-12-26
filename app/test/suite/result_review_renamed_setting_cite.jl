# RESULT-REVIEW: result-08c06363
# A run logged under a setting's former name is cited by what it ran: `mergeUmap` became `createUmap`, and
# a k-means run with the UMAP off never used scanpy.
@testset "a run saved under a renamed setting is cited by the value it ran with" begin
    scanpy = "10.1186/s13059-017-1382-0"
    cite(p...) = Cecelia._hp_cite("clustRegions.cluster", [Dict{String,Any}("clusterMethod" => "kmeans", p...)])
    @test cite("mergeUmap" => false) == cite("createUmap" => false) ==
          "10.1016/j.cell.2018.07.010; 10.1016/j.celrep.2020.107523; 10.2307/1934352"
    @test occursin(scanpy, cite("mergeUmap" => true)) && occursin(scanpy, cite("createUmap" => true))
end
