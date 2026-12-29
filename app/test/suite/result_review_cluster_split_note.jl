# RESULT-REVIEW: result-f4f71195
# RESULT-REVIEW: result-8c8b8a7b
# RESULT-REVIEW: result-29215eb9
# RESULT-REVIEW: result-2d144829
# A group holding most of the data can split at any resolution, so the form's note never goes quiet at a
# low one, and it doesn't send the user lower, where real regions merge (#2834).
@testset "every clustering form says one large group can split" begin
    V(fn, key, val, sib = Dict{String,Any}()) = validate_param(fn, key, val, CciaImage[], sib)
    for (fn, group) in (("clustPops.cluster", "cluster"), ("clustTracks.cluster", "cluster"),
                        ("clustRegions.cluster", "region")), res in (0.05, 0.2, 0.3, 1, 5)
        note = V(fn, "resolution", res)
        @test note !== nothing && note.severity == "warn"
        @test note.message == "One large $group can split into several"
        @test !occursin("lower", note.tip) && !occursin("heatmap", note.tip) && !occursin("values", note.tip)
    end
    # regions: the note follows the method whose setting is on the form
    km, leiden = Dict{String,Any}("clusterMethod" => "kmeans"), Dict{String,Any}("clusterMethod" => "leiden")
    @test V("clustRegions.cluster", "numClusters", 3, km) !== nothing
    @test V("clustRegions.cluster", "numClusters", 3, leiden) === nothing
    @test V("clustRegions.cluster", "resolution", 1, km) === nothing

    motif = V("behaviour.motif_discovery", "topK", 100)
    @test motif.message == "One large motif class can split into several" && occursin("windows", motif.tip)

    # QC on a cluster that holds most of the data: a rare group can be hidden in it, which a run with more clusters
    # shows (test_clustering_dominant_hides_rare.py). Not the heatmap: it draws one mean per cluster, scaled across the
    # clusters. And no word on resolution, which a k-means run doesn't have.
    long = Cecelia.qc_finding("info", "clustering.dominant_cluster"; pct = 95, unit = "cells")["long"]
    @test occursin("rare group", long) && occursin("more clusters", long)
    @test !occursin("heatmap", long) && !occursin("resolution", long)

    # the params exist under these names, and the form is told to ask
    for (fn, key) in (("clustPops.cluster", "resolution"), ("clustTracks.cluster", "resolution"),
                      ("clustRegions.cluster", "resolution"), ("clustRegions.cluster", "numClusters"))
        spec = JSON3.read(read(joinpath(pkgdir(Cecelia), "src", "tasks", split(fn, ".")[1], "cluster.json"), String),
                          Dict{String,Any})
        Cecelia.stamp_backend_advisories!(spec, fn)
        @test only(p for p in spec["params"] if p["key"] == key)["backendAdvisory"] === true
    end
    spec = JSON3.read(read(joinpath(pkgdir(Cecelia), "src", "tasks", "behaviour", "motif_discovery.json"), String), Dict{String,Any})
    Cecelia.stamp_backend_advisories!(spec, "behaviour.motif_discovery")
    @test only(p for p in spec["params"] if p["key"] == "topK")["backendAdvisory"] === true
end
