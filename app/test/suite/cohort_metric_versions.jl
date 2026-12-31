# Cohort QC across a change of metric DEFINITION (qc_cohort.jl `COHORT_METRIC_VERSIONS`): a set whose
# neighbour-graph QC was banked partly by the old edge count (a kNN graph's upper triangle only — mean
# degree exactly k) and partly by the undirected one. The two must never be compared.
@testset "cohort metric versions" begin
    @testset "_cohort_stale: older than the newest marker" begin
        @test isempty(Cecelia._cohort_stale(Dict{String,Float64}()))
        @test isempty(Cecelia._cohort_stale(Dict("a" => 1.0, "b" => 1.0)))      # all legacy agrees
        s = Cecelia._cohort_stale(Dict("a" => 2.0, "b" => 1.0, "c" => 2.0))
        @test collect(keys(s)) == ["b"] && s["b"]["value"] == 1.0 && s["b"]["current"] == 2.0
        # a minority of re-run images still sets the definition: the old majority is what is stale
        @test Set(keys(Cecelia._cohort_stale(Dict("a" => 1.0, "b" => 1.0, "c" => 1.0, "d" => 2.0)))) ==
              Set(["a", "b", "c"])
    end

    @testset "neighbour-graph QC" begin
        # A kNN graph at k = 6: the old count gave meanDegree exactly 6 and ~1/1.2 the edges; the
        # undirected count gives ~1.2× the edges and a mean degree above k. Four images re-run, one not.
        fun = "spatialAnalysis.cellNeighbours"
        @test Cecelia.COHORT_METRIC_VERSIONS[fun].metrics == ["nEdges", "meanDegree"]
        set = CciaSet(; dir = mktempdir())
        for (uid, ne, md, ver) in [("a", 3600, 7.2, 2), ("b", 3620, 7.24, 2), ("c", 3580, 7.16, 2),
                                   ("d", 3610, 7.22, 2), ("old", 3000, 6.0, nothing)]
            img = CciaImage(; uid = uid, dir = mktempdir())
            m = Dict{String,Any}("nCells" => 1000, "nEdges" => ne, "meanDegree" => md)
            isnothing(ver) || (m["edgeCountVersion"] = ver)
            write_qc(img, fun, "g", Dict{String,Any}[]; metrics = m)
            push!(set._images, img); push!(set.image_uids, uid)
        end
        doc = cohort_qc_for!(set, fun, "g")
        # the old image is left out of the affected metrics, so it is not a density outlier…
        for mk in ("nEdges", "meanDegree")
            @test doc["metrics"][mk]["n"] == 4
            @test isempty(doc["metrics"][mk]["outliers"])
            @test doc["metrics"][mk]["excluded"] == ["old"]
        end
        # …the unaffected one still compares all five
        @test doc["metrics"]["nCells"]["n"] == 5 && !haskey(doc["metrics"]["nCells"], "excluded")
        # …and it is flagged to re-run instead
        @test collect(keys(doc["metrics"]["edgeCountVersion"]["outliers"])) == ["old"]
        byid = Dict(i.uid => i for i in set._images)
        fd = read_qc(byid["old"], "cohort." * fun, "g")
        f = only(fd["findings"])
        @test f["code"] == "cohort.edgeCountVersion"
        @test occursin("edgeCountVersion 1, older than the rest of the set", f["long"])
        @test f["detail"]["current"] == 2.0
        @test any(l -> occursin("old — edgeCountVersion 1 (the set's newest: 2", l), cohort_qc_summary_lines(doc))
        @test isnothing(read_qc(byid["a"], "cohort." * fun, "g"))

        # without the gate the same set flags the un-re-run image on both counts: what the gate prevents
        raw = Cecelia._cohort_outliers(Dict("a" => 7.2, "b" => 7.24, "c" => 7.16, "d" => 7.22, "old" => 6.0))
        @test haskey(raw.outliers, "old")

        # once every image is re-run, nothing is excluded or flagged
        write_qc(byid["old"], fun, "g", Dict{String,Any}[];
                 metrics = Dict{String,Any}("nCells" => 1000, "nEdges" => 3590, "meanDegree" => 7.18,
                                            "edgeCountVersion" => 2))
        doc2 = cohort_qc_for!(set, fun, "g")
        @test doc2["metrics"]["nEdges"]["n"] == 5 && !haskey(doc2["metrics"]["nEdges"], "excluded")
        @test isempty(doc2["metrics"]["edgeCountVersion"]["outliers"])
        @test isempty(read_qc(byid["old"], "cohort." * fun, "g")["findings"])     # the flag clears
    end

    @testset "a graph from before frames with few cells were linked" begin
        # sparse movies: the re-run graphs (3) have links the older one (2) lacks, so it is not an outlier
        fun = "spatialAnalysis.cellNeighbours"
        set = CciaSet(; dir = mktempdir())
        for (uid, ne, md, ver) in [("a", 900, 3.6, 3), ("b", 910, 3.64, 3), ("c", 890, 3.56, 3), ("old", 300, 1.2, 2)]
            img = CciaImage(; uid = uid, dir = mktempdir())
            write_qc(img, fun, "g", Dict{String,Any}[]; metrics = Dict{String,Any}(
                "nCells" => 500, "nEdges" => ne, "meanDegree" => md, "edgeCountVersion" => ver))
            push!(set._images, img); push!(set.image_uids, uid)
        end
        doc = cohort_qc_for!(set, fun, "g")
        @test all(mk -> doc["metrics"][mk]["excluded"] == ["old"] && isempty(doc["metrics"][mk]["outliers"]), ("nEdges", "meanDegree"))
        @test collect(keys(doc["metrics"]["edgeCountVersion"]["outliers"])) == ["old"]
    end

    @testset "a fixed-window graph's grid QC is not a stale edge count" begin
        # windows QC banks nCells/nTiles, no edges and no marker: it must not be read as legacy
        fun = "spatialAnalysis.cellNeighbours"
        set = CciaSet(; dir = mktempdir())
        for (uid, m) in [("a", Dict{String,Any}("nCells" => 900, "nEdges" => 3600, "meanDegree" => 8.0, "edgeCountVersion" => 2)),
                         ("b", Dict{String,Any}("nCells" => 900, "nEdges" => 3620, "meanDegree" => 8.04, "edgeCountVersion" => 2)),
                         ("w", Dict{String,Any}("nCells" => 900, "nTiles" => 40))]
            img = CciaImage(; uid = uid, dir = mktempdir())
            write_qc(img, fun, "g", Dict{String,Any}[]; metrics = m)
            push!(set._images, img); push!(set.image_uids, uid)
        end
        doc = cohort_qc_for!(set, fun, "g")
        @test isempty(doc["metrics"]["edgeCountVersion"]["outliers"])
        @test !haskey(doc["metrics"]["nEdges"], "excluded")
    end

    @testset "the tasks bank the marker" begin
        @test Cecelia._edge_count_version(Dict{String,Any}("edgeCountVersion" => 2)) == 2
        @test Cecelia._edge_count_version(Dict{String,Any}()) == 1        # a runner before the marker
        @test haskey(Cecelia.COHORT_METRIC_VERSIONS, "spatialAnalysis.neighbourStats")
    end
end
