# Cohort QC across same-named runs SET UP differently (qc_cohort.jl `COHORT_RUN_SETUP`): one image's
# pattern run used a stratified null while its peers' used the plain shuffle, or one image's proximity
# run measured from a region edge while its peers' measured from structure cells. Those images are not
# peers on the setup-dependent metrics, so they sit out the comparison instead of being flagged for it.
@testset "cohort run setup" begin
    function _setup_set(fun, sidecar_path, rows)
        set = CciaSet(; dir = mktempdir())
        for (uid, sidecar, m) in rows
            img = CciaImage(; uid = uid, dir = mktempdir())
            p = sidecar_path(img, "r"); mkpath(dirname(p))
            write(p, JSON3.write(sidecar))
            write_qc(img, fun, "r", Dict{String,Any}[]; metrics = m)
            push!(set._images, img); push!(set.image_uids, uid)
        end
        set
    end

    @testset "spatial pattern: a stratified run among plain ones" begin
        fun = "spatialAnalysis.spatialPattern"
        plain = Dict{String,Any}("records" => Any[])
        strat = Dict{String,Any}("records" => Any[],
                                 "stratify" => Dict{String,Any}("column" => "edge_dist#f", "binWidth" => 10.0))
        rows = [("a", plain, Dict{String,Any}("nTargetMin" => 200, "nSignificant" => 4)),
                ("b", plain, Dict{String,Any}("nTargetMin" => 210, "nSignificant" => 4)),
                ("c", plain, Dict{String,Any}("nTargetMin" => 190, "nSignificant" => 4)),
                ("d", plain, Dict{String,Any}("nTargetMin" => 205, "nSignificant" => 4)),
                ("s", strat, Dict{String,Any}("nTargetMin" => 200, "nSignificant" => 0))]
        set = _setup_set(fun, img_pattern_path, rows)
        # without the guard the stratified image is the outlier on nSignificant — only for its null
        @test haskey(Cecelia._cohort_outliers(Dict(u => Float64(m["nSignificant"]) for (u, _, m) in rows)).outliers, "s")
        doc = cohort_qc_for!(set, fun, "r")
        @test doc["metrics"]["nSignificant"]["n"] == 4
        @test isempty(doc["metrics"]["nSignificant"]["outliers"])
        @test doc["metrics"]["nSignificant"]["setupDiffers"] == ["s"]
        # the null doesn't change the target counts: that metric still compares all five
        @test doc["metrics"]["nTargetMin"]["n"] == 5 && !haskey(doc["metrics"]["nTargetMin"], "setupDiffers")
        @test isnothing(read_qc(only(filter(i -> i.uid == "s", set._images)), "cohort." * fun, "r"))
    end

    @testset "proximity profile: an edge run among structure runs" begin
        fun = "spatialAnalysis.proximityProfile"
        @test "nPlaced" in Cecelia.COHORT_METRICS[fun]
        structure = Dict{String,Any}("records" => Any[], "structurePops" => ["/gc"], "pops" => ["/T"],
                                     "bands" => ["0-10", "10-20"])
        edge = Dict{String,Any}("records" => Any[], "pops" => ["/T"], "bands" => ["0-10", "10-20"],
                                "edgeName" => "f", "nPlaced" => 900)
        m(ns, mb) = Dict{String,Any}("nStructureCells" => ns, "minBandCells" => mb)
        rows = [("a", structure, m(500, 80)), ("b", structure, m(520, 82)), ("c", structure, m(490, 79)),
                ("d", structure, m(510, 81)), ("e", edge, merge(m(0, 80), Dict{String,Any}("nPlaced" => 900)))]
        set = _setup_set(fun, img_proximity_path, rows)
        doc = cohort_qc_for!(set, fun, "r")
        # the edge run's structure count is 0 by construction, not "far smaller than its peers'"
        @test doc["metrics"]["nStructureCells"]["n"] == 4
        @test isempty(doc["metrics"]["nStructureCells"]["outliers"])
        @test doc["metrics"]["nStructureCells"]["setupDiffers"] == ["e"]
        @test isnothing(read_qc(only(filter(i -> i.uid == "e", set._images)), "cohort." * fun, "r"))
    end

    @testset "a structure count still compares when only the counted populations differ" begin
        # the structure count depends on the structure alone: a run that counted other populations is
        # still a peer on it (and a tiny structure still flags), but not on the band counts
        fun = "spatialAnalysis.proximityProfile"
        sc(pops) = Dict{String,Any}("records" => Any[], "structurePops" => ["/gc"], "pops" => pops,
                                    "bands" => ["0-10", "10-20"])
        m(ns, mb) = Dict{String,Any}("nStructureCells" => ns, "minBandCells" => mb)
        set = _setup_set(fun, img_proximity_path,
                         [("a", sc(["/T"]), m(500, 80)), ("b", sc(["/T"]), m(520, 82)),
                          ("c", sc(["/T"]), m(490, 79)), ("d", sc(["/T"]), m(510, 81)),
                          ("tiny", sc(["/T", "/B"]), m(20, 80))])
        doc = cohort_qc_for!(set, fun, "r")
        @test doc["metrics"]["nStructureCells"]["n"] == 5
        @test haskey(doc["metrics"]["nStructureCells"]["outliers"], "tiny")
        @test !haskey(doc["metrics"]["nStructureCells"], "setupDiffers")
        @test doc["metrics"]["minBandCells"]["setupDiffers"] == ["tiny"]
    end

    @testset "edge runs compare among themselves on nPlaced" begin
        fun = "spatialAnalysis.proximityProfile"
        edge = Dict{String,Any}("records" => Any[], "pops" => ["/T"], "bands" => ["0-10"], "edgeName" => "f")
        mk(np) = Dict{String,Any}("nStructureCells" => 0, "minBandCells" => 80, "nPlaced" => np)
        set = _setup_set(fun, img_proximity_path,
                         [("a", edge, mk(900)), ("b", edge, mk(910)), ("c", edge, mk(890)),
                          ("d", edge, mk(905)), ("few", edge, mk(40))])
        doc = cohort_qc_for!(set, fun, "r")
        @test doc["metrics"]["nPlaced"]["n"] == 5
        @test haskey(doc["metrics"]["nPlaced"]["outliers"], "few")
        @test !haskey(doc["metrics"]["nPlaced"], "setupDiffers")
    end
end
