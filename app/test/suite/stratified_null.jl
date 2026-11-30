# ── The stratified null ("Keep position along") — Julia half: params, QC, sidecar provenance ─────────
# app/src/tasks/spatialAnalysis/stratified_null.jl. The statistics and their calibration are tested in
# Python (python/cecelia/tests/test_stratified_null.py).

@testset "stratified null — params on both tasks" begin
    for T in (NeighbourStats(), SpatialPattern())
        spec = JSON3.read(read(Cecelia._spec_path(T), String))
        flat(ps) = reduce(vcat, [haskey(p, :params) ? flat(p[:params]) : [p] for p in ps]; init = Any[])
        byk = Dict(String(p[:key]) => p for p in flat(spec[:params]))
        # one collapsed "Shuffle" section, so the plain default stays out of the way
        sec = only(p for p in spec[:params] if get(p, :type, "") == "section")
        @test sec[:collapsed] == true && "keepPositionAlong" in [String(c[:key]) for c in sec[:params]]
        @test String(byk["keepPositionAlong"][:type]) == "labelPropsColsSelection"
        @test isempty(byk["keepPositionAlong"][:default])          # default = the plain null
        @test byk["positionBinWidth"][:min] == 0
    end
    p = Cecelia.parse_neighbour_stats_params(Dict{String,Any}())
    @test isempty(p.keepPositionAlong) && p.positionBinWidth == 25.0
    q = Cecelia.parse_spatial_pattern_params(Dict{String,Any}("keepPositionAlong" => ["regions.a"],
                                                              "positionBinWidth" => 0))
    @test q.keepPositionAlong == ["regions.a"] && q.positionBinWidth == 0.0
    # a bad bin width is refused by the spec, before the run
    good = Dict{String,Any}("pops" => ["B/qc"], "graphSuffix" => "immune")
    @test_throws ParamValidationError validate_params(SpatialPattern(),
        merge(good, Dict{String,Any}("keepPositionAlong" => ["x"], "positionBinWidth" => -5)))
    # none picked = plain; two picked = refused, not silently the first
    @test Cecelia._stratify_column(String[]) == (nothing, nothing)
    @test Cecelia._stratify_column(["", "live.cell.edge_dist#fol"]) == ("live.cell.edge_dist#fol", nothing)
    @test occursin("ONE column", Cecelia._stratify_column(["a", "b"])[2])
    @test Cecelia.stratify_param(CciaImage(; dir = mktempdir()), String[], 25.0) == (nothing, nothing)
    # a cluster/region column is a code set: its ids are never binned together (RESULT-REVIEW result-1d45c784)
    @test Cecelia._is_code_set_name("regions.default") && Cecelia._is_code_set_name("clusters")
    @test !Cecelia._is_code_set_name("live.cell.edge_dist#f") && !Cecelia._is_code_set_name("regionsize")
end

@testset "stratified null — thin-strata QC" begin
    @test isempty(Cecelia._stratified_null_findings(nothing))           # plain null: nothing to judge
    @test isempty(Cecelia._stratified_null_findings(0.1))
    f = only(Cecelia._stratified_null_findings(0.6; detail = "B/qc"))
    @test f["code"] == "spatial.thin_strata" && f["level"] == "warn"
    @test f["detail"]["fixedShare"] == 0.6 && f["detail"]["pop"] == "B/qc"
    # wired into Spatial pattern's per-population QC
    rec = Dict{String,Any}("pop" => "B/qc", "nTarget" => 200, "coverage" => 1.0, "targetFraction" => 0.3,
                           "significant" => false, "fixedShare" => 0.5)
    @test "spatial.thin_strata" in Set(String(x["code"]) for x in Cecelia._spatial_pattern_findings([rec]))
end

@testset "stratified null — sidecar says which null, plots and pooling follow" begin
    tds = [mktempdir() for _ in 1:2]
    try
        uids = ["i1", "i2"]
        imgs = [CciaImage(; uid = u, dir = d) for (u, d) in zip(uids, tds)]
        strat = Dict("column" => "live.cell.edge_dist#fol", "binWidth" => 25.0, "signed" => true, "nStrata" => 8)
        pair = Dict("popA" => "A", "popB" => "B", "observed" => 3, "expected" => 2.0, "logOdds" => 0.3,
                    "zScore" => 1.0, "pValue" => 0.2, "significant" => false, "association" => "associated")
        for (k, img) in enumerate(imgs)
            mkpath(img_stats_dir(img)); mkpath(img_pattern_dir(img))
            base = Dict{String,Any}("basis" => ["A", "B"], "records" => [pair])
            k == 1 && (base["stratify"] = strat)          # i1 stratified, i2 plain, same run name
            write(img_stats_path(img, "a"), JSON3.write(base))
            pat = Dict{String,Any}("records" => [Dict("pop" => "A", "nnRatio" => 1.0)])
            k == 1 && (pat["stratify"] = strat)
            write(img_pattern_path(img, "a"), JSON3.write(pat))
        end
        s1 = only(Cecelia._collect_contact_stats(imgs[1])).stratify
        @test s1.column == "live.cell.edge_dist#fol" && s1.binWidth == 25.0 && s1.signed
        @test only(Cecelia._collect_contact_stats(imgs[2])).stratify === nothing
        @test only(Cecelia._collect_pattern_stats(imgs[1])).stratify.nStrata == 8
        @test Cecelia.null_model_note(nothing) == ""
        @test Cecelia.null_model_note(s1) == "Shuffled within live.cell.edge_dist#fol bins of 25.0 (signed at the edge)"
        @test Cecelia.null_model_note((; column = "regions.a", binWidth = 0.0, signed = false)) ==
              "Shuffled within each regions.a value"
        # the single-image interaction matrix carries the note
        @test Cecelia._interaction_matrix(imgs[1])["nullNote"] == Cecelia.null_model_note(s1)
        @test Cecelia._interaction_matrix(imgs[2])["nullNote"] == ""
        # a stratified and a plain run of one name are never pooled across images
        for src in ("neighbourStats", "spatialPattern")
            keep, n_skip = Cecelia.matching_run_images(imgs, Cecelia.IMAGE_METRIC_SOURCES[src], "a")
            @test count(keep) == 1 && n_skip == 1
        end
        r = image_metric_summary([imgs[1]], ["i1"], "spatialPattern", "points"; measure = "nnRatio")
        @test r["nullNote"] == Cecelia.null_model_note(s1)
        r = image_metric_summary([imgs[2]], ["i2"], "neighbourStats", "points"; measure = "logOdds")
        @test r["nullNote"] == ""
    finally
        foreach(d -> rm(d; recursive = true, force = true), tds)
    end
end
