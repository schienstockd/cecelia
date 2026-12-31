# ── Spatial + neighbours + region-clustering testsets ─────────────────
# Six sections covering: Cohort metrics — branching anisotropy (Figure 4 panel D x-axis
# aggregation), cellNeighbours QC findings (pure helper), aggregate DBSCAN ids
# (Clustering.jl), cellContacts target-name sanitisation, neighbourStats spec (graph knobs
# live on the graph, not here), and clustRegions spec (graph knobs moved out with the
# graph). Extracted from suite.jl to keep it small enough to merge without EOF conflicts on
# every append. The extracted file loads inside this file's aggregating testset scope, so
# any helpers defined earlier in suite.jl are still in scope (lexical include).
#
# No `@__DIR__` scans in the extracted range — no path rewrites needed.

# Cohort QC must aggregate the per-image anisotropy readout — it is Figure 4 panel D's x-axis
# (SPATIAL_ANISOTROPY_PLAN Decision 6), so dropping it from COHORT_METRICS silently removes
# the plot's data source.
@testset "Cohort metrics — branching anisotropy" begin
    @test "anisotropy" in COHORT_METRICS["segment.branching"]
    @test "nBranches" in COHORT_METRICS["segment.branching"]

    # `anisotropy` is the first RATIO metric in a cohort list otherwise made of counts, so
    # check the outlier rule behaves on 0–1 values at the magnitudes real data produces
    # (EaMaVq measures ≈ 0.32). The modified-z path is scale-free, but the MAD==0 fallback
    # is a RELATIVE departure, so tiny numbers are where it would misbehave if anywhere.
    r = Cecelia._cohort_outliers(Dict("a" => 0.31, "b" => 0.33, "c" => 0.30, "d" => 0.09))
    @test haskey(r.outliers, "d") && !haskey(r.outliers, "a")
    # …and a cohort that merely spans the normal 0.1–0.4 band must NOT flag anything: real
    # tissue varies this much, and a false "outlier" on every low-anisotropy image is noise.
    @test isempty(Cecelia._cohort_outliers(
        Dict("a" => 0.12, "b" => 0.21, "c" => 0.30, "d" => 0.38)).outliers)
end

# ── Dispatch + param validation — ClustPops (clustPops.cluster, set-scope) ───


@testset "cellNeighbours QC findings (pure helper)" begin
    # objective graph metrics → advisory findings; only the unambiguous problems flag
    @test isempty(Cecelia._neighbours_qc_findings(100, 500, 0.1))        # healthy graph → no finding
    @test only(Cecelia._neighbours_qc_findings(0, 0, 0.0))["code"]   == "spatial.no_cells"
    @test only(Cecelia._neighbours_qc_findings(100, 0, 0.0))["code"] == "spatial.no_edges"
    @test only(Cecelia._neighbours_qc_findings(100, 40, 0.7))["code"] == "spatial.many_isolated"
    @test isempty(Cecelia._neighbours_qc_findings(100, 40, 0.3))         # some isolated, under half → fine
    # Delaunay is cut at the same radius, so it isolates the same cells as a radius graph: not offered as a
    # way out (python/cecelia/tests/test_neighbour_graph_definition.py)
    for args in ((100, 0, 0.0), (100, 40, 0.7))
        advice = only(Cecelia._neighbours_qc_findings(args...))["long"]
        @test !occursin("Delaunay", advice) && occursin("radius", advice) && occursin("frames with few cells", advice)
    end
    # sparse graph: a radius-pruned Delaunay at mean degree 2.2 made region clustering meaningless
    sparse = only(Cecelia._neighbours_qc_findings(100, 110, 0.1, 2.2))
    @test sparse["code"] == "spatial.sparse_graph"
    @test sparse["level"] == "warn"
    @test occursin("2.2", sparse["long"])
    @test haskey(Cecelia.QC_TEXT, "spatial.sparse_graph")
    @test isempty(Cecelia._neighbours_qc_findings(100, 700, 0.0, 14.6))  # a validated graph → fine
    @test isempty(Cecelia._neighbours_qc_findings(100, 150, 0.0, 3.0))   # at the threshold → fine
    # the more specific findings win: no edges / mostly isolated are not also reported as sparse
    @test only(Cecelia._neighbours_qc_findings(100, 0, 0.0, 0.0))["code"]  == "spatial.no_edges"
    @test only(Cecelia._neighbours_qc_findings(100, 40, 0.7, 0.8))["code"] == "spatial.many_isolated"
end

@testset "fixed-window graphs: no edges is not a finding" begin
    # a window graph places cells on tiles and has no edges by design — the edge checks must not fire
    @test isempty(Cecelia._window_graph_qc_findings(500))
    @test only(Cecelia._window_graph_qc_findings(0))["code"] == "spatial.no_cells"
    win = Dict{String,Any}("method" => "windows", "nCells" => 500, "nEdges" => 0, "tile" => 25.0)
    @test isempty(Cecelia._loaded_graph_findings(win, "w50"))
    # the same metrics without the method tag are an edgeless cell graph, and do flag
    @test only(Cecelia._loaded_graph_findings(delete!(copy(win), "method"), "w50"))["code"] == "spatial.no_edges"
    p = Cecelia.parse_cell_neighbours_params(Dict{String,Any}("neighbourMethod" => "windows", "windowSize" => 40))
    @test p.neighbourMethod == "windows" && p.windowSize === 40.0
    @test Cecelia.parse_cell_neighbours_params(Dict{String,Any}()).windowSize === 50.0
    # region pooling: the closed set the runner understands (spatial_utils.POOLINGS)
    @test Cecelia.REGION_POOLINGS == ("frame", "track", "movie")
    d = mktempdir(); q = joinpath(d, "region_qc.json")
    write(q, JSON3.write(Dict("windowGraph" => true)))
    @test Cecelia._region_qc_flag(q, "windowGraph") && !Cecelia._region_qc_flag(q, "otherAllZero")
    @test !Cecelia._region_qc_flag(joinpath(d, "absent.json"), "windowGraph")
end

# "Neighbourhood over" follows the picked graph: a window graph pools per frame or over the movie, a cell
# graph per frame or per track, and a track needs frames. The form check and Run share this one rule.
@testset "region pooling follows the graph kind" begin
    P = Cecelia.region_pooling_problem
    for k in (:window, :frames, :pooled)
        @test P("frame", [k, k]) === nothing                    # per frame works on any graph
    end
    @test P("track", [:frames]) === nothing
    @test P("movie", [:window]) === nothing
    @test occursin("needs a cell graph", P("track", [:window]))
    @test occursin("built per frame", P("track", [:frames, :pooled]))
    @test occursin("needs a window graph", P("movie", [:frames]))
    @test occursin("on some images", P("frame", [:window, :frames]))
    @test P("track", [nothing]) === nothing                     # no graph: Run reports that itself
    @test occursin("pick one of", P("tile", [:frames]))

    # the kind is read off the file: the window fixture carries its grid, the cross graph is per frame
    cross = normpath(joinpath(test_projects_dir(), "..", "graph-cross"))
    if !isdir(cross)
        @test_skip "graph-cross fixture (missing)"
    else
        @test Cecelia.region_graph_kind(joinpath(cross, "win.h5ad")) === :window
        @test Cecelia.region_graph_kind(joinpath(cross, "cross.h5ad")) === :frames
        @test Cecelia.region_graph_kind(joinpath(cross, "absent.h5ad")) === nothing
    end

    # the form's verdict: silent with no graph, a fail naming the mismatch, else the graph's kind
    A = Cecelia._region_pooling_advisory
    @test A("track", "w50", [nothing, nothing]) === nothing
    bad = A("track", "w50", [:window, nothing])
    @test bad.severity == "fail" && occursin("needs a cell graph", bad.message)
    ok = A("movie", "w50", [:window])
    @test ok.severity == "ok" && ok.message == "\"w50\" is a window graph"
    @test A("frame", "r30", [:frames]).message == "\"r30\" is a cell graph"
    @test A("frame", "all", [:pooled]).tip == "Each frame"

    # the form re-asks when the graph changes: the server stamps the sibling it reads
    spec = Dict{String,Any}("params" => Any[Dict{String,Any}("key" => "pooling"),
                                            Dict{String,Any}("key" => "graphSuffix")])
    Cecelia.stamp_backend_advisories!(spec, "clustRegions.cluster")
    @test spec["params"][1]["backendAdvisory"] === true
    @test spec["params"][1]["advisoryReloadOn"] == ["graphSuffix"]
    @test !haskey(spec["params"][2], "backendAdvisory")
end

@testset "clustRegions carries the neighbour graph's sparse-graph QC (#1771)" begin
    # the region runner banks per-image `graphMetrics` of the graph it loaded; the run's QC must flag a
    # sparse one with the graph task's own finding — per image, not pooled across the set
    d = mktempdir(); p = joinpath(d, "region_qc.json")
    open(p, "w") do io
        JSON3.write(io, Dict("nClusters" => 3, "perSegment" => [
            Dict("uID" => "sparse", "valueName" => "B", "n" => 50, "nClusters" => 3, "largestClusterFrac" => 0.4),
            Dict("uID" => "sparse", "valueName" => "T", "n" => 50, "nClusters" => 3, "largestClusterFrac" => 0.4),
            Dict("uID" => "dense",  "valueName" => "B", "n" => 50, "nClusters" => 3, "largestClusterFrac" => 0.4)],
            "graphMetrics" => Dict(
                "sparse" => Dict("nCells" => 100, "nEdges" => 110, "meanDegree" => 2.2, "isolatedFrac" => 0.1),
                "dense"  => Dict("nCells" => 100, "nEdges" => 700, "meanDegree" => 14.6, "isolatedFrac" => 0.0))))
    end
    gf = Cecelia._region_graph_findings(p, "r30")
    @test collect(keys(gf)) == ["sparse"]                              # the dense image is clean
    f = only(gf["sparse"])
    @test f["code"] == "spatial.sparse_graph"                          # the graph task's key + text
    @test f["detail"]["meanDegree"] == 2.2 && f["detail"]["graphSuffix"] == "r30"
    # an older run (no graphMetrics), a missing or an unreadable file → no findings, never a throw
    @test isempty(Cecelia._region_graph_findings(Dict{String,Any}("nClusters" => 3), "r30"))
    @test isempty(Cecelia._region_graph_findings(joinpath(d, "absent.json"), "r30"))
    bad = joinpath(d, "bad.json"); write(bad, "{ not json")
    @test isempty(Cecelia._region_graph_findings(bad, "r30"))

    # banked into the run's own QC: every segment doc of the sparse image carries it, the dense one not
    imgs = [CciaImage(; uid = "sparse", dir = mktempdir()), CciaImage(; uid = "dense", dir = mktempdir())]
    Cecelia.write_cluster_qc!(imgs, "clustRegions.cluster", p; suffix = "reg", image_findings = gf)
    codes(img, vn) = [String(x["code"]) for x in read_qc(img, "clustRegions.cluster", vn)["findings"]]
    @test "spatial.sparse_graph" in codes(imgs[1], "B.reg")
    @test "spatial.sparse_graph" in codes(imgs[1], "T.reg")
    @test !("spatial.sparse_graph" in codes(imgs[2], "B.reg"))
end


# Cell region on window graphs (docs/todo/REGION_WINDOWS_PLAN.md): Blended by default, Nearest window
# as the option; the runner's per-image blend QC is banked as the run's QC metrics, region runs only.
@testset "clustRegions cell region: param, advisory, blend QC banked" begin
    P = Cecelia.parse_clust_regions_params
    @test P(Dict{String,Any}()).cellRegion == "blended"
    @test P(Dict{String,Any}("cellRegion" => "nearest")).cellRegion == "nearest"
    @test Cecelia.REGION_CELL_MODES == ("blended", "nearest")
    spec = JSON3.read(read(Cecelia._spec_path(ClustRegions()), String))
    cr = only(filter(p -> get(p, :key, "") == "cellRegion", spec[:params]))
    @test cr[:default] == "blended"
    @test Set(String(o[:value]) for o in cr[:options]) == Set(Cecelia.REGION_CELL_MODES)

    A = Cecelia._region_cell_mode_advisory
    @test A("blended", "w40", [nothing]) === nothing
    @test occursin("cell graph", A("blended", "r30", [:frames]).message)
    @test occursin("blends", A("blended", "w40", [:window]).message)
    @test occursin("tile", A("nearest", "w40", [:window]).message)

    d = mktempdir(); p = joinpath(d, "region_qc.json")
    blend = Dict("speckleBlended" => 0.012, "speckleNearest" => 0.004, "borderShareBlended" => 0.3,
                 "borderShareNearest" => 1.0, "blendChangedFrac" => 0.21, "interiorFlipFrac" => 0.01,
                 "windowsWithoutPoint" => 2)
    open(p, "w") do io
        JSON3.write(io, Dict("nClusters" => 3, "cellRegion" => "blended",
            "perSegment" => [Dict("uID" => "i1", "valueName" => "T", "n" => 50, "nClusters" => 3,
                                  "largestClusterFrac" => 0.4)],
            "blendQc" => Dict("i1" => merge(blend, Dict("borderShareNearest" => nothing)))))
    end
    bm = Cecelia._region_blend_metrics(p)
    @test bm["i1"]["interiorFlipFrac"] == 0.01 && !haskey(bm["i1"], "borderShareNearest")   # null dropped
    @test isempty(Cecelia._region_blend_metrics(joinpath(d, "absent.json")))
    img = CciaImage(; uid = "i1", dir = mktempdir())
    Cecelia.write_cluster_qc!([img], "clustRegions.cluster", p; suffix = "reg", image_metrics = bm)
    m = read_qc(img, "clustRegions.cluster", "T.reg")["metrics"]
    for k in ("speckleBlended", "speckleNearest", "borderShareBlended", "blendChangedFrac",
              "interiorFlipFrac", "windowsWithoutPoint")
        @test m[k] == blend[k]
    end
    @test m["nCells"] == 50 && m["nClusters"] == 3                   # the cluster counts still there
    for k in ("interiorFlipFrac", "speckleBlended")
        @test k in COHORT_METRICS["clustRegions.cluster"]
    end
    # the shared writer is unchanged for the other clusterings: no image_metrics, no blend keys
    img2 = CciaImage(; uid = "i1", dir = mktempdir())
    Cecelia.write_cluster_qc!([img2], "clustPops.cluster", p; suffix = "reg")
    @test !haskey(read_qc(img2, "clustPops.cluster", "T.reg")["metrics"], "interiorFlipFrac")
end

@testset "aggregate DBSCAN ids (Clustering.jl)" begin
    # two dense blobs + one far noise point → two aggregates, noise = id 0
    coords = [0.0 0.0; 0.1 0.1; 0.2 0.0; 5.0 5.0; 5.1 5.1; 5.2 5.0; 50.0 50.0]
    ids = Cecelia._aggregate_ids(coords, 0.5, 2)
    @test length(unique(ids[ids .> 0])) == 2                          # two aggregates
    @test ids[end] == 0                                               # far point is noise
    @test count(==(0), ids) == 1                                      # exactly one noise point
    # too-few points → all noise
    @test all(Cecelia._aggregate_ids([0.0 0.0; 0.1 0.1], 0.5, 5) .== 0)
end

# On a timecourse aggregates are found per frame. One stationary cell seen in 6 frames is 6 coincident
# points: pooled (`nothing` frames) they are an "aggregate" of one cell; per frame each is alone → noise.
# Two real 3-cell blobs in different frames keep distinct ids (offset across frames).
@testset "aggregate DBSCAN is per frame" begin
    track = zeros(6, 2); tT = Float64.(0:5)
    @test all(Cecelia._aggregate_ids_by_frame(track, nothing, 1.0, 3) .== 1)
    @test all(Cecelia._aggregate_ids_by_frame(track, tT, 1.0, 3) .== 0)
    blobs = [0.0 0.0; 0.1 0.0; 0.0 0.1; 0.0 0.0; 0.1 0.0; 0.0 0.1]; bT = [0.0, 0.0, 0.0, 1.0, 1.0, 1.0]
    ids = Cecelia._aggregate_ids_by_frame(blobs, bT, 1.0, 3)
    @test ids[1:3] == [1, 1, 1] && ids[4:6] == [2, 2, 2]
    # the DEFAULT run splits by frame — pooling is the opt-in
    @test Cecelia.parse_detect_aggregates_params(Dict{String,Any}()).perTimepoint === true
end

# The pure steps of a named aggregate run (aggregate_runs.jl) — each on the smallest case that shows
# its rule. Coordinates in µm, one row per cell.
@testset "aggregate run steps: exclude, isolate, cap, link, preceded" begin
    # exclusion is per frame: the reference cell in frame 1 does not exclude a frame-0 cell beside it
    c = [0.0 0.0; 10.0 0.0]; f = [0.0, 0.0]
    @test Cecelia._within_mask(c, f, [1.0 0.0], [0.0], 2.0) == [true, false]
    @test Cecelia._within_mask(c, f, [1.0 0.0], [1.0], 2.0) == [false, false]
    @test Cecelia._within_mask(c, f, [1.0 0.0], [0.0], 0.0) == [false, false]      # 0 µm = off
    # isolated = no other cell within eps in ITS frame; a lone row in a frame is isolated
    c = [0.0 0.0; 1.0 0.0; 20.0 0.0; 0.5 0.0]; f = [0.0, 0.0, 0.0, 1.0]
    @test Cecelia._isolated_mask(c, f, 2.0) == [false, false, true, true]
    # the size cap drops whole aggregates above it; 0 = no cap
    @test Cecelia._cap_aggregates([1, 1, 1, 2, 2, 0], 2) == [0, 0, 0, 2, 2, 0]
    @test Cecelia._cap_aggregates([1, 1, 1], 0) == [1, 1, 1]
    # linking: nearest open track within the step, across a gap ≤ max_gap; one event per track per frame
    fr = [0.0, 1.0, 3.0, 9.0]; cc = [0.0 0.0; 1.0 0.0; 2.0 0.0; 2.0 0.0]
    ev = Cecelia._link_events(fr, cc, 2, 1.5)
    @test ev[1] == ev[2] == ev[3] && ev[4] != ev[1]                                  # 3→9 is past the gap
    two = Cecelia._link_events([0.0, 1.0, 1.0], [0.0 0.0; 0.2 0.0; 0.4 0.0], 1, 1.0)
    @test two[2] == two[1] && two[3] != two[1]                                       # never two per frame
    # preceded: share of the look-back frames with a reference point near where the event began
    ref = Cecelia._points_by_frame([0.0 0.0; 0.0 0.0; 50.0 0.0], [2.0, 3.0, 4.0])
    @test Cecelia._preceded_fraction(5.0, [0.0, 0.0], ref, 4, 1.0, 0.0) ≈ 0.5      # frames 1–4: 2 and 3 hit
    @test isnan(Cecelia._preceded_fraction(0.0, [0.0, 0.0], ref, 4, 1.0, 0.0))      # nothing before frame 0
    # events: an aggregate links as ONE event at its members' mean; isolated cells link on their own
    ids = [1, 1, 0, 2, 2, 0]; iso = [false, false, true, false, false, true]
    cs  = [0.0 0.0; 1.0 0.0; 30.0 0.0; 0.2 0.0; 1.2 0.0; 30.5 0.0]; fs = [0.0, 0.0, 0.0, 1.0, 1.0, 1.0]
    e = Cecelia._aggregate_events(ids, iso, cs, fs, 1, 2.0)
    @test e[1] == e[2] == e[4] == e[5] && e[3] == e[6] && e[3] != e[1]
    @test Cecelia._event_frames(e, fs) == fill(2.0, 6)
    @test Cecelia._event_frames([0, 1], [0.0, 0.0])[1] |> isnan
    # names: the `#<name>` run separator; "" = the unnamed legacy columns; the run's own pops and QC key
    @test Cecelia.aggregate_col("flow", "is.aggregate", "single") == "flow.cell.is.aggregate#single"
    @test Cecelia.aggregate_col("flow", "is.aggregate", "") == "flow.cell.is.aggregate"
    @test Cecelia.aggregate_pop_names("single") == ("_aggregated_single", "_isolated_single")
    @test Cecelia.pop_category("flow", "/frag/_isolated_single") == "aggregated"
    @test Cecelia.aggregate_run_name(Dict{String,Any}()) == "default"
    # the name is what a run's params are banked and restored under (TaskRunner `onParamCommit`)
    @test Cecelia.task_params_name("spatialAnalysis.detectAggregates", Dict{String,Any}("aggregateName" => "single")) == "single"
    @test Cecelia.task_params_name("spatialAnalysis.aggregatesMeshes", Dict{String,Any}("aggregateName" => "clumps")) == "clumps"
    # the run's flags and event measures plot as quantities, its ids stay out of the measure picker
    @test !Cecelia._is_categorical_col([0, 1, 1], "flow.cell.is.isolated#single")
    @test !Cecelia._is_categorical_col([2, 5, 5], "flow.cell.aggregate.frames#single")
end

# Two named runs on one segmentation sit side by side; a re-run under a name replaces only that name,
# including the event columns an earlier run of it wrote and this one does not.
@testset "detectAggregates named runs coexist (KDIeEm)" begin
    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    if !have_fixture(h5)
        @test_skip "detectAggregates named runs (fixture missing)"
    else
        td = mktempdir(); mkpath(joinpath(td, "labelProps"))
        cp(h5, joinpath(td, "labelProps", "B.h5ad"))
        img = CciaImage(uid="KDIeEm", dir=td)
        img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"
        img.meta["TimeIncrement"] = 15; img.meta["TimeIncrementUnit"] = "second"   # linking is set in minutes
        m = PopulationTree(pop_type="flow", value_name="B")
        add_pop!(m, "all"; gate=RectangleGate("mean_intensity_0", "mean_intensity_1", -1e12, 1e12, -1e12, 1e12))
        save_pop_tree!(m, img)
        run(ps) = Cecelia._run_task(DetectAggregates(), img, Dict{String,Any}(ps...); on_log = _ -> nothing)
        obs() = col_names(label_props(img; value_name="B"); data_type = :obs)
        @test run(["pops" => ["B/all"], "aggregateName" => "clumps", "clustDiameter" => 30.0, "minCells" => 3]) !== nothing
        @test run(["pops" => ["B/all"], "aggregateName" => "single", "clustDiameter" => 10.0, "minCells" => 3,
                   "linkEvents" => true, "precededPops" => ["B/all"]]) !== nothing
        @test all(c -> c in obs(), ["flow.cell.is.aggregate#clumps", "flow.cell.is.isolated#clumps",
                                    "flow.cell.is.aggregate#single", "flow.cell.aggregate.event_id#single",
                                    "flow.cell.aggregate.frames#single", "flow.cell.aggregate.preceded#single"])
        @test !("flow.cell.aggregate.event_id#clumps" in obs())                    # linking was off
        d = label_props(img; value_name="B") |>
            select_cols(["flow.cell.is.isolated#single", "flow.cell.aggregate.event_id#single",
                         "flow.cell.aggregate.frames#single", "flow.cell.is.aggregate#single"]) |> as_df
        iso = coalesce.(d[!, "flow.cell.is.isolated#single"], 0.0) .> 0
        @test any(iso)
        @test all(coalesce.(d[iso, "flow.cell.aggregate.event_id#single"], 0.0) .> 0)  # every isolated cell is an event
        @test !any(iso .& (coalesce.(d[!, "flow.cell.is.aggregate#single"], 0.0) .> 0)) # never both
        @test all(≥(1), skipmissing(filter(!isnan, d[iso, "flow.cell.aggregate.frames#single"])))
        # both runs' populations exist under the input pop
        pm = load_pop_tree(img; value_name="B", pop_type="flow")
        @test all(p -> p in pop_paths(pm), ["/all/_aggregated_clumps", "/all/_isolated_single"])
        # re-run "single" without linking: its event columns go, "clumps" is untouched
        before = label_props(img; value_name="B") |> select_cols(["flow.cell.aggregate.id#clumps"]) |> as_df
        @test run(["pops" => ["B/all"], "aggregateName" => "single", "clustDiameter" => 10.0, "minCells" => 3]) !== nothing
        @test !any(c -> startswith(c, "flow.cell.aggregate.") && endswith(c, "#single") &&
                        !endswith(c, "aggregate.id#single"), obs())
        after = label_props(img; value_name="B") |> select_cols(["flow.cell.aggregate.id#clumps"]) |> as_df
        @test isequal(before, after)
        rm(td; recursive=true)
    end
end

# End to end on a real tracked timecourse: every aggregate lies within one frame, and `clustDiameter`
# is µm. On the calibrated copy (0.5 µm x/y, 2 µm z) the task's groups are DBSCAN's on the µm centroids
# worked out here from the raw pixel columns; the same DBSCAN in pixels must group differently, or the
# check could not tell a missing conversion.
@testset "detectAggregates aggregates within a frame, in µm" begin
    fx = fixture_for(:cells, :movie, :calibrated)    # a fresh temp copy: the task writes into it
    if fx === nothing
        @test_skip "detectAggregates per-frame (calibrated fixture missing)"
    else
        img = Cecelia._load_image(fx.dir)
        @test img_is_calibrated(img)
        m = PopulationTree(pop_type="flow", value_name="B")
        add_pop!(m, "all"; gate=RectangleGate("mean_intensity_0", "mean_intensity_1", -1e12, 1e12, -1e12, 1e12))
        save_pop_tree!(m, img)
        res = Cecelia._run_task(DetectAggregates(), img,
                                Dict{String,Any}("pops" => ["B/all"], "clustDiameter" => 30.0, "minCells" => 3);
                                on_log = _ -> nothing)
        @test res !== nothing
        # an unnamed run is the `default` run
        idcol = "flow.cell.aggregate.id#default"
        out = label_props(img; value_name="B") |> v -> view_centroid_cols(v; order = [:x, :y, :z]) |>
              select_cols([idcol, "centroid_t"]) |> as_df
        frames_of = Dict{Float64,Set{Float64}}()
        for (a, t) in zip(out[!, idcol], out.centroid_t)
            (ismissing(a) || a <= 0) && continue
            push!(get!(frames_of, a, Set{Float64}()), t)
        end
        @test !isempty(frames_of)
        @test all(length(ts) == 1 for ts in values(frames_of))

        # the grouping as a set of label sets — DBSCAN's ids are arbitrary, its partition is not
        groups(ids) = Set(Set(out.label[ids .== k]) for k in unique(ids) if k > 0)
        px  = hcat(out.centroid_x, out.centroid_y, out.centroid_z)
        um  = px .* [0.5 0.5 2.0]
        got = groups(Int.(coalesce.(out[!, idcol], 0.0)))
        want    = groups(Cecelia._aggregate_ids_by_frame(um, out.centroid_t, 30.0, 3))
        want_px = groups(Cecelia._aggregate_ids_by_frame(px, out.centroid_t, 30.0, 3))
        @test want != want_px                    # the units change the answer on this data
        @test got == want
    end
end



@testset "cellContacts target-name sanitisation" begin
    # obs column suffix — nothing to do with param validation, which is swept above
    @test Cecelia._contact_target("flow", ["T/qc"]) == "flow.T_qc"
    @test Cecelia._contact_target("flow", ["B/qc", "T/qc"]) == "flow.B_qc+T_qc"
end

# Several targets → one column set each (#1734); grouped by population path
# with the segmentation prefix stripped, so one population split across segmentations stays one group.
@testset "cellContacts target groups" begin
    g = Cecelia._contact_target_groups
    @test g(["B/T", "B/DC"]) == [["B/T"], ["B/DC"]]                      # two targets, first-picked order
    @test g(["B/T", "C/T", "B/DC"]) == [["B/T", "C/T"], ["B/DC"]]        # same pop, two segmentations
    @test g(["B/T", "B/DC"]; combine = true) == [["B/T", "B/DC"]]        # opt-in pooled form
    @test g(["B/T", "B/T"]) == [["B/T"]]                                 # duplicate pick
    @test Cecelia.parse_cell_contacts_params(Dict{String,Any}()).combineTargets === false
    @test Cecelia.parse_contacts_meshes_params(Dict{String,Any}()).combineTargets === false
    @test Cecelia.parse_contacts_meshes_params(Dict{String,Any}()).checkContained === false
    @test Cecelia.parse_cell_contacts_params(Dict{String,Any}("combineTargets" => true)).combineTargets
    for task in (CellContacts(), ContactsMeshes())
        good = Dict{String,Any}("popsA" => ["B/a"], "popsB" => ["B/b"], "maxContactDist" => 5.0,
                                "combineTargets" => true)
        @test begin validate_params(task, good); true end
        @test_throws ParamValidationError validate_params(task, merge(good, Dict{String,Any}("combineTargets" => "yes")))
    end
end

# cellContacts on a timecourse searches per frame. A at t=0 sits on top of where B is at t=1 but
# 5 µm from B at t=0: the pooled search (still-image path, `nothing` frames) pairs it across frames
# at 0 µm — the bug — while the per-frame search finds the same-frame B. An A frame with no B → NaN, 0.
@testset "cellContacts nearest B is per frame" begin
    aC = [0.0 0.0 0.0; 50.0 0.0 0.0];  aT = [0.0, 2.0]
    bC = [5.0 0.0 0.0; 0.0 0.0 0.0];   bL = [11, 22];  bT = [0.0, 1.0]
    d, id = Cecelia._nearest_contacts(aC, nothing, bC, bL, nothing)
    @test d[1] == 0.0 && id[1] == 22.0              # cross-frame pairing when frames are ignored
    d, id = Cecelia._nearest_contacts(aC, aT, bC, bL, bT)
    @test d[1] == 5.0 && id[1] == 11.0              # same-frame B only
    @test isnan(d[2]) && id[2] == 0.0               # no B in frame 2
end

# What the Methods text states: a cell in both populations finds its nearest OTHER cell, never itself (#3440).
@testset "cellContacts — a cell also in the target is matched to its nearest other cell" begin
    c = [0.0 0.0; 3.0 0.0; 10.0 0.0]
    ks = [("B", 11), ("B", 22), ("B", 33)]
    d, id = Cecelia._nearest_contacts(c, nothing, c, [11, 22, 33], nothing; keys = (ks, ks))
    @test d == [3.0, 3.0, 7.0] && id == [22.0, 11.0, 22.0]
    # alone in its frame: no distance, as for a frame without a target cell
    d, id = Cecelia._nearest_contacts(c, [0.0, 0.0, 1.0], c, [11, 22, 33], [0.0, 0.0, 1.0]; keys = (ks, ks))
    @test d[1:2] == [3.0, 3.0] && isnan(d[3]) && id == [22.0, 11.0, 0.0]
    # the same label in another segmentation is another cell, also when both sit on one spot
    d, id = Cecelia._nearest_contacts(c[1:1, :], nothing, c, [11, 22, 33], nothing;
                                      keys = ([("B", 11)], [("C", 11), ("C", 22), ("C", 33)]))
    @test d == [0.0] && id == [11.0]
end

@testset "cellContacts within one population, and a target that lost its cells" begin
    td = mktempdir(); xs = [0, 4, 104, 200, 201, 203]
    write_tiny_table(joinpath(td, "labelProps", "A.h5ad"), [(i, 0, 0) for i in 1:6]; place = l -> (xs[l], 0, l))
    img = CciaImage(uid = "tiny", dir = td); img.label_props["A"] = "A.h5ad"; img.label_props["_active"] = "A"
    gates!(t_from) = begin
        m = PopulationTree(pop_type = "flow", value_name = "A")
        add_pop!(m, "a"; filter_measure = "area", filter_fun = "lt", filter_values = 3.5)      # cells 1–3
        add_pop!(m, "t"; filter_measure = "area", filter_fun = "gt", filter_values = t_from)   # cells 4–6, or none
        save_pop_tree!(m, img)
    end
    run(popsB) = Cecelia._run_task(CellContacts(), img, Dict{String,Any}("popsA" => ["A/a"], "popsB" => popsB,
        "maxContactDist" => 100.0); on_log = _ -> nothing)
    col(k, t) = "flow.cell.$k#$t"
    of_a(k, t) = sort(label_props(img; value_name = "A") |> select_cols([col(k, t)]) |> as_df, :label)[1:3, col(k, t)]
    gates!(3.5)
    @test run(["A/a", "A/t"]) !== nothing
    # by hand: 1 and 2 are 4 µm apart, 3 is 100 from 2 (a distance equal to the threshold counts)
    @test of_a("min_distance", "flow.A_a") == [4.0, 4.0, 100.0] && of_a("contact_id", "flow.A_a") == [2.0, 1.0, 2.0]
    @test of_a("min_distance", "flow.A_t") == [200.0, 196.0, 96.0] && of_a("contact", "flow.A_t") == [0.0, 0.0, 1.0]
    # "t" loses its cells: beside another target, and as the only one (#3442)
    for popsB in (["A/a", "A/t"], ["A/t"])
        gates!(3.5); run(["A/t"]); @test of_a("contact", "flow.A_t") == [0.0, 0.0, 1.0]
        gates!(1000.0)
        @test (run(popsB) === nothing) == (length(popsB) == 1)
        @test of_a("contact", "flow.A_t") == of_a("contact_id", "flow.A_t") == [0.0, 0.0, 0.0]
        @test all(isnan, of_a("min_distance", "flow.A_t"))
    end
    rm(td; recursive = true)
end

# End to end on a real tracked timecourse: every contact pair must share a frame.
@testset "cellContacts pairs within a frame (KDIeEm)" begin
    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    if !have_fixture(h5)
        @test_skip "cellContacts per-frame (fixture missing)"
    else
        td = mktempdir(); mkpath(joinpath(td, "labelProps"))
        cp(h5, joinpath(td, "labelProps", "B.h5ad"))
        img = CciaImage(uid="KDIeEm", dir=td)
        img.label_props["B"] = "B.h5ad"; img.label_props["_active"] = "B"
        full = label_props(img; value_name="B") |> select_cols(["mean_intensity_0", "centroid_t"]) |> as_df
        @test length(unique(full.centroid_t)) > 1
        thr = sort(full.mean_intensity_0)[cld(nrow(full), 2)]
        m = PopulationTree(pop_type="flow", value_name="B")
        add_pop!(m, "hi"; gate=RectangleGate("mean_intensity_0", "mean_intensity_1", thr, 1e12, -1e12, 1e12))
        add_pop!(m, "lo"; gate=RectangleGate("mean_intensity_0", "mean_intensity_1", -1e12, thr, -1e12, 1e12))
        save_pop_tree!(m, img)
        obs0 = col_names(label_props(img; value_name="B"); data_type = :obs)
        declared = Cecelia.task_written_columns(CellContacts(), img,
                                                Dict{String,Any}("popsA" => ["B/hi"], "popsB" => ["B/lo"]))
        res = Cecelia._run_task(CellContacts(), img,
                                Dict{String,Any}("popsA" => ["B/hi"], "popsB" => ["B/lo"], "maxContactDist" => 10.0);
                                on_log = _ -> nothing)
        @test res !== nothing
        # the columns it declares (run_write_check) are the ones it writes
        @test sort(declared) == sort(setdiff(col_names(label_props(img; value_name="B"); data_type = :obs), obs0))
        @test res["targets"] == ["flow.B_lo"]
        idcol = "flow.cell.contact_id#$(only(res["targets"]))"
        out = label_props(img; value_name="B") |> select_cols([idcol, "centroid_t"]) |> as_df
        t_of = Dict(zip(full.label, full.centroid_t))
        paired = [(l, Int(c)) for (l, c) in zip(out.label, out[!, idcol]) if !ismissing(c) && isfinite(c) && c > 0]
        @test !isempty(paired)
        @test all(t_of[a] == t_of[b] for (a, b) in paired)

        # maxContactDist is µm: on a calibrated image (0.5 µm x/y, 2 µm z) each A cell's min distance is
        # the brute-force same-frame minimum over the B cells, in µm — not in pixels
        merge!(img.meta, Dict("PhysicalSizeX" => "0.5", "PhysicalSizeY" => "0.5", "PhysicalSizeZ" => "2.0"))
        res = Cecelia._run_task(CellContacts(), img,
                                Dict{String,Any}("popsA" => ["B/hi"], "popsB" => ["B/lo"], "maxContactDist" => 10.0);
                                on_log = _ -> nothing)
        dcol = "flow.cell.min_distance#$(only(res["targets"]))"
        xyz = label_props(img; value_name="B") |> v -> view_centroid_cols(v; order = [:x, :y, :z]) |>
              select_cols(["mean_intensity_0", "centroid_t", dcol]) |> as_df
        isA = xyz.mean_intensity_0 .>= thr; isB = xyz.mean_intensity_0 .<= thr   # both gates include thr
        um(i) = (0.5 * xyz.centroid_x[i], 0.5 * xyz.centroid_y[i], 2.0 * xyz.centroid_z[i])
        brute(i) = minimum((sqrt(sum(abs2, um(i) .- um(j))) for j in findall(isB)      # never itself (#3440)
                            if j != i && xyz.centroid_t[j] == xyz.centroid_t[i]); init = Inf)
        checked = 0
        for i in findall(isA)
            want = brute(i); got = xyz[i, dcol]
            isfinite(want) || continue
            checked += 1
            @test got ≈ want rtol = 1e-4
        end
        @test checked > 0
        rm(td; recursive=true)
    end
end

# End to end, several targets on a real image: per-target columns, each searching only its own target;
# `combineTargets` = today's pooled set (= the per-target minimum); the same population in two
# segmentations = one set. Intensity tertiles of KDIeEm's B give A ("lo") and two targets ("mid", "hi");
# segmentation "C" is KDIeEx (a known third of B's cells gone) and its "mid" gate takes the TOP band, so
# `B/mid` + `C/mid` is the minimum of two different distance sets: dropping or doubling either shows.
@testset "cellContacts one column set per target (KDIeEm)" begin
    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    if !have_fixture(h5)
        @test_skip "cellContacts per target (fixture missing)"
    else
        td = mktempdir(); mkpath(joinpath(td, "labelProps"))
        cp(h5, joinpath(td, "labelProps", "B.h5ad"))
        distinct_image!(td; value_name = "C", tracks = false)
        img = CciaImage(uid="KDIeEm", dir=td)
        img.label_props["B"] = "B.h5ad"; img.label_props["C"] = "C.h5ad"; img.label_props["_active"] = "B"
        full = label_props(img; value_name="B") |> select_cols(["mean_intensity_0"]) |> as_df
        v = sort(full.mean_intensity_0); t1 = v[cld(nrow(full), 3)]; t2 = v[cld(2 * nrow(full), 3)]
        for vn in ("B", "C")
            m = PopulationTree(pop_type="flow", value_name=vn)
            band(lo, hi) = RectangleGate("mean_intensity_0", "mean_intensity_1", lo, hi, -1e12, 1e12)
            add_pop!(m, "lo"; gate=band(-1e12, t1))
            add_pop!(m, "mid"; gate=vn == "B" ? band(t1, t2) : band(t2, 1e12))
            add_pop!(m, "hi"; gate=band(t2, 1e12)); add_pop!(m, "none"; gate=band(1e11, 1e12))
            save_pop_tree!(m, img)
        end
        labs(pop) = Set(Int.(pop_df(img, "flow", ["B/$(pop)"]; value_name="B").label))
        run(popsB; kw...) = Cecelia._run_task(CellContacts(), img,
            Dict{String,Any}("popsA" => ["B/lo"], "popsB" => popsB, "maxContactDist" => 10.0, kw...);
            on_log = _ -> nothing)
        col(kind, t) = "flow.cell.$(kind)#$(t)"
        read_cols(ts) = label_props(img; value_name="B") |>
            select_cols([col(k, t) for t in ts for k in ("contact", "min_distance", "contact_id")]) |> as_df
        same(a, b) = all(x -> (isnan(x[1]) && isnan(x[2])) || x[1] == x[2], zip(a, b))

        # two targets → two column sets, each pairing only with its own target's cells
        res = run(["B/mid", "B/hi"])
        @test res["targets"] == ["flow.B_mid", "flow.B_hi"]
        per = read_cols(res["targets"]); aRows = per.label .∈ Ref(labs("lo")); per = per[aRows, :]
        for (t, pop) in (("flow.B_mid", "mid"), ("flow.B_hi", "hi"))
            ids = [Int(c) for c in per[!, col("contact_id", t)] if isfinite(c) && c > 0]
            @test !isempty(ids) && issubset(ids, labs(pop))
            @test per[!, col("contact", t)] == Float64.(per[!, col("min_distance", t)] .<= 10.0)
        end
        @test per[!, col("min_distance", "flow.B_mid")] != per[!, col("min_distance", "flow.B_hi")]

        # combineTargets → today's single pooled set = the nearer of the two per-target distances
        logs = String[]
        res = Cecelia._run_task(CellContacts(), img, Dict{String,Any}("popsA" => ["B/lo"],
            "popsB" => ["B/mid", "B/hi"], "maxContactDist" => 10.0, "combineTargets" => true); on_log = l -> push!(logs, l))
        @test res["targets"] == ["flow.B_hi+B_mid"]
        pooled = read_cols(res["targets"])[aRows, :]
        @test same(pooled[!, col("min_distance", "flow.B_hi+B_mid")],
                   min.(per[!, col("min_distance", "flow.B_mid")], per[!, col("min_distance", "flow.B_hi")]))
        # a later per-target run names the pooled columns it leaves beside its own
        logs = String[]
        Cecelia._run_task(CellContacts(), img, Dict{String,Any}("popsA" => ["B/lo"],
            "popsB" => ["B/mid", "B/hi"], "maxContactDist" => 10.0); on_log = l -> push!(logs, l))
        @test any(l -> occursin("earlier combined columns", l) && occursin("B_hi+B_mid", l), logs)

        # the same population from two segmentations → ONE set (pools within its group): the nearer of
        # B/mid and C/mid, each measured on its own first
        res = run(["C/mid"])
        @test res["targets"] == ["flow.C_mid"]
        onlyC = read_cols(res["targets"])[aRows, :]
        @test onlyC[!, col("min_distance", "flow.C_mid")] != per[!, col("min_distance", "flow.B_mid")]
        res = run(["B/mid", "C/mid"])
        @test res["targets"] == ["flow.B_mid+C_mid"]
        cross = read_cols(res["targets"])[aRows, :]
        want = min.(per[!, col("min_distance", "flow.B_mid")], onlyC[!, col("min_distance", "flow.C_mid")])
        @test same(cross[!, col("min_distance", "flow.B_mid+C_mid")], want)
        @test !same(want, per[!, col("min_distance", "flow.B_mid")])     # C contributes: dropping it would show

        # a target that resolves no cells is skipped with a QC warning, not a failed run
        res = run(["B/mid", "B/none"])
        @test res["targets"] == ["flow.B_mid"]
        qc = Cecelia.read_qc(img, "spatialAnalysis.cellContacts", "B")
        @test qc !== nothing && qc["metrics"]["nTargets"] == 1
        @test any(f -> f["code"] == "contact.no_target_cells", qc["findings"])
        rm(td; recursive=true)
    end
end

# The MESH route end to end (#1772): Julia resolves the targets, Python meshes the label store and
# splits B per target. The CONTMESH fixture is the one with a label zarr — two rows of A / near / far
# cubes, ~2 µm and ~14 µm surface gaps (python/cecelia/tests/make_contacts_mesh_fixture.py).
@testset "contactsMeshes one column set per target (CONTMESH)" begin
    src = fixture_path("CONTMESH", "1", "CtMsh1", "labels", "seg.zarr")
    if !have_fixture(src)
        @test_skip "contactsMeshes per target (fixture missing)"
    else
        td = mktempdir()
        cp(fixture_path("CONTMESH"), joinpath(td, "CONTMESH"))
        img = Cecelia._load_image(joinpath(td, "CONTMESH", "1", "CtMsh1"))
        m = PopulationTree(pop_type="flow", value_name="seg")
        band(lo, hi) = RectangleGate("mean_intensity_0", "mean_intensity_1", lo, hi, -1e12, 1e12)
        add_pop!(m, "A"; gate=band(50, 150)); add_pop!(m, "near"; gate=band(150, 250))
        add_pop!(m, "far"; gate=band(250, 350))
        save_pop_tree!(m, img)
        logs = String[]
        run(popsB; combine = false) = Cecelia._run_task(ContactsMeshes(), img,
            Dict{String,Any}("popsA" => ["seg/A"], "popsB" => popsB, "maxContactDist" => 5.0,
                             "combineTargets" => combine); on_log = l -> push!(logs, l))
        col(kind, t) = "flow.cell.$(kind)#$(t)"
        read_cols(ts) = sort(label_props(img; value_name="seg") |>
            select_cols([col(k, t) for t in ts for k in ("contact", "min_distance", "contact_id")]) |> as_df,
            :label)[[1, 4], :]                                          # the A cells

        # the columns a run declares (`task_written_columns`, what run_write_check lets an AI run add) are
        # exactly the ones it writes
        obs0 = col_names(label_props(img; value_name="seg"); data_type = :obs)
        declared = Cecelia.task_written_columns(ContactsMeshes(), img,
            Dict{String,Any}("popsA" => ["seg/A"], "popsB" => ["seg/near", "seg/far"]))
        # two targets → two column sets, each pairing only with its own target's cells
        res = run(["seg/near", "seg/far"])
        @test res !== nothing || error(join(logs, "\n"))
        @test sort(declared) == sort(setdiff(col_names(label_props(img; value_name="seg"); data_type = :obs), obs0))
        @test res["targets"] == ["flow.seg_near", "flow.seg_far"]
        # the run log gets the distance columns really written, under the names in the table
        @test res["runEnv"]["distanceColumns"] == [col("min_distance", t) for t in res["targets"]]
        @test res["runEnv"]["distanceColumns"] ⊆ col_names(label_props(img; value_name="seg"); data_type = :obs)
        per = read_cols(res["targets"])
        @test per.label == [1, 4]
        @test per[!, col("contact_id", "flow.seg_near")] == [2.0, 5.0]
        @test per[!, col("contact_id", "flow.seg_far")] == [3.0, 6.0]
        dn = per[!, col("min_distance", "flow.seg_near")]; df = per[!, col("min_distance", "flow.seg_far")]
        @test all(d -> 1.0 < d < 3.0, dn) && all(d -> 12.0 < d < 15.0, df)    # µm, x/y scale 1
        @test per[!, col("contact", "flow.seg_near")] == [1.0, 1.0]
        @test per[!, col("contact", "flow.seg_far")] == [0.0, 0.0]
        qc = Cecelia.read_qc(img, "spatialAnalysis.contactsMeshes", "seg")
        @test qc !== nothing && qc["metrics"]["nTargets"] == 2 && qc["metrics"]["nContacts"] == 2

        # combineTargets → one pooled set = the nearer target's distance and id
        res = run(["seg/near", "seg/far"]; combine = true)
        @test res["targets"] == ["flow.seg_far+seg_near"]
        pooled = read_cols(res["targets"])
        @test pooled[!, col("min_distance", "flow.seg_far+seg_near")] == dn
        @test pooled[!, col("contact_id", "flow.seg_far+seg_near")] == [2.0, 5.0]
        @test Cecelia.read_qc(img, "spatialAnalysis.contactsMeshes", "seg")["metrics"]["nTargets"] == 1

        # a later per-target run names the pooled columns it leaves beside its own
        empty!(logs)
        run(["seg/near", "seg/far"])
        @test any(l -> occursin("earlier combined columns", l) && occursin("seg_far+seg_near", l), logs)

        # enclosure: the cubes sit side by side, so at most one face of an A cell's shell is a near
        # cell — partly, never mostly, enclosed — and none encloses one; the columns are written, and a
        # run without containment drops them rather than leaving them beside fresh distances
        # (positives: test_mesh_containment.py)
        res = Cecelia._run_task(ContactsMeshes(), img, Dict{String,Any}("popsA" => ["seg/A"],
            "popsB" => ["seg/near"], "maxContactDist" => 5.0, "checkContained" => true); on_log = l -> push!(logs, l))
        @test res !== nothing || error(join(logs, "\n"))
        cont = sort(label_props(img; value_name="seg") |>
            select_cols([col("contained_by", "flow.seg_near"), col("contains_n", "flow.seg_near")]) |> as_df, :label)[[1, 4], :]
        @test all(f -> 0.0 <= f < 0.5, cont[!, col("contained_by", "flow.seg_near")])
        @test cont[!, col("contains_n", "flow.seg_near")] == [0.0, 0.0]
        @test Cecelia.read_qc(img, "spatialAnalysis.contactsMeshes", "seg")["metrics"]["nContained"] == 0
        run(["seg/near"])
        obs = col_names(label_props(img; value_name="seg"); data_type = :obs)
        @test !(col("contained_by", "flow.seg_near") in obs) && col("contact", "flow.seg_near") in obs
        # contacts within one population: the A cells are 1 and 4, 4 px apart, so each finds the other, not itself (#3440)
        @test run(["seg/A"]) !== nothing || error(join(logs, "\n"))
        own = read_cols(["flow.seg_A"])
        @test own[!, col("contact_id", "flow.seg_A")] == [4.0, 1.0]
        @test all(d -> 3.0 < d < 5.0, own[!, col("min_distance", "flow.seg_A")])
        # a target that lost its cells keeps none of the earlier contacts, also as the only target (#3442)
        run(["seg/far"])
        m2 = PopulationTree(pop_type="flow", value_name="seg")
        add_pop!(m2, "A"; gate=band(50, 150)); add_pop!(m2, "near"; gate=band(150, 250)); add_pop!(m2, "far"; gate=band(1e10, 1e11))
        for popsB in (["seg/near", "seg/far"], ["seg/far"])
            save_pop_tree!(m, img); run(["seg/far"])
            @test all(d -> 12.0 < d < 15.0, read_cols(["flow.seg_far"])[!, col("min_distance", "flow.seg_far")])
            save_pop_tree!(m2, img); run(popsB)
            gone = read_cols(["flow.seg_far"])
            @test gone[!, col("contact_id", "flow.seg_far")] == [0.0, 0.0] && all(isnan, gone[!, col("min_distance", "flow.seg_far")])
        end
        save_pop_tree!(m, img)
        # …and so does a POINTS run on the same target (the two routes share the column set)
        Cecelia._run_task(ContactsMeshes(), img, Dict{String,Any}("popsA" => ["seg/A"],
            "popsB" => ["seg/near"], "maxContactDist" => 5.0, "checkContained" => true); on_log = l -> push!(logs, l))
        @test col("contains_n", "flow.seg_near") in col_names(label_props(img; value_name="seg"); data_type = :obs)
        @test Cecelia._run_task(CellContacts(), img, Dict{String,Any}("popsA" => ["seg/A"], "popsB" => ["seg/near"],
            "maxContactDist" => 5.0); on_log = l -> push!(logs, l)) !== nothing || error(join(logs, "\n"))
        obs = col_names(label_props(img; value_name="seg"); data_type = :obs)
        @test !(col("contains_n", "flow.seg_near") in obs) && col("contact", "flow.seg_near") in obs
        rm(td; recursive=true)
    end
end

@testset "neighbourStats spec — graph knobs live on the graph, not here" begin
    # The graph parameters (method / radius / k) deliberately do NOT live here any more — they belong
    # to the graph this task consumes (`graphSuffix` → spatialAnalysis.cellNeighbours), so a
    # neighbourhood is defined once. (Ranges for what remains are swept above.)
    ns_spec = JSON3.read(read(Cecelia._spec_path(NeighbourStats()), String))
    ns_keys = Set(String(get(p, :key, "")) for p in get(ns_spec, :params, []))
    @test "graphSuffix" in ns_keys && "nPermutations" in ns_keys
    for gone in ("neighbourRadius", "nNeighbours", "neighbourMethod")
        @test !(gone in ns_keys)
    end
end

@testset "neighbourStats shufflePops → basis names" begin
    basis = ["segT/CD69neg", "segT/CD69pos", "segT/TRITC"]
    sdf(pops) = DataFrame(value_name = fill("seg", length(pops)), pop = pops, label = 1:length(pops))
    # named exactly as `_basis_segments` names them (value_name * pop), sorted
    names, err = Cecelia._shuffle_basis(basis, sdf(["T/CD69pos", "T/CD69neg", "T/CD69pos"]))
    @test err === nothing && names == ["segT/CD69neg", "segT/CD69pos"]
    # a shuffled pop outside the basis would silently be ignored by the runner → refuse instead
    @test occursin("must also be in Populations", Cecelia._shuffle_basis(basis, sdf(["T/CD69pos", "T/other"]))[2])
    @test occursin("at least 2", Cecelia._shuffle_basis(basis, sdf(["T/CD69pos"]))[2])
    @test occursin("no cells", Cecelia._shuffle_basis(basis, sdf(String[]))[2])
end

@testset "clustRegions spec — graph knobs moved out with the graph" begin
    # regions run ON a neighbour graph and no longer build their own, so the graph knobs moved to
    # cellNeighbours; `perTimepoint` went with them (whether neighbourhoods are per-frame is a
    # property of the graph, so behaviour regions come from choosing a per-timepoint graph).
    cr_keys = Set(String(get(p, :key, ""))
                  for p in get(JSON3.read(read(Cecelia._spec_path(ClustRegions()), String)), :params, []))
    @test "graphSuffix" in cr_keys && "includeOther" in cr_keys
    for gone in ("neighbourRadius", "nNeighbours", "neighbourMethod", "perTimepoint")
        @test !(gone in cr_keys)
    end
end

# A pooled clustering run names the images it found nothing in, so they read as skipped, not clustered.
@testset "unclustered_images names the images a pooled clustering left out" begin
    proj = create_project!(name="uncl-$(rand(1000:9999))")
    s = add_set!(proj; name = "s")
    a = add_image!(s; name = "a"); b = add_image!(s; name = "b"); c = add_image!(s; name = "c")
    logs = String[]
    segs = [Dict{String,Any}("uID" => a.uid, "valueName" => "A"), Dict{String,Any}("uID" => c.uid, "valueName" => "A")]
    left = Cecelia.unclustered_images([a, b, c], segs, ["A/_tracked"]; unit = "tracks", on_log = l -> push!(logs, l))
    @test left == Dict(b.uid => "no tracks in A/_tracked")
    @test only(logs) == "[WARN] 1 of 3 image(s) skipped — no tracks in A/_tracked: b"
    @test isempty(Cecelia.unclustered_images([a, c], segs, ["A/_tracked"]))
    rm(proj.root; recursive = true)
end
