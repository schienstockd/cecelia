# ── Population types + cluster/region + spatial obs testsets ──────────
# 10 sections covering: GATING_POP_TYPES, img_has_value_name, clust/trackclust pop types,
# region pop type (spatial regions), contact_matrix (CODEX log-odds heatmap), region pop
# auto-share (co-clustered value_names, cell granularity), bare cluster/region pops (per
# request or run-wide), clustfeatures sidecar (families, labels, legacy layouts), spatial
# obs measures are numeric, and region 'other' column skipped when all-zero. Extracted
# from suite.jl to keep it small enough to merge without EOF conflicts on every append.
# The extracted file loads inside this file's aggregating testset scope, so any helpers
# defined earlier in suite.jl are still in scope (lexical include).
#
# No `@__DIR__` scans in the extracted range — no path rewrites needed.

# ── clust / trackclust pop types (cluster-membership populations) ─────────────
# A cluster pop is a filter on the `clusters.{suffix}` column (clustPops/clustTracks output):
# filter_fun="in", filter_values=[ticked cluster ids]. Stored in its own sidecar so it never
# collides with flow gates. Headless — membership via a recompute! closure (no fixture).
# gating pop types = the hand-drawn ones (flow=cells, track=tracks); clust/trackclust are filters.
# Drives copy-to-images + the defining-plot view (one abstraction over both, no flow special-casing).
@testset "GATING_POP_TYPES" begin
    @test GATING_POP_TYPES == ("flow", "track")
    @test is_gating_pop_type("flow") && is_gating_pop_type("track")
    @test !is_gating_pop_type("clust") && !is_gating_pop_type("trackclust") && !is_gating_pop_type("live")
end

# generic value_name presence check on an image (drives copy-to-images target filtering).
# `_active` is a bookkeeping key, not a value_name → excluded by versioned_keys.
@testset "img_has_value_name" begin
    proj = create_project!(name="vn-test-$(rand(1000:9999))")
    s    = add_set!(proj; name="s")
    img  = add_image!(s; name="i")
    img.label_props = Dict("A" => "A.h5ad", "B" => "B.h5ad", "_active" => "A")
    @test Set(img_value_names(img)) == Set(["A", "B"])
    @test img_has_value_name(img, "A") && img_has_value_name(img, "B")
    @test !img_has_value_name(img, "C") && !img_has_value_name(img, "_active")
    rm(proj.root; recursive=true)
end

@testset "clust / trackclust pop types" begin
    td = mktempdir()
    # each clustering pop_type routes to its OWN gating sidecar (no collision with flow's {vn}.json)
    @test endswith(gating_path(td, "B"; pop_type="flow"),       joinpath("gating", "B.json"))
    @test endswith(gating_path(td, "B"; pop_type="clust"),      joinpath("gating", "B__clust.json"))
    @test endswith(gating_path(td, "B"; pop_type="trackclust"), joinpath("gating", "B__trackclust.json"))
    @test endswith(gating_path(td, "B"; pop_type="track"),      joinpath("gating", "B__tracks.json"))

    # cluster pop membership = filter "in" over the cluster code column
    m = PopulationTree(pop_type="clust", value_name="B")
    add_pop!(m, "myeloid"; filter_measure="clusters.default", filter_fun="in",
             filter_values=[1, 3], colour="#10b981")
    fetch = _ -> DataFrame("label" => [10, 11, 12, 13, 14],
                           "clusters.default" => [0, 1, 2, 3, 1])
    recompute!(m, fetch)
    @test Set(cells_in_pop(m, "/myeloid")) == Set([11, 13, 14])   # codes ∈ {1,3}

    # save/load round-trip → own file, filter fields preserved, flow file untouched
    save_pop_tree!(m, td)
    @test isfile(gating_path(td, "B"; pop_type="clust"))
    @test !isfile(gating_path(td, "B"; pop_type="flow"))
    m2 = load_pop_tree(td, "B"; pop_type="clust")
    @test pop_at(m2, "/myeloid").filter_measure == "clusters.default"
    @test pop_at(m2, "/myeloid").filter_fun == Cecelia.FILTER_IN
    @test Set(pop_at(m2, "/myeloid").filter_values) == Set([1, 3])
end

@testset "region pop type (spatial regions)" begin
    # region reuses the cluster-pop machinery with its OWN `regions.{suffix}` column prefix
    # (docs/todo/SPATIAL_REGIONS_PLAN.md, Decision 5) — no duplicated logic, one generalisation.
    td = mktempdir()
    @test endswith(gating_path(td, "B"; pop_type="region"), joinpath("gating", "B__region.json"))
    @test Cecelia._is_cluster_pop_type("region")
    @test Cecelia._cluster_measure_prefix("region") == "regions."
    @test Cecelia._cluster_measure_prefix("clust") == "clusters."
    @test is_track_pop("region", "/tumour_zone") == false          # regions are per-cell, not per-track
    @test !is_gating_pop_type("region")                            # filter/membership pop, not a gate

    # region membership = filter "in" over the region code column (same engine path as clust)
    m = PopulationTree(pop_type="region", value_name="B")
    add_pop!(m, "tumour_zone"; filter_measure="regions.niches", filter_fun="in",
             filter_values=[1, 3], colour="#10b981")
    fetch = _ -> DataFrame("label" => [10, 11, 12, 13, 14],
                           "regions.niches" => [0, 1, 2, 3, 1])
    recompute!(m, fetch)
    @test Set(cells_in_pop(m, "/tumour_zone")) == Set([11, 13, 14])   # region codes ∈ {1,3}

    # referenced-suffixes generalisation reads the region prefix from the map's own pop_type
    @test Cecelia._referenced_cluster_suffixes(m) == Set(["niches"])

    # save/load round-trip → own __region file, flow file untouched
    save_pop_tree!(m, td)
    @test isfile(gating_path(td, "B"; pop_type="region"))
    @test !isfile(gating_path(td, "B"; pop_type="flow"))
    m2 = load_pop_tree(td, "B"; pop_type="region")
    @test pop_at(m2, "/tumour_zone").filter_measure == "regions.niches"
    @test Set(pop_at(m2, "/tumour_zone").filter_values) == Set([1, 3])

    # categorical name-rule: `regions`/`regions.{suffix}` are always a code set, even past the level cap
    @test Cecelia._is_categorical_col(collect(0:50), "regions.niches")   # 51 int levels, name-rule wins
    @test Cecelia._is_categorical_col(collect(0:50), "regions")
    @test Cecelia._is_categorical_col([0.0, 1.5, 2.7], "regions.niches") # decimals irrelevant under name-rule

    # per-region heatmap matrix detection routes through the shared suffix extractor (regions. prefix)
    @test Cecelia._cluster_matrix_suffix("matrix", "regions.niches") == "niches"
    @test Cecelia._cluster_matrix_suffix("matrix", "clusters.default") == "default"
end

@testset "contact_matrix — CODEX log-odds heatmap matrix" begin
    # sidecar spatialStats/{suffix}.json → symmetric pop×pop log-odds matrix for the plot renderer
    td = mktempdir(); mkpath(joinpath(td, "spatialStats"))
    open(joinpath(td, "spatialStats", "default.json"), "w") do f
        write(f, """{"basis":["B/qc","T/qc"],"nCells":100,"nEdges":200,"records":[""" *
                 """{"popA":"B/qc","popB":"B/qc","observed":10,"expected":5,"logOdds":0.7,"association":"associated"},""" *
                 """{"popA":"B/qc","popB":"T/qc","observed":1,"expected":5,"logOdds":-1.1,"association":"avoided"},""" *
                 """{"popA":"T/qc","popB":"T/qc","observed":8,"expected":4,"logOdds":0.6,"association":"associated"}]}""")
    end
    m = contact_matrix(CciaImage(; dir=td))
    @test m.suffixes == ["default"] && m.suffix == "default"
    @test Set(m.basis) == Set(["B/qc", "T/qc"]) && m.nCells == 100 && m.nEdges == 200
    val(x, y) = only(c.value for c in m.cells if c.x == x && c.y == y)
    @test val("B/qc", "T/qc") ≈ -1.1 && val("T/qc", "B/qc") ≈ -1.1   # symmetric fill
    @test val("B/qc", "B/qc") ≈ 0.7 && val("T/qc", "T/qc") ≈ 0.6
    @test length(m.cells) == 4                                       # 2×2 fully filled
    # no sidecar → empty (route returns empty, UI shows "run contact stats first")
    m0 = contact_matrix(CciaImage(; dir=mktempdir()))
    @test isempty(m0.cells) && isempty(m0.suffixes)
end

@testset "region pop auto-share (co-clustered value_names, cell granularity)" begin
    # regions are a per-run column shared across co-clustered segmentations — the identical
    # auto-share/expand machinery as clust, exercised via the `regions.` prefix + cell granularity.
    td = mktempdir()
    lpdir = joinpath(td, "labelProps"); mkpath(lpdir)
    # A & B were region-clustered together (both CELL sidecars carry suffix "niches"); C was not.
    for vn in ("A", "B")
        open(joinpath(lpdir, "$(vn).clustfeatures.json"), "w") do f
            JSON3.write(f, Dict("niches" => Dict("features" => ["flow.region.cd8"], "partOf" => ["u1"])))
        end
    end
    am = PopulationTree(pop_type="region", value_name="A")
    add_pop!(am, "TumourZone"; filter_measure="regions.niches", filter_fun="in", filter_values=[2], colour="#c061cb")
    save_pop_tree!(am, td)

    img = CciaImage(; dir=td)
    img.label_props = Dict("A" => "A.h5ad", "B" => "B.h5ad", "C" => "C.h5ad", "_active" => "A")

    @test Set(Cecelia.co_clustered_value_names(img, "niches"; granularity=:cell)) == Set(["A", "B"])

    # B has no sidecar but IS co-clustered → borrows A's region pops, relabeled to B
    mb = load_pop_tree(img; value_name="B", pop_type="region")
    @test Set(keys(mb.pops)) == Set(["/TumourZone"]) && mb.value_name == "B"
    @test all(p.value_name == "B" for p in values(mb.pops))
    # C was not in the run → no borrow
    @test isempty(load_pop_tree(img; value_name="C", pop_type="region").pops)

    # bare region-pop ref expands across all co-clustered segmentations
    @test Set(Cecelia._expand_cluster_pops(img, ["/TumourZone"], "region", "A")) ==
          Set(["A/TumourZone", "B/TumourZone"])
end

@testset "bare cluster/region pops: run-wide by default, per-segmentation on request" begin
    # A bare cluster-family ref spans every co-clustered segmentation (old-R popDT parity) — right
    # for "show me this run's cluster", WRONG for a plot series, where the picker already offered
    # each (segmentation, population) pair separately. Ticking 3 region pops under B plotted 6.
    td = mktempdir()
    lpdir = joinpath(td, "labelProps"); mkpath(lpdir)
    for vn in ("B", "T")
        Cecelia._write_clust_features!(joinpath(lpdir, "$(vn).h5ad"), "immune",
                                       ["spatial.comp.x.immune"], ["u1"]; family = "regions",
                                       at = "2026-01-01T00:00:00")   # ONE joint run: one stamp
    end
    m = PopulationTree(pop_type="region", value_name="B")
    add_pop!(m, "Population 1"; filter_measure="regions.immune", filter_fun="in", filter_values=[1])
    save_pop_tree!(m, td)
    img = CciaImage(; dir=td)
    img.label_props = Dict("B" => "B.h5ad", "T" => "T.h5ad", "_active" => "B")

    # default: bare ref fans out across the run's segmentations
    @test Set(Cecelia._expand_cluster_pops(img, ["/Population 1"], "region", "B")) ==
          Set(["B/Population 1", "T/Population 1"])
    # explicitly value_name-prefixed refs are untouched either way
    @test Cecelia._expand_cluster_pops(img, ["B/Population 1"], "region", "B") == ["B/Population 1"]
    # a non-cluster pop type never expands
    @test Cecelia._expand_cluster_pops(img, ["/gate"], "flow", "B") == ["/gate"]
    # and pop_df exposes the opt-out the series path uses (keyword present, both forms)
    @test :expand_cluster_pops in Base.kwarg_decl(
        only(methods(pop_df, (CciaImage, AbstractString, Any))))
end

@testset "region_membership / region_enrichment count ONE segmentation's cells" begin
    # A bare region pop on B must not pool the co-clustered T's cells: the counts are read for B. T is
    # KDIeEx (a known third fewer cells), so reading T for B, or pooling both, changes every count.
    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")
    if !have_fixture(h5)
        @test_skip "region_membership (fixture missing)"
    else
        td = mktempdir()
        lpdir = joinpath(td, "labelProps"); mkpath(lpdir)
        cp(h5, joinpath(lpdir, "B.h5ad"))
        distinct_image!(td; value_name = "T", tracks = false)
        for vn in ("B", "T")
            p = joinpath(lpdir, "$(vn).h5ad")
            lab = (label_props(p) |> v -> select_cols(v, String[]) |> as_df).label
            label_props(p) |> v -> add_obs(v, DataFrame("label" => lab,
                "regions.immune" => [Float64(l % 2) for l in lab])) |> save!
            Cecelia._write_clust_features!(p, "immune", ["spatial.comp.x.immune"], ["u1"]; family = "regions",
                                           at = "2026-01-01T00:00:00")   # ONE joint run: one stamp
        end
        m = PopulationTree(pop_type="region", value_name="B")
        add_pop!(m, "R"; filter_measure="regions.immune", filter_fun="in", filter_values=[0, 1])
        save_pop_tree!(m, td)
        img = CciaImage(; dir=td)
        img.label_props = Dict("B" => "B.h5ad", "T" => "T.h5ad", "_active" => "B")
        n_b = nrow(label_props(img; value_name="B") |> v -> select_cols(v, String[]) |> as_df)
        @test length(Cecelia._expand_cluster_pops(img, ["/R"], "region", "B")) == 2   # the run spans B + T

        want = distinct_cell_counts(h5)
        @test n_b == want.b && want.x < want.b
        blab = Int.((label_props(h5) |> v -> select_cols(v, String[]) |> as_df).label)
        rm_ = region_membership(img, ("region", "/R"), "immune"; value_name="B")
        @test sum(rm_.n) == want.b
        # per region, B's own split (regions.immune = label % 2)
        @test sort(Int.(rm_.n)) == sort([count(iseven, blab), count(isodd, blab)])
        re = region_enrichment(img, [("region", "/R")], "immune"; value_name="B")
        @test sum(re.n) == want.b
    end
end

@testset "clustfeatures sidecar — families, labels, legacy layouts" begin
    # The sidecar is keyed `{family}.{suffix}` so a cell clustering and a REGION clustering that
    # share a suffix coexist on one segmentation instead of clobbering each other. Three historical
    # layouts must all read back through the ONE shared reader (docs/todo/SPATIAL_REGIONS_PLAN.md).
    @test Cecelia._cluster_measure_family("region") == "regions"
    @test Cecelia._cluster_measure_family("clust")  == "clusters"
    @test Cecelia._cluster_measure_family("trackclust") == "clusters"
    @test Cecelia._clustfeatures_key("immune", "regions") == "regions.immune"
    @test Cecelia._clustfeatures_split_key("regions.immune") == ("immune", "regions")
    @test Cecelia._clustfeatures_split_key("clusters.a.b")   == ("a.b", "clusters")
    @test Cecelia._clustfeatures_split_key("immune")         == ("immune", nothing)   # legacy → any family

    td = mktempdir(); lpdir = joinpath(td, "labelProps"); mkpath(lpdir)
    props = joinpath(lpdir, "B.h5ad")

    # two runs, SAME suffix, different families — the collision that used to silently overwrite
    Cecelia._write_clust_features!(props, "immune", ["mean_intensity_0"], ["u1"]; family="clusters")
    Cecelia._write_clust_features!(props, "immune", ["spatial.comp.B_qc.immune"], ["u1", "u2"];
                                   family="regions",
                                   labels=Dict("spatial.comp.B_qc.immune" => "B/qc"))
    @test Cecelia._clustfeatures_features(props, "immune"; family="clusters") == ["mean_intensity_0"]
    @test Cecelia._clustfeatures_features(props, "immune"; family="regions") == ["spatial.comp.B_qc.immune"]
    @test Cecelia._clustfeatures_suffixes(props; family="clusters") == Set(["immune"])
    @test Cecelia._clustfeatures_suffixes(props; family="regions")  == Set(["immune"])
    # partOf stays per-family (the region run covered one more image)
    e_r = Cecelia._clustfeatures_entry(props, "immune"; family="regions")
    e_c = Cecelia._clustfeatures_entry(props, "immune"; family="clusters")
    @test length(get(e_r, "partOf", [])) == 2 && length(get(e_c, "partOf", [])) == 1
    @test String(get(e_r, "labels", Dict())["spatial.comp.B_qc.immune"]) == "B/qc"

    # LEGACY bare-suffix entry (pre-family) matches every family, so existing data keeps working
    legacy = joinpath(lpdir, "L.h5ad")
    open(replace(legacy, r"\.h5ad$" => ".clustfeatures.json"), "w") do f
        JSON3.write(f, Dict("niches" => Dict("features" => ["x"], "partOf" => ["u1"])))
    end
    @test Cecelia._clustfeatures_suffixes(legacy; family="regions")  == Set(["niches"])
    @test Cecelia._clustfeatures_suffixes(legacy; family="clusters") == Set(["niches"])
    @test Cecelia._clustfeatures_features(legacy, "niches"; family="regions") == ["x"]

    # OLDEST layout: {suffix => [features]} (a bare array, no membership) normalises to the current shape
    oldest = joinpath(lpdir, "O.h5ad")
    open(replace(oldest, r"\.h5ad$" => ".clustfeatures.json"), "w") do f
        JSON3.write(f, Dict("old" => ["f1", "f2"]))
    end
    @test Cecelia._clustfeatures_features(oldest, "old") == ["f1", "f2"]
    @test isempty(get(Cecelia._clustfeatures_entry(oldest, "old"), "partOf", ["nonempty"]))

    # absent run / absent file → empty, never a throw
    @test Cecelia._clustfeatures_features(props, "nosuchrun"; family="regions") == String[]
    @test Cecelia._clustfeatures_entry(joinpath(lpdir, "missing.h5ad"), "x") === nothing
end

@testset "spatial obs measures are NUMERIC, not integer code sets" begin
    # A 0/1 contact/aggregate flag has few integer levels, so the generic heuristic calls it a
    # categorical code set — and the plot panel then offers only count/bar and snaps the chart type
    # to `count`. Commit 16ead1d fixed exactly this for integer morphology by exempting `var`
    # columns; these are `obs`, so they need a name-rule instead.
    flag = [0, 1, 1, 0, 1]
    @test Cecelia._is_categorical_col(flag, "live.cell.contact#live.T_qc__tracked") == false
    @test Cecelia._is_categorical_col(flag, "flow.cell.is.aggregate") == false
    @test Cecelia._is_categorical_col([1, 2, 3], "live.cell.min_distance#live.T_qc") == false
    @test Cecelia._is_categorical_col([0, 0, 1], "spatial.comp.other.immune") == false
    # …while the IDENTIFIERS beside them stay categorical (they are label codes, not quantities)
    @test Cecelia._is_categorical_col([0.0, 0.42, 0.9], "flow.cell.contained_by#flow.M_tbm") == false  # a 0–1 enclosure share
    @test Cecelia._is_categorical_col([0, 2, 1], "flow.cell.contains_n#flow.B_frags") == false
    @test Cecelia._is_categorical_col([3, 7, 7], "live.cell.contact_id#live.T_qc__tracked") == true
    @test Cecelia._is_categorical_col([1, 2, 2], "live.cell.aggregate.id") == true
    # and the existing rules are untouched
    @test Cecelia._is_categorical_col([0, 1, 2], "regions.immune") == true
    @test Cecelia._is_categorical_col([0, 1, 2], "clusters.default") == true
    @test Cecelia._is_categorical_col([1.5, 2.5], "live.cell.speed") == false
    @test Cecelia._is_categorical_col([1, 2, 3], "live.cell.hmm.state.movement") == true
end

@testset "region 'other' column is skipped when it would be all-zero" begin
    # A graph built over the basis populations themselves contains nothing outside the basis, so the
    # "other" composition column is all-zero — not a measurement, just a flat row in the heatmap.
    # The runner drops it and flags that in the run QC; Julia must then not advertise it in the
    # clustfeatures sidecar, or the heatmap offers a column the table doesn't have.
    d = mktempdir()
    p = joinpath(d, "region_qc.json")
    @test Cecelia._region_other_all_zero(joinpath(d, "absent.json")) == false   # missing → written
    open(p, "w") do f; JSON3.write(f, Dict("otherAllZero" => true)); end
    @test Cecelia._region_other_all_zero(p) == true
    open(p, "w") do f; JSON3.write(f, Dict("otherAllZero" => false)); end
    @test Cecelia._region_other_all_zero(p) == false
    open(p, "w") do f; JSON3.write(f, Dict("nClusters" => 3)); end                # older run, no flag
    @test Cecelia._region_other_all_zero(p) == false
    write(p, "{ not json")                                                        # unreadable → written
    @test Cecelia._region_other_all_zero(p) == false
end

# A cluster population's run is the suffix of its `{prefix}{run}` filter column — `clusters.` for cell and
# track clusters, `regions.` for regions (docs/POPULATION.md, the pop-type table). A pop on any other
# column, or one that is not a cluster type, belongs to no run; and two ids in one run have one holder each.
# A cluster pop is stale when the run it picked its ids on was re-run since: both stamps present and
# different (the manager's `clusterPopStale` rule). A pop built on one — under it, or combining or
# excluding it — counts the same old ids, so `cluster_pop_stale_in` reports it too.
@testset "cluster_pop_stale / cluster_pop_stale_in — picked on an earlier run of the clustering" begin
    td = mktempdir(); lpdir = joinpath(td, "labelProps"); mkpath(lpdir)
    props = joinpath(lpdir, "B.h5ad")
    Cecelia._write_clust_features!(props, "immune", ["mean_intensity_0"], ["u1"]; at = "2026-11-16T10:00:00.000")
    img = CciaImage(; dir = td); img.label_props = Dict("B" => "B.h5ad", "_active" => "B")
    m = Cecelia.PopulationTree(; pop_type = "clust", value_name = "B")
    add_pop!(m, "T"; filter_measure = "clusters.immune", filter_fun = "in", filter_values = [1])
    add_pop!(m, "T sub"; parent = "/T", filter_measure = "clusters.immune", filter_fun = "in", filter_values = [1])
    add_pop!(m, "B"; filter_measure = "clusters.immune", filter_fun = "in", filter_values = [2])
    add_pop!(m, "not T"; boolean_op = "not", boolean_pops = ["/T"])
    add_pop!(m, "unstamped"; filter_measure = "clusters.immune", filter_fun = "in", filter_values = [3])
    m.pops["/T"].run_at = "2026-11-16T10:00:00.000"                 # picked on the run as it is
    m.pops["/B"].run_at = "2026-11-16T10:00:00.000"
    @test cluster_pop_stale(m.pops["/T"], img) === nothing
    @test cluster_pop_stale_in(m, "/not T", img) === nothing
    # the run is re-run under the same name: its stamp moves, the pops keep theirs
    Cecelia._write_clust_features!(props, "immune", ["mean_intensity_0"], ["u1"]; at = "2026-11-17T09:30:00.000")
    @test occursin("re-run", cluster_pop_stale(m.pops["/T"], img))
    @test cluster_pop_stale(m.pops["/unstamped"], img) === nothing  # no stamp of its own: no evidence it moved
    m.pops["/T/T sub"].run_at = "2026-11-17T09:30:00.000"            # re-picked on the new run…
    @test cluster_pop_stale(m.pops["/T/T sub"], img) === nothing
    @test startswith(cluster_pop_stale_in(m, "/T/T sub", img), "/T: ")  # …but its parent was not
    @test startswith(cluster_pop_stale_in(m, "/not T", img), "/T: ")    # an exclusion counts old ids too
    m.pops["/T"].run_at = "2026-11-17T09:30:00.000"
    @test cluster_pop_stale_in(m, "/not T", img) === nothing
    @test occursin("re-run", cluster_pop_stale(m.pops["/B"], img))     # every pop of the run, not just one
    # the names and colours of the run: B's id 2 is another group now, so B names nothing; T was re-picked
    @test pop_label_overrides(m, "clusters.immune", img) == Dict("1" => "T", "3" => "unstamped")
    @test sort(collect(keys(pop_name_colours(m, "clusters.immune", img)))) == ["T", "T sub", "unstamped"]
    @test pop_label_overrides(m, "clusters.immune", nothing)["2"] == "B"   # no image: the ids as picked
    # the populations a plot is given: named with their segmentation, B only
    save_pop_tree!(m, td)
    @test Cecelia.stale_cluster_pops([img], "clust", ["B/T", "B/B"]; expand = false) == Dict("pops" => ["B/B"], "images" => [img.uid])
    @test Cecelia.stale_cluster_pops([img], "clust", ["B/T"]; expand = false) === nothing
    @test Cecelia.stale_cluster_pops([img], "flow", ["B/B"]; expand = false) === nothing    # a gate reads no run
    # the track plots: each group's populations, on the image and segmentation they were drawn from
    src(vn, pop) = Cecelia.TrackPlotSource(img.uid, img, vn, pop, Cecelia.DataFrame(), String[])
    grp(pt, srcs...) = Cecelia.TrackPlotGroup("k", "", pt, collect(srcs), String[], 1.0)
    @test track_groups_stale_pops([grp("clust", src("B", "/T")), grp("clust", src("B", "/B"))])["pops"] == ["B/B"]
    @test track_groups_stale_pops([grp("clust", src("B", "")), grp("live", src("B", "/B"))]) === nothing
    # the positions plot names them by its own tokens
    @test Cecelia._token_stale_pops(img, ["clust~B/T", "clust~B/B", "flow~root"], "flow")["pops"] == ["B/B"]
    @test Cecelia._token_stale_pops(img, ["clust~B/T"], "flow") === nothing
end

# A compound cluster pop reads every run its conditions name (`cluster_pop_suffixes`), not only condition
# 1's: a re-run of its SECOND run regroups those ids too, so the pop is stale until it is re-picked. It
# stamps each run it reads (`runAts`); a one-run pop keeps the exact rule above, and so does a compound
# pop stamped before `runAts` existed (its one stamp is condition 1's — never read as another run's).
@testset "cluster_pop_stale — a compound pop is stale when any run it reads is re-run" begin
    td = mktempdir(); lpdir = joinpath(td, "labelProps"); mkpath(lpdir)
    props = joinpath(lpdir, "B.h5ad")
    Cecelia._write_clust_features!(props, "a", ["mean_intensity_0"], ["u1"]; at = "2026-11-16T10:00:00.000")
    Cecelia._write_clust_features!(props, "b", ["mean_intensity_1"], ["u1"]; at = "2026-11-16T11:00:00.000")
    img = CciaImage(; dir = td); img.label_props = Dict("B" => "B.h5ad", "_active" => "B")
    m = Cecelia.PopulationTree(; pop_type = "clust", value_name = "B")
    add_pop!(m, "AB"; filter_conditions = [Dict("measure" => "clusters.a", "fun" => "in", "values" => [1]),
                                           Dict("measure" => "clusters.b", "fun" => "in", "values" => [2])])
    p = m.pops["/AB"]
    @test stamp_cluster_run!(p, img, "B")
    @test p.run_at == "2026-11-16T10:00:00.000"                      # condition 1's run, as before
    @test p.run_ats == Dict("a" => "2026-11-16T10:00:00.000", "b" => "2026-11-16T11:00:00.000")
    # the per-run stamps survive a save + load
    save_pop_tree!(m, td)
    @test load_pop_tree(td, "B"; pop_type = "clust").pops["/AB"].run_ats == p.run_ats
    @test cluster_pop_stale(p, img) === nothing
    # …but the run it is LISTED under (condition 1's, `pop_run`) keeps that run's own time, so the
    # picker's newest-run default is never moved by a compound pop's other run
    @test cluster_pop_run_at(p, img, "B") == "2026-11-16T10:00:00.000"
    # run b — the SECOND condition's — is re-run: the pop's ids there may be other groups now
    Cecelia._write_clust_features!(props, "b", ["mean_intensity_1"], ["u1"]; at = "2026-11-17T09:00:00.000")
    why = cluster_pop_stale(p, img)
    @test why !== nothing && occursin("clustering run b was re-run", why)
    @test cluster_pop_run_at(p, img, "B") == "2026-11-16T10:00:00.000"
    @test startswith(cluster_pop_stale_in(m, "/AB", img), "/AB: ")
    stamp_cluster_run!(p, img, "B")                                    # re-picked on the new run
    @test cluster_pop_stale(p, img) === nothing
    # …and a re-run of the first condition's run is caught as before
    Cecelia._write_clust_features!(props, "a", ["mean_intensity_0"], ["u1"]; at = "2026-11-18T09:00:00.000")
    @test occursin("clustering run a was re-run", cluster_pop_stale(p, img))
    # a compound pop from a sidecar written before `runAts`: its stamp is condition 1's run, and run b
    # having run later is no evidence it moved — not stale; a re-run of run a still is
    Cecelia._write_clust_features!(props, "b", ["mean_intensity_1"], ["u1"]; at = "2026-11-19T09:00:00.000")
    p.run_at, p.run_ats = "2026-11-18T09:00:00.000", nothing
    @test cluster_pop_stale(p, img) === nothing
    Cecelia._write_clust_features!(props, "a", ["mean_intensity_0"], ["u1"]; at = "2026-11-20T09:00:00.000")
    @test occursin("clustering run a was re-run", cluster_pop_stale(p, img))
    # a one-run pop writes no `runAts` — its sidecar keeps the shape it always had
    add_pop!(m, "A"; filter_measure = "clusters.a", filter_fun = "in", filter_values = [3])
    stamp_cluster_run!(m.pops["/A"], img, "B")
    @test m.pops["/A"].run_ats === nothing && !haskey(Cecelia.to_tree(m)["populations"][end], "runAts")
    # a pop that reads no cluster run is not stamped: `false`, nothing changed (the docstring's contract)
    add_pop!(m, "Fast"; filter_measure = "live.track.speed", filter_fun = "gt", filter_values = 2)
    @test stamp_cluster_run!(m.pops["/Fast"], img, "B") === false
    @test m.pops["/Fast"].run_at === nothing && m.pops["/Fast"].run_ats === nothing
    rm(td; recursive = true)
end

# The manager builds a compound pop in two steps: condition 1 on `pop/add` (one stamp, `runAt`), a second
# `clusters.*` condition on a later `pop/update`. That edit stamps the run newly read (`keep` = the stamps taken before it) and
# leaves condition 1's stamp alone — so a re-run of EITHER run afterwards shows the pop stale, and a
# warning already standing on condition 1's run is not cleared by adding the condition.
@testset "stamp_cluster_run!(keep) — a condition added later gets its run stamped, the others keep theirs" begin
    td = mktempdir(); lpdir = joinpath(td, "labelProps"); mkpath(lpdir)
    props = joinpath(lpdir, "B.h5ad")
    Cecelia._write_clust_features!(props, "a", ["mean_intensity_0"], ["u1"]; at = "2026-11-16T10:00:00.000")
    Cecelia._write_clust_features!(props, "b", ["mean_intensity_1"], ["u1"]; at = "2026-11-16T11:00:00.000")
    img = CciaImage(; dir = td); img.label_props = Dict("B" => "B.h5ad", "_active" => "B")
    m = Cecelia.PopulationTree(; pop_type = "clust", value_name = "B")
    add_pop!(m, "AB"; filter_measure = "clusters.a", filter_fun = "in", filter_values = [1])
    p = m.pops["/AB"]
    stamp_cluster_run!(p, img, "B")
    @test p.run_at == "2026-11-16T10:00:00.000" && p.run_ats === nothing
    @test cluster_pop_run_stamps(p) == Dict("a" => "2026-11-16T10:00:00.000")
    # run a is re-run, THEN the user adds condition 2 on run b
    Cecelia._write_clust_features!(props, "a", ["mean_intensity_0"], ["u1"]; at = "2026-11-17T10:00:00.000")
    before = cluster_pop_run_stamps(p)
    p.filter_conditions = Cecelia._normalise_conditions([
        Dict("measure" => "clusters.a", "fun" => "in", "values" => [1]),
        Dict("measure" => "clusters.b", "fun" => "in", "values" => [2])])
    @test stamp_cluster_run!(p, img, "B"; keep = before)
    @test p.run_at == "2026-11-16T10:00:00.000"                        # condition 1's stamp kept…
    @test p.run_ats == Dict("a" => "2026-11-16T10:00:00.000", "b" => "2026-11-16T11:00:00.000")
    @test occursin("clustering run a was re-run", cluster_pop_stale(p, img))   # …so its warning stands
    stamp_cluster_run!(p, img, "B")                                    # re-picked on both runs as they are
    @test cluster_pop_stale(p, img) === nothing
    # the second condition's run is re-run: stale
    Cecelia._write_clust_features!(props, "b", ["mean_intensity_1"], ["u1"]; at = "2026-11-18T10:00:00.000")
    @test occursin("clustering run b was re-run", cluster_pop_stale(p, img))
    # the conditions are reordered ([b, a]): condition 1 is now run b, but no run's ids were re-picked —
    # both keep their stamps, so run b's warning stands
    before = cluster_pop_run_stamps(p)
    @test before == Dict("a" => "2026-11-17T10:00:00.000", "b" => "2026-11-16T11:00:00.000")
    p.filter_conditions = reverse(p.filter_conditions)
    p.filter_measure = p.filter_conditions[1].measure
    p.filter_fun = p.filter_conditions[1].fun; p.filter_values = p.filter_conditions[1].values
    stamp_cluster_run!(p, img, "B"; keep = before)
    @test cluster_pop_suffix(p) == "b" && p.run_at == "2026-11-16T11:00:00.000"
    @test occursin("clustering run b was re-run", cluster_pop_stale(p, img))
    # run b's ids re-picked (keep all but b): the warning clears, run a keeps its stamp
    stamp_cluster_run!(p, img, "B"; keep = delete!(cluster_pop_run_stamps(p), "b"))
    @test cluster_pop_stale(p, img) === nothing && p.run_ats["a"] == "2026-11-17T10:00:00.000"
    # `cluster_pop_run_stamps` is `run_ats` plus condition 1's `run_at` — a pop with no `run_at` (stamped
    # before its condition-1 run existed) holds only its `run_ats`, never an empty stamp for that run
    q = deepcopy(p); q.run_at = nothing
    @test cluster_pop_run_stamps(q) == q.run_ats
    rm(td; recursive = true)
end

# `pop_tree_sidecar` names the file that DEFINES a map as `load_pop_tree(img)` reads it: the own sidecar,
# or the co-clustered sibling's for a borrower — the file readers fingerprint or cite (share envelopes,
# figure staleness, export provenance). An `isfile` on the own path never sees a borrower's map.
@testset "pop_tree_sidecar — a borrowing segmentation's map is defined by the lender's sidecar" begin
    td = mktempdir(); lpdir = joinpath(td, "labelProps"); mkpath(lpdir)
    for vn in ("B", "T")
        open(joinpath(lpdir, "$(vn)__tracks.clustfeatures.json"), "w") do f
            JSON3.write(f, Dict("movement" => Dict("features" => ["live.track.speed"], "partOf" => ["u1"])))
        end
    end
    img = CciaImage(; dir = td)
    img.label_props = Dict("B" => "B.h5ad", "T" => "T.h5ad", "C" => "C.h5ad", "_active" => "B")
    bm = PopulationTree(pop_type = "trackclust", value_name = "B")
    add_pop!(bm, "Directed"; filter_measure = "clusters.movement", filter_fun = "in", filter_values = [3])
    save_pop_tree!(bm, td)
    own = gating_path(td, "B"; pop_type = "trackclust")
    @test pop_tree_sidecar(img, "B"; pop_type = "trackclust") == own
    @test pop_tree_sidecar(img, "T"; pop_type = "trackclust") == own         # T borrows B's map
    @test pop_tree_sidecar(img, "C"; pop_type = "trackclust") === nothing    # C was not in the run
    @test pop_tree_sidecar(img, "B"; pop_type = "flow") === nothing          # a gate map is per segmentation
    write(gating_path(td, "B"), "{}")
    @test pop_tree_sidecar(img, "B"; pop_type = "flow") == gating_path(td, "B")
    @test pop_tree_sidecar(img, "T"; pop_type = "flow") === nothing          # …and never borrowed
    rm(td; recursive = true)
end

# The MCP's region composition (`get_spatial_patterns`) counts each cluster population per region; a
# population picked before a re-run counts another cell set, so each row carries its stale reason, as
# the population and measure summaries do — a reader that never sees the manager gets the warning too.
@testset "region composition rows carry their population's cluster_pop_stale_in" begin
    td = mktempdir(); lpdir = joinpath(td, "labelProps"); mkpath(lpdir)
    props = joinpath(lpdir, "B.h5ad")
    Cecelia._write_clust_features!(props, "immune", ["mean_intensity_0"], ["u1"]; at = "2026-11-17T09:30:00.000")
    img = CciaImage(; dir = td); img.label_props = Dict("B" => "B.h5ad", "_active" => "B")
    m = Cecelia.PopulationTree(; pop_type = "clust", value_name = "B")
    add_pop!(m, "T"; filter_measure = "clusters.immune", filter_fun = "in", filter_values = [1])
    add_pop!(m, "B"; filter_measure = "clusters.immune", filter_fun = "in", filter_values = [2])
    add_pop!(m, "not T"; boolean_op = "not", boolean_pops = ["/T"])
    m.pops["/T"].run_at = "2026-11-16T10:00:00.000"                 # picked before the re-run
    m.pops["/B"].run_at = "2026-11-17T09:30:00.000"                 # picked on the run as it is
    # the composition matrix as `plot_summary_data` returns it: rows are pop paths, cells carry counts
    mat = Dict{String,Any}("yLabels" => ["/T", "/B", "/not T"], "xLabels" => ["1", "2"],
                           "cells" => [Dict("y" => "/T", "x" => "1", "count" => 3),
                                       Dict("y" => "/B", "x" => "2", "count" => 4)])
    g = Cecelia._composition_grid(mat, m, img)
    @test g.pops == ["/T", "/B", "/not T"] && g.counts == [[3, 0], [0, 4], [0, 0]]
    @test length(g.stale) == length(g.pops)
    @test occursin("re-run", g.stale[1])
    @test g.stale[2] === nothing
    @test startswith(g.stale[3], "/T: ")                            # built on the stale one
    @test Cecelia._composition_grid(Dict{String,Any}("yLabels" => [], "xLabels" => [], "cells" => []), m, img) === nothing
end

@testset "cluster_pop_suffix / cluster_id_owners — a cluster pop's run and who holds each id" begin
    clust = Cecelia.PopulationTree(; pop_type = "clust", value_name = "B")
    add_pop!(clust, "T"; filter_measure = "clusters.immune", filter_fun = "in", filter_values = [1, 2.0])
    add_pop!(clust, "B"; filter_measure = "clusters.immune", filter_fun = "in", filter_values = ["3"])
    add_pop!(clust, "other run"; filter_measure = "clusters.movement", filter_fun = "in", filter_values = [1])
    add_pop!(clust, "big"; filter_measure = "area", filter_fun = "gt", filter_values = 50)
    @test cluster_pop_suffix(clust.pops["/T"]) == "immune"
    @test cluster_pop_suffix(clust.pops["/big"]) === nothing         # a cluster-type map, but not a cluster column
    region = Cecelia.PopulationTree(; pop_type = "region", value_name = "B")
    add_pop!(region, "niche"; filter_measure = "regions.tissue", filter_fun = "in", filter_values = [0])
    add_pop!(region, "wrong family"; filter_measure = "clusters.tissue", filter_fun = "in", filter_values = [0])
    @test cluster_pop_suffix(region.pops["/niche"]) == "tissue"
    @test cluster_pop_suffix(region.pops["/wrong family"]) === nothing
    flow = Cecelia.PopulationTree(; pop_type = "flow", value_name = "B")
    add_pop!(flow, "c3"; filter_measure = "clusters.immune", filter_fun = "in", filter_values = [3])
    @test cluster_pop_suffix(flow.pops["/c3"]) === nothing             # a gating filter pop, not a cluster pop
    # 1, 2.0 and "3" are the ids 1, 2, 3; the other run's 1 is not this run's
    @test cluster_id_owners(clust, "immune") == Dict(1 => "/T", 2 => "/T", 3 => "/B")
    @test cluster_id_owners(clust, "immune"; except = "/T") == Dict(3 => "/B")
    @test cluster_id_owners(clust, "movement") == Dict(1 => "/other run")
    @test as_cluster_id(true) === nothing && as_cluster_id(2.5) === nothing && as_cluster_id("x") === nothing
    # a population that doesn't SELECT its values holds none of them: `neq 4` is every cluster but 4
    add_pop!(clust, "not 4"; filter_measure = "clusters.immune", filter_fun = "neq", filter_values = [4])
    add_pop!(clust, "above 5"; filter_measure = "clusters.immune", filter_fun = "gt", filter_values = 5)
    @test cluster_id_owners(clust, "immune") == Dict(1 => "/T", 2 => "/T", 3 => "/B")
end
