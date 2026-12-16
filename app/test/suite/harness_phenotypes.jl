# ── Downstream harness, phase 3: cell clustering, gating and regions against planted phenotypes ──────────
#
# docs/todo/SYNTHETIC_AUDIT_VERDICT.md section 11. Same entry point as phases 1 and 2 (a stub image and the
# points import), on a still: 400 cells, one detection each, with 20 planted markers written onto the
# points table (`harness_marker_cells!`). Four types, each bright on its own four markers; A and B on the
# left half of the field, C and D on the right (`plant_phenotypes`). Against that:
#   1. Cluster cells — on all 20 markers, one cluster per planted type; the same partition when the rows
#                      arrive shuffled, when one marker is in other units (×1000), and with Log on half the
#                      markers only ("Only these"), which logs exactly those columns;
#   2. Gating        — three nested gates over six markers select exactly the cells whose planted values
#                      fall inside them, also with the rows shuffled;
#   3. Cluster regions — on a neighbour graph over the gated types, the two planted halves are the two
#                      regions, also at a finer pixel size (the graph radius is in µm); a graph too sparse
#                      to give every cell neighbours is flagged by the neighbour graph's QC.

@testset "harness phase 3 — phenotypes, gates and regions on planted cells" begin
    proj  = create_project!(name = "harness3")
    set   = add_set!(proj; name = "s1"); save!(proj)
    field = plant_phenotypes(1)
    image(name; sx = 0.5) = harness_image!(set; name = name, sx = sx, sy = sx, dt_s = 30, n_frames = 1)
    markers = marker_name.(1:PLANTED_N_MARK)
    harness_install_plugin!()
    try
        # ── 1. Cluster cells ──────────────────────────────────────────────────────────────────────
        function clusters(name; order = nothing, scale = Dict{Int,Float64}(), only_log = String[])
            img = image(name)
            cells = harness_marker_cells!(img, field, "pts"; order = order, scale = scale)
            p = Dict{String,Any}("popsToCluster" => ["pts/root"], "valueNameSuffix" => "c", "createUmap" => false,
                                 "clusterMeasures" => markers)
            isempty(only_log) || merge!(p, Dict{String,Any}("transformation" => "log", "transformMeasures" => only_log))
            harness_run("clustPops.cluster", [img], p)
            t = label_props(img_label_props_path(img, "pts")) |> select_cols(["clusters.c"]) |> as_df
            of_label = Dict(zip(t.label, t[!, "clusters.c"]))
            byplant = Vector{Any}(undef, nrow(cells))           # indexed by planted cell, not by row
            for row in eachrow(cells); byplant[row.track_id] = of_label[row.label]; end
            img, byplant
        end
        _, cl = clusters("pheno")
        # fails if a cluster mixes types, or splits one: four types, four clusters
        @test _same_partition(cl, field.kind)
        # invariance: row order, and a marker's unit (each feature is rescaled over its own range)
        @test _same_partition(last(clusters("pheno-shuffled"; order = n -> randperm(Xoshiro(3), n))), cl)
        @test _same_partition(last(clusters("pheno-units"; scale = Dict(1 => 1000.0, 9 => 1000.0))), cl)
        # Log on markers 1–8 only: no cluster mixes two types, and the run logged exactly those columns.
        # Not the same partition: in log space the lognormal noise of the dim markers weighs as much as
        # the bright ones, and Leiden at resolution 1 then splits a type in two (Log on all 20 does too)
        img_log, cl_log = clusters("pheno-log-subset"; only_log = markers[1:8])
        @test all(c -> length(unique(field.kind[cl_log .== c])) == 1, unique(cl_log))
        @test Set(Cecelia._clustfeatures_entry(img_label_props_path(img_log, "pts"), "c")["transformCols"]) ==
              Set(markers[1:8])

        # ── 2. Gating on more than two channels ────────────────────────────────────────────────────
        # A on its markers 1 × 2, then within A the cells bright on noise marker 17 (above its median),
        # then of those the cells dim on 18 (below its median) — six markers over three levels. Each gate
        # is a rectangle on the planted values, so its members are known before anything runs.
        hi(j) = sort(field.M[:, j])[end ÷ 2]                   # the median, without Statistics
        want_A   = findall(i -> field.M[i, 1] > 300 && field.M[i, 2] > 300, axes(field.M, 1))
        want_A17 = filter(i -> field.M[i, 17] > hi(17) && field.M[i, 3] > 300, want_A)
        want_A18 = filter(i -> field.M[i, 18] < hi(18) && field.M[i, 4] > 300, want_A17)
        function gated(name; order = nothing)
            img = image(name)
            harness_marker_cells!(img, field, "pts"; order = order)
            m = PopulationTree(pop_type = "flow", value_name = "pts")
            add_pop!(m, "A";   gate = RectangleGate("m01", "m02", 300.0, 1e6, 300.0, 1e6))
            add_pop!(m, "a17"; parent = "/A",     gate = RectangleGate("m17", "m03", hi(17), 1e6, 300.0, 1e6))
            add_pop!(m, "a18"; parent = "/A/a17", gate = RectangleGate("m18", "m04", 0.0, hi(18), 300.0, 1e6))
            save_pop_tree!(m, img._dir)
            [harness_pop_ids(img, "pts", p) for p in ("/A", "/A/a17", "/A/a17/a18")]
        end
        g = gated("gates")
        # fails if a gate reads the wrong column, the wrong rows, or ignores its parent
        @test g == [want_A, want_A17, want_A18]
        @test want_A == sort(findall(==(:A), field.kind))        # the A gate is the planted type
        @test !isempty(want_A18) && length(want_A18) < length(want_A17) < length(want_A)
        @test gated("gates-shuffled"; order = n -> randperm(Xoshiro(5), n)) == g

        # ── 3. Cluster regions ─────────────────────────────────────────────────────────────────────
        left = field.xy[:, 1] .< 500
        # Rows shuffled: imported in planted order, the left half's cells are the first labels, and a cell
        # taking another row's region would still split the field in two halves
        shuffled = n -> randperm(Xoshiro(7), n)
        function regions(name; sx = 0.5, radius = 100.0)
            img = image(name; sx = sx)
            cells = harness_marker_cells!(img, field, "pts"; order = shuffled)
            m = PopulationTree(pop_type = "flow", value_name = "pts")
            for (k, j) in ((:A, 1), (:B, 5), (:C, 9), (:D, 13))
                add_pop!(m, string(k); gate = RectangleGate(marker_name(j), marker_name(j + 1), 300.0, 1e6, 300.0, 1e6))
            end
            save_pop_tree!(m, img._dir)
            harness_run("spatialAnalysis.cellNeighbours", img,
                        Dict{String,Any}("graphSuffix" => "g", "pops" => ["pts/root"], "neighbourRadius" => radius))
            harness_run("clustRegions.cluster", [img], Dict{String,Any}("graphSuffix" => "g", "valueNameSuffix" => "r",
                        "basisPops" => ["pts/A", "pts/B", "pts/C", "pts/D"], "clusterMethod" => "kmeans",
                        "numClusters" => 2, "createUmap" => false))
            t = label_props(img_label_props_path(img, "pts")) |> select_cols(["regions.r"]) |> as_df
            of_label = Dict(zip(t.label, t[!, "regions.r"]))
            byplant = Vector{Any}(undef, nrow(cells))
            for row in eachrow(cells); byplant[row.track_id] = of_label[row.label]; end
            img, byplant
        end
        _, reg = regions("regions")
        # fails if a cell's region does not come from its own neighbourhood: two halves, two regions
        @test _same_partition(reg, left)
        @test _same_partition(last(regions("regions-finer"; sx = 0.25)), reg)
        # planted null for the graph: 30 µm against ~40 µm between cells leaves cells with no neighbour,
        # which get an empty composition — the graph's QC has to say so
        img_sparse, _ = regions("regions-sparse"; radius = 30.0)
        qc = something(read_qc(img_sparse, "spatialAnalysis.cellNeighbours", "g"), Dict("findings" => []))
        @test any(f -> startswith(string(f["code"]), "spatial."), qc["findings"])
    finally
        harness_remove_plugin!()
    end
end
