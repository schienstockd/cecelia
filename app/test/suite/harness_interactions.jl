# ── Downstream harness, phase 6: cell contacts, an aggregate, neighbour interactions, spatial pattern ──
#
# docs/todo/SYNTHETIC_AUDIT_VERDICT.md section 11. Same entry point as phases 1–5 (a stub image and the
# points import), a still: 16 DC–T pairs 6 µm apart, 16 B cells far from both, a 10-cell aggregate, a
# random population and a random background (`plant_interactions`). Against that:
#   1. Cell contacts   — every T cell touches its own DC at 6 µm; no B cell touches any;
#   2. Aggregates      — one aggregate, and it is exactly the planted cells;
#   3. Neighbour stats — over a neighbour graph, T–DC is associated beyond chance; B–DC never meet;
#   4. Spatial pattern — the aggregate is clustered; the random population is not (planted null);
#   5. Region edge     — probes at known distances from a block of cells' boundary get them, inside or out;
#   6. Invariances     — the same contacts, aggregate and edge distances with the rows shuffled and at a
#                        finer pixel size.
#
# `aggregatesMeshes` meshes label masks, out of reach of a points table like `contactsMeshes` (phase 5).

@testset "harness phase 6 — contacts, an aggregate, interactions and patterns on planted cells" begin
    proj   = create_project!(name = "harness6")
    set    = add_set!(proj; name = "s1"); save!(proj)
    kinds  = PLANTED_INTERACTION_KINDS
    tracks = plant_interactions(5)
    harness_install_plugin!()
    try
        function planted(name; sx = 0.5, order = nothing)
            img = harness_image!(set; name = name, sx = sx, sy = sx, dt_s = 30, n_frames = 1)
            cells = harness_kind_cells!(img, tracks, "pts", kinds; order = order)
            harness_kind_gates!(img, "pts", kinds)
            img, cells
        end
        by_plant(img, cells, col) = harness_by_plant(img, cells, "pts", col)
        colname(img, pat) = only(filter(c -> occursin(pat, c), names(label_props(img_label_props_path(img, "pts")) |> as_df)))
        is_k(kind) = [tr.kind == kind for tr in tracks]

        function contacts_and_aggregate(img, cells)
            harness_run("spatialAnalysis.cellContacts", img, Dict{String,Any}(
                "popsA" => ["pts/tc", "pts/bc"], "popsB" => ["pts/dc"], "maxContactDist" => 10.0))
            harness_run("spatialAnalysis.detectAggregates", img, Dict{String,Any}(
                "aggregateName" => "a", "pops" => ["pts/root"], "clustDiameter" => 15.0, "minCells" => 5))
            track_of = Dict(cells.label .=> cells.track_id)
            contact = by_plant(img, cells, colname(img, r"\.cell\.contact#"))
            dist    = by_plant(img, cells, colname(img, r"\.min_distance#"))
            partner = by_plant(img, cells, colname(img, r"\.contact_id#"))
            agg     = by_plant(img, cells, colname(img, r"\.is\.aggregate#a$"))
            (; contact = contact[is_k(:tc) .| is_k(:bc)], tc_dist = dist[is_k(:tc)], bc_dist = dist[is_k(:bc)],
               partner = [track_of[Int(l)] for l in partner[is_k(:tc)]],     # as planted DC index
               agg = Bool.(agg .== 1))
        end

        # ── 1. + 2. Contacts and the aggregate ─────────────────────────────────────────────────────
        img, cells = planted("interactions")
        r = contacts_and_aggregate(img, cells)
        # fails if a T cell is paired with a DC other than its own, or a distance is read in pixels
        @test r.partner == collect(1:16)
        @test all(d -> isapprox(d, 6.0; atol = 0.01), r.tc_dist)
        @test all(>(100.0), r.bc_dist)
        @test r.contact == vcat(fill(1.0, 16), fill(0.0, 16))
        # fails if a cell is added to or left out of the aggregate
        @test r.agg == is_k(:agg)

        # ── 3. Neighbour stats ─────────────────────────────────────────────────────────────────────
        harness_run("spatialAnalysis.cellNeighbours", img,
                    Dict{String,Any}("graphSuffix" => "g", "pops" => ["pts/root"], "neighbourRadius" => 30.0))
        harness_run("spatialAnalysis.neighbourStats", img, Dict{String,Any}(
            "graphSuffix" => "g", "statsSuffix" => "s", "basisPops" => ["pts/dc", "pts/tc", "pts/bc", "pts/bg"],
            "nPermutations" => 200))
        st = JSON3.read(read(img_stats_path(img, "s"), String))
        pair(a, b) = only(x for x in st["records"] if Set([x["popA"], x["popB"]]) == Set([a, b]))
        td = pair("pts/tc", "pts/dc")
        @test td["observed"] == 16 && td["association"] == "associated" && td["significant"]
        @test pair("pts/bc", "pts/dc")["observed"] == 0

        # ── 4. Spatial pattern ─────────────────────────────────────────────────────────────────────
        harness_run("spatialAnalysis.spatialPattern", img, Dict{String,Any}(
            "graphSuffix" => "g", "patternSuffix" => "p", "pops" => ["pts/agg", "pts/rnd"], "rMax" => 100.0,
            "nPermutations" => 200))
        pat = Dict(String(x["pop"]) => x for x in JSON3.read(read(img_pattern_path(img, "p"), String))["records"])
        @test pat["pts/agg"]["significant"] && pat["pts/agg"]["nnRatio"] < 1
        @test !pat["pts/rnd"]["significant"]                     # planted null: placed at random

        # ── 5. Region edge ─────────────────────────────────────────────────────────────────────────
        # The shape is drawn from the block's centroids and closed with a radius, so its boundary sits within
        # a grid step or so of the block's sides: distances are asserted to 10 µm, inside or out exactly
        block = plant_region_block()
        function edge(name; sx = 0.5, order = nothing)
            im = harness_image!(set; name = name, sx = sx, sy = sx, dt_s = 30, n_frames = 1)
            cs = harness_kind_cells!(im, block, "pts", PLANTED_REGION_KINDS; order = order)
            harness_kind_gates!(im, "pts", PLANTED_REGION_KINDS)
            harness_run("spatialAnalysis.regionEdge", im, Dict{String,Any}("edgeName" => "e", "regionPops" => ["pts/reg"]))
            probes = [tr.kind == :probe for tr in block]
            col(pat) = by_plant(im, cs, colname(im, pat))[probes]
            (; inside = Bool.(col(r"\.inside#e$") .== 1), dist = col(r"\.edge_dist#e$"))
        end
        e = edge("edge")
        @test e.inside == [p[3] for p in PLANTED_PROBES]
        @test all(isapprox.(e.dist, [p[4] for p in PLANTED_PROBES]; atol = 10.0))
        ef = edge("edge-finer"; sx = 0.25)
        @test ef.inside == e.inside && all(isapprox.(ef.dist, e.dist; atol = 1.0))
        es = edge("edge-shuffled"; order = n -> randperm(Xoshiro(17), n))
        @test es.inside == e.inside && all(isapprox.(es.dist, e.dist; atol = 1.0))

        # ── 6. Invariances ─────────────────────────────────────────────────────────────────────────
        @test contacts_and_aggregate(planted("interactions-shuffled"; order = n -> randperm(Xoshiro(13), n))...) == r
        rf = contacts_and_aggregate(planted("interactions-finer"; sx = 0.25)...)
        @test rf.partner == r.partner && rf.contact == r.contact && rf.agg == r.agg
        @test all(d -> isapprox(d, 6.0; atol = 0.01), rf.tc_dist)
    finally
        harness_remove_plugin!()
    end
end
