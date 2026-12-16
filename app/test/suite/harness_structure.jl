# ── Downstream harness, phase 5: distance to a structure over time ───────────────────────────────────
#
# docs/todo/SYNTHETIC_AUDIT_VERDICT.md section 11. Same entry point as phases 1–4 (a stub image and the
# points import), a 20-frame movie: a compact structure that sits on the left for the first ten frames and
# on the right for the last ten, and three populations planted at a distance from it in every frame
# (`plant_structure`). Against that, `spatialAnalysis.proximityProfile` with 15 µm bands:
#   1. Planted effect — every near cell in the first band, every mid cell in the second, every far cell in
#      the open band beyond 45 µm. The far cells sit where the structure is in the other half of the movie,
#      so a distance that ignores the frame would put them in the first band;
#   2. Invariances — the same records with the rows shuffled, at a finer pixel size (the bands are µm) and
#      with the whole field turned and shifted;
#   3. Planted null — a structure population with no cells is flagged by the run's QC.
#
# `contactsMeshes` (surface distance) meshes label masks, so it is out of reach of a points table: it stays
# with the CONTMESH fixture (section 10).

@testset "harness phase 5 — distance to a moving structure, frame by frame" begin
    proj   = create_project!(name = "harness5")
    set    = add_set!(proj; name = "s1"); save!(proj)
    kinds  = PLANTED_STRUCTURE_KINDS
    tracks = plant_structure(3)
    n_t    = 20
    harness_install_plugin!()
    try
        function profile(name; sx = 0.5, field = tracks, order = nothing, structure = "pts/structure")
            img = harness_image!(set; name = name, sx = sx, sy = sx, dt_s = 30, n_frames = n_t)
            harness_kind_cells!(img, field, "pts", kinds; order = order)
            harness_kind_gates!(img, "pts", kinds)
            harness_run("spatialAnalysis.proximityProfile", img, Dict{String,Any}(
                "proximitySuffix" => "p", "structurePops" => [structure],
                "pops" => ["pts/near", "pts/mid", "pts/far"], "bandWidth" => 15.0, "nBands" => 3))
            out = JSON3.read(read(img_proximity_path(img, "p"), String))
            img, Dict((String(r["pop"]), String(r["band"])) => Int(r["n"]) for r in out["records"])
        end
        n_kind = 6 * n_t                                         # six tracks a kind, a cell per frame
        bands  = ["0–15 µm", "15–30 µm", "30–45 µm", ">45 µm"]
        want   = Dict(("pts/$k", b) => (b == bands[i] ? n_kind : 0)
                      for (k, i) in ((:near, 1), (:mid, 2), (:far, 4)) for b in bands)

        # ── 1. Planted effect ──────────────────────────────────────────────────────────────────────
        img, rec = profile("structure")
        # fails if a cell is measured against the structure of another frame (far → first band), or if
        # the bands are read in pixels (mid → first band at 0.5 µm/px)
        @test rec == want
        @test Int(JSON3.read(read(img_proximity_path(img, "p"), String))["nStructureCells"]) == 4 * n_t

        # ── 2. Invariances ─────────────────────────────────────────────────────────────────────────
        @test last(profile("structure-shuffled"; order = n -> randperm(Xoshiro(9), n))) == want
        @test last(profile("structure-finer"; sx = 0.25)) == want
        @test last(profile("structure-moved"; field = rigid_move(tracks, 0.7; shift = (40.0, -30.0)))) == want

        # ── 3. Planted null: no structure ──────────────────────────────────────────────────────────
        img0, rec0 = profile("structure-none"; structure = "pts/none")
        @test all(==(0), values(rec0))
        qc = something(read_qc(img0, "spatialAnalysis.proximityProfile", "p"), Dict("findings" => []))
        @test "proximity.no_structure" in [string(f["code"]) for f in qc["findings"]]
    finally
        harness_remove_plugin!()
    end
end
