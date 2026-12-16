# ── Downstream harness, phase 1: track measures against planted tracks ───────────────────────────────
#
# docs/todo/SYNTHETIC_AUDIT_VERDICT.md section 11. Tracks planted with a known answer (harness/plant.jl)
# enter as a user's external tracks do — the `ccia-importTracks` plugin's "create" mode on an image record
# with no pixels (harness/fixture.jl) — and go through `tracking.track_measures` by `run_task`. Three kinds:
#   1. planted effect   — speeds, durations and the arrested fraction come back as planted;
#   2. planted null     — a field planted with zero net drift raises no drift finding, and the same field
#                         with a drift added does (the drift-only confound a speed claim must not miss);
#   3. invariance       — a rigid move of the field, shuffled rows, and a different pixel size leave every
#                         µm measure unchanged; a doubled frame interval halves speed and nothing else.
# The truth is in the planting, never in a previous run's output.

include(joinpath(@__DIR__, "harness", "plant.jl"))
include(joinpath(@__DIR__, "harness", "fixture.jl"))

const _H1_SX, _H1_SY = 0.5, 0.4          # µm/px, X ≠ Y so an axis swap in a conversion changes speeds
const _H1_DT_S       = 30.0              # s/frame → 0.5 min
const _H1_T          = 40
const _H1_SPEED_CAP  = 3.0               # µm/min: walkers are planted at ≥ 6, arrested cells sit far below

@testset "harness phase 1 — track measures on planted tracks" begin
    dt_min = _H1_DT_S / 60
    field  = plant_field(11; n_frames = _H1_T, dt_min = dt_min, n_walk = 17, n_park = 3, n_confined = 2)
    proj = create_project!(name = "harness1")
    set  = add_set!(proj; name = "s1"); save!(proj)
    image(name; sx = _H1_SX, sy = _H1_SY, dt_s = _H1_DT_S) =
        harness_image!(set; name = name, sx = sx, sy = sy, dt_s = dt_s, n_frames = _H1_T)
    harness_install_plugin!()
    try
        img  = image("planted")
        base = harness_import_and_measure!(img, field, "pts")
        kinds = [tr.kind for tr in field]

        # ── 1. planted effect ─────────────────────────────────────────────────────────────────────
        # fails if a track is lost, split or merged between the CSV and the track table
        @test base.label == collect(1:length(field))
        # fails if the file's frame numbering is not undone: TrackMate counts from 0, as cecelia does,
        # so frame 0 must stay frame 0 — off by one, attach mode pairs every spot with the wrong frame
        @test extrema(harness_cells(img, "pts").centroid_t) == (0, _H1_T - 1)
        walk = findall(==(:walk), kinds)
        # fails if speed is not µm/min: a lost or seconds-vs-minutes frame interval, a pixel size read
        # from the wrong axis, or the plugin's µm → px conversion not undone by the measure
        @test all(isapprox.(base[walk, "live.track.speed"], [field[i].truth.speed for i in walk];
                            rtol = 1e-4))
        # fails if a track is truncated or frames are dropped
        @test all(≈((_H1_T - 1) * dt_min), base[!, "live.track.duration"])
        # the arrested fraction a speed threshold recovers is exactly the planted one
        arrested = base[!, "live.track.speed"] .< _H1_SPEED_CAP
        @test findall(arrested) == findall(==(:park), kinds)
        # a confined cell can never be displaced more than its disc's diameter
        conf = findall(==(:confined), kinds)
        @test all(base[conf, "live.track.displacement"] .<= 2 .* [field[i].truth.radius_um for i in conf] .+ 1e-3)

        # ── 2. planted null and the drift-only confound ───────────────────────────────────────────
        # every track has a mirrored twin, so the field's net step is zero: no drift finding
        @test "tracking.field_drift" ∉ harness_qc_codes(img, "pts")
        drifting = image("drifting")
        drifted = harness_import_and_measure!(drifting, add_drift(field, (1.0, 0.5)), "pts")
        # fails if the measures run stops banking the drift diagnostic: a 1.1 µm/frame field drift raises
        # every walker's apparent speed, and nothing but this finding says why
        @test "tracking.field_drift" ∈ harness_qc_codes(drifting, "pts")
        @test mean(drifted[walk, "live.track.speed"]) > mean(base[walk, "live.track.speed"])

        # ── 3. invariance ─────────────────────────────────────────────────────────────────────────
        # 1e-3: centroids are stored as float32 pixels, so a moved field re-rounds them — worth up to
        # ~0.005° of turning angle on an arrested cell's sub-µm steps. An axis swap or a unit slip moves
        # speeds by ≥ 20% (X ≠ Y here), far outside it.
        same(a, b; cols = HARNESS_TRACK_COLS) =
            all(c -> all(isapprox.(a[!, c], b[!, c]; rtol = 1e-3, atol = 1e-3)), cols)
        # rotated 37° about the field centre and shifted: a rigid move changes no track measure
        @test same(base, harness_import_and_measure!(image("moved"),
                                                     rigid_move(field, deg2rad(37); shift = (40.0, -60.0)), "pts"))
        # the same rows in a shuffled order: the table is keyed by track and frame, not by row position
        @test same(base, harness_import_and_measure!(image("shuffled"), field, "pts";
                                                     order = n -> randperm(Xoshiro(3), n)))
        # the same µm positions on a finer pixel grid: µm measures do not depend on the pixel size
        @test same(base, harness_import_and_measure!(image("finer"; sx = _H1_SX / 2, sy = _H1_SY / 3),
                                                     field, "pts"))
        # the frame interval doubled: speed halves, duration doubles, the path itself is unchanged
        slow = harness_import_and_measure!(image("slower"; dt_s = 2 * _H1_DT_S), field, "pts")
        @test all(isapprox.(slow[!, "live.track.speed"], base[!, "live.track.speed"] ./ 2; rtol = 1e-4))
        @test all(isapprox.(slow[!, "live.track.duration"], base[!, "live.track.duration"] .* 2; rtol = 1e-4))
        @test same(base, slow; cols = ["live.track.trackLength", "live.track.displacement",
                                       "live.track.straightness", "live.track.meanTurningAngle"])
    finally
        harness_remove_plugin!()
    end
end
