# ── Downstream harness, phase 2: behaviour against planted states ────────────────────────────────────
#
# docs/todo/SYNTHETIC_AUDIT_VERDICT.md section 11. Same entry point as phase 1 (harness_track_measures.jl,
# included before this file): planted tracks, the points import, track measures. Then the behaviour stack
# by `run_task`, each against what was planted:
#   1. HMM states       — tracks switch between a fast persistent walk and a near-arrested random walk at
#                         planted frames; a 2-state fit must decode every frame's planted state, and do it
#                         again on a rigidly moved field, shuffled rows, a finer pixel size and a slower
#                         frame interval (speed halves for both states; which state a frame is in does not);
#   2. HMM transitions  — the state changes land on the planted switch frames, and nowhere else; the
#                         observer's behaviour summary reports the planted fast share and switch count;
#   3. Cluster tracks   — with Log on, walkers, arrested and confined cells get one cluster each, a track
#                         and its mirrored twin (identical measures) always share one, and shuffled rows
#                         give the same partition;
#   4. Motif discovery  — a burst that recurs within each track is found; a burst that occurs once in each
#                         of many tracks is not (`@test_broken`, see there);
#   5. No cells         — an image without cells in the populations is logged `skipped`, not `done`, by the
#                         HMM and motif tasks, and is not in their run records.

const _H2_SX, _H2_SY = 0.5, 0.4
const _H2_DT_S       = 30.0
const _H2_T          = 40

# Same partition up to the naming of its parts: the state codes an HMM or Leiden picks are arbitrary.
_same_partition(a, b) = length(a) == length(b) &&
    length(unique(zip(a, b))) == length(unique(a)) == length(unique(b))

# Frames (2-based within a track, as `switch_at`) where the transitions column records a change of state.
function _flip_frames(cells, track_id, col)
    rows = findall(==(track_id), cells.track_id)
    [Int(cells.centroid_t[i]) + 1 for i in rows
     if !ismissing(cells[i, col]) && ((a, b) = split(cells[i, col], "_"); a != b)]
end

@testset "harness phase 2 — behaviour on planted states" begin
    dt_min = _H2_DT_S / 60
    proj = create_project!(name = "harness2")
    set  = add_set!(proj; name = "s1"); save!(proj)
    image(name; sx = _H2_SX, sy = _H2_SY, dt_s = _H2_DT_S) =
        harness_image!(set; name = name, sx = sx, sy = sy, dt_s = dt_s, n_frames = _H2_T)
    state_col, trans_col = "live.cell.hmm.state.default", "live.cell.hmm.transitions.default"
    harness_install_plugin!()
    try
        # ── 1 + 2. HMM states and transitions ─────────────────────────────────────────────────────
        sw = plant_switching(5; n_frames = _H2_T, dt_min = dt_min)
        function hmm_cells(name, tracks; order = nothing, kw...)
            img = image(name; kw...)
            harness_import_and_measure!(img, tracks, "pts"; order = order)
            harness_run("behaviour.hmm", [img], harness_hmm_params("pts"))
            img, harness_cells(img, "pts")
        end
        img_sw, cells = hmm_cells("switching", sw)
        planted = [sw[r.track_id].truth.state[Int(r.centroid_t) + 1] for r in eachrow(cells)]
        st      = cells[!, state_col]
        decoded = .!isnan.(st)
        # a cell's speed needs the frame before it and its turning angle two: the first two frames of
        # every track have no state, every other frame has one
        @test findall(.!decoded) == findall(Int.(cells.centroid_t) .< 2)
        # fails if the fit does not separate the planted states, or decodes them out of register with
        # the frames (a state assigned one frame late is wrong at every switch)
        fast = round(mean(st[decoded .& (planted .== :fast)]))
        @test mean((st[decoded] .== fast) .== (planted[decoded] .== :fast)) >= 0.98
        # fails if transitions are counted on the wrong frame, missed, or invented between frames of one
        # state; a switch in the first two frames would be undecodable, and none is planted there
        @test all(k -> _flip_frames(cells, k, trans_col) == sw[k].truth.switch_at, eachindex(sw))

        # the observer's behaviour summary reports the same run: one decoded cell per frame after the
        # second, the planted share of fast frames, and one switch per planted switch
        bs  = behaviour_summary(proj; image_uid = img_sw.uid).images[1].behaviour
        sts = only(filter(e -> e.column == state_col, bs))
        trs = only(filter(e -> e.column == trans_col, bs))
        planted_fast = sum(count(==(:fast), tr.truth.state[3:end]) for tr in sw)
        @test sts.n == length(sw) * (_H2_T - 2) && sts.nStates == 2
        # fails if the summary drops or double-counts cells, or reports another column's states
        @test isapprox(only(d.fraction for d in sts.distribution if d.value == string(fast)),
                       planted_fast / sts.n; atol = 0.02)
        @test sum(d.n for d in trs.distribution if ((a, b) = split(d.value, "_"); a != b)) ==
              sum(length(tr.truth.switch_at) for tr in sw)

        # invariance: the states are a property of the motion, not of where it is, how the rows are
        # ordered, how big a pixel is, or the frame interval's unit of speed
        for (name, tracks, kw) in (
                ("moved",    rigid_move(sw, deg2rad(37); shift = (40.0, -60.0)), (;)),
                ("shuffled", sw, (; order = n -> randperm(Xoshiro(3), n))),
                ("finer",    sw, (; sx = _H2_SX / 2, sy = _H2_SY / 3)),
                ("slower",   sw, (; dt_s = 2 * _H2_DT_S)))
            _, c = hmm_cells(name, tracks; kw...)
            @test _same_partition(c[!, state_col][decoded], st[decoded])
            # shuffled rows reach the transitions out of time order: they must sort within each track
            @test all(k -> _flip_frames(c, k, trans_col) == sw[k].truth.switch_at, eachindex(sw))
        end

        # ── 3. Cluster tracks ─────────────────────────────────────────────────────────────────────
        # Equal numbers of walkers (6–14 µm/min), arrested cells (< 1 µm displaced) and confined cells
        # (4–8 µm displaced). Each feature is rescaled to 0–1 over its own range, and walkers displace up
        # to ~230 µm, so on a linear scale arrested and confined both sit near 0 (one seed of five put
        # confined cells in a walker cluster); Log spreads the low end and separated all three on all five.
        field = plant_field(11; n_frames = _H2_T, dt_min = dt_min, n_walk = 8, n_park = 8, n_confined = 8)
        kinds = [tr.kind for tr in field]
        motility = ["live.track.speed", "live.track.straightness", "live.track.displacement"]
        function clusters(name; order = nothing, measures = motility, only_log = String[], img = image(name))
            harness_import_and_measure!(img, field, "pts"; order = order)
            p = Dict{String,Any}("popsToCluster" => ["pts/_tracked"], "valueNameSuffix" => "h",
                                 "createUmap" => false, "transformation" => "log",
                                 "clusterMeasures" => measures, "transformMeasures" => only_log)
            harness_run("clustTracks.cluster", [img], p)
            t = label_props(img_track_props_path(img, "pts")) |> select_cols(["clusters.h"]) |> as_df
            sort!(t, :label)[!, "clusters.h"]
        end
        cl = clusters("mixed")
        # fails if a cluster mixes kinds of motion, or splits one: three kinds, three clusters
        @test _same_partition(cl, kinds)
        n = length(field) ÷ 2               # `with_twins`: track i + n is the mirror of track i
        # fails if identical measures can land in different clusters (feature rows misaligned with tracks)
        @test cl[1:n] == cl[n+1:end]
        @test _same_partition(clusters("mixed-shuffled"; order = n -> randperm(Xoshiro(3), n)), cl)

        # Log on the heavy-tailed measures only ("Only these"): straightness and turning angle stay linear
        # and the kinds still separate; the run logs exactly the columns those picks produce — a cell
        # measure all its per-track aggregates, a track measure itself
        img_sub = image("mixed-log-subset")
        only_log = ["live.cell.speed", "live.track.displacement"]
        cl_sub = clusters("mixed-log-subset"; img = img_sub, only_log = only_log,
                          measures = vcat(motility, "live.track.meanTurningAngle", "live.cell.speed"))
        @test _same_partition(cl_sub, kinds)
        run = Cecelia._clustfeatures_entry(img_track_props_path(img_sub, "pts"), "h")   # what the run logged
        aggs = [c for c in run["features"] if startswith(c, "live.cell.speed.")]
        @test !isempty(aggs) && Set(run["transformCols"]) == Set(vcat(aggs, "live.track.displacement"))
        # minimum track length: a track with exactly that many frames is clustered, one shorter is not
        cut = [PlantedTrack(tr.kind, tr.xy[1:(i == 1 ? 5 : i == 2 ? 6 : end), :], tr.truth) for (i, tr) in enumerate(field)]
        img_cut = image("short-tracks")
        harness_import_and_measure!(img_cut, cut, "pts")
        harness_run("clustTracks.cluster", [img_cut], Dict{String,Any}(
            "popsToCluster" => ["pts/_tracked"], "valueNameSuffix" => "h", "createUmap" => false,
            "clusterMeasures" => motility, "minTracklength" => 6))
        t_cut = sort!(label_props(img_track_props_path(img_cut, "pts")) |> select_cols(["clusters.h"]) |> as_df, :label)
        @test findall(c -> ismissing(c) || isnan(c), t_cut[!, "clusters.h"]) == [1]
        # a pick that is not clustered on fails the run rather than doing nothing
        @test_throws ErrorException clusters("mixed-log-stray"; only_log = ["live.track.duration"])

        # an image that was never tracked is skipped, and where it stands in the set changes nothing: every
        # picked measure is clustered on. A pick no image has stops the run and is named.
        tracked, untracked = image("set-tracked"), image("set-untracked")
        for i in (tracked, untracked); harness_import_and_measure!(i, field, "pts"); end
        label_props(img_label_props_path(untracked, "pts")) |> drop_obs(["track_id"]) |> save!
        rm(img_track_props_path(untracked, "pts"))
        picks = ["live.cell.speed", "live.track.speed", "live.track.straightness"]
        set_run(imgs, measures) = harness_run("clustTracks.cluster", imgs, Dict{String,Any}(
            "popsToCluster" => ["pts/_tracked"], "valueNameSuffix" => "set", "createUmap" => false,
            "clusterMeasures" => measures))
        for imgs in ([untracked, tracked], [tracked, untracked])
            set_run(imgs, picks)
            fs = Cecelia._clustfeatures_entry(img_track_props_path(tracked, "pts"), "set")["features"]
            @test Set(fs) == Set(vcat("live.cell.speed." .* ["mean", "median", "sum", "sd", "qUp", "qLow"], picks[2:3]))
        end
        for gone in ("live.track.nope", "live.cell.nope")
            err = try set_run([untracked, tracked], vcat(picks, gone)); "" catch e; sprint(showerror, e) end
            @test occursin("no track has $gone", err)
        end

        # ── 4. Motif discovery ────────────────────────────────────────────────────────────────────
        # Slow tracks with 6-frame fast bursts; motif cells must sit in burst frames well above the
        # bursts' share of all frames. `n_bursts = 2` repeats the burst inside each track. Rows are
        # shuffled: in file order a track's frames are adjacent rows, and a window mapped by row
        # position instead of by its own track's frames would pass by coincidence.
        function motif_enrichment(name, n_bursts)
            rng = Xoshiro(3)
            base = map(1:12) do _
                b  = rand(rng, 4:12)
                sa = n_bursts == 1 ? [b, b + 6] : [b, b + 6, b + 16, b + 22]
                switching_walk(rng, (500.0, 500.0) .+ 60 .* (2 .* rand(rng, 2) .- 1), _H2_T;
                               dt_min = dt_min, switch_at = sa, first = :slow)
            end
            tracks = with_twins(base, (20.0, -20.0))
            img = image(name)
            harness_import_and_measure!(img, tracks, "pts"; order = n -> randperm(Xoshiro(4), n))
            harness_run("behaviour.hmm", [img], harness_hmm_params("pts"))
            harness_run("behaviour.motif_discovery", [img],
                        Dict("pops" => ["pts/_tracked"], "windowMin" => 5 * dt_min, "topK" => 50))
            c  = harness_cells(img, "pts")
            pl = [tracks[r.track_id].truth.state[Int(r.centroid_t) + 1] == :fast for r in eachrow(c)]
            mc = c[!, "motif.class"]
            in_motif = .!ismissing.(mc) .& (mc .!= "")
            mean(pl[in_motif]) / mean(pl)
        end
        # fails if motif windows are not mapped back onto their own track's frames, or the burst is
        # not among the strongest matches
        @test motif_enrichment("bursts-recurring", 2) >= 2
        # The matrix profile is a self-join within each track (motif_discovery_run.py `_per_track_mp`):
        # a window is a candidate only if it recurs IN ITS OWN TRACK, so a pattern every track shows once
        # is never one.
        # Here every burst has an identical copy in its twin track, and no motif cell is in a burst (#3052).
        @test_broken motif_enrichment("bursts-shared", 1) >= 2

        # ── 5. An image with no cells in the populations ──────────────────────────────────────────
        # Pooled with a tracked one, in either order: its run is `skipped` with the reason and nothing is
        # written to it; the tracked image's is `done`, and its run record names that image alone.
        # `behaviour.hmm` returns its last step's result, so both steps have to name it.
        bursts = map(1:12) do i
            switching_walk(Xoshiro(i), (400.0 + 20i, 500.0), _H2_T; dt_min = dt_min,
                           switch_at = [6, 12, 22, 28], first = :slow)
        end
        some, none = image("pool-tracked"), image("pool-untracked")
        for i in (some, none); harness_import_and_measure!(i, bursts, "pts"); end
        props, bare = img_label_props_path(some, "pts"), img_label_props_path(none, "pts")
        label_props(bare) |> drop_obs(["track_id"]) |> save!
        rm(img_track_props_path(none, "pts"))
        before = read(bare)
        partof_hmm()   = Cecelia.hmm_fit_entry(props, "default")["partOf"]
        partof_motif() = Cecelia.read_props_sidecar(Cecelia._motiffeatures_path(props))["pts"]["partOf"]
        motif_params = Dict("pops" => ["pts/_tracked"], "windowMin" => 5 * dt_min, "topK" => 50)
        for imgs in ([none, some], [some, none]), (fun, params, part_of) in (
                ("behaviour.hmm_states", harness_hmm_params("pts"), partof_hmm),
                ("behaviour.hmm_transitions", Dict("pops" => ["pts/_tracked"], "hmmStates" => [state_col]), nothing),
                ("behaviour.hmm", harness_hmm_params("pts"), partof_hmm),
                ("behaviour.motif_discovery", motif_params, partof_motif))
            harness_run(fun, imgs, params)
            ran, left = (last(read_run_log(i)) for i in (some, none))
            @test ran["fun"] == left["fun"] == fun
            @test ran["status"] == "done"
            @test (left["status"], get(left, "reason", "")) == ("skipped", "no cells in pts/_tracked")
            part_of === nothing || @test part_of() == [some.uid]
            @test read(bare) == before
        end
        # Tracked but never measured (motifs: measured, without states): its cells are in the pool with no
        # value to work on. The run empties its columns, so it is `done`, but it is not in the run record,
        # and the record of the run whose values went goes too.
        gap = image("pool-unmeasured")
        harness_import_and_measure!(gap, bursts, "pts")
        gap_props = img_label_props_path(gap, "pts")
        ids = harness_cells(gap, "pts").label
        n_set(col) = count(v -> !ismissing(v) && (v isa Number ? isfinite(v) : !isempty(v)), harness_cells(gap, "pts")[!, col])
        gap_motifs() = Cecelia.read_props_sidecar(Cecelia._motiffeatures_path(gap_props))
        for imgs in ([gap, some], [some, gap])
            Cecelia.put_props_sidecar_entry!(Cecelia._motiffeatures_path(gap_props), "pts", Dict("features" => ["x"]))
            harness_run("behaviour.motif_discovery", imgs, motif_params)
            @test partof_motif() == [some.uid]
            @test !haskey(gap_motifs(), "pts") && n_set("motif.instance_id") == 0
        end
        label_props(gap_props) |> drop_obs(["live.cell.speed", "live.cell.angle"]) |> save!
        for fun in ("behaviour.hmm_states", "behaviour.hmm"), imgs in ([gap, some], [some, gap])
            label_props(gap_props) |> add_obs(DataFrame("label" => ids, state_col => ones(length(ids)))) |> save!
            Cecelia.put_props_sidecar_entry!(Cecelia.hmm_fit_path(gap_props), "default", Dict("numStates" => 9))
            harness_run(fun, imgs, harness_hmm_params("pts"))
            @test partof_hmm() == [some.uid]
            @test Cecelia.hmm_fit_entry(gap_props, "default") === nothing && n_set(state_col) == 0
            @test last(read_run_log(gap))["status"] == "done"
        end
        @test n_set(trans_col) == 0
    finally
        harness_remove_plugin!()
    end
end
