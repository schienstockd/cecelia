# Track edits into the table (app/src/tasks/tracking/update_tracks.jl, and the tracks' half of *Update measures*). What
# the tracks should be comes from `tracking.correct_measures` with the same ops on a copy, or is worked out by hand.

# `_update_project`, its 12 cells tracked: 6 tracks of 2 cells, each going on 100 px over in the second frame's grid
# order, measured with settings that are not the defaults, with an HMM column, a track clustering, and their records.
function _tracked_project(dir; measured = true)
    c = _update_project(dir)
    t = c.table()
    first_, second = [sort(t.label[t.centroid_t .== k]) for k in (0, 1)]
    n = min(length(first_), length(second))
    of = Dict(l => Float64(i) for ls in (first_, second) for (i, l) in enumerate(ls[1:n]))
    id = [get(of, l, NaN) for l in t.label]
    label_props(c.h5) |> v -> add_obs(v, DataFrame(label = t.label, track_id = id, track_parent = id, track_root = id,
        track_generation = [isnan(i) ? NaN : 0.0 for i in id], cell_id = [isnan(i) ? NaN : Float64(k + 1) for (i, k) in zip(id, t.centroid_t)])) |> save!
    write_categorical_obs(c.h5, [Cecelia.CategoricalObsColumn(; name = "track_source", labels = Int.(t.label),
        values = [isnan(i) ? missing : i <= 2 ? "popA" : "popB" for i in id])]; on_log = _ -> nothing) || error("track_source")
    tracks = img_track_props_path(c.img, "A")
    if measured
        c.ok(c.run!("tracking.track_measures", Dict{String,Any}("valueName" => "A", "dims" => "2D")))
        label_props(c.h5) |> v -> add_obs(v, DataFrame("label" => t.label, "live.cell.hmm.state.m" => ones(nrow(t)))) |> save!
        Cecelia.put_props_sidecar_entry!(Cecelia.hmm_fit_path(c.h5), "m", Dict{String,Any}("K" => 1))
        write_categorical_obs(tracks, [Cecelia.CategoricalObsColumn(; name = "clusters.t", labels = collect(1:n),
            values = string.((1:n) .% 2))]; on_log = _ -> nothing) || error("clusters")
        Cecelia.put_props_sidecar_entry!(Cecelia._clustfeatures_path(tracks), Cecelia._clustfeatures_key("t", "clusters"), Dict{String,Any}("k" => 2))
    end
    stored() = load_track_frame(c.h5)
    # one action on the tracks as the log shows them
    function track!(kind; kw...)
        st = load_label_edits(c.img._dir, "A")
        e = track_edit(replay_track_edits(stored(), st.edits).frame, kind; kw...)
        append_label_edit!(c.img._dir, "A", st; kind, e.t, e.cell,
            track = TrackEdit(e.track.cells, e.track.ops, e.track.changes, track_stamp(stored())))
        e
    end
    per_track() = (lp = label_props(tracks); sort!(lp |> select_cols([col_names(lp); col_names(lp; data_type = :obs)]) |> as_df, :label))
    pixels() = Cecelia.label_store_checksum(c.mask)
    (; c..., n, first_, second, tracks, track!, per_track, pixels, stored,
       update_tracks! = (; kw...) -> c.run!("tracking.update_tracks", Dict{String,Any}("valueName" => "A", (string(k) => v for (k, v) in kw)...)))
end
_tu_track(df, id) = Set(Int.(df.label[isequal.(df.track_id, Float64(id))]))
_tu_same(a, b) = isequal(a[!, sort(names(a))], b[!, sort(names(b))])

@testset "update tracks — the same as Correct tracks + measures with the same ops" begin
    mktempdir() do dir
        c = _tracked_project(dir)
        mask, rev = c.pixels(), store_rev(c.mask)
        a, b = c.first_, c.second
        # 1 goes on with 2's cell; 2 gets 1's end; 3 is cut; 4 is removed: its first cell starts a track, its second joins 3
        link = c.track!("track_link"; track_id = 1, label = b[2])
        gb = track_link_give_back(c.stored(), link.frame, 1, b[2])
        c.track!("track_give_back"; track_id = gb.trackId, other = gb.other)
        c.track!("track_break"; label = b[3])
        c.track!("track_remove"; track_id = 4)
        c.track!("track_start"; label = a[4])
        c.track!("track_add"; track_id = 3, label = b[4])
        st = load_label_edits(c.img._dir, "A")
        ops = [op for e in st.edits for op in e.track.ops]
        @test length(ops) > length(st.edits) == 6

        ref = mktempdir()
        for f in (c.h5, c.tracks); cp(f, joinpath(ref, basename(f))); end
        restore() = for f in (c.h5, c.tracks); cp(joinpath(ref, basename(f)), f; force = true); end

        res, log = c.update_tracks!()
        @test res !== nothing || error(join(log, "\n"))
        got, got_tracks = c.table(), c.per_track()
        @test _tu_track(got, 1) == Set([a[1], b[2]]) && _tu_track(got, 2) == Set([a[2], b[1]]) && isempty(_tu_track(got, 4))
        @test _tu_track(got, 3) == Set([a[3], b[4]])
        started = only(got.track_id[got.label .== a[4]])
        @test started > c.n && _tu_track(got, started) == Set([a[4]])
        @test only(got.track_source[got.label .== b[2]]) == "popA"
        # the settings of the run before, found again: 2D, though the default is auto
        run = last(read_run_log(c.img))
        @test (run["fun"], run["params"]["dims"], run["status"]) == ("tracking.update_tracks", "2D", "done")
        # what was computed along the old tracks is gone, with its records
        @test !("live.cell.hmm.state.m" in names(got)) && "live.cell.speed" in names(got)
        @test !("clusters.t" in names(got_tracks))
        @test isempty(Cecelia.read_props_sidecar(Cecelia.hmm_fit_path(c.h5)))
        @test isempty(Cecelia.read_props_sidecar(Cecelia._clustfeatures_path(c.tracks)))
        # the mask is the one there was, and the log knows it by the line of this run
        @test (c.pixels(), store_rev(c.mask)) == (mask, rev)
        line = last(read_jsonl(label_edits_path(c.img._dir, "A")))
        @test (line["kind"], line["runId"], line["storeRev"], line["checksum"]) == ("applied", run["taskId"], rev, mask)
        st = load_label_edits(c.img._dir, "A")
        @test isempty(st.edits) && label_edits_match(st, c.mask)
        # one entry per edit, however many ops it took
        entries = load_corrections(c.img._dir, "A")["entries"]
        @test [e["op"] for e in entries] == ["track_link", "track_give_back", "track_break", "track_remove", "track_start", "track_add"]
        @test all(e -> e["runId"] == run["taskId"], entries) && reduce(vcat, [collect(e["ops"]) for e in entries]) |> length == length(ops)
        @test isempty(load_label_corrections(c.img._dir, "A")["entries"])
        @test read_qc(c.img, "tracking.update_tracks", "A")["metrics"]["nOps"] == 6
        @test read_qc(c.img, "tracking.track_measures", "A")["metrics"]["motionDims"] == 2
        # its record says what it measured with, so those measures are not computed a second time
        again = Cecelia._run_task(Cecelia.TrackMeasures(), c.img, Dict{String,Any}("valueName" => "A", "dims" => "2D",
                                  "forceRecompute" => false); on_log = _ -> nothing)
        @test get(again, "cached", false)
        @test !any(startswith("update_"), readdir(corrections_dir(c.img._dir)))
        # the per-track table is from this run: not reported as older than it
        @test isempty(read_qc(c.img, "tracking.staleness_report", "A")["findings"])

        restore()
        c.ok(c.run!("tracking.correct_measures", Dict{String,Any}("valueName" => "A", "trackOps" => ops, "dims" => "2D")))
        @test _tu_same(got, c.table()) && _tu_same(got_tracks, c.per_track())
        # its table is new too; without the measuring step the old one is out of date
        report() = read_qc(c.img, "tracking.staleness_report", "A")["findings"]
        @test isempty(report())
        restore()
        c.ok(c.run!("tracking.correct", Dict{String,Any}("valueName" => "A", "trackOps" => ops)))
        c.ok(c.run!("tracking.staleness_report", Dict{String,Any}("valueName" => "A")))
        @test length(report()) == 1

        # nothing waits: nothing is written, and the settings on record stay those of a run that measured
        restore()
        stamp = Cecelia.file_stamp(c.h5)
        @test c.ok(c.update_tracks!())["unchanged"] && Cecelia.file_stamp(c.h5) == stamp
    end
end

@testset "update measures — outlines and tracks at once" begin
    mktempdir() do dir
        c = _tracked_project(dir)
        a, b = c.first_, c.second
        before, halves = c.table(), c.per_track()
        # an outline alone, no track with other cells: what was found along the tracks stays
        grown = a[1]
        x, y = (only(before[before.label .== grown, k]) for k in ("centroid_x", "centroid_y"))
        px(l) = only(c.table().area[c.table().label .== l])
        was = px(grown)
        c.edit!("paint", grown, [LabelEditRun(round(Int, x - 4.5), round(Int, y + 5.5), 10, 0, grown)])
        _, log = c.update!()
        now, tr = c.table(), c.per_track()
        @test px(grown) > was || error(join(log, "\n"))
        @test isequal(now.track_id, before.track_id) && now[!, "live.cell.hmm.state.m"] == before[!, "live.cell.hmm.state.m"]
        @test tr[!, "clusters.t"] == halves[!, "clusters.t"] && !isempty(Cecelia.read_props_sidecar(Cecelia._clustfeatures_path(c.tracks)))
        speed(t, id) = only(t[t.label .== id, "live.track.speed"])
        @test speed(tr, 1) != speed(halves, 1) && speed(tr, 2) == speed(halves, 2)      # its centre moved
        @test last(read_run_log(c.img))["params"]["dims"] == "2D"
        @test isempty(load_corrections(c.img._dir, "A")["entries"])
        @test isempty(read_qc(c.img, "segment.staleness_report", "A")["findings"])

        # a cell deleted and a link, in one update
        c.edit!("delete", 0, [LabelEditRun(0, 0, 1, a[4], 0)])      # a pixel it doesn't have: the line names it gone
        # its real pixels
        step_label_edits!(c.img._dir, "A", load_label_edits(c.img._dir, "A"), :undo)
        x, y = (round(Int, only(before[before.label .== a[4], k]) - 4.5) for k in ("centroid_x", "centroid_y"))
        c.edit!("delete", 0, [LabelEditRun(x, y + k, 10, a[4], 0) for k in 0:9])
        c.track!("track_link"; track_id = 1, label = b[2])
        # the other task leaves this one alone
        res, log = c.update_tracks!()
        @test res === nothing && any(contains("Run Update measures"), log)
        c.ok(c.update!())
        got = c.table()
        @test !(a[4] in got.label) && _tu_track(got, 4) == Set([b[4]]) && _tu_track(got, 1) == Set([a[1], b[2]])
        @test !("live.cell.hmm.state.m" in names(got)) && !("clusters.t" in names(c.per_track()))
        run = last(read_run_log(c.img))
        entry = Cecelia._mr_with_journal_ops(c.img, run, run["taskId"])
        @test Cecelia._mr_correction_text("segment.update_measures", [entry]) ==
              "Segmentation errors were corrected by hand: 1 removal. Tracks were corrected by hand: 1 link."
        @test read_qc(c.img, "tracking.update_tracks", "A")["metrics"]["nOps"] == 1

        # tracks only: the other task again
        c.track!("track_break"; label = b[2])
        res, log = c.update!()
        @test res === nothing && any(contains("Run Update tracks"), log)
        c.ok(c.update_tracks!())
        run = last(read_run_log(c.img))
        @test Cecelia._mr_correction_text("tracking.update_tracks", [Cecelia._mr_with_journal_ops(c.img, run, run["taskId"])]) ==
              "Tracks were corrected by hand: 1 break."
        # every track removed: its table goes with it
        for id in track_ids_present(c.stored()); c.track!("track_remove"; track_id = id); end
        c.ok(c.update_tracks!())
        @test isempty(track_ids_present(c.stored())) && !isfile(c.tracks) && read_qc(c.img, "tracking.track_measures", "A") === nothing
    end
end

@testset "update tracks — what stops it, and leaves everything" begin
    mktempdir() do dir
        c = _tracked_project(dir; measured = false)
        stopped(r, says) = r[1] === nothing && any(contains(says), r[2]) && !load_label_edits(c.img._dir, "A").applied
        stamp = Cecelia.file_stamp(c.h5)
        c.track!("track_break"; label = c.second[1])
        # never measured: it asks, and takes the answer
        @test last_track_measure_settings(c.img, "A") === nothing
        @test stopped(c.update_tracks!(), "No record of how the tracks")
        # tracks replaced since
        frame = c.stored()
        put!(ids) = label_props(c.h5) |> v -> add_obs(v, DataFrame(label = frame.label, track_id = ids)) |> save!
        put!(reverse(frame.track_id))
        @test stopped(c.update_tracks!(; dims = "2D"), "tracks replaced since")
        put!(fill(NaN, nrow(frame)))
        @test stopped(c.update_tracks!(; dims = "2D"), "has no tracks now")
        put!(frame.track_id)
        c.ok(c.update_tracks!(; dims = "2D", windowMinutes = 0))
        @test Cecelia.file_stamp(c.h5) != stamp && last_track_measure_settings(c.img, "A")["dims"] == "2D"
    end
end

const _SHIFT_MASK_PY = """
import numpy as np
from cecelia.utils import script_utils, zarr_utils
for level in zarr_utils.open_zarr(script_utils.script_params()['mask'], mode='r+')[0]:
    level[1] = np.roll(level[1], 1, axis=-1)
"""

@testset "update tracks — a table of another mask, and the way out" begin
    mktempdir() do dir
        c = _tracked_project(dir)
        log_path = label_edits_path(c.img._dir, "A")
        # a mask with the same ids at the same timepoints, a pixel over, put there outside Cecelia before the edits
        script = joinpath(dir, "shift.py"); write(script, _SHIFT_MASK_PY)
        Cecelia.run_py(script, (; mask = c.mask), joinpath(dir, "shift_run"); on_log = _ -> nothing) || error("shift")
        rm(log_path)
        start_label_edits!(c.img._dir, "A", c.mask; max_id = maximum(c.ids))
        c.edit!("draw", maximum(c.ids) + 1, [LabelEditRun(37, y, 3, 0, maximum(c.ids) + 1) for y in 5:7])
        c.track!("track_break"; label = c.second[1])
        stamp = Cecelia.file_stamp(c.h5)
        for only_tracks in (false, true)
            if only_tracks
                for _ in 1:2; step_label_edits!(c.img._dir, "A", load_label_edits(c.img._dir, "A"), :undo); end
                c.track!("track_break"; label = c.second[1])
            end
            rm(Cecelia._other_mask_path(c.img, "A"); force = true)
            @test !table_of_other_mask(c.img, "A", c.mask)
            res, log = only_tracks ? c.update_tracks!() : c.update!()
            @test res === nothing && any(contains("changed after its cells were measured"), log) || error(join(log, "\n"))
            @test table_of_other_mask(c.img, "A", c.mask) && Cecelia.file_stamp(c.h5) == stamp
        end
        # an outline waits beside the track edit; measuring is refused until the track edit is taken off
        c.edit!("draw", maximum(c.ids) + 1, [LabelEditRun(37, y, 3, 0, maximum(c.ids) + 1) for y in 5:7])
        why() = waiting_edits_refusal(c.load(), "segment.measureLabels", Dict{String,Any}("outputValueName" => "A"))
        @test why() !== nothing
        st = load_label_edits(c.img._dir, "A")
        retire_track_edits!(c.img._dir, "A", st, [e.seq for e in st.edits if e.track !== nothing])
        @test why() === nothing
        c.measure!()
        @test pending_label_edits(c.img._dir, "A", c.mask) == 1 && !table_of_other_mask(c.img, "A", c.mask)
        c.ok(c.update!())
        @test maximum(c.table().label) == maximum(c.ids) + 1
    end
end

@testset "update tracks — the note that a table is of another mask follows a rename" begin
    mktempdir() do dir
        c = _update_project(dir)
        note(vn) = (img = c.load(); table_of_other_mask(img, vn, img_labels_path(img, vn)))
        Cecelia.note_other_mask!(c.load(), "A", c.mask)
        @test note("A")
        rename_value_name!(c.load(), "A", "B")
        @test note("B") && !isfile(Cecelia._other_mask_path(c.img, "A"))
        # one that no longer held is not brought back
        rm(Cecelia._other_mask_path(c.img, "B")); rename_value_name!(c.load(), "B", "C")
        @test !note("C")
    end
end

@testset "update tracks — how the run log is read" begin
    mktempdir() do dir
        img = CciaImage(; uid = "s", name = "s", dir = mkpath(joinpath(dir, "1", "s")))
        write(state_file(img), JSON3.write(Dict("uid" => "s", "name" => "s", "labels" => Dict("A" => ["A.zarr"]), "branch_labels" => Dict("br" => ["br.zarr"]),
                                                "label_props" => Dict("A" => "A.h5ad"), "filepath" => Dict("default" => "a.zarr"))))
        mkpath(joinpath(dir, "0", "s", "a.zarr")); mkpath(joinpath(img._dir, "labels", "A.zarr"))
        write_tiny_table(joinpath(img._dir, "labelProps", "A.h5ad"), [(1, 0, 1), (2, 1, 1)])
        img = Cecelia._load_image(img._dir)
        k = Ref(0)
        function ran(fn, p; status = "done")
            q = Dict{String,Any}(p); id = "r$(k[] += 1)"
            pv = run_provenance(fn, img, q)
            Cecelia.open_run_log!(img, fn, get(q, "valueName", ""), q; task_id = id, inputs = pv.inputs, replaces = pv.replaces)
            status == "running" || close_run_log!(img, id, status)
            id
        end
        settings = Dict{String,Any}("intensityValueName" => "default", "intensityMeasure" => "median", "gaussianFilter" => 1.0, "extendedMeasures" => false)
        seg = ran("segment.cellposeMeasure", merge(settings, Dict("valueName" => "default", "outputValueName" => "A")))
        ran("tracking.bayesian_track_measures", ["valueName" => "A", "dims" => "3D", "windowMinutes" => 4.0])
        ran("segment.branching", ["valueName" => "A", "outputValueName" => "br"])
        tick(r) = set_user_check!(img; by = "me", run_at = r["at"], task_id = r["taskId"])
        the_seg() = only(filter(r -> r["taskId"] == seg, checkable_runs(img).runs))
        @test tick(the_seg())
        views() = (the_seg()["state"], length(checkable_runs(img).runs), last_measure_settings(img, "A"),
                   table_measured_as_is(img, "A", settings), [(s["name"], s["run"]["fun"]) for s in stale_outputs_for(img).stale])
        was = views()
        @test was[1] == "checked" && was[4] == (; mask = true, values = true) && isempty(was[5])
        for status in ("failed", "done")
            ran("tracking.update_tracks", ["valueName" => "A", "dims" => "2D", "windowMinutes" => 0.0]; status)
            @test views() == was
            @test last_track_measure_settings(img, "A") == (status == "done" ? Dict("dims" => "2D", "windowMinutes" => 0.0) :
                                                                               Dict("dims" => "3D", "windowMinutes" => 4.0))
        end
        # a correction in the old panel counts too; an outline update that measured no track says nothing about them
        ran("tracking.correct_measures", ["valueName" => "A", "dims" => "auto", "windowMinutes" => 2.0])
        ran("segment.update_measures", merge(settings, Dict("valueName" => "A", "dims" => "", "windowMinutes" => 0.0)))
        @test last_track_measure_settings(img, "A") == Dict("dims" => "auto", "windowMinutes" => 2.0)
        ran("segment.update_measures", merge(settings, Dict("valueName" => "A", "dims" => "3D", "windowMinutes" => 0.0)))
        @test last_track_measure_settings(img, "A")["dims"] == "3D"
        # while it runs no edit is taken; the mask is not being written
        id = ran("tracking.update_tracks", ["valueName" => "A"]; status = "running")
        @test edits_being_written(img, "A") && !edits_being_written(img, "B") && !mask_task_running(img, "A")
        close_run_log!(img, id, "done")
        @test !edits_being_written(img, "A")
        # tracks made anew or corrected leave the mask, so the branches made from it stand, as after the hand edits above;
        # a new mask doesn't
        ran("segment.branching", ["valueName" => "A", "outputValueName" => "br"])
        ran("tracking.bayesian_track_measures", ["valueName" => "A"]); ran("tracking.correct_measures", ["valueName" => "A"])
        ran("tracking.track_measures", ["valueName" => "A"])
        @test isempty(stale_outputs_for(img).stale)
        fixed = ran("segment.correct", ["valueName" => "A"])
        br = only(filter(s -> s["name"] == "br", stale_outputs_for(img).stale))
        @test only(br["because"])["replacedBy"]["taskId"] == fixed
        # never replayed onto another image
        row(fn) = (; fn, params = Dict{String,Any}("valueName" => "A"), at = "2026", uid = "i", legacy = false, taskId = "t", group_keys = Dict())
        latest, held, _ = Cecelia._history_latest([row("tracking.update_tracks")], Cecelia._history_leaves)
        @test isempty(latest) && length(held) == 1
    end
end

@testset "update tracks — a swap cut short anywhere is finished later, once" begin
    # a real table pair, so that the records which go with it are cleared for real
    function case(dir)
        img = CciaImage(; uid = "tup", name = "t", dir = mkpath(joinpath(dir, "1", "tup")))
        write(state_file(img), JSON3.write(Dict("uid" => "tup", "name" => "t", "labels" => Dict("A" => ["A.zarr"]), "label_props" => Dict("A" => "A.h5ad"))))
        img = Cecelia._load_image(img._dir)
        store = _te_store(img._dir)
        table, tracks = joinpath(img._dir, "labelProps", "A.h5ad"), img_track_props_path(img, "A")
        cells(id) = [(10 + t, t, t < 2 ? 1 : id) for t in 0:3]
        write_tiny_table(table, cells(1)); write_tiny_table(tracks, [(1, 0, 1)])
        Cecelia.put_props_sidecar_entry!(Cecelia.hmm_fit_path(table), "m", Dict{String,Any}("K" => 1))
        Cecelia.put_props_sidecar_entry!(Cecelia._clustfeatures_path(tracks), Cecelia._clustfeatures_key("t", "clusters"), Dict{String,Any}("k" => 2))
        start_label_edits!(img._dir, "A", store; max_id = 99)
        _te_do!(img._dir, load_track_frame(table), "track_break"; label = 12)
        st = load_label_edits(img._dir, "A")
        work = joinpath(Cecelia.label_update_dir(img._dir, "A"), "labelProps")
        write_tiny_table(joinpath(work, "A.h5ad"), cells(2)); write_tiny_table(joinpath(work, basename(tracks)), [(1, 0, 1), (2, 0, 2)])
        manifest = Dict{String,Any}("mask" => "A.zarr", "masks" => String[], "checksum" => st.checksum, "table" => "A.h5ad",
            "log" => st.id, "upTo" => st.seq, "taskId" => "t1", "by" => "me", "journal" => [], "afParams" => nothing,
            "tracks" => basename(tracks), "tracksGone" => false, "trackJournal" => Cecelia.track_edit_journal(st.edits),
            "qc" => [(; fun = "tracking.update_tracks", findings = [], metrics = Dict("nOps" => 1))])
        now() = (length(track_ids_present(load_track_frame(table))), nrow(load_track_frame(tracks)), read(joinpath(store, "0", "0", "0"), String),
                 length(load_label_edits(img._dir, "A").edits), length(load_corrections(img._dir, "A")["entries"]))
        records() = isempty(Cecelia.read_props_sidecar(Cecelia.hmm_fit_path(table))) && isempty(Cecelia.read_props_sidecar(Cecelia._clustfeatures_path(tracks)))
        (; img, store, tracks, manifest, now, records,
           commit = (; kw...) -> Cecelia.commit_label_update!(img, "A"; manifest, own = "t1", unchanged = () -> true, kw...))
    end
    before, after = (1, 1, "pixels", 1, 0), (2, 2, "pixels", 0, 1)
    steps = String[]
    mktempdir() do dir
        c = case(dir)
        @test c.now() == before && !c.records()
        @test c.commit(; unchanged = () -> false) !== nothing && c.now() == before
        Cecelia.open_run_log!(c.img, "tracking.update_tracks", "A", Dict("valueName" => "A"); task_id = "t1")
        discard_dead_label_updates!(c.img)                       # its run is on: the folder stays
        @test c.commit(; on_step = s -> push!(steps, s)) === nothing
        @test c.now() == after && c.records()
        @test label_edits_match(load_label_edits(c.img._dir, "A"), c.store)
    end
    @test steps == ["decided", "table in", "tracks in", "track records", "edits marked", "track journal", "qc", "done"]
    for stop in eachindex(steps)
        mktempdir() do dir
            c, n = case(dir), Ref(0)
            @test_throws ErrorException c.commit(; on_step = _ -> (n[] += 1) == stop && error("killed"))
            finish_label_updates!(c.img)
            @test c.now() == after && c.records()
            @test read_qc(c.img, "tracking.update_tracks", "A")["metrics"]["nOps"] == 1
            @test finish_label_updates!(c.img) == 0
            @test !any(startswith("update_"), readdir(corrections_dir(c.img._dir)))
        end
    end
    # no track left: the per-track table goes, wherever it was cut short
    for stop in 1:6
        mktempdir() do dir
            c, n = case(dir), Ref(0)
            c.manifest["tracksGone"] = true
            rm(joinpath(Cecelia.label_update_dir(c.img._dir, "A"), "labelProps", basename(c.tracks)))
            @test_throws ErrorException c.commit(; on_step = _ -> (n[] += 1) == stop && error("killed"))
            finish_label_updates!(c.img)
            @test !isfile(c.tracks) && c.records() && isempty(load_label_edits(c.img._dir, "A").edits)
        end
    end
end

@testset "track update: a motif record stays while there is no table to say it is old" begin
    dir = mktempdir(); props = joinpath(dir, "A.h5ad")
    Cecelia._write_motif_features!(props, "class", ["live.cell.speed"], String[])
    record = Cecelia._motiffeatures_path(props)
    @test isfile(record)
    Cecelia.prune_stale_motif_features!(props)
    @test isfile(record)
    write_tiny_table(props, [(1, 0, 1), (2, 1, 1)])
    Cecelia.prune_stale_motif_features!(props)
    @test !isfile(record)
end
