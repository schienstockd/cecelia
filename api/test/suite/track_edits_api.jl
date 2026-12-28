# The track half of the Edit routes (api/src/track_edits_api.jl) on a stored mask and its cell table. A cell's label is
# 10 × track + frame, and it is a 4 × 4 square, so where each cell is and which it goes on with can be read off.

@testset "API: /api/labels/edits — link, break, draw into a track" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp = mktempdir(); dirs["projects"] = tmp
    try
        pu, iu = "TREDIT", "imgAAA"
        root = joinpath(tmp, pu, "1", iu); mkpath(root)
        nx, ny, nt = 60, 40, 6
        # tracks 1–3 side by side; 1 misses frame 3; 4 starts at frame 2; 95 has no track
        cells = [[(10id + t, t, id) for id in 1:3 for t in 0:5 if (id, t) != (1, 3)]; [(40 + t, t, 4) for t in 2:5]; (95, 5, 0)]
        corner(l) = l == 95 ? (50, 30) : (2 + 12 * (l ÷ 10 - 1), 4)             # 0-based
        function write_mask(vn, cells)
            p = joinpath(root, "labels", "$vn.zarr"); rm(p; force = true, recursive = true); mkpath(p)
            vol = zeros(UInt32, nx, ny, 1, nt)
            for (l, t, _) in cells
                x, y = corner(l); vol[x+1:x+4, y+1:y+4, 1, t+1] .= l
            end
            g = zgroup(Zarr.DirectoryStore(p); attrs = Dict("multiscales" => [Dict(
                "axes" => [Dict("name" => a) for a in ("t", "z", "y", "x")], "datasets" => [Dict("path" => "0")])]))
            a = zcreate(UInt32, g, "0", size(vol)...; chunks = (32, 32, 1, 1)); a[:, :, :, :] = vol
        end
        table(vn) = joinpath(root, "labelProps", "$vn.h5ad")
        write_mask("A", cells); write_tiny_table(table("A"), cells)
        write_mask("N", cells); write_tiny_table(table("N"), cells; tracked = false)
        write_json_atomic(joinpath(root, "ccid.json"), Dict("uid" => iu, "class" => "CciaImage", "name" => "movie",
            "labels" => Dict("A" => ["A.zarr"], "N" => ["N.zarr"], "U" => ["A.zarr"]),
            "label_props" => Dict("A" => "A.h5ad", "N" => "N.h5ad")))
        img() = Cecelia.init_object(pu, iu)
        seq = Ref(0)
        q(vn = "A") = "projectUid=$pu&imageUid=$iu&valueName=$vn"
        post(f, vn, kw) = (r = _post(f, Dict{String,Any}("projectUid" => pu, "imageUid" => iu, "valueName" => vn,
                                                         (string(k) => v for (k, v) in pairs(kw))...)); (r[1], JSON3.read(r[2])))
        function act(action; vn = "A", kw...)
            st, r = post(api_label_edits_post, vn, (; action, seq = seq[], trackStamp = state(vn).tracks.stamp, kw...))
            st == 200 && vn == "A" && (seq[] = r.seq)
            st, r
        end
        state(vn = "A") = JSON3.read(api_label_edits_get(HTTP.Request("GET", "/api/labels/edits?" * q(vn)))[2])
        preview(id, label) = post(api_label_edits_link_preview, "A", (; trackId = id, label, trackStamp = state().tracks.stamp))
        net() = JSON3.read(api_label_edits_tracks(HTTP.Request("GET", "/api/labels/edits/tracks?" * q()))[2])
        # which cells each track holds, as the viewer puts it together: the table, then what the answer says
        function tracks()
            r = net()
            @test r.seq == state().seq
            at = Dict(l => id for (l, _, id) in cells)
            for c in r.changes; @test at[c.label] == c.before; at[c.label] = c.after; end
            for c in r.cells; at[c.label] = c.track; end
            Dict(id => sort!([l for (l, i) in at if i == id]) for id in unique(values(at)) if id != 0)
        end
        t1, t2, t3, t4 = [10, 11, 12, 14, 15], collect(20:25), collect(30:35), collect(42:45)
        as_stored = Dict(1 => t1, 2 => t2, 3 => t3, 4 => t4)
        n_lines() = (p = label_edits_path(root, "A"); isfile(p) ? countlines(p) : 0)
        box(x0, y0, x1, y1) = [[x0, y0], [x1, y0], [x1, y1], [x0, y1]]

        # looking changes nothing and starts no log
        s = state()
        @test (s.tracks.pending, s.tracks.stale, s.tracks.blocked) == (0, 0, nothing)
        @test (s.updateWith, s.trackMeasured, s.tracks.toMeasure, s.tracks.otherMask) == (nothing, nothing, false, false)
        @test (net().changes, net().cells) == ([], []) && tracks() == as_stored
        @test preview(1, 23)[1] == 200 && n_lines() == 0

        # 1 goes on with 2 from frame 4; the two then trade
        st, r = act("track_link"; trackId = 1, label = 24)
        @test (st, r.outcome, r.cell, r.undo, r.pending, r.tracks.pending) == (200, "track_link", 24, "track_link", 1, 1)
        @test (r.mothers.joined, r.mothers.cut) == (0, 0)
        ends = r.giveBack.trackId
        @test r.giveBack.other == 2 && !(ends in 1:4)
        @test tracks() == Dict(1 => [10, 11, 12, 24, 25], 2 => 20:23, 3 => t3, 4 => t4, ends => [14, 15])
        st, r = act("track_give_back"; trackId = ends, other = 2)
        @test (st, r.outcome, r.pending) == (200, "track_give_back", 2) && !haskey(r, :giveBack)
        @test tracks() == Dict(1 => [10, 11, 12, 24, 25], 2 => [14, 15, 20, 21, 22, 23], 3 => t3, 4 => t4)
        act("undo")                                                              # its own step
        @test tracks()[ends] == [14, 15]
        act("undo"); @test tracks() == as_stored
        # no end was cut off, so there is nothing to give back
        act("track_break"; label = 14)
        @test tracks()[1] == [10, 11, 12]
        st, r = act("track_link"; trackId = 1, label = 34)
        @test r.giveBack === nothing && tracks()[1] == [10, 11, 12, 34, 35]
        act("undo"); act("undo")

        st, r = act("track_points_remove"; labels = [21, 95, 33])
        @test (st, r.outcome) == (200, "track_points_remove") && tracks()[2] == setdiff(t2, 21) && tracks()[3] == setdiff(t3, 33)
        act("undo")
        act("track_remove"; trackId = 4)
        @test tracks() == delete!(copy(as_stored), 4) && state().undo == "track_remove"
        act("undo")

        # a cell in no track: one of its own, or into a track, also before its first cell. 4 starts at frame 2
        st, r = act("track_start"; label = 95)
        @test (st, r.outcome, r.cell, r.undo, r.tracks.pending) == (200, "track_start", 95, "track_start", 1)
        @test only(l for (id, l) in tracks() if !(id in 1:4)) == [95]
        act("undo")
        act("track_points_remove"; labels = [21])
        st, r = act("track_add"; trackId = 4, label = 21)
        @test (st, r.outcome, r.cell, r.undo) == (200, "track_add", 21, "track_add") && !haskey(r, :giveBack)
        @test tracks() == Dict(1 => t1, 2 => setdiff(t2, 21), 3 => t3, 4 => [21; t4])
        act("undo"); act("undo"); @test tracks() == as_stored && state().undo === nothing

        # drawn where 1 has no cell, with 1 selected: it joins, in one step, and it can be linked to at once
        st, r = act("draw"; t = 3, z = 0, points = box(2, 20, 6, 23), trackId = 1)
        drawn = r.cell
        @test (st, r.outcome, r.joined, r.pending, r.tracks.pending) == (200, "new", true, 1, 1)
        @test tracks()[1] == sort([t1; drawn])
        c = only(net().cells)            # x 2…5, y 20…22
        @test (c.label, c.t, c.track, c.x, c.y, c.z) == (drawn, 3, 1, 3.5, 21, 0)
        act("track_link"; trackId = 2, label = drawn)
        @test tracks()[2] == sort([20, 21, 22, drawn, 14, 15])
        act("undo"); act("undo")
        @test tracks() == as_stored && isempty(net().cells)
        # 2 has a cell there: drawn all the same, without a track, and the answer says so
        st, r = act("draw"; t = 3, z = 0, points = box(2, 20, 6, 23), trackId = 2)
        @test (st, r.joined, r.tracks.pending) == (200, false, 0) && only(net().cells).track == 0
        @test act("draw"; t = 3, z = 0, points = box(20, 20, 24, 23))[2] |> r -> !haskey(r, :joined)    # not asked for
        st, r = act("draw"; t = 0, z = 0, points = box(2, 20, 6, 23), trackId = 77)
        @test (st, r.joined) == (200, false)
        act("undo"); act("undo"); act("undo")

        # a cell drawn over, erased or merged away leaves its track
        act("draw"; t = 1, z = 0, points = box(14, 4, 18, 8), keepNeighbours = false, trackId = 2)
        r = net()
        @test only(c for c in r.changes if c.label == 21).after == 0 && only(r.cells).track == 2       # 21 made room for it
        act("erase"; t = 2, z = 0, size = 3, points = [[28, 6]])                  # part of 32
        @test tracks()[3] == t3
        act("erase"; t = 2, z = 0, size = 12, points = [[28, 6]])
        @test tracks()[3] == setdiff(t3, 32)
        act("merge"; t = 4, ids = [34, 44], into = 34)
        @test tracks()[4] == [42, 43, 45] && 34 in tracks()[3]
        for _ in 1:4; act("undo"); end
        @test tracks() == as_stored

        # the preview: the mothers a link takes, without saving it. Here 4 is a daughter of 1
        write_kin() = label_props(table("A")) |> add_obs(Cecelia.DataFrames.DataFrame("label" => first.(cells),
            "track_parent" => [id == 0 ? NaN : id == 4 ? 1.0 : Float64(id) for (_, _, id) in cells])) |> save!
        write_kin()
        lines = n_lines()
        st, r = preview(2, 42)
        @test (st, r.seq, r.mothers.joined, r.mothers.cut) == (200, seq[], 1, 0) && n_lines() == lines
        @test isempty(r.daughters)
        r = preview(1, 45)[2]                       # 1 goes on at 5, after its daughter 4 was born
        @test collect(r.daughters) == [4]
        # a cell drawn or added at a frame, with 1 (0 to 5) the mother of 4 (from 2)
        family(id, t) = (r = post(api_label_edits_link_preview, "A", (; trackId = id, t, trackStamp = state().tracks.stamp));
                         (r[1], r[2].seq, collect(r[2].daughters), r[2].mother))
        @test family(1, 3) == (200, seq[], [4], 0) && family(1, 1) == (200, seq[], [], 0)
        @test family(4, 1) == (200, seq[], [], 1) && n_lines() == lines
        @test post(api_label_edits_link_preview, "A", (; trackId = 1, t = 3, trackStamp = "others"))[1] == 409
        st, r = act("track_link"; trackId = 4, label = 34)
        @test (r.mothers.joined, r.mothers.cut) == (0, 1)
        act("undo")
        st, r = preview(1, 14)
        @test st == 422 && occursin("already in track 1", r.error)

        # refusals say why and save nothing
        saved = read(label_edits_path(root, "A"))
        for (action, kw, why) in (("track_link", (; trackId = 1, label = 777), "not in the cell table"), ("track_link", (; trackId = 4, label = 21), "no cell before"),
                                  ("track_link", (;), "not in the cell table"), ("track_break", (; label = 20), "starts at this cell"),
                                  ("track_break", (; label = 95), "no track"), ("track_points_remove", (; labels = [95]), "has a track"),
                                  ("track_points_remove", (;), "has a track"), ("track_remove", (; trackId = 9), "no cells"),
                                  ("track_give_back", (; trackId = 1, other = 2), "both have a cell"), ("track_start", (; label = 20), "already in track 2"),
                                  ("track_add", (; trackId = 2, label = 95), "already has a cell in this frame"), ("track_add", (; trackId = 9, label = 95), "no cells"),
                                  ("track_add", (; trackId = 1, label = 20), "already in track 2"), ("track_retire", (;), "No track edit"))
            st, r = act(action; kw...)
            @test st == 422 && occursin(why, r.error)
        end
        @test read(label_edits_path(root, "A")) == saved
        # a second window that has not seen the last edit
        act("track_break"; label = 22)
        st, r = post(api_label_edits_post, "A", (; action = "track_break", label = 33, seq = seq[] - 1))
        @test (st, r.state.seq, r.state.tracks.pending) == (409, seq[], 1)
        # every window is told
        heard = Channel{String}(10)
        lock(() -> (_ws_clients["track-edit-test"] = heard), _ws_clients_lock)
        try
            act("track_break"; label = 33)
            m = JSON3.read(take!(heard))
            @test (m.type, m.seq, m.tracks.pending) == ("labels:edited", seq[], 2)
        finally
            lock(() -> delete!(_ws_clients, "track-edit-test"), _ws_clients_lock)
        end

        # a run that replaces the tracks is on: outlines may be drawn, tracks not touched
        for (fn, p) in (("tracking.bayesian_tracking", Dict{String,Any}("valueName" => "A")), ("segment.measureLabels", Dict{String,Any}("outputValueName" => "A")))
            act("undo")
            Cecelia.open_run_log!(img(), fn, get(p, "valueName", ""), p; task_id = fn)
            for (action, kw) in (("track_break", (; label = 33)), ("redo", (;)))
                st, r = act(action; kw...)
                @test st == 422 && occursin("Wait for it", r.error)
            end
            @test preview(1, 24)[1] == 422 && occursin("Wait for it", state().tracks.blocked)
            st, r = act("draw"; t = 3, z = 0, points = box(2, 20, 6, 23), trackId = 1)
            @test (st, r.joined) == (200, false)
            act("undo")
            Cecelia.close_run_log!(img(), fn, "failed")
            @test state().tracks.blocked === nothing && act("track_break"; label = 33)[1] == 200
        end
        # one that started while an edit was being saved: the edit is taken back
        zpA = joinpath(root, "labels", "A.zarr")
        was = tracks()
        act("track_remove"; trackId = 1)
        @test _last_edit_is_track(zpA, "A") && _take_back!(root, zpA, "A", "track_remove")
        seq[] = state().seq
        @test tracks() == was

        # which task writes what waits, and how the tracks were measured last
        @test (state().updateWith, state().tracks.toMeasure) == ("tracking.update_tracks", true)
        act("draw"; t = 3, z = 0, points = box(2, 20, 6, 23))
        @test state().updateWith == "segment.update_measures"
        act("undo")
        Cecelia.append_run_log!(img(), "tracking.bayesian_track_measures", "A", "done", Dict{String,Any}("valueName" => "A", "dims" => "2D", "windowMinutes" => 5.0))
        @test (state().trackMeasured.dims, state().trackMeasured.windowMinutes) == ("2D", 5.0)
        # while it writes them no edit is taken, outlines included
        Cecelia.open_run_log!(img(), "tracking.update_tracks", "A", Dict{String,Any}("valueName" => "A"); task_id = "upd")
        for (action, kw) in (("track_break", (; label = 35)), ("draw", (; t = 3, z = 0, points = box(2, 20, 6, 23))), ("undo", (;)))
            st, r = act(action; kw...)
            @test st == 422 && occursin("Wait for it", r.error)
        end
        @test state().updating && !state("N").updating
        Cecelia.close_run_log!(img(), "upd", "failed")
        @test !state().updating

        # tracked again meanwhile: the edits are not laid on the new tracks, and can be taken off
        act("draw"; t = 3, z = 0, points = box(2, 20, 6, 23), trackId = 1)
        cells = [(l, t, id == 0 ? 0 : 5 - id) for (l, t, id) in cells]
        write_tiny_table(table("A"), cells)
        s = state()
        @test (s.pending, s.tracks.pending, s.tracks.stale, s.tracks.blocked) == (3, 0, 3, nothing)
        renamed = Dict(4 => t1, 3 => t2, 2 => t3, 1 => t4)
        @test tracks() == renamed && only(net().cells).track == 0
        act("track_break"; label = 22)                                           # goes on beside them
        @test (state().tracks.pending, state().tracks.stale) == (1, 3) && tracks()[3] == [20, 21]
        st, r = act("track_retire")
        @test (st, r.outcome, r.pending, r.tracks.pending, r.tracks.stale, r.redo) == (200, "track_retire", 2, 1, 0, nothing)
        @test tracks()[3] == [20, 21] && length(net().cells) == 1                # the outline stays
        act("undo"); act("undo"); @test state().pending == 0 && tracks() == renamed
        @test act("redo")[2].tracks.pending == 0                                 # the drawn cell, no longer in a track
        act("undo")

        # no tracks, not measured, and a table of another mask
        @test occursin("no tracks yet", state("N").tracks.blocked) && occursin("measured", state("U").tracks.blocked)
        n = JSON3.read(api_label_edits_tracks(HTTP.Request("GET", "/api/labels/edits/tracks?" * q("N")))[2])
        @test (n.seq, n.changes, n.cells) == (0, [], [])
        moved = [(l, t == 5 ? 4 : t, id) for (l, t, id) in cells if t != 4]       # another movie: its ids lie in other frames
        write_tiny_table(table("A"), moved)
        st, r = act("track_break"; label = 22)
        @test st == 422 && occursin("changed after its cells were measured", r.error)
        @test occursin("changed after", state().tracks.blocked)
        @test act("draw"; t = 0, z = 0, points = box(2, 20, 6, 23), trackId = 1)[2].joined == false
        act("undo")
        # the run log knows the mask as it was measured: it is believed, and the mask not read
        Cecelia.append_run_log!(img(), "segment.measureLabels", "", "done", Dict{String,Any}("outputValueName" => "A",
            "intensityValueName" => "default", "intensityMeasure" => "mean", "gaussianFilter" => 0.0, "extendedMeasures" => false))
        @test state().tracks.blocked === nothing
        # an update found the table to be of another mask: every track edit can be taken off, the outlines stay
        act("draw"; t = 3, z = 0, points = box(2, 20, 6, 23), trackId = 1)
        act("track_break"; label = 22)
        waiting = state()
        Cecelia.note_other_mask!(img(), "A", zpA)
        s = state()
        @test (waiting.tracks.otherMask, s.tracks.otherMask, s.tracks.pending) == (false, true, waiting.tracks.pending) && s.tracks.pending > 0
        @test occursin("changed after its cells were measured", s.tracks.blocked) && act("track_break"; label = 33)[1] == 422
        measuring() = waiting_edits_refusal(img(), "segment.measureLabels", Dict{String,Any}("outputValueName" => "A"))
        @test measuring() !== nothing
        st, r = act("track_retire")
        @test (st, r.tracks.pending, r.tracks.stale, r.tracks.otherMask, r.pending, r.updateWith) == (200, 0, 0, false, 1, "segment.update_measures")
        @test measuring() === nothing && length(net().cells) == 1
        act("undo")
        write_tiny_table(table("A"), [cells; (97, 5, 0)]); write_tiny_table(table("A"), moved)      # a table written anew is another
        @test state().tracks.blocked === nothing
        # deleting a track set takes turns with the edits
        del() = JSON3.read(_post(api_images_analysis_runs_delete, Dict{String,Any}("projectUid" => pu, "imageUids" => [iu],
            "runs" => [Dict("kind" => "tracks", "key" => "none", "valueName" => "A")]))[2])
        del()                                                                    # compiled, so the next one is quick
        waiting = lock(_LABEL_EDIT_ACTION_LOCK) do
            t = @async del()
            sleep(0.3); @test !istaskdone(t)
            t
        end
        @test fetch(waiting).deleted == 0
        # segmented again: whatever waits belongs to a mask that is gone
        write_tiny_table(table("A"), cells); act("track_break"; label = 22)
        sleep(0.05); write_mask("A", cells[1:end-1])
        s = state()
        @test (s.foreign, s.pending, s.tracks.pending) == (1, 0, 0) && isempty(net().changes)
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end
