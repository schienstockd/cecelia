# The Edit routes (api/src/label_edits_api.jl) on a real two-level mask store: an edit is saved, every
# read of the mask shows it, and a mask that was replaced gets none of it.

@testset "API: /api/labels/edits — draw, merge, delete, undo on a stored mask" begin
    conf = cecelia_conf(); dirs = get!(conf, "dirs", Dict{String,Any}())
    had = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp = mktempdir(); dirs["projects"] = tmp
    try
        pu, iu = "LBEDIT", "imgAAA"
        root = joinpath(tmp, pu, "1", iu); mkpath(root)
        nx, ny, nz, nt = 40, 30, 5, 2
        # t 0: cell 1 on planes 0–1, cell 2 beside it on plane 0. t 1: cell 3
        base = zeros(UInt32, nx, ny, nz, nt)
        base[5:10, 5:10, 1:2, 1] .= 1
        base[11:16, 5:10, 1, 1] .= 2
        base[20:25, 20:25, 3, 2] .= 3
        function write_mask(vn, vol)
            p = joinpath(root, "labels", "$vn.zarr"); rm(p; force = true, recursive = true); mkpath(p)
            axes = [Dict("name" => a) for a in ("t", "z", "y", "x")]
            g = zgroup(Zarr.DirectoryStore(p); attrs = Dict("multiscales" => [Dict("axes" => axes,
                "datasets" => [Dict("path" => "0"), Dict("path" => "1")])]))
            for (l, v) in enumerate((vol, vol[1:2:end, 1:2:end, :, :]))
                a = zcreate(UInt32, g, string(l - 1), size(v)...; chunks = (16, 16, 1, 1))
                a[:, :, :, :] = v
            end
        end
        write_mask("A", base)
        write_json_atomic(joinpath(root, "ccid.json"), Dict(
            "uid" => iu, "class" => "CciaImage", "name" => "still",
            "labels" => Dict("A" => ["A.zarr"], "B" => ["A.zarr"], "H" => ["A.zarr", "A_halo.zarr"]),
            "label_props" => Dict("A" => "A.h5ad", "H" => "H.h5ad")))
        nuc = zero(base); nuc[1, 1, 1, 2] = 500           # an imported nucleus, under an id of its own
        write_mask("A_halo", nuc)

        seq = Ref(0)
        function act(action; vn = "A", kw...)
            st, b = _post(api_label_edits_post, Dict{String,Any}("projectUid" => pu, "imageUid" => iu,
                "valueName" => vn, "action" => action, "seq" => seq[], (string(k) => v for (k, v) in kw)...))
            r = JSON3.read(b); st == 200 && (seq[] = r.seq)
            st, r
        end
        # the whole mask as the viewer reads it, at one level
        function shown(level = 0)
            zp = joinpath(root, "labels", "A.zarr")
            cat([(v = read_slab(zp, t, 0; z = 0:nz-1, level)[1];
                  overlay_label_edits(v, zp, "A", level, t; z = 0:nz-1)) for t in 0:nt-1]...; dims = 4)
        end
        # where a cell is, by id or by the pixel under the pointer → id and its pixels, plane by plane
        function where_is(q)
            st, b = api_label_edits_cell(HTTP.Request("GET",
                "/api/labels/edits/cell?projectUid=$pu&imageUid=$iu&valueName=A&$q"))
            st == 200 || return st
            r = JSON3.read(b)
            r.cell, [p.z => Set((x, r[2]) for r in p.runs for x in r[1]:r[1]+r[3]-1) for p in r.planes]
        end
        pixels(vol, id, t) = [z => Set((i[1] - 1, i[2] - 1) for i in findall(==(id), vol[:, :, z+1, t+1]))
                              for z in 0:nz-1 if id in vol[:, :, z+1, t+1]]
        box(x0, y0, x1, y1) = [[x0, y0], [x1, y0], [x1, y1], [x0, y1]]     # pixels x0 … x1 - 1
        want = copy(base)
        @test shown() == base
        @test where_is("t=0&id=1") == (1, pixels(base, 1, 0))
        @test where_is("t=0&z=0&x=12&y=6") == (2, pixels(base, 2, 0))
        @test where_is("t=0&z=0&x=0&y=0") == (0, [])
        @test where_is("t=0&z=0&x=$nx&y=0") == 422
        @test !isfile(label_edits_path(root, "A"))            # looking starts no log

        # entering Edit starts the log and changes nothing
        st, r = act("open"; t = 0, z = 0)
        @test (st, r.outcome, r.pending) == (200, "open", 0)
        @test r.seq > 1_700_000_000      # counted from the clock, so a deleted mask's numbers never come back
        @test shown() == base
        n_lines = countlines(label_edits_path(root, "A"))
        act("open"; t = 0, z = 0)
        @test countlines(label_edits_path(root, "A")) == n_lines

        # redraw cell 1 on plane 0, over part of its neighbour: the neighbour stays whole
        st, r = act("draw"; t = 0, z = 0, selected = 1, points = box(6, 4, 14, 10))
        @test (st, r.outcome, r.cell, r.pending, r.undo) == (200, "replaced", 1, 1, "draw")
        want[5:10, 5:10, 1, 1] .= 0; want[7:10, 5:10, 1, 1] .= 1
        @test shown() == want
        # trace it on plane 2, where it was missing: the same cell
        st, r = act("draw"; t = 0, z = 2, selected = 1, points = box(4, 4, 10, 10))
        @test (r.outcome, r.cell) == ("added", 1)
        want[5:10, 5:10, 3, 1] .= 1
        # nothing selected: a new cell, above every id of every timepoint
        st, r = act("draw"; t = 0, z = 1, points = box(30, 20, 33, 22))
        @test (r.outcome, r.cell) == ("new", 4)
        want[31:33, 21:22, 2, 1] .= 4
        # merge and delete reach every plane of the timepoint, no other
        st, r = act("merge"; t = 0, ids = [2, 1], into = 2)
        @test (st, r.cell) == (200, 2)
        want[:, :, :, 1] = replace(want[:, :, :, 1], UInt32(1) => UInt32(2))
        st, r = act("delete"; t = 0, ids = [4])
        want[:, :, :, 1] = replace(want[:, :, :, 1], UInt32(4) => UInt32(0))
        @test shown() == want
        @test where_is("t=0&id=2") == (2, pixels(want, 2, 0))     # the merged cell, on all its planes
        @test where_is("t=0&id=1") == (1, [])
        @test shown(1) == want[1:2:end, 1:2:end, :, :]            # the zoomed-out view agrees

        # what is clicked is what is shown: (7, 5) belonged to cell 1 before the merge
        st, b = _post(api_viewer_pick_cell, Dict("projectUid" => pu, "imageUid" => iu, "valueName" => "A",
                                                 "t" => 0, "z" => 0, "x" => 7, "y" => 5))
        @test (st, JSON3.read(b).label) == (200, 2)
        st, b = _post(api_viewer_pick_rect, Dict("projectUid" => pu, "imageUid" => iu, "valueName" => "A",
            "t" => 0, "z" => 1, "x1" => 0, "y1" => 0, "x2" => nx - 1, "y2" => ny - 1))
        @test JSON3.read(b).nLabels == 1
        @test Cecelia.load_label_edits(root, "A").edits[1].t == 0
        # the store itself was never written
        @test read_slab(joinpath(root, "labels", "A.zarr"), 0, 0)[1] == base[:, :, :, 1]

        # every window is told, with the position the mask's URL needs
        heard = Channel{String}(10)
        lock(() -> (_ws_clients["edit-test"] = heard), _ws_clients_lock)
        try
            act("undo"); act("redo")
            msgs = [JSON3.read(take!(heard)) for _ in 1:Base.n_avail(heard)]
            @test [(m.type, m.valueName, m.seq) for m in msgs if m.type == "labels:edited"] ==
                  [("labels:edited", "A", seq[] - 1), ("labels:edited", "A", seq[])]
        finally
            lock(() -> delete!(_ws_clients, "edit-test"), _ws_clients_lock)
        end

        # a second window that has not seen the last edit is refused, and told where things are
        st, b = _post(api_label_edits_post, Dict("projectUid" => pu, "imageUid" => iu, "valueName" => "A",
                                                 "action" => "undo", "seq" => seq[] - 1))
        @test (st, JSON3.read(b).state.seq) == (409, seq[])
        # refusals change nothing
        for (action, kw) in (("draw", (; t = 0, z = 0, points = [[1, 1], [2, 2]])), ("draw", (; t = 9, z = 0, points = box(1, 1, 3, 3))),
                             ("draw", (; t = 0, z = 0, points = "x")), ("merge", (; t = 0, ids = [2], into = 2)),
                             ("delete", (; t = 1, ids = [2])), ("redo", (;)), ("smudge", (;)))
            @test act(action; kw...)[1] == 422
        end
        @test shown() == want

        # a segmentation task is on this mask: an edit now would belong to the mask it is replacing
        Cecelia.open_run_log!(Cecelia.init_object(pu, iu), "segment.correct", "A"; task_id = "run1")
        st, r = act("undo")
        @test st == 422 && occursin("Wait for it", r.error)
        Cecelia.close_run_log!(Cecelia.init_object(pu, iu), "run1", "done")
        # a task that started while an edit was being saved: the edit is taken back, an undo stays
        zpA = joinpath(root, "labels", "A.zarr"); at_seq(a) = (seq[] = label_edits_for(zpA, "A")[1].seq; a)
        @test act("delete"; t = 0, ids = [2])[1] == 200 && shown() != want
        @test at_seq(_take_back!(root, zpA, "A", "delete")) && shown() == want
        @test act("undo")[1] == 200 && !_take_back!(root, zpA, "A", "undo")
        @test act("redo")[1] == 200 && shown() == want
        # …and coordinates from another image version are refused
        @test act("undo"; imageNX = nx + 8, imageNY = ny)[1] == 422

        # undo all: the stored mask again; redo all: the edited one
        for _ in 1:5; @test act("undo")[1] == 200; end
        @test shown() == base && act("undo")[1] == 422
        for _ in 1:5; @test act("redo")[1] == 200; end
        @test shown() == want

        # Paint, Erase and Split on the mask as edited so far; undone again below
        had_edits, edited = length(Cecelia.load_label_edits(root, "A").edits), copy(want)
        # cell 2 is x 6–15, y 4–9 on plane 0: a brush 2 across paints it a loose piece at y 11–12
        st, r = act("paint"; t = 0, z = 0, selected = 2, size = 2, points = [[20, 12], [22, 12]])
        @test (st, r.outcome, r.cell) == (200, "paint", 2)
        # within 1 of the path: the two rows beside it (0.5 away), and no centre past its ends (0.71 → in)
        want[20:23, 12:13, 1, 1] .= 2
        @test shown() == want && shown(1) == want[1:2:end, 1:2:end, :, :]
        st, r = act("paint"; t = 0, z = 1, size = 2, points = [[31, 26]])
        @test (r.outcome, r.cell) == ("new", 5)
        want[31:32, 26:27, 2, 1] .= 5
        # up beside cell 2 and over its corner at (10, 9): cell 2 keeps it, unless the protection is off
        act("paint"; t = 0, z = 1, selected = 5, size = 2, points = [[10, 9]])
        for i in CartesianIndices((10:11, 9:10)); want[i, 2, 1] == 0 && (want[i, 2, 1] = 5); end
        @test shown() == want && 2 in want[10:11, 9:10, 2, 1]
        act("paint"; t = 0, z = 1, selected = 5, size = 2, points = [[10, 9]], keepNeighbours = false)
        want[10:11, 9:10, 2, 1] .= 5
        @test shown() == want
        st, r = act("erase"; t = 0, z = 1, size = 2, ids = [2], points = [[31, 26]])
        @test st == 422
        st, r = act("erase"; t = 0, z = 1, size = 2, ids = [5], points = [[31, 26]])
        @test (st, r.outcome, r.cell) == (200, "erase", 0)
        want[31:32, 26:27, 2, 1] .= 0
        @test shown() == want
        # cell 2 on planes 0–2, cut at x = 8 by a line on plane 0, with nothing selected
        st, r = act("split"; t = 0, z = 0, points = [[8, 2], [8, 11]])
        @test (st, r.cell, r.from) == (200, 6, 2)
        cut = falses(size(want)); cut[1:8, :, :, 1] .= true
        inside = want .== 2
        small = count(cut .& inside) < count(.!cut .& inside) ? cut .& inside : .!cut .& inside
        want[small] .= 6
        @test shown() == want && shown(1) == want[1:2:end, 1:2:end, :, :]
        @test count(==(6), want) > 0 && want[:, :, :, 2] == base[:, :, :, 2]
        @test act("split"; t = 0, z = 0, selected = 6, points = [[14, 2], [14, 11]])[1] == 422
        for (action, kw) in (("paint", (; t = 0, z = 0, size = 0, points = [[3, 3]])), ("paint", (; t = 0, z = 0, points = [[3, 3]])),
                             ("paint", (; t = 0, z = 0, size = 2, selected = 3, points = [[3, 3]])),
                             ("erase", (; t = 0, z = 0, size = 2, points = [[1, 28]])),
                             ("split", (; t = 0, z = 0, points = [[1, 28], [4, 28]])), ("split", (; t = 0, z = 0, points = [[8, 2]])))
            @test act(action; kw...)[1] == 422
        end
        @test shown() == want
        while length(Cecelia.load_label_edits(root, "A").edits) > had_edits; act("undo"); end
        want = copy(edited)
        @test shown() == want

        # Fill: painted on planes 0 and 2, the cell gets plane 1, half way across, and those two stay as they were
        c = act("paint"; t = 0, z = 0, size = 6, points = [[24, 22]])[2].cell
        @test act("fill"; t = 0, selected = c)[1] == 422                       # one plane: nothing between
        act("paint"; t = 0, z = 2, selected = c, size = 6, points = [[30, 24]])
        two = shown()
        st, r = act("fill"; t = 0, selected = c)
        @test (st, r.outcome, r.cell, r.undo) == (200, "fill", c, "fill")
        now = shown()
        shape(vol, z) = Set(Tuple(i) for i in findall(==(c), vol[:, :, z, 1]))
        @test shape(now, 2) == Set((x + 3, y + 1) for (x, y) in shape(two, 1))
        @test now[:, :, [1, 3], :] == two[:, :, [1, 3], :] && now[:, :, :, 2] == two[:, :, :, 2]
        @test act("fill"; t = 0, selected = c)[1] == 422 && act("fill"; t = 0)[1] == 422
        # a neighbour in the way keeps its pixels; one all over the shape: refused
        act("undo"); act("paint"; t = 0, z = 1, size = 4, points = [[27, 23]]); beside = shown()
        act("fill"; t = 0, selected = c)
        @test shown()[beside .!= 0] == beside[beside .!= 0] && shape(shown(), 2) == setdiff(shape(now, 2),
            Set(Tuple(i) for i in findall(!=(0), beside[:, :, 2, 1])))
        act("undo"); act("paint"; t = 0, z = 1, size = 12, points = [[27, 23]])
        @test act("fill"; t = 0, selected = c)[1] == 422
        @test act("fill"; t = 0, selected = c, keepNeighbours = false)[1] == 200 && shape(shown(), 2) == shape(now, 2)
        # two gaps, one of them covered: the other is filled, and the answer says it isn't all of it
        act("undo"); act("paint"; t = 0, z = 4, selected = c, size = 6, points = [[30, 24]])
        @test act("fill"; t = 0, selected = c)[2].outcome == "fill_part"
        @test isempty(shape(shown(), 2)) && shape(shown(), 4) == shape(two, 3)
        while length(Cecelia.load_label_edits(root, "A").edits) > had_edits; act("undo"); end
        @test shown() == want

        # a selected cell that is gone is left out of a merge or a delete; none left, or one to merge: refused
        act("paint"; t = 0, z = 1, size = 2, points = [[31, 26]]); a = act("paint"; t = 0, z = 1, size = 2, points = [[36, 26]])[2].cell
        st, r = act("merge"; t = 0, ids = [99, a - 1, a], into = 99)
        want[[31, 32, 36, 37], 26:27, 2, 1] .= a - 1
        @test (st, r.cell) == (200, a - 1) && shown() == want
        @test act("merge"; t = 0, ids = [99, a - 1], into = 99)[1] == 422
        @test act("delete"; t = 0, ids = [99, 98])[1] == 422
        @test act("delete"; t = 0, ids = [99, a - 1])[1] == 200
        for _ in 1:4; act("undo"); end
        want = copy(edited)
        @test shown() == want

        # the cockpit must not rewrite a mask with drawn edits on it
        log = String[]
        img = Cecelia.init_object(pu, iu)
        @test Cecelia._run_task(Cecelia.SegmentCorrect(), img, Dict{String,Any}("valueName" => "A",
            "labelOps" => [Dict("op" => "label.remove", "t" => 0, "ids" => [2])]); on_log = l -> push!(log, l)) === nothing
        @test occursin("5 edit(s) drawn in the viewer", join(log, "\n"))

        # re-segmented: none of the edits show, editing waits for the user, the drawn work is set aside
        base2 = copy(base); base2[1, 1, 1, 1] = 9; write_mask("A", base2)
        @test shown() == base2
        q() = JSON3.read(api_label_edits_get(HTTP.Request("GET",
            "/api/labels/edits?projectUid=$pu&imageUid=$iu&valueName=A"))[2])
        @test (q().pending, q().foreign, q().undo) == (0, 5, nothing)
        @test act("draw"; t = 0, z = 1, points = box(30, 20, 33, 22))[1] == 422
        st, r = act("discard")
        @test (st, r.pending, r.foreign) == (200, 0, 0)
        @test count(startswith("discarded_A_"), readdir(joinpath(root, "corrections"))) == 1
        @test act("draw"; t = 0, z = 1, points = box(30, 20, 33, 22))[2].cell == 10

        # *Update measures* swapped the edited mask in but was killed with the old one moved out: asking for the
        # state finishes it, and the mask is what it was with the edits drawn on
        drawn, on_disk = shown(), copy(base2)
        st = load_label_edits(root, "A"); live = joinpath(root, "labels", "A.zarr")
        ready = Cecelia.label_update_dir(root, "A"; ready = true)
        mkpath(joinpath(ready, "mask")); mkpath(joinpath(ready, "old"))
        mv(live, joinpath(ready, "old", "A.zarr"))
        write_mask("A", drawn)
        attrs = joinpath(live, ".zattrs")
        write(attrs, JSON3.write(merge(JSON3.read(read(attrs, String), Dict{String,Any}),
            Dict("cecelia" => Dict("labelEdits" => Dict("log" => st.id, "seq" => st.seq))))))
        mv(live, joinpath(ready, "mask", "A.zarr"))
        write(joinpath(ready, "manifest.json"), JSON3.write(Dict("valueName" => "A", "masks" => ["A.zarr"],
            "table" => "A.h5ad", "log" => st.id, "upTo" => last(st.edits).seq, "taskId" => "t9", "by" => "",
            "journal" => Cecelia.label_edit_journal(st.edits), "qc" => [])))
        s = q()
        @test (s.pending, s.foreign, s.undo, s.updating) == (0, 0, nothing, false)
        @test haskey(s, :measured) && s.measured === nothing          # no run on record measured it
        @test drawn != on_disk && shown() == drawn
        @test read_slab(live, 0, 0; z = 1)[1] == drawn[:, :, 2, 1]   # in the store itself, not laid over it
        seq[] = s.seq
        st, r = act("delete"; t = 0, ids = [10])                      # and Edit goes on, on the same log
        @test (st, r.pending) == (200, 1) && !any(==(10), shown())

        # a mask with no time axis shows its edits at every timepoint of the image over it
        p = joinpath(root, "labels", "S.zarr"); mkpath(p)
        g = zgroup(Zarr.DirectoryStore(p); attrs = Dict("multiscales" => [Dict(
            "axes" => [Dict("name" => a) for a in ("z", "y", "x")], "datasets" => [Dict("path" => "0")])]))
        a = zcreate(UInt32, g, "0", 8, 8, 1; chunks = (8, 8, 1)); a[:, :, :] = ones(UInt32, 8, 8, 1)
        Cecelia.start_label_edits!(root, "S", p; max_id = 1)
        Cecelia.append_label_edit!(root, "S", Cecelia.load_label_edits(root, "S"); kind = "delete", t = 0, cell = 0,
            planes = [0 => [Cecelia.LabelEditRun(0, y, 8, 1, 0) for y in 0:7]])
        @test all(all(==(0), overlay_label_edits(read_slab(p, t, 0; z = 0)[1], p, "S", 0, t; z = 0)) for t in (0, 4))

        # masks Edit can't handle say why
        seq[] = 0
        @test occursin("not been measured", act("undo"; vn = "B")[2].error)
        # one with a halo or nucleus mask is edited like any other, and a new cell takes no id of theirs
        st, r = act("open"; vn = "H", t = 0, z = 0)
        @test (st, r.alsoMasks, r.blocked) == (200, ["halo"], nothing)
        @test act("paint"; vn = "H", t = 0, z = 0, size = 3, points = [[30, 4]])[2].cell == 501
        @test act("undo"; vn = "nope")[1] == 404
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end
