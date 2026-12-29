# The flags while edits wait (GET /api/tracking/issues?pending=1): the scan reads the cells as shown, the tracks of
# the replay and the place and size of redrawn cells from the pixels. A cell's label is 10 × track + frame.
@testset "API: /api/tracking/issues?pending=1 — a fixed flag goes, a dismissed one stays away" begin
    dirs = get!(cecelia_conf(), "dirs", Dict{String,Any}())
    had = haskey(dirs, "projects"); old = get(dirs, "projects", nothing)
    tmp = mktempdir(); dirs["projects"] = tmp
    try
        pu, iu = "TRFLAG", "imgAAA"
        root = joinpath(tmp, pu, "1", iu); mkpath(root)
        nx, ny, nt = 60, 60, 8
        # box = (x, y, width, height), 0-based; every cell moves 1 px a frame.
        # 1 ends at frame 2 and 2 starts at 4: a gap. 4 and 3 touch: 4 ends at frame 1, 3 doubles from 2 to 5, 5
        # starts at 6 as 3 shrinks again: too long for a gap. 6 is whole
        box(l) = ((id, t) = divrem(l, 10); id in (1, 2) ? (2 + t, 4, 4, 4) : id in (4, 5) ? (2 + t, 24, 4, 4) :
                  id == 3 && t in 2:5 ? (2 + t, 24, 8, 4) : id == 3 ? (6 + t, 24, 4, 4) : (2 + t, 44, 4, 4))
        cells = [(10id + t, t, id) for (id, ts) in ((1, 0:2), (2, 4:5), (3, 0:7), (4, 0:1), (5, 6:7), (6, 0:7)) for t in ts]
        place(l) = ((x, y, w, h) = box(l); (x + (w - 1) / 2, y + (h - 1) / 2, w * h))
        p = joinpath(root, "labels", "A.zarr"); mkpath(p)
        vol = zeros(UInt32, nx, ny, 1, nt)
        for (l, t, _) in cells
            x, y, w, h = box(l); vol[x+1:x+w, y+1:y+h, 1, t+1] .= l
        end
        g = zgroup(Zarr.DirectoryStore(p); attrs = Dict("multiscales" => [Dict(
            "axes" => [Dict("name" => a) for a in ("t", "z", "y", "x")], "datasets" => [Dict("path" => "0")])]))
        level = zcreate(UInt32, g, "0", size(vol)...; chunks = (32, 32, 1, 1)); level[:, :, :, :] = vol
        table = joinpath(root, "labelProps", "A.h5ad")
        write_tiny_table(table, cells; place)
        write_json_atomic(joinpath(root, "ccid.json"), Dict("uid" => iu, "class" => "CciaImage", "name" => "movie",
            "labels" => Dict("A" => ["A.zarr"]), "label_props" => Dict("A" => "A.h5ad"),
            "meta" => Dict("SizeZ" => 1, "PhysicalSizeX" => 0.5, "PhysicalSizeY" => 0.5, "PhysicalSizeUnit" => "micrometer")))
        q = "projectUid=$pu&imageUid=$iu&valueName=A"
        ask(extra = "&pending=1") = (got = api_track_issues(HTTP.Request("GET", "/api/tracking/issues?$q&minLen=2$extra"));
                                     (got[1], JSON3.read(got[2])))
        scan(extra...) = (got = ask(extra...); @test(got[1] == 200); got[2])
        kinds(r) = sort([String(i.kind) for i in r.issues])
        flag(r, kind) = only(i for i in r.issues if i.kind == kind)
        state() = JSON3.read(api_label_edits_get(HTTP.Request("GET", "/api/labels/edits?$q"))[2])
        function act(action; kw...)
            s = state()
            got = _post(api_label_edits_post, Dict{String,Any}("projectUid" => pu, "imageUid" => iu, "valueName" => "A",
                "action" => action, "seq" => s.seq, "trackStamp" => s.tracks.stamp, (string(k) => v for (k, v) in kw)...))
            @test got[1] == 200
            JSON3.read(got[2])
        end
        corners(x, y, w, h) = [[x, y], [x + w, y], [x + w, y + h], [x, y + h]]

        # nothing waits: the same flags as the plain scan
        plain = scan("")
        @test kinds(plain) == ["gap", "touch"] && Set(flag(plain, "gap").trackIds) == Set([1, 2])
        @test flag(plain, "touch").op.trackIds == [4, 5]
        r = scan()
        # the cells a flag is about: the last of track 1 and the first of track 2
        @test [(c.label, c.t) for c in flag(r, "gap").cells] == [(12, 2), (24, 4)]
        @test isempty(r.paths) && !isempty(plain.paths)
        # the scan with the edits also names the cells still in one outline
        joint(r) = [(c.label, c.t) for c in flag(r, "touch").joint]
        alike(a, b) = (bare(r) = [delete!(copy(i), :joint) for i in r.issues]; bare(a) == bare(b))
        @test joint(r) == [(32, 2), (33, 3), (34, 4), (35, 5)] && !haskey(flag(plain, "touch"), :joint)
        @test alike(r, plain) && (r.seq, r.stamp) == (0, state().tracks.stamp) && !haskey(plain, :seq)

        # linked: the gap is gone for the scan with the edits only
        act("track_link"; trackId = 1, label = 24)
        r = scan()
        @test kinds(r) == ["touch"] && r.seq == state().seq && kinds(scan("")) == ["gap", "touch"]
        act("undo"); @test kinds(scan()) == ["gap", "touch"]

        # drawn into the gap without a track: a flag of its own, where it was drawn (µm)
        cell = act("draw"; t = 3, z = 0, points = corners(5, 4, 3, 3)).cell
        r = scan(); f = flag(r, "new")
        @test [(c.label, c.t) for c in f.cells] == [(cell, 3)]
        @test (f.atT, f.centroid, f.op.labels, f.trackIds) == (3, [0.5 * 6, 0.5 * 5], [cell], [])
        @test "gap" in kinds(r)
        # it goes once the cell is in a track: one of its own, or the one it was drawn for
        act("track_start"; label = cell); @test !("new" in kinds(scan())); act("undo")
        act("track_add"; trackId = 2, label = cell)                # before the first cell of 2
        r = scan(); @test !("new" in kinds(r)) && flag(r, "gap").atT == 2
        act("track_link"; trackId = 1, label = cell)
        @test kinds(scan()) == ["touch"]; act("undo"); act("undo")
        @test "new" in kinds(scan())
        fine(key) = @test _post(api_track_flag_fine, Dict{String,Any}("projectUid" => pu, "imageUid" => iu,
                                "valueName" => "A", "key" => key, "fine" => true))[1] == 200
        fine(f.key); @test !("new" in kinds(scan())) && only(scan().fine).kind == "new"
        act("undo")
        # drawn into a track, it closes the gap from one side and is not on its own
        act("draw"; t = 3, z = 0, points = corners(5, 4, 4, 4), trackId = 1)
        r = scan()
        @test !("new" in kinds(r)) && flag(r, "gap").atT == 3
        act("undo")

        # 3 cut back to its own cell where the two were one: the outline is right, 4 and 5 are still apart
        @test !haskey(flag(scan(), "touch"), :outlineFixed)
        for t in 2:5
            act("erase"; t, z = 0, size = 5, points = [[3 + t, 25]])
            t < 5 && @test !haskey(flag(scan(), "touch"), :outlineFixed)
            @test joint(scan()) == [(30 + u, u) for u in t+1:5]
        end
        r = scan()
        @test r.unfinished == 1
        @test flag(r, "touch").outlineFixed && flag(r, "touch").op.trackIds == [4, 5]
        @test !haskey(flag(scan(""), "touch"), :outlineFixed) && r.counts.touch == 1
        act("track_link"; trackId = 4, label = 56)
        @test !("touch" in kinds(scan())) && "touch" in kinds(scan(""))
        for _ in 1:5; act("undo"); end
        @test alike(scan(), plain)

        # the cells changed places, half linked: 4 goes on as 3, and what is left is between 3 and 5. The outlines are as before
        act("track_link"; trackId = 4, label = 36)
        r = scan(); @test flag(r, "touch").op.trackIds[2] == 5 && joint(r) == [(32, 2), (33, 3), (34, 4), (35, 5)]
        act("undo")

        # a flag called fine on a redrawn cell: still fine once the cell is measured as drawn
        before = flag(scan(), "gap").key
        act("erase"; t = 2, z = 0, size = 1, points = [[4, 4]])
        redrawn = flag(scan(), "gap").key
        @test redrawn != before
        fine(redrawn); @test !("gap" in kinds(scan()))
        # 12 is x 4…7, y 4…7 without the pixel (4, 4)
        pixels = [(x, y) for x in 4:7, y in 4:7 if (x, y) != (4, 4)]
        measured(l) = l == 12 ? (sum(first, pixels) / 15, sum(last, pixels) / 15, 15) : place(l)
        write_tiny_table(table, cells; place = measured)
        r = scan("")
        @test !("gap" in kinds(r)) && redrawn in [i.key for i in r.fine]

        @test ask("&pending=1&pops=A/x")[1] == 400
        # an edit that no longer fits: said, not scanned around
        write_tiny_table(table, cells; place); act("undo")
        act("track_break"; label = 63); act("track_break"; label = 62)
        path = label_edits_path(root, "A")
        lines = readlines(path); i = findlast(contains("track_break"), lines)
        lines[i] = replace(lines[i], "\"atT\":2" => "\"atT\":0"); write(path, join(lines, "\n") * "\n")
        write_tiny_table(table, cells; place)                      # the replay is kept until the table or the log moves
        st, r = ask()
        @test st == 422 && occursin("no longer fits", r.error)

        # segmented again: the edits are of another mask and left out, and the scan still names the state's number
        rm(joinpath(p, "0"); recursive = true)
        level = zcreate(UInt32, g, "0", size(vol)...; chunks = (32, 32, 1, 1)); vol[1, 1, 1, 1] = 99; level[:, :, :, :] = vol
        s = state(); r = scan()
        @test s.foreign == 2 && s.seq > 0 && (r.seq, r.stamp) == (s.seq, s.tracks.stamp)
    finally
        had ? (dirs["projects"] = old) : delete!(dirs, "projects")
    end
end
