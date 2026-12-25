# Hand edits on a mask (app/src/label_edits.jl): the log, the overlay on read, the Draw rule.
# Expected values are counted off the small grids drawn here, not taken from the code.

@testset "label edits: a hand-drawn outline fills the pixels whose centre is inside" begin
    # a square from 1 to 4 holds the centres 1.5, 2.5, 3.5 each way
    r = rasterise_outline([(1.0, 1.0), (4.0, 1.0), (4.0, 4.0), (1.0, 4.0)], 10, 10)
    @test (r.x0, r.y0, size(r.mask), count(r.mask)) == (1, 1, (3, 3), 9)
    # drawn the other way round: the same pixels
    back = rasterise_outline([(1.0, 4.0), (4.0, 4.0), (4.0, 1.0), (1.0, 1.0)], 10, 10)
    @test (back.x0, back.y0, back.mask) == (r.x0, r.y0, r.mask)
    # the right triangle under x + y = 4: row 0 has centres 0.5..2.5 (3.5 + 0.5 is on the line), then 2, 1, 0
    tri = rasterise_outline([(0.0, 0.0), (4.0, 0.0), (0.0, 4.0)], 10, 10)
    @test [count(tri.mask[:, j]) for j in 1:size(tri.mask, 2)][1:3] == [3, 2, 1]
    # going round twice still fills the middle (even-odd would empty it)
    sq = [(1.0, 1.0), (4.0, 1.0), (4.0, 4.0), (1.0, 4.0)]
    @test count(rasterise_outline([sq; sq], 10, 10).mask) == 9
    # hanging off the image is cut to it; outside, a line, a dot and a bad number draw nothing
    off = rasterise_outline([(-5.0, -5.0), (2.0, -5.0), (2.0, 2.0), (-5.0, 2.0)], 10, 10)
    @test (off.x0, off.y0, size(off.mask), count(off.mask)) == (0, 0, (2, 2), 4)
    @test rasterise_outline([(20.0, 20.0), (30.0, 20.0), (30.0, 30.0)], 10, 10) === nothing
    @test rasterise_outline([(1.0, 1.0), (4.0, 1.0)], 10, 10) === nothing
    @test rasterise_outline([(1.1, 1.1), (1.2, 1.1), (1.2, 1.2)], 10, 10) === nothing
    @test rasterise_outline([(1.0, 1.0), (NaN, 1.0), (4.0, 4.0)], 10, 10) === nothing
end

@testset "label edits: Draw replaces, adds to, or makes a cell" begin
    grid(rows...) = permutedims(UInt32.(reduce(vcat, permutedims.(collect.(rows)))))   # as written: x across, y down
    box(n, m, xs, ys) = (b = falses(n, m); b[xs, ys] .= true; b)
    before = grid((5, 5, 0, 0, 7, 7),
                  (5, 5, 0, 0, 7, 7),
                  (0, 0, 0, 0, 0, 0))
    # over the selected cell: the old outline goes, the new one is it
    d = draw_label(before, box(6, 3, 2:3, 1:2), 5, nothing, 99)
    @test (d.outcome, d.cell) == ("replaced", 5)
    @test d.after == grid((0, 5, 5, 0, 7, 7), (0, 5, 5, 0, 7, 7), (0, 0, 0, 0, 0, 0))
    # one pixel of the selected cell under a shape of six: a new cell, and the selected one keeps all four
    d = draw_label(before, box(6, 3, 2:4, 2:3), 5, nothing, 99)
    @test (d.outcome, d.cell) == ("new", 99)
    @test d.after == grid((5, 5, 0, 0, 7, 7), (5, 5, 99, 99, 7, 7), (0, 99, 99, 99, 0, 0))
    # nothing selected: new, and the neighbour is not touched
    d = draw_label(before, box(6, 3, 4:5, 1:2), 0, nothing, 99)
    @test d.after == grid((5, 5, 0, 99, 7, 7), (5, 5, 0, 99, 7, 7), (0, 0, 0, 0, 0, 0))
    # …unless the protection is off
    d = draw_label(before, box(6, 3, 4:5, 1:2), 0, nothing, 99; keep_neighbours = false)
    @test d.after == grid((5, 5, 0, 99, 99, 7), (5, 5, 0, 99, 99, 7), (0, 0, 0, 0, 0, 0))
    # the selected cell is only on the plane above: added to it where it overlaps, else new
    @test draw_label(before, box(6, 3, 3:4, 1:3), 8, box(6, 3, 3:4, 2:3), 99).outcome == "added"
    @test draw_label(before, box(6, 3, 3:4, 1:3), 8, box(6, 3, 3:4, 2:3), 99).cell == 8
    @test draw_label(before, box(6, 3, 3:4, 1:1), 8, box(6, 3, 3:4, 3:3), 99).outcome == "new"
    # nothing would change: said, not logged
    @test_throws ArgumentError draw_label(before, box(6, 3, 5:6, 1:2), 0, nothing, 99)
    @test_throws ArgumentError draw_label(before, box(6, 3, 1:2, 1:2), 5, nothing, 99)
end

@testset "label edits: runs carry a change and lay it down again, at any pyramid level" begin
    before = zeros(UInt32, 9, 8); before[2:4, 3] .= 6
    after = copy(before); after[3:7, 3] .= 4; after[1, 8] = 4
    runs = label_edit_runs(before, after; x0 = 10, y0 = 20)
    # x 3–4 were 6, 5–7 were background: two runs in that row, one pixel in the last
    @test [(r.x, r.y, r.len, Int(r.before), Int(r.after)) for r in runs] ==
          [(12, 22, 2, 6, 4), (14, 22, 3, 0, 4), (10, 27, 1, 0, 4)]
    @test apply_label_edits!(copy(before), runs; x0 = 10, y0 = 20) == after
    # a level keeps every 2nd / 4th pixel from 0 of the whole plane
    full(b) = (p = zeros(UInt32, 24, 32); p[11:19, 21:28] = b; p)
    for s in (2, 4)
        @test apply_label_edits!(full(before)[1:s:end, 1:s:end], runs; stride = s) == full(after)[1:s:end, 1:s:end]
    end
    # a block whose corner sits inside a run
    @test apply_label_edits!(full(before)[14:20, 22:24], runs; x0 = 13, y0 = 21) == full(after)[14:20, 22:24]
end

@testset "label edits: the log undoes, redoes, and knows its mask" begin
    mktempdir() do dir
        store = joinpath(dir, "labels", "A.zarr")
        mkpath(joinpath(store, "0", "0")); write(joinpath(store, ".zgroup"), "{}")
        write(joinpath(store, "0", ".zarray"), "{}"); write(joinpath(store, "0", "0", "0"), "pixels")
        # the fingerprint covers the pixels only, in either Zarr format
        write(joinpath(store, "0", "zarr.json"), "{}")
        @test Cecelia.chunk_files(joinpath(store, "0")) == [joinpath(store, "0", "0", "0")]
        rm(joinpath(store, "0", "zarr.json"))
        @test load_label_edits(dir, "A") === nothing
        @test pending_label_edits(dir, "A", store) == 0
        start_label_edits!(dir, "A", store; max_id = 40)
        st() = load_label_edits(dir, "A")
        add(cell, x) = append_label_edit!(dir, "A", st(); kind = "draw", t = 2, cell,
                                          planes = [1 => [LabelEditRun(x, 0, 2, UInt32(0), UInt32(cell))]])
        @test st().next_id == 41
        add(41, 0); add(42, 1)
        @test (st().next_id, st().seq, [e.cell for e in st().edits]) == (43, 2, [41, 42])
        @test pending_label_edits(dir, "A", store) == 2
        row() = vec(apply_label_edits!(zeros(UInt32, 4, 1), get(st().runs, (2, 1), LabelEditRun[])))
        @test row() == [41, 42, 42, 0]          # the later edit on top
        step_label_edits!(dir, "A", st(), :undo)
        @test row() == [41, 41, 0, 0]
        step_label_edits!(dir, "A", st(), :undo)
        @test row() == [0, 0, 0, 0]
        @test step_label_edits!(dir, "A", st(), :undo) === nothing
        step_label_edits!(dir, "A", st(), :redo)
        @test row() == [41, 41, 0, 0]
        # an undone cell's id is not given out again, and a new edit ends the redo
        @test st().next_id == 43
        add(43, 3)
        @test step_label_edits!(dir, "A", st(), :redo) === nothing
        # a torn last line (killed mid-write) loses that line only
        open(io -> write(io, "{\"kind\":\"draw\",\"seq\""), label_edits_path(dir, "A"), "a")
        @test [e.cell for e in st().edits] == [41, 43]
        add(44, 0)
        @test [e.cell for e in st().edits] == [41, 43, 44]

        # copied, or its pixel size rewritten: still its mask. Other pixels: not
        touch_meta() = (write(joinpath(store, ".zattrs"), "{\"scale\": 1}"); store_rev(store))
        rev = store_rev(store); @test touch_meta() != rev
        @test label_edits_match(st(), store) && pending_label_edits(dir, "A", store) == 3
        write(joinpath(store, "0", "0", "0"), "others"); rm(joinpath(store, ".zattrs"))
        @test !label_edits_match(st(), store) && pending_label_edits(dir, "A", store) == 0
    end
end
