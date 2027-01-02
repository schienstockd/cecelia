# ── The cells the flags are looked for in while edits wait (app/src/tracking/waiting_scan.jl) ─────
@testset "waiting edits: the cells to scan have a place and a size, redrawn and new ones from their pixels" begin
    xyz = ["centroid_x", "centroid_y", "centroid_z"]
    run(before, after) = Cecelia.LabelEditRun(0, 0, 3, before, after)
    edit(seq, t, runs...; gone = Int[]) = Cecelia.LabelEdit(seq, "paint", t, 0, [0 => collect(runs)], gone, false, nothing)
    frame = DataFrame(label = [1, 2, 4, 9], centroid_t = [0.0, 1.0, 1.0, 1.0], track_id = [7.0, 7.0, NaN, 7.0])
    # 2 grew over 3, which is gone; label 1 at frame 1 is no cell of the table; 9 is new; 4 was not touched
    edits = [edit(1, 1, run(0, 2), run(3, 2), run(1, 0)), edit(2, 1, run(0, 9))]
    @test redrawn_cells(edits, frame) == [(label = 2, t = 1), (label = 9, t = 1)]
    @test isempty(redrawn_cells(Cecelia.LabelEdit[], frame))

    table = DataFrame(label = [1, 2, 3, 4], centroid_t = [0.0, 1, 1, 1], track_id = [5.0, 5, 5, NaN],
                      centroid_x = [1.0, 2, 3, 4], centroid_y = [10.0, 20, 30, 40], centroid_z = [0.0, 1, 2, 3])
    drawn = Dict{Int,DrawnCell}(2 => (x = 1 / 3, y = 21.0, z = 1.5, n = 30), 9 => (x = 9.0, y = 90.0, z = 0.0, n = 12))
    df = cells_as_shown(table, frame, drawn, xyz)
    @test df.label == [1, 2, 4, 9] && isequal(df.track_id, [7.0, 7.0, NaN, 7.0])       # the tracks of the replay
    @test df.centroid_y == [10, 21, 40, 90] && df.centroid_z == [0, 1.5, 3, 0]
    @test df.centroid_x == [1, Float64(Float32(1 / 3)), 4, 9]                            # as the table will store it
    # in neither: no place, so not a row that would fail the whole scan
    @test cells_as_shown(table, frame, Dict{Int,DrawnCell}(), xyz).label == [1, 2, 4]

    # only the cells named, and only while they have no track
    iss = new_cell_issues(df, xyz, [9, 4])
    @test only(iss).op == Dict("op" => "points.add", "labels" => [4]) && isempty(only(iss).track_ids)
    @test (only(iss).at_t, only(iss).centroid) == (1.0, [4.0, 40.0, 3.0])
    c = only(only(flag_cells(df, xyz, iss)))
    @test (c.label, c.t, c.pos) == (4, 1, [4.0, 40.0, 3.0])
    @test flag_key(only(iss).op, [c]) == "points.add|1:4@4.0,40.0,3.0"
    @test isempty(new_cell_issues(df, xyz, Int[]))
end

@testset "add_cell_volumes!: a redrawn cell has the size counted from its pixels" begin
    p = write_tiny_table(joinpath(mktempdir(), "A.h5ad"), [(1, 0, 1), (2, 0, 2)]; place = l -> (0, 0, 10l))
    df = DataFrame(label = [1, 2, 3])
    @test isequal(add_cell_volumes!(copy(df), p, [1.0, 0.5, 0.5]).volume, [2.5, 5.0, NaN])
    @test add_cell_volumes!(copy(df), p, [1.0, 0.5, 0.5]; counts = Dict(2 => 8, 3 => 4)).volume == [2.5, 2.0, 1.0]
end

@testset "waiting edits: a touch names the cells still round two" begin
    xy = ["centroid_x", "centroid_y"]
    # 4 ends as 3 takes on its volume, 5 starts as 3 shrinks again; one object from t=2 to t=9
    rows = [[(300 + t, t, 3) for t in 0:13]; [(400 + t, t, 4) for t in 0:1]; [(500 + t, t, 5) for t in 10:13]]
    one(l) = 302 <= l <= 309
    table(rows, size) = DataFrame(label = first.(rows), centroid_t = Float64[r[2] for r in rows], track_id = Float64[r[3] for r in rows],
        centroid_x = Float64[r[2] + 3 * (r[3] == 3) for r in rows], centroid_y = zeros(length(rows)), volume = Float64[size(r[1]) for r in rows])
    stored = table(rows, l -> one(l) ? 32 : 16)
    function after(size; gone = Int[])
        shown = table(filter(r -> !(r[1] in gone), rows), size)
        r = with_waiting_flags(find_track_issues(shown, xy; min_len = 1), TrackIssue[], waiting_touches(stored, shown, xy))
        op = Dict{String,Any}("op" => "track.join", "trackIds" => [4, 5])
        @test !any(i -> i.kind == "merged", r.issues)                     # the touch names them
        (first.(values.(r.joint[op])), [i.op for i in r.outline_fixed] == [op])
    end
    @test after(l -> one(l) ? 32 : 16) == (302:309, false)
    @test after(l -> l == 305 ? 32 : 16) == ([305], false)                 # too few left for the scan to see one object
    @test after(l -> 16) == ([], true)
    # a cell that was deleted is round nothing; the one now first in the table still counts
    @test after(l -> one(l) ? 32 : 16; gone = [304]) == ([302, 303, 305, 306, 307, 308, 309], false)
    @test after(l -> one(l) ? 32 : 16; gone = [300, 301]) == (302:309, false)
end
