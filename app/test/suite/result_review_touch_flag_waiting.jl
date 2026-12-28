# RESULT-REVIEW: result-42f58f1d
# While edits wait, a touching-cells flag stays until the broken track is mended, and says the outline is fixed only
# when it is in every shared frame. Tracks 4 and 3 are one object from t=2 to t=9; track 5 leaves at t=10.
@testset "waiting edits: a touch stays until its tracks meet, and is fixed when every shared frame is" begin
    xy = ["centroid_x", "centroid_y"]
    cells = [[(400 + t, t, 4) for t in 0:1]; [(300 + t, t, 3) for t in 0:13]; [(500 + t, t, 5) for t in 10:13]]
    table(rows, size) = DataFrame(label = [r[1] for r in rows], centroid_t = Float64[r[2] for r in rows],
        track_id = Float64[r[3] == 0 ? NaN : r[3] for r in rows], centroid_x = Float64[r[2] + 3 * (r[3] == 3) for r in rows],
        centroid_y = zeros(length(rows)), volume = Float64[size(r[1]) for r in rows])
    merged(l) = l in 302:309 ? 32 : 16
    stored = table(cells, merged)
    # the tracks (label → track) and sizes after the edits, and the flag they leave: `nothing`, or (A, C, fixed)
    function left(; size = l -> 16, move = Dict{Int,Int}(), drawn = Tuple{Int,Int,Int}[])
        rows = [[(l, t, get(move, l, id)) for (l, t, id) in cells]; drawn]
        w = waiting_touches(stored, table(rows, size), xy)
        isempty(w) ? nothing : (only(w).issue.op["trackIds"]..., only(w).fixed)
    end
    @test left(size = merged) == (4, 5, false)                                  # nothing done yet
    @test left() == (4, 5, true)
    @test left(size = l -> l == 302 ? 16 : merged(l)) == (4, 5, false)           # one frame of eight
    @test left(size = l -> l == 309 ? 16 : merged(l)) == (4, 5, false)
    @test left(size = l -> l == 305 ? 25 : 16) == (4, 5, false)                  # 7 of 16 given back, less than half
    @test left(size = l -> l == 305 ? 24 : 16) == (4, 5, true)
    # the missed cells given to 4 one frame at a time
    @test left(drawn = [(90, 2, 4)]) == (4, 5, true)
    @test left(drawn = [(88 + t, t, 4) for t in 2:9]) == (4, 5, true)
    @test left(drawn = [(90, 2, 5)]) == (4, 5, true)                            # or to 5, from the other end
    # met: joined; or the cells changed places, 4 going on as 3 from t=10 and 3 as 5
    @test left(move = Dict(500 + t => 4 for t in 10:13)) === nothing
    @test left(move = merge(Dict(300 + t => 4 for t in 2:13), Dict(500 + t => 3 for t in 10:13))) === nothing
    # taken out
    @test left(move = Dict(400 => 0, 401 => 0)) === nothing
    # renamed, and 4 without its last cell
    @test left(move = Dict(400 => 9, 401 => 9)) == (9, 5, true)
    @test left(move = Dict(401 => 0)) == (4, 5, true)

    w = only(waiting_touches(stored, table(cells, l -> 16), xy)).issue
    @test (w.kind, w.at_t, w.centroid, Set(w.track_ids)) == ("touch", 1.0, [1.0, 0.0], Set([4, 5]))
    @test isempty(waiting_touches(stored, table(cells, l -> 16), xy; touch_frames = 8))   # they are 9 apart
    # nothing changed: the scan's own flag, which also says what to do if the cells changed places
    scan = find_track_issues(stored, xy)
    @test with_waiting_flags(scan, TrackIssue[], waiting_touches(stored, stored, xy)).issues == scan
end
