# ── Two cells that are one object for a while, and what edits make of them ─────────────────────────
# Track 4 ends as 3 takes on its volume at t=2, track 5 starts at `leaves` as 3 shrinks again; a label is
# 100 × track + frame. Shared by the `result_review_touch_*` tests.
function touch_case(leaves::Int; shared::Int = 32)
    xy = ["centroid_x", "centroid_y"]
    cells = [[(400 + t, t, 4) for t in 0:1]; [(300 + t, t, 3) for t in 0:leaves+3]; [(500 + t, t, 5) for t in leaves:leaves+3]]
    merged(l) = 302 <= l < 300 + leaves ? shared : l == 400 ? 10 : 16
    table(size, move) = (rows = [(l, t, get(move, l, id)) for (l, t, id) in cells];
        DataFrame(label = first.(rows), centroid_t = Float64[r[2] for r in rows], track_id = Float64[r[3] for r in rows],
                  centroid_x = Float64[t + 3 * (id == 3) for (_, t, id) in cells], centroid_y = zeros(length(rows)),
                  volume = Float64[size(r[1]) for r in rows]))
    stored = table(merged, Dict{Int,Int}())
    # (kind, joined tracks, outline fixed) of each join flag, and how many flags an update would lose
    function flags(size, move = Dict{Int,Int}())
        shown = table(size, move)
        r = with_waiting_flags(find_track_issues(shown, xy; min_len = 1), TrackIssue[], waiting_touches(stored, shown, xy))
        ([(i.kind, i.op["trackIds"], any(f -> f === i, r.outline_fixed)) for i in r.issues if i.op["op"] == "track.join"],
         length(r.unfinished))
    end
    advice(size, move) = (shown = table(size, move);
        only(i for i in with_waiting_flags(find_track_issues(shown, xy; min_len = 1), TrackIssue[],
                                           waiting_touches(stored, shown, xy)).issues if i.kind == "touch"))
    (; merged, flags, advice)
end
