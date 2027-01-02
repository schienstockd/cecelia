# ── The flags while edits wait ────────────────────────────────────────────────────────────────────
#
# `find_track_issues` reads a cell table. While edits wait in the log (`label_edits.jl`), the cells it should judge
# are the ones shown: the table's, with the tracks of the replay (`replay_track_edits`), and place and size counted
# from the pixels for every cell whose outline a waiting edit changed, as *Update measures* will write them. A key
# of `flag_key` holds positions, so both have to come out the same. Pure; the pixels are read by
# `api/src/tracking_api.jl`.

"""A cell as drawn: its mean pixel (level-0, counted from 0) and how many pixels it has."""
const DrawnCell = @NamedTuple{x::Float64, y::Float64, z::Float64, n::Int}

"""
    redrawn_cells(edits, frame) -> Vector{@NamedTuple{label::Int, t::Int}}

The cells of `frame` (a replay of `edits`) whose outline one of the `edits` changed, the new ones included.
"""
function redrawn_cells(edits::AbstractVector{LabelEdit}, frame::DataFrame)
    here = Set((label = Int(l), t = Int(t)) for (l, t) in zip(frame.label, frame.centroid_t))
    out  = Set{eltype(here)}()
    for e in edits, (_, runs) in e.planes, r in runs, id in (r.before, r.after)
        c = (label = Int(id), t = e.t)
        c in here && push!(out, c)
    end
    sort!(collect(out); by = c -> (c.t, c.label))
end

"""
    cells_as_shown(table, frame, drawn, spatial) -> DataFrame

The cells to scan: the rows of `frame` with their tracks, and their centroids in pixels, from `drawn` (label →
`DrawnCell`) where it has the cell and from `table` otherwise. A cell in neither has no place, and is left out.
"""
function cells_as_shown(table::DataFrame, frame::DataFrame, drawn::AbstractDict{Int,DrawnCell},
                        spatial::Vector{String})::DataFrame
    row  = Dict(Int(l) => i for (i, l) in enumerate(table.label))
    ids  = Int.(frame.label)
    keep = findall(l -> haskey(drawn, l) || haskey(row, l), ids)
    ids  = ids[keep]
    out  = DataFrame(label = ids, centroid_t = Float64.(frame.centroid_t[keep]), track_id = frame.track_id[keep])
    for c in spatial
        stored, axis = table[!, c], axis_of(c)
        # through Float32, as the table stores a centroid
        out[!, c] = Float64[haskey(drawn, l) ? Float32(getfield(drawn[l], axis)) : stored[row[l]] for l in ids]
    end
    out
end

const WAITING_SEVERITY = 2.0       # where the surest gap ranks: the user has begun to mend this

"""
    new_cell_issues(df, spatial, labels) -> Vector{TrackIssue}

A flag (`"new"`) for each of the cells `labels`, drawn or split off, that is in no track. Its op gives the cell a
track of its own: which track it belongs to is the user's to say.
"""
function new_cell_issues(df::DataFrame, spatial::Vector{String}, labels)::Vector{TrackIssue}
    want = Set{Int}(labels)
    ids, ts, tracks = df[!, :label], df[!, :centroid_t], df[!, :track_id]
    coords = [df[!, Symbol(c)] for c in spatial]
    [TrackIssue("new", Dict{String,Any}("op" => "points.add", "labels" => [Int(ids[r])]), Int[],
                Float64(ts[r]), Float64[c[r] for c in coords], WAITING_SEVERITY,
                "new cell without a track",
                "Select its track and add the cell to it, or start a new track. If it needs neither, call it fine.")
     for r in eachindex(ids) if Int(ids[r]) in want && _is_untracked(tracks[r])]
end

"""
One break a touch left in the tracks (`waiting_touches`). `joint`: the cells whose outline is still round both, one a
shared frame. `fixed`: there are none left.
`relinked`: it is between other tracks than the touch in the cell table.
"""
const WaitingTouch = @NamedTuple{issue::TrackIssue, joint::Vector{@NamedTuple{label::Int, t::Int}}, fixed::Bool, relinked::Bool}

"""
    waiting_touches(stored, shown, spatial; touch_frames) -> Vector{WaitingTouch}

The touches of the cell table (`stored`: its own tracks and sizes) whose tracks are still broken in the cells as shown
(`shown`), with the track ids of `shown`. An outline edit takes the sizes away by which a touch is found, not the break
in the track, so the break is judged by itself. Tracks A and K go into the touch, C's first cell and K's come out of it.
A break is a track that went in and ends before one that came out starts, whichever cells were linked in between and
whether or not the cells changed places. `fixed`: in every shared frame the one object has given back A's share
(`TRACK_TOUCH_VOLUME`) or is gone. Both tables in µm and with `volume`.

For TWO touching cells. `_touching_tracks` names one C for each A, so in a cluster of three the second break can be lost
once the first is joined.
"""
function waiting_touches(stored::DataFrame, shown::DataFrame, spatial::Vector{String};
                         touch_frames::Real = TRACK_TOUCH_MAX_FRAMES)::Vector{WaitingTouch}
    out = WaitingTouch[]
    touches = _touching_tracks(stored, spatial, Int(touch_frames))
    isempty(touches) && return out
    rows, here = _rows_in_time(stored), _rows_in_time(shown)
    labels, volume, t_stored = stored[!, :label], stored[!, :volume], stored[!, :centroid_t]
    track_now, t_now, volume_now = shown[!, :track_id], shown[!, :centroid_t], shown[!, :volume]
    coords = [shown[!, Symbol(c)] for c in spatial]
    at_now = Dict(Int(l) => r for (r, l) in enumerate(shown[!, :label]))
    now(r) = get(at_now, Int(labels[r]), 0)                                    # the cell's row in `shown`, 0 = gone
    tracked(r) = now(r) != 0 && !_is_untracked(track_now[now(r)])
    # the track now of the first of these cells that is in one, 0 = none is
    track_of(rs) = (i = findfirst(tracked, rs); i === nothing ? 0 : Int(track_now[now(rs[i])]))
    ends(id)   = last(here[id])
    starts(id) = first(here[id])
    apart((i, o)) = i != 0 && o != 0 && i != o && t_now[ends(i)] < t_now[starts(o)]
    for x in touches
        k_rows = rows[x.k]
        a, k = track_of(reverse(rows[x.a])), track_of(reverse(filter(r -> t_stored[r] <= x.t_end, k_rows)))
        c, l = track_of(rows[x.c]), track_of(filter(r -> t_stored[r] >= x.t_split, k_rows))
        share = TRACK_TOUCH_VOLUME * volume[only(r for r in rows[x.a] if t_stored[r] == x.t_end)]
        joint = [(label = Int(labels[r]), t = Int(t_stored[r])) for r in k_rows
                 if x.t_end < t_stored[r] < x.t_split && now(r) != 0 && volume[r] - volume_now[now(r)] < share]
        used  = Set{Int}()
        for (i, o) in Iterators.filter(apart, ((a, c), (k, l), (a, l), (k, c)))
            (i in used || o in used) && continue
            push!(used, i, o)
            op = Dict{String,Any}("op" => "track.join", "trackIds" => [i, o])
            any(w -> w.issue.op == op, out) && continue
            issue = TrackIssue("touch", op, [i, o], Float64(t_now[ends(i)]), Float64[v[ends(i)] for v in coords], WAITING_SEVERITY,
                "touched another cell: track $i still ends before track $o starts at t=$(Int(t_now[starts(o)]))" *
                (isempty(joint) ? "" : ", $(length(joint)) frame(s) still hold two cells in one outline"),
                "Check which cell track $i goes on with, then link it.")
            push!(out, (; issue, joint, fixed = isempty(joint), relinked = (i, o) != (x.a, x.c)))
        end
    end
    out
end

"""
    with_waiting_flags(issues, new, touches) -> (; issues, unfinished, outline_fixed, joint)

The flags of a scan (`issues`) with those only the waiting edits show: `new` (`new_cell_issues`) and `touches`
(`waiting_touches`). A touch goes before a gap that proposes the same join, as in `find_track_issues`, and, when it is
`relinked`, before the scan's touch, whose advice is for tracks nobody has changed. A cell still round both cells of a
touch is not flagged as `merged` too. `unfinished`: the flags no scan finds
again once *Update measures* has run. `outline_fixed`: the touches that are `fixed` and that
the scan, with the sizes as drawn, no longer sees as one object. `joint`: op → the cells still round two, for each of
`touches`.
"""
function with_waiting_flags(issues::AbstractVector{TrackIssue}, new::AbstractVector{TrackIssue},
                            touches::AbstractVector{WaitingTouch})
    joins(kinds...) = Set(i.op for i in issues if i.kind in kinds)
    scan_touch, scan_any = joins("touch"), joins("touch", "gap")
    kept = filter(w -> w.relinked || !(w.issue.op in scan_touch), touches)
    ops  = Set(w.issue.op for w in kept)
    named = Set(c.label for w in touches for c in w.joint)
    rest = filter(i -> !(i.kind in ("gap", "touch") && i.op in ops) && !(i.kind == "merged" && only(_op_labels(i.op)) in named), issues)
    (; issues = sort!(TrackIssue[new; [w.issue for w in kept]; rest]; by = i -> -i.severity, alg = MergeSort),
       unfinished = TrackIssue[new; [w.issue for w in kept if !(w.issue.op in scan_any)]],
       outline_fixed = TrackIssue[w.issue for w in kept if w.fixed && !(w.issue.op in scan_touch)],
       joint = Dict(w.issue.op => w.joint for w in touches))
end

# track → its rows, by time
function _rows_in_time(df::DataFrame)::Dict{Int,Vector{Int}}
    out = Dict{Int,Vector{Int}}()
    ts = df[!, :centroid_t]
    for (r, v) in enumerate(df[!, :track_id])
        _is_untracked(v) || push!(get!(out, Int(round(Float64(v))), Int[]), r)
    end
    foreach(rs -> sort!(rs; by = r -> ts[r]), values(out))
    out
end
