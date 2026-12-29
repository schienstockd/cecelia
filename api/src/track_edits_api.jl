# Hand edits of the tracks — the Tracks strip of the viewer's Edit mode (docs/todo/TRACK_DIRECT_PLAN.md).
#
# Same log, lock and POST route as the outline edits (`label_edits_api.jl`, whose `_label_edit!` hands the `track_…`
# actions over). What an edit means is `app/src/tracking/track_edits.jl`; here is when it is allowed, and what is
# shown. The tracks shown are always a replay of the log over the stored cell table (`_shown_tracks`).

# Per cell table: its track frame, that one's stamp, and the replay, stamped with the table and the log's position
# (not the log file: a line added since `st` was read would file an old replay under the new log).
const _SHOWN_TRACKS = Cecelia.BoundedCache(8)
# Per mask: whether its cell table was found to describe it, stamped with both (`_table_on_mask`).
const _TABLE_ON_MASK = Cecelia.BoundedCache(64)

_tracks_busy(vn) = "A task is replacing the tracks of '$vn'. Wait for it to finish."

# `(; stored, stamp, frame, live, stale, problem)`, or `nothing` when the cells were never tracked. `st`: the log's
# state when it is this mask's, else `nothing`.
function _shown_tracks(img, vn, st::Union{LabelEditState,Nothing})
    table = img_label_props_path(img, vn)
    stamp = Cecelia.file_stamp(table) * (st === nothing ? "" : "|$(st.id):$(st.seq)")
    Cecelia.cached!(_SHOWN_TRACKS, String(table); stamp) do
        stored = load_track_frame(table)
        (stored === nothing || isempty(track_ids_present(stored))) && return nothing
        key = track_stamp(stored)
        (; stored, stamp = key, replay_track_edits(stored, st === nothing ? LabelEdit[] : st.edits; stamp = key)...)
    end
end

"""
    _table_on_mask(img, vn, zp; look = false) -> Bool

Does the cell table describe the mask at `zp`? Otherwise a clicked id names another cell of the table. The run log
answers when it can (`table_measured_as_is`). When it can't (an old or imported project, a run that failed) the ids at
each timepoint are compared, which reads the whole mask; that is done with `look` only, once, and until then the
answer is yes.

Not caught: a mask replaced by hand or by a module that doesn't say it writes one, after a measure on record; and,
comparing ids, a mask with the same ids at the same timepoints on other cells. The update finds both.
"""
function _table_on_mask(img, vn, zp; look::Bool = false)::Bool
    table_of_other_mask(img, vn, zp) && return false            # an update compared the centres too
    table_measured_as_is(img, vn, Dict{String,Any}()).mask && return true
    table = img_label_props_path(img, vn)
    key, stamp = String(zp), store_rev(zp) * "|" * Cecelia.file_stamp(table)
    look || return something(Cecelia.cache_get(_TABLE_ON_MASK, key, stamp), Some(true))
    Cecelia.cached!(_TABLE_ON_MASK, key; stamp) do
        frame = load_track_frame(table)
        frame === nothing || Set(zip(Int.(frame.centroid_t), Int.(frame.label))) == _mask_ids(_open_mask(zp))
    end
end

"""Every (timepoint, id) in a mask store."""
function _mask_ids(s)::Set{Tuple{Int,Int}}
    blocks = [(t, b...) for t in 0:s.nt-1 for b in _mask_blocks(s)]
    found = Vector{Set{UInt32}}(undef, length(blocks))
    Threads.@threads for i in eachindex(blocks)
        t, z, x, y = blocks[i]
        vol, _, _, _ = read_slab(s.arr, s.caxes, t, 0; z, x, y)
        found[i] = Set{UInt32}(vol)
    end
    Set((b[1], Int(id)) for (b, ids) in zip(blocks, found) for id in ids if id != 0)
end

# Why the tracks can't be edited, or `nothing`.
function _track_edit_block(img, vn, zp, st::Union{LabelEditState,Nothing}; look::Bool = false)::Union{String,Nothing}
    why = _label_edit_block(img, vn)
    why === nothing || return why
    track_task_running(img, vn) && return _tracks_busy(vn)
    shown = _shown_tracks(img, vn, st)
    shown === nothing && return "'$vn' has no tracks yet. Track it first."
    # an edit already made on this table was checked then, by the ids
    (isempty(shown.live) || table_of_other_mask(img, vn, zp)) && !_table_on_mask(img, vn, zp; look) &&
        return "'$vn' was changed after its cells were measured. Measure and track it again first."
    shown.problem === nothing ? nothing :
        "A waiting track edit no longer fits these tracks. Undo it, or remove the track edits that don't fit."
end

# Was a request naming tracks made on others than these? A finished run or a deleted track set gives other tracks the
# same ids without moving `seq`. `trackStamp` is the one the state gave the client.
function _tracks_moved(img, vn, st::Union{LabelEditState,Nothing}, body)::Bool
    shown = _shown_tracks(img, vn, st)
    shown !== nothing && _wstr(body, "trackStamp") != shown.stamp
end

_names_tracks(body, action) = action in TRACK_EDIT_KINDS || (action == "draw" && _to_int(something(get(body, "trackId", 0), 0)) > 0)

const _TRACKS_MOVED = "The tracks have changed. Look at them again first."
_tracks_moved_answer(img, vn, zp) = (409, JSON3.write((; error = _TRACKS_MOVED, state = _label_edit_status(img, vn, zp))))

# `tracks` of the GET state. `stamp` names the tracks as stored, null when there are none. `toMeasure`: writing the
# waiting edits measures the tracks. `otherMask`: an update found that the cell table is of another mask, so the waiting
# track edits can't be written; `track_retire` then takes them all off, and *Measure labels* runs again.
function _track_edit_status(img, vn, zp, st::Union{LabelEditState,Nothing})
    n = st === nothing ? 0 : count(e -> e.track !== nothing, st.edits)
    shown = n > 0 || _label_edit_block(img, vn) === nothing ? _shown_tracks(img, vn, st) : nothing
    stale = shown === nothing ? n : length(shown.stale)
    (; pending = n - stale, stale, toMeasure = st !== nothing && update_measures_tracks(img, vn),
       otherMask = n > 0 && table_of_other_mask(img, vn, zp), blocked = _track_edit_block(img, vn, zp, st), stamp = shown === nothing ? nothing : shown.stamp)
end

_last_edit_is_track(zp, vn) = (st = label_edits_for(zp, vn)[1];
                               st !== nothing && !isempty(st.edits) && last(st.edits).track !== nothing)

_with_stamp(track::TrackEdit, stamp) = TrackEdit(track.cells, track.ops, track.changes, stamp)

"""
One action of the Tracks strip, saved. → `(; outcome, cell, …)` for the POST answer.

- `track_link` `{trackId, label}` — from the cell's frame on, the track goes on with that cell and the rest of its
  track. Adds `mothers: {joined, cut}` (`track_link_mothers`) and `giveBack: {trackId, other} | null`
- `track_give_back` `{trackId, other}` — with those two: the end cut off goes on from the clicked cell's track
- `track_break` `{label}` — the cell's track ends before it
- `track_points_remove` `{labels}` / `track_remove` `{trackId}` — the cells stay, without a track
- `track_start` `{label}` — a cell in no track gets one of its own
- `track_add` `{trackId, label}` — a cell in no track joins that track, in a frame where it has none
- `track_retire` — the edits made on other tracks, or on the table of another mask, lose their track part (`_retire_tracks!`)
"""
function _track_action!(img, zp, vn, st, body, action, by)
    shown = _shown_tracks(img, vn, st)
    # again on the tracks used here: a run may have finished since the request was let in
    _wstr(body, "trackStamp") == shown.stamp || throw(ArgumentError(_TRACKS_MOVED))
    int(k) = _to_int(something(get(body, k, nothing), 0))
    ids = get(body, "labels", nothing)
    e = track_edit(shown.frame, action; track_id = int("trackId"), other = int("other"), label = int("label"),
                   labels = ids isa AbstractVector ? Int[_to_int(i) for i in ids] : Int[])
    append_label_edit!(img._dir, vn, st; kind = action, e.t, e.cell, track = _with_stamp(e.track, shown.stamp), by)
    more = action != "track_link" ? (;) :
        (; mothers = track_link_mothers(shown.frame, int("trackId"), int("label")),
           giveBack = track_link_give_back(shown.frame, e.frame, int("trackId"), int("label")))
    (; outcome = action, e.cell, more...)
end

# The track part of a new cell drawn with a track selected (`e`, its outlines), or `nothing` when it does not join.
# Not either when the tracks are no longer those of `stamp`: a run may have finished while the outline was worked out.
function _draw_into_track(img, zp, vn, st, track_id::Int, stamp::AbstractString, e::LabelEdit)::Union{TrackEdit,Nothing}
    _track_edit_block(img, vn, zp, st; look = true) === nothing || return nothing
    shown = _shown_tracks(img, vn, st)
    shown.stamp == stamp || return nothing
    j = track_join_new_cell(replay_outline(shown.frame, e), e.cell, track_id)
    j === nothing ? nothing : _with_stamp(j.track, shown.stamp)
end

# Take off the track parts made on other tracks, and one that does not fit with those after it; all of them when the
# cell table is of another mask.
function _retire_tracks!(img, zp, vn, st, by)
    shown = st === nothing ? nothing : _shown_tracks(img, vn, st)
    seqs = st === nothing ? Int[] : shown === nothing || table_of_other_mask(img, vn, zp) ? [e.seq for e in st.edits if e.track !== nothing] :
        [shown.stale; shown.problem === nothing ? Int[] : filter(>=(shown.problem.seq), shown.live)]
    isempty(seqs) && throw(ArgumentError("No track edit to remove"))
    retire_track_edits!(img._dir, vn, st, seqs; by)
    (; outcome = "track_retire", cell = 0)
end

"""
    GET /api/labels/edits/tracks?projectUid=…&imageUid=…&valueName=…

What the waiting edits, outlines included, do to the tracks: `{seq, stamp, changes: [{label, before, after, source}, …],
cells: [{label, t, track, source, x, y, z}, …]}`. `stamp`: the stored tracks they change, null when there are none. `changes`:
the cells of the cell table whose track or `track_source` is another now, track 0 = none, also for a cell that is gone. `cells`:
those not in the table yet, at the centre of their pixels (level-0, counted from 0 as the table's centroids are).
"""
function api_label_edits_tracks(req::HTTP.Request)
    q = HTTP.queryparams(HTTP.URI(req.target))
    vn = get(q, "valueName", "")
    img, zp, err = _label_edit_target(get(q, "projectUid", ""), get(q, "imageUid", ""), vn)
    err === nothing || return err
    st, ours = label_edits_for(zp, vn)
    shown = ours && _label_edit_block(img, vn) === nothing ? _shown_tracks(img, vn, st) : nothing
    seq = st === nothing ? 0 : st.seq
    shown === nothing && return 200, JSON3.write((; seq, stamp = nothing, changes = (), cells = ()))
    net = track_net_changes(shown.stored, shown.frame)
    at = isempty(net.added) ? Dict{Int,DrawnCell}() : _drawn_cells(_open_mask(zp), st, net.added)
    200, JSON3.write((; seq, shown.stamp, net.changes, cells = [(; c.label, c.t, c.track, c.source, at[c.label].x, at[c.label].y,
                                                    at[c.label].z) for c in net.added if haskey(at, c.label)]))
end

# label → place and size of each of `cells` (`(; label, t)`), as shown
function _drawn_cells(s, st, cells)::Dict{Int,DrawnCell}
    out = Dict{Int,DrawnCell}()
    for t in unique(c.t for c in cells)
        sums = Dict{Int,NTuple{4,Float64}}()
        for (z, runs) in _find_cells(s, st, t, [c.label for c in cells if c.t == t]), r in runs
            sums[r.before] = get(sums, Int(r.before), (0.0, 0.0, 0.0, 0.0)) .+
                             r.len .* (r.x + (r.len - 1) / 2, r.y, z, 1)
        end
        for (id, v) in sums; out[id] = (x = v[1] / v[4], y = v[2] / v[4], z = v[3] / v[4], n = Int(v[4])); end
    end
    out
end

"""
    POST /api/labels/edits/link-preview  { projectUid, imageUid, valueName, trackId, label | t, trackStamp }

What an edit would do to a family, without saving it. A `track_link` to `label`: `{seq, mothers: {joined, cut}, daughters}`,
the mothers it takes away and the daughters the track lives on beside (`track_link_daughters`). A cell drawn or added at
frame `t`: `{seq, daughters, mother}` (`track_add_family`). 422 with `error` when that link can't be made, 409 with
`error` and `state` when the tracks changed since the client read them.
"""
function api_label_edits_link_preview(body_bytes::Vector{UInt8})
    raw = _parse_body(body_bytes)
    raw isa AbstractDict || return raw isa Tuple ? raw : (400, JSON3.write((; error = "Invalid JSON body")))
    body = Dict{String,Any}(String(k) => v for (k, v) in raw)
    vn = _wstr(body, "valueName")
    img, zp, err = _label_edit_target(_wstr(body, "projectUid"), _wstr(body, "imageUid"), vn)
    err === nothing || return err
    st, ours = label_edits_for(zp, vn)
    why = _track_edit_block(img, vn, zp, ours ? st : nothing)
    why === nothing || return 422, JSON3.write((; error = why))
    (; frame, stamp) = _shown_tracks(img, vn, ours ? st : nothing)
    _wstr(body, "trackStamp") == stamp || return _tracks_moved_answer(img, vn, zp)
    id, label = _to_int(get(body, "trackId", 0)), _to_int(get(body, "label", 0))
    seq = st === nothing ? 0 : st.seq
    haskey(body, "t") && return 200, JSON3.write((; seq, track_add_family(frame, id, _to_int(body["t"]))...))
    try
        track_edit(frame, "track_link"; track_id = id, label)
    catch e
        e isa ArgumentError || rethrow()
        return 422, JSON3.write((; error = e.msg))
    end
    200, JSON3.write((; seq, mothers = track_link_mothers(frame, id, label),
                      daughters = track_link_daughters(frame, id, label)))
end
