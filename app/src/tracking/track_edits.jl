# ── track_edits — hand edits of the tracks that wait in the edit log ─────────────────────────────
#
# The viewer's Tracks strip (docs/todo/TRACK_DIRECT_PLAN.md → *How an edit is stored*). An edit is a line of the
# log in `label_edits.jl`. This file is what the lines mean for the cell table: the TRACK FRAME, one row per cell
# with its track and lineage, and the replay of the whole log over it, outlines included, in the order it was made.
# The viewer draws from the replay and *Update measures* writes it. The ops themselves are `track_correction.jl`.
#
# Everything but `load_track_frame` is pure, and none of it changes the frame it is given. `cell_id` is not kept up
# to date here: whoever writes a frame back calls `renumber_cell_ids!` first.

"""
    load_track_frame(props_path) -> Union{DataFrame,Nothing}

A cell table's rows as the track ops need them: `label`, `centroid_t`, `track_id`, and the lineage columns and
`track_source` it has. `nothing` without a table, a time axis or a `track_id` column.
"""
function load_track_frame(props_path::AbstractString)::Union{DataFrame,Nothing}
    isfile(props_path) || return nothing
    lp = label_props(props_path)
    have, temporal = col_names(lp; data_type = :obs), temporal_columns(lp)
    ("track_id" in have && !isempty(temporal)) || return nothing
    select_cols(lp, vcat(filter(in(have), [TRACK_CORRECTION_OBS; TRACK_SOURCE_OBS]), temporal))
    df = as_df(lp; include_x = false, include_obs = true)
    # widened, so an op can copy an unmarked source as well as a string
    TRACK_SOURCE_OBS in have && (df[!, TRACK_SOURCE_OBS] = Vector{Union{Missing,String}}(
        [s isa AbstractString && !isempty(s) ? String(s) : missing for s in df[!, TRACK_SOURCE_OBS]]))
    df
end

"""
    track_stamp(labels, track_ids) -> String

Names the tracks of a cell table by which cell is in which. Not a run id: deleting a track set renumbers the
others without a run.
"""
function track_stamp(labels::AbstractVector, track_ids::AbstractVector)::String
    rows = sort!([(Int(l), _track_or_zero(v)) for (l, v) in zip(labels, track_ids)])
    bytes2hex(SHA.sha256(Vector{UInt8}(join((string(l, ":", v) for (l, v) in rows), "\n"))))   # a String hashes 500× slower
end
track_stamp(frame::DataFrame) = track_stamp(frame.label, frame.track_id)

# What an edit's outlines do to the rows: a new cell gets one without a track; one that is gone leaves its track,
# then its row goes. A label at another timepoint is another cell.
function _replay_outline!(df::DataFrame, e::LabelEdit)
    if e.isnew && isempty(_rows_of_labels(df, (e.cell,)))
        push!(df, [c == "label" ? e.cell : c == "centroid_t" ? e.t : c == TRACK_SOURCE_OBS ? missing : NaN
                   for c in names(df)]; promote = true)
    end
    isempty(e.gone) && return df
    ts   = df.centroid_t
    rows = filter(r -> ts[r] == e.t, _rows_of_labels(df, e.gone))
    isempty(rows) || (_remove_points!(df, df.label[rows]); deleteat!(df, rows))
    df
end

"""The frame after the outlines of `e`, without its track part."""
replay_outline(frame::DataFrame, e::LabelEdit)::DataFrame = _replay_outline!(copy(frame), e)

"""
    replay_track_edits(frame, edits; stamp = track_stamp(frame)) -> (; frame, live, stale, problem)

The track frame with `edits` (a log's edits in force) on it. `live`: the numbers of those whose track part was
made on these tracks; `stale`: made on others (`stamp`), and not applied. `problem`: `nothing`, or `(; seq, why)`
for the first track part that can't be applied or moves other cells than it did when it was made. It and the track
parts after it are then missing from `frame`, which must be neither edited further nor written.
"""
function replay_track_edits(frame::DataFrame, edits::AbstractVector{LabelEdit}; stamp::AbstractString = track_stamp(frame))
    df, live, stale = copy(frame), Int[], Int[]
    problem = nothing
    for e in edits
        _replay_outline!(df, e)
        e.track === nothing && continue
        push!(e.track.stamp == stamp ? live : stale, e.seq)
        (e.track.stamp == stamp && problem === nothing) || continue
        after = copy(df)
        why = try
            foreach(op -> apply_track_op!(after, op), e.track.ops)
            track_changes(df.label, df.track_id, after.track_id) == e.track.changes ? nothing :
                "it changes other cells than when it was made"
        catch err
            err isa Union{ErrorException,ArgumentError} || rethrow()
            err.msg
        end
        why === nothing ? (df = after) : (problem = (; seq = e.seq, why))
    end
    (; frame = df, live, stale, problem)
end

"""
    track_net_changes(stored, shown) -> (; changes, added)

What a replay came to. `changes`: the cells of the table `stored` whose track or `track_source` differs in `shown`,
`(; label, before, after, source)`; a tracked cell that is gone has `after` 0 and no source. `added`: the cells that are not in the table yet,
`(; label, t, track, source)`. `source` is the one in `shown`, "" for none: a cell taken over by a track gets that track's.
"""
function track_net_changes(stored::DataFrame, shown::DataFrame)
    sources(df) = TRACK_SOURCE_OBS in names(df) ? String.(coalesce.(df[!, TRACK_SOURCE_OBS], "")) : fill("", nrow(df))
    now = Dict(Int(l) => (_track_or_zero(v), s) for (l, v, s) in zip(shown.label, shown.track_id, sources(shown)))
    changes = @NamedTuple{label::Int, before::Int, after::Int, source::String}[]
    for (l, v, was) in zip(stored.label, stored.track_id, sources(stored))
        before, (after, source) = _track_or_zero(v), get(now, Int(l), (0, ""))
        gone = !haskey(now, Int(l))
        (gone ? before == 0 : (after, source) == (before, was)) || push!(changes, (; label = Int(l), before, after, source))
    end
    known = Set(Int.(stored.label))
    added = [(label = Int(l), t = Int(t), track = now[Int(l)][1], source = now[Int(l)][2])
             for (l, t) in zip(shown.label, shown.centroid_t) if !(Int(l) in known)]
    (; changes = sort!(changes; by = first), added = sort!(added; by = first))
end

# ── Making an edit ───────────────────────────────────────────────────────────────

_track_refuse(msg) = throw(ArgumentError(msg))

# (row, timepoint, track or 0) of a cell
function _frame_cell(frame::DataFrame, label::Integer)
    r = _rows_of_labels(frame, (label,))
    isempty(r) && _track_refuse("Cell $label is not in the cell table")
    first(r), Int(frame[first(r), :centroid_t]), _track_or_zero(frame[first(r), :track_id])
end

# (label, timepoint) of the cells of a track, in time order
_track_cells(frame::DataFrame, id::Integer) = (rows = _rows_of_track(frame, id);
    sort!([(Int(l), Int(t)) for (l, t) in zip(frame.label[rows], frame.centroid_t[rows])]; by = last))

"""
    track_edit(frame, kind; track_id, other, label, labels) -> (; cell, t, track::TrackEdit, frame)

What one action of the Tracks strip does to the tracks as shown (`frame`, a replay), with the frame after it. The
stamp is left empty for the caller, who knows the stored table. Kinds, and the cells each names in `track.cells`:

- `track_link` (`track_id`, `label`): `track_link_ops`; `from` = the track's last cell before, `to` = `label`
- `track_give_back` (`track_id`, `other`): `track_id`, an end a link cut off, goes on from `other`; `from`, `to` likewise
- `track_break` (`label`): the cell's track ends before it; `label`
- `track_points_remove` (`labels`): those cells lose their track; `labels`
- `track_remove` (`track_id`): all its cells do; `label` = its first cell
- `track_start` (`label`): a cell in no track gets one of its own; `label`
- `track_add` (`track_id`, `label`): a cell in no track joins that track, also before its first cell, in a frame where
  it has none. The track keeps its lineage and its other cells. `from` = its cell nearest in time, `to` = `label`

Throws `ArgumentError`, worded for the user, when it can't be done.
"""
function track_edit(frame::DataFrame, kind::AbstractString; track_id::Integer = 0, other::Integer = 0,
                    label::Integer = 0, labels = Int[])
    op(name, kw...) = Dict{String,Any}("op" => name, kw...)
    cells_of(id) = (cs = _track_cells(frame, id); isempty(cs) ? _track_refuse("Track $id has no cells") : cs)
    try
        if kind == "track_link"
            _, t, _ = _frame_cell(frame, label)
            ops = track_link_ops(frame, track_id, label)
            from = first(last(filter(c -> last(c) < t, _track_cells(frame, track_id))))
            return _track_edit(frame, ops, label, t, Dict{String,Any}("from" => from, "to" => Int(label)))
        elseif kind == "track_give_back"
            to, t = first(cells_of(track_id))
            from = first(last(cells_of(other)))
            return _track_edit(frame, [op("track.join", "trackIds" => [Int(other), Int(track_id)])], to, t,
                               Dict{String,Any}("from" => from, "to" => to))
        elseif kind == "track_break"
            _, t, x = _frame_cell(frame, label)
            x == 0 && _track_refuse("This cell has no track")
            last(first(cells_of(x))) < t || _track_refuse("The track starts at this cell, so there is nothing to cut off")
            return _track_edit(frame, [op("track.split", "trackId" => x, "atT" => t)], label, t,
                               Dict{String,Any}("label" => Int(label)))
        elseif kind == "track_points_remove"
            ids = [Int(l) for l in unique(labels) if last(_frame_cell(frame, l)) != 0]
            isempty(ids) && _track_refuse("None of these cells has a track")
            return _track_edit(frame, [op("points.remove", "labels" => ids)], first(ids),
                               _frame_cell(frame, first(ids))[2], Dict{String,Any}("labels" => ids))
        elseif kind == "track_remove"
            cell, t = first(cells_of(track_id))
            return _track_edit(frame, [op("track.remove", "trackIds" => [Int(track_id)])], cell, t,
                               Dict{String,Any}("label" => cell))
        elseif kind in ("track_start", "track_add")
            _, t, x = _frame_cell(frame, label)
            x == 0 || _track_refuse("This cell is already in track $x")
            kind == "track_start" && return _track_edit(frame, [op("points.add", "labels" => [Int(label)])], label, t,
                                                        Dict{String,Any}("label" => Int(label)))
            cells_of(track_id)
            joined = track_join_new_cell(frame, label, track_id)
            joined === nothing && _track_refuse("Track $track_id already has a cell in this frame. Take that one out first")
            return joined
        end
        _track_refuse("unknown track edit: $kind")
    catch e
        e isa ErrorException ? _track_refuse(uppercasefirst(e.msg)) : rethrow()
    end
end

function _track_edit(frame, ops, cell, t, cells)
    after = copy(frame)
    foreach(op -> apply_track_op!(after, op), ops)
    changes = track_changes(frame.label, frame.track_id, after.track_id)
    (; cell = Int(cell), t, track = TrackEdit(cells, ops, changes, ""), frame = after)
end

"""
    track_join_new_cell(frame, label, track_id) -> as `track_edit`, or `nothing`

Put cell `label`, which is in none (`track_add`, or drawn a moment ago: `replay_outline`), into a track. `nothing` when that track is gone or has a cell
in its frame. `cells`: the cell (`to`) and the track's one nearest in time (`from`).
"""
function track_join_new_cell(frame::DataFrame, label::Integer, track_id::Integer)
    _, t, _ = _frame_cell(frame, label)
    cs = _track_cells(frame, track_id)
    (isempty(cs) || any(c -> last(c) == t, cs)) && return nothing
    from = first(argmin(c -> abs(last(c) - t), cs))
    _track_edit(frame, [Dict{String,Any}("op" => "points.add", "labels" => [Int(label)], "trackId" => Int(track_id))],
                label, t, Dict{String,Any}("from" => from, "to" => Int(label)))
end

"""
    track_link_give_back(before, after, track_id, label) -> Union{@NamedTuple{trackId::Int, other::Int}, Nothing}

What a Link (`track_edit`, from frame `before` to `after`) leaves to trade: the end it cut off the selected track, and
the clicked track when that kept cells before the link. `track_give_back` with both joins the one onto the other.
"""
function track_link_give_back(before::DataFrame, after::DataFrame, track_id::Integer, label::Integer)
    _, t, other = _frame_cell(before, label)
    ends = [l for (l, at) in _track_cells(before, track_id) if at >= t]
    (isempty(ends) || other == 0 || isempty(_rows_of_track(after, other))) && return nothing
    (trackId = last(_frame_cell(after, first(ends))), other = other)
end
