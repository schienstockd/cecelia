# Hand edits on a mask — the viewer's Edit mode (docs/todo/CORRECTION_DIRECT_PLAN.md, P2).
#
# The browser sends a gesture in level-0 pixels; the geometry happens here, on the mask as it is shown
# (stored pixels + edit log), and lands in the log. The engine and the log are `app/src/label_edits.jl`;
# this file is the pixel reads and the routes. Edits of the tracks come through the same routes and log; their half
# is `track_edits_api.jl`.
#
# `overlay_label_edits` is the ONE place a mask read learns about edits: the slab route, the picks and
# the cursor readout all call it, so what is clicked is what is drawn.

# Per log file: its folded state and whether it belongs to the mask on disk, stamped with both files, so a
# slab request costs a few `stat`s while nothing changes.
const _LABEL_EDITS = Cecelia.BoundedCache(64)
# One edit at a time, from reading the log to appending to it. Its own lock: the first edit on a mask reads
# the whole store, and mask reads must not wait for that.
const _LABEL_EDIT_ACTION_LOCK = ReentrantLock()

# An image's label stores sit in `<image>/labels/`, so the store path names the image's folder too.
_label_task_dir(label_zp::AbstractString) = dirname(dirname(rstrip(String(label_zp), ['/', '\\'])))

"""
    label_edits_for(label_zp, value_name) -> (state | nothing, ours::Bool)

The edit log of a mask, and whether it was drawn on the mask at `label_zp` — a re-segmentation leaves a
log whose edits must not be shown.
"""
function label_edits_for(label_zp::AbstractString, value_name::AbstractString)
    dir  = _label_task_dir(label_zp)
    path = label_edits_path(dir, value_name)
    isfile(path) || return (nothing, false)
    Cecelia.cached!(_LABEL_EDITS, path; stamp = Cecelia.file_stamp(path) * "|" * store_rev(label_zp)) do
        st = load_label_edits(dir, value_name)
        (st, st !== nothing && label_edits_match(st, label_zp))
    end
end

"""
    overlay_label_edits(vol, label_zp, value_name, level, t; z, x, y) -> vol

A mask block as `read_slab` returned it for the same arguments, with the pending edits on it. Returns
`vol` itself when no edit touches it.
"""
function overlay_label_edits(vol, label_zp::AbstractString, value_name::AbstractString, level::Int, t::Int;
                             z::Union{Int,AbstractUnitRange{Int},Nothing} = nothing,
                             x::Union{AbstractUnitRange{Int},Nothing} = nothing,
                             y::Union{AbstractUnitRange{Int},Nothing} = nothing)
    st, ours = label_edits_for(label_zp, value_name)
    (ours && !isempty(st.runs)) || return vol
    lvls = store_pyramid_levels(label_zp)
    shape = lvls[level + 1].shape
    # the block's corner, clamped exactly as `read_slab` clamps it: an axis the mask lacks reads as one pixel
    dims = axis_dims(read_ngff_axes(Cecelia.series_base(label_zp)), length(shape))
    len(a) = haskey(dims, a) ? shape[end - dims[a] + 1] : 1
    corner(r, a) = r === nothing ? 0 : clamp(first(r), 0, len(a) - 1)
    x0, y0, z0 = corner(x, "x"), corner(y, "y"), corner(z, "z")
    haskey(dims, "t") || (t = 0)
    any(haskey(st.runs, (t, z0 + k - 1)) for k in 1:size(vol, 3)) || return vol
    out = Array{UInt32}(vol)
    for k in 1:size(out, 3)
        runs = get(st.runs, (t, z0 + k - 1), nothing)
        runs === nothing || apply_label_edits!(view(out, :, :, k), runs; x0, y0, stride = 2^level)
    end
    out
end

# The mask as shown, one block of one level-0 plane inside the image, always (x, y) UInt32.
function _shown_labels(s, st::Union{LabelEditState,Nothing}, t::Int, z::Int, x::AbstractUnitRange{Int},
                       y::AbstractUnitRange{Int})::Matrix{UInt32}
    vol, _, _, _ = read_slab(s.arr, s.caxes, t, 0; z, x, y)
    runs = st === nothing ? LabelEditRun[] : get(st.runs, (t, z), LabelEditRun[])
    apply_label_edits!(Matrix{UInt32}(vol), runs; x0 = first(x), y0 = first(y))
end

# A mask store opened once for a whole action, with its level-0 dims and chunk size in pixels.
function _open_mask(label_zp::AbstractString)
    arr, caxes = open_level0(label_zp)
    dims = axis_dims(caxes, ndims(arr))
    len(a) = haskey(dims, a) ? size(arr, dims[a]) : 1
    cs = arr.metadata.chunks
    (; arr, caxes, nx = len("x"), ny = len("y"), nz = len("z"), nt = len("t"),
       cx = cs[dims["x"]], cy = cs[dims["y"]])
end

# Every (z, x range, y range) block of a timepoint, chunk-aligned, so a big plane is never read whole.
_mask_blocks(s) = [(z, x0:min(x0 + s.cx, s.nx) - 1, y0:min(y0 + s.cy, s.ny) - 1)
                   for z in 0:s.nz-1 for y0 in 0:s.cy:s.ny-1 for x0 in 0:s.cx:s.nx-1]

"""The highest id anywhere in a mask store."""
function _mask_max_id(s)::Int
    blocks = [(t, b...) for t in 0:s.nt-1 for b in _mask_blocks(s)]
    tops = zeros(Int, length(blocks))
    Threads.@threads for i in eachindex(blocks)
        t, z, x, y = blocks[i]
        vol, _, _, _ = read_slab(s.arr, s.caxes, t, 0; z, x, y)
        tops[i] = Int(maximum(vol))
    end
    maximum(tops; init = 0)
end

"""Where cells `ids` are at timepoint `t`, as shown: plane → row runs with `before` = the id."""
function _find_cells(s, st::Union{LabelEditState,Nothing}, t::Int, ids)::Dict{Int,Vector{LabelEditRun}}
    want = Set(UInt32.(ids))
    blocks = _mask_blocks(s)
    found = Vector{Vector{LabelEditRun}}(undef, length(blocks))
    Threads.@threads for i in eachindex(blocks)
        z, x, y = blocks[i]
        m = _shown_labels(s, st, t, z, x, y)
        found[i] = label_edit_runs([v in want ? v : UInt32(0) for v in m], zeros(UInt32, size(m));
                                   x0 = first(x), y0 = first(y))
    end
    out = Dict{Int,Vector{LabelEditRun}}()
    for (i, runs) in enumerate(found)
        isempty(runs) || append!(get!(() -> LabelEditRun[], out, blocks[i][1]), runs)
    end
    out
end

# ── The routes ────────────────────────────────────────────────────────────────

# Why this segmentation can't be edited, or `nothing`.
function _label_edit_block(img::CciaImage, vn::AbstractString)
    haskey(img.label_props, vn) || return "'$vn' has not been measured yet. Measure it first."
    nothing
end

# What the Edit panel shows. `foreign`: edits are waiting that were drawn on a mask since replaced. `updateWith`: the
# task that writes the waiting edits.
function _label_edit_status(img::CciaImage, vn::AbstractString, zp::AbstractString)
    st, ours = label_edits_for(zp, vn)
    live = ours && st !== nothing
    (; valueName = vn, seq = st === nothing ? 0 : st.seq, logId = st === nothing ? nothing : st.id,
       pending = live ? length(st.edits) : 0,
       undo = live && !isempty(st.edits) ? last(st.edits).kind : nothing,
       redo = live && !isempty(st.undone) ? last(st.undone).kind : nothing,
       foreign = st !== nothing && !ours && !isempty(st.edits) ? length(st.edits) : 0,
       alsoMasks = first.(img_label_files(img, vn)), blocked = _label_edit_block(img, vn), updating = edits_being_written(img, vn),
       updateWith = !live || isempty(st.edits) ? nothing : any(e -> !isempty(e.planes), st.edits) ? UPDATE_MEASURES_FUN : UPDATE_TRACKS_FUN,
       tracks = _track_edit_status(img, vn, zp, live ? st : nothing))
end

function _label_edit_target(pu::AbstractString, iu::AbstractString, vn::AbstractString)
    img, err = _gating_image(pu, iu)
    err === nothing || return (nothing, nothing, err)
    finish_label_updates!(img)          # a swap a kill cut short may have left no mask
    zp, lerr = label_store_path(pu, iu, vn)
    zp === nothing && return (nothing, nothing, (404, JSON3.write((; error = lerr))))
    (img, String(zp), nothing)
end

"""
    GET /api/labels/edits?projectUid=…&imageUid=…&valueName=…

The edit log's state for one mask: `{valueName, seq, logId, pending, undo, redo, foreign, alsoMasks, blocked,
updating, tracks, measured}`. `tracks`: `{pending, stale, blocked}`, how many of the edits change tracks, how many
of those were made on other tracks (`track_retire`), and why tracks can't be edited now. `alsoMasks`: its `nuc` / `halo` masks, which follow on *Update measures*. `updating`: a task is writing this mask, so edits are refused. `measured`: the settings
its table was last measured with, which *Update measures* uses again; `null` = not on record, and then
`tableIntensity` says whether the table holds means or medians.
"""
function api_label_edits_get(req::HTTP.Request)
    q = HTTP.queryparams(HTTP.URI(req.target))
    vn = get(q, "valueName", "")
    img, zp, err = _label_edit_target(get(q, "projectUid", ""), get(q, "imageUid", ""), vn)
    err === nothing || return err
    measured, table = last_measure_settings(img, vn), img_label_props_path(img, vn)
    kind = measured !== nothing || !isfile(table) ? nothing : table_intensity_measure(label_props(table))
    200, JSON3.write(merge(_label_edit_status(img, vn, zp), (; measured, tableIntensity = kind,
        trackMeasured = last_track_measure_settings(img, vn))))
end

"""
    GET /api/labels/edits/cell?projectUid=…&imageUid=…&valueName=…&t=…&id=… (or &z=…&x=…&y=…)

Where one cell is at a timepoint, as shown: `{cell, planes: [{z, runs: [[x, y, length], …]}, …]}`, in
level-0 pixels. By id, or the cell under a pixel (`cell` 0 and no planes: background).
"""
function api_label_edits_cell(req::HTTP.Request)
    q = HTTP.queryparams(HTTP.URI(req.target))
    vn = get(q, "valueName", "")
    img, zp, err = _label_edit_target(get(q, "projectUid", ""), get(q, "imageUid", ""), vn)
    err === nothing || return err
    num(k) = tryparse(Int, get(q, k, ""))
    s = _open_mask(zp)
    st, ours = label_edits_for(zp, vn)
    st = ours ? st : nothing
    t = s.nt == 1 ? 0 : something(num("t"), 0)
    0 <= t < s.nt || return 422, JSON3.write((; error = "Timepoint $t is outside this mask"))
    id = num("id")
    if id === nothing
        x, y, z = num("x"), num("y"), s.nz == 1 ? 0 : something(num("z"), 0)
        (x !== nothing && y !== nothing && 0 <= x < s.nx && 0 <= y < s.ny && 0 <= z < s.nz) ||
            return 422, JSON3.write((; error = "That pixel is outside this mask"))
        id = Int(only(_shown_labels(s, st, t, z, x:x, y:y)))
    end
    found = id > 0 ? _find_cells(s, st, t, [id]) : Dict{Int,Vector{LabelEditRun}}()
    200, JSON3.write((; cell = id, planes = [(; z, runs = [(r.x, r.y, r.len) for r in found[z]])
                                             for z in sort!(collect(keys(found)))]))
end

"""
    POST /api/labels/edits
    { projectUid, imageUid, valueName, action, seq, … }

One edit on a mask, saved to its log. `seq` is the number the client last saw; a log that has moved on
answers 409 with the current state, so two windows can't edit over each other. Actions:

- `draw` `{t, z, points: [[x, y], …], selected?, keepNeighbours?, trackId?}` — a closed outline in level-0 pixels.
  With `trackId` a new cell joins that track; `joined: false` when it has a cell in this frame, or can't be edited
- `paint` `{t, z, points, size, selected?, keepNeighbours?}` — a round brush `size` pixels across along
  `points`, onto the selected cell or a new one
- `erase` `{t, z, points, size, ids?}` — the same brush, on those cells only, or on any
- `split` `{t, z, points: [a, b], selected?}` — along a line, on every plane at `t`: the selected cell, or the
  one most under the line. The smaller part gets a new id, `cell`; `from` is the cell cut
- `fill` `{t, selected, keepNeighbours?}` — the planes missing between those the cell is on
- `merge` `{t, ids, into}` / `delete` `{t, ids}` — every plane of those cells at `t`
- `track_link`, `track_give_back`, `track_break`, `track_points_remove`, `track_remove`, `track_start`, `track_add`,
  `track_retire`: `_track_action!`.
  These, and `draw` with `trackId`, send `trackStamp`, the state's `tracks.stamp`: 409 when the tracks are others now
- `undo` / `redo`
- `open` `{t, z}` — before the first edit: starts the log, which reads the whole mask once
- `discard` — set aside edits drawn on a mask since replaced (`foreign`)

→ the GET state plus `{outcome, cell}`, after a split also `from`; 422 with `error` when there is nothing to do.
"""
function api_label_edits_post(body_bytes::Vector{UInt8})
    raw = _parse_body(body_bytes)
    raw isa AbstractDict || return raw isa Tuple ? raw : (400, JSON3.write((; error = "Invalid JSON body")))
    body = Dict{String,Any}(String(k) => v for (k, v) in raw)
    vn = _wstr(body, "valueName")
    img, zp, err = _label_edit_target(_wstr(body, "projectUid"), _wstr(body, "imageUid"), vn)
    err === nothing || return err
    why = something(_label_edit_block(img, vn), _mask_version_problem(zp, vn, body), Some(nothing))
    why === nothing || return 422, JSON3.write((; error = why))
    busy = (; error = "A task is working on '$vn'. Wait for it to finish.")
    lock(_LABEL_EDIT_ACTION_LOCK) do
        st0, ours0 = label_edits_for(zp, vn)
        if _to_int(get(body, "seq", -1)) != (st0 === nothing ? 0 : st0.seq)
            return 409, JSON3.write((; error = "This mask was edited in another window",
                                     state = _label_edit_status(img, vn, zp)))
        end
        edits_being_written(img, vn) && return 422, JSON3.write(busy)
        isdir(zp) || return 404, JSON3.write((; error = "'$vn' was renamed or deleted"))
        if _names_tracks(body, _wstr(body, "action")) && _tracks_moved(img, vn, ours0 ? st0 : nothing, body)
            return _tracks_moved_answer(img, vn, zp)
        end
        try
            res = _label_edit!(img, zp, vn, st0, ours0, body)
            # a task that started meanwhile counted no pending edits: take this one back. One that starts
            # from here on reads it with the rest.
            if edits_being_written(img, vn) && _take_back!(img._dir, zp, vn, _wstr(body, "action"))
                return 409, JSON3.write((; busy..., state = _label_edit_status(img, vn, zp)))
            end
            # the same for a run that replaces the tracks, when the edit just saved changes any
            if _last_edit_is_track(zp, vn) && track_task_running(img, vn) && _take_back!(img._dir, zp, vn, _wstr(body, "action"))
                return 409, JSON3.write((; error = _tracks_busy(vn), state = _label_edit_status(img, vn, zp)))
            end
            now = _label_edit_status(img, vn, zp)
            # every other window showing this mask draws it again
            now.seq == (st0 === nothing ? 0 : st0.seq) || broadcast_ws(Dict{String,Any}("type" => "labels:edited",
                "projectUid" => _wstr(body, "projectUid"), "imageUid" => _wstr(body, "imageUid"),
                (String(k) => v for (k, v) in pairs(now))...))
            200, JSON3.write(merge(now, res))
        catch e
            e isa ArgumentError || rethrow()
            e.msg == _TRACKS_MOVED && return _tracks_moved_answer(img, vn, zp)
            422, JSON3.write((; error = e.msg))
        end
    end
end

# Undo the edit just logged; false for an action that added none. An `undo` stays: a task that started
# after it counted one edit fewer, and is right to go on.
function _take_back!(dir, zp, vn, action)::Bool
    action == "redo" || action in Cecelia.LABEL_EDIT_KINDS || action in TRACK_EDIT_KINDS || return false
    st, ours = label_edits_for(zp, vn)
    ours && step_label_edits!(dir, vn, st, :undo; by = active_profile_name()) !== nothing
end

# Start the log of the mask on disk now. Its highest id and its fingerprint must be of the same mask. The
# ids of its nucleus mask count too: an imported one may hold ids of its own, and a new cell under one of
# those would get its measures.
function _start_log!(img, zp, vn; seq::Int, by)
    rev = store_rev(zp)
    max_id = maximum(p -> _mask_max_id(_open_mask(p)), [zp; last.(img_label_files(img, vn))])
    start_label_edits!(img._dir, vn, zp; rev, max_id, seq, by)
end

# Run one action under the lock; returns `(; outcome, cell)`. `ArgumentError` carries a message for the user.
function _label_edit!(img, zp, vn, st, ours, body)
    dir = img._dir
    refuse(msg) = throw(ArgumentError(msg))
    action = _wstr(body, "action")
    by = active_profile_name()
    if st !== nothing && !ours && !isempty(st.edits)
        action == "discard" || refuse("This mask was replaced after $(length(st.edits)) edit(s) were drawn")
        path = label_edits_path(dir, vn)
        # set aside, not deleted: hand work
        mv(path, joinpath(dirname(path), "discarded_$(vn)_$(st.id).jsonl"))
        _start_log!(img, zp, vn; seq = st.seq + 1, by)
        return (; outcome = "discarded", cell = 0)
    end
    if action == "redo" && ours && !isempty(st.undone) && last(st.undone).track !== nothing && track_task_running(img, vn)
        refuse(_tracks_busy(vn))
    end
    action == "track_retire" && return _retire_tracks!(img, zp, vn, ours ? st : nothing, by)
    if action in ("undo", "redo")
        e = ours ? step_label_edits!(dir, vn, st, Symbol(action); by) : nothing
        e === nothing && refuse("Nothing to $action")
        return (; outcome = action, cell = e.cell)
    end
    action == "open" || action in Cecelia.LABEL_EDIT_KINDS || action in TRACK_EDIT_KINDS || refuse("Unknown action '$action'")
    if action in TRACK_EDIT_KINDS
        why = _track_edit_block(img, vn, zp, ours ? st : nothing; look = true)
        why === nothing || refuse(why)
    end

    s = _open_mask(zp)
    t = s.nt == 1 ? 0 : _to_int(get(body, "t", 0))
    0 <= t < s.nt || refuse("Timepoint $t is outside this mask")
    cell, planes, outcome, more, ids = nothing, nothing, action, (;), Int[]
    if !ours                       # no log yet, or an empty one from a mask since replaced
        # counted from the clock: a mask deleted and made again must not reuse a number a browser has cached
        _start_log!(img, zp, vn; seq = st === nothing ? floor(Int, time()) : st.seq, by)
        st, _ = label_edits_for(zp, vn)
    end
    if action == "open"
        # a stroke worked out and thrown away: the first real one doesn't wait for the code to compile
        warm = merge(body, Dict{String,Any}("points" => [[0, 0], [1, 0], [1, 1], [0, 1]], "selected" => 0,
                                            "size" => 1, "keepNeighbours" => false))
        _draw_edit(s, st, t, warm); _brush_edit(s, st, t, warm, "paint")
        _table_on_mask(img, vn, zp; look = true)      # so `tracks.blocked` is right before the first click
        return (; outcome = "open", cell = 0)
    end
    action in TRACK_EDIT_KINDS && return _track_action!(img, zp, vn, st, body, action, by)
    if action == "draw"
        cell, planes, outcome = _draw_edit(s, st, t, body)
    elseif action in ("paint", "erase")
        cell, planes, outcome = _brush_edit(s, st, t, body, action)
    elseif action == "split"
        cell, planes, from = _split_edit(s, st, t, body)
        more = (; from)
    elseif action == "fill"
        cell, planes, outcome = _fill_edit(s, st, t, body)
    else
        ids = _edit_ids(body)
        into = action == "merge" ? _to_int(get(body, "into", 0)) : 0
        action == "merge" && !(length(ids) >= 2 && into in ids) &&
            refuse("Select at least two cells to merge")
        isempty(ids) && refuse("Select a cell first")
        asked = length(ids)
        found = _find_cells(s, st, t, ids)
        here = Set(Int(r.before) for rs in values(found) for r in rs)
        filter!(in(here), ids)       # one of several may be gone: undone, or erased whole
        isempty(ids) && refuse(asked == 1 ? "That cell is not at this timepoint" : "Those cells are not at this timepoint")
        action == "merge" && length(ids) < 2 && refuse("Only one of those cells is at this timepoint")
        action == "merge" && !(into in ids) && (into = first(ids))
        planes = [z => [LabelEditRun(r.x, r.y, r.len, r.before, UInt32(into)) for r in found[z]
                        if r.before != into] for z in sort!(collect(keys(found)))]
        planes = filter(p -> !isempty(last(p)), planes)
        cell = into
    end
    track = nothing
    gone = action in ("merge", "delete") ? filter(!=(cell), ids) : action == "split" ? Int[] : _cells_gone(s, st, t, cell, planes)
    if action == "draw" && cell == st.next_id && _to_int(something(get(body, "trackId", nothing), 0)) > 0
        track = _draw_into_track(img, zp, vn, st, _to_int(body["trackId"]), _wstr(body, "trackStamp"),
                                 LabelEdit(st.seq + 1, action, t, cell, planes, gone, true, nothing))
        more = (; joined = track !== nothing)
    end
    append_label_edit!(dir, vn, st; kind = action, t, cell, planes, gone, track, by)
    (; outcome, cell, more...)
end

# The cells that have no pixel left at `t` after `planes`: those other than `cell` that lose as many as they have.
function _cells_gone(s, st, t::Int, cell::Integer, planes)::Vector{Int}
    lost = Dict{Int,Int}()
    for (_, rs) in planes, r in rs
        r.before in (0, cell) || (lost[Int(r.before)] = get(lost, Int(r.before), 0) + r.len)
    end
    isempty(lost) && return Int[]
    has = Dict{Int,Int}()
    for rs in values(_find_cells(s, st, t, collect(keys(lost)))), r in rs
        has[Int(r.before)] = get(has, Int(r.before), 0) + r.len
    end
    sort!([id for (id, n) in lost if n == get(has, id, 0)])
end

_edit_ids(body) = unique(Int[_to_int(i) for i in something(get(body, "ids", nothing), Any[]) if _to_int(i) > 0])
_edit_selected(body) = max(_to_int(something(get(body, "selected", nothing), 0)), 0)

# The plane a stroke is on, and its points.
function _edit_stroke(s, body)
    z = s.nz == 1 ? 0 : _to_int(get(body, "z", 0))
    0 <= z < s.nz || throw(ArgumentError("Plane $z is outside this mask"))
    raw = get(body, "points", nothing)
    raw isa AbstractVector && all(p -> p isa AbstractVector && length(p) == 2 && all(v -> v isa Real, p), raw) ||
        throw(ArgumentError("Outline is not a list of points"))
    z, Tuple{Float64,Float64}[(Float64(p[1]), Float64(p[2])) for p in raw]
end

# Paint and Erase: the brush's pixels on this plane.
function _brush_edit(s, st, t::Int, body, action)
    refuse(msg) = throw(ArgumentError(msg))
    z, pts = _edit_stroke(s, body)
    size = get(body, "size", nothing)
    size isa Real && 0 < size <= 1000 || refuse("Brush size is out of range")
    shape = rasterise_brush(pts, size, s.nx, s.ny)
    shape === nothing && refuse("That stroke is outside the image")
    before = _shown_labels(s, st, t, z, range(shape.x0; length = Base.size(shape.mask, 1)),
                           range(shape.y0; length = Base.size(shape.mask, 2)))
    if action == "erase"
        cell, after = 0, erase_label(before, shape.mask, _edit_ids(body))
    else
        sel = _edit_selected(body)
        sel == 0 || !isempty(_find_cells(s, st, t, [sel])) || refuse("Cell $sel is not at this timepoint")
        cell  = sel > 0 ? sel : st.next_id
        after = paint_label(before, shape.mask, cell; keep_neighbours = get(body, "keepNeighbours", true) !== false)
    end
    cell, [z => label_edit_runs(before, after; x0 = shape.x0, y0 = shape.y0)],
        action == "paint" && cell == st.next_id ? "new" : action
end

# Fill planes between: the cell's shape on every plane missing between two it is on. Those stay as they are.
function _fill_edit(s, st, t::Int, body)
    refuse(msg) = throw(ArgumentError(msg))
    cell = _edit_selected(body)
    cell > 0 || refuse("Select a cell first")
    found = _find_cells(s, st, t, [cell])
    isempty(found) && refuse("Cell $cell is not at this timepoint")
    zs = sort!(collect(keys(found)))
    any(diff(zs) .> 1) || refuse("No plane is missing between those the cell is on")
    keep_neighbours = get(body, "keepNeighbours", true) !== false
    planes, covered = Pair{Int,Vector{LabelEditRun}}[], false
    for (za, zb) in zip(zs, zs[2:end]), z in za+1:zb-1
        shape = interpolate_shape(_runs_shape(found[za]), _runs_shape(found[zb]), (z - za) / (zb - za))
        before = _shown_labels(s, st, t, z, range(shape.x0; length = size(shape.mask, 1)),
                               range(shape.y0; length = size(shape.mask, 2)))
        # a plane where other cells are all over the shape is left out
        after = [shape.mask[i] && (before[i] == 0 || !keep_neighbours) ? UInt32(cell) : before[i] for i in CartesianIndices(before)]
        after == before ? (covered = true) :
            push!(planes, z => label_edit_runs(before, after; x0 = shape.x0, y0 = shape.y0))
    end
    isempty(planes) && refuse("Other cells are in the way on the planes between")
    cell, planes, covered ? "fill_part" : "fill"
end

# A cell on one plane as a mask in its own window.
function _runs_shape(runs)
    x0, x1 = minimum(r -> r.x, runs), maximum(r -> r.x + r.len - 1, runs)
    y0, y1 = extrema(r -> r.y, runs)
    mask = falses(x1 - x0 + 1, y1 - y0 + 1)
    for r in runs; mask[(r.x - x0 + 1):(r.x - x0 + r.len), r.y - y0 + 1] .= true; end
    (; x0, y0, mask)
end

# The Split tool: which cell the line cuts, and the part that becomes a new cell, on every plane.
function _split_edit(s, st, t::Int, body)
    refuse(msg) = throw(ArgumentError(msg))
    z, pts = _edit_stroke(s, body)
    (length(pts) == 2 && all(p -> all(isfinite, p), pts) && pts[1] != pts[2]) || refuse("Drag a line across a cell")
    a, b = pts
    cell = _edit_selected(body)
    if cell == 0
        line = rasterise_brush(pts, 1, s.nx, s.ny)
        line === nothing && refuse("Drag a line across a cell")
        under = _shown_labels(s, st, t, z, range(line.x0; length = size(line.mask, 1)),
                              range(line.y0; length = size(line.mask, 2)))[line.mask]
        ids = sort!(unique(filter(!=(0), under)))
        isempty(ids) && refuse("Drag a line across a cell")
        cell = Int(ids[argmax([count(==(i), under) for i in ids])])
    end
    found = _find_cells(s, st, t, [cell])
    isempty(found) && refuse("Cell $cell is not at this timepoint")
    zs, all_runs = sort!(collect(keys(found))), collect(Iterators.flatten(values(found)))
    z0 = first(zs)
    x0, x1 = minimum(r -> r.x, all_runs), maximum(r -> r.x + r.len - 1, all_runs)
    y0, y1 = extrema(r -> r.y, all_runs)
    vol = falses(x1 - x0 + 1, y1 - y0 + 1, last(zs) - z0 + 1)
    for k in zs, r in found[k]
        vol[(r.x - x0 + 1):(r.x - x0 + r.len), r.y - y0 + 1, k - z0 + 1] .= true
    end
    part = split_label(vol, a .- (x0, y0), b .- (x0, y0), z - z0 + 1)
    part === nothing && refuse("Drag the line across cell $cell")
    as(id, k) = UInt32(id) .* part[:, :, k - z0 + 1]
    planes = [k => label_edit_runs(as(cell, k), as(st.next_id, k); x0, y0)
              for k in zs if any(view(part, :, :, k - z0 + 1))]
    st.next_id, planes, cell
end

# The Draw tool: which cell the outline belongs to, and the pixels it changes.
function _draw_edit(s, st, t::Int, body)
    refuse(msg) = throw(ArgumentError(msg))
    z, pts = _edit_stroke(s, body)
    shape = rasterise_outline(pts, s.nx, s.ny)
    shape === nothing && refuse("That outline is too small or outside the image")

    sel = _edit_selected(body)
    found = sel > 0 ? _find_cells(s, st, t, [sel]) : Dict{Int,Vector{LabelEditRun}}()
    on = sort!(collect(keys(found)); by = k -> (abs(k - z), k))
    ref = isempty(on) ? LabelEditRun[] : found[first(on)]        # the cell here, or on its nearest plane
    # one window that holds the drawn shape and that reference
    x0 = minimum(r -> r.x, ref; init = shape.x0)
    y0 = minimum(r -> r.y, ref; init = shape.y0)
    x1 = maximum(r -> r.x + r.len - 1, ref; init = shape.x0 + size(shape.mask, 1) - 1)
    y1 = maximum(r -> r.y, ref; init = shape.y0 + size(shape.mask, 2) - 1)
    drawn = falses(x1 - x0 + 1, y1 - y0 + 1)
    drawn[(shape.x0 - x0) .+ axes(shape.mask, 1), (shape.y0 - y0) .+ axes(shape.mask, 2)] = shape.mask
    nearby = nothing
    if !isempty(ref) && first(on) != z
        nearby = falses(size(drawn))
        for r in ref
            nearby[(r.x - x0 + 1):(r.x - x0 + r.len), r.y - y0 + 1] .= true
        end
    end
    before = _shown_labels(s, st, t, z, x0:x1, y0:y1)
    d = draw_label(before, drawn, sel, nearby, st.next_id;
                   keep_neighbours = get(body, "keepNeighbours", true) !== false)
    d.cell, [z => label_edit_runs(before, d.after; x0, y0)], d.outcome
end
