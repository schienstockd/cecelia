# ── track_correction — manual track edits as pure ops over the cell table ────────
#
# The engine behind `tracking.correct` (docs/todo/CORRECTION_PLAN.md, P1). A track correction is an
# `obs` rewrite and nothing else: it moves cells between `track_id`s. It never touches `X`/`var`, so
# the cell table needs no re-measure — only `tracking.track_measures` has to run again, and that
# rebuilds every track from `obs.track_id` alone (`track_measures.jl:185`), which is what makes this
# half of correction cheap and independently shippable.
#
# Ports R `trackHelpers.R:436-484` (`tracks.points.rm/add`, `tracks.rm`, `tracks.join`) with three
# deliberate changes, all recorded in CORRECTION_PLAN.md:
#
#   1. `track.split` is new — the obvious complement to join, absent from old R.
#   2. A join CONSUMES the second track. Old R re-assigned only B's non-overlapping timepoints, which
#      left B alive as a remnant of whatever overlapped. Here an overlap is REJECTED instead (see
#      `_join_tracks`) — two tracks that coexist at one timepoint are not one cell, and silently
#      picking a winner is a guess the user should make.
#   3. Lineage and `cell_id` are maintained, not left stale. Old R only ever wrote `track_id`.
#
# EVERYTHING HERE IS PURE. Ops take a label-keyed DataFrame and mutate it in place; nothing reads or
# writes a file. That is what lets the whole op set be unit-tested without a fixture, and it is why
# the interactive (uncommitted) staging in the API can run the same ops as the task — one engine, no
# second implementation of "what a join means".

using DataFrames: DataFrame, nrow, eachrow
using Statistics: mean, median, quantile

# The obs columns a correction owns. `track_id` is the assignment; the rest are btrack's lineage
# output, which becomes wrong the moment cells move between tracks.
#
# Byte-for-byte convention, verified against a real tracked image
# (`zolIMa/1/fXgbTl/labelProps/memTom.h5ad`, 374 tracks): all six are **float64** (`add_obs` writes
# Float64 only — `label_props.jl:685`), and for a track with no parent
# `track_parent == track_root == track_id`, `track_generation == 0`. A root's parent is ITSELF, not
# `NaN` — do not "clear" a parent to make a root.
const TRACK_LINEAGE_OBS = ["track_parent", "track_root", "track_state", "track_generation", "cell_id"]
const TRACK_CORRECTION_OBS = vcat(["track_id"], TRACK_LINEAGE_OBS)

# Which tracking run authored a cell's track — a pop UID or `whole_seg` (MULTI_POP_TRACKING_PLAN.md
# Decision 1). Not lineage (a categorical string column, written through `write_categorical_obs`, not
# `add_obs`), but it follows the track like lineage does: a cell that JOINS a track (points.add to an
# existing track, track.join) adopts that track's source, so a later re-track of that source deletes
# it with the rest of the track instead of leaving it behind as an unowned 1-cell track.
const TRACK_SOURCE_OBS = "track_source"

# `track_state` is btrack's object label and is NOT derived from the track's identity — Cecelia sets none,
# so it is always 5 (btrack's null) and carries no lineage meaning. A correction therefore
# leaves it alone. Writing NaN over it (an earlier draft of the plan) would invent a value rather
# than repair one.
const _TRACK_STATE_COL = "track_state"

# Cells carrying no track. `add_obs` writes NaN for any label absent from the staged frame
# (`label_props.jl:679`), and `track_measures` already skips NaN track ids (`:213`), so NaN is the
# established "untracked" value on both sides — a correction WRITES that one, never 0 or -1.
#
# A non-positive id is untracked too, on READ. btrack numbers tracks from 1 and `track_props` has
# always filtered `track_id > 0`, so a 0 in a cell table is a legacy/foreign "no track" marker, not
# track number zero. Accepting it here would let one polyline stitch together every untracked cell in
# the image — a picture that looks like a track and is not one. This predicate is the codebase's ONE
# answer to "is this cell tracked"; `track_props` states the same rule in its own filter.
_is_untracked(v) = !(v isa Real) || isnan(v) || v <= 0

"""
    track_ids_present(df) -> Vector{Int}

Sorted distinct tracked ids in `df` (NaN/untracked excluded).
"""
function track_ids_present(df::DataFrame)::Vector{Int}
    "track_id" in names(df) || return Int[]
    sort!(collect(_track_id_set(df.track_id)))
end
# The loops over every row take the columns as arguments: a DataFrame does not know their types.
function _track_id_set(tids)::Set{Int}
    ids = Set{Int}()
    for v in tids
        _is_untracked(v) || push!(ids, Int(round(Float64(v))))
    end
    ids
end

"""
    next_track_id(df) -> Int

The id a newly created track takes: `max(track_id) + 1`, ignoring untracked cells (old R's
`max(popDT\$track_id, na.rm = TRUE) + 1`, `trackHelpers.R:455`). Recomputed per op, so several
allocating ops in one batch cannot collide. `1` when nothing is tracked yet.
"""
function next_track_id(df::DataFrame)::Int
    ids = track_ids_present(df)
    isempty(ids) ? 1 : maximum(ids) + 1
end

# Row indices of the cells belonging to `track_id`.
_rows_of_track(df::DataFrame, tid::Integer) =
    findall(v -> !_is_untracked(v) && Int(round(Float64(v))) == Int(tid), df.track_id)

# Row indices of the given labels. Labels absent from `df` are IGNORED rather than an error: a
# selection made in napari can name a label the current population scope no longer contains, and
# dropping it is the same forgiving behaviour as old R's `label %in% labelIDs`.
_rows_of_labels(df::DataFrame, labels) =
    (want = Set(Int(round(Float64(x))) for x in labels); findall(l -> Int(round(Float64(l))) in want, df.label))

# ── The ops ──────────────────────────────────────────────────────────────────────
#
# Each returns a short human-readable summary of what it did, which becomes the journal entry's
# rendered line and the edit-history row. An op that cannot be applied THROWS with an actionable
# message — the task turns that into a failed run rather than a silently partial correction.

"""Untrack the given cells (`track_id := NaN`). R `tracks.points.rm`."""
function _remove_points!(df::DataFrame, labels)::String
    rows = _rows_of_labels(df, labels)
    isempty(rows) && return "no matching cells"
    before = track_ids_present(df)
    _untrack_rows!(df, rows)
    _move_daughters!(df, _emptied(before, df, 0))
    "untracked $(length(rows)) cell(s)"
end

"""
Assign the given cells to a track. With no `track_id`, allocates a new one (R `tracks.points.add`).

Rejects a cell whose timepoint the target track already occupies — the same rule as `_join_tracks`,
for the same reason: a track cannot be in two places at one time, and picking a winner is a guess.
"""
function _add_points!(df::DataFrame, labels, tid::Union{Nothing,Integer})::String
    rows = _rows_of_labels(df, labels)
    isempty(rows) && return "no matching cells"
    target = isnothing(tid) ? next_track_id(df) : Int(tid)

    # times the target already holds, excluding the cells being moved INTO it
    moving = Set(rows)
    prior = [r for r in _rows_of_track(df, target) if !(r in moving)]
    held = Set{Float64}(Float64(df[r, :centroid_t]) for r in prior)
    clash = sort!(unique(Float64[df[r, :centroid_t] for r in rows if Float64(df[r, :centroid_t]) in held]))
    isempty(clash) || error("track $target already has a cell at timepoint(s) " *
                            join(Int.(clash), ", ") * " — untrack the duplicate first")

    before = track_ids_present(df)
    for r in rows
        df[r, :track_id] = Float64(target)
    end
    # A track with no PRIOR cells is new (whether the id was allocated here or named by the caller),
    # so it becomes a root. One that already existed keeps the lineage it has and the added cells
    # adopt it — resetting the target to root here would silently orphan a track that has a real
    # parent just because the user attached one more cell to it.
    if isempty(prior)
        _reset_lineage_to_root!(df, target)
        _give_source!(df, rows, _only_source(df))
    else
        _copy_lineage_from!(df, target, rows)
    end
    _move_daughters!(df, _emptied(before, df, target))
    "added $(length(rows)) cell(s) to track $target"
end

"""Untrack every cell of the given tracks. R `tracks.rm`."""
function _remove_tracks!(df::DataFrame, tids)::String
    n = 0
    for tid in tids
        rows = _rows_of_track(df, Int(round(Float64(tid))))
        _untrack_rows!(df, rows)
        n += length(rows)
    end
    _move_daughters!(df, Dict(Int(round(Float64(tid))) => 0 for tid in tids))
    "removed $(length(collect(tids))) track(s), untracking $n cell(s)"
end

"""
Join track `b` into track `a` — every cell of `b` becomes part of `a`, and `b` ceases to exist.

**Rejects a temporal overlap.** Old R re-assigned only B's non-overlapping timepoints
(`trackHelpers.R:475-485`), which left the overlapping cells on `track_id == B` — so "join" quietly
produced a third, shorter track. Consuming the overlap instead would give `a` two cells at one
timepoint, which makes every `dt` in `track_measures` zero and its speeds infinite. Neither is
acceptable, and choosing which duplicate detection is real is the user's call, not ours.

Lineage follows `a`: a joined track keeps A's parent/root/generation (CORRECTION_PLAN.md 4c). This
matters because `_track_lineage` (`track_measures.jl:267`) takes a track's lineage from its FIRST
cell by time, so without this the join would silently adopt whichever track happened to start first.
"""
function _join_tracks!(df::DataFrame, a::Integer, b::Integer)::String
    a, b = Int(a), Int(b)
    a == b && error("cannot join track $a to itself")
    rows_a, rows_b = _rows_of_track(df, a), _rows_of_track(df, b)
    isempty(rows_a) && error("track $a has no cells")
    isempty(rows_b) && error("track $b has no cells")

    t_a = Set{Float64}(Float64(df[r, :centroid_t]) for r in rows_a)
    overlap = sort!(unique(Float64[df[r, :centroid_t] for r in rows_b
                                   if Float64(df[r, :centroid_t]) in t_a]))
    isempty(overlap) || error("tracks $a and $b both have a cell at timepoint(s) " *
                              join(Int.(overlap), ", ") *
                              " — they cannot be one cell; untrack the duplicates first")

    # a track started by hand in a table of several track sets has no set until it joins one
    TRACK_SOURCE_OBS in names(df) && _give_source!(df, rows_a, df[!, TRACK_SOURCE_OBS][first(rows_b)])
    for r in rows_b
        df[r, :track_id] = Float64(a)
    end
    _copy_lineage_from!(df, a, rows_b)          # B's cells adopt A's lineage
    _move_daughters!(df, Dict(b => a))
    "joined track $b into $a ($(length(rows_b)) cell(s))"
end

"""
Split a track at a timepoint: cells at `at_t` and later become a NEW track; earlier cells keep the
original id. No old-R equivalent — this is new (CORRECTION_PLAN.md Decision 6).

The new fragment becomes a ROOT: `track_parent = track_root = <new id>`, `track_generation = 0`,
which is btrack's own convention for a parentless track (verified on real data — a root's parent is
itself, not NaN).
"""
function _split_track!(df::DataFrame, tid::Integer, at_t::Real)::String
    tid = Int(tid)
    rows = _rows_of_track(df, tid)
    isempty(rows) && error("track $tid has no cells")

    times = Float64[df[r, :centroid_t] for r in rows]
    later = [r for (r, t) in zip(rows, times) if t >= Float64(at_t)]
    (isempty(later) || length(later) == length(rows)) &&
        error("splitting track $tid at t=$(Int(at_t)) would leave one side empty — " *
              "pick a timepoint inside the track (it spans $(Int(minimum(times)))–$(Int(maximum(times)))))")

    new_id = next_track_id(df)
    for r in later
        df[r, :track_id] = Float64(new_id)
    end
    _reset_lineage_to_root!(df, new_id)
    _move_daughters!(df, Dict(tid => new_id); after = at_t)
    "split track $tid at t=$(Int(at_t)) → new track $new_id ($(length(later)) cell(s))"
end

"""
Two tracks trade their cells at `at_t` and later: the fix for two cells that changed places when they
touched. Both ids survive. A track may have no earlier cells (it started at `at_t`), but not both, which
would only exchange two names. The traded cells take the lineage and source of the track they move to, and
daughters born after `at_t` go with them.
"""
function _swap_tracks!(df::DataFrame, a::Integer, b::Integer, at_t::Real)::String
    a, b = Int(a), Int(b)
    a == b && error("cannot swap track $a with itself")
    rows = Dict(id => _rows_of_track(df, id) for id in (a, b))
    ts    = df[!, :centroid_t]
    later = Dict(id => [r for r in rows[id] if Float64(ts[r]) >= Float64(at_t)] for id in (a, b))
    for id in (a, b)
        isempty(rows[id]) && error("track $id has no cells")
        isempty(later[id]) && error("track $id has no cell at or after t=$(Int(at_t)) to swap")
    end
    up = last(_mothers(df))
    for (id, other) in ((a, b), (b, a))
        seen = Set{Int}()
        while haskey(up, id) && !(id in seen)
            push!(seen, id)
            id = up[id]
            id == other && error("tracks $a and $b are mother and daughter — join or split them instead")
        end
    end
    all(length(later[id]) == length(rows[id]) for id in (a, b)) &&
        error("tracks $a and $b both start at or after t=$(Int(at_t)) — nothing to swap")

    for c in ("track_id", TRACK_LINEAGE_OBS..., TRACK_SOURCE_OBS)
        (c != _TRACK_STATE_COL && c in names(df)) || continue
        col = df[!, c]
        va, vb = col[first(rows[a])], col[first(rows[b])]
        col[later[a]] .= vb
        col[later[b]] .= va
    end
    _move_daughters!(df, Dict(a => b, b => a); after = at_t)
    "swapped tracks $a and $b from t=$(Int(at_t)) ($(length(later[a])) and $(length(later[b])) cell(s))"
end

# ── Lineage maintenance ──────────────────────────────────────────────────────────

# An untracked cell has no track identity left, so every lineage column goes with the track_id.
# `track_state` is per-cell and stays (see `_TRACK_STATE_COL`).
function _untrack_rows!(df::DataFrame, rows)
    for r in rows
        df[r, :track_id] = NaN
        for c in TRACK_LINEAGE_OBS
            c == _TRACK_STATE_COL && continue
            c in names(df) && (df[r, Symbol(c)] = NaN)
        end
    end
end

# The one track set of the table; missing when it has several or none.
function _only_source(df::DataFrame)
    TRACK_SOURCE_OBS in names(df) || return missing
    all = unique(skipmissing(df[!, TRACK_SOURCE_OBS]))
    length(all) == 1 ? only(all) : missing
end
# Those of `rows` without a track set belong to `source` now, so tracking again and deleting the set take them too.
function _give_source!(df::DataFrame, rows, source)
    ismissing(source) && return
    col = df[!, TRACK_SOURCE_OBS]
    for r in rows
        ismissing(col[r]) && (col[r] = source)
    end
end

# Make `tid` a root: parent = root = itself, generation 0. Applied to every cell of the track, since
# lineage is constant within a track.
function _reset_lineage_to_root!(df::DataFrame, tid::Integer)
    for r in _rows_of_track(df, Int(tid))
        "track_parent"     in names(df) && (df[r, :track_parent]     = Float64(tid))
        "track_root"       in names(df) && (df[r, :track_root]       = Float64(tid))
        "track_generation" in names(df) && (df[r, :track_generation] = 0.0)
    end
end

# (track → row of its first cell, track → its mother or 0).
_mothers(df::DataFrame) = _mothers(df[!, :track_id], df[!, :centroid_t],
                                   "track_parent" in names(df) ? df[!, :track_parent] : fill(NaN, nrow(df)))
function _mothers(tids, ts, parent)
    born = Dict{Int,Int}()
    for r in eachindex(tids)
        _is_untracked(tids[r]) && continue
        id = Int(tids[r])
        (haskey(born, id) && ts[born[id]] <= ts[r]) || (born[id] = r)
    end
    up = Dict(id => _is_untracked(parent[r]) || parent[r] == id ? 0 : Int(parent[r]) for (id, r) in born)
    born, up
end

# An op took the end of a track, where it divides, to another track: `moves` is mother => new mother, 0 for
# none (the daughter becomes a root). Daughters whose first cell is later than `after` move. Their root and
# generation, and those of every track below them, are then read off the parents again. Called once the op's own
# cells carry their new track.
function _move_daughters!(df::DataFrame, moves::AbstractDict{Int,Int}; after::Real = -Inf)
    (isempty(moves) || !all(in(names(df)), ("track_parent", "track_root", "track_generation"))) && return
    born, up = _mothers(df)
    tids, ts, root, gen = df[!, :track_id], df[!, :centroid_t], df[!, :track_root], df[!, :track_generation]
    moved = Set(id for (id, r) in born if haskey(moves, up[id]) && ts[r] > after)
    for id in moved
        m = moves[up[id]]
        up[id] = haskey(born, m) ? m : 0
    end
    # (root, generation, whether it changed)
    function lineage(id, below = ())
        id in below && error("track $id would be its own ancestor — to join a mother and her daughter, put the mother first")
        up[id] == 0 && id in moved && return (Float64(id), 0.0, true)
        stored = (root[born[id]], gen[born[id]], false)
        haskey(born, up[id]) || return stored             # a root, or a mother no longer in the table
        r, g, changed = lineage(up[id], (below..., id))
        changed || id in moved ? (r, g + 1, true) : stored
    end
    new = Dict(id => (r, g) for (id, (r, g, changed)) in [id => lineage(id) for id in keys(born)] if changed)
    isempty(new) || _write_lineage!(tids, df[!, :track_parent], root, gen, new, Dict(id => up[id] == 0 ? id : up[id] for id in moved))
end
function _write_lineage!(tids, parent, root, gen, new, mother)
    for r in eachindex(tids)
        _is_untracked(tids[r]) && continue
        id = Int(tids[r])
        haskey(new, id) || continue
        haskey(mother, id) && (parent[r] = mother[id])
        root[r], gen[r] = new[id]
    end
end

# The tracks that lost their last cell to an op, for `_move_daughters!`.
_emptied(before, df::DataFrame, to::Int) = Dict(id => to for id in setdiff(before, track_ids_present(df)))

# Copy the lineage of track `src` onto the given rows (used by join: B's cells adopt A's identity,
# and by points.add to an existing track) — and its `track_source` when the table carries one.
function _copy_lineage_from!(df::DataFrame, src::Integer, rows)
    src_rows = _rows_of_track(df, Int(src))
    isempty(src_rows) && return
    ref = first(setdiff(src_rows, rows), 1)
    ref = isempty(ref) ? first(src_rows) : only(ref)
    for c in (TRACK_LINEAGE_OBS..., TRACK_SOURCE_OBS)
        c == _TRACK_STATE_COL && continue
        c in names(df) || continue
        v = df[ref, Symbol(c)]
        for r in rows
            df[r, Symbol(c)] = v
        end
    end
end

"""
    renumber_cell_ids!(df) -> Int

Rewrite `cell_id` as the 1-based rank of each cell WITHIN its track, ordered by time — the exact
definition the tracking task uses (`tracking_utils.py:110`,
`groupby("track_id")["t"].rank(method="first")`). Any join, split or point move invalidates it, so
this runs once after a batch of ops rather than inside each one. Returns the number of cells
renumbered.

This is the column old R left stale on every correction.
"""
function renumber_cell_ids!(df::DataFrame)::Int
    "cell_id" in names(df) || return 0
    n = 0
    for tid in track_ids_present(df)
        rows = _rows_of_track(df, tid)
        order = sortperm(Float64[df[r, :centroid_t] for r in rows])
        for (i, k) in enumerate(order)
            df[rows[k], :cell_id] = Float64(i)
            n += 1
        end
    end
    n
end

# ── Op dispatch + replay ─────────────────────────────────────────────────────────

# One vocabulary for the ops, used by the task param, the journal and (later) the API. JSON-shaped
# so an op round-trips through all three unchanged — the journal is literally the ops that ran.
const TRACK_OP_KINDS = ("points.remove", "points.add", "track.remove", "track.join", "track.split",
                        "track.swap")

_op_labels(op) = get(op, "labels", get(op, :labels, Int[]))
_op_tracks(op) = get(op, "trackIds", get(op, :trackIds, Int[]))
_op_get(op, k) = get(op, k, get(op, Symbol(k), nothing))

"""
    apply_track_op!(df, op) -> String

Apply ONE op to `df` in place, returning a summary line. Throws `ArgumentError` on an unknown kind
and a descriptive error when the op cannot be applied (overlap, empty side, missing track).
"""
function apply_track_op!(df::DataFrame, op)::String
    kind = string(something(_op_get(op, "op"), ""))
    kind in TRACK_OP_KINDS ||
        throw(ArgumentError("unknown track correction op \"$kind\" — expected one of " *
                            join(TRACK_OP_KINDS, ", ")))

    if kind == "points.remove"
        _remove_points!(df, _op_labels(op))
    elseif kind == "points.add"
        tid = _op_get(op, "trackId")
        _add_points!(df, _op_labels(op), isnothing(tid) ? nothing : Int(round(Float64(tid))))
    elseif kind == "track.remove"
        _remove_tracks!(df, _op_tracks(op))
    elseif kind == "track.join"
        tids = collect(_op_tracks(op))
        length(tids) == 2 || error("track.join needs exactly 2 trackIds, got $(length(tids))")
        _join_tracks!(df, Int(round(Float64(tids[1]))), Int(round(Float64(tids[2]))))
    elseif kind == "track.swap"
        tids = collect(_op_tracks(op))
        at   = _op_get(op, "atT")
        (length(tids) == 2 && !isnothing(at)) || error("track.swap needs exactly 2 trackIds and atT")
        _swap_tracks!(df, Int(round(Float64(tids[1]))), Int(round(Float64(tids[2]))), Float64(at))
    else  # track.split
        tid = _op_get(op, "trackId")
        at  = _op_get(op, "atT")
        (isnothing(tid) || isnothing(at)) && error("track.split needs trackId and atT")
        _split_track!(df, Int(round(Float64(tid))), Float64(at))
    end
end

"""
    apply_track_ops!(df, ops) -> Vector{Dict{String,Any}}

Apply `ops` in order, then renumber `cell_id` once. Returns one journal entry per op —
`{op, …inputs…, summary}` — which is what gets appended to `corrections/{value_name}.json`.

Ops are applied SEQUENTIALLY and each sees the previous result, so the list is a replay script: the
same ops against the same producing-task output reproduce the same corrected state. That is the
whole basis of Decision 3's reproducibility claim, so do not reorder or parallelise them.
"""
function apply_track_ops!(df::DataFrame, ops)::Vector{Dict{String,Any}}
    entries = Dict{String,Any}[]
    for op in ops
        summary = apply_track_op!(df, op)
        entry = Dict{String,Any}(string(k) => v for (k, v) in pairs(op))
        entry["summary"] = summary
        push!(entries, entry)
    end
    renumber_cell_ids!(df)
    entries
end

# A cell's track as an Int, 0 for untracked.
_track_or_zero(v) = _is_untracked(v) ? 0 : Int(round(Float64(v)))

"""
    track_link_ops(df, track_id, label) -> Vector{Dict{String,Any}}

The viewer's Link as ops: from the frame `t` of cell `label` on, track `track_id` goes on with that cell and the
rest of that cell's track. What `track_id` had from `t` on becomes its own track; the other track keeps its cells
before `t`. `df` is not changed. Apply the ops in order, to the same table.
"""
function track_link_ops(df::DataFrame, track_id::Integer, label::Integer)::Vector{Dict{String,Any}}
    a, work, ops = Int(track_id), copy(df), Dict{String,Any}[]
    cell = _rows_of_labels(work, (label,))
    isempty(cell) && error("cell $label is not in the table")
    t = Int(work[only(cell), :centroid_t])
    x = _track_or_zero(work[only(cell), :track_id])

    # Each op also runs on the copy, so a later op names the id an earlier split really allocated.
    add!(op) = (push!(ops, op); apply_track_op!(work, op))
    starts_before(id) = any(<(t), work[_rows_of_track(work, id), :centroid_t])
    x == a && error("this cell is already in track $a — click a cell of another track")
    starts_before(a) ||
        error("track $a has no cell before t=$t to go on from — pick a later frame, or select another track")

    any(>=(t), work[_rows_of_track(work, a), :centroid_t]) &&
        add!(Dict{String,Any}("op" => "track.split", "trackId" => a, "atT" => t))
    if x == 0
        add!(Dict{String,Any}("op" => "points.add", "labels" => [Int(label)], "trackId" => a))
    else
        starts_before(x) && add!(Dict{String,Any}("op" => "track.split", "trackId" => x, "atT" => t))
        add!(Dict{String,Any}("op" => "track.join", "trackIds" => [a, _track_or_zero(work[only(cell), :track_id])]))
    end
    ops
end

"""
    track_changes(labels, before, after) -> Vector{@NamedTuple{label::Int, before::Int, after::Int}}

The cells whose `track_id` differs between two states of one table (row-aligned columns), sorted by label, with
untracked as 0. Writing `before` back (0 as NaN) undoes the change to `track_id`; lineage is not in it.
"""
function track_changes(labels::AbstractVector, before::AbstractVector, after::AbstractVector)
    length(labels) == length(before) == length(after) || throw(DimensionMismatch("one label and two track ids per cell"))
    b, a = _track_or_zero.(before), _track_or_zero.(after)
    sort!([(label = Int(labels[r]), before = b[r], after = a[r]) for r in eachindex(b, a) if b[r] != a[r]]; by = first)
end

"""
    track_link_mothers(df, track_id, label) -> @NamedTuple{joined::Int, cut::Int}

The mothers a Link (`track_link_ops`, same arguments) takes away, 0 for none. `df` is the table before it.

- `joined`: the clicked cell's track is taken whole and was a daughter of this track, which loses her. Not when the
  selected track is that mother.
- `cut`: the selected track is a daughter of this track and loses its end, which becomes a track without a mother.
"""
function track_link_mothers(df::DataFrame, track_id::Integer, label::Integer)::@NamedTuple{joined::Int, cut::Int}
    a, cell = Int(track_id), only(_rows_of_labels(df, (label,)))
    x, t = _track_or_zero(df[cell, :track_id]), df[cell, :centroid_t]
    born, up = _mothers(df)
    whole = x != 0 && df[born[x], :centroid_t] == t
    ends  = any(>=(t), df[_rows_of_track(df, a), :centroid_t])
    (joined = whole && up[x] != a ? up[x] : 0, cut = ends ? up[a] : 0)
end

"""
    track_link_daughters(df, track_id, label) -> Vector{Int}

The daughters `track_id` lives on beside once a Link (`track_link_ops`, same arguments) is made: a mother linked at or
after her division has cells from a daughter's first frame on. `df` is the table before it.
"""
function track_link_daughters(df::DataFrame, track_id::Integer, label::Integer)::Vector{Int}
    a, linked = Int(track_id), copy(df)
    foreach(op -> apply_track_op!(linked, op), track_link_ops(df, a, label))
    born, up = _mothers(linked)
    last_t = maximum(linked[_rows_of_track(linked, a), :centroid_t])
    sort!([id for (id, m) in up if m == a && linked[born[id], :centroid_t] <= last_t])
end

"""
    track_add_family(df, track_id, t) -> @NamedTuple{daughters::Vector{Int}, mother::Int}

What a cell put into `track_id` at frame `t` leaves side by side in its family: the `daughters` born by then, whose
mother she is, and the `mother` (0 for none) who still has a cell at or after a `t` before the track's first cell.
"""
function track_add_family(df::DataFrame, track_id::Integer, t::Real)::@NamedTuple{daughters::Vector{Int}, mother::Int}
    a, (born, up) = Int(track_id), _mothers(df)
    haskey(born, a) || return (daughters = Int[], mother = 0)
    ts, m = df[!, :centroid_t], up[a]
    beside = m != 0 && t < ts[born[a]] && any(>=(t), ts[_rows_of_track(df, m)])
    (daughters = sort!([id for (id, x) in up if x == a && ts[born[id]] <= t]), mother = beside ? m : 0)
end

# ── Journal sidecar: {task_dir}/corrections/{value_name}.json ────────────────────
#
# Shaped after `gating/{value_name}.json` (`gating_dir`/`gating_path`/`save_pop_tree!`,
# population_manager.jl:340) — a per-segmentation sidecar next to the gates, written with
# `write_json_atomic` so a concurrent reader never sees a truncated file and an interrupted write
# keeps the previous journal. Append-only: this is the durable, per-image edit history that old R
# kept only in Shiny session state (CORRECTION_PLAN.md Decision 7).

# `corrections_dir` (shared with the label-correction journal) is in label_correction.jl.
corrections_path(task_dir::AbstractString, value_name::AbstractString) =
    joinpath(corrections_dir(task_dir), string(value_name) * ".json")

"""
    load_corrections(task_dir, value_name) -> Dict

Read the journal (`{"valueName", "entries"}`), or an empty one when absent.
"""
function load_corrections(task_dir::AbstractString, value_name::AbstractString)::Dict{String,Any}
    path = corrections_path(task_dir, value_name)
    isfile(path) || return Dict{String,Any}("valueName" => String(value_name),
                                            "entries"   => Dict{String,Any}[])
    raw = read_state_json(path; as = Dict{String,Any})
    get!(raw, "valueName", String(value_name))
    get!(raw, "entries", Dict{String,Any}[])
    raw
end

"""
    append_corrections!(task_dir, value_name, entries; run_id, by) -> String

Append `entries` to the journal and write it atomically. Each entry is stamped with the run that
produced it so the history can be read back grouped by correction run, and with `by`, the profile
that ran it. Returns the path.
"""
function append_corrections!(task_dir::AbstractString, value_name::AbstractString,
                             entries::AbstractVector; run_id = nothing, by = "")::String
    doc = load_corrections(task_dir, value_name)
    existing = collect(Dict{String,Any}, doc["entries"])
    seq = length(existing)
    for e in entries
        rec = Dict{String,Any}(string(k) => v for (k, v) in pairs(e))
        rec["seq"] = (seq += 1)
        isnothing(run_id) || (rec["runId"] = string(run_id))
        isempty(by) || (rec["by"] = string(by))   # the profile that ran the correction
        push!(existing, rec)
    end
    doc["entries"] = existing
    dir = corrections_dir(task_dir)
    isdir(dir) || mkpath(dir)
    path = corrections_path(task_dir, String(value_name))
    write_json_atomic(path, doc)
    path
end

# ── QC (Decision 8) ──────────────────────────────────────────────────────────────

"""
    track_correction_metrics(before, after, n_ops) -> Dict

Objective counts for a correction run, from the `track_id` vectors before and after. Pure so it can
be unit-tested without a file:

  • `nOps`             — ops applied
  • `nCellsReassigned` — cells whose `track_id` changed (incl. to/from untracked)
  • `nTracksBefore/After`
  • `fracCellsEdited`  — reassigned / total cells, the share Decision 8's threshold reads
  • `nShortTracks`     — tracks THIS correction left below `MIN_USEFUL_TRACK_LENGTH` timepoints (4d)

`nShortTracks` counts only tracks the correction is responsible for — ones that are newly short, not
ones that were already short before it ran. Counting every short track would make a correction that
edits nothing report a warning about the *tracking* run's leftovers, blaming the wrong task.
"""
const MIN_USEFUL_TRACK_LENGTH = 5   # frames: bayesian_tracking's `minDurationMin` default (1 min) at 15 s/frame; a correction has no interval to convert at

# id → number of cells carrying it (untracked excluded)
function _track_sizes(v::AbstractVector)::Dict{Int,Int}
    counts = Dict{Int,Int}()
    for x in v
        _is_untracked(x) && continue
        k = Int(round(Float64(x)))
        counts[k] = get(counts, k, 0) + 1
    end
    counts
end

function track_correction_metrics(before::AbstractVector, after::AbstractVector,
                                  n_ops::Integer)::Dict{String,Any}
    n = min(length(before), length(after))
    reassigned = 0
    for i in 1:n
        b, a = before[i], after[i]
        bu, au = _is_untracked(b), _is_untracked(a)
        changed = (bu != au) || (!bu && !au && Int(round(Float64(b))) != Int(round(Float64(a))))
        changed && (reassigned += 1)
    end
    was, now = _track_sizes(before), _track_sizes(after)
    # short BECAUSE of this correction: short now, AND either a new id or previously long enough
    newly_short = 0
    for (tid, sz) in now
        sz < MIN_USEFUL_TRACK_LENGTH || continue
        (!haskey(was, tid) || was[tid] >= MIN_USEFUL_TRACK_LENGTH) && (newly_short += 1)
    end
    Dict{String,Any}(
        "nOps"             => Int(n_ops),
        "nCellsReassigned" => reassigned,
        "nTracksBefore"    => length(was),
        "nTracksAfter"     => length(now),
        "fracCellsEdited"  => n == 0 ? 0.0 : round(reassigned / n, digits = 4),
        "nShortTracks"     => newly_short,
    )
end

# Share of cells above which hand-correction is the wrong tool. A mask/tracking result that needs a
# third of its cells re-assigned by hand is a tracking-parameter problem, not a correction job —
# the same tripwire logic as Decision 8's segmentation threshold.
const TRACK_CORRECTION_WARN_FRAC = 0.3

"""
    track_correction_qc_findings(metrics) -> Vector

Advisory findings for a correction run. Pure (no I/O) so it is unit-tested directly, per
`docs/MODULES.md`. Never `error` — QC is advisory and a correction the user asked for is not a
failure.
"""
function track_correction_qc_findings(metrics::AbstractDict)::Vector{Dict{String,Any}}
    out = Dict{String,Any}[]
    frac = Float64(get(metrics, "fracCellsEdited", 0.0))
    if frac >= TRACK_CORRECTION_WARN_FRAC
        push!(out, qc_finding("warn", "correction.large_share_edited";
                              pct = string(round(Int, frac * 100))))
    end
    n_short = Int(get(metrics, "nShortTracks", 0))
    if n_short > 0
        push!(out, qc_finding("warn", "correction.short_tracks"; count = string(n_short),
                              min = string(MIN_USEFUL_TRACK_LENGTH)))
    end
    out
end

# ── Finding what needs correcting ────────────────────────────────────────────────
#
# The part old R had NO answer to, and the actual work. Applying a join is one click; finding which
# of 374 tracks is wrong is an afternoon of scrubbing a timelapse. Tracking failures have signatures,
# so detect them and hand the user a worklist with the fix already chosen (CORRECTION_PLAN.md P4).
#
# Each candidate carries the OP that would fix it, in the same `TRACK_OP_KINDS` vocabulary the task
# takes — so a worklist row is literally a submittable op, and nothing has to translate "suggestion"
# into "edit". It also carries `atT` + `centroid` so a UI can fly the viewer to the problem
# (`napari_bridge.centre(pos, tp)`), and a `reason` string that is the instruction, not a diagnosis:
# what to look at, and what to do.
#
# These are CANDIDATES, never auto-applied. A gap that looks like one cell may be two cells passing;
# only the user can see that. The detector's job is to put the decision in front of them.

"""One suspicious thing found in a tracking result, with the op that would fix it."""
struct TrackIssue
    kind::String                    # "gap" | "touch" | "merged" | "duplicate" | "jump" | "short" | "new" (`new_cell_issues`)
    op::Dict{String,Any}            # a ready-to-submit op (TRACK_OP_KINDS)
    track_ids::Vector{Int}
    at_t::Float64                   # the timepoint to show
    centroid::Vector{Float64}       # µm, where to look
    severity::Float64               # for ranking — bigger = more suspicious
    # SHORT = what is wrong, in a phrase; ADVICE = what to do, one sentence. The same split as
    # `QC_TEXT` (app/src/qc/text.jl), for the same reason: a worklist row is SCANNED, not read. The first
    # version put both in one string — "Track 23 jumps 12.7 µm into t=22 — 17.1× its usual step. If
    # that is a different cell, split it here." — and a list of those reads as wallpaper. The row
    # shows `reason`; `advice` is its tooltip.
    reason::String
    advice::String
    lost::Int                       # frames of the cell that go with a removal: the other track has none there
end
TrackIssue(kind, op, track_ids, at_t, centroid, severity, reason, advice) =
    TrackIssue(kind, op, track_ids, at_t, centroid, severity, reason, advice, 0)

# Defaults, deliberately conservative: better to miss a candidate than to bury the real ones.
# A gap is only a join candidate if the two ends are CLOSE in space and NEAR in time — that is the
# signature of one cell whose detection dropped out, as opposed to two different cells.
#
# THE DISTANCE THRESHOLDS ARE RELATIVE TO THE DATA, NOT ABSOLUTE µm. Measured on a real timelapse
# (`zolIMa/1/fXgbTl`, 374 tracks, 15 s/frame): a fixed "15 µm" flagged 79 gaps — 21% of all tracks —
# while "5 µm" flagged 4. The number was doing all the work and it was picked out of the air. The
# median within-track step on that image is ~1 µm, so the meaningful question is not "how many µm"
# but "how far compared with how far these cells normally move in a frame". Expressed in step units
# the same setting travels across cell types, magnifications and frame intervals; in µm it does not.
const TRACK_GAP_MAX_FRAMES = 3       # frames between A's end and B's start
const TRACK_GAP_STEPS      = 3.0     # × the image's median step, between A's last and B's first
# Touching cells: one track ends as another's object grows, and a new track starts as it shrinks again.
# Distances are in mean cell diameters, volumes in shares of the lost (or new) cell. Measured on 14 T cell
# movies (docs/todo/TRACK_CUT_TOUCH_PLAN.md → P2): these flag about 3% of tracks.
const TRACK_TOUCH_MAX_FRAMES = 10    # frames from A's end to the new track's start
const TRACK_TOUCH_REACH      = 1.25  # × the two cells' mean diameter, between their centroids
const TRACK_TOUCH_VOLUME     = 0.5   # share of the cell's volume the shared object must gain and lose
# One cell tracked twice, usually as segmentation cut it in pieces: two tracks closer than this many mean cell
# diameters in at least so many frames, and in this share of the frames both have. The share leaves out two cells
# that pass. Numbers: docs/validation/runs/2026-12-31-one-cell-tracked-twice.md.
const TRACK_TWICE_FRAMES   = 5
const TRACK_TWICE_REACH    = 0.8
const TRACK_TWICE_SHARE    = 0.8
const TRACK_TWICE_LOSE     = 3       # frames before or after the other track that a removal may cost; more: break and link
const TRACK_JUMP_FACTOR    = 4.0     # a step this many × the track's OWN median step is suspect
# …AND in the top (1 − this) of all steps in the image. A second, distribution-based floor is needed
# because step lengths are heavy-tailed: on the reference image the median step is 1.4 µm but p90 is
# 4.9 and p99 is 10.3, so "4 × median" lands around p90 and flagged 90 of 374 tracks — a quarter of
# the image, which is a worklist nobody reads. A quantile floor is self-calibrating: it flags a fixed
# SHARE of the steps that are extreme *for this image*, whatever the tail looks like.
const TRACK_JUMP_QUANTILE  = 0.99

# per-track (t, coords) sorted by time; coords already in µm
# Whole columns in (a function barrier), never `df[r, name]` per cell — this walks the whole cell table.
_track_paths(df::DataFrame, spatial::Vector{String}) =
    _track_paths(df[!, :track_id], df[!, :centroid_t], Tuple(df[!, Symbol(c)] for c in spatial))
function _track_paths(tids::AbstractVector, ts::AbstractVector, coords::Tuple)
    paths = Dict{Int,Vector{Tuple{Float64,Vector{Float64}}}}()
    @inbounds for r in eachindex(tids, ts)
        v = tids[r]
        _is_untracked(v) && continue
        tid = Int(round(Float64(v)))
        push!(get!(paths, tid, Tuple{Float64,Vector{Float64}}[]),
              (Float64(ts[r]), Float64[Float64(c[r]) for c in coords]))
    end
    for (_, p) in paths; sort!(p; by = first); end
    paths
end

"""
    track_path_dicts(df, spatial; ids = nothing, occupancy = false) -> Dict{String,Any}

Per-track polylines, JSON-ready: `"\$tid" => Dict("t","x","y","label")`, each sorted by time, with
coordinates in **µm** (scale `df` first — `scale_centroids!` — this does not). `ids` restricts the
output to those track_ids; `nothing` returns every tracked track.

`occupancy = true` sends **only the timepoints** — `x`/`y`/`label` come back empty. The track scheme
(`frontend/src/plots/trackScheme.ts`) draws lanes over frames and reads nothing but `t`, and it needs
EVERY track rather than a capped top-N, because a lane list is scrolled rather than crowded. Measured
on a real image the full shape costs ~641 B per track, so 5000 tracks is ~3.2 MB of coordinates for a
plot that uses none of them; occupancy alone is roughly a third of that. The wire SHAPE is unchanged —
the arrays are present and empty, exactly as `y` already is for a 1-D segmentation — so one reader
handles both and no caller needs to know which mode produced the response.

This is the wire format two endpoints need — the correction worklist (geometry for the candidates it
shows) and the track plot (geometry for the tracks it draws) — and the frontend's `plots/trackPaths.ts`
reads exactly this shape. `y` is an empty vector for a 1-D segmentation, which the frontend treats as
y = 0 rather than as an error.
"""
function track_path_dicts(df::DataFrame, spatial::Vector{String};
                          ids = nothing, occupancy::Bool = false)::Dict{String,Any}
    want = ids === nothing ? nothing : Set{Int}(Int.(ids))
    # whole columns once (a function barrier), never `df[r, name]` per cell — every track's rows
    # together are the whole cell table
    # together are the whole cell table. Occupancy reads only the times (`nothing` for the rest).
    col(c) = df[!, Symbol(c)]
    geo = !occupancy
    _track_path_dicts(col("track_id"), col("centroid_t"), geo ? col(spatial[1]) : nothing,
                      (geo && length(spatial) >= 2) ? col(spatial[2]) : nothing,
                      geo ? col("label") : nothing, want)
end

function _track_path_dicts(tids::AbstractVector, ts::AbstractVector, xs::Union{Nothing,AbstractVector},
                           ys::Union{Nothing,AbstractVector}, labs::Union{Nothing,AbstractVector},
                           want::Union{Nothing,Set{Int}})::Dict{String,Any}
    rows_by_track = Dict{Int,Vector{Int}}()
    @inbounds for r in eachindex(tids)
        v = tids[r]
        _is_untracked(v) && continue
        tid = Int(round(Float64(v)))
        (want === nothing || tid in want) || continue
        push!(get!(rows_by_track, tid, Int[]), r)
    end
    out = Dict{String,Any}()
    for (tid, rows) in rows_by_track
        rs = rows[sortperm(Float64[ts[r] for r in rows])]
        out[string(tid)] = Dict{String,Any}(
            "t"     => Float64[ts[r] for r in rs],
            "x"     => xs === nothing ? Float64[] : Float64[xs[r] for r in rs],
            "y"     => ys === nothing ? Float64[] : Float64[ys[r] for r in rs],
            "label" => labs === nothing ? Int[] : Int[Int(round(Float64(labs[r]))) for r in rs])
    end
    out
end

"""
    add_cell_volumes!(df, props_path, pixel_res; counts) -> DataFrame

Add `volume` (µm³, or µm² in 2D; `area` is a voxel count on disk) for each of `df`'s labels. `counts` (label →
voxels) goes before the table, for cells redrawn since it was measured. A cell table
without `area` leaves `df` unchanged, and `find_track_issues` then has no touching cells to report.
"""
function add_cell_volumes!(df::DataFrame, props_path::AbstractString, pixel_res::AbstractVector{<:Real};
                           counts::AbstractDict{Int,Int} = Dict{Int,Int}())::DataFrame
    lp = label_props(props_path)
    "area" in col_names(lp; data_type = :vars) || return df
    voxel = prod(physical_size_for_axis(pixel_res, axis_of(c)) for c in centroid_columns(lp); init = 1.0)
    cells = as_df(select_cols(lp, ["area"]); include_x = false, include_obs = false)
    by_label = Dict(Int(l) => Float64(a) * voxel for (l, a) in zip(cells.label, cells.area))
    for (l, n) in counts; by_label[l] = n * voxel; end
    df[!, :volume] = Float64[get(by_label, Int(round(Float64(l))), NaN) for l in df.label]
    df
end

"""
Tracks that end because their cell touches another one: `(a, k, c, t_end, t_split, spread)`, where `a` ends
at `t_end`, `k`'s object takes on its volume in the next frame, and `c` starts at `t_split` as that object
loses `c`'s volume again. `spread` is the larger centroid distance, in mean diameters. The soonest `c` per
`a`; none without a `volume` column.
"""
function _touching_tracks(df::DataFrame, spatial::Vector{String}, max_frames::Integer)
    out = NamedTuple[]
    ("volume" in names(df) && max_frames > 0) || return out
    at      = Dict{Tuple{Int,Int},Int}()          # (track, frame) → row
    present = Dict{Int,Vector{Int}}()             # frame → tracks
    span    = Dict{Int,Tuple{Int,Int}}()
    tids, ts = df[!, :track_id], df[!, :centroid_t]
    for r in eachindex(tids)
        _is_untracked(tids[r]) && continue
        tid, t = Int(round(Float64(tids[r]))), Int(round(Float64(ts[r])))
        at[(tid, t)] = r
        push!(get!(present, t, Int[]), tid)
        lo, hi = get(span, tid, (t, t))
        span[tid] = (min(lo, t), max(hi, t))
    end
    coords = [Float64.(df[!, Symbol(c)]) for c in spatial]
    volume = Float64.(df[!, :volume])
    diameter(r) = _cell_diameter(volume[r], length(spatial))
    spread(r, s) = sqrt(sum((c[r] - c[s])^2 for c in coords)) / ((diameter(r) + diameter(s)) / 2)
    for (a, (_, t_end)) in span
        ra, best = at[(a, t_end)], nothing
        for k in present[t_end]
            k == a && continue
            before, after = at[(k, t_end)], get(at, (k, t_end + 1), 0)
            after == 0 && continue
            d_in = spread(ra, before)
            (d_in <= TRACK_TOUCH_REACH &&
             volume[after] - volume[before] >= TRACK_TOUCH_VOLUME * volume[ra]) || continue
            for t in (t_end + 2):(t_end + max_frames)
                (haskey(at, (k, t - 1)) && haskey(at, (k, t))) || continue
                shrunk = volume[at[(k, t - 1)]] - volume[at[(k, t)]]
                for c in present[t]
                    (c != k && first(span[c]) == t) || continue
                    rc = at[(c, t)]
                    d = max(d_in, spread(rc, at[(k, t)]))
                    (d <= TRACK_TOUCH_REACH && shrunk >= TRACK_TOUCH_VOLUME * volume[rc]) || continue
                    (best === nothing || (t, d) < (best.t_split, best.spread)) &&
                        (best = (; a, k, c, t_end, t_split = t, spread = d))
                end
            end
        end
        best === nothing || push!(out, best)
    end
    out
end

# of the sphere (3D) or circle (2D) with this volume or area
_cell_diameter(volume::Real, dims::Integer)::Float64 = dims >= 3 ? cbrt(6 * volume / pi) : 2 * sqrt(volume / pi)

"""
Pairs of tracks that look like one cell: `(keep, extra, t, near, shared, spread, goes_on, lost)`, near each other
(`TRACK_TWICE_REACH`) in `near` ≥ `min_frames` of the `shared` frames and at least `TRACK_TWICE_SHARE` of them.
`extra` is the track over fewer frames, `t` the first near frame, `spread` the mean distance over the near frames in
mean diameters. `goes_on` is 0 when `extra` lies within `keep`'s first and last frame, give or take `TRACK_TWICE_LOSE`
frames, and `lost` counts the frames only `extra` has. Otherwise each has a stretch of the cell the other lacks, `extra`
is the one that ends later, and `goes_on` is its first frame after `keep`'s end.
An `extra` to remove comes once, with the track it is nearest to; none without a `volume` column. `group_col` names the
movie of each row of a pooled frame ([`pooled_track_frame`]): only tracks of one movie are compared. `whole` (track →
its frames, `track_frames`) is for a `df` that holds only some cells of its tracks, as a population's does.
"""
function _twice_tracked(df::DataFrame, spatial::Vector{String}, min_frames::Integer = TRACK_TWICE_FRAMES;
                        group_col::Union{Nothing,Symbol} = nothing, whole::AbstractDict = Dict{Int,Vector{Int}}())
    out = NamedTuple[]
    ("volume" in names(df) && min_frames > 0) || return out
    tids, ts = df[!, :track_id], df[!, :centroid_t]
    coords = [Float64.(df[!, Symbol(c)]) for c in spatial]
    diam = _cell_diameter.(Float64.(coalesce.(df[!, :volume], NaN)), length(spatial))    # missing: a source without `area`
    movie = group_col === nothing ? fill(1, nrow(df)) : df[!, group_col]
    frames, by_t = Dict{Int,Set{Int}}(), Dict{Tuple{Int,Int},Vector{Int}}()
    for r in eachindex(tids)
        (_is_untracked(tids[r]) || !isfinite(diam[r])) && continue
        t = Int(round(Float64(ts[r])))
        push!(get!(frames, Int(round(Float64(tids[r]))), Set{Int}()), t)
        push!(get!(by_t, (Int(movie[r]), t), Int[]), r)
    end
    # sorted along one axis, so a cell is only compared with those within reach on it
    near = Dict{Tuple{Int,Int},Tuple{Int,Int,Float64}}()       # tracks → frames near, the first, summed spread
    for ((_, t), rs) in by_t
        x = first(coords)
        sort!(rs; by = r -> x[r])
        widest = TRACK_TWICE_REACH * maximum(r -> diam[r], rs)
        for i in eachindex(rs)          # two loops: `break` in a joint one would leave both
            for j in (i + 1):length(rs)
                r, s = rs[i], rs[j]
                x[s] - x[r] > widest && break
                spread = sqrt(sum((c[r] - c[s])^2 for c in coords)) / ((diam[r] + diam[s]) / 2)
                a, b = minmax(Int(round(Float64(tids[r]))), Int(round(Float64(tids[s]))))
                (a != b && spread <= TRACK_TWICE_REACH) || continue
                n, t0, sum_ = get(near, (a, b), (0, t, 0.0))
                near[(a, b)] = (n + 1, min(t0, t), sum_ + spread)
            end
        end
    end
    full = Dict(id => sort!(collect(get(whole, id, frames[id]))) for id in Set(Iterators.flatten(keys(near))))
    reach(id) = (last(full[id]) - first(full[id]), length(full[id]))
    for (a, b) in sort!(collect(keys(near)))
        n, t, sum_ = near[(a, b)]
        n >= min_frames || continue
        shared = length(intersect(frames[a], frames[b]))
        n >= TRACK_TWICE_SHARE * shared || continue
        keep, extra = reach(a) >= reach(b) ? (a, b) : (b, a)
        goes_on, lost = 0, length(setdiff(full[extra], full[keep]))
        if count(f -> !(first(full[keep]) <= f <= last(full[keep])), full[extra]) > TRACK_TWICE_LOSE
            keep, extra = last(full[a]) <= last(full[b]) ? (a, b) : (b, a)
            goes_on, lost = full[extra][findfirst(>(last(full[keep])), full[extra])], 0
        end
        push!(out, (; keep, extra, t, near = n, shared, spread = sum_ / n, goes_on, lost))
    end
    sort!(out; by = x -> (x.extra, x.spread))
    unique!(x -> x.goes_on > 0 ? (x.extra, x.keep) : (x.extra, 0), out)
end

"""The frames of each track of a cell table, in order."""
function track_frames(props_path::AbstractString)::Dict{Int,Vector{Int}}
    lp = label_props(props_path)
    t_col = first(temporal_columns(lp))
    d = as_df(select_cols(lp, [t_col, "track_id"]); include_x = false, include_obs = true)
    out = Dict{Int,Vector{Int}}()
    for (id, t) in zip(d.track_id, d[!, Symbol(t_col)])
        _is_untracked(id) || push!(get!(out, Int(round(Float64(id))), Int[]), Int(round(Float64(t))))
    end
    foreach(sort!, values(out))
    out
end

_dist(a::Vector{Float64}, b::Vector{Float64}) = sqrt(sum((a .- b) .^ 2))

# Every step of a sorted path (µm), over a gap too. One rule for the jump flags and the plot of them (`track_step_sizes`).
_path_steps(p) = Float64[_dist(p[i][2], p[i-1][2]) for i in 2:length(p)]
_jump_floor(all_steps, q::Real) = isempty(all_steps) ? Inf : quantile(all_steps, clamp(Float64(q), 0.0, 1.0))
_is_jump(s, med, factor, floor_um) = s >= factor * med && s >= floor_um
const TRACK_JUMP_MIN_CELLS = 3       # fewer have no usual step to compare with

# All within-track step distances (µm) in the image.
function _all_steps(paths)::Vector{Float64}
    out = Float64[]
    for (_, p) in paths
        append!(out, _path_steps(p))
    end
    out
end

"""
    track_step_sizes(df, spatial; jump_factor, jump_quantile) -> (track, t, step, ratio, flagged, cutoff)

Every step the jump check of [`find_track_issues`] judges, by its own two limits: `step` in µm, `ratio` = times the
track's median step, `t` the frame it arrives in. `flagged` steps are past both: `jump_factor` × the median, and
`cutoff` µm, the `jump_quantile` of all steps. `df` is one movie, its tracks whole.
"""
function track_step_sizes(df::DataFrame, spatial::Vector{String};
                          jump_factor::Real = TRACK_JUMP_FACTOR, jump_quantile::Real = TRACK_JUMP_QUANTILE)
    paths = isempty(spatial) ? Dict{Int,Vector{Tuple{Float64,Vector{Float64}}}}() : _track_paths(df, spatial)
    floor_um = _jump_floor(_all_steps(paths), jump_quantile)
    out = (track = Int[], t = Float64[], step = Float64[], ratio = Float64[], flagged = Bool[], cutoff = floor_um)
    for tid in sort!(collect(keys(paths)))
        p = paths[tid]
        length(p) >= TRACK_JUMP_MIN_CELLS || continue
        steps = _path_steps(p); med = median(steps)
        med > 0 || continue
        for (i, s) in enumerate(steps)
            push!(out.track, tid); push!(out.t, p[i+1][1]); push!(out.step, s); push!(out.ratio, s / med)
            push!(out.flagged, _is_jump(s, med, jump_factor, floor_um))
        end
    end
    out
end

"""
    track_step_scale(paths_or_df, spatial) -> Float64

The image's median within-track step, in µm — the yardstick every distance threshold in
`find_track_issues` is expressed in.

Two distinct "no scale" answers, and the difference matters: **`NaN`** when there is no step to
measure at all (nothing tracked, or every track is a single timepoint), and **`0.0`** when there are
steps but nothing moves. The detector rejects both (`isfinite && > 0`) and then reports only the
count-based signature, rather than inventing a µm threshold — which is the mistake the whole
step-relative scheme exists to avoid.
"""
function track_step_scale(df::DataFrame, spatial::Vector{String})::Float64
    steps = _all_steps(_track_paths(df, spatial))
    isempty(steps) ? NaN : median(steps)
end

"""
    find_track_issues(df, spatial; gap_frames, gap_steps, touch_frames, twice_frames, merged_size, jump_factor,
                      jump_quantile, min_len, step_scale) -> Vector{TrackIssue}

Scan a corrected-or-not cell table for tracks that look wrong, most suspicious first. `df` needs
`label`, `track_id`, `centroid_t` and the `spatial` centroid columns **already in µm** (use the
shared `scale_centroids!` — do not multiply by hand).

Distances are in units of the image's own median step (`track_step_scale`), not µm — see the note on
`TRACK_GAP_STEPS`. Pass `step_scale` to override it (e.g. to reuse one scale across a set).

Six signatures, each with the op that fixes it:

  • **gap** → `track.join`. Track A ends, track B starts within `gap_frames` frames and
    `gap_steps` × the median step. The most common btrack failure by far: one cell whose segmentation
    dropped out for a frame becomes two tracks. Ranked closest-first.
  • **touch** → `track.join`. Track A ends as a neighbour K takes on its volume, and track C starts within
    `touch_frames` as K shrinks again: two cells segmented as one while they touched. Needs a `volume`
    column (`add_cell_volumes!`). Which cell is which afterwards is a guess: where colour could tell, about
    half had changed places. The join is the same either way; if they did, `track.swap` K and C first.
  • **merged** → `points.remove` of the cell. Its outline holds a neighbour too (`_merged_cells`, `merged_size`, 0 = off):
    one flag a frame, none for the frames of a touch. The op only takes the cell out of its track; splitting the
    outline is the better repair, and no track op.
  • **duplicate** → `track.remove` of the shorter track. Two tracks that stay closer than a cell is wide for
    `twice_frames` or more (0 = off): one cell in pieces, each with its own track, or two cells that stick
    together. Needs `volume`. When each track has a stretch the other lacks, removing one would lose it:
    → `track.split` of the later one where the earlier ends, whose rest is then linked on.
  • **jump** → `track.split`. A step that is an outlier BOTH for its own track (`jump_factor`× that
    track's median) AND for the image (above the `jump_quantile` of every step). Signature of two
    different cells linked into one track. **Runs of consecutive suspect steps collapse into one
    candidate** — a cell that jumps away and back is one mistake, and reporting it per step buries the
    rest of the worklist.
  • **short** → `track.remove`. A track below `min_len` timepoints. Normally EMPTY on fresh output,
    because `bayesian_tracking` already drops short tracks — this fires on what a *split* leaves
    behind, which is exactly when nobody is looking for it.

Pure: no file IO, so it is unit-tested directly and can run against a staged (uncommitted) frame just
as well as the file on disk.
"""
function find_track_issues(df::DataFrame, spatial::Vector{String};
                           gap_frames::Real     = TRACK_GAP_MAX_FRAMES,
                           gap_steps::Real      = TRACK_GAP_STEPS,
                           touch_frames::Real   = TRACK_TOUCH_MAX_FRAMES,
                           twice_frames::Real   = TRACK_TWICE_FRAMES,
                           merged_size::Real    = TRACK_MERGED_SIZE,
                           whole::AbstractDict  = Dict{Int,Vector{Int}}(),      # see `_twice_tracked`
                           jump_factor::Real    = TRACK_JUMP_FACTOR,
                           jump_quantile::Real  = TRACK_JUMP_QUANTILE,
                           min_len::Integer     = MIN_USEFUL_TRACK_LENGTH,
                           step_scale::Union{Nothing,Real} = nothing)::Vector{TrackIssue}
    isempty(spatial) && return TrackIssue[]
    paths = _track_paths(df, spatial)
    out   = TrackIssue[]

    # A population's cells can miss a stretch of a track: from one side of it to the other is not a step (NaN)
    function own_steps(tid, p)
        steps = _path_steps(p)
        all_t = get(whole, tid, nothing)
        all_t === nothing && return steps
        [any(t -> p[i][1] < t < p[i+1][1], all_t) ? NaN : s for (i, s) in enumerate(steps)]
    end
    steps_of  = Dict(tid => own_steps(tid, p) for (tid, p) in paths)
    all_steps = filter(isfinite, reduce(vcat, values(steps_of); init = Float64[]))
    scale = isnothing(step_scale) ? (isempty(all_steps) ? NaN : median(all_steps)) :
            Float64(step_scale)
    # No measurable motion → no defensible distance threshold. Report the count-based signature only
    # rather than inventing a µm number, which is the mistake this whole scheme replaces.
    have_scale = isfinite(scale) && scale > 0
    gap_um  = have_scale ? gap_steps * scale : 0.0
    jump_um = _jump_floor(all_steps, jump_quantile)

    # ── touch → join ──────────────────────────────────────────────────────────
    touched = _touching_tracks(df, spatial, Int(touch_frames))
    for x in touched
        push!(out, TrackIssue("touch",
            Dict{String,Any}("op" => "track.join", "trackIds" => [x.a, x.c]),
            [x.a, x.c, x.k], Float64(x.t_end + 1), last(paths[x.a])[2],
            # sooner apart + closer = more likely the same two cells
            (TRACK_TOUCH_REACH - x.spread) / TRACK_TOUCH_REACH +
                (Float64(touch_frames) - (x.t_split - x.t_end) + 1) / Float64(touch_frames),
            "one object with track $(x.k) from t=$(x.t_end + 1), track $(x.c) leaves at t=$(x.t_split)",
            "Tracks $(x.a) and $(x.k) touch and are one object until track $(x.c) leaves at t=$(x.t_split); " *
            "its size is wrong until then. Check which cell is which, then link $(x.a) to track $(x.c). If they changed " *
            "places, link $(x.a) to track $(x.k) at t=$(x.t_split) and $(x.k) to track $(x.c)."))
    end
    touch_pairs = Set((x.a, x.c) for x in touched)     # flagged once, by the kind that says more

    # ── merged → take the cell out ─────────────────────────────────────────────
    in_touch = Set((x.k, t) for x in touched for t in (x.t_end + 1):(x.t_split - 1))
    for x in _merged_cells(df, spatial, merged_size; whole)
        (x.track, x.t) in in_touch && continue
        push!(out, TrackIssue("merged",
            Dict{String,Any}("op" => "points.remove", "labels" => [Int(df[x.row, :label])]),
            [x.track], Float64(x.t), Float64[df[x.row, Symbol(c)] for c in spatial], x.ratio,
            "$(round(x.ratio; digits = 1))× its usual size at t=$(x.t), and a neighbour is gone",
            "Track $(x.track)'s cell at t=$(x.t) may be two cells in one outline. If so, split it in Cells. Or take it out of the track."))
    end

    # ── duplicate → remove, or split ──────────────────────────────────────────
    twice = _twice_tracked(df, spatial, Int(twice_frames); whole)
    for x in twice
        p, over = paths[x.extra], x.goes_on > 0
        at = p[something(findfirst(q -> Int(round(q[1])) >= (over ? x.goes_on : x.t), p), 1)]
        op = over ? Dict{String,Any}("op" => "track.split", "trackId" => x.extra, "atT" => Float64(x.goes_on)) :
                    Dict{String,Any}("op" => "track.remove", "trackIds" => [x.extra])
        push!(out, TrackIssue("duplicate", op, [x.extra, x.keep], at[1], at[2],
            x.near / x.shared + (TRACK_TWICE_REACH - x.spread) / TRACK_TWICE_REACH,
            "on top of track $(x.keep) for $(x.near) of $(x.shared) shared frames",
            "Tracks $(x.extra) and $(x.keep) stay closer than one cell is wide. If they are one cell, " *
            (over ? "break track $(x.extra) at t=$(x.goes_on), where track $(x.keep) has ended, and link track $(x.keep) to the rest." :
                    "remove track $(x.extra)." * (x.lost == 0 ? "" : " Track $(x.keep) has no cell in $(x.lost) of its frames; they are lost.")),
            x.lost))
    end
    extras = Set(x.extra for x in twice if x.goes_on == 0)      # not flagged as short too: it is the same edit

    # ── gap → join ────────────────────────────────────────────────────────────
    # Index track STARTS by frame so this is O(tracks × gap_frames), not O(tracks²): a real image has
    # hundreds of tracks and this runs on every page load.
    if have_scale
        starts = Dict{Int,Vector{Int}}()
        for (tid, p) in paths
            push!(get!(starts, Int(round(first(p)[1])), Int[]), tid)
        end
        # of a population's cells, a track that only leaves or enters it neither ends nor starts
        ends(id, t, side) = !haskey(whole, id) || side(whole[id]) == Int(round(t))
        for (tid, p) in paths
            t_end, c_end = last(p)
            ends(tid, t_end, last) || continue
            for dt in 1:Int(gap_frames), b in get(starts, Int(round(t_end)) + dt, Int[])
                (b == tid || (tid, b) in touch_pairs || !ends(b, first(paths[b])[1], first)) && continue
                c_start = first(paths[b])[2]
                d = _dist(c_end, c_start)
                d <= gap_um || continue
                push!(out, TrackIssue("gap",
                    Dict{String,Any}("op" => "track.join", "trackIds" => [tid, b]),
                    [tid, b], t_end, c_end,
                    # closer + shorter gap = more likely one cell
                    (gap_um - d) / gap_um + (Float64(gap_frames) - dt + 1) / Float64(gap_frames),
                    "ends t=$(Int(t_end)) → track $b starts $(dt)f later, $(round(d; digits = 1)) µm",
                    "Track $tid ends at t=$(Int(t_end)); track $b starts $(dt) frame(s) later, " *
                    "$(round(d; digits = 1)) µm away — $(round(d / scale; digits = 1))× a normal " *
                    "step. Check they are the same cell, then link them."))
            end
        end
    end

    # ── jump → split ──────────────────────────────────────────────────────────
    for (tid, p) in paths
        length(p) >= TRACK_JUMP_MIN_CELLS || continue
        steps = steps_of[tid]
        all(isnan, steps) && continue
        med = median(filter(isfinite, steps))
        med > 0 || continue
        suspect = [i for (i, s) in enumerate(steps) if _is_jump(s, med, jump_factor, jump_um)]
        isempty(suspect) && continue
        # collapse consecutive suspect steps into ONE candidate, keeping the worst step in the run:
        # a cell that leaps out at t and back at t+1 is one bad link, not two.
        run_start = 1
        for k in 1:length(suspect)
            is_last = k == length(suspect) || suspect[k+1] != suspect[k] + 1
            is_last || continue
            run = suspect[run_start:k]
            run_start = k + 1
            i = run[argmax(steps[run])]      # the worst step in the run
            s, t_at = steps[i], p[i+1][1]
            push!(out, TrackIssue("jump",
                Dict{String,Any}("op" => "track.split", "trackId" => tid, "atT" => t_at),
                [tid], t_at, p[i+1][2], s / med,
                "jumps $(round(s; digits = 1)) µm at t=$(Int(t_at)) — $(round(s / med; digits = 1))× usual" *
                (length(run) > 1 ? ", ×$(length(run))" : ""),
                "Track $tid jumps $(round(s; digits = 1)) µm into t=$(Int(t_at)) — " *
                "$(round(s / med; digits = 1))× its usual step" *
                (length(run) > 1 ? " ($(length(run)) suspect steps in a row)" : "") *
                ". If that is a different cell, break it here."))
        end
    end

    # ── short → remove ────────────────────────────────────────────────────────
    for (tid, p) in paths
        (length(get(whole, tid, p)) < min_len && !(tid in extras)) || continue
        push!(out, TrackIssue("short",
            Dict{String,Any}("op" => "track.remove", "trackIds" => [tid]),
            [tid], first(p)[1], first(p)[2],
            Float64(min_len - length(p)) / min_len,
            "only $(length(p)) timepoint(s)",
            "Track $tid is too short to measure. Link it to a neighbour, or remove it."))
    end

    sort!(out; by = i -> -i.severity)
    out
end

"""
    track_issues_for(props_path, pixel_res; kwargs...) -> Vector{TrackIssue}

`find_track_issues` against a cell table on disk. Reads only the columns it needs and converts
centroids to µm through the shared `scale_centroids!`, so distances here mean the same thing as in
`track_measures` and the spatial tasks.
"""
function track_issues_for(props_path::AbstractString, pixel_res::AbstractVector{<:Real};
                          kwargs...)::Vector{TrackIssue}
    lp = label_props(props_path)
    ("track_id" in col_names(lp; data_type = :obs)) || return TrackIssue[]
    spatial  = centroid_columns(lp; order = [:x, :y, :z])
    temporal = temporal_columns(lp)
    isempty(temporal) && return TrackIssue[]
    select_cols(lp, vcat(spatial, temporal, ["track_id"]))
    df = as_df(lp; include_x = false, include_obs = true)
    scale_centroids!(df, pixel_res)
    t_col = first(temporal)
    t_col == "centroid_t" || (df[!, :centroid_t] = df[!, Symbol(t_col)])
    add_cell_volumes!(df, props_path, pixel_res)
    find_track_issues(df, spatial; kwargs...)
end

"""Plain-data form of a `TrackIssue`, for the API/UI (and so the op is submittable verbatim)."""
issue_to_dict(i::TrackIssue) = Dict{String,Any}(
    "kind" => i.kind, "op" => i.op, "trackIds" => i.track_ids,
    "atT" => i.at_t, "centroid" => i.centroid,
    "severity" => round(i.severity; digits = 3), "reason" => i.reason, "advice" => i.advice, "lost" => i.lost)
