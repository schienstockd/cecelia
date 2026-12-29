# ── label_edits — hand edits drawn on a mask, kept in a log until they are applied ───────────
#
# The engine behind the viewer's Edit mode (docs/todo/CORRECTION_DIRECT_PLAN.md, P2). An edit never
# touches the labels store: it is appended to `corrections/edits_{vn}.jsonl`, and every read of the mask
# lays the log over the stored pixels (`apply_label_edits!`). Undo is the same log read one entry shorter.
# *Update measures* (label_update.jl) writes a new store with the edits in it and logs them as `applied`.
#
# Why not write the store per stroke: a store is only ever replaced whole, and the server's chunk cache
# recognises it by its level directory, which an in-place chunk write leaves unchanged.
#
# Hand edits of the TRACKS are lines of the same log, in one undo order (docs/todo/TRACK_DIRECT_PLAN.md). What
# they mean for the cell table is `tracking/track_edits.jl`.
#
# Pixel reads live in `api/src/label_edits_api.jl` (this package has no Zarr); everything here works on
# plain arrays, so the geometry is tested without a store. All coordinates are 0-based level-0 pixels.

using Dates: now

"""The edit log of one segmentation. Beside the correction journal (`label_corrections_path`), which
records what was APPLIED to the store."""
label_edits_path(task_dir::AbstractString, value_name::AbstractString) =
    joinpath(corrections_dir(task_dir), "edits_" * string(value_name) * ".jsonl")

"""`len` pixels of one row, from (`x`, `y`), that went from id `before` to id `after`."""
struct LabelEditRun
    x::Int
    y::Int
    len::Int
    before::UInt32
    after::UInt32
end

"""A cell that changed its track; 0 = without one."""
const TrackChange = @NamedTuple{label::Int, before::Int, after::Int}

"""
The track part of an edit. `ops` (`TRACK_OP_KINDS`) are what is replayed, `changes` what they did when the edit
was made, `cells` what was meant, by cell labels (`track_edit`), which outlive a new tracking run. `stamp`
names the tracks it was made on (`track_stamp`).
"""
struct TrackEdit
    cells::Dict{String,Any}
    ops::Vector{Dict{String,Any}}
    changes::Vector{TrackChange}
    stamp::String
end

"""One undoable action: what it changed at timepoint `t`, per plane, and what it did to the tracks."""
struct LabelEdit
    seq::Int
    kind::String
    t::Int
    cell::Int                                        # the cell it made or changed (a split: the new one); 0 for a delete or an erase
    planes::Vector{Pair{Int,Vector{LabelEditRun}}}   # empty: it changed tracks only
    gone::Vector{Int}                                # cells it left without a pixel
    isnew::Bool                                      # `cell` did not exist before
    track::Union{TrackEdit,Nothing}
end

"""
What an edit log says now. `edits` are in force and not in the store yet, oldest first; `undone` can be
redone, last one first. `runs` is `edits` by `(t, z)`, in order — what a mask read needs. `applied`: edits
of this log were written into the store. `store_rev` / `checksum`: the mask the log goes with, the one it began on
or the one the latest update left (empty when that update did not record it).
"""
struct LabelEditState
    id::String
    store_rev::String
    checksum::String
    seq::Int                                         # last line's number, undo and redo lines included
    next_id::Int                                     # above every id of the mask and of any edit ever made
    edits::Vector{LabelEdit}
    undone::Vector{LabelEdit}
    runs::Dict{Tuple{Int,Int},Vector{LabelEditRun}}
    applied::Bool
end

const LABEL_EDIT_KINDS = ("draw", "paint", "erase", "split", "fill", "merge", "delete")
const TRACK_EDIT_KINDS = ("track_link", "track_give_back", "track_break", "track_points_remove", "track_remove", "track_start", "track_add")

# `top`: the highest id before this edit. A new cell always got the next one, so older lines tell it too.
function _parse_edit(e, top::Int)
    kind, cell = String(e["kind"]), Int(e["cell"])
    planes = [Int(p["z"]) => [LabelEditRun(Int(r[1]), Int(r[2]), Int(r[3]), UInt32(r[4]), UInt32(r[5]))
                              for r in p["runs"]] for p in get(e, "planes", ())]
    # A line from before `gone` was kept: a merge and a delete take every pixel of their cells at `t`. An erase or
    # a stroke over a neighbour may have too, but its runs can't tell.
    gone = haskey(e, "gone") ? Int[Int(i) for i in e["gone"]] : kind in ("merge", "delete") ?
           sort!(collect(Set(Int(r.before) for (_, rs) in planes for r in rs if r.before != 0 && r.before != cell))) : Int[]
    LabelEdit(Int(e["seq"]), kind, Int(e["t"]), cell, planes, gone, kind in LABEL_EDIT_KINDS && cell > top,
              haskey(e, "track") ? _parse_track_part(e["track"]) : nothing)
end

_plain(d) = Dict{String,Any}(String(k) => v isa AbstractVector ? collect(v) : v for (k, v) in pairs(d))
_parse_track_part(d) = TrackEdit(_plain(d["cells"]), [_plain(op) for op in d["ops"]],
    TrackChange[(label = Int(c[1]), before = Int(c[2]), after = Int(c[3])) for c in d["changes"]], String(d["stamp"]))

"""
    fold_label_edits(lines) -> Union{LabelEditState,Nothing}

Replay a log's lines. A `log` line starts over (the mask was replaced), an edit line adds an edit and
drops what could be redone, `undo` / `redo` move the edit they name (`of`) — naming it keeps the two
stacks right when a torn line was skipped on read. An `applied` line retires every edit up to `upTo`: they
are in the store now and can't be undone here. A `retire` line takes the track part off the edits it names (`of`),
which leaves nothing of an edit without pixels, and ends the redo. `nothing` when there is no `log` line.
"""
function fold_label_edits(lines)::Union{LabelEditState,Nothing}
    head = nothing
    edits, undone = LabelEdit[], LabelEdit[]
    seq, top, applied = 0, 0, false
    rev, checksum = "", ""
    for l in lines
        kind = String(get(l, "kind", ""))
        if kind == "log"
            head = l
            empty!(edits); empty!(undone)
            seq, top, applied = Int(get(l, "seq", 0)), Int(l["maxId"]), false
            rev, checksum = String(l["storeRev"]), String(l["checksum"])
            continue
        end
        head === nothing && continue
        seq = max(seq, Int(l["seq"]))
        if kind in LABEL_EDIT_KINDS || kind in TRACK_EDIT_KINDS
            e = _parse_edit(l, top)
            push!(edits, e); empty!(undone)
            top = max(top, e.cell)
        elseif kind == "undo" && !isempty(edits) && last(edits).seq == Int(l["of"])
            push!(undone, pop!(edits))
        elseif kind == "redo" && !isempty(undone) && last(undone).seq == Int(l["of"])
            push!(edits, pop!(undone))
        elseif kind == "applied"
            filter!(e -> e.seq > Int(l["upTo"]), edits); empty!(undone)
            applied = true
            rev, checksum = String(get(l, "storeRev", "")), String(get(l, "checksum", ""))
        elseif kind == "retire"
            off = Set(Int.(l["of"]))
            map!(e -> e.seq in off ? LabelEdit(e.seq, e.kind, e.t, e.cell, e.planes, e.gone, e.isnew, nothing) : e,
                 edits, edits)
            filter!(e -> !isempty(e.planes) || e.track !== nothing, edits); empty!(undone)
        end
    end
    head === nothing && return nothing
    runs = Dict{Tuple{Int,Int},Vector{LabelEditRun}}()
    for e in edits, (z, rs) in e.planes
        append!(get!(() -> LabelEditRun[], runs, (e.t, z)), rs)
    end
    LabelEditState(String(head["id"]), rev, checksum, seq, top + 1,
                   edits, undone, runs, applied)
end

"""
    load_label_edits(task_dir, value_name) -> Union{LabelEditState,Nothing}

The log's current state, or `nothing` without a log. Says nothing about whether the log belongs to the
mask on disk: that is `label_edits_match`.
"""
load_label_edits(task_dir::AbstractString, value_name::AbstractString) =
    fold_label_edits([Dict{String,Any}(string(k) => v for (k, v) in pairs(l))
                      for l in read_jsonl(label_edits_path(task_dir, value_name))])

"""
    label_store_checksum(store) -> String

A hash of a store's level-0 chunk files (`files_content_hash`). Survives what moves `store_rev` without
changing a pixel (a copied project, a rewritten pixel size); a re-segmentation changes it.
"""
function label_store_checksum(store::AbstractString)::String
    root = joinpath(series_base(store), "0")
    files_content_hash(sort!([replace(relpath(f, root), '\\' => '/') => f for f in chunk_files(root)]))
end

"""
    label_edits_match(st, store) -> Bool

Do this log's edits belong on the mask at `store`? Yes when an update wrote earlier ones into it and marked it
with this log (`write_label_edits_mark`, zarr_utils.py). Otherwise the log knows the mask it began on, or the
one its latest update left, by its fingerprint, or by its pixels when the fingerprint moved.
"""
function label_edits_match(st::LabelEditState, store::AbstractString)::Bool
    mark = get(something(cecelia_attrs(series_base(store)), (;)), :labelEdits, nothing)
    mark isa AbstractDict && string(get(mark, :log, "")) == st.id && return true
    !isempty(st.checksum) && (st.store_rev == store_rev(store) || st.checksum == label_store_checksum(store))
end

"""
    pending_label_edits(task_dir, value_name, store) -> Int

Edits drawn on the mask at `store` that are not in it yet.
"""
function pending_label_edits(task_dir::AbstractString, value_name::AbstractString, store::AbstractString)
    st = load_label_edits(task_dir, value_name)
    (st === nothing || isempty(st.edits) || !label_edits_match(st, store)) ? 0 : length(st.edits)
end

"""Start a log on the mask at `store`, whose highest id is `max_id`. `seq` continues the numbering of
the log it replaces, so a viewer that cached a mask by number never sees one reused."""
function start_label_edits!(task_dir::AbstractString, value_name::AbstractString, store::AbstractString;
                            max_id::Integer, rev::AbstractString = store_rev(store), seq::Integer = 0,
                            by::AbstractString = "")
    checksum = label_store_checksum(store)
    store_rev(store) == rev || throw(ArgumentError("The mask was replaced meanwhile. Try again."))
    append_jsonl!(label_edits_path(task_dir, value_name),
        [Dict("kind" => "log", "id" => gen_uid(12), "seq" => seq, "at" => string(now()), "by" => by,
              "storeRev" => rev, "checksum" => checksum,
              "maxId" => max_id)])
end

"""Append one edit; `planes` is `z => runs`, `gone` the cells it leaves without a pixel, `track` its track part.
Returns its number."""
function append_label_edit!(task_dir::AbstractString, value_name::AbstractString, st::LabelEditState;
                            kind::AbstractString, t::Integer, cell::Integer, planes = (), gone = nothing,
                            track::Union{TrackEdit,Nothing} = nothing, by::AbstractString = "")
    kind in LABEL_EDIT_KINDS || (kind in TRACK_EDIT_KINDS && track !== nothing) ||
        throw(ArgumentError("unknown label edit: $kind"))
    seq = st.seq + 1
    line = Dict{String,Any}("kind" => kind, "seq" => seq, "at" => string(now()), "by" => by, "t" => t, "cell" => cell)
    isempty(planes) || (line["planes"] = [Dict("z" => z, "runs" => [(r.x, r.y, r.len, r.before, r.after) for r in rs])
                                          for (z, rs) in planes])
    gone === nothing || (line["gone"] = gone)
    track === nothing || (line["track"] = Dict("cells" => track.cells, "ops" => track.ops, "stamp" => track.stamp,
        "changes" => [(c.label, c.before, c.after) for c in track.changes]))
    append_jsonl!(label_edits_path(task_dir, value_name), [line])
    seq
end

"""Take the track part off the edits numbered `seqs`; their outlines stay. For edits made on tracks since replaced."""
retire_track_edits!(task_dir::AbstractString, value_name::AbstractString, st::LabelEditState, seqs;
                    by::AbstractString = "") =
    append_jsonl!(label_edits_path(task_dir, value_name),
        [Dict("kind" => "retire", "seq" => st.seq + 1, "of" => collect(Int, seqs), "at" => string(now()), "by" => by)])

"""Take the last edit back (`:undo`) or put the last undone one in again (`:redo`). Returns that edit,
or `nothing` when there is none."""
function step_label_edits!(task_dir::AbstractString, value_name::AbstractString, st::LabelEditState,
                           way::Symbol; by::AbstractString = "")::Union{LabelEdit,Nothing}
    way in (:undo, :redo) || throw(ArgumentError("way must be :undo or :redo, got $way"))
    stack = way === :undo ? st.edits : st.undone
    isempty(stack) && return nothing
    append_jsonl!(label_edits_path(task_dir, value_name),
        [Dict("kind" => string(way), "seq" => st.seq + 1, "of" => last(stack).seq,
              "at" => string(now()), "by" => by)])
    last(stack)
end

"""Log that every edit up to number `up_to` is in the store now. `run_id`: the task that put them there; `rev` and
`checksum` (`store_rev`, `label_store_checksum`): the mask it left, by which the log finds it again."""
mark_label_edits_applied!(task_dir::AbstractString, value_name::AbstractString, st::LabelEditState,
                          up_to::Integer; by::AbstractString = "", run_id::AbstractString = "",
                          rev::AbstractString = "", checksum::AbstractString = "") =
    append_jsonl!(label_edits_path(task_dir, value_name),
        [Dict("kind" => "applied", "seq" => st.seq + 1, "upTo" => up_to, "at" => string(now()), "by" => by,
              "runId" => run_id, "storeRev" => rev, "checksum" => checksum)])

# ── Pixels ────────────────────────────────────────────────────────────────────

"""
    apply_label_edits!(plane, runs; x0 = 0, y0 = 0, stride = 1) -> plane

Lay `runs` over one plane of a mask read. `plane[1, 1]` is pixel (`x0`, `y0`) of the pyramid level with
XY `stride`, whose pixels are every `stride`-th level-0 pixel from 0 (`write_multiscale_pyramid`).
"""
function apply_label_edits!(plane::AbstractMatrix{UInt32}, runs; x0::Int = 0, y0::Int = 0, stride::Int = 1)
    nx, ny = size(plane)
    for r in runs
        r.y % stride == 0 || continue
        j = r.y ÷ stride - y0 + 1
        1 <= j <= ny || continue
        lo = max(cld(r.x, stride) - x0 + 1, 1)
        hi = min(fld(r.x + r.len - 1, stride) - x0 + 1, nx)
        for i in lo:hi
            plane[i, j] = r.after
        end
    end
    plane
end

"""The pixels that differ between two versions of a window whose corner is (`x0`, `y0`), as row runs."""
function label_edit_runs(before::AbstractMatrix{UInt32}, after::AbstractMatrix{UInt32};
                         x0::Int = 0, y0::Int = 0)::Vector{LabelEditRun}
    size(before) == size(after) || throw(DimensionMismatch("windows differ in size"))
    out = LabelEditRun[]
    nx, ny = size(before)
    for j in 1:ny
        i = 1
        while i <= nx
            b, a = before[i, j], after[i, j]
            if b == a
                i += 1
                continue
            end
            k = i
            while k < nx && before[k + 1, j] == b && after[k + 1, j] == a
                k += 1
            end
            push!(out, LabelEditRun(x0 + i - 1, y0 + j - 1, k - i + 1, b, a))
            i = k + 1
        end
    end
    out
end

"""
    rasterise_outline(points, nx, ny) -> Union{Nothing, (; x0, y0, mask)}

The pixels inside a closed outline (`(x, y)` in image pixels, pixel `i` spanning `i` to `i + 1`), cut to
an `nx` × `ny` image; a pixel is in when its centre is. The outline closes itself. Nonzero winding, so a
hand-drawn loop whose ends cross over still fills. `nothing` when no centre is inside.
"""
function rasterise_outline(points::AbstractVector{<:Tuple{Real,Real}}, nx::Int, ny::Int)
    length(points) >= 3 || return nothing
    all(p -> isfinite(p[1]) && isfinite(p[2]), points) || return nothing
    xs, ys = first.(points), last.(points)
    x0, x1 = floor(Int, clamp(minimum(xs), 0, nx)), min(ceil(Int, clamp(maximum(xs), 0, nx)), nx) - 1
    y0, y1 = floor(Int, clamp(minimum(ys), 0, ny)), min(ceil(Int, clamp(maximum(ys), 0, ny)), ny) - 1
    (x1 < x0 || y1 < y0) && return nothing
    mask = falses(x1 - x0 + 1, y1 - y0 + 1)
    cross = Tuple{Float64,Int}[]
    for y in y0:y1
        yc = y + 0.5
        empty!(cross)
        for k in eachindex(points)
            (ax, ay), (bx, by) = points[k], points[mod1(k + 1, length(points))]
            (ay <= yc) == (by <= yc) && continue
            push!(cross, (ax + (yc - ay) * (bx - ax) / (by - ay), by > ay ? 1 : -1))
        end
        sort!(cross)
        wind = 0
        for k in 1:length(cross) - 1
            wind += cross[k][2]
            wind == 0 && continue
            # centres in [left, right)
            lo = clamp(ceil(Int, cross[k][1] - 0.5), x0, x1 + 1)
            hi = clamp(ceil(Int, cross[k + 1][1] - 0.5) - 1, x0 - 1, x1)
            lo <= hi && (mask[(lo - x0 + 1):(hi - x0 + 1), y - y0 + 1] .= true)
        end
    end
    any(mask) ? (; x0, y0, mask) : nothing
end

"""Do two shapes mean the same cell: they share at least half of the smaller one. Grazing a cell while
tracing the one beside it does not count."""
function shapes_overlap(a::AbstractMatrix{Bool}, b::AbstractMatrix{Bool})::Bool
    small = min(count(a), count(b))
    small > 0 && 2 * count(a .& b) >= small
end

"""
    draw_label(before, shape, selected, nearby, new_id; keep_neighbours = true)
        -> (; outcome, cell, after)

Put a drawn `shape` on `before` (one window of a plane). It is the selected cell when it overlaps it
here (`"replaced"`: the old outline goes), or, when that cell is not on this plane, where it is on the
nearest one it is on (`nearby`, → `"added"`). Otherwise it is the new cell `new_id` (`"new"`). The window must
hold all of `shape`, of the selected cell on this plane, and of `nearby`.

Throws `ArgumentError`, worded for the user, when nothing would change.
"""
function draw_label(before::AbstractMatrix{UInt32}, shape::AbstractMatrix{Bool}, selected::Integer,
                    nearby::Union{AbstractMatrix{Bool},Nothing}, new_id::Integer;
                    keep_neighbours::Bool = true)
    here = selected > 0 ? before .== UInt32(selected) : falses(size(before))
    outcome = any(here) ? (shapes_overlap(shape, here) ? "replaced" : "new") :
              nearby !== nothing && shapes_overlap(shape, nearby) ? "added" : "new"
    cell = UInt32(outcome == "new" ? new_id : selected)
    after = Matrix{UInt32}(before)
    outcome == "replaced" && (after[here] .= 0)
    _cover!(after, before, shape, cell, keep_neighbours)
    after == before && throw(ArgumentError("That outline is already there"))
    (; outcome, cell = Int(cell), after)
end

# Give `cell` the pixels of `shape`; `ArgumentError` when it is nowhere in the window afterwards.
function _cover!(after, before, shape, cell::UInt32, keep_neighbours::Bool)
    for i in eachindex(shape)
        shape[i] || continue
        (keep_neighbours && before[i] != 0 && before[i] != cell) || (after[i] = cell)
    end
    any(==(cell), after) || throw(ArgumentError("Other cells already cover that shape"))
    after
end

# Squared distance from (`x`, `y`) to the segment `a`–`b`.
function _seg_dist2(x::Real, y::Real, a, b)::Float64
    dx, dy = b[1] - a[1], b[2] - a[2]
    l2 = dx^2 + dy^2
    u = l2 > 0 ? clamp(((x - a[1]) * dx + (y - a[2]) * dy) / l2, 0.0, 1.0) : 0.0
    (x - a[1] - u * dx)^2 + (y - a[2] - u * dy)^2
end

"""
    rasterise_brush(points, diameter, nx, ny) -> Union{Nothing, (; x0, y0, mask)}

The pixels a round brush covers on its way through `points`, cut to an `nx` × `ny` image; a pixel is in
when its centre is. A brush thinner than a pixel's diagonal still covers the pixel it is on.
"""
function rasterise_brush(points::AbstractVector{<:Tuple{Real,Real}}, diameter::Real, nx::Int, ny::Int)
    (isempty(points) || !isfinite(diameter)) && return nothing
    all(p -> isfinite(p[1]) && isfinite(p[2]), points) || return nothing
    r = max(diameter / 2, sqrt(0.5))
    # first and last pixel whose centre is within `r` of the span lo … hi
    px(lo, hi, n) = (ceil(Int, clamp(lo - r - 0.5, 0, n)), floor(Int, clamp(hi + r - 0.5, -1, n - 1)))
    x0, x1 = px(minimum(first, points), maximum(first, points), nx)
    y0, y1 = px(minimum(last, points), maximum(last, points), ny)
    (x1 < x0 || y1 < y0) && return nothing
    mask = falses(x1 - x0 + 1, y1 - y0 + 1)
    for k in 1:max(length(points) - 1, 1)
        a, b = points[k], points[min(k + 1, length(points))]
        xa, xb = px(min(a[1], b[1]), max(a[1], b[1]), nx)
        ya, yb = px(min(a[2], b[2]), max(a[2], b[2]), ny)
        for y in ya:yb, x in xa:xb
            _seg_dist2(x + 0.5, y + 0.5, a, b) <= r^2 && (mask[x - x0 + 1, y - y0 + 1] = true)
        end
    end
    any(mask) ? (; x0, y0, mask) : nothing
end

"""Give cell `cell` the pixels of a brush stroke. → the window after it; `ArgumentError`, worded for the
user, when nothing would change."""
function paint_label(before::AbstractMatrix{UInt32}, shape::AbstractMatrix{Bool}, cell::Integer;
                     keep_neighbours::Bool = true)::Matrix{UInt32}
    after = _cover!(Matrix{UInt32}(before), before, shape, UInt32(cell), keep_neighbours)
    after == before && throw(ArgumentError("Nothing to add there"))
    after
end

"""Take the pixels of a brush stroke from cells `ids`, or from every cell when `ids` is empty. → the
window after it; `ArgumentError`, worded for the user, when nothing would change."""
function erase_label(before::AbstractMatrix{UInt32}, shape::AbstractMatrix{Bool}, ids)::Matrix{UInt32}
    after = Matrix{UInt32}(before)
    for i in eachindex(shape)
        shape[i] && (isempty(ids) || before[i] in ids) && (after[i] = 0)
    end
    after == before && throw(ArgumentError(isempty(ids) ? "No cell to erase there" :
                                           "The selected cell isn't there"))
    after
end

"""
    split_label(cell, a, b, z) -> Union{Nothing, BitArray{3}}

Cut a cell, on every plane, along the line a user dragged from `a` to `b` on plane `z` (1-based). `cell`
is the cell in a window (x, y, plane), `a` and `b` are in that window's pixels. → the voxels of the
smaller part, or `nothing` when the drag does not go through the cell.

The line goes on past the ends of the drag, since the cell is wider on other planes. A bend of the cell
that this longer line also meets stays with the part it is joined to: it was not cut.
"""
function split_label(cell::AbstractArray{Bool,3}, a::Tuple{Real,Real}, b::Tuple{Real,Real}, z::Int)
    dx, dy = b[1] - a[1], b[2] - a[2]
    side(I) = dx * (I[2] - 0.5 - a[2]) - dy * (I[1] - 0.5 - a[1]) > 0
    steps = [CartesianIndex(1, 0, 0), CartesianIndex(0, 1, 0), CartesianIndex(0, 0, 1)]
    steps = [steps; .-steps]
    comp = zeros(Int, size(cell))              # connected pieces, never across the line
    sides, sizes, cut = Bool[], Int[], Bool[]  # per piece; `cut`: the drag itself runs along it
    joins = Tuple{Int,Int}[]                   # pieces that touch across the line
    stack = CartesianIndex{3}[]
    for start in CartesianIndices(cell)
        (cell[start] && comp[start] == 0) || continue
        push!(sides, side(start)); push!(sizes, 0); push!(cut, false)
        c = length(sides)
        comp[start] = c; push!(stack, start)
        while !isempty(stack)
            I = pop!(stack)
            sizes[c] += 1
            I[3] == z && _seg_dist2(I[1] - 0.5, I[2] - 0.5, a, b) <= 1 && (cut[c] = true)
            for d in steps
                J = I + d
                (checkbounds(Bool, cell, J) && cell[J]) || continue
                if side(J) != sides[c]
                    comp[J] > 0 && push!(joins, (c, comp[J]))
                elseif comp[J] == 0
                    comp[J] = c; push!(stack, J)
                end
            end
        end
    end
    any(cut .& sides) && any(cut .& .!sides) || return nothing
    near = [Int[] for _ in sides]
    for (c, d) in joins; push!(near[c], d); push!(near[d], c); end
    # outward from the pieces the drag cut: what is joined to one goes with it, a loose piece by its side
    part, seen, queue = copy(sides), copy(cut), findall(cut)
    while !isempty(queue)
        c = popfirst!(queue)
        for d in near[c]
            seen[d] && continue
            seen[d] = true; part[d] = part[c]; push!(queue, d)
        end
    end
    small = sum(sizes[part]) < sum(sizes[.!part])
    BitArray(c > 0 && part[c] == small for c in comp)
end

# How far each pixel is inside (positive) or outside (negative) a shape's outline, in pixels. Exact: the
# nearest pixel of the other kind down each column, then across the columns.
function _signed_distance(mask::AbstractMatrix{Bool})::Matrix{Float64}
    nx, ny = size(mask)
    far = nx + ny
    function dist2(target)
        g = fill(far, nx, ny)
        for x in 1:nx
            for y in 1:ny; g[x, y] = target[x, y] ? 0 : y > 1 ? min(g[x, y-1] + 1, far) : far; end
            for y in ny-1:-1:1; g[x, y] = min(g[x, y], g[x, y+1] + 1); end
        end
        [minimum(g[i, y]^2 + (x - i)^2 for i in 1:nx) for x in 1:nx, y in 1:ny]
    end
    # half a pixel: the outline runs between the two kinds of pixel
    ifelse.(mask, sqrt.(dist2(.!mask)) .- 0.5, 0.5 .- sqrt.(dist2(mask)))
end

"""
    interpolate_shape(a, b, w) -> (; x0, y0, mask)

The shape a fraction `w` of the way from `a` to `b` (each `(; x0, y0, mask)`, in image pixels): their signed
distance maps are averaged, and what comes out positive is inside (shape-based interpolation: Raya & Udupa,
IEEE Trans Med Imaging 9(1):32-42, 1990, doi:10.1109/42.52980).

Two that share half of the smaller one (Draw's rule for the same cell) are averaged where they are, and what both
have is in the result. Two that share less are a cell that lies elsewhere on the next plane: `b` is first laid on
`a` where they share most (`_best_shift`) and the result put that fraction of the way back, so the cell moves
across instead of vanishing in the middle. A body that stays put under branches larger than itself is taken for
one that moved. Checked on real masks: `docs/todo/CORRECTION_DIRECT_PLAN.md` → *Fill planes between, checked*.
"""
function interpolate_shape(a, b, w::Real)
    s = 2 * _shared_pixels(a, b) >= min(count(a.mask), count(b.mask)) ? (0, 0) : _best_shift(a, b)
    ka = round.(Int, w .* s)                  # whole pixels, so what they share stays shared
    kb = ka .- s
    lo = min.((a.x0, a.y0) .+ ka, (b.x0, b.y0) .+ kb) .- 1
    hi = max.((a.x0, a.y0) .+ ka .+ size(a.mask), (b.x0, b.y0) .+ kb .+ size(b.mask))
    function inside_by(s, k)
        m = falses((hi .- lo .+ 1)...)
        m[(s.x0 + k[1] - lo[1]) .+ axes(s.mask, 1), (s.y0 + k[2] - lo[2]) .+ axes(s.mask, 2)] = s.mask
        _signed_distance(m)
    end
    mask = (1 - w) .* inside_by(a, ka) .+ w .* inside_by(b, kb) .> 0
    ix, iy = extrema(i -> i[1], findall(mask)), extrema(i -> i[2], findall(mask))
    (; x0 = lo[1] + ix[1] - 1, y0 = lo[2] + iy[1] - 1, mask = mask[ix[1]:ix[2], iy[1]:iy[2]])
end

function _shared_pixels(a, b)
    xs, ys = ntuple(d -> intersect(((s.x0, s.y0)[d] .+ (0:size(s.mask, d)-1) for s in (a, b))...), 2)
    count(view(a.mask, xs .- a.x0 .+ 1, ys .- a.y0 .+ 1) .& view(b.mask, xs .- b.x0 .+ 1, ys .- b.y0 .+ 1))
end

# How far to move `a` for it to share most pixels with `b`; the shortest such move. The pixels shared at every
# move are counted row by row: two runs share 1, 2, … up to the shorter one, then down again, which is four
# steps in the second difference.
function _best_shift(a, b)
    rows(s) = [(Int(r.x), Int(r.len), Int(r.y)) for r in label_edit_runs(zeros(UInt32, size(s.mask)), UInt32.(s.mask))]
    (na, ma), (nb, mb) = size(a.mask), size(b.mask)
    n = zeros(Int, na + nb + 1, ma + mb - 1)               # move by (i - na, j - ma), window to window
    for (xa, la, ya) in rows(a), (xb, lb, yb) in rows(b)
        i, j = xb - xa - la + 1 + na, yb - ya + ma
        n[i, j] += 1; n[i+la, j] -= 1; n[i+lb, j] -= 1; n[i+la+lb, j] += 1
    end
    cumsum!(n, n; dims = 1); cumsum!(n, n; dims = 1)
    top = maximum(n)
    moves = [(b.x0 - a.x0 + I[1] - na, b.y0 - a.y0 + I[2] - ma) for I in CartesianIndices(n) if n[I] == top]
    argmin(m -> m[1]^2 + m[2]^2, moves)
end
