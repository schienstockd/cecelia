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

"""One undoable action: what it changed at timepoint `t`, per plane."""
struct LabelEdit
    seq::Int
    kind::String
    t::Int
    cell::Int                                        # the cell it left behind; 0 for a delete
    planes::Vector{Pair{Int,Vector{LabelEditRun}}}
end

"""
What an edit log says now. `edits` are in force and not in the store yet, oldest first; `undone` can be
redone, last one first. `runs` is `edits` by `(t, z)`, in order — what a mask read needs. `applied`: edits
of this log were written into the store, so the store's own mark says whether they belong together.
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

const LABEL_EDIT_KINDS = ("draw", "merge", "delete")

_parse_edit(e) = LabelEdit(Int(e["seq"]), String(e["kind"]), Int(e["t"]), Int(e["cell"]),
    [Int(p["z"]) => [LabelEditRun(Int(r[1]), Int(r[2]), Int(r[3]), UInt32(r[4]), UInt32(r[5]))
                     for r in p["runs"]] for p in e["planes"]])

"""
    fold_label_edits(lines) -> Union{LabelEditState,Nothing}

Replay a log's lines. A `log` line starts over (the mask was replaced), an edit line adds an edit and
drops what could be redone, `undo` / `redo` move the edit they name (`of`) — naming it keeps the two
stacks right when a torn line was skipped on read. An `applied` line retires every edit up to `upTo`: they
are in the store now and can't be undone here. `nothing` when there is no `log` line.
"""
function fold_label_edits(lines)::Union{LabelEditState,Nothing}
    head = nothing
    edits, undone = LabelEdit[], LabelEdit[]
    seq, top, applied = 0, 0, false
    for l in lines
        kind = String(get(l, "kind", ""))
        if kind == "log"
            head = l
            empty!(edits); empty!(undone)
            seq, top, applied = Int(get(l, "seq", 0)), Int(l["maxId"]), false
            continue
        end
        head === nothing && continue
        seq = max(seq, Int(l["seq"]))
        if kind in LABEL_EDIT_KINDS
            e = _parse_edit(l)
            push!(edits, e); empty!(undone)
            top = max(top, e.cell)
        elseif kind == "undo" && !isempty(edits) && last(edits).seq == Int(l["of"])
            push!(undone, pop!(edits))
        elseif kind == "redo" && !isempty(undone) && last(undone).seq == Int(l["of"])
            push!(edits, pop!(undone))
        elseif kind == "applied"
            filter!(e -> e.seq > Int(l["upTo"]), edits); empty!(undone)
            applied = true
        end
    end
    head === nothing && return nothing
    runs = Dict{Tuple{Int,Int},Vector{LabelEditRun}}()
    for e in edits, (z, rs) in e.planes
        append!(get!(() -> LabelEditRun[], runs, (e.t, z)), rs)
    end
    LabelEditState(String(head["id"]), String(head["storeRev"]), String(head["checksum"]), seq, top + 1,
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
with this log (`write_label_edits_mark`, zarr_utils.py). Before the first update the log knows the mask by its
fingerprint, or by its pixels when the fingerprint moved.
"""
function label_edits_match(st::LabelEditState, store::AbstractString)::Bool
    mark = get(something(cecelia_attrs(series_base(store)), (;)), :labelEdits, nothing)
    mark isa AbstractDict && string(get(mark, :log, "")) == st.id && return true
    !st.applied && (st.store_rev == store_rev(store) || st.checksum == label_store_checksum(store))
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

"""Append one edit; `planes` is `z => runs`. Returns its number."""
function append_label_edit!(task_dir::AbstractString, value_name::AbstractString, st::LabelEditState;
                            kind::AbstractString, t::Integer, cell::Integer, planes, by::AbstractString = "")
    kind in LABEL_EDIT_KINDS || throw(ArgumentError("unknown label edit: $kind"))
    seq = st.seq + 1
    append_jsonl!(label_edits_path(task_dir, value_name),
        [Dict("kind" => kind, "seq" => seq, "at" => string(now()), "by" => by, "t" => t, "cell" => cell,
              "planes" => [Dict("z" => z, "runs" => [(r.x, r.y, r.len, r.before, r.after) for r in rs])
                           for (z, rs) in planes])])
    seq
end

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

"""Log that every edit up to number `up_to` is in the store now."""
mark_label_edits_applied!(task_dir::AbstractString, value_name::AbstractString, st::LabelEditState,
                          up_to::Integer; by::AbstractString = "") =
    append_jsonl!(label_edits_path(task_dir, value_name),
        [Dict("kind" => "applied", "seq" => st.seq + 1, "upTo" => up_to, "at" => string(now()), "by" => by)])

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
    for i in eachindex(shape)
        shape[i] || continue
        (keep_neighbours && before[i] != 0 && before[i] != cell) || (after[i] = cell)
    end
    any(==(cell), after) || throw(ArgumentError("Other cells already cover that shape"))
    after == before && throw(ArgumentError("That outline is already there"))
    (; outcome, cell = Int(cell), after)
end
