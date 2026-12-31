# ── Flags the user looked at and called fine ──────────────────────────────────────────────────────
#
# `find_track_issues` scans again on every load, so a flag the user has judged must be recognised in the
# next scan. Track ids change with every edit, so a flag is known by the CELLS it asks about, with their
# frame and position: after a new segmentation or a redrawn outline it is another question, and is asked
# again. Record: `corrections/fine_{vn}.jsonl`, append-only, last line per flag counts.

using Dates: now

const FlagCell = @NamedTuple{label::Int, t::Int, pos::Vector{Float64}}

"""
    flag_cells(df, spatial, issues) -> Vector{Vector{FlagCell}}

The cells each flag asks about, read from its op: for a join the last cell of the first track and the first of
the second, for a split the cells either side of the step, for a removal the track's first and last (and for a cell
tracked twice, after those, the one where the two tracks come together), for a cell without a track that cell. `df` is the
frame the issues were found in (µm). An op it can't place gives no cells.
"""
function flag_cells(df::DataFrame, spatial::Vector{String}, issues::AbstractVector{TrackIssue})::Vector{Vector{FlagCell}}
    named = Set(Iterators.flatten(_flag_tracks(i.op) for i in issues))
    tids, ts, labs = df[!, :track_id], df[!, :centroid_t], df[!, :label]
    coords = [df[!, Symbol(c)] for c in spatial]
    by_track = Dict{Int,Vector{FlagCell}}()
    for r in eachindex(tids)
        _is_untracked(tids[r]) && continue
        tid = Int(round(Float64(tids[r])))
        tid in named || continue
        push!(get!(by_track, tid, FlagCell[]), (label = Int(round(Float64(labs[r]))),
              t = Int(round(Float64(ts[r]))), pos = Float64[Float64(c[r]) for c in coords]))
    end
    foreach(cells -> sort!(cells; by = c -> (c.t, c.label)), values(by_track))
    alone = Set(Int(l) for i in issues if i.op["op"] == "points.add" for l in _op_labels(i.op))
    by_label = Dict{Int,FlagCell}()
    isempty(alone) || for r in eachindex(labs)
        l = Int(round(Float64(labs[r])))
        l in alone && (by_label[l] = (label = l, t = Int(round(Float64(ts[r]))), pos = Float64[Float64(c[r]) for c in coords]))
    end
    [i.op["op"] == "points.add" ? [by_label[l] for l in _op_labels(i.op) if haskey(by_label, l)] :
     vcat(_op_cells(i.op, by_track), i.kind == "duplicate" && i.op["op"] == "track.remove" ?
          filter(c -> c.t == i.at_t, get(by_track, first(i.track_ids), FlagCell[])) : FlagCell[]) for i in issues]
end

# the tracks an op names, a single one (`trackId`) included
_flag_tracks(op)::Vector{Int} = (id = _op_get(op, "trackId"); id === nothing ? Int.(_op_tracks(op)) : [Int(id)])

function _op_cells(op::AbstractDict, by_track::Dict{Int,Vector{FlagCell}})::Vector{FlagCell}
    paths = [get(by_track, id, FlagCell[]) for id in _flag_tracks(op)]
    (isempty(paths) || any(isempty, paths)) && return FlagCell[]
    if op["op"] == "track.join" && length(paths) == 2
        return [last(paths[1]), first(paths[2])]
    elseif op["op"] == "track.split"
        i = findfirst(c -> c.t >= op["atT"], only(paths))
        return i === nothing || i == 1 ? FlagCell[] : only(paths)[(i - 1):i]
    elseif op["op"] == "track.remove"
        return [f(p) for p in paths for f in (first, last)]
    end
    FlagCell[]
end

"""What a flag asks, as one string: the edit it proposes and the cells. `""` without cells. A `duplicate` proposes
the same edits as `short` and `jump` for another reason, so it says so: one called fine leaves the other."""
flag_key(op::AbstractDict, cells::Vector{FlagCell}, kind::AbstractString = "")::String = isempty(cells) ? "" :
    string(kind == "duplicate" ? "duplicate|" : "", op["op"], "|", join((string(c.t, ":", c.label, "@", join(round.(c.pos; digits = 2), ",")) for c in cells), ";"))

fine_flags_path(task_dir::AbstractString, value_name::AbstractString) =
    joinpath(corrections_dir(task_dir), "fine_" * string(value_name) * ".jsonl")

"""The keys (`flag_key`) of the flags called fine on `value_name`."""
function load_fine_flags(task_dir::AbstractString, value_name::AbstractString)::Set{String}
    fine = Set{String}()
    for l in read_jsonl(fine_flags_path(task_dir, value_name))
        key = string(get(l, :key, ""))
        isempty(key) || (get(l, :fine, false) === true ? push!(fine, key) : delete!(fine, key))
    end
    fine
end

"""Call the flag `key` fine, or (`fine = false`) flag it again. `by` = the profile that decided."""
set_fine_flag!(task_dir::AbstractString, value_name::AbstractString, key::AbstractString, fine::Bool; by = "") =
    append_jsonl!(fine_flags_path(task_dir, value_name),
        [Dict{String,Any}("key" => String(key), "fine" => fine, "by" => string(by), "at" => string(now()))])
