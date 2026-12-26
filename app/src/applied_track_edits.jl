# ── Hand edits a tracking run would replace ───────────────────────────────────────────────────────
#
# Tracking a segmentation again rewrites its tracks, and the hand edits already applied to them go with
# them. This counts those edits, so the run can ask first: `run_write_check` (`trackEdits`, the module
# page) and `chain_preflight` (a warning), tasks/chain/preflight.jl.
#
# The record of the edits is the correction journal (`load_corrections`), which is append-only: it also
# lists edits an earlier tracking run replaced. The run log says which are still in the table.

# The step that writes new tracks into a segmentation, alone or inside a composite.
const TRACKER_STEP = "tracking.bayesian_tracking"

_replaces_tracks(fn::AbstractString)::Bool = TRACKER_STEP in _run_step_funs(fn)

# The populations a tracking run tracks, as paths in `vn`; empty = the whole segmentation. The all-cells
# pick (`B/`) is the whole segmentation too, and `B/a`, `/a` and `a` are one population (`_tracking_targets`).
function _tracked_pops(params::AbstractDict, vn::AbstractString)::Set{String}
    paths = [last(_split_pop_ref(v, vn)) for (k, v) in _keyed_strings(params) if k == "popsToTrack" && !_whole_pop(v)]
    any(_whole_pop, paths) ? Set{String}() : Set{String}(paths)
end

# What an edit may sit on: the track sets in the table when it was made and not tracked again since. Named
# by population path, or by one of these.
const _WHOLE_SET   = ""      # tracks of the whole segmentation
const _UNKNOWN_SET = "?"     # made by a run the log no longer has, or by a population since renamed

# Track sets the table no longer holds (deleted, or measured again) take their edits with them. `made` = the
# sets the log says a finished run wrote. Any other set in the table is of an unknown maker: an edit that
# lost one of its sets may be on that one. No table to read = nothing to rule out.
function _drop_gone_sets!(left::Dict{String,Set{String}}, made::Set{String}, img::CciaImage, vn::AbstractString)
    (isempty(left) || !isfile(img_label_props_path(img, vn))) && return left
    held = Set(something(s, _UNKNOWN_SET) for s in values(label_track_sources(img, vn)))
    isempty(held) && return empty!(left)
    _UNKNOWN_SET in held && return left                 # tracks written before their maker was recorded
    m = try load_pop_tree(img; value_name = vn, pop_type = "flow") catch; nothing end
    source(s) = s == _WHOLE_SET ? WHOLE_SEG_TRACK_SOURCE :
                m !== nothing && has_pop(m, s) ? pop_uid(m, s) : nothing
    unknown = !issubset(held, Set(source(s) for s in made))
    for (id, sets) in left
        kept = filter(s -> source(s) in held, sets)
        unknown && length(kept) < length(sets) && push!(kept, _UNKNOWN_SET)
        left[id] = kept
    end
    filter!(((_, sets),) -> !isempty(sets), left)
end

# a table that can be read and holds no tracks
_trackless(img::CciaImage, vn::AbstractString)::Bool =
    isfile(img_label_props_path(img, vn)) && isempty(label_track_sources(img, vn))

"""
    applied_track_edits(img, value_name; pops = Set{String}()) -> Int

How many hand edits to the tracks of `value_name` are in its cell table and may be replaced by tracking
`pops` (population paths) again; empty = the whole segmentation. Edits whose tracks were tracked again,
measured away or deleted since don't count. Where the run log can't tell which tracks an edit sits on (its
run or theirs is not in the log, or stopped partway), it does.
"""
function applied_track_edits(img::CciaImage, value_name::AbstractString; pops = Set{String}())::Int
    entries = load_corrections(img._dir, value_name)["entries"]
    isempty(entries) && return 0
    edits = Dict{String,Int}()                     # correction run => its edits
    for e in entries
        id = string(something(get(e, "runId", nothing), ""))
        edits[id] = get(edits, id, 0) + 1
    end
    left    = Dict{String,Set{String}}()           # correction run => the track sets its edits may sit on
    # the track sets in the table at this point of the log; it may start with tracks the log doesn't know
    current = isfile(img_label_props_path(img, value_name)) ? Set([_UNKNOWN_SET]) : Set{String}()
    made    = Set{String}()                        # those a finished run in the log wrote
    logged  = Set{String}()
    for entry in read_run_log_history(img)
        row = run_log_row(entry)
        push!(logged, row.taskId)
        if !isempty(row.taskId) && haskey(edits, row.taskId)
            left[row.taskId] = isempty(current) ? Set([_UNKNOWN_SET]) : copy(current)
        elseif !run_entry_ran(entry) || !run_entry_can_be_maker(entry)
            continue
        elseif _replaces_tracks(row.fn) && string(get(row.params, "valueName", "")) == value_name
            tracked = _tracked_pops(row.params, value_name)
            if row.status != "done"                # may have written tracks before it stopped, or not
                union!(current, isempty(tracked) ? [_WHOLE_SET] : tracked)
            elseif isempty(tracked)
                empty!(left); current = Set([_WHOLE_SET]); made = copy(current)
            else
                foreach(sets -> setdiff!(sets, tracked), values(left))
                filter!(((_, sets),) -> !isempty(sets), left)
                union!(current, tracked); union!(made, tracked)
            end
        elseif row.status == "done" && _clears_tracks(row.fn, row.params, value_name)
            empty!(left); empty!(current); empty!(made)
        end
    end
    unlogged = [id for id in keys(edits) if isempty(id) || !(id in logged)]
    _drop_gone_sets!(left, made, img, value_name)
    if !_trackless(img, value_name)
        foreach(id -> left[id] = Set([_UNKNOWN_SET]), unlogged)
    end
    hit(sets) = isempty(pops) || _WHOLE_SET in sets || _UNKNOWN_SET in sets || !isdisjoint(sets, pops)
    sum((edits[id] for (id, sets) in left if hit(sets)); init = 0)
end

# A run that leaves `value_name` with a new cell table and no tracks: a new segmentation, or measuring the
# labels again (carry_over.jl). A run that corrects the labels in place (*Update measures*) keeps the tracks.
function _clears_tracks(fn::AbstractString, params::Dict{String,Any}, value_name::AbstractString)::Bool
    leaves = _history_leaves(String(fn))
    leaves === nothing && return false
    name, ns, into = _run_output_identity(fn, params, leaves)
    (name == value_name && ns == "labels") || return false
    !into || ("segment.measureLabels" in _run_step_funs(fn) && isempty(task_corrected_key(fn)))
end

"""
    run_track_edits(fun_name, img, params) -> Int

The hand edits a run of `fun_name` with `params` would replace on `img` (`applied_track_edits`); 0 for a
task that makes no tracks.
"""
function run_track_edits(fun_name::AbstractString, img::CciaImage, params::AbstractDict)::Int
    _replaces_tracks(fun_name) || return 0
    p = Dict{String,Any}(String(k) => v for (k, v) in params)
    vn = task_params_name(String(fun_name), p)
    applied_track_edits(img, vn; pops = _tracked_pops(p, vn))
end
