# ── Hand edits a tracking run would replace ───────────────────────────────────────────────────────
#
# Tracking a segmentation again rewrites its tracks, and the hand edits already applied to them go with
# them. This counts those edits, so the run can ask first: `run_write_check` (`trackEdits`, the module
# page) and `chain_preflight` (a warning), tasks/chain/preflight.jl.
#
# The record of the edits is the correction journal (`load_corrections`), which is append-only: it also
# lists edits an earlier tracking run replaced. The run log says which are still in the table.

"""
    run_on_tracks(fn, params) -> (name, does) | nothing

What a run of `fn` does to the tracks of the label set `name`: `:made` tracks, `:corrected` them by hand, `:measured`
the cells again or `:segmented` anew, which both take the tracks away. `nothing` when it leaves them as they are, as
*Update measures* does with those it carries over. A tracker is known by the population it makes, so a custom one
counts too.
"""
function run_on_tracks(fn::AbstractString, params::Dict{String,Any})::Union{Tuple{String,Symbol},Nothing}
    leaves = _history_leaves(String(fn))
    leaves === nothing && return nothing
    name, ns, into = _run_output_identity(fn, params, leaves)
    steps = _run_step_funs(fn)
    does = !into && ns == "labels" ? :segmented :
           any(l -> l.yields == "_tracked", values(leaves)) ? :made :
           "tracking.correct" in steps ? :corrected :
           into && "segment.measureLabels" in steps && isempty(task_corrected_key(fn)) ? :measured : nothing
    isempty(name) || does === nothing ? nothing : (name, does)
end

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
    left = _standing_track_edits(img, value_name, Set(keys(edits)))
    hit(sets) = isempty(pops) || _WHOLE_SET in sets || _UNKNOWN_SET in sets || !isdisjoint(sets, pops)
    sum((edits[id] for (id, sets) in left if hit(sets)); init = 0)
end

# Which of the correction runs `ids` on the tracks of `value_name` still have edits in its cell table:
# run id => the track sets they may sit on. `unsure` collects those of them a stopped tracking run may have
# replaced: it tracked their set, and the table was written after it started.
function _standing_track_edits(img::CciaImage, value_name::AbstractString, ids::Set{String};
                               unsure::Set{String} = Set{String}())::Dict{String,Set{String}}
    left    = Dict{String,Set{String}}()           # correction run => the track sets its edits may sit on
    # the track sets in the table at this point of the log; it may start with tracks the log doesn't know
    current = isfile(img_label_props_path(img, value_name)) ? Set([_UNKNOWN_SET]) : Set{String}()
    made    = Set{String}()                        # those a finished run in the log wrote
    logged  = Set{String}()
    for entry in read_run_log_history(img)
        row = run_log_row(entry)
        push!(logged, row.taskId)
        if !isempty(row.taskId) && row.taskId in ids
            left[row.taskId] = isempty(current) ? Set([_UNKNOWN_SET]) : copy(current)
            continue
        end
        (run_entry_ran(entry) && run_entry_can_be_maker(entry)) || continue
        name, does = something(run_on_tracks(row.fn, row.params), ("", :none))
        name == value_name || continue
        if does === :made
            tracked = _tracked_pops(row.params, value_name)
            if row.status != "done"                # may have written tracks before it stopped, or not
                _run_stopped(entry) && !_written_before_run(mtime(img_label_props_path(img, value_name)), entry) &&
                    union!(unsure, (id for (id, sets) in left if isempty(tracked) || !isdisjoint(sets, tracked)))
                union!(current, isempty(tracked) ? [_WHOLE_SET] : tracked)
            elseif isempty(tracked)
                empty!(left); current = Set([_WHOLE_SET]); made = copy(current)
            else
                foreach(sets -> setdiff!(sets, tracked), values(left))
                filter!(((_, sets),) -> !isempty(sets), left)
                union!(current, tracked); union!(made, tracked)
            end
        elseif row.status == "done" && does in (:measured, :segmented)
            empty!(left); empty!(current); empty!(made)
        end
    end
    unlogged = [id for id in ids if isempty(id) || !(id in logged)]
    _drop_gone_sets!(left, made, img, value_name)
    if !_trackless(img, value_name)
        foreach(id -> left[id] = Set([_UNKNOWN_SET]), unlogged)
    end
    intersect!(unsure, keys(left))
    left
end

"""
    overwritten_corrections(img, entries = read_run_log_history(img)) -> (; gone, unsure, tracks_gone)

Which of the run-log `entries` are done hand corrections whose edits are `gone`: their label set was deleted
(`_label_set_deleted`; `outputGone` once its name was reused), a later finished run wrote it again (a correction of
its labels), or tracked, measured or deleted the tracks it edited (`_standing_track_edits`, which keeps an edit whose
tracks it can't tell). `unsure`: a later run that stopped may have written the labels (`_stopped_mask_writer`) or the
tracks. The files' age doesn't settle it, as a correction or a copy of the project renews it. `tracks_gone`: an
*Update measures* of outlines and tracks whose outlines stand and whose track edits don't.
Sets of indices into `entries`.
"""
function overwritten_corrections(img::CciaImage, entries::AbstractVector = read_run_log_history(img))::@NamedTuple{gone::Set{Int}, unsure::Set{Int}, tracks_gone::Set{Int}}
    out, unsure, tracks_gone = Set{Int}(), Set{Int}(), Set{Int}()
    written, maybe = Set{String}(), Set{String}()               # label sets a later run wrote, or may have
    tracks = Dict{String,Vector{Tuple{Int,String}}}()           # label set => its track corrections
    for i in reverse(eachindex(entries))
        e = entries[i]
        row = run_log_row(e)
        if run_entry_status(e) != "done"
            name = _stopped_mask_writer(img, e, row)
            isempty(name) || push!(maybe, name)
            continue
        end
        of_tracks = row.fn == UPDATE_TRACKS_FUN || "tracking.correct" in _run_step_funs(row.fn)
        corrects = !isempty(task_corrected_key(row.fn)) || of_tracks
        vn = string(get(row.params, "valueName", VERSIONED_DEFAULT_VAL))
        corrects && (_rl_get(e, "outputGone", false) === true || _label_set_deleted(img, vn)) && (push!(out, i); continue)
        if !isempty(task_corrected_key(row.fn))
            vn in written ? push!(out, i) : vn in maybe && push!(unsure, i)
            vn in written || !_has_track_edits(img, vn, row.taskId) ||
                push!(get!(Vector{Tuple{Int,String}}, tracks, vn), (i, row.taskId))
        elseif of_tracks
            isempty(row.taskId) || push!(get!(Vector{Tuple{Int,String}}, tracks, vn), (i, row.taskId))
        elseif run_entry_can_be_maker(e)
            name, ns = something(run_writes_pixels(row.fn, row.params, _history_leaves(row.fn)), ("", ""))
            ns == "labels" && push!(written, name)
        end
    end
    for (vn, runs) in tracks
        doubt = Set{String}()
        standing = _standing_track_edits(img, vn, Set(last.(runs)); unsure = doubt)
        for (i, id) in runs
            haskey(standing, id) || push!(isempty(task_corrected_key(run_log_row(entries[i]).fn)) ? out : tracks_gone, i)
        end
        union!(unsure, (i for (i, id) in runs if id in doubt))
    end
    (; gone = out, unsure, tracks_gone)
end

# Did run `id` put track edits into `vn`, as *Update measures* does when some wait beside the outlines?
_has_track_edits(img::CciaImage, vn::AbstractString, id::AbstractString)::Bool =
    !isempty(id) && any(e -> _rl_str(e, "runId") == id, load_corrections(img._dir, vn)["entries"])

# Is label set `vn` gone from an image that holds others? Deleting one leaves its runs in the log. An image that
# registers none can't say which it had.
function _label_set_deleted(img::CciaImage, vn::AbstractString)::Bool
    isempty(union(img_value_names(img; field = :labels), img_value_names(img))) && return false
    _run_has_output(img, vn, "labels") === false
end

_run_stopped(e)::Bool = run_entry_status(e) in ("failed", "cancelled", RUN_LOG_INTERRUPTED)

# The label set a stopped run may have written, "" = none. A single step swaps its masks in at the end, but a
# composite (segment + measure) may stop after its first step did. Nothing logs which step it reached, but masks
# older than the run are not its own.
function _stopped_mask_writer(img::CciaImage, e, row)::String
    (_run_stopped(e) && run_entry_can_be_maker(e)) || return ""
    task = try _task_from_fun_name(row.fn) catch; nothing end
    (task isa CompositeTask && isempty(task_corrected_key(task))) || return ""
    name, ns = something(run_writes_pixels(row.fn, row.params, _history_leaves(row.fn)), ("", ""))
    ns == "labels" || return ""
    _written_before_run(store_written_at(img_labels_path(img, name)), e) ? "" : name
end

"""
    run_track_edits(fun_name, img, params) -> Int

The hand edits a run of `fun_name` with `params` would replace on `img` (`applied_track_edits`); 0 for a
task that makes no tracks.
"""
function run_track_edits(fun_name::AbstractString, img::CciaImage, params::AbstractDict)::Int
    p = Dict{String,Any}(String(k) => v for (k, v) in params)
    vn, does = something(run_on_tracks(fun_name, p), ("", :none))
    does === :made || return 0
    applied_track_edits(img, vn; pops = _tracked_pops(p, vn))
end
