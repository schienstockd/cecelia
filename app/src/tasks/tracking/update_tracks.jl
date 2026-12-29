# tracking.update_tracks — the viewer's track edits into the cell table, when no outline was edited (Edit →
# *Update measures*). With outline edits `segment.update_measures` does both; the half about the tracks is here
# for either (`updated_tracks`, `build_track_update`).
#
# The mask is neither copied nor measured, so the run log must not read this run as a new mask or a new measure:
# a task of its own. It works in a folder and swaps in like the other (label_update.jl). Design:
# docs/todo/TRACK_DIRECT_PLAN.md → *Update measures*.

struct TrackUpdate <: CciaTask end
register_builtin_task!("tracking.update_tracks", TrackUpdate(); spec = joinpath(@__DIR__, "update_tracks.json"))

Base.@kwdef struct TrackUpdateParams
    valueName::String
    settings::Union{TrackMeasuresParams,Nothing}      # `nothing`: none given and none on record
    taskId::String = ""                               # scheduler-injected (`_task_id` / `_by`, jobs.jl)
    by::String     = ""
end

function parse_track_update_params(d::AbstractDict)::TrackUpdateParams
    TrackUpdateParams(; valueName = string(d["valueName"]), settings = track_update_settings(d),
                      taskId = string(something(get(d, "_task_id", nothing), "")), by = string(get(d, "_by", "")))
end

# An empty `dims` = no settings given.
track_update_settings(d::AbstractDict)::Union{TrackMeasuresParams,Nothing} =
    isempty(string(something(get(d, "dims", nothing), ""))) ? nothing : parse_track_measures_params(d)

resolve_run_params(task::TrackUpdate, params::AbstractDict, img::CciaImage)::Dict{String,Any} =
    fill_track_settings(invoke(resolve_run_params, Tuple{CciaTask,AbstractDict,Any}, task, params, img), img)

"""Track settings the caller left open, as last time (`last_track_measure_settings`): here, so the run log holds what
was used. Only when the update measures tracks: a run that didn't must not say with what."""
function fill_track_settings(p::Dict{String,Any}, img::CciaImage)::Dict{String,Any}
    (track_update_settings(p) === nothing && update_measures_tracks(img, string(get(p, "valueName", "")))) || return p
    merge(p, something(last_track_measure_settings(img, string(get(p, "valueName", ""))), Dict{String,Any}()))
end

"""
    update_measures_tracks(img, value_name) -> Bool

Will writing the waiting edits measure the tracks: a track edit waits, or an edit does and the tracks are measured?
"""
function update_measures_tracks(img::CciaImage, vn::AbstractString)::Bool
    st = load_label_edits(img._dir, vn)
    st !== nothing && !isempty(st.edits) && (any(e -> e.track !== nothing, st.edits) || _tracks_were_measured(img, vn))
end

"""
    updated_tracks(img, value_name, edits, settings) -> NamedTuple | String | nothing

The tracks with `edits` on them, replayed over the cell table as it is: `(; stored, frame, edits, measure)`, `measure`
the settings to measure them with, or `nothing` when they never were and no edit asks for it. A `String` says why
the edits can't be written. `nothing`: no tracks and no track edits.
"""
function updated_tracks(img::CciaImage, vn::AbstractString, edits::AbstractVector{LabelEdit},
                        settings::Union{TrackMeasuresParams,Nothing})
    n = count(e -> e.track !== nothing, edits)
    stored = load_track_frame(img_label_props_path(img, vn))
    if stored === nothing || isempty(track_ids_present(stored))
        return n == 0 ? nothing : "$n track edit(s) wait on '$vn', which has no tracks now. Remove them in the viewer's Edit mode"
    end
    r = replay_track_edits(stored, edits)
    isempty(r.stale) || return "$(length(r.stale)) track edit(s) on '$vn' were made on tracks replaced since. " *
                               "Remove them in the viewer's Edit mode"
    r.problem === nothing || return "A track edit on '$vn' no longer fits ($(r.problem.why)). Undo or remove it in the viewer's Edit mode"
    measures = (n > 0 || _tracks_were_measured(img, vn)) && !isempty(track_ids_present(r.frame))
    measures && settings === nothing &&
        return "No record of how the tracks of '$vn' were measured. Pick the settings in the viewer's Edit panel"
    (; stored, r.frame, edits = filter(e -> e.track !== nothing, edits), measure = measures ? settings : nothing)
end

"""
    build_track_update(img, value_name, up, table; …) -> Dict | nothing

Write `up` (`updated_tracks`) into the new cell table `table`, by label, and measure the tracks, into a per-track table
beside it. What was computed along the tracks goes when a track has other cells than before, whichever edit did
that, and is carried over otherwise. Returns the manifest's part (`commit_label_update!`), `nothing` when a step failed.
"""
function build_track_update(img::CciaImage, vn::AbstractString, up, table::AbstractString;
                            on_log::Function, on_progress::Function, on_process::Function)
    frame, stored = copy(up.frame), up.stored
    # a cell that lost its last pixel without its line saying so (one from before lines did)
    have = Set(Int.(load_track_frame(table).label))
    lost = [Int(l) for l in frame.label if !(Int(l) in have)]
    isempty(lost) || (_remove_points!(frame, lost); filter!(r -> Int(r.label) in have, frame))
    renumber_cell_ids!(frame)
    net = track_net_changes(stored, frame)
    # not one whose source alone changed: the same cells are in the track
    moved = any(c -> c.before != c.after, net.changes) || any(c -> c.track != 0, net.added)
    write_track_frame!(table, frame, stored; drop_derived = moved, on_log, on_process) || return nothing

    old_tracks = img_track_props_path(img, vn)
    new_tracks = joinpath(dirname(table), basename(old_tracks))
    none_left  = isempty(track_ids_present(frame))
    qc = Any[]
    if !isempty(up.edits)
        ids = union(Int.(stored.label), Int.(frame.label))
        of(df) = (at = Dict(zip(Int.(df.label), df.track_id)); [get(at, l, NaN) for l in ids])
        metrics = track_correction_metrics(of(stored), of(frame), length(up.edits))
        push!(qc, (; fun = UPDATE_TRACKS_FUN, findings = track_correction_qc_findings(metrics), metrics))
    end
    if up.measure !== nothing && !none_left
        on_log(">> measuring the tracks")
        r = measure_track_files(img, up.measure; props_path = String(table), track_path = new_tracks, on_log, on_progress, on_process)
        r === nothing && return nothing
        r.qc === nothing || push!(qc, merge((; fun = "tracking.track_measures"), r.qc))
        moved || !isfile(old_tracks) ||
            run_py("tasks/tracking/update_tracks_run.py", (; phase = "carry", oldTable = old_tracks, newTable = new_tracks),
                   task_run_dir(img._dir); on_log, on_progress, on_process) || return nothing
    end
    Dict{String,Any}("tracks" => basename(old_tracks), "tracksGone" => none_left,
                     "trackJournal" => track_edit_journal(up.edits), "qc" => qc)
end

"""The track correction journal's entries for `edits` (`append_corrections!`), one per edit however many `ops` it took:
`op` names the action, `cells` what was meant (`track_edit`)."""
track_edit_journal(edits::AbstractVector{LabelEdit})::Vector{Dict{String,Any}} = map(edits) do e
    c = e.track.cells
    summary = e.kind in ("track_link", "track_give_back") ? "cell $(c["to"]) linked after cell $(c["from"])" :
              e.kind == "track_break" ? "track cut before cell $(c["label"])" :
              e.kind == "track_points_remove" ? "$(length(c["labels"])) cell(s) taken out of their track" :
              e.kind == "track_remove" ? "track of cell $(c["label"]) removed" :
              e.kind == "track_start" ? "track started from cell $(c["label"])" :
              e.kind == "track_add" ? "cell $(c["to"]) added to the track of cell $(c["from"])" :
              "cell $(c["to"]) drawn into the track of cell $(c["from"])"
    Dict{String,Any}("op" => e.kind, "t" => e.t, "cells" => c, "ops" => e.track.ops, "summary" => summary)
end

# Timepoints looked at when the run log already says that the table is of this mask: those of the edits, and some
# across the movie, for a mask replaced outside Cecelia. All of them otherwise.
const _CHECK_FRAMES = 16

"""
    track_table_checked(img, value_name, store, up; on_log, on_progress, on_process) -> Bool

Is the cell table of the mask at `store`, ids and centres? Otherwise the track edits in `up` name other cells. `false`,
with the reason in the log, when it isn't (then noted: `table_of_other_mask`) or could not be checked.
"""
function track_table_checked(img::CciaImage, vn::AbstractString, store::AbstractString, up;
                             on_log, on_progress, on_process)::Bool
    on_log(">> checking that the cell table is of this mask")
    table   = img_label_props_path(img, vn)
    run_dir = task_run_dir(img._dir)
    result  = joinpath(run_dir, "update_tracks.json")
    last_t  = Int(maximum(up.stored.centroid_t; init = 0))
    timepoints = table_measured_as_is(img, vn, Dict{String,Any}()).mask ?
        sort!(union([e.t for e in up.edits], round.(Int, range(0, last_t; length = min(_CHECK_FRAMES, last_t + 1))))) : nothing
    run_py("tasks/tracking/update_tracks_run.py",
        (; phase = "check", store, table, axes = [string(a) for a in (:T, :Z, :Y, :X) if a in img_axes(img)], timepoints,
           resultFile = result), run_dir; on_log, on_progress, on_process) || return false
    JSON3.read(read(result, String)).sameMask && return true
    note_other_mask!(img, vn, store)
    on_log("[ERROR] '$vn' was changed after its cells were measured, so its track edits may name other cells. " *
           "Remove them in the viewer's Edit mode, then run Measure labels and track again")
    false
end

# QC is banked with the swap: `write_qc(` in label_update.jl, from the manifest made here.
function _run_task(::TrackUpdate, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)
    p = parse_track_update_params(params)
    refuse(st) = (n = count(_drew, st.edits);
                  n == 0 ? nothing : "$n drawn edit(s) wait on '$(p.valueName)' too. Run Update measures, which writes both")
    write_waiting_edits!(img, p.valueName; own = p.taskId, p.by, tracks = p.settings, refuse, on_log, on_progress, on_process) do u
        rev = store_rev(u.store)
        checksum = !isempty(u.st.checksum) && u.st.store_rev == rev ? u.st.checksum : label_store_checksum(u.store)
        new_table = joinpath(mkpath(joinpath(u.work, "labelProps")), basename(u.table))
        cp(u.table, new_table)
        part = build_track_update(img, p.valueName, u.up, new_table; on_log, on_progress, on_process)
        part === nothing ? nothing :
            merge(part, Dict{String,Any}("masks" => String[], "checksum" => checksum, "journal" => [], "afParams" => nothing))
    end
end
