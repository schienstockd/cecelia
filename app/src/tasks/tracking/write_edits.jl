# What *Update measures* does around its own work, whichever of its two tasks runs (`segment.update_measures`,
# `tracking.update_tracks`): is there something to write and may it be written, a folder to build it in, the swap.

"""
    write_waiting_edits!(build, img, value_name; own, by, tracks, refuse, stores, on_log, on_progress, on_process)
        -> Dict | nothing

Write the edits waiting on `value_name`. `build((; st, store, table, up, work))` makes the new files in the folder `work`
and returns the manifest of the swap (`commit_label_update!`) without what is the same for both tasks; `nothing` = a step
failed. `st`: the edit log, `up`: the tracks with the edits on them (`updated_tracks`, measured with `tracks`).

`refuse(st)` says why this task can't write these edits, or `nothing`. `stores`: every mask `build` writes anew from, so
that one changed meanwhile stops the swap. `own`, `by`: the run's id and who started it.
"""
function write_waiting_edits!(build::Function, img::CciaImage, vn::AbstractString; own::AbstractString, by::AbstractString,
                              tracks::Union{TrackMeasuresParams,Nothing}, refuse::Function,
                              stores::Vector{String} = String[], on_log::Function, on_progress::Function, on_process::Function)
    stop(why) = (on_log("[ERROR] $why"); nothing)
    store, table = img_labels_path(img, vn), img_label_props_path(img, vn)
    (store !== nothing && isdir(store)) || return stop("No mask on disk for '$vn'")

    st = load_label_edits(img._dir, vn)
    if st === nothing || isempty(st.edits)
        on_log("[INFO] No edits to write into '$vn'.")
        return Dict{String,Any}("valueName" => vn, "unchanged" => true)
    end
    label_edits_match(st, store) || return stop("The edits on '$vn' were drawn on a mask replaced since")
    isfile(table) || return stop("'$vn' has not been measured yet")
    why = refuse(st)
    why === nothing || return stop(why)
    busy = label_update_blocker(img, vn; own)
    busy === nothing || return stop("$busy is running on '$vn'. Update once it has finished")
    up = updated_tracks(img, vn, st.edits, tracks)
    up isa AbstractString && return stop(up)

    now() = (s = load_label_edits(img._dir, vn);
             (store_rev.(union([store], stores)), file_stamp.((table, img_track_props_path(img, vn))),
              s === nothing ? Int[] : [e.seq for e in s.edits]))
    was = now()
    was[3] == [e.seq for e in st.edits] || return stop("'$vn' was edited meanwhile. Update again")
    track_edits = up !== nothing && !isempty(up.edits)
    !track_edits || track_table_checked(img, vn, store, up; on_log, on_progress, on_process) || return nothing
    work = label_update_dir(img._dir, vn)
    discard!(work)                                      # left by a run that was killed
    try
        manifest = build((; st, store, table, up, work))
        manifest === nothing && return nothing
        merge!(manifest, Dict{String,Any}("mask" => basename(store), "table" => basename(table), "log" => st.id,
            "upTo" => last(st.edits).seq, "taskId" => isempty(own) ? "update-" * gen_uid(8) : own, "by" => by))
        why = commit_label_update!(img, vn; manifest, own, unchanged = () -> now() == was)
        why === nothing || return stop("Not updated: $why. The edits are still waiting; update again")
        # measured tracks have a table of their own from this run
        rebuilt = up !== nothing && up.measure !== nothing ? [_STALE_KIND_TRACKS] : String[]
        track_edits && report_stale_after_update(TrackingStalenessReport(), img, vn; rebuilt, on_log)
        # last: it covers more, and one file holds both
        any(_drew, st.edits) && report_stale_after_update(SegmentStalenessReport(), img, vn; rebuilt, on_log)
        on_log("[INFO] $(length(st.edits)) edit(s) written into '$vn'.")
        Dict{String,Any}("valueName" => vn, "nEdits" => length(st.edits))
    finally
        discard!(work)
    end
end

"""The staleness report of an update that is already in: a failure is a line in the log, not a failed run."""
function report_stale_after_update(report, img::CciaImage, vn::AbstractString; rebuilt::Vector{String}, on_log::Function)
    try
        _run_task_staleness_report(report, img, Dict{String,Any}("valueName" => vn); rebuilt, on_log, on_progress = (n, t) -> nothing)
    catch e
        on_log("[WARN] could not check what else is out of date: $e")
    end
    nothing
end
