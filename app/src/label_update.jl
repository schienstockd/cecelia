# ── label_update — swapping a corrected mask and its new cell table in together ───────────────
#
# *Update measures* (`segment.update_measures`, or `tracking.update_tracks` when only tracks were edited: that one
# has no new mask) works in a folder beside the edit log and leaves the image alone until the end. This file is that end. `commit_label_update!` writes down what is to happen
# (`manifest.json`) and renames the folder: from that rename on the update is decided, and every step after
# it can be repeated. `finish_label_updates!` does the steps, now or, after a kill, at the next thing that
# would read or write the segmentation. Design + why: docs/todo/CORRECTION_DIRECT_PLAN.md → D6.
#
# Both run inside the image's transaction, which holds across processes, so one swap runs at a time.

const UPDATE_MEASURES_FUN = "segment.update_measures"
const UPDATE_TRACKS_FUN   = "tracking.update_tracks"

label_update_dir(task_dir::AbstractString, value_name::AbstractString; ready::Bool = false) =
    joinpath(corrections_dir(task_dir),
             "update_" * string(value_name) * (ready ? LABEL_UPDATE_READY_SUFFIX : LABEL_UPDATE_WORK_SUFFIX))

const _LABEL_UPDATE_MANIFEST = "manifest.json"

"""
    label_update_blocker(img, value_name; own = "") -> Union{String,Nothing}

The function name of a running task that touches segmentation `value_name`, reading or writing it, other than
the run `own`: it may hold the old table and save it back whole. `nothing` when there is none.
"""
function label_update_blocker(img::CciaImage, value_name::AbstractString; own::AbstractString = "")
    vn = String(value_name)
    for e in _running_entries(img)
        (!isempty(own) && _rl_str(e, "taskId") == own) && continue
        fn, params = _rl_str(e, "fun"), run_log_row(e).params
        (_entry_on_value_name(e, vn) ||
         any(((_, v),) -> v == vn || startswith(v, vn * "/"), _keyed_strings(params))) && return fn
    end
    nothing
end

"""
    commit_label_update!(img, value_name; manifest, own, unchanged, on_step) -> Union{String,Nothing}

Swap the finished working folder in. Returns why not, worded for the task log, with everything as it was;
`nothing` = done. `unchanged()` says whether the mask, table and edits are still the ones the work began
from. `manifest`: `taskId`, `by`, `mask` (the segmentation's own), `masks` / `table` (file names; `masks` empty when
the masks stay), `log` / `upTo` (the edits written), `journal` (entries), `qc` (`[{fun, findings, metrics}]`),
`afParams` (or `nothing`), `checksum` (`label_store_checksum` of `mask`; made here for a new one). With tracks also
`tracks` (the per-track table's file name), `tracksGone` (none are left: it goes) and `trackJournal` (entries).
"""
function commit_label_update!(img::CciaImage, value_name::AbstractString; manifest::AbstractDict,
                              own::AbstractString, unchanged::Function, on_step::Function = _ -> nothing)
    work  = label_update_dir(img._dir, value_name)
    ready = label_update_dir(img._dir, value_name; ready = true)
    m = merge(Dict{String,Any}(manifest), Dict{String,Any}("valueName" => String(value_name)))
    # hashed here, before the lock: it reads every pixel
    haskey(m, "checksum") || (m["checksum"] = label_store_checksum(joinpath(work, "mask", _own_mask(m))))
    write_json_atomic(joinpath(work, _LABEL_UPDATE_MANIFEST), m)
    why = with_transaction(img) do
        # A task that starts from here on waits for this lock (`finish_label_updates!`), as the working
        # folder is there; one that started before is in the run log.
        busy = label_update_blocker(img, value_name; own)
        busy === nothing || return "$busy is running on '$value_name'"
        unchanged() || return "'$value_name' was changed meanwhile"
        ispath(ready) && return "an earlier update could not be finished"
        mv(work, ready)
        on_step("decided")
        nothing
    end
    why === nothing || return why
    finish_label_updates!(img; on_step)
    nothing
end

"""
    finish_label_updates!(img; on_step) -> Int

Finish every decided update of `img` and return how many there were. A no-op costing one `readdir` on an
image without one. `on_step(name)` runs after each step, for tests.
"""
function finish_label_updates!(img::CciaImage; on_step::Function = _ -> nothing)::Int
    dir = corrections_dir(img._dir)
    has(sfx...) = isdir(dir) && any(n -> any(s -> endswith(n, s), sfx), readdir(dir))
    # also when an update is only being worked on: it may be about to swap, and this waits it out
    has(LABEL_UPDATE_READY_SUFFIX, LABEL_UPDATE_WORK_SUFFIX) || return 0
    moved, n = String[], 0
    with_transaction(img) do
        for name in readdir(dir)
            endswith(name, LABEL_UPDATE_READY_SUFFIX) || continue
            folder = joinpath(dir, name)
            if isfile(joinpath(folder, _LABEL_UPDATE_MANIFEST))
                _finish_label_update!(img, folder, on_step)
                n += 1
            end
            # without its manifest the folder is only the old mask, waiting to be deleted
            aside = move_aside(folder)
            aside === nothing || push!(moved, aside)
        end
    end
    foreach(discard_later, moved)      # a big mask takes longer to delete than the lock may be held
    n
end

# The segmentation's own mask; an update decided before `mask` was written down names it first.
_own_mask(m)::String = String(get(() -> first(m["masks"]), m, "mask"))

function _finish_label_update!(img::CciaImage, folder::AbstractString, on_step::Function)
    m  = JSON3.read(read(joinpath(folder, _LABEL_UPDATE_MANIFEST), String), Dict{String,Any})
    vn = String(m["valueName"]); task_id = String(m["taskId"]); by = String(m["by"])

    # Each mask: old one out, new one in. A folder can't be renamed over another, so a kill between the two
    # leaves that mask missing; the new one is then still in `mask/`.
    for mask in String.(m["masks"])
        new = joinpath(folder, "mask", mask)
        isdir(new) || continue
        live, old = joinpath(img_labels_dir(img), mask), joinpath(folder, "old", mask)
        if isdir(live)
            mkpath(dirname(old))
            _rename_dir(live, old)
            on_step("old mask out")
        end
        _rename_dir(new, live)
        on_step("mask in")
    end
    table = joinpath(folder, "labelProps", String(m["table"]))
    if isfile(table)
        mv(table, joinpath(img_label_props_dir(img), String(m["table"])); force = true)
        on_step("table in")
    end
    tracks = get(m, "tracks", nothing)
    if tracks !== nothing
        live = joinpath(img_label_props_dir(img), String(tracks))
        new  = joinpath(folder, "labelProps", String(tracks))
        if m["tracksGone"] === true
            foreach(p -> rm(p; force = true), (live, _clustfeatures_path(live), qc_path(img, "tracking.track_measures", vn)))
        elseif isfile(new)
            mv(new, live; force = true)
            on_step("tracks in")
        end
        # records and QC of what the new tables no longer have (HMM states, motifs, track clusters). A record that can't be
        # read must not keep the update from ever finishing
        try
            prune_stale_track_runs!(img, vn)
            prune_stale_clustfeatures!(live)
            prune_stale_cluster_qc!(img, vn; table = :track)
        catch e
            @warn "records of the old tracks of '$vn' stay" image = img.uid exception = (e, catch_backtrace())
        end
        on_step("track records")
    end

    st = load_label_edits(img._dir, vn)
    if st !== nothing && st.id == m["log"] && any(e -> e.seq <= Int(m["upTo"]), st.edits)
        mark_label_edits_applied!(img._dir, vn, st, Int(m["upTo"]); by, run_id = task_id,
            rev = store_rev(joinpath(img_labels_dir(img), _own_mask(m))), checksum = get(m, "checksum", ""))
        on_step("edits marked")
    end
    journalled(doc) = any(e -> get(e, "runId", nothing) == task_id, doc["entries"])
    if !isempty(m["journal"]) && !journalled(load_label_corrections(img._dir, vn))
        append_label_corrections!(img._dir, vn, m["journal"]; run_id = task_id, by)
        on_step("journal")
    end
    track_journal = get(m, "trackJournal", ())
    if !isempty(track_journal) && !journalled(load_corrections(img._dir, vn))
        append_corrections!(img._dir, vn, track_journal; run_id = task_id, by)
        on_step("track journal")
    end
    for q in m["qc"]
        scale = get(q, "scale", nothing)                # which measures it is about (`_track_measures_cached`)
        write_qc(img, q["fun"], vn, q["findings"]; metrics = q["metrics"], (scale === nothing ? (;) : (; scale))...)
    end
    on_step("qc")
    get(m, "afParams", nothing) === nothing || _log_af_run!(img, vn, m["afParams"], "afCells-$task_id", by)
    rm(joinpath(folder, _LABEL_UPDATE_MANIFEST))
    on_step("done")
end

# The corrected (`af_`) columns were made again on the new table: their own run, so the record doesn't say
# they come from the old one.
function _log_af_run!(img::CciaImage, vn::String, params::AbstractDict, id::String, by::String)
    if !any(e -> _rl_str(e, "taskId") == id, read_run_log(img))
        pv = run_provenance("segment.afCells", img, params)
        open_run_log!(img, "segment.afCells", vn, params; task_id = id, by, inputs = pv.inputs,
                      replaces = pv.replaces, gates = pv.gates)
    end
    any(e -> _rl_str(e, "taskId") == id && _rl_str(e, "status") == RUN_LOG_RUNNING, read_run_log(img)) &&
        close_run_log!(img, id, "done")
end

# On Windows a folder can't be renamed while a file in it is open, which a viewer read does for a moment
# (as `_rename_store`, zarr_utils.py).
function _rename_dir(src::AbstractString, dest::AbstractString)
    for wait in (0.25, 0.25, 0.25, nothing)
        try
            return Base.rename(src, dest)
        catch
            wait === nothing && rethrow()
            sleep(wait)
        end
    end
end

# Where a table found to be of another mask is noted, with the mask and table it was said of.
_other_mask_path(img::CciaImage, vn::AbstractString) = joinpath(corrections_dir(img._dir), "other_mask_$vn.json")
_mask_and_table(img, vn, store) = Dict("mask" => store_rev(store), "table" => file_stamp(img_label_props_path(img, vn)))

"""Note that the cell table of `value_name` describes another mask than the one at `store` (`table_of_other_mask`)."""
note_other_mask!(img::CciaImage, vn::AbstractString, store::AbstractString) =
    (mkpath(corrections_dir(img._dir)); write_json_atomic(_other_mask_path(img, vn), _mask_and_table(img, vn, store)))

"""Did an update find that the cell table describes another mask, and is neither new since?"""
function table_of_other_mask(img::CciaImage, vn::AbstractString, store::AbstractString)::Bool
    path = _other_mask_path(img, vn)
    isfile(path) && JSON3.read(read(path, String), Dict{String,String}) == _mask_and_table(img, vn, store)
end

"""Delete working folders no run is using any more. Called at project open, once dead runs are marked."""
function discard_dead_label_updates!(img::CciaImage)
    dir = corrections_dir(img._dir)
    isdir(dir) || return nothing
    names = filter(endswith(LABEL_UPDATE_WORK_SUFFIX), readdir(dir))
    (isempty(names) || any(e -> _rl_str(e, "fun") in (UPDATE_MEASURES_FUN, UPDATE_TRACKS_FUN), _running_entries(img))) &&
        return nothing
    foreach(n -> discard!(joinpath(dir, n)), names)
end

"""
    last_measure_settings(img, value_name) -> Union{Dict{String,Any},Nothing}

The settings the cell table of `value_name` was last measured with, as `segment.measureLabels` params without
the output name: `intensityValueName`, `intensityMeasure`, `gaussianFilter`, `extendedMeasures`, and `version`
when it read an image version that isn't the current one. `nothing` when no run on record measured it, or the
image it read is gone.
"""
function last_measure_settings(img::CciaImage, value_name::AbstractString)::Union{Dict{String,Any},Nothing}
    for e in Iterators.reverse(read_run_log_history(img))
        params = _measured_table(e, value_name)
        params === nothing && continue
        im = string(get(params, "intensityValueName", ""))
        isempty(im) && return nothing
        out = Dict{String,Any}(k => params[k] for k in MEASURE_SETTINGS if haskey(params, k))
        length(out) == length(MEASURE_SETTINGS) || return nothing
        ver = string(something(get(params, "version", nothing), ""))
        if isempty(ver)
            for i in _rl_get(e, "inputs", Any[])
                _rl_str(i, "param") == "intensityValueName" && (ver = _rl_str(i, "version"))
            end
        end
        now = try resolve_version(img, :filepath, im) catch; "" end
        isempty(ver) || ver == now || (out["version"] = ver)
        file = versioned_get_field_at(read_ccid_raw(state_file(img)), "filepath", im;
                                      version = get(out, "version", nothing))
        return file !== nothing && ispath(joinpath(img_zero_dir(img), string(file))) ? out : nothing
    end
    nothing
end

# The params of run-log entry `e` when it is a finished run that measured the cell table of `value_name`.
function _measured_table(e, value_name::AbstractString)
    (e isa AbstractDict && run_entry_status(e) == "done" && run_entry_can_be_maker(e)) || return nothing
    fn = _rl_str(e, "fun")
    "segment.measureLabels" in _run_step_funs(fn) || return nothing
    params, leaves = run_params_as_ran(fn, run_log_row(e).params), _history_leaves(fn)
    leaves === nothing && return nothing
    name = something(run_writes_pixels(fn, params, leaves), _run_output_identity(fn, params, leaves))
    first(name) == value_name ? params : nothing
end

"""
    last_halo_settings(img, value_name) -> (; um, wholeCell, umPerPx) | nothing

How the halo beside the mask of `value_name` was grown, from the last finished run on record that made it.
`nothing` when none is, or it made no halo. A run stopped after its mask was written isn't seen, and `umPerPx`
is today's: the store has the last word (`label_sibling_utils.halo_settings`).
"""
function last_halo_settings(img::CciaImage, value_name::AbstractString)
    for e in Iterators.reverse(read_run_log_history(img))
        (e isa AbstractDict && run_entry_status(e) == "done" && run_entry_can_be_maker(e)) || continue
        fn = _rl_str(e, "fun")
        leaves = _history_leaves(fn)
        leaves === nothing && continue
        params = run_params_as_ran(fn, run_log_row(e).params)
        run_writes_pixels(fn, params, leaves) == (String(value_name), "labels") || continue
        isempty(task_corrected_key(_task_from_fun_name(fn))) || continue         # it edited the mask
        um = Float64(something(get(params, "haloSize", nothing), 0.0))
        um > 0 || return nothing
        return (; um, wholeCell = get(params, "haloWholeCell", false) === true, umPerPx = last(first(img_physical_sizes(img))))   # z, y, x
    end
    nothing
end

"""
    table_measured_as_is(img, value_name, settings) -> (; mask, values)

What the run log can vouch for in the cell table of `value_name`. `mask`: no run has written its mask since the
cells were last measured. `values`: nor the image they were measured on, and that run used `settings`
(`MEASURE_SETTINGS`); only then may an update keep the rows of timepoints nobody edited. A run that failed or was
stopped counts as a writer: it may have replaced the mask first. Both `false` when no measure is on record.
"""
function table_measured_as_is(img::CciaImage, value_name::AbstractString, settings::AbstractDict)::NamedTuple{(:mask, :values),Tuple{Bool,Bool}}
    later = Set{Tuple{String,String}}()          # (name, ns) written by the runs after `e`
    for e in Iterators.reverse(read_run_log_history(img))
        e isa AbstractDict || continue
        p = _measured_table(e, value_name)
        if p !== nothing
            mask = !((String(value_name), "labels") in later)
            same = all(k -> haskey(p, k) && p[k] == get(settings, k, nothing), MEASURE_SETTINGS)
            return (; mask, values = mask && same && !((string(p["intensityValueName"]), "") in later))
        end
        fn = _rl_str(e, "fun")
        fn in (UPDATE_MEASURES_FUN, UPDATE_TRACKS_FUN) && continue      # stopped, it changed nothing; the other only adds tracks
        params, leaves = run_log_row(e).params, _history_leaves(fn)
        leaves === nothing && return (; mask = false, values = false)   # a task no longer known: it may have written either
        w = run_writes_pixels(fn, params, leaves)
        w === nothing || push!(later, w)
        name, ns, into = try _run_output_identity(fn, params, leaves) catch; ("", "", false) end
        into || isempty(name) || ns == "labels" || push!(later, (name, ns))   # a mask is `w`
    end
    (; mask = false, values = false)
end

const MEASURE_SETTINGS = ("intensityValueName", "intensityMeasure", "gaussianFilter", "extendedMeasures")
