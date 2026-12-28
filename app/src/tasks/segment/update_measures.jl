# segment.update_measures — the viewer's edits into the mask and the cell table (Edit → *Update measures*).
#
# Works in a folder beside the edit log: the corrected mask, its measures, everything else the old table
# held. Then both are swapped in together (label_update.jl); stopped before that, nothing has changed and
# every edit still waits. Design: docs/todo/CORRECTION_DIRECT_PLAN.md → D6.
#
# The edits come from the log, not from a param, so a repeated or chained run can't apply them twice. The
# measure settings are those the table was last measured with, unless the caller gives them.

struct SegmentUpdateMeasures <: CciaTask end
register_builtin_task!("segment.staleness_report", SegmentStalenessReport();
    spec = joinpath(@__DIR__, "staleness_report.json"))
register_builtin_task!("segment.update_measures", SegmentUpdateMeasures();
                       spec = joinpath(@__DIR__, "update_measures.json"))

# An empty `intensityValueName` = measure as last time. Filled here, so the run log holds what was used and
# the next update finds it (`last_measure_settings`).
function resolve_run_params(task::SegmentUpdateMeasures, params::AbstractDict, img::CciaImage)::Dict{String,Any}
    p = invoke(resolve_run_params, Tuple{CciaTask,AbstractDict,Any}, task, params, img)
    isempty(string(get(p, "intensityValueName", ""))) || return p
    merge(p, something(last_measure_settings(img, string(p["valueName"])), Dict{String,Any}()))
end

Base.@kwdef struct SegmentUpdateMeasuresParams
    valueName::String
    measure::MeasureLabelsParams          # written to `valueName`
    taskId::String = ""                   # scheduler-injected (`_task_id` / `_by`, jobs.jl)
    by::String     = ""
end

function parse_segment_update_measures_params(d::AbstractDict)::SegmentUpdateMeasuresParams
    vn = string(d["valueName"])
    SegmentUpdateMeasuresParams(;
        valueName = vn,
        measure   = parse_measure_labels_params(merge(d, Dict{String,Any}("outputValueName" => vn))),
        taskId    = string(something(get(d, "_task_id", nothing), "")),
        by        = string(get(d, "_by", "")))
end

# QC is banked with the swap: `write_qc(` in label_update.jl, from the manifest made here.
function _run_task(::SegmentUpdateMeasures, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)
    p = parse_segment_update_measures_params(params)
    vn, own, by = p.valueName, p.taskId, p.by
    stop(why) = (on_log("[ERROR] $why"); nothing)
    raw = read_ccid_raw(state_file(img._dir))
    store, table = img_labels_path(img, vn), img_label_props_path(img, vn)
    (store !== nothing && isdir(store)) || return stop("No mask on disk for '$vn'")

    st = load_label_edits(img._dir, vn)
    if st === nothing || isempty(st.edits)
        on_log("[INFO] No edits to write into '$vn'.")
        return Dict{String,Any}("valueName" => vn, "unchanged" => true)
    end
    label_edits_match(st, store) || return stop("The edits on '$vn' were drawn on a mask replaced since")
    # until TRACK_DIRECT_PLAN.md T3: `applied` retires everything up to one number, the track parts included
    n_track = count(e -> e.track !== nothing, st.edits)
    n_track == 0 || return stop("$n_track track edit(s) wait on '$vn', which can't be written yet. " *
                                "Undo them in the viewer's Edit mode, then update again")
    isfile(table) || return stop("'$vn' has not been measured yet")
    isempty(p.measure.intensityValueName) &&
        return stop("No record of how '$vn' was measured. Pick the image and settings in the viewer's Edit panel")
    busy = label_update_blocker(img, vn; own)
    busy === nothing || return stop("$busy is running on '$vn'. Update once it has finished")

    seqs = [e.seq for e in st.edits]
    siblings = correction_sibling_stores(img, vn)       # its nucleus / halo masks, which follow the edits
    revs() = [store_rev(p) for p in [store; [s.path for s in siblings]]]
    was = (revs(), file_stamp(table), seqs)
    unchanged() = (s = load_label_edits(img._dir, vn);
                   (revs(), file_stamp(table), s === nothing ? Int[] : [e.seq for e in s.edits]) == was)
    work = label_update_dir(img._dir, vn)
    discard!(work)                                      # left by a run that was killed
    try
        manifest = _build_label_update(img, raw, vn, st, store, siblings, table, work, p.measure;
            on_log, on_progress, on_process)
        manifest === nothing && return nothing
        merge!(manifest, Dict{String,Any}("taskId" => isempty(own) ? "update-" * gen_uid(8) : own, "by" => by))
        why = commit_label_update!(img, vn; manifest, own, unchanged)
        why === nothing || return stop("Not updated: $why. The edits are still waiting; update again")
        try
            _run_task_staleness_report(SegmentStalenessReport(), img, Dict{String,Any}("valueName" => vn);
                                       on_log, on_progress = (n, t) -> nothing)
        catch e
            on_log("[WARN] could not check what else is out of date: $e")
        end
        on_log("[INFO] $(length(seqs)) edit(s) written into '$vn' and its measures.")
        Dict{String,Any}("valueName" => vn, "outputValueName" => vn, "nEdits" => length(seqs))
    finally
        discard!(work)
    end
end

# Make the corrected masks and their table in `work`; returns the manifest of the swap, or `nothing` when a step
# failed.
function _build_label_update(img, raw, vn, st, store, siblings, table, work, measure; on_log, on_progress, on_process)
    mask_dir, new_table = joinpath(work, "mask"), joinpath(work, "labelProps", basename(table))
    run_dir = task_run_dir(img._dir)
    ids = Set{Int}()
    for e in st.edits, (_, runs) in e.planes, r in runs
        push!(ids, Int(r.before), Int(r.after))
    end
    delete!(ids, 0)
    masks  = [basename(p) for p in [store; [s.path for s in siblings]]]
    result = joinpath(run_dir, "update_measures.json")

    on_log(">> writing $(length(st.edits)) edit(s) into a copy of the mask")
    run_py("tasks/segment/update_measures_run.py",
        (; phase = "apply", store, copy = joinpath(mask_dir, basename(store)), logId = st.id,
           seq = last(st.edits).seq, axes = [string(a) for a in (:T, :Z, :Y, :X) if a in img_axes(img)],
           planes = [(; t, z, runs = [(r.x, r.y, r.len, r.before, r.after) for r in runs])
                     for ((t, z), runs) in st.runs],
           newCells = label_edit_new_cells(st.edits),
           siblings = [(; store = s.path, copy = joinpath(mask_dir, basename(s.path)), s.derived) for s in siblings],
           halo = last_halo_settings(img, vn), resultFile = result),
        run_dir; on_log, on_progress, on_process) || return nothing

    # beside the cells edited, those whose halo gave or got room
    touched = sort!(collect(union(ids, Int.(JSON3.read(read(result, String)).alsoTouched))))

    # Only the edited timepoints are measured; all of them when the old rows can't stand beside new ones
    # (the mask, the image or the settings changed since, an older table in other units).
    mkpath(dirname(new_table))
    m = measure
    known = table_measured_as_is(img, vn, Dict{String,Any}("intensityValueName" => m.intensityValueName,
        "intensityMeasure" => m.intensityMeasure, "gaussianFilter" => m.gaussianFilter, "extendedMeasures" => m.extendedMeasures))
    timepoints = :T in img_axes(img) && known.values ? sort!(unique!([Int(t) for ((t, _), _) in st.runs])) : nothing
    r = nothing
    for ts in unique!(Any[timepoints, nothing])
        out_dir = ts === nothing ? work : joinpath(work, "part")
        measure_label_files(img, raw, measure; label_dir = mask_dir, label_files = masks, out_dir,
                            timepoints = ts, on_log, on_progress, on_process) || return nothing
        run_py("tasks/segment/update_measures_run.py",
            (; phase = "carry", oldTable = table, newTable = new_table, touched,
               sameMask = known.mask, partTable = ts === nothing ? nothing : joinpath(out_dir, "labelProps", basename(table)),
               timepoints = ts, resultFile = result), run_dir; on_log, on_progress, on_process) || return nothing
        r = JSON3.read(read(result, String), Dict{String,Any})
        get(r, "needsFull", false) || break
        on_log("[INFO] The other cells were measured another way; measuring every timepoint")
    end

    qc = Any[merge((; fun = "segment.update_measures"), label_update_qc(st.edits, length(ids), r)),
             merge((; fun = "segment.measureLabels"), measured_cells_qc(img, raw, measure, new_table))]
    af = nothing
    if af_cells_had_columns(table)
        # built from the measured intensities, so made again from the new ones, with the same settings
        af = af_cells_last_params(img, vn)
        summary = af_cells_write(img, parse_af_cells_params(af), new_table; on_log, on_process,
                                 on_progress = (n, t) -> nothing)
        summary === nothing && return nothing
        isempty(summary) || push!(qc, merge((; fun = "segment.afCells"), af_cells_qc(summary)))
    end
    Dict{String,Any}("masks" => masks, "table" => basename(table), "log" => st.id,
                     "upTo" => last(st.edits).seq, "journal" => label_edit_journal(st.edits), "qc" => qc,
                     "afParams" => af)
end

"""`(id, id it was split from)` of every cell `edits` made, oldest first; 0 for one drawn or painted."""
label_edit_new_cells(edits::AbstractVector{LabelEdit})::Vector{Tuple{Int,Int}} =
    [(e.cell, e.kind == "split" ? Int(first(last(first(e.planes))).before) : 0) for e in edits if e.isnew]

"""The correction journal's entries for `edits` (`append_label_corrections!`), one per action that changed pixels.
`ids`: every cell it changed."""
label_edit_journal(edits::AbstractVector{LabelEdit})::Vector{Dict{String,Any}} = map(filter(_drew, edits)) do e
    runs = [r for (_, rs) in e.planes for r in rs]
    ids  = sort!(collect(Set(Int(r.before) for r in runs if r.before != 0)))
    d = Dict{String,Any}("op" => "label." * (e.kind == "delete" ? "remove" : e.kind), "t" => e.t,
                         "nPixels" => sum(r -> r.len, runs; init = 0))
    e.kind == "merge" ? merge!(d, Dict{String,Any}("ids" => sort!(union(ids, e.cell)), "into" => e.cell)) :
    e.kind == "delete" ? merge!(d, Dict{String,Any}("ids" => ids)) :
    e.kind == "fill" ? merge!(d, Dict{String,Any}("ids" => sort!(union(ids, e.cell)), "id" => e.cell)) :
    e.kind == "split" ? merge!(d, Dict{String,Any}("ids" => sort!(union(ids, e.cell)), "id" => only(ids))) :
    e.kind == "erase" ? merge!(d, Dict{String,Any}("ids" => ids, "z" => first(first(e.planes)))) :
    merge!(d, Dict{String,Any}("ids" => sort!(union(ids, e.cell)), "id" => e.cell, "z" => first(first(e.planes))))
end

_drew(e::LabelEdit) = !isempty(e.planes)

"""QC of an update: how much was edited, and whether cells nobody edited were measured the same again
(`r`, the runner's `carry_table` counts)."""
function label_update_qc(edits::AbstractVector{LabelEdit}, n_ids::Integer, r::AbstractDict)
    n, other = Int(r["nBefore"]), Int(r["nOtherChanged"])
    findings = Dict{String,Any}[]
    other > 0 && push!(findings, qc_finding("warn", "update.other_cells_changed";
                                            detail = Dict{String,Any}("cells" => other)))
    (; findings, metrics = Dict{String,Any}("nEdits" => count(_drew, edits), "nCellsEdited" => Int(n_ids),
        "fracCellsEdited" => n > 0 ? min(n_ids / n, 1.0) : 0.0, "nCellsAdded" => Int(r["nAdded"]),
        "nCellsRemoved" => Int(r["nRemoved"]), "nOtherChanged" => other))
end
