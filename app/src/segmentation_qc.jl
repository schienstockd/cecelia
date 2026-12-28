# The QC records of ONE segmentation, for whatever moves or removes it as a whole: a rename
# (`rename_segmentation_qc!`) and a label-set delete (`drop_segmentation_qc!`). It reads the task specs
# and every run family's columns, so it sits in the jobs tier (scripts/architecture/julia_areas.toml).

# Funs that bank under the bare segmentation name though their spec declares no label-set param for it
# (the name comes out of a population picker).
_picked_segmentation_qc_funs() = (_CONTACT_QC_FUNS..., "clustRegions.lensQuery", "behaviour.motif_discovery")

# The families that bank per run under `{vn}.{run}`, and before that under the bare `vn`: fun → family.
function _run_qc_families()
    out = Dict{String,Any}(fun => _cluster_qc_family(pop_type, table)
                           for table in (:cell, :track) for (fun, pop_type) in _CLUSTER_QC_FUNS[table])
    foreach(f -> out[f] = _HMM_QC_FAMILY, _HMM_QC_FUNS)
    foreach(f -> out[f] = _AGGREGATE_QC_FAMILY, _AGGREGATE_QC_FUNS)
    out
end

# Is `fun`'s QC keyed by the bare name of a segmentation? Gating QC is, and so is a task whose name param
# holds a label set, unless it names its output in another namespace (a graph, a model, an image version). A branch
# network counts: a rename or delete of a segmentation takes the network under its name along.
# A run's assumed-scale warning (`calibration.{fun}`) is keyed by its `valueName` param, whatever it writes.
function _qc_keyed_by_segmentation(fun::AbstractString)::Bool
    (is_gating_qc_fun(fun) || fun in _picked_segmentation_qc_funs()) && return true
    scale = startswith(fun, "calibration.")
    leaves = _history_leaves(String(chopprefix(fun, "calibration.")))
    scale && return leaves !== nothing && haskey(leaves, "valueName") && leaves["valueName"].ns == "labels"
    (leaves === nothing || !isempty(task_fixed_output(String(fun)))) && return false
    written = [l.ns for l in values(leaves) if l.writes]
    isempty(written) || return all(in(("labels", "branch_labels")), written)
    any(k -> haskey(leaves, k) && leaves[k].ns == "labels", ("valueName", "outputValueName"))
end

# The segmentation a per-run family's record `stem` belongs to: the one it names (`labelSet`), else the
# only one of `segs` whose name fits; when several fit (names hold dots), the one whose table has the run
# (`_run_qc_live`), and the longest name when the tables don't settle it.
function _run_qc_owner(img::CciaImage, family, stem::AbstractString, doc, segs)::String
    named = string(get(doc, :labelSet, ""))
    isempty(named) || return named
    fits = sort!([s for s in segs if stem == s || startswith(stem, s * ".")]; by = ncodeunits, rev = true)
    length(fits) == 1 && return only(fits)
    live = filter(fits) do s
        p = family.table_path(img, s)
        isfile(p) && _run_qc_live(family, Set(col_names(label_props(p); data_type = :obs)), stem, s)
    end
    length(live) == 1 ? only(live) : first(fits)
end

"""
    segmentation_qc_records(img, vn) -> Vector{@NamedTuple{fun, stem}}

Every QC record on `img` about segmentation `vn`, as `qc/{fun}/{stem}.json`: the bare-`vn` record of each
task keyed by segmentation, the `{vn}.{run}` records of the run families, the `cohort.{fun}` findings
beside either, and the `calibration.{fun}` warnings of runs on `vn`. A record keyed by something else that happens to be spelled `vn` (a graph suffix, an image
version) is not one. Call it while `vn`'s tables are still in place: they settle whose a run is.
"""
function segmentation_qc_records(img::CciaImage, vn::AbstractString)
    out = @NamedTuple{fun::String, stem::String}[]
    isdir(qc_root(img)) || return out
    families = _run_qc_families()
    segs = unique!([String(vn); img_value_names(img); img_value_names(img; field = :labels)])
    for fun in readdir(qc_root(img))
        isdir(qc_fun_dir(img, fun)) || continue
        base = String(chopprefix(fun, "cohort."))
        family = get(families, base, nothing)
        family === nothing && !_qc_keyed_by_segmentation(base) && continue
        for f in readdir(qc_fun_dir(img, fun))
            endswith(f, ".json") || continue
            stem = String(chopsuffix(f, ".json"))
            (stem == vn || (family !== nothing && startswith(stem, "$vn."))) || continue
            if family !== nothing
                own = qc_path(img, base, stem)       # a cohort finding names no label set: its run's record does
                doc = read_qc(img, isfile(own) ? base : fun, stem)
                _run_qc_owner(img, family, stem, doc, segs) == vn || continue
            end
            push!(out, (; fun, stem))
        end
    end
    out
end

"""
    drop_segmentation_qc!(img, vn; on_log) -> nothing

Remove every QC record about segmentation `vn` (`segmentation_qc_records`). Call it before `vn`'s tables go.
Branches made from `vn` under another name outlive it, and so does the assumed-scale warning about them.
"""
function drop_segmentation_qc!(img::CciaImage, vn::AbstractString; on_log::Function = _ -> nothing)
    branches_stay = any(!=(vn), img_value_names(img; field = :branch_labels))
    for r in segmentation_qc_records(img, vn)
        branches_stay && r.fun == "calibration.segment.branching" && continue
        drop_qc!(img, chopprefix(r.fun, "cohort."), r.stem; on_log)
    end
    nothing
end

"""
    rename_segmentation_qc!(img, from, to; on_log) -> nothing

Move segmentation `from`'s QC records to `to`, rewriting the names inside. What is already under `to` is a
deleted segmentation's and goes. A record keeps its file time: the lab log matches QC to the run that wrote
it by that, and the cohort check finds the newest run by it. Call it before `from`'s tables move.
"""
function rename_segmentation_qc!(img::CciaImage, from::String, to::String; on_log::Function = _ -> nothing)
    moves = segmentation_qc_records(img, from)
    stale = setdiff(segmentation_qc_records(img, to), moves)
    foreach(r -> drop_qc!(img, chopprefix(r.fun, "cohort."), r.stem; on_log), stale)
    # one name may extend the other (`B` → `B.x`): the order that never lands on a record still to move
    sort!(moves; by = r -> ncodeunits(r.stem), rev = ncodeunits(to) > ncodeunits(from))
    for (; fun, stem) in moves
        new_stem = to * stem[ncodeunits(from)+1:end]
        old, new = qc_path(img, fun, stem), qc_path(img, fun, new_stem)
        # `to`'s own were cleared, so this is another segmentation's run under the same spelling
        isfile(new) && (on_log("[WARN] Not moved, the name is taken: qc/$fun/$new_stem.json"); continue)
        written = mtime(old)
        doc = read_state_json(old; as = Dict{String,Any})
        doc["valueName"] = new_stem
        haskey(doc, "labelSet") && (doc["labelSet"] = to)
        is_gating_qc_fun(fun) && haskey(doc, "source") &&
            (doc["source"] = _gating_qc_source(img, to, gating_qc_pop_type(fun)))
        write_json_atomic(new, doc)
        f = Base.Filesystem.open(new, Base.Filesystem.JL_O_RDWR)
        try Base.Filesystem.futime(f, written, written) finally close(f) end
        rm(old; force = true)
        on_log("[INFO] Renamed: qc/$fun/$stem.json → $new_stem.json")
    end
    # the set's stored check under the old name, once no image has that name (the others may still)
    foreach(r -> drop_orphan_cohort_qc!(img, chopprefix(r.fun, "cohort."), r.stem; on_log), moves)
    nothing
end
