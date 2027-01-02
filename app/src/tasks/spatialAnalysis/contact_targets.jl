# ── Contact targets — which B populations each contact column set is measured against ─────────────
#
# Shared by both contact routes (spatialAnalysis.cellContacts points, spatialAnalysis.contactsMeshes
# mesh). One column set PER TARGET (#1734): several picked B populations give one distance each, not
# one distance to the nearest of any. Targets group by population PATH with the segmentation prefix
# stripped, so one population split across segmentations (`B/T`, `C/T`) still pools into one set.
# `combineTargets` keeps the pooled form — one set for every B pop together — as an opt-in.

# The mesh route's optional containment columns, `{pt}.cell.{kind}#{target}` beside the distances
# (contactsMeshes `checkContained`). Both routes write the same column set, so a run that does not
# measure containment drops these rather than leave an earlier run's beside its fresh distances.
const CONTAINMENT_COLS = ("contained_by", "contains_n")

# A contact run's distance column `{pt}.cell.contact#{target}`; both routes bank QC under the bare `vn`.
const _CONTACT_RE = contact_col_regex("contact")
const _CONTACT_QC_FUNS = ("spatialAnalysis.cellContacts", "spatialAnalysis.contactsMeshes")

"""
    old_scale_distances(img, value_name) -> Vector{String}

The `min_distance#` columns of this cell table that hold µm at another pixel size than the image has now:
the last finished contacts run that wrote the column logged another `env.scale`. What a run wrote is its
`env.distanceColumns` (a target without cells is skipped, and its old column emptied), or, before that was
logged, what its params name. A column whose run or scale the log doesn't have is left out (unknown).
The frame interval is not compared: a distance has none.
"""
function old_scale_distances(img::CciaImage, value_name::AbstractString)::Vector{String}
    obs = col_names(label_props(img_label_props_path(img, value_name)); data_type = :obs)
    left = String[c.src for c in approach_columns(obs)]
    out = String[]; now = run_scale_used(img)
    isempty(left) && return out
    for e in Iterators.reverse(read_run_log_history(img._dir))      # newest first
        isempty(left) && break
        r = run_log_row(e)
        (r.fn in _CONTACT_QC_FUNS && r.status == "done") || continue
        pops_value_name(_str_list(r.params, "popsA")) == value_name || continue
        task = _task_from_fun_name(r.fn)
        env = _rl_get(e, "env", Dict{String,Any}())
        cols = _rl_get(env, "distanceColumns", nothing)
        wrote = intersect(left, cols !== nothing ? String.(cols) :
                                try task_written_columns(task, img, r.params) catch; String[] end)
        setdiff!(left, wrote)
        was = _rl_get(env, "scale", nothing)
        was isa AbstractDict && !same_run_scale(was, merge(now, Dict{String,Any}("t" => _rl_get(was, "t", nothing)))) &&
            append!(out, wrote)
    end
    sort!(out)
end

# What a contacts run reports for its run-log `env`: the distance columns it really wrote.
_contact_run_env(pt, targets) =
    Dict{String,Any}("distanceColumns" => String["$(pt).cell.min_distance#$(t)" for t in targets])

_contact_target(pop_type_b, popsB) =
    replace(string(pop_type_b, ".", join(sort(collect(String, popsB)), "+")), "/" => "_")

"""
    _contact_target_groups(popsB; combine=false) -> Vector{Vector{String}}

The B refs each contact column set is computed against, in first-picked order. Default: one group per
population PATH with the segmentation prefix stripped — `["B/T", "B/DC"]` → two groups, while the same
population picked from two segmentations (`["B/T", "C/T"]`) stays ONE group and pools (the "may span
segmentations" case). `combine = true` → one group of every ref (the pooled, nearest-of-any form).
Shared by the points (cellContacts) and mesh (contactsMeshes) routes.
"""
function _contact_target_groups(popsB; combine::Bool = false)::Vector{Vector{String}}
    refs = unique(collect(String, popsB))
    (combine || isempty(refs)) && return [refs]
    groups = Vector{String}[]; idx = Dict{String,Int}()
    for r in refs
        path = _split_pop_ref(r, "")[2]
        haskey(idx, path) ? push!(groups[idx[path]], r) : (push!(groups, [r]); idx[path] = length(groups))
    end
    groups
end

# A per-target run that leaves an older COMBINED column set of the same targets beside it: name it in
# the log so a reader seeing both `#flow.B_T` and `#flow.B_DC+B_T` knows the latter is the earlier
# pooled run (kept — it is a different measure, and deleting is the Analysis runs page's job).
function _log_stale_combined(on_log, props_path, pop_type, pop_type_b, popsB, groups)
    length(groups) > 1 || return
    pooled = "$(pop_type).cell.contact#$(_contact_target(pop_type_b, popsB))"
    pooled in col_names(label_props(props_path); data_type = :obs) &&
        on_log("[INFO] earlier combined columns `$(pooled)` (+ min_distance/contact_id) kept; " *
               "delete them under Analysis runs if not wanted")
end

# One (A kind `pt`, target `t`) pair's contact column names — what both routes write, and what the
# analysis-runs listing deletes (`_contact_cols`, with containment always, as a past run may have it).
_contact_col_names(pt, t; contained::Bool = true) =
    String["$(pt).cell.$(k)#$(t)" for k in ("contact", "min_distance", "contact_id", (contained ? CONTAINMENT_COLS : ())...)]

# A target the run skipped (no cells left, or none that could be meshed) keeps nothing of an earlier run: its
# contacts would go on describing cells it no longer holds. Its columns read as a frame without a target cell
# does: for each A cell (`labels`) no distance and not in contact. Containment and approach measures go.
function _clear_contacts!(img, value_name, pop_type, targets, labels; on_log = _ -> nothing)
    path = img_label_props_path(img, value_name)
    obs = col_names(label_props(path); data_type = :obs)
    old = filter(t -> "$(pop_type).cell.contact#$(t)" in obs, targets)
    isempty(old) && return
    n = length(labels)
    out = DataFrame("label" => labels)
    for t in old, (kind, v) in ("contact" => 0.0, "min_distance" => NaN, "contact_id" => 0.0)
        out[!, "$(pop_type).cell.$(kind)#$(t)"] = fill(v, n)
    end
    label_props(path) |> drop_obs(["$(pop_type).cell.$(k)#$(t)" for t in old for k in CONTAINMENT_COLS]) |>
        add_obs(out) |> save!
    prune_stale_contact_partners!(path, ["$(pop_type).cell.contact#$(t)" for t in old]; on_log)
    drop_stale_approach!(img, value_name, pop_type, old; on_log)
    on_log("[INFO] Emptied the earlier run's contact columns of $(join(old, ", "))")
    nothing
end

# What a contact run of `value_name`'s cells against the cells `targets` (`(value_name, label)`) lists its partners
# from: the targets' tracks and frames, `nothing` when none has a track.
_contact_partner_targets(img, targets) = (; cells = targets, found = contact_target_tracks(img, targets))

# Every target within `max_dist` of the cells `rows`, which `_nearest_contacts` (cellContacts.jl) found in contact:
# `(label, row of bCoords)` pairs. Same frames, same own-cell rule.
function _contacts_in_range(aCoords, aLabels, aT, bCoords, bT, rows, max_dist; keys::Tuple)
    timed = aT !== nothing && bT !== nothing
    bs = _rows_by_frame(size(bCoords, 1), timed ? bT : nothing); out = Tuple{Int,Int}[]
    for (t, as) in _rows_by_frame(length(rows), timed ? aT[rows] : nothing)
        js = bs[t]; tree = KDTree(permutedims(bCoords[js, :]))
        for r in rows[as]
            own(k) = keys[2][js[k]] == keys[1][r]
            near = filter!(!own, inrange(tree, aCoords[r, :], max_dist))
            # exactly at the limit the two searches can round apart: the nearest counts, as the flag says
            isempty(near) && (near = first(knn(tree, aCoords[r, :], 1, false, own)))
            append!(out, ((aLabels[r], js[k]) for k in near))
        end
    end
    out
end

# Record who the cells of `value_name` were in contact with: `pairs` of `(label, index into `t.cells`)`.
function _save_partners!(img, value_name, pop_type, target, pairs, t; on_log = _ -> nothing)
    path = img_label_props_path(img, value_name)
    own = is_tracked(img; value_name) ? (d = label_props(path) |> select_cols(["track_id"]) |> as_df;
        Dict(l => (String(value_name), id) for (l, id) in _tracked_label_ids(d.label, d.track_id))) : Dict{Int,Tuple{String,Int}}()
    rec = contact_partner_record(pairs, t.cells, t.found, own)
    save_contact_partners!(path, "$(pop_type).cell.contact#$(target)", rec)
    rec["tracked"] && on_log("[INFO] $(target): $(length(rec["partners"])) target track(s) in contact")
    nothing
end

# The cell-table columns a contact run writes on `img`, named as the runs name them: what
# `task_written_columns` answers for both routes, so `run_write_check` can tell new columns from taken
# ones (the A kind and each target's kind depend on the image's populations — no spec template can say it).
function _contact_columns(img, popsA, popsB; combine::Bool, contained::Bool = false, b_value_name = nothing)
    (isempty(popsA) || isempty(popsB)) && return String[]
    pt = pop_namespace(img, popsA; value_name = pops_value_name(popsA))
    reduce(vcat, (_contact_col_names(pt, _contact_target(pop_namespace(img, refs; value_name = b_value_name), refs);
                                     contained) for refs in _contact_target_groups(popsB; combine)); init = String[])
end
