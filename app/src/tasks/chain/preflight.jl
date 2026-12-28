# ── Pre-flight: what a chain run will hit on each image, before it starts ──────
#
# Run 29 images through a chain built on three, and the first sign that image 17 has no `SHG` channel is
# a failed node an hour in. This reads the template against each target image up front and names, per
# image and step, what is missing. Advisory: the run is still the user's call (fault isolation keeps a
# bad image from stopping the others). Design: docs/todo/CHAIN_FROM_HISTORY_PLAN.md → Pre-flight checks.
#
#   fail — the step cannot work here: a channel the image lacks, an input that is neither on the image
#          nor made earlier in the chain
#   warn — it will run, but not as you may expect: skipped (missing axis / pixel size), or it replaces
#          an output the image already has (`run_replaces`: an image version only while
#          keepPreviousVersion is off; a name outside the image only when the run log made it)

# The namespace → image-field table (`_preflight_fields` / `_preflight_has`) is in tasks/task/spec_leaves.jl:
# the run log's provenance reads it too.

# The params a run of `task` will execute with: `resolve_run_params`, as `run_task` prepares every run,
# plus a composite's step defaults (`with_step_defaults`, tasks/task/composite.jl) — the same params the
# scheduler stamps the run log with at open, so both name the same output.
_will_run_params(task::CciaTask, params::AbstractDict, scope)::Dict{String,Any} =
    with_step_defaults(task, resolve_run_params(task, params, scope))

# Names a node's ancestors produce in this chain — an input that will exist by the time the node runs.
function _preflight_produced(t::ChainTemplate, node_id::String)::Set{String}
    out = Set{String}()
    for n in t.nodes
        n.id in _ancestors(t, node_id) || continue
        for name in (task_output_name(n.fn, n.params), task_fixed_output(n.fn))
            isempty(name) || push!(out, name)
        end
    end
    out
end

"""
    chain_preflight(proj, template, image_uids) -> Vector{Dict}

`[{imageUid, nodeId, fn, level: "fail" | "warn", message}]` — empty when nothing stands out.
"""
function chain_preflight(proj::CciaProject, t::ChainTemplate, image_uids::Vector{String})
    problems = Dict{String,Any}[]
    add!(uid, n, level, msg) = push!(problems, Dict{String,Any}(
        "imageUid" => uid, "nodeId" => n.id, "fn" => n.fn, "level" => level, "message" => msg))
    produced = Dict(n.id => _preflight_produced(t, n.id) for n in t.nodes)
    for uid in image_uids
        img = try init_object(proj.uid, uid) catch; nothing end
        img isa CciaImage || continue
        for n in t.nodes
            task = try _task_from_fun_name(n.fn) catch; nothing end
            task === nothing && continue
            if !task_applies(task, img)
                add!(uid, n, "warn", "skipped: $(task_applicability_reason(task, img))")
                continue
            end
            leaves = something(_history_leaves(n.fn), Dict{String,_HistoryLeaf}())
            vn = string(get(n.params, "valueName", VERSIONED_DEFAULT_VAL))
            for (k, v) in n.params
                l = get(leaves, k, nothing)
                l === nothing && continue
                if l.type == "valueNameSelection" && !l.writes && v isa AbstractString && !isempty(v)
                    (v in produced[n.id] || _preflight_has(img, v, l.ns)) ||
                        add!(uid, n, "fail", "no '$v' on this image, and no earlier step makes it")
                elseif l.type == "channelSelection" && !isnothing(v) && !(v isa AbstractVector && isempty(v))
                    names = something(channel_names(img; value_name = vn in produced[n.id] ? nothing : vn), String[])
                    try
                        channel_indices(v, names; what = k)
                    catch e
                        add!(uid, n, "fail", sprint(showerror, e))
                    end
                end
            end
            # what the step overwrites: `run_replaces`, the answer the run log stamps at open — every
            # namespace (regions, clusters, HMM columns are found through the run log, not the image),
            # write-intos, and keepPreviousVersion (image versions are kept; a label set never is)
            # …asked with the params the step will RUN with (`resolve_run_params`, as `run_task` prepares
            # every run): an output name the node leaves out is the spec default it will write
            r = try _write_replaces(n.fn, img, _will_run_params(task, n.params, img)) catch; nothing end
            r === nothing || add!(uid, n, "warn", "replaces the existing '$(r["name"])'")
            edits = run_track_edits(n.fn, img, _will_run_params(task, n.params, img))
            edits > 0 && add!(uid, n, "warn", "replaces $edits track edit$(edits == 1 ? "" : "s") made by hand")
        end
    end
    problems
end

# `run_replaces`, less a write-into the run log still names although nothing of it is left: a task that says
# everything it writes (`task_written_columns`), none of it in the table (track measures after a re-track
# dropped the earlier ones). A task that declares nothing keeps the log's answer.
function _write_replaces(fn::AbstractString, img::CciaImage, p::AbstractDict)
    r = run_replaces(fn, img, p)
    r === nothing && return nothing
    leaves = _history_leaves(String(fn))
    name, _, into = _run_output_identity(fn, p, leaves)
    into || return r
    c = _run_column_check!(Dict{String,Any}(), _task_from_fun_name(fn), Dict{String,Any}(p), leaves, [img]; into_set = name)
    haskey(c, "columns") && !haskey(c, "columnsTaken") ? nothing : r
end

# ── One run, before it is submitted: what it writes, and what that replaces ─────────────────────

"""
    run_write_check(fun_name, imgs, params) -> Dict

What a run of `fun_name` with `params` WOULD write on `imgs`, asked before it is submitted — for an agent
starting work in a GUI user's project (`POST /api/tasks/write-check`, docs/todo/AGENT_GUI_RUNS_PLAN.md
D3). Params resolve as `run_task` resolves them (`resolve_run_params`), so an omitted name is the
default name the run will write. It lives with the chain pre-flight: the
same question — what a run will hit, before it starts — for one run, from the run log's `run_replaces`. Keys, each absent when there is nothing:

  output   — `{name, ns, into, key?}`: what the run writes (`_run_output_identity`) and the param that
             names it. Absent = the run names no output.
  replaces — `{imageUid => run_replaces(…)}` for each image where that output already exists
             (`_write_replaces`: for a write-into, while the table still holds any of it).
  trackEdits — `{imageUid => n}`: hand edits to the tracks this run would replace (`run_track_edits`).
  free     — when something is replaced and a param names the output (not a write-into): the first of
             `<name>_2`, `<name>_3`, … that replaces nothing on any of `imgs` (`free_label_name`'s naming).
  effect   — `task_output_effect`: "new-image" (bin, crop, register: the source image is untouched),
             "new-version" or "in-place". Absent = undeclared.
  measures — true when a run that MAKES a label set also writes into it (a segment + measure composite).
             A run Claude starts leaves the active set alone (`run_by_ai`); the user's own run moves it.
  aiMade   — for a write into a label set: true when on every image the set was made by an AI run
             (`output_made_by_ai`), so the run changes only Claude's own work, never the user's table.
  defaultUnclear — `[imageUid…]` where a run that measures cannot keep the active set, because the
             image's readers already disagree on it (`label_props_active_pin`): a Claude measure there
             would be refused by the measure step, after any segmentation before it had run.

A run that names no output reports instead, when its spec declares them (`producesColumns`, HMM's
`colName`) or its task does (`task_written_columns`: the contact routes, motifs, lens scores), the columns
it writes — `columns` — and `columnsTaken`, `{imageUid => [col…]}` for each image (`task_written_images`)
where the set it writes (`task_written_set`, else any label set) already has one, in the cell table or the
per-track table (`add_obs` overwrites a column in place). A write INTO a label set reports both as well
when its task answers `task_written_columns` (track measures).
"""
function run_write_check(fun_name::AbstractString, imgs::AbstractVector, params::AbstractDict)
    fn = String(fun_name)
    out = Dict{String,Any}()
    leaves = _history_leaves(fn)
    leaves === nothing && return out
    task = try _task_from_fun_name(fn) catch; nothing end
    task === nothing && return out
    p = _will_run_params(task, params, imgs)
    eff = task_output_effect(task)
    eff === nothing || (out["effect"] = eff)
    name, ns, into = _run_output_identity(fn, p, leaves)
    isempty(name) && return _run_column_check!(out, task, p, leaves, imgs)
    key = into ? task_writes_into_key(fn) : _run_output_key(p, leaves, name)
    o = Dict{String,Any}("name" => name, "ns" => ns, "into" => into)
    isempty(key) || (o["key"] = key)
    out["output"] = o
    (ns == "labels" && !into && !isempty(task_writes_into_key(fn))) && (out["measures"] = true)
    (ns == "labels" && into && !isempty(imgs) && all(img -> output_made_by_ai(img, name, ns), imgs)) &&
        (out["aiMade"] = true)
    # a write-into that says everything it writes: on the user's set it only adds when none is there yet
    (ns == "labels" && into) && _run_column_check!(out, task, p, leaves, imgs; into_set = name)
    if "segment.measureLabels" in _run_step_funs(fn)
        unclear = [img.uid for img in imgs if last(label_props_active_pin(loaded_label_props(img)))]
        isempty(unclear) || (out["defaultUnclear"] = unclear)
    end
    edits = Dict(img.uid => run_track_edits(fn, img, p) for img in imgs)
    filter!(((_, n),) -> n > 0, edits)
    isempty(edits) || (out["trackEdits"] = edits)
    reps = Dict{String,Any}()
    for img in imgs
        r = _write_replaces(fn, img, p)
        r === nothing || (reps[img.uid] = r)
    end
    isempty(reps) && return out
    out["replaces"] = reps
    # a kept run's folder without its record never finished: its tables are partial (tasks/kept_analysis.jl)
    ns == KEPT_ANALYSIS_NS && !isempty(imgs) && (out["finished"] =
        isfile(joinpath(kept_analysis_dir(img_project_dir(first(imgs)), fn, name), KEPT_RUN_RECORD)))
    (into || isempty(key)) && return out
    for i in 2:99
        q = merge(p, Dict{String,Any}(key => "$(name)_$(i)"))
        all(img -> run_replaces(fn, img, q) === nothing, imgs) || continue
        out["free"] = "$(name)_$(i)"
        break
    end
    out
end

# `run_write_check`'s columns: those a run writes (`_history_products`, or the task's own
# `task_written_columns` where the names depend on the image) and, per image, those already in the tables of
# the set it writes. Where the params do not name that set (`task_written_set` = nothing), ANY set counts: a
# task without a `valueName` (HMM) resolves its populations against image 1's active set, which a per-image
# read cannot mirror. `into_set` = the set a write-into names; there only the task's own answer counts, since
# a spec's `producesColumns` does not claim to be all it writes.
function _run_column_check!(out::Dict{String,Any}, task, p::Dict{String,Any}, leaves, imgs;
                            into_set::Union{String,Nothing} = nothing)
    spec_cols = into_set === nothing ? sort!(unique(last.(first(_history_products(p, leaves))))) : String[]
    imgs = try task_written_images(task, imgs, p) catch; return out end   # unknown reach: declares nothing
    per_img = Dict{String,Vector{String}}()
    for img in imgs
        # an answer that cannot be computed (a population the image lacks) declares nothing: refused
        c = try task_written_columns(task, img, p) catch; return out end
        per_img[img.uid] = something(c, spec_cols)
    end
    want = isempty(imgs) ? spec_cols : sort!(unique(reduce(vcat, values(per_img))))
    isempty(want) && return out
    out["columns"] = want
    taken = Dict{String,Any}()
    for img in imgs
        have = Set{String}()
        vn1 = into_set === nothing ? task_written_set(task, img, p) : into_set
        for vn in (vn1 === nothing ? img_value_names(img) : [vn1])
            # a label set whose table is missing or unreadable has no columns to overwrite
            union!(have, try col_names(label_props(img; value_name = vn); data_type = :obs) catch; String[] end)
            union!(have, try track_table_cols(img, vn) catch; String[] end)
        end
        hit = filter(in(have), per_img[img.uid])
        isempty(hit) || (taken[img.uid] = hit)
    end
    isempty(taken) || (out["columnsTaken"] = taken)
    out
end

# The param that names output `name`: a writing leaf holding it (a renamed one under its saved key, as
# `_history_output` matches), else the legacy `outputValueName`. "" = a fixed output no param names.
function _run_output_key(params::AbstractDict, leaves, name::AbstractString)::String
    for (k, l) in leaves
        l.writes || continue
        kk = something(_stored_key(k, l.former, params), k)
        string(get(params, kk, "")) == name && return kk
    end
    string(get(params, "outputValueName", "")) == name ? "outputValueName" : ""
end
