# ── Parameter table from history ──────────────────────────────────────────────────────────────────
#
# The Methods-section companion to `chain_from_history`: the same steps, grouped the same way
# (`_history_latest`, task + output name, latest done run per image), written as one row per step with
# only what differs from the task spec's defaults. Where the images disagree the spread is reported
# with counts, never resolved — a table for a paper states what ran, not what a chain would pick.
#
# Unlike the chain, nothing is dropped: an import or a crop (never replayed) is a row with a note,
# a run logged before params were recorded is a row saying so, and a training step stays in.

# `is_bookkeeping_param` (left out of the table, and of the claim checks) is in tasks/task/spec_leaves.jl.

# `tkey` (frontend plots/series.ts), a plotted series' key: "popType::valueName/pop" — split on the
# first "::" then the first "/". pop_types and value_names contain no "::", and a pop path always starts
# with "/". Here, the lowest caller; the board readers (ai/lineage.jl, ai/methods_populations.jl,
# analysis_export_provenance.jl) use it too.
function _parse_tkey(k::AbstractString)
    c = findfirst("::", k)
    pop_type, rest = c === nothing ? ("live", String(k)) : (String(k[1:first(c)-1]), String(k[last(c)+1:end]))
    i = findfirst('/', rest)
    i === nothing ? (; popType = pop_type, valueName = rest, pop = "") :
                    (; popType = pop_type, valueName = String(rest[1:i-1]), pop = String(rest[i:end]))
end

"""
Flat spec defaults of task `fn` — `key => default`; a repeatable group is `key => (params, entry)`.

`um_scale` (`um_auto_scale` of the image a run ran on): the defaults of a copy of the spec scaled by
`scale_spec_defaults!` — a `unit` param's default, a group's default entries and `entryDefaults` seeds,
as `resolve_run_params` filled them for that image — so a µm param left at its default on a SIM image
reads as the default.
"""
function _history_param_defaults(fn::String; um_scale::Real = 1.0)::Dict{String,Any}
    out = Dict{String,Any}()
    specs = _fn_specs(fn)
    # a composite's steps: the first step's default wins a shared key, and a later step's default for a
    # key an earlier step sets (`_step_default_counts`) never counts — as the run log is stamped
    # (`with_step_defaults`), so a name left at its default never reads as changed
    for (i, sp) in enumerate(specs)
        sp === nothing && continue
        if um_scale != 1
            sp = deepcopy(sp)   # never the registry's own spec
            scale_spec_defaults!(sp, um_scale)
        end
        d = _hp_defaults!(Dict{String,Any}(), get(sp, "params", []))
        for (k, v) in d
            (_step_default_counts(i, k) && !haskey(out, k)) && (out[k] = v)
        end
    end
    out
end

function _hp_defaults!(out, ps)
    for p in ps
        p isa AbstractDict || continue
        t = string(get(p, "type", "")); k = string(get(p, "key", ""))
        if t == "group" && get(p, "repeatable", false) == true
            child = Dict{String,Any}()
            _hp_defaults!(child, get(p, "params", []))
            out[k] = (; child, first = get(p, "default", nothing), table = get(p, "entryDefaults", nothing))
        elseif t in ("section", "group")
            _hp_defaults!(out, get(p, "params", []))   # children are stored under their own flat key
        elseif !isempty(k) && haskey(p, "default")
            out[k] = p["default"]
            # a run saved in frames is compared with the default it had then
            fk = get(p, "framesKey", nothing)
            fk === nothing || !haskey(p, "framesDefault") || (out[string(fk)] = p["framesDefault"])
        end
    end
    out
end

# The µm factor of the image `uid` of `proj` (`um_auto_scale`), cached in `cache` — what a run on it
# filled its omitted µm params at. An image that can't be loaded → 1.
_history_um_scale(proj, uid::AbstractString, cache::AbstractDict) = get!(cache, uid) do
    img = try init_object(proj.uid, uid) catch; nothing end
    img isa CciaImage ? um_auto_scale(img) : 1.0
end

# `_hp_entry_defaults` (what a new entry at a position starts with) lives in tasks/task/um_scale.jl.

# A run's params as flat `key => (value, default)`; a repeatable group's entries become `key[i].child`.
# A key the spec gives no default for carries `missing` (always reported when set). A renamed param
# saved under a former key (`leaves`' `formerKeys`, see `_history_current_params`) is reported under
# its current key, against that key's default — in a group entry too.
#
# An entry's default is what an entry under its STORED key starts with — the key the run filled it by
# (`_apply_group_entry_defaults`) before `_apply_group_order` renumbered it into run order.
# `group_keys` (the run log's `groupKeys`, `run_log_row`) gives it for a group the run reordered;
# params that still carry the note inline (a chain run's `node_params`) give it themselves. A group not
# in it kept its keys, and is read by position.
function _hp_flat(params::AbstractDict, defaults::Dict{String,Any}, leaves = nothing;
                  group_keys = nothing, fn::AbstractString = "")
    out = Dict{String,Tuple{Any,Any}}()
    note = something(group_keys, get(params, GROUP_KEYS_PARAM, nothing), Some(nothing))
    note = note isa AbstractDict ? Dict{String,Any}(string(gk) => gv for (gk, gv) in note) : nothing
    for (k, v) in _history_current_params(params, leaves)
        (k == GROUP_KEYS_PARAM || _composite_sets(fn, k)) && continue      # the run never used the latter
        g = get(defaults, k, missing)
        if g isa NamedTuple && v isa AbstractDict
            ids = sort!(collect(keys(v)); by = x -> something(tryparse(Int, string(x)), typemax(Int)))
            stored = note === nothing ? nothing : get(note, k, nothing)
            for (pos, i) in enumerate(ids)
                e = v[i]
                e isa AbstractDict || continue
                sk = stored isa AbstractVector && pos <= length(stored) ? tryparse(Int, string(stored[pos])) : nothing
                ed = _hp_entry_defaults(g, something(sk, pos - 1))
                for (ck, cv) in _history_current_params(e, leaves)
                    out["$k[$i].$ck"] = (cv, get(ed, ck, missing))
                end
            end
        else
            out[k] = (v, g isa NamedTuple ? missing : g)
        end
    end
    out
end

# a row's `cite`: the citation DOIs of the task (and a composite's steps) under every image's params,
# one cell. `nothing` = a task that no longer exists. Read by current key: a run saved before a param's
# rename has its value under the former one, which a citation's condition does not name. A method that turns on
# a param the run predates is not cited, unless the spec says what such a run ran (`absentDefault`). A composite's
# older runs left out step settings they ran at the default (`with_step_defaults`), so there the default stands in,
# as it does for a chain record's params (`logged` false: a node holds only what it set). `versions` = the runs'
# (`run_entry_version`), for a citation's `from`.
function _hp_cite(fn::AbstractString, params_list = [nothing]; logged = fill(true, length(params_list)),
                  versions = fill(nothing, length(params_list)))
    task = try _task_from_fun_name(fn) catch; nothing end
    task === nothing && return ""
    leaves = _history_leaves(fn)
    ran(p, l) = !(p isa AbstractDict) ? p : (c = _history_current_params(p, leaves); l ? run_params_as_ran(fn, c) : c)
    dois = (task_citations(task, ran(p, l); logged = l && !(task isa CompositeTask), version)
            for (p, l, version) in zip(params_list, logged, versions))
    join(unique!(reduce(vcat, dois; init = String[])), "; ")
end
_hp_empty(v) = v === nothing || v === missing || v == "" || (v isa Union{AbstractVector,AbstractDict} && isempty(v))
_hp_key(v) = _hp_empty(v) ? "" : v isa Real && !(v isa Bool) ? string(Float64(v)) : JSON3.write(v)
_hp_show(v) = _hp_empty(v) ? "(none)" : v isa AbstractString ? v :
              v isa AbstractVector && all(x -> x isa Union{AbstractString,Real}, v) ? join(string.(v), ", ") :
              v isa Real ? string(v) : JSON3.write(v)

"""
    history_params_table(proj, image_uids) -> Vector{Dict}

One row per step that ran on `image_uids` (grouped as `chain_from_history` groups them), for a Methods
table: `step`, `task`, `output`, `images` (`"n/N"`), `lastRun`, `relation` (scoped only: `made` /
`ran on`), `taskIds` (the run-log task ids behind the row), `changedFromDefault` (`key=value; …`,
only params every image ran with the same non-default value), `conflicts` (`key: a (n) | b (m); …`,
params the images disagree on), `note` (why a step is not something a chain replays, or why its
params are unknown), `cite` (the task spec's `citations` DOIs, `; `-joined, `""` when it has none).

`pops` cuts the table to what a board shows (`nothing` = the whole history): board population keys
(`popType::labelSet/pop`) plus `cluster_runs` (`"popType:suffix"`, the run a board's cluster panels
draw) — see `_history_scope`.

`task_ids` cuts it to the run-log entries of those task ids (`nothing` = every run): a chain run's
table is the runs its nodes made (`methods_report`), not whatever ran on its images since.

`usage_runs` (a set's Methods) marks each row's `usage`: `""` part of the analysis, `"redone"` or
`"trial"` (`_history_usage`; the runs are the cluster runs current populations filter on, which keep
their step however few images it covered). Every row also carries `spread` — the `conflicts` as data,
flat key → `[(value, n images)]`, most images first — for text that states the spread in words.
"""
function history_params_table(proj::CciaProject, image_uids::Vector{String};
                              pops::Union{Nothing,AbstractVector} = nothing,
                              cluster_runs::AbstractVector = String[],
                              task_ids::Union{Nothing,AbstractVector} = nothing,
                              usage_runs = nothing)::Vector{Dict{String,Any}}
    leaves = Dict{String,Any}()
    leaves_of(fn) = get!(() -> _history_leaves(fn), leaves, fn)
    # a named run may have rotated into the run-log archive; the whole history is read only then
    rows = _history_rows(proj, image_uids; archive = task_ids !== nothing)
    if task_ids !== nothing
        want_ids = Set{String}(String.(task_ids))
        filter!(r -> r.taskId in want_ids, rows)
    end
    latest, held, skipped = _history_latest(rows, leaves_of)
    N = length(image_uids)
    why_of = Dict((r.fn, r.uid) => w for (r, w) in skipped)
    out = Dict{String,Any}[]

    groups = [(k, v, false) for (k, v) in latest]
    append!(groups, [(k, v, true) for (k, v) in held])
    sort!(groups; by = g -> minimum(r.at for r in values(g[2])))
    groups = [(g..., "") for g in groups]
    # set scope: which steps the analysis moved past (`_history_usage`), "" = part of it
    usage = usage_runs === nothing ? Dict{Int,String}() : _history_usage(groups, leaves_of, N, usage_runs)
    groups = [(g..., get(usage, i, "")) for (i, g) in enumerate(groups)]
    unmade = Tuple{String,String}[]
    if pops !== nothing
        runs = _hp_cluster_runs(proj, image_uids, [_parse_tkey(string(k)) for k in pops], String.(cluster_runs))
        # label set → the populations shown on it; a `labels` key (a segmentation QC plot) draws the
        # objects themselves, so nothing run on them since is part of it
        shown = Dict{String,Vector{String}}()
        for t in (_parse_tkey(string(k)) for k in pops)
            isempty(t.valueName) && continue
            # a branch network's populations sit on the network, not on the label set of its name
            t.popType == "branch" && (push!(runs, ("branch_labels", t.valueName, "segment.")); continue)
            v = get!(Vector{String}, shown, t.valueName)
            t.popType == "labels" || push!(v, t.pop)
        end
        relation, unmade = _history_scope(groups, leaves_of, shown, runs)
        groups = [(g[1:3]..., relation[i], g[5]) for (i, g) in enumerate(groups) if haskey(relation, i)]
    end
    scales = Dict{String,Float64}()
    for ((fn, _), by_img, is_held, relation, use) in groups
        # each image's run against the defaults at ITS µm factor — what an omitted µm param ran with
        defaults_at = Dict{Float64,Dict{String,Any}}()
        defaults(uid) = get!(() -> _history_param_defaults(fn; um_scale = _history_um_scale(proj, uid, scales)),
                             defaults_at, _history_um_scale(proj, uid, scales))
        spec = try _task_spec(_task_from_fun_name(fn)) catch; nothing end
        out_name, _ = _history_output(fn, first(values(by_img)).params, leaves_of(fn))
        flats = [_hp_flat(r.params, defaults(r.uid), leaves_of(fn); group_keys = get(r, :group_keys, nothing), fn)
                 for r in values(by_img)]
        changed = String[]; conflicts = String[]; spread = Dict{String,Any}()
        for k in sort!(unique(vcat((collect(keys(f)) for f in flats)...)))
            l = get(something(leaves_of(fn), Dict{String,_HistoryLeaf}()), k, nothing)
            # the version a step wrote is shown as the output; the one it read is a setting, and
            # only worth a column when the images disagree on it
            in_version = k == "valueName" && l !== nothing && l.type == "valueNameSelection" && !l.writes
            k == "valueName" && !in_version && continue
            is_bookkeeping_param(k) && continue
            # a crop box is drawn per image; its coordinates mean nothing in a table
            (l !== nothing && l.type == "imagePicker") && (push!(changed, "$k=(set per image)"); continue)
            vals = [haskey(f, k) ? f[k][1] : nothing for f in flats]
            dflts = [f[k][2] for f in flats if haskey(f, k)]   # per image: a µm default is at its scale
            vals = [_history_value(v, l) for v in vals]
            counts = Dict{String,Tuple{Any,Int}}()
            for v in vals
                kk = _hp_key(v)
                counts[kk] = (v, get(counts, kk, (v, 0))[2] + 1)
            end
            if length(counts) == 1
                in_version && continue
                v = first(vals)
                same = all(d -> d === missing ? _hp_empty(v) : _hp_key(v) == _hp_key(d), dflts)
                same || push!(changed, "$k=$(_hp_show(v))")
            else
                vs = sort!(collect(values(counts)); by = x -> (-x[2], _hp_key(x[1])))   # most images first, then by value
                spread[k] = [(v, n) for (v, n) in vs]
                push!(conflicts, "$k: " * join(("$(_hp_show(v)) ($n)" for (v, n) in vs), " | "))
            end
        end
        note = is_held ? get(why_of, (fn, first(keys(by_img))), "") : ""
        push!(out, Dict{String,Any}(
            "step" => spec === nothing ? fn : string(get(spec, "label", fn)), "task" => fn,
            "output" => out_name, "images" => "$(length(by_img))/$N",
            "lastRun" => maximum(r.at for r in values(by_img)),
            "changedFromDefault" => join(changed, "; "), "conflicts" => join(conflicts, "; "),
            "spread" => spread, "note" => note, "relation" => relation, "usage" => use,
            "cite" => _hp_cite(fn, [r.params for r in values(by_img)]; logged = [r.logged for r in values(by_img)],
                               versions = [r.version for r in values(by_img)]),
            # the run-log task ids of the runs this row reports (one per image's latest run; a chain
            # record or an entry from before task ids were logged has none) — the export provenance
            "taskIds" => sort!(unique(String[r.taskId for r in values(by_img) if !isempty(r.taskId)]))))
    end

    # runs with no params to report — logged before params were recorded, or a task that is gone —
    # unless a later run of the same task on that image is already in a row above
    known = Set((fn, u) for ((fn, _), by_img, _, _) in groups for u in keys(by_img))
    lost = Dict{Tuple{String,String},Set{String}}()
    for (r, w) in skipped
        (r.legacy || w == "this task no longer exists") || continue
        # a scoped table can't place a run whose params (and so outputs) are unknown — say so anyway
        # for a task that is otherwise in the lineage, or that would have made something left unmade
        pops === nothing || any(g -> g[1][1] == r.fn, groups) ||
            any(u -> !isempty(u[2]) && startswith(r.fn, u[2]), unmade) || continue
        (r.fn, r.uid) in known && continue
        push!(get!(Set{String}, lost, (r.fn, r.legacy ? "ran before params were recorded" : w)), r.uid)
    end
    for ((fn, w), uids) in sort!(collect(lost); by = first)
        push!(out, Dict{String,Any}("step" => fn, "task" => fn, "output" => "", "images" => "$(length(uids))/$N",
                                    "lastRun" => "", "changedFromDefault" => "", "conflicts" => "",
                                    "note" => "parameters unknown — $w", "relation" => "", "taskIds" => String[],
                                    "cite" => _hp_cite(fn)))
    end
    # what the board shows that no recorded run made: said, so a gap never reads as a complete answer
    for (what, _) in unmade
        push!(out, Dict{String,Any}("step" => what, "task" => "", "output" => "", "images" => "",
                                    "lastRun" => "", "changedFromDefault" => "", "conflicts" => "",
                                    "note" => "no recorded run made this — ran before the run log, or outside Cecelia",
                                    "relation" => "made", "taskIds" => String[], "cite" => ""))
    end
    out
end
