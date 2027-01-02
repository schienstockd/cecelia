# ── Chain from history ────────────────────────────────────────────────────────
#
# "I tried things on these images; do the rest the same way." Turns what actually ran on a few exemplar
# images into a chain template, mechanically — no LLM. Pure: reads run logs, chain run records and task
# specs, writes nothing; the result is reviewed and saved through the whiteboard's own path.
# Design + the two real projects it was checked against: docs/todo/CHAIN_FROM_HISTORY_PLAN.md, Part B.
#
#   1. collect   every DONE run on the exemplars — the run log, plus chain run records (they outlive
#                the run log's start and its 200-row cap)
#   2. drop      what must not replay: unknown tasks, per-image geometry (an `imagePicker` param), a run
#                logged before params were recorded
#   3. group     by identity (B4): task + output name; a task with no output name is keyed by what it
#                reads. Latest done run wins per image — exact for an output that overwrites
#   4. merge     across exemplars into one node; params that differ become CONFLICTS (B7), never a guess
#   5. wire      A → B when a param of B names A's output IN A's NAMESPACE (B5), reads a population
#                A derives (`producesPop`: tracking's `…/_tracked`) or a column A writes
#                (`producesColumns`: HMM's `live.cell.hmm.state.<colName>`); then drop the edges
#                another path already implies (segment → gate → tracking needs no segment → tracking)
#   6. keep      the chosen final outputs (default: all) and everything upstream of them (B3)
#   7. models    a training step whose model exists is dropped; its consumers keep using the model (B9)
#   8. gates     a population read downstream that no step produces → a `gate.manual_gate` step (B6)

const _HISTORY_GATE_FN = "gate.manual_gate"

"""One task as it ran on the exemplars — a node of the suggested chain."""
struct HistoryStep
    id::String
    fn::String
    params::Dict{String,Any}
    at::String                    # latest run (ISO, sortable)
    image_uids::Vector{String}    # exemplars it ran on
    output::String                # the name it writes ("" = none)
    output_ns::String             # that name's namespace: "labels", "models", … ("" = an image version)
    columns::Vector{Tuple{String,String}}       # (label set, column) it writes (`producesColumns`)
    pops::Vector{Tuple{String,String,String}}   # (label set, population, marker) it derives (`producesPop`)
end

HistoryStep(id, fn, params, at, image_uids, output, output_ns) =
    HistoryStep(id, fn, params, at, image_uids, output, output_ns, Tuple{String,String}[],
                Tuple{String,String,String}[])

# ── spec reading ── the leaf readers (`_history_leaves`, `_history_output`, `_keyed_strings`,
# `gated_pop_refs`) live in tasks/task/spec_leaves.jl; the run log's provenance reads them too.

# A run's saved `params` keyed by current key: a renamed param (`formerKeys`, from `_history_leaves`)
# saved under a former spelling moves to its current key — which spelling wins is `_stored_key`'s
# precedence — and the former spellings are dropped. Comparing runs saved either side of a rename by
# this view keeps one param one param. Top level only; `_hp_flat` applies it to group entries too.
function _history_current_params(params::AbstractDict, leaves)::Dict{String,Any}
    out = Dict{String,Any}(string(k) => v for (k, v) in params)
    leaves === nothing && return out
    for (k, l) in leaves
        isempty(l.former) && continue
        sk = _stored_key(k, l.former, out)
        v = sk === nothing ? nothing : out[sk]
        foreach(f -> delete!(out, f), l.former)
        sk === nothing || (out[k] = v)
    end
    out
end

# A run's params (by current key) less every µm value still at the default its image filled it with
# (`resolve_run_params` at `um_scale`, the run's image's `um_auto_scale`): a top-level `unit` param equal
# to its scaled default, and a group entry's `unit` sub-params when ALL of them equal what an entry under
# that KEY starts with, scaled (`_fill_entry_defaults`'s rule). Left out of a chain node, the server scales it for each
# image the chain runs on — the chain editor's contract (`topLevelDefaults` / `withoutEntryUmDefaults`) —
# instead of pinning a SIM run's 1 µm on a 2P image; and two exemplars at different scales that both
# kept the default are not a conflict. A value the user set (≠ the default) stays.
function _history_without_um_defaults(fn::AbstractString, params::Dict{String,Any}, um_scale::Real)::Dict{String,Any}
    task = try _task_from_fun_name(String(fn)) catch; nothing end
    task === nothing && return params
    top = Set{String}(); old_um = Set{String}(); grp = Dict{String,Set{String}}()
    function walk(ps, into)
        for p in something(ps, Any[])
            p isa AbstractDict || continue
            t = string(get(p, "type", "")); k = string(get(p, "key", ""))
            if _is_repeatable_group(p)
                walk(get(p, "params", nothing), get!(Set{String}, grp, k))
            elseif t in ("section", "group")
                walk(get(p, "params", nothing), into)
            elseif !isempty(k) && _is_length_param(p)
                push!(into, k)
            elseif get(p, "framesKey", nothing) !== nothing && _is_length_param(_old_frames_spec(p))
                push!(old_um, string(p["framesKey"]))   # tracking's old radius: its default scaled too
            end
        end
    end
    for sub in (task isa CompositeTask ? vcat(Any[task], _composite_steps(task)) : Any[task])
        sp = _task_spec(sub)
        sp === nothing || walk(get(sp, "params", nothing), top)
    end
    (isempty(top) && isempty(old_um) && isempty(grp)) && return params
    defaults = _history_param_defaults(String(fn); um_scale)
    out = copy(params)
    for k in top
        haskey(out, k) && haskey(defaults, k) && _hp_key(out[k]) == _hp_key(defaults[k]) && delete!(out, k)
    end
    # left out, an old setting would run in minutes: kept as the old default, which scales per image
    for k in old_um
        haskey(out, k) && haskey(defaults, k) && _hp_key(out[k]) == _hp_key(defaults[k]) && (out[k] = OLD_DEFAULT)
    end
    for (gk, cks) in grp
        g = get(defaults, gk, nothing); v = get(out, gk, nothing)
        (g isa NamedTuple && v isa AbstractDict && !isempty(cks)) || continue
        entries = Dict{String,Any}()
        for (ek, e) in v
            if e isa AbstractDict
                start = _hp_entry_defaults(g, max(0, something(tryparse(Int, string(ek)), 0)))
                ums = [string(ck) for ck in keys(e) if string(ck) in cks]
                # all or none: the log holds entries renumbered into run order (`modelsOrder` is gone),
                # so a pass run out of order meets another position's start. Dropping only the µm
                # values that happen to match would run one pass at two scales; kept whole, the entry
                # runs as it ran on the exemplar.
                at_start = !isempty(ums) && all(ck -> haskey(start, ck) && _hp_key(e[ck]) == _hp_key(start[ck]), ums)
                at_start && (e = Dict{String,Any}(string(ck) => cv for (ck, cv) in e if !(string(ck) in cks)))
            end
            entries[string(ek)] = e
        end
        out[gk] = entries
    end
    out
end

# A saved value as the task reads it, where an older saved shape means the same thing: a multi-select
# population picker saved as "NONE" / one bare string before it took a list reads through the parsers'
# `_str_list` ("NONE"/"" drop out — empty IS the whole segmentation). So an old run and a new one key,
# merge and compare as one value. A single picker (`branching.refPops`, default "NONE") is left alone.
_history_value(v, l) =
    l !== nothing && l.type == "popSelection" && l.multiple && (v isa AbstractString || v isa AbstractVector) ?
        _str_list(Dict("v" => v), "v") : v

# The label sets a run's population pickers name (`Tcells/qc/OTI/_tracked` → `Tcells`).
function _history_pop_sets(params::AbstractDict, lv)::Vector{String}
    own = string(get(params, "valueName", VERSIONED_DEFAULT_VAL))
    sets = String[]
    for (k, s) in _keyed_strings(params)
        l = get(lv, k, nothing)
        (l !== nothing && l.type == "popSelection" && !_whole_pop(s)) || continue
        push!(sets, first(_split_pop_ref(s, own)))
    end
    sort!(unique!(sets))
end

# The cell-table columns a run writes (`producesColumns`, `{}` = the param's value) — into each label
# set its population pickers name ("" = none named) — and the populations it derives (`producesPop`:
# tracking `/qc/OTI` on `Tcells` → (`Tcells`, `/qc/OTI`, `_tracked`); the whole segmentation → path
# ""). Neither is an output name, so neither goes through `_history_output`.
function _history_products(params::Dict{String,Any}, lv)
    params = _history_current_params(params, lv)
    cols = Tuple{String,String}[]
    pops = Tuple{String,String,String}[]
    own = string(get(params, "valueName", VERSIONED_DEFAULT_VAL))
    sets = _history_pop_sets(params, lv)
    for (k, l) in lv
        v = get(params, k, nothing)
        # a picker's value: one string, or a multi-select's list (tracking several pops in one run)
        vs = v isa AbstractString ? String[v] :
             v isa AbstractVector ? String[string(x) for x in v if x isa AbstractString && !isempty(x)] : nothing
        vs === nothing && continue
        for x in vs, c in l.columns, ls in (isempty(sets) ? [""] : sets)
            push!(cols, (ls, replace(c, "{}" => x)))
        end
        isempty(l.yields) && continue
        # an empty list — like "NONE" or the all-cells root — is the whole segmentation
        for x in (isempty(vs) ? ["NONE"] : vs)
            ls, path = _whole_pop(x) ? (own, "") : _split_pop_ref(x, own)
            push!(pops, (ls, rstrip(path, '/'), l.yields))
        end
    end
    sort!(unique!(cols)), unique!(pops)
end

# What a run READS, for keying a task that names no output: its input names and populations.
# By current key, so runs saved either side of a picker's rename (`formerKeys`) are one step.
function _history_inputs(params::Dict{String,Any}, leaves)::String
    params = _history_current_params(params, leaves)
    parts = String[]
    for k in sort!(collect(keys(params)))
        l = get(leaves, k, nothing)
        (l === nothing || l.writes || !(l.type in ("valueNameSelection", "popSelection"))) && continue
        push!(parts, "$k=$(JSON3.write(_history_value(params[k], l)))")
    end
    join(parts, "&")
end

# A step's sibling keys, one per image's run: two versions of a task are a sweep when ANY image ran
# them on the same inputs, not only the newest image (it may have read other populations)
_history_sibling_keys(fn, runs, leaves) = Set{Tuple{String,String}}((fn, _history_inputs(p, leaves)) for p in runs)

# Does run `b` read the output `out` (namespace `ns`)? Only through a param that READS that namespace:
# a name picker on that field, a model picker (`flow.small` ↔ `flow.small.pt`), or a population picker
# naming the label set (`B/qc/_tracked` reads labels `B`).
function _reads_output(b_params, b_leaves, out::String, ns::String)::Bool
    for (k, s) in _keyed_strings(b_params)
        l = get(b_leaves, k, nothing)
        (l === nothing || l.writes) && continue
        if l.type == "popSelection"
            ns == "labels" && startswith(s, out * "/") && return true
        elseif l.ns == ns
            (s == out || (ns == "models" && s == out * ".pt")) && return true
        end
    end
    false
end

# Does a run with `b_params` read what step `a` made — anything with `output`, `output_ns`, `columns`
# and `pops` fields? Its named output (`_reads_output`), a column `a` wrote into a label set `b` reads
# (a column picker holds the full name; `b`'s label sets are its population pickers'), or a population
# `a` derives: a picker naming `Tcells/qc/OTI/_tracked` (or anything under it, or under a sub-gate of
# `/qc/OTI`) reads the tracking that ran on `/qc/OTI` of `Tcells`. THE edge rule — the chain's and the
# board scope's (`_history_scope`).
function _reads_made(b_params, b_leaves, a)::Bool
    (!isempty(a.output) && _reads_output(b_params, b_leaves, a.output, a.output_ns)) && return true
    (isempty(a.columns) && isempty(a.pops)) && return false
    own = string(get(b_params, "valueName", VERSIONED_DEFAULT_VAL))
    b_sets = isempty(a.columns) ? String[] : _history_pop_sets(b_params, b_leaves)
    for (k, s) in _keyed_strings(b_params)
        l = get(b_leaves, k, nothing)
        (l === nothing || l.writes) && continue
        is_bout_feature(s) && (s = bout_feature_measure(s))     # `bouts:<column>` reads that column
        any(c -> c[2] == s && (isempty(c[1]) || isempty(b_sets) || c[1] in b_sets), a.columns) && return true
        l.type == "popSelection" || continue
        ls, path = _split_pop_ref(s, own)
        segs = split(path, '/'; keepempty = false)
        for (als, apath, marker) in a.pops
            als == ls || continue
            i = findfirst(==(marker), segs)
            i === nothing && continue
            base = "/" * join(segs[1:i-1], "/")
            (isempty(apath) || base == apath || startswith(base, apath * "/")) && return true
        end
    end
    false
end

# Drop an edge another path already implies: segment → gate → tracking needs no segment → tracking.
# The chain runs the same either way; the canvas then shows the order the work happened in.
function _transitive_reduce(edges::Set{Tuple{String,String}})::Set{Tuple{String,String}}
    succ = Dict{String,Vector{String}}()
    for (f, t) in edges
        push!(get!(Vector{String}, succ, f), t)
    end
    function reaches(from, to, skip)
        seen = Set{String}()
        stack = [n for n in get(succ, from, String[]) if n != skip]
        while !isempty(stack)
            n = pop!(stack)
            n == to && return true
            n in seen && continue
            push!(seen, n)
            append!(stack, get(succ, n, String[]))
        end
        false
    end
    Set(e for e in edges if !reaches(e[1], e[2], e[2]))
end

# ── collection ──

function _history_rows(proj::CciaProject, exemplars::Vector{String}; archive::Bool = false)
    # `logged` = the params are a run log's, stamped with every default; a chain record holds only what its node set
    rows = NamedTuple{(:fn, :params, :at, :uid, :legacy, :taskId, :group_keys, :logged, :version),
                      Tuple{String,Dict{String,Any},String,String,Bool,String,Dict{String,Vector{String}},Bool,Union{VersionNumber,Nothing}}}[]
    want = Set(exemplars)
    # chain run records: a run's frozen template + per-image status, from before the run log existed.
    # Pushed BEFORE the run-log rows: a run's record is stamped when it starts, often in the same second
    # as its steps' run-log entries, and on a tie the later row wins (`_history_latest` sorts stably) —
    # the run-log row is the one that carries the task id and the params as run.
    runs = _runs_dir(proj); scales = Dict{String,Float64}()
    for rid in (isdir(runs) ? readdir(runs) : String[])
        run = try load_chain_run(proj, rid) catch; continue end
        at = Dates.format(Dates.unix2datetime(run.created_at), "yyyy-mm-ddTHH:MM:SS")
        for uid in run.image_uids, node in run.template_snapshot.nodes
            uid in want || continue
            node.after_live && continue   # a "Queue after" step waited; the run it waited for is logged itself
            st = get(run.image_states[uid], node.id, nothing)
            (st === nothing || st.status != NODE_DONE) && continue
            st.reused === nothing || continue   # reused a past run: that run's own entry is the row
            # with the overrides the run recorded — what the step ran with, not just the template's values
            params = _apply_overrides(node, something(run.overrides, Dict{String,Any}()))
            task = try _task_from_fun_name(node.fn) catch; nothing end
            task === nothing || (params = _flatten_sections(task, params))   # as the run saw them
            for sp in _fn_specs(node.fn)   # an old default a node left out (`OLD_DEFAULT`), as this image ran it
                params, _ = _fill_old_frames(sp, params; um_scale = _history_um_scale(proj, uid, scales))
            end
            # an entry's setting a run log's rows are filled with (`run_params_as_ran`): left out here, it ran its default
            task === nothing || (params = _apply_group_entry_defaults(task, params; only = p -> haskey(p, "absentDefault")))
            # the order chips, as the run resolved them: a pass switched off there is no setting that ran.
            # A renumbered pass is filled first, by its stored key, as the run filled it: its start goes
            # by that key, and the new number would fill what the node left out from another pass's
            if task !== nothing
                stored = params
                params = _apply_group_order(task, stored)
                haskey(params, GROUP_KEYS_PARAM) && (params = _apply_group_order(task,
                    _apply_group_entry_defaults(task, stored; um_scale = _history_um_scale(proj, uid, scales))))
            end
            note = get(params, GROUP_KEYS_PARAM, Dict{String,Any}())
            params = without_group_copies(node.fn, filter(kv -> first(kv) != GROUP_KEYS_PARAM, params))
            # a chain record holds no task id
            push!(rows, (; fn = node.fn, params, at, uid, legacy = false, taskId = "",
                           group_keys = Dict{String,Vector{String}}(string(k) => string.(v) for (k, v) in note),
                           logged = false, version = run_entry_version(Dict("at" => at))))
        end
    end
    for uid in exemplars
        img = init_object(proj.uid, uid)
        img isa CciaImage || continue
        for e in (archive ? read_run_log_history(img) : read_run_log(img))
            r = run_log_row(e)
            r.status == "done" || continue
            # a deleted set's run is not how the set now under its name was made; runs asked for by id stay
            archive || _rl_get(e, "outputGone", false) !== true || continue
            push!(rows, (; r.fn, params = run_params_as_ran(r.fn, r.params), r.at, uid, r.legacy, r.taskId, r.group_keys,
                           logged = true, version = run_entry_version(e)))
        end
    end
    rows
end

# Steps 2–3: identity (task + output name, else what it reads) → per-image latest done run. Returns
# `(latest, held, skipped)`: `latest` replays; `held` ran fine but must not replay (an import, per-image
# geometry, hand edits) — kept so the parameter table can still report it; `skipped` = `[(row, why)]` in time
# order, every run that is not in `latest` (held ones included), for the dialog's "Left out" list.
function _history_latest(rows, leaves_of)
    latest = Dict{Tuple{String,String},Dict{String,Any}}()
    held   = Dict{Tuple{String,String},Dict{String,Any}}()
    skipped = Tuple{Any,String}[]
    for r in sort(rows; by = r -> r.at)
        lv = leaves_of(r.fn)
        lv === nothing && (push!(skipped, (r, "this task no longer exists")); continue)
        why = startswith(r.fn, "importImages.") ? "imports an image — never replayed" :
              r.legacy ? "ran before params were recorded" :
              any(l -> l.type == "imagePicker", values(lv)) ? "per-image geometry (e.g. a crop box)" :
              _has_one_off(r.fn) || !isempty(task_corrected_key(r.fn)) || r.fn == UPDATE_TRACKS_FUN ? "hand edits to one image's cells or tracks — never replayed" : ""
        isempty(why) || push!(skipped, (r, why))
        r.legacy && continue
        out, _ = _history_output(r.fn, r.params, lv)
        # a task that writes columns, not a named output, is one step per column name: an HMM sweep
        # (movement_2 … movement_6) is five versions, not one where the newest wins
        cols, _ = isempty(out) ? _history_products(r.params, lv) : (Tuple{String,String}[], nothing)
        key = !isempty(out) ? "out:" * out :
              !isempty(cols) ? "cols:" * join(("$ls:$c" for (ls, c) in cols), "&") :
              "in:" * _history_inputs(r.params, lv)
        get!(Dict{String,Any}, isempty(why) ? latest : held, (r.fn, key))[r.uid] = r
    end
    latest, held, skipped
end

"""
    chain_from_history(proj, exemplars; keep = nothing, retrain = false, name = "From history")
        -> Dict

Suggest a chain template from what ran on `exemplars`. `keep` names the final-output step ids to
build towards (default: every final output); `retrain = true` keeps training steps instead of reusing
their models. Returns, all plain JSON:

- `template`    — `{name, nodes: [{id, fn, scope, params}], edges: [{from, to}], startTargets}` —
                  the start dot on the chain's roots
- `finalOutputs`— `[{id, fn, output, detail, multi, at, imageUids, kept, siblingRead, inputs, inputsKey}]`: what the user
                  may tick. `detail` tells one version of a step from another (its output name, else
                  its column name, else the input names and populations it read); `multi` = keeping several versions
                  is a real fork (it writes a label set, or runs per population), else the versions
                  are alternatives — keep one; `siblingRead` = another version of this task feeds a
                  later step, so this one was a try the exemplars moved past; `inputs` = the
                  input names and populations it read (display, `_history_inputs_read`), `inputsKey` = what the newest run read (`_history_inputs`;
                  `siblingRead` checks every image's run) — alternatives are versions on the same inputs
- `conflicts`   — `[{nodeId, param, values: {uid => value}}]`: exemplars disagree; the template holds
                  the latest value until the user picks
- `notReplayed` — `[{fn, imageUid, why}]`; `reusedModels` — `[{fn, model}]`; `gateSteps` — node ids
- `valid`, `error` — whether the template passes `validate_chain_template` (e.g. a reused model that
                  is not in this install's vault fails here, by name)
"""
function chain_from_history(proj::CciaProject, exemplars::Vector{String};
                            keep::Union{Nothing,AbstractVector} = nothing, retrain::Bool = false,
                            name::AbstractString = "From history")::Dict{String,Any}
    leaves = Dict{String,Any}()
    leaves_of(fn) = get!(() -> _history_leaves(fn), leaves, fn)
    scales = Dict{String,Float64}()
    # a run's params as a node holds them: by current key, µm defaults left to the server to scale
    node_params(fn, r) = _history_without_um_defaults(fn, _history_current_params(r.params, leaves_of(fn)),
                                                      _history_um_scale(proj, r.uid, scales))
    latest, _, skipped = _history_latest(_history_rows(proj, exemplars), leaves_of)
    not_replayed = [Dict{String,Any}("fn" => r.fn, "imageUid" => r.uid, "why" => why) for (r, why) in skipped]
    unique!(d -> (d["fn"], d["imageUid"], d["why"]), not_replayed)

    # merge across exemplars → steps; conflicts where their latest params differ
    steps     = HistoryStep[]
    conflicts = Dict{String,Any}[]
    reads     = Dict{String,Vector{Any}}()     # step id → every exemplar's params, for the wiring
    for ((fn, _), by_img) in sort!(collect(latest); by = kv -> maximum(r.at for r in values(kv[2])))
        last = argmax(r -> r.at, collect(values(by_img)))
        out, ns = _history_output(fn, last.params, leaves_of(fn))
        id = "$(fn).$(length(steps) + 1)"
        # by current key: a run saved before a param's rename (`formerKeys`) is the same param — the
        # template node too, so a conflict's `param` names a key the node holds
        lv = leaves_of(fn)
        cols, pops = _history_products(last.params, lv)
        push!(steps, HistoryStep(id, fn, deepcopy(node_params(fn, last)), last.at,
                                 sort!(collect(keys(by_img))), out, ns, cols, pops))
        reads[id] = Any[_history_current_params(r.params, lv) for r in values(by_img)]
        length(by_img) > 1 || continue
        cur = Dict(u => node_params(fn, r) for (u, r) in by_img)
        for k in sort!(unique(vcat((collect(keys(p)) for p in values(cur))...)))
            vals = Dict(u => get(p, k, nothing) for (u, p) in cur)
            lk = get(something(lv, Dict{String,_HistoryLeaf}()), k, nothing)
            length(unique(JSON3.write(_history_value(v, lk)) for v in values(vals))) > 1 &&
                push!(conflicts, Dict{String,Any}("nodeId" => id, "param" => k, "values" => vals))
        end
    end

    # wiring: B reads what A made (A ran first; "default" is the raw image, never a step's output) —
    # on ANY exemplar: one image segmented on driftCorrected waits for drift correction even when the
    # newest run read raw (the conflict lets the user pick; the edge keeps the pick runnable)
    edges = Set{Tuple{String,String}}()
    for a in steps, b in steps
        (a === b || a.at > b.at || a.output == VERSIONED_DEFAULT_VAL) && continue
        any(p -> _reads_made(p, leaves_of(b.fn), a), reads[b.id]) && push!(edges, (a.id, b.id))
    end

    # final outputs = steps nothing else reads; keep those asked for and everything upstream. A final
    # whose task ran on the SAME inputs in a version something did read (`siblingRead`) is a sweep the
    # exemplars moved past: cluster read HMM movement_3, so movement_2/4/5/6 on those tracks are left
    # out by default — an HMM on other populations is not a sibling
    finals = [s for s in steps if !any(e -> e[1] == s.id, edges)]
    sibling(s) = _history_sibling_keys(s.fn, reads[s.id], leaves_of(s.fn))
    read_sweeps = union(Set{Tuple{String,String}}(), (sibling(s) for s in steps if any(e -> e[1] == s.id, edges))...)
    kept_finals = Set(isnothing(keep) ? [s.id for s in finals] : String.(keep))
    keep_ids = Set{String}()
    stack = [s.id for s in finals if s.id in kept_finals]
    while !isempty(stack)
        id = pop!(stack)
        id in keep_ids && continue
        push!(keep_ids, id)
        append!(stack, [e[1] for e in edges if e[2] == id])
    end

    # training: reuse the model the exemplars already trained (B9)
    reused = Dict{String,Any}[]
    if !retrain
        for s in steps
            (s.id in keep_ids && s.output_ns == "models") || continue
            delete!(keep_ids, s.id)
            push!(reused, Dict{String,Any}("fn" => s.fn, "model" => s.output))
        end
    end
    kept  = [s for s in steps if s.id in keep_ids]
    edges = Set(e for e in edges if e[1] in keep_ids && e[2] in keep_ids)

    # gates: populations read but produced by no step → one manual gate step per label set
    gate_ids = String[]
    gate_steps = HistoryStep[]
    # every exemplar's pops, as for the wiring: the gate step requires what any image read
    refs = Dict(s.id => unique!(vcat((gated_pop_refs(p, leaves_of(s.fn)) for p in reads[s.id])...)) for s in kept)
    by_set = Dict{String,Set{String}}()
    for s in kept, (ls, path) in refs[s.id]
        push!(get!(Set{String}, by_set, ls), path)
    end
    for (ls, paths) in sort!(collect(by_set); by = first)
        gid = "gate.$(ls)"
        push!(gate_ids, gid)
        push!(gate_steps, HistoryStep(gid, _HISTORY_GATE_FN, Dict{String,Any}(
                "valueName" => ls, "popType" => "flow", "copyFrom" => first(exemplars),
                "requiredPops" => join(sort!(collect(paths)), ", ")), "", String[], "", ""))
        for s in kept
            s.output == ls && s.output_ns == "labels" && push!(edges, (s.id, gid))
            any(r -> r[1] == ls, refs[s.id]) && push!(edges, (gid, s.id))
        end
    end
    append!(kept, gate_steps)
    edges = _transitive_reduce(edges)

    # the canonical node constructor (spec-inherited scope, default barrier policy + pool) and the
    # canonical serialiser, so the suggestion is exactly what the whiteboard would save
    template = ChainTemplate(String(name), [chain_node(s.fn; id = s.id, params = s.params) for s in kept],
                             [ChainEdge(f, t) for (f, t) in sort!(collect(edges))], String[])
    # the start dot on the roots, as the create/save routes repair it: the canvas draws the dot from this
    # list, and a suggestion may be shown before (or without) a save
    template = ChainTemplate(template.name, template.nodes, template.edges, chain_root_ids(template))
    tpl = JSON3.read(_template_json(template), Dict{String,Any})
    valid, err = try
        validate_chain_template(template); (true, "")
    catch e
        (false, e isa ChainTemplateError ? e.msg : sprint(showerror, e))
    end
    Dict{String,Any}(
        "template"     => tpl,
        "finalOutputs" => [Dict{String,Any}("id" => s.id, "fn" => s.fn, "output" => s.output,
                                            "detail" => _history_detail(s, leaves_of(s.fn)),
                                            "multi" => _history_forks(s, leaves_of(s.fn)), "at" => s.at,
                                            "imageUids" => s.image_uids, "kept" => s.id in kept_finals,
                                            "siblingRead" => !isdisjoint(sibling(s), read_sweeps),
                                            "inputs" => _history_inputs_read(s.params, leaves_of(s.fn)),
                                            "inputsKey" => _history_inputs(s.params, leaves_of(s.fn)))
                           for s in finals],
        "conflicts"    => [c for c in conflicts if c["nodeId"] in keep_ids],
        "notReplayed"  => not_replayed,
        "reusedModels" => reused,
        "gateSteps"    => gate_ids,
        "valid"        => valid,
        "error"        => err)
end

# A run's params with label set `from` renamed to `to`: a population picker's `from/…` prefix, and a
# label-set or branch-set name (`LABEL_REGISTRIES`) that is exactly `from`. Walks the keys as `_keyed_strings`
# does, so a nested group is matched by its own keys. A key the task's spec doesn't declare is left alone.
function rename_label_set_in_params(v, lv, from::String, to::String, key::String = "")
    if v isa AbstractString
        l = get(lv, key, nothing)
        l === nothing && return v
        l.type == "popSelection" && startswith(v, from * "/") && return to * v[ncodeunits(from)+1:end]
        (haskey(LABEL_REGISTRIES, l.ns) && v == from) && return to
        return v
    elseif v isa AbstractDict
        return Dict{String,Any}(string(k) => rename_label_set_in_params(x, lv, from, to, string(k)) for (k, x) in v)
    elseif v isa AbstractVector
        return Any[rename_label_set_in_params(x, lv, from, to, key) for x in v]
    end
    v
end

# What tells this version of a step from its siblings: the name it writes, else what it read — the
# input names and populations `_history_inputs` keys it by (tracking `Tcells, /qc/frags` vs
# `Bcells, /qc/frags`), else "" (one version only).
function _history_detail(s::HistoryStep, lv)::String
    isempty(s.output) || return s.output
    for (k, l) in lv     # an HMM version is told apart by its `colName`, not its long column names
        isempty(l.columns) || return string(get(s.params, k, ""))
    end
    _history_inputs_read(s.params, lv)
end

# What a run read, for the dialog's step label: the same pickers `_history_inputs` keys alternatives
# by (input names AND populations), so two groups that key apart also read apart. Every non-empty name
# is said, even one a population ref repeats: dropping it would let two keys share a label.
function _history_inputs_read(params::AbstractDict, lv)::String
    params = _history_current_params(params, lv)
    names, pops = String[], String[]
    for k in sort!(collect(keys(params)))
        l = get(lv, k, nothing)
        (l === nothing || l.writes) && continue
        dest = l.type == "popSelection" ? pops : l.type == "valueNameSelection" ? names : continue
        # as keyed (`_history_value`): a multi picker saved as "NONE" reads as the `[]` it means
        append!(dest, [x for (_, x) in _keyed_strings(Dict(k => _history_value(params[k], l)))])
    end
    filter!(!isempty, names)
    join(vcat(names, pops), ", ")
end

# Can several versions of this step sensibly run side by side? Yes when each writes its own label set
# (two segmentations), or runs per population (tracking frags and cells). Otherwise the versions are
# alternatives — two region clusterings, two stats runs — and the user keeps one.
_history_forks(s::HistoryStep, lv)::Bool =
    haskey(LABEL_REGISTRIES, s.output_ns) ||
    (isempty(s.output) && isempty(s.columns) && any(l -> l.type == "popSelection" && !l.writes, values(lv)) &&
     !isempty(_history_detail(s, lv)))
