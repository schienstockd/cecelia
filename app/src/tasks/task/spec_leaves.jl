# ── Task-spec leaf readers ───────────────────────────────────────────────────────────────────────
#
# What a task's declared params say about the names a run of it reads and writes: the leaves
# (`_history_leaves` — type, namespace, writes?, renamed keys …), the name a run writes
# (`_history_output`), every keyed string in its saved params (`_keyed_strings`), and the gated
# populations its pickers read (`gated_pop_refs`). Spec reading only — no run log, no image writes —
# so the chain pre-flight, chain-from-history, the Methods table, the claim checks and the run log's
# provenance (run_provenance.jl) all read through the one copy here.

# What a param says about the names it holds. `ns` is the namespace a value lives in — the output
# namespace for a name the task WRITES (`namespace`; its `outputRegistry` where it has one, so a branch network
# is "branch_labels", kept beside the label set of its name), the field it READS from (`field`: labels,
# spatialGraphs, …; image versions are ""), or "models" for a model picker (`optionsFrom` a vault).
# `former` = the param's `formerKeys` (a renamed param), which a run saved before the rename still uses.
# `columns` = the param's `producesColumns` templates (`{}` = its value), `yields` its `producesPop`
# marker: what a task writes that no namespace names, so a reader can still be wired to it.
const _HistoryLeaf = @NamedTuple{type::String, ns::String, writes::Bool, accepts::Vector{String},
                                 former::Vector{String}, columns::Vector{String}, yields::String,
                                 multiple::Bool}

# A picker's `field` → the namespace its names live in: a label set is named the same whether a picker
# lists its labels or its measurements, and a `…Suffixes` field lists one output namespace's runs (the
# inverse of the frontend's `consumerField`, utils/taskOutput.ts). Any other field is its own namespace.
const _FIELD_NS = Dict("labelPropsNames" => "labels", "statsSuffixes" => "stats", "roiSuffixes" => "rois",
                       "patternSuffixes" => "patterns", "proximitySuffixes" => "proximity",
                       "regionEdgeSuffixes" => "regionEdges", "clusterSuffixes" => "clusters",
                       "regionSuffixes" => "regions")
_field_ns(field) = (f = string(something(field, ""));
                    f in ("", "filepath", "filepaths") ? "" : get(_FIELD_NS, f, f))

function _spec_leaf_params!(out::Dict{String,_HistoryLeaf}, spec; step::Bool = false)
    walk(ps) = for p in ps
        p isa AbstractDict || continue
        t = string(get(p, "type", ""))
        t in ("section", "group") && (walk(get(p, "params", [])); continue)
        k = string(get(p, "key", ""))
        isempty(k) && continue
        # a param the composite sets itself (`_composite_sets`)
        step && get(p, "hideInComposite", false) == true && continue
        ns_w = string(something(get(p, "outputRegistry", nothing), get(p, "namespace", nothing), ""))
        from = string(something(get(p, "optionsFrom", nothing), ""))
        ns   = !isempty(ns_w) ? ns_w : endswith(lowercase(from), "models") ? "models" : _field_ns(get(p, "field", nothing))
        # a composite's steps share keys: measureLabels READS `outputValueName`, the label set its segment
        # step WROTE under that key; track_measures re-reads `valueName`, which the tracking step already
        # took as its input. The first step to declare a key says what it is, unless a later one writes it.
        # Columns add up: HMM's states step and its transitions step both write under `colName`.
        cols = String[string(c) for c in something(get(p, "producesColumns", nothing), [])]
        if haskey(out, k) && isempty(ns_w)
            isempty(cols) || (out[k] = merge(out[k], (; columns = unique!(vcat(out[k].columns, cols)))))
            continue
        end
        out[k] = (; type = t, ns, writes = !isempty(ns_w),
                    accepts = String[string(a) for a in something(get(p, "accepts", nothing), [])],
                    former = String[string(f) for f in something(get(p, "formerKeys", nothing), [])],
                    columns = cols, yields = string(something(get(p, "producesPop", nothing), "")),
                    multiple = get(p, "multiple", false) == true)
    end
    isnothing(spec) || walk(get(spec, "params", []))
    out
end

# Leaves of a task, a composite's steps included (its own spec declares none).
function _history_leaves(fn::String)::Union{Dict{String,_HistoryLeaf},Nothing}
    task = try _task_from_fun_name(fn) catch; nothing end
    task === nothing && return nothing
    out = Dict{String,_HistoryLeaf}()
    task isa CompositeTask && foreach(((i, sub),) -> _spec_leaf_params!(out, _task_spec(sub); step = i > 1),
                                      enumerate(_composite_steps(task)))
    _spec_leaf_params!(out, _task_spec(task))
end

# Is `k` a param composite `fn` sets itself for a later step (`hideInComposite`), so whatever a run's
# params hold under it was never used? An earlier step that shows the same key keeps it.
function _composite_sets(fn::AbstractString, k::AbstractString)::Bool
    task = try _task_from_fun_name(String(fn)) catch; nothing end
    task isa CompositeTask || return false
    hides(sub) = any(p -> p isa AbstractDict && get(p, "key", "") == k && get(p, "hideInComposite", false) == true,
                     get(something(_task_spec(sub), Dict{String,Any}()), "params", []))
    any(hides, Iterators.drop(_composite_steps(task), 1)) && !haskey(_history_leaves(String(fn)), k)
end

# Top-level params of task `fn` (a composite's steps too, by `_step_default_counts`, as
# `_history_param_defaults` reads `default`) that declare
# `absentDefault`, by key: what a run logged WITHOUT that key ran with — the behaviour before the param
# existed, which its `default` (what a new run gets) may not be. A repeatable group's children:
# `_fill_absent_entries!`. docs/MODULES.md → *Fields any param may carry*.
_absent_param_defaults(fn::AbstractString)::Dict{String,Any} = _spec_field_by_key(_fn_specs(fn), "absentDefault")

# The same for a repeatable group's children: each entry `params` holds gets the `absentDefault` it lacks.
function _fill_absent_entries!(params::Dict{String,Any}, fn::AbstractString)
    for sp in _fn_specs(fn), g in something(get(something(sp, Dict{String,Any}()), "params", nothing), Any[])
        (g isa AbstractDict && get(g, "repeatable", false) == true) || continue
        absent = _spec_field_by_key((g,), "absentDefault")      # a group's sections too: an entry holds their values flat
        k = string(get(g, "key", "")); held = get(params, k, nothing)
        (isempty(absent) || !(held isa AbstractDict)) && continue
        params[k] = Dict{String,Any}(string(i) => e isa AbstractDict ?
            merge(deepcopy(absent), Dict{String,Any}(string(c) => v for (c, v) in e)) : e for (i, e) in held)
    end
    params
end

# Does `fn` take a `oneOff` param — a correction's edit list, which names one image's labels or tracks by
# id and so means nothing on another image or a second time? docs/MODULES.md → *Fields any param may carry*.
_has_one_off(fn::AbstractString)::Bool = any(==(true), values(_spec_field_by_key(_fn_specs(fn), "oneOff")))

# A task's specs in the order `_history_param_defaults` reads them: a composite's steps, then its own.
function _fn_specs(fn::AbstractString)::Vector{Any}
    task = try _task_from_fun_name(String(fn)) catch; nothing end
    task === nothing && return Any[]
    _task_specs(task)
end

# `field` (`"absentDefault"`, `"default"`) of every top-level param that declares it, by key, across
# `specs` by THE composite rule (`_step_default_counts`: a later step's value for a key an earlier step
# sets never counts) — the rule `_history_param_defaults` and `with_step_defaults` apply to `default`.
function _spec_field_by_key(specs, field::AbstractString)::Dict{String,Any}
    out = Dict{String,Any}()
    walk!(d, ps) = for p in something(ps, Any[])
        p isa AbstractDict || continue
        t = string(get(p, "type", ""))
        _is_repeatable_group(p) && continue
        t in ("section", "group") && (walk!(d, get(p, "params", nothing)); continue)
        k = string(get(p, "key", ""))
        (isempty(k) || !haskey(p, field) || haskey(d, k)) || (d[k] = p[field])
    end
    for (i, sp) in enumerate(specs)
        sp isa AbstractDict || continue
        d = Dict{String,Any}(); walk!(d, get(sp, "params", nothing))
        for (k, v) in d
            (_step_default_counts(i, k) && !haskey(out, k)) && (out[k] = v)
        end
    end
    out
end

# A `group` whose value is a dict of entries, each holding its own sub-params (cellpose `models`).
_is_repeatable_group(p::AbstractDict)::Bool =
    string(get(p, "type", "")) == "group" && get(p, "repeatable", false) == true

# Top-level keys of recorded `params` that only copy a repeatable group's sub-param defaults: runs used to
# be logged with them, and nothing read them. Only beside the group itself: without it the key is a setting
# from before the group existed.
function _group_default_copies(specs, params::AbstractDict)::Vector{String}
    any(v -> v isa AbstractDict, values(params)) || return String[]
    top, inside = Set{String}(), Set{String}()
    strs(p, f) = string.(vcat(something(get(p, f, nothing), String[])))
    function walk(ps, in_group::Bool)
        for p in something(ps, Any[])
            p isa AbstractDict || continue
            k = string(get(p, "key", ""))
            if string(get(p, "type", "")) in ("section", "group")
                rep = _is_repeatable_group(p)
                (rep && !haskey(params, k)) || walk(get(p, "params", nothing), in_group || rep)
            elseif in_group
                push!(inside, k)
            else
                push!(top, k); union!(top, strs(p, "formerKeys"), strs(p, "framesKey"))
            end
        end
    end
    foreach(sp -> sp isa AbstractDict && walk(get(sp, "params", nothing), false), specs)
    [k for k in keys(params) if k in inside && !(k in top)]
end

"""`params` without those copies. For a record not read through `run_params_as_ran`."""
function without_group_copies(fn::AbstractString, params::AbstractDict)
    ks = _group_default_copies(_fn_specs(fn), params)
    isempty(ks) ? params : filter(kv -> !(string(first(kv)) in ks), params)
end

"""
    run_params_as_ran(fn, params; logged = true) -> Dict

A run-log entry's params (`run_log_row(e).params`) with each `absentDefault` the run did not log
filled in, and without the copies of a group's defaults older runs were logged with
(`_group_default_copies`) — what the run ran with, as opposed to what a new run would get. Run-log params are
stamped with every spec default at run time, so a key missing from them means the run predates the
param. Params that are empty (a run logged before params were recorded) are returned as they are:
unknown. For any record stamped with spec defaults: run-log params, a chain run's `node_params`
(`_record_node_params`: `logged = false`, a composite's leaves its steps' own defaults out). A banked `funParamsByName` blob goes through `_banked_as_ran`
(run_params_lookup.jl), which asks the run log first because a partial caller may have banked it. Not
for a chain template's own node params or a "Queue after" node's recorded params, which omit defaults.
"""
function run_params_as_ran(fn::AbstractString, params::AbstractDict; logged::Bool = true)::Dict{String,Any}
    out = Dict{String,Any}(string(k) => v for (k, v) in params)
    isempty(out) && return out
    foreach(k -> delete!(out, k), _group_default_copies(_fn_specs(fn), out))
    for (k, v) in _absent_param_defaults(fn)
        haskey(out, k) || (out[k] = deepcopy(v))
    end
    _fill_absent_entries!(out, fn)
    # …and a run log (`logged`, stamped with every step's defaults) that names a time setting neither in
    # frames nor in minutes is from before it was in minutes: it ran the old default
    logged && merge!(out, _absent_frames(fn, out))
    out
end

# Old key => old default of each time setting `params` holds under neither spelling (`framesKey`).
_absent_frames(fn::AbstractString, params::AbstractDict)::Dict{String,Any} = Dict{String,Any}(
    string(p["framesKey"]) => p["framesDefault"] for sp in _fn_specs(fn) for p in _frames_params(sp)
    if haskey(p, "framesDefault") && !_holds_time(params, p))

"""
    fun_params_to_bank(fn, params) -> Dict

`params` as banked for the module form (`_remember_fun_params` → `funParamsByName`), with each
`absentDefault` param the caller left out set to its spec `default` — what the run gets
(`resolve_run_params`). The form sends every param, but an agent's `task:run` may send only some; without
this its record would lack the key and read back as the `absentDefault` (the behaviour before the param
existed), not what the run did. With it, a banked record lacking such a key predates this stamping.
"""
fun_params_to_bank(fn::AbstractString, params::AbstractDict)::Dict{String,Any} =
    _params_to_bank(_fn_specs(fn), params)

# The default each param with an `absentDefault` gets is whichever step's `default` the run takes
# (`_spec_field_by_key` on `default`) — not necessarily the one beside the `absentDefault`.
function _params_to_bank(specs, params::AbstractDict)::Dict{String,Any}
    out = Dict{String,Any}(string(k) => v for (k, v) in params)
    absent = _spec_field_by_key(specs, "absentDefault")
    isempty(absent) && return out
    defaults = _spec_field_by_key(specs, "default")
    for k in keys(absent)
        (haskey(out, k) || !haskey(defaults, k)) || (out[k] = deepcopy(defaults[k]))
    end
    out
end

# A population picker value that means the whole segmentation, not a gated population.
_whole_pop(v::AbstractString) = is_root(v) || v == "NONE"

# (name, namespace) a run writes: a named output param, else the spec's fixed `outputValueName`
# (an image version).
function _history_output(fn::String, params::Dict{String,Any}, leaves)::Tuple{String,String}
    name = task_output_name(fn, params)
    isempty(name) && return (task_fixed_output(fn), "")
    for (k, l) in leaves
        l.writes || continue
        # `task_output_name` resolves a renamed param through its former keys — match the same way
        kk = something(_stored_key(k, l.former, params), k)
        string(get(params, kk, "")) == name && return (name, l.ns)
    end
    (name, "")
end

# Every (param key, string) pair inside a run's params, nested groups included (cellpose `models.1.model`).
function _keyed_strings(params::AbstractDict, key::String = "")::Vector{Tuple{String,String}}
    out = Tuple{String,String}[]
    for (k, v) in params
        kk = string(k)
        if v isa AbstractString
            push!(out, (kk, String(v)))
        elseif v isa AbstractDict
            append!(out, _keyed_strings(v, kk))
        elseif v isa AbstractVector
            for x in v
                x isa AbstractString && push!(out, (kk, String(x)))
                x isa AbstractDict && append!(out, _keyed_strings(x, kk))
            end
        end
    end
    out
end

# A population's share picked as a measure (`popfrac:<path>`): it names no label set, and is read on each
# one the run's population pickers name.
_is_share_pick(l::_HistoryLeaf, v::AbstractString) = l.type == "labelPropsColsSelection" && is_pop_fraction(v)
_picked_label_sets(params::AbstractDict, lv, own::AbstractString)::Vector{String} =
    unique!(String[first(_split_pop_ref(v, own)) for (k, v) in _keyed_strings(params)
                   if v != "NONE" && haskey(lv, k) && lv[k].type == "popSelection"])

# (label set, population path) pairs a step reads through its population pickers — only pickers that
# take gated cell populations (`accepts` has "live", or none declared). A bare path (`/qc/frags`) is on
# the step's own `valueName`; `B/qc/_tracked` names its label set. System segments (`_tracked`, …) are
# cut: what must exist is the gated population above them. A segment naming a run (`clusters.immune`)
# is a population a task produces, not a gate, so that reference is skipped. `all_pickers = true` takes
# every population picker, track pickers included (`run_gates`: a track analysis on `B/qc/_tracked`
# reads the flow gate `/qc` too), and the populations whose shares a run uses (`popfrac:/qc/fast` in a
# measure picker) on each label set it reads; the caller then resolves which sidecar each path lives in.
function gated_pop_refs(params::AbstractDict, lv; all_pickers::Bool = false)::Vector{Tuple{String,String}}
    refs = Tuple{String,String}[]
    own = string(get(params, "valueName", VERSIONED_DEFAULT_VAL))
    picked = Tuple{String,String}[]
    for (k, str) in _keyed_strings(params)
        l = get(lv, k, nothing)
        l === nothing && continue
        if all_pickers && _is_share_pick(l, str)
            append!(picked, [(ls, pop_fraction_path(str)) for ls in _picked_label_sets(params, lv, own)])
        elseif l.type == "popSelection" && (all_pickers || isempty(l.accepts) || "live" in l.accepts) && !_whole_pop(str)
            push!(picked, _split_pop_ref(str, own))
        end
    end
    for (ls, path) in picked
        segs = String[]
        produced = false
        for seg in split(path, '/'; keepempty = false)
            startswith(seg, "_") && break
            occursin('.', seg) && (produced = true; break)
            push!(segs, String(seg))
        end
        (produced || isempty(segs)) || push!(refs, (ls, "/" * join(segs, "/")))
    end
    unique!(refs)
end

# The image field a name in namespace `ns` lives in ("" = image versions). `nothing` = not checkable here.
function _preflight_fields(ns::String)
    ns == ""       ? (:filepath,) :
    ns == "labels" ? (:labels, :label_props) :
    ns == "branch_labels" ? (:branch_labels,) : nothing
end

_preflight_has(img, name, ns) =
    (fs = _preflight_fields(ns); fs === nothing || any(f -> img_has_value_name(img, name; field = f), fs))

# A kept analysis (tasks/kept_analysis.jl) names its output in namespace "analysis": a run name, whose
# output is a folder in the PROJECT, not a field of any image — `<project>/analyses/<task>/<run>/`, where
# `<task>` is the fun_name after its category. An export carries it.
const KEPT_ANALYSIS_NS = "analysis"
const KEPT_ANALYSIS_DIR = "analyses"
kept_analysis_dir(proj_dir::AbstractString, fun_name::AbstractString, run::AbstractString)::String =
    joinpath(proj_dir, KEPT_ANALYSIS_DIR, last(split(String(fun_name), '.'; limit = 2)), String(run))

"""
    is_bookkeeping_param(key) -> Bool

A task param that says how a run writes, not how it processes: `overwrite` (replace a label set of the
same name) — the cells come out the same either way. `key` is the param name or a dotted path to it.
The Methods table and the claim checks leave it out; a chain still replays it.
"""
const BOOKKEEPING_PARAMS = ("overwrite",)
is_bookkeeping_param(key::AbstractString) = last(split(key, '.')) in BOOKKEEPING_PARAMS

"""
    output_registry(task) -> String

Which `LABEL_REGISTRIES` field a writer's output name lives in, read off its spec: the
`outputRegistry` of its output-name `valueNameInput` (`"branch_labels"` on segment.branching),
`"labels"` when none is declared. The form's taken-name hint reads the SAME declaration
(`labelsTakenAdvisory`), so the two cannot disagree about which registry a name is checked in.
"""
function output_registry(task::CciaTask)::String
    spec = _task_spec(task)
    for p in (isnothing(spec) ? [] : get(spec, "params", []))
        p isa AbstractDict && get(p, "type", "") == "valueNameInput" || continue
        reg = get(p, "outputRegistry", nothing)
        isnothing(reg) || return string(reg)
    end
    "labels"
end
