# ── Filesystem helpers ────────────────────────────────────────────────────────

# Chains live under `<proj>/settings/chains/` — the same location the API layer reads/writes
# (`_chains_dir_for_project` in api/src/routes.jl). These MUST agree: the whiteboard saves a
# template through the API, then `run_chain` loads it through here. They diverged once (API moved
# chains into settings/, this stayed at `<proj>/chains/`) and every chain run failed with
# "template not found" — keep them in sync. Mirrors the API's legacy-location migration so a
# REPL-first project (or one predating settings/) is picked up too.
function _chains_dir(proj::CciaProject)::String
    newdir = joinpath(proj.root, "settings", "chains")
    olddir = joinpath(proj.root, "chains")   # legacy location (pre-settings/)
    if isdir(olddir) && !isdir(newdir)
        try
            mkpath(joinpath(proj.root, "settings"))
            mv(olddir, newdir)
        catch e
            @warn "Could not migrate chains into settings/" project=proj.uid exception=e
        end
    end
    newdir
end
_template_path(proj::CciaProject, name::String) = joinpath(_chains_dir(proj), "$name.json")
_runs_dir(proj::CciaProject)::String           = joinpath(_chains_dir(proj), "runs")
_cache_dir(proj::CciaProject)::String          = joinpath(_chains_dir(proj), ".cache")

# ── Template I/O ──────────────────────────────────────────────────────────────

# One node as stored — the template file and the content-cache JSON (`_template_json`, whose hash names
# the template) both write it through here. `after_live` only when set, so a template without a "Queue
# after" step writes, and hashes, exactly as before the field existed.
function _node_doc(n::ChainNode)
    base = (; id=n.id, fn=n.fn, scope=string(n.scope), params=n.params,
              barrier_policy=string(n.barrier_policy), resource_pool=n.resource_pool)
    n.after_live ? merge(base, (; after_live = true)) : base
end

function _node_from_dict(d)::ChainNode
    fn = string(get(d, "fn", get(d, :fn, "")))
    sc = string(get(d, "scope", get(d, :scope, "")))
    ChainNode(
        string(get(d, "id", get(d, :id, ""))),
        fn,
        isempty(sc) ? _task_default_scope(fn) : parse_chain_scope(sc),
        Dict{String,Any}(string(k) => v
                         for (k, v) in get(d, "params", get(d, :params, Dict()))),
        parse_chain_barrier_policy(string(get(d, "barrier_policy", get(d, :barrier_policy, "all")))),
        string(get(d, "resource_pool", get(d, :resource_pool, ""))),   # renamed in ChainNode
        get(d, "after_live", get(d, :after_live, false)) === true,
    )
end

"""
    rename_template_pools!(doc) -> Bool

Rename every node's renamed `resource_pool` (`_renamed_pool`) in a raw chain-template document, in
place. For readers that hand the stored JSON on as-is rather than through `ChainNode` (the template
GET keeps whiteboard fields verbatim). Returns whether anything changed, so an unchanged template can
still be served byte for byte.
"""
function rename_template_pools!(doc::AbstractDict)::Bool
    changed = false
    nodes = get(doc, "nodes", nothing)
    nodes isa AbstractVector || return false
    for n in nodes
        n isa AbstractDict || continue
        p = get(n, "resource_pool", nothing)
        p isa AbstractString || continue
        new = _renamed_pool(String(p))
        new == p && continue
        n["resource_pool"] = new
        changed = true
    end
    changed
end

function _edge_from_dict(d)::ChainEdge
    ChainEdge(
        string(get(d, "from", get(d, :from, ""))),
        string(get(d, "to", get(d, :to, ""))),
    )
end

# ── µm defaults: the `umScaled` stamp ─────────────────────────────────────────
#
# Since µm defaults scale with the image (`um_scale.jl`), a µm param a node leaves out runs at the
# image's scale. A chain saved before that stored some µm values at their ×1 default and left others
# out — so it carries no stamp, and its omitted µm values are filled at ×1 when it is read
# (`legacy_um_params`): it runs exactly as it did. Every template this package writes is stamped
# (`save_chain_template!`, `_template_json` — the run cache, so a resume reads the same answer); the
# whiteboard's save keeps whatever the file had (`api_chains_save`). Decided by the stamp, never a date.
const CHAIN_UM_STAMP = "umScaled"

_stamped(raw, stamp::AbstractString)::Bool = get(raw, Symbol(stamp), get(raw, stamp, false)) === true

# Time settings went from frames to minutes (`framesKey`, docs/MODULES.md → *Time params*). A chain
# without this stamp is from before: a frame setting a node left out ran at its old default, which
# reading it writes down (`complete_old_frames!`). Stamped by every writer, the whiteboard's save too:
# what it saves is what the GET completed.
const CHAIN_MIN_STAMP = "timeInMinutes"

function _complete_node_frames!(params::AbstractDict, fn::AbstractString; unstamped::Bool)::Bool
    task = try _task_from_fun_name(String(fn)) catch; nothing end
    task !== nothing && complete_old_frames!(params, task; unstamped)
end

"""
    complete_template_frames!(doc; added = ()) -> Bool

`complete_old_frames!` on every node of a raw chain document (with or without the stamp), for the
readers that hand the stored JSON on as it is (the template GET, the whiteboard's save). In place;
whether anything changed. `added`: ids of nodes newer than the stored file, so not from before the stamp.
"""
function complete_template_frames!(doc::AbstractDict; added = ())::Bool
    unstamped = !_stamped(doc, CHAIN_MIN_STAMP)
    changed = false
    for n in something(get(doc, "nodes", nothing), Any[])
        (n isa AbstractDict && get(n, "after_live", false) !== true) || continue
        ps = get!(() -> Dict{String,Any}(), n, "params")
        ps isa AbstractDict && (changed |= _complete_node_frames!(ps, string(get(n, "fn", ""));
                                                                  unstamped = unstamped && !(string(get(n, "id", "")) in added)))
    end
    changed
end

# A node of an unstamped template, its omitted µm values filled at ×1. A wait step runs nothing, and
# a function that no longer resolves is left for validation to name.
function _legacy_um_node(n::ChainNode)::ChainNode
    n.after_live && return n
    task = try _task_from_fun_name(n.fn) catch; nothing end
    task === nothing && return n
    ChainNode(n.id, n.fn, n.scope, legacy_um_params(task, n.params), n.barrier_policy, n.resource_pool,
              n.after_live)
end

"""
    chain_template_from_raw(raw; name="", um_scaled=nothing, in_minutes=nothing)

Build a `ChainTemplate` from a parsed template document (a `JSON3.Object` or any `AbstractDict`),
defaulting its name to `name` when the document has none. Extra fields the whiteboard adds (e.g.
`positions`) are ignored.

A document without the `umScaled` stamp is a chain saved before µm defaults scaled: its nodes come back
with their omitted µm values at ×1 (`_legacy_um_node`), and one without `timeInMinutes` with its omitted
frame settings at their old defaults. `um_scaled` / `in_minutes` override the document — a
template authored now (the create route, an inline run) is never legacy.

This is the ONE parse — `load_chain_template` reads a file through it, and the API's create route
runs an author's posted document through it before validating, so what gets validated is exactly what
`run_chain` will later load.
"""
function chain_template_from_raw(raw; name::AbstractString = "",
                                 um_scaled::Union{Bool,Nothing} = nothing,
                                 in_minutes::Union{Bool,Nothing} = um_scaled === true ? true : nothing)::ChainTemplate
    nodes = [_node_from_dict(n) for n in get(raw, :nodes, get(raw, "nodes", []))]
    unstamped = !something(in_minutes, _stamped(raw, CHAIN_MIN_STAMP))
    foreach(n -> n.after_live || _complete_node_frames!(n.params, n.fn; unstamped), nodes)
    something(um_scaled, _stamped(raw, CHAIN_UM_STAMP)) || (nodes = [_legacy_um_node(n) for n in nodes])
    ChainTemplate(
        string(get(raw, :name, get(raw, "name", name))),
        nodes,
        [_edge_from_dict(e) for e in get(raw, :edges, get(raw, "edges", []))],
        String[string(s) for s in get(raw, :startTargets,
                       get(raw, "startTargets", get(raw, :start_targets,
                       get(raw, "start_targets", []))))],
    )
end

"""
Load a chain template from `<project>/settings/chains/<name>.json`.
"""
function load_chain_template(proj::CciaProject, name::String)::ChainTemplate
    path = _template_path(proj, name)
    isfile(path) || error("Chain template not found: $path")
    chain_template_from_raw(JSON3.read(read(path, String)); name = name)
end

"""
Write a chain template to `<project>/settings/chains/<name>.json`.
Creates the chains/ directory if needed.
"""
function save_chain_template!(proj::CciaProject, t::ChainTemplate;
                              created_by::Union{Nothing,AbstractDict} = nothing,
                              updated_by::Union{Nothing,AbstractDict} = nothing)::ChainTemplate
    mkpath(_chains_dir(proj))
    doc = (;
        name  = t.name,
        nodes = [_node_doc(n) for n in t.nodes],
        edges = [(; from=e.from, to=e.to) for e in t.edges],
        startTargets = t.start_targets,
        umScaled = true,   # CHAIN_UM_STAMP: a parsed template's omitted µm values scale with the image
        timeInMinutes = true,   # CHAIN_MIN_STAMP: its old frame settings are all written down
    )
    # `author_stamp()`s — the API passes them; a REPL save leaves them off.
    created_by === nothing || (doc = merge(doc, (; createdBy = created_by)))
    updated_by === nothing || (doc = merge(doc, (; updatedBy = updated_by)))
    write_atomic(io -> JSON3.pretty(io, doc), _template_path(proj, t.name))
    t
end

# ── Template validation ───────────────────────────────────────────────────────
#
# The whiteboard cannot author an invalid template — it only offers real task defs, and VueFlow
# cannot draw an edge to a node that isn't there. Every OTHER author can: the REPL, a hand-edited
# file, and (since it can author chains over the MCP) Claude. For those, nothing checked anything
# until `run_chain`, so a typo surfaced as a mid-run `_task_from_fun_name` throw or a `KeyError` in
# `_topo_sort` — after the user pressed Run on a chain they did not write. This validates at AUTHOR
# time instead, so the error lands on whoever wrote it.
#
# Advisory scope, deliberately: it checks what is knowable from the template + the task specs. It
# cannot check intent (tracking wired before segmentation) or anything per-image — `requires`/axis
# gating is evaluated against a real image at run time, and selection params (`valueNameSelection`,
# `popSelection`) name project state that does not exist at author time. A valid template is a
# well-formed one, not a sensible one; the user reviewing the graph before Run stays load-bearing.


"""
Write a template to the content cache if not already present.
Returns the sha256 hex hash.
"""
function _cache_template!(proj::CciaProject, t::ChainTemplate)::String
    hash = _template_hash(t)
    path = joinpath(_cache_dir(proj), "$hash.json")
    if !isfile(path)
        mkpath(_cache_dir(proj))
        write(path, _template_json(t))
    end
    hash
end

"""
Load a template from the content cache by hash.
Throws if the cache entry is missing.
"""
function load_template_from_cache(proj::CciaProject, hash::String)::ChainTemplate
    path = joinpath(_cache_dir(proj), "$hash.json")
    isfile(path) || error("Template cache entry not found: $hash")
    # the one parse, stamp included: `_template_json` stamps every entry (a legacy chain's nodes are
    # already filled by then); an entry cached before the stamp existed is read as a legacy chain
    chain_template_from_raw(JSON3.read(read(path, String)))
end

# ── Run record I/O ────────────────────────────────────────────────────────────

function _save_run!(run::ChainRun)
    mkpath(run._dir)
    states = Dict{String,Any}(
        uid => Dict{String,Any}(nid => _node_state_doc(st) for (nid, st) in node_map)
        for (uid, node_map) in run.image_states
    )
    write_atomic(joinpath(run._dir, "run.json")) do io
        JSON3.pretty(io, (;
            id             = run.id,
            chain_name     = run.chain_name,
            project_uid    = run.project_uid,
            image_uids     = run.image_uids,
            template_hash  = run.template_hash,
            image_states   = states,
            created_at     = run.created_at,
            by             = run.by,
            resumed_by     = run.resumed_by,
            excluded_images = run.excluded_images,
            # Written only when known, so "absent" keeps meaning "unknown" (a run from before them).
            (isnothing(run.overrides)   ? (;) : (; overrides   = run.overrides))...,
            (isnothing(run.node_params) ? (;) : (; node_params = run.node_params))...,
            (isempty(run.from_run)      ? (;) : (; from_run    = run.from_run))...,
            (run.reuse                  ? (; reuse = true)              : (;))...,
        ))
    end
end

# One node state as stored in run.json. `reason` is written only when there is one (a skip), and `reused`
# only on a reused node, so a run with neither reads exactly as before; `load_chain_run` reads a missing
# one as `nothing`.
function _node_state_doc(st::ImageNodeState)::Dict{String,Any}
    d = Dict{String,Any}(
        "status"      => string(st.status),
        "task_id"     => st.task_id,
        "result"      => st.result,
        "params_hash" => st.params_hash,
    )
    isnothing(st.reason) || (d["reason"] = st.reason)
    isnothing(st.reused) || (d["reused"] = st.reused)
    d
end
