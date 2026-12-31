function api_chains_list(req::HTTP.Request)
    uri   = HTTP.URI(req.target)
    query = HTTP.queryparams(uri)
    uid   = get(query, "projectUid", "")
    isempty(uid) && return 400, JSON3.write((; error="projectUid required"))
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error="Project not found"))
    dir   = _chains_dir_for_project(uid)
    names = isdir(dir) ?
        sort([splitext(f)[1] for f in readdir(dir) if endswith(f, ".json") && !startswith(f, ".")]) :
        String[]
    200, JSON3.write((; chains=names))
end

function api_chains_get(req::HTTP.Request)
    uri   = HTTP.URI(req.target)
    query = HTTP.queryparams(uri)
    uid   = get(query, "projectUid", "")
    name  = get(query, "name", "")
    isempty(uid)  && return 400, JSON3.write((; error="projectUid required"))
    isempty(name) && return 400, JSON3.write((; error="name required"))
    rn = _repair_chain_name(name); rn[1] isa Integer && return rn
    name = rn[1]   # a lookup takes the same repair, so the name an author SENT finds what was stored
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error="Project not found"))
    path  = joinpath(_chains_dir_for_project(uid), "$(name).json")
    isfile(path) || return 404, JSON3.write((; error="Chain not found: $name"))
    # Return raw JSON — the template may contain extra fields (e.g. whiteboard positions)
    # that the frontend added; preserve them verbatim. Two exceptions: a chain from before time settings
    # were minutes gets the frame settings it left out written down (`complete_template_frames!`), so the
    # form shows what runs and saves it; and a node pool that has since
    # been renamed (`network` → `hpc`): the editor's pool select offers only live pools, so the old
    # name would render blank. Only then is the document re-serialised.
    raw = Cecelia._read_state_text(path)
    doc = try json_native(JSON3.read(raw)) catch; nothing end
    doc isa AbstractDict || return 200, raw
    changed = Cecelia.rename_template_pools!(doc) | complete_template_frames!(doc)
    changed || return 200, raw
    200, JSON3.write(doc)
end

function api_chains_delete(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid  = _wstr(body, :projectUid)
    name = _wstr(body, :name)
    isempty(uid)  && return 400, JSON3.write((; error="projectUid required"))
    isempty(name) && return 400, JSON3.write((; error="name required"))
    rn = _repair_chain_name(name); rn[1] isa Integer && return rn
    name = rn[1]
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error="Project not found"))
    path = joinpath(_chains_dir_for_project(uid), "$(name).json")
    isfile(path) || return 404, JSON3.write((; error="Chain not found: $name"))
    rm(path)
    @info "Deleted chain" name project=uid
    _broadcast_chains_updated(uid)   # keep other open clients' pickers in step
    200, JSON3.write((; ok=true))
end

# A persisted run's run.json, parsed (the header fields + whatever else it holds), or `nothing` when
# there is no such run. Cheap — no template-cache resolution, no project load. The runs list reads each
# header the same way; the WS replay launch (`handle_chain_run` with `fromRun`) reads its source here.
function _chain_run_header(project_uid::AbstractString, run_id::AbstractString)
    _valid_asset_id(run_id) || return nothing
    rj = joinpath(_chains_dir_for_project(project_uid), "runs", run_id, "run.json")
    isfile(rj) || return nothing
    try Cecelia.read_state_json(rj) catch; nothing end
end

# GET /api/chains/runs?projectUid — list persisted run records (newest first) for the Live view.
# Reads each run.json's header fields directly (cheap; no template-cache resolution). Runs live under
# settings/chains/runs/<id>/run.json.
function api_chains_runs(req::HTTP.Request)
    uri   = HTTP.URI(req.target)
    query = HTTP.queryparams(uri)
    uid   = get(query, "projectUid", "")
    isempty(uid) && return 400, JSON3.write((; error="projectUid required"))
    runs_dir = joinpath(_chains_dir_for_project(uid), "runs")
    isdir(runs_dir) || return 200, JSON3.write((; runs=Any[]))
    out = Any[]
    for d in readdir(runs_dir; join=true)
        isdir(d) || continue
        raw = _chain_run_header(uid, basename(d))
        isnothing(raw) && continue
        push!(out, (; runId     = string(get(raw, :id, basename(d))),
                      chainName  = string(get(raw, :chain_name, "")),
                      createdAt  = Float64(get(raw, :created_at, 0.0)),
                      imageCount = length(get(raw, :image_uids, [])),
                      by         = string(get(raw, :by, "")),           # launcher; "" on older runs
                      resumedBy  = string(get(raw, :resumed_by, "")),
                      fromRun    = string(something(get(raw, :from_run, nothing), ""))))   # replay source
    end
    sort!(out; by = r -> r.createdAt, rev = true)
    200, JSON3.write((; runs = out))
end

# GET /api/chains/run?projectUid&runId — a single persisted run's frozen template (nodes/edges for
# the layered layout) + per-image per-node status, so the Live view can render a past run from disk.
# Also what the run was asked to run with: `overrides` and per-node `nodeParams` (`null` = unknown, a
# run from before they were recorded) and `fromRun` (the run it replays, "" if none). `reused` = uid =>
# node => the run-log task id a node reused instead of running (chain/reuse.jl), only where one did;
# `reuse` = whether the run had "Reuse unchanged steps" on.
function api_chains_run(req::HTTP.Request)
    uri   = HTTP.URI(req.target)
    query = HTTP.queryparams(uri)
    uid   = get(query, "projectUid", "")
    rid   = get(query, "runId", "")
    (isempty(uid) || isempty(rid)) && return 400, JSON3.write((; error="projectUid and runId required"))
    proj = try load_project(uid) catch e; return 404, JSON3.write((; error=sprint(showerror, e))) end
    run  = try load_chain_run(proj, rid) catch; return 404, JSON3.write((; error="run not found: $rid")) end
    nodes = [(; id=n.id, fn=n.fn, params=n.params, scope=string(n.scope), afterLive=n.after_live)
             for n in run.template_snapshot.nodes]
    edges = [(; from=e.from, to=e.to) for e in run.template_snapshot.edges]
    states = Dict{String,Any}()
    reused = Dict{String,Any}()
    for (u, nm) in run.image_states
        states[u] = Dict{String,Any}(nid => string(st.status) for (nid, st) in nm)
        r = Dict{String,Any}(nid => st.reused for (nid, st) in nm if st.reused !== nothing)
        isempty(r) || (reused[u] = r)
    end
    200, JSON3.write((; runId=run.id, chainName=run.chain_name, createdAt=run.created_at,
                        imageUids=run.image_uids, nodes=nodes, edges=edges, imageStates=states,
                        reused=reused, reuse=run.reuse,
                        overrides=run.overrides, nodeParams=run.node_params, fromRun=run.from_run))
end

# GET /api/chains/suggest?projectUid&imageUids=a,b[&keep=id1,id2][&retrain=1][&name=]
# A chain template from what ran on the exemplar images — `chain_from_history` (tasks/chain/from_history.jl;
# docs/todo/CHAIN_FROM_HISTORY_PLAN.md Part B). Read-only: the whiteboard shows it for review and saves it
# through `/api/chains/save` like any chain. `keep` = the final-output step ids to build towards.
function api_chains_suggest(req::HTTP.Request)
    q    = HTTP.queryparams(HTTP.URI(req.target))
    uid  = get(q, "projectUid", "")
    uids = _query_list(q, "imageUids")
    (isempty(uid) || isempty(uids)) && return 400, JSON3.write((; error="projectUid and imageUids required"))
    proj = try load_project(uid) catch e; return 404, JSON3.write((; error=sprint(showerror, e))) end
    keep = haskey(q, "keep") ? _query_list(q, "keep") : nothing
    r = chain_from_history(proj, uids; keep, retrain = get(q, "retrain", "") in ("1", "true"),
                           name = get(q, "name", "From history"))
    200, JSON3.write(r)
end

# GET /api/chains/history-params?projectUid&imageUids=a,b → {rows} — the Methods parameter table for the
# same steps the suggestion is built from, one row per step with only non-default params and the images'
# spread where they disagree (`history_params_table`, tasks/chain/history_params.jl). Read-only.
# `pops` (a JSON array of board population keys — pop names may hold commas) + `clusterRuns` (JSON array
# of `"popType:suffix"`) cut it to what an analysis board shows; absent = the whole history.
function api_chains_history_params(req::HTTP.Request)
    s = _board_scope_query(req)
    s isa Tuple{Int,String} && return s
    200, JSON3.write((; rows = history_params_table(s.proj, s.uids; s.pops, cluster_runs = something(s.runs, String[]))))
end

# The query both board-scoped reads take: `projectUid`, `imageUids`, and the JSON-array `pops` +
# `clusterRuns`. Returns `(; proj, uids, pops, runs)`, or an `(status, body)` error tuple.
function _board_scope_query(req::HTTP.Request)
    q    = HTTP.queryparams(HTTP.URI(req.target))
    uid  = get(q, "projectUid", "")
    uids = _query_list(q, "imageUids")
    (isempty(uid) || isempty(uids)) && return 400, JSON3.write((; error="projectUid and imageUids required"))
    list(k) = (v = get(q, k, nothing); v === nothing ? nothing : String.(JSON3.read(v, Vector{String})))
    pops, runs = try (list("pops"), list("clusterRuns")) catch
        return 400, JSON3.write((; error="pops and clusterRuns must be JSON arrays of strings"))
    end
    proj = try load_project(uid) catch e; return 404, JSON3.write((; error=sprint(showerror, e))) end
    (; proj, uids, pops, runs)
end

# GET /api/analysis/board-provenance?projectUid&imageUids&pops&clusterRuns → the provenance record one
# board's exported figure embeds (`board_export_provenance`: version, project, images, populations +
# gate files, the runs behind it), plus `author` — the `author_stamp()` of whoever is exporting.
# Read-only; the client adds the export time and assembles the boards (utils/boardProvenance.ts).
function api_analysis_board_provenance(req::HTTP.Request)
    s = _board_scope_query(req)
    s isa Tuple{Int,String} && return s
    rec = board_export_provenance(s.proj, s.uids; pops = something(s.pops, String[]),
                                  cluster_runs = something(s.runs, String[]))
    rec["author"] = author_stamp()
    200, JSON3.write(rec)
end

# GET /api/analysis/methods?projectUid&(runId | setUid | imageUids=a,b)
# → {markdown, table, csv, scope}: the draft Methods section (`methods_report`, app/src/ai/methods_report.jl).
# One generator, two scopes: a chain run, or a set (a list of images reads as its set when it is one —
# the board's Methods sends its images). Read-only.
function api_analysis_methods(req::HTTP.Request)
    q    = HTTP.queryparams(HTTP.URI(req.target))
    uid  = get(q, "projectUid", "")
    rid  = get(q, "runId", ""); sid = get(q, "setUid", "")
    uids = _query_list(q, "imageUids")
    (isempty(uid) || (isempty(rid) && isempty(sid) && isempty(uids))) &&
        return 400, JSON3.write((; error="projectUid and one of runId, setUid or imageUids required"))
    proj = try load_project(uid) catch e; return 404, JSON3.write((; error=sprint(showerror, e))) end
    r = try
        methods_report(proj; run_id = rid, set_uid = sid, image_uids = uids)
    catch e
        return 404, JSON3.write((; error=sprint(showerror, e)))
    end
    200, JSON3.write(r)
end

# GET /api/chains/runs/ro-crate?projectUid&runId → the chain run's RO-Crate as one `.zip` (bytes): the
# Workflow Run Crate metadata, the methods report + parameter CSV and the frozen template, no image data
# (`chain_run_ro_crate_zip`, app/src/ai/ro_crate.jl; docs/ANALYSIS.md → *RO-Crate export*). Read-only.
function api_chains_run_ro_crate(req::HTTP.Request)
    q   = HTTP.queryparams(HTTP.URI(req.target))
    uid = get(q, "projectUid", ""); rid = get(q, "runId", "")
    (isempty(uid) || isempty(rid)) && return 400, JSON3.write((; error="projectUid and runId required"))
    proj = try load_project(uid) catch e; return 404, JSON3.write((; error=sprint(showerror, e))) end
    try
        200, chain_run_ro_crate_zip(proj, rid)
    catch e
        404, JSON3.write((; error=sprint(showerror, e)))
    end
end

# POST /api/analysis/gate-edits { projectUid, since, files } → { files: [{file, status, edits, lastAt}] }:
# whether each gating sidecar a board record names (`gateFiles`) changed after `since` (ISO, UTC — the
# figure's export time or the board's frozen-parameters time). `gate_file_edits` reads the gate history;
# a path outside the project's gating files is answered `invalid`, never read. Read-only.
function api_analysis_gate_edits(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid   = _wstr(body, :projectUid)
    files = get(body, :files, nothing)
    since = parse_iso_utc(_wstr(body, :since))   # the client sends `toISOString()`
    (isempty(uid) || !(files isa AbstractVector) || since === nothing) &&
        return 400, JSON3.write((; error="projectUid, files (array) and since (ISO time) required"))
    proj = try load_project(uid) catch e; return 404, JSON3.write((; error=sprint(showerror, e))) end
    200, JSON3.write((; files = gate_file_edits(proj, String.(files), since)))
end

# POST /api/chains/preflight { projectUid, chain, imageUids } → { problems: [{imageUid, nodeId, fn, level,
# message}] } — what the run will hit on each image, before it starts (`chain_preflight`,
# tasks/chain/preflight.jl). The chain's start dot is honoured, so only the steps that will run are read.
function api_chains_preflight(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid   = _wstr(body, :projectUid)
    chain = _wstr(body, :chain)
    uids  = String[String(u) for u in get(body, :imageUids, [])]
    (isempty(uid) || isempty(chain) || isempty(uids)) &&
        return 400, JSON3.write((; error="projectUid, chain and imageUids required"))
    proj = try load_project(uid) catch e; return 404, JSON3.write((; error=sprint(showerror, e))) end
    tpl  = try Cecelia._prune_to_start(load_chain_template(proj, chain)) catch e
        return 404, JSON3.write((; error=sprint(showerror, e)))
    end
    200, JSON3.write((; problems = chain_preflight(proj, tpl, uids)))
end

function api_chains_save(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid  = _wstr(body, :projectUid)
    tmpl = get(body, :template, nothing)
    isempty(uid)      && return 400, JSON3.write((; error="projectUid required"))
    isnothing(tmpl)   && return 400, JSON3.write((; error="template required"))
    name = _wstr(tmpl, :name)
    isempty(name)     && return 400, JSON3.write((; error="template.name required"))
    rn = _repair_chain_name(name); rn[1] isa Integer && return rn
    name, renamed_from = rn
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error="Project not found"))

    # SAME CHECKER AS THE CREATE ROUTE. This wrote verbatim on the premise recorded below in
    # `api_chains_create` — "the whiteboard cannot express an invalid template, but an outside author
    # can". It can: deleting the start dot's edge leaves `startTargets: []`, and `_prune_to_start`
    # reads that as "run the whole chain", so an unwired dot surfaced NOWHERE between the canvas and
    # the executor. One checker, both doors.
    # The µm stamp (`CHAIN_UM_STAMP`) is the FILE's, like `createdBy`: a chain saved before µm defaults
    # scaled stays one whatever the body says (its omitted µm values run at ×1). A new file is stamped,
    # and so is an EMPTY template — nothing in it to misread. (The whiteboard starts a new chain through
    # the create route, which refuses an existing name: this one overwrites.)
    path  = joinpath(_chains_dir_for_project(uid), "$(name).json")
    prior = isfile(path) ? (try read_ccid_raw(path) catch; Dict{String,Any}() end) : nothing
    um_scaled = prior === nothing || get(prior, Cecelia.CHAIN_UM_STAMP, false) === true ||
                isempty(get(tmpl, :nodes, get(tmpl, "nodes", [])))
    # Its frame settings, by contrast, are written down: the GET gave them to the canvas, and a body that
    # never read them gets them here, so the saved file is stamped (`CHAIN_MIN_STAMP`).
    out = Dict{String,Any}(String(k) => json_native(v) for (k, v) in tmpl)
    out[Cecelia.CHAIN_MIN_STAMP] = prior === nothing || get(prior, Cecelia.CHAIN_MIN_STAMP, false) === true
    # a node the stored file lacks was added since, in minutes: one naming no time setting is not an old one
    ids(doc) = Set{String}(string(get(n, "id", "")) for n in something(get(doc, "nodes", nothing), []) if n isa AbstractDict)
    complete_template_frames!(out; added = prior === nothing ? () : setdiff(ids(out), ids(prior)))
    out[Cecelia.CHAIN_MIN_STAMP] = true
    template = try
        t = chain_template_from_raw(out; name = name, um_scaled)
        # the STORED name, not the document's — a repaired name must not reach the filename unrepaired
        ChainTemplate(name, t.nodes, t.edges, t.start_targets)
    catch e
        return 400, JSON3.write((; error="Could not read template: $(sprint(showerror, e))"))
    end

    # REPAIR, not reject, for the empty start — same as the create route. An empty list is a
    # legitimate run-everything, so filling it with the roots is identical in semantics and merely
    # says so out loud, as a dot the user can see. Rejecting would break that documented mode and
    # hard-fail every chain saved before this route validated (two in the MERTK project alone).
    # Only this one field is ever rewritten; everything else is written back as it arrived.
    out["name"] = name   # the stored (possibly repaired) name — the field must match the filename
    um_scaled ? (out[Cecelia.CHAIN_UM_STAMP] = true) : delete!(out, Cecelia.CHAIN_UM_STAMP)
    if isempty(template.start_targets)
        roots    = chain_root_ids(template)
        template = ChainTemplate(template.name, template.nodes, template.edges, roots)
        out["startTargets"] = roots
    end

    try
        validate_chain_template(template)
    catch e
        e isa ChainTemplateError || rethrow()
        return 400, JSON3.write((; error=e.msg))
    end

    mkpath(_chains_dir_for_project(uid))
    # Authorship comes from the server, never the body: `createdBy` stays whatever the file on disk
    # says (absent on a chain saved before stamps — left unattributed), `updatedBy` is this save.
    created = prior === nothing ? author_stamp() : get(prior, "createdBy", nothing)
    delete!(out, "createdBy")
    created === nothing || (out["createdBy"] = created)
    out["updatedBy"] = author_stamp()
    # Still the whiteboard's own body — `positions` and any other canvas-only sidecar field survive.
    write_json_atomic(path, out)
    200, JSON3.write((; ok=true, _chain_name_reply(name, renamed_from)...))
end

# POST /api/chains/create — author a NEW chain: from outside the whiteboard (Claude via the MCP's
# `create_chain`), and the whiteboard's own *New chain* (`createEmptyChain`, an empty template), so a
# name that exists is refused for both. Body {projectUid, template:{name, nodes, edges, startTargets?}}.
#
# Deliberately NOT a relaxation of /api/chains/save, which must stay a verbatim overwrite — that one
# is the user saving their own canvas. This one is the additive counterpart of /api/notebooks/write:
#
#   • CREATE-ONLY (409 on an existing name) — an outside author can never replace a chain the user
#     wired. A "revision" is a new chain beside the old one, which the user compares and then keeps
#     or deletes. Chains have no snapshot/versioning, and don't need it: a ChainRun stores a
#     content-hashed copy of the template it ran, so past runs are unaffected either way.
#   • VALIDATED (400 naming the offender) — the whiteboard cannot express an invalid template, but an
#     outside author can, and until now nothing checked until run_chain, i.e. after the USER pressed
#     Run. See validate_chain_template (app/src/tasks/chain/validate.jl) for what is and isn't checkable here.
#
# Params may be SPARSE: send only what you mean to set. The whiteboard merges each task's spec
# defaults when it loads the template (applyTemplate), so an omitted param means "use the default".
function api_chains_create(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid  = _wstr(body, :projectUid)
    tmpl = get(body, :template, nothing)
    isempty(uid)    && return 400, JSON3.write((; error="projectUid required"))
    isnothing(tmpl) && return 400, JSON3.write((; error="template required"))
    name = _wstr(tmpl, :name)
    isempty(name)   && return 400, JSON3.write((; error="template.name required"))
    # A name the guard refuses is REPAIRED (`+`, `(…)`, `/` → spaces) and the stored name returned —
    # see _repair_chain_name. Collisions are checked on the repaired name, below.
    rn = _repair_chain_name(name); rn[1] isa Integer && return rn
    name, renamed_from = rn
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error="Project not found"))

    dir  = _chains_dir_for_project(uid)
    path = joinpath(dir, "$(name).json")
    isfile(path) && return 409, JSON3.write((;
        error="Chain '$name' already exists" *
              (renamed_from === nothing ? "" : " ('$renamed_from' is stored as '$name')") *
              " — pick another name (this route never overwrites)"))

    # Parse through the package's own reader so what we validate is exactly what run_chain will
    # load, then validate. Unknown/absent fields default the same way a loaded template does.
    template = try
        # authored now, so never a legacy chain (`CHAIN_UM_STAMP`): an omitted µm value scales
        t = chain_template_from_raw(tmpl; name = name, um_scaled = true)
        # the STORED name, not the document's — a repaired name must not reach the filename unrepaired
        ChainTemplate(name, t.nodes, t.edges, t.start_targets)
    catch e
        return 400, JSON3.write((; error="Could not read template: $(sprint(showerror, e))"))
    end

    # Fill the UML start dot when the author didn't. Execution doesn't need it (empty start_targets runs
    # the whole chain), but the WHITEBOARD does: with no target and no saved position the dot isn't drawn
    # at all, so the chain opens with nothing marking where a run begins and the user has to add and wire
    # one by hand. Every hand-wired chain has it, so an authored one should too. Roots only — that is
    # exactly "run the whole chain", i.e. the same semantics the empty list already had.
    if isempty(template.start_targets)
        template = ChainTemplate(template.name, template.nodes, template.edges,
                                 chain_root_ids(template))
    end

    try
        validate_chain_template(template)
    catch e
        e isa ChainTemplateError || rethrow()
        return 400, JSON3.write((; error=e.msg))
    end

    mkpath(dir)
    # Write through save_chain_template! so the on-disk shape is the one the package writes — an
    # outside author supplies no `positions`, and the whiteboard lays the nodes out on first load.
    save_chain_template!(load_project(uid), template; created_by = author_stamp())
    @info "Created chain" name project=uid nodes=length(template.nodes)
    _broadcast_chains_updated(uid)
    200, JSON3.write((; ok=true, _chain_name_reply(name, renamed_from)..., nodeCount=length(template.nodes)))
end

# POST /api/chains/rename — body {projectUid, name, newName}. One atomic move, rather than the
# frontend hand-rolling save-as + delete (which leaves both copies behind if the second call fails).
#
# Past run records are deliberately NOT rewritten: ChainRun.chain_name is what the run ran AS, a
# historical fact, the same reasoning that freezes its template copy. Old runs keep the old label.
# Renaming only degrades a run of this chain that is IN FLIGHT — the Live view fetches the current
# template by name for its column layout (and already falls back to a task-derived layout when the
# name misses), which is why the GUI disables the control while the chain has a live run.
function api_chains_rename(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid     = _wstr(body, :projectUid)
    name    = _wstr(body, :name)
    newname = String(strip(_wstr(body, :newName)))
    isempty(uid)     && return 400, JSON3.write((; error="projectUid required"))
    isempty(name)    && return 400, JSON3.write((; error="name required"))
    isempty(newname) && return 400, JSON3.write((; error="newName required"))
    rn = _repair_chain_name(name);    rn[1] isa Integer && return rn
    name = rn[1]
    rn = _repair_chain_name(newname); rn[1] isa Integer && return rn
    newname, renamed_from = rn
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error="Project not found"))

    dir = _chains_dir_for_project(uid)
    src = joinpath(dir, "$(name).json")
    dst = joinpath(dir, "$(newname).json")
    isfile(src) || return 404, JSON3.write((; error="Chain not found: $name"))
    name == newname && return 200, JSON3.write((; ok=true, _chain_name_reply(newname, renamed_from)...))   # no-op, not an error
    isfile(dst) && return 409, JSON3.write((; error="Chain '$newname' already exists"))

    # The template carries its own `name` field (load_chain_template falls back to the filename, but
    # the whiteboard reads the field) — so rewrite it in the same move, or the renamed chain saves
    # itself back under the old name.
    raw = try
        r = read_ccid_raw(src)   # the canonical "state JSON → mutable String-keyed Dict" reader
        r["name"] = newname
        r["updatedBy"] = author_stamp()   # a rename is an edit; the creator carries over in `r`
        r
    catch e
        return 500, JSON3.write((; error="Could not read chain '$name': $(sprint(showerror, e))"))
    end
    write_json_atomic(dst, raw)
    rm(src)
    @info "Renamed chain" from=name to=newname project=uid
    _broadcast_chains_updated(uid)
    200, JSON3.write((; ok=true, _chain_name_reply(newname, renamed_from)...))
end

