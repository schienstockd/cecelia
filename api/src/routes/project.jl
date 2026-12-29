# ── Project management ────────────────────────────────────────────────────────

function api_projects_list(req::HTTP.Request)
    projects = _scan_projects_raw()
    200, JSON3.write((; projects, projectsDir=projects_dir()))
end

# GET /api/projects/bundles — .ccbundle files in the default export dir, for the import picker.
function api_projects_bundles(::HTTP.Request)
    try
        200, JSON3.write((; bundles = list_bundles(), exportDir = default_export_dir()))
    catch e
        500, JSON3.write((; error = sprint(showerror, e)))
    end
end

# GET /api/projects/bundle-info?path= — peek a bundle's uid/name + whether that uid already exists,
# so the import UI can prompt (replace / copy / cancel) BEFORE unpacking.
function api_projects_bundle_info(req::HTTP.Request)
    path = get(HTTP.queryparams(HTTP.URI(req.target)), "path", "")
    isempty(path) && return 400, JSON3.write((; error = "path required"))
    info = bundle_info(path)
    isnothing(info) && return 400, JSON3.write((; error = "Not a cecelia bundle: $path"))
    200, JSON3.write(info)
end

function api_projects_create(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    name = String(strip(_wstr(body, :name)))
    isempty(name) && return 400, JSON3.write((; error="Project name is required"))

    existing = _scan_projects_raw()
    any(p -> get(p, "name", "") == name, existing) &&
        return 400, JSON3.write((; error="A project named \"$name\" already exists"))

    # Project-wide static/live/flow distinction was dropped — applicability is per-image, derived
    # from axes (see Cecelia.img_axes / task_applies). `kind` is retained on the struct as a
    # vestigial no-op so pre-existing project.json files still round-trip.
    proj = create_project!(name=name, meta=Dict{String,Any}("createdBy" => author_stamp()))
    # Stamp the active profile as the sole owner — a fresh project is not the "pre-identity" case
    # Decision 8 defaults ([]) to cover, so we skip the Claim round trip. Symmetric with the claim
    # endpoint; kept inline (no shared helper) because the create-time set is trivially `[profile]`
    # with none of the coerce-legacy / idempotent-merge logic Claim carries. `shared: true` asks for
    # no owners instead — visible to every profile, the same state `/api/projects/share` writes.
    shared = _wbool(body, :shared)
    owner = active_profile_name()
    owners = shared ? String[] : String[owner]
    commit_state!(proj) do raw
        raw["owners"] = owners
    end
    meta = Dict{String,Any}("uid"=>proj.uid, "name"=>proj.name, "path"=>proj.root,
                             "meta"=>proj.meta, "set_uids"=>proj.set_uids,
                             "owners"=>owners,
                             "createdAt"=>string(now()), "lastOpenedAt"=>string(now()))
    @info "Created project" name uid=proj.uid owner shared
    200, JSON3.write((; project=meta))
end

function api_projects_load(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :uid)
    isempty(uid) && return 400, JSON3.write((; error="Project UID is required"))

    projects = _scan_projects_raw()
    idx = findfirst(p -> get(p, "uid", "") == uid, projects)
    isnothing(idx) && return 404, JSON3.write((; error="Project not found: $uid"))

    project = projects[idx]
    proj_dir = string(project["path"])

    # Update lastOpenedAt — the install-wide value (kept for a profile that never opened it) and
    # the active profile's own.
    meta_file = joinpath(proj_dir, "project.json")
    try
        raw = read_ccid_raw(meta_file)
        raw["lastOpenedAt"] = string(now())
        write_json_atomic(meta_file, raw)
        project["lastOpenedAt"] = raw["lastOpenedAt"]
        touch_profile_recent!(uid, raw["lastOpenedAt"])   # the profile's own "recent" order
    catch e
        @warn "Could not update lastOpenedAt" uid exception=e
    end

    proj_obj = load_project(uid)

    # Close out runs abandoned by a process that died (a runner Ctrl-C or crash) — they are still
    # marked "running" in each image's run log because the code that would have closed them went with
    # the process. Doing it here means the provenance is already correct by the time the user looks at
    # it, which is the moment they ask. Safe no-op when nothing was interrupted; see runner_api.jl.
    reap_run_log_for_project!(proj_obj)

    sets = [_set_payload(s) for s in proj_obj._sets]

    # Analysis-canvas boards saved with the project (settings/); null when none saved yet.
    # Animation page: captured view snapshots (settings/animations.json). Sidecar PNGs live in the same
    # board-assets/ store as the board strip (shared capture path), so this JSON stays small.
    animations = nothing
    anim_file = joinpath(_settings_dir_for_project(uid), "animations.json")
    if isfile(anim_file)
        try; animations = JSON3.read(read(anim_file, String)); catch e
            @warn "Could not read animations" uid exception=e
        end
    end

    # Normalised through the one reader (app/src/analysis_boards.jl) so the client always sees the
    # current shape and, crucially, the `version` its next autosave has to echo back. `null` when the
    # project has never saved a board.
    boards_doc = read_boards_doc(boards_doc_path(proj_dir))
    boards = boards_doc.present ? boards_doc_payload(boards_doc) : nothing

    # Per-object module-page canvas layouts, stored WITH each object at 1/{uid}/moduleCanvases.json
    # (like ccid.json / labelProps — locality + auto-cleanup on delete). Reassemble the per-canvas-key
    # map by merging every object's file; null when none saved.
    moduleCanvases = nothing
    onedir = joinpath(proj_dir, "1")
    if isdir(onedir)
        merged_entries = Dict{String,Any}(); merged_geom = Dict{String,Any}()
        for obj in readdir(onedir)
            f = joinpath(onedir, obj, "moduleCanvases.json")
            isfile(f) || continue
            try
                d = JSON3.read(read(f, String))
                for (k, v) in pairs(get(d, :entries, Dict{Symbol,Any}())); merged_entries[String(k)] = v; end
                for (k, v) in pairs(get(d, :geom, Dict{Symbol,Any}()));    merged_geom[String(k)] = v;    end
            catch e
                @warn "Could not read module canvases" obj exception=e
            end
        end
        (isempty(merged_entries) && isempty(merged_geom)) ||
            (moduleCanvases = Dict("entries" => merged_entries, "geom" => merged_geom))
    end

    @info "Opened project" name=get(project, "name", "?") uid sets=length(sets)
    200, JSON3.write((; project, sets, boards, moduleCanvases, animations))
end

# POST /api/projects/boards  { projectUid, boards: { tabs, layouts } }
# Debounced AUTOSAVE of the /analysis boards (tabs + grid layouts + slot state incl. strip snapshots) →
# settings/analysisBoards.json. Board IMAGES are sidecar files (board-assets/, see below), NOT base64
# in this JSON, so it stays small and cheap to rewrite on every edit. Mirrors api_projects_canvases (the
# module-page autosave). Opaque frontend JSON, stored verbatim. `lastOpenedAt` is stamped on project
# OPEN (api_projects_load), so there's nothing to touch in project.json here. Replaces the old
# api_projects_save + the manual save button.
function api_projects_boards(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :projectUid)
    isempty(uid) && return 400, JSON3.write((; error="projectUid required"))
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error="Project not found: $uid"))
    boards = get(body, :boards, nothing)
    boards === nothing && return 200, JSON3.write((; ok=true))
    path = boards_doc_path(joinpath(projects_dir(), uid))
    try
        current  = read_boards_doc(path)
        incoming = normalise_boards(boards)
        # OPTIMISTIC CONCURRENCY. The client echoes the version it last read; if the document has moved
        # on since (another browser tab, or the MCP add-a-board route later), reject rather than let the
        # later writer win silently — which is what two tabs open on one project used to do to each
        # other. The client reloads from the returned document and retries. A client that sends no
        # version at all is an OLD frontend against a new server: let it through rather than wedge the
        # autosave, since that is exactly the pairing a mid-session reload produces.
        want = get(body, :version, nothing)
        sent = want isa Integer ? Int(want) : want isa Real ? Int(round(want)) : -1
        if want !== nothing && current.present && current.readable && sent != current.version
            return 409, JSON3.write((; error="Boards changed since you loaded them",
                                       code="stale_version", boards=boards_doc_payload(current)))
        end
        version = write_boards_doc(path, incoming; version = current.version + 1)
        # Tell every OTHER open client to pick this up. The writer identifies its own echo by `clientId`,
        # NOT by version: this broadcast goes out before the response does, so the writer still holds the
        # pre-write version when its own frame arrives — a version test made every autosave reload and
        # re-render the board that had just been saved. Absent for a non-browser writer (the MCP
        # add-a-board route), which is correct: every browser should pick that one up.
        broadcast_ws(Dict{String,Any}("type" => "boards:changed", "projectUid" => uid,
                                      "version" => version,
                                      "clientId" => _wstr(body, :clientId)))
        return 200, JSON3.write((; ok=true, version))
    catch e
        return 500, JSON3.write((; error=sprint(showerror, e)))
    end
end

# POST /api/boards/add  { projectUid, name, plots:[…], template? }
# CREATE-ONLY: adds ONE board and can never touch an existing one — the write surface behind the MCP
# `add_analysis_board` tool (docs/todo/MCP_BOARD_AUTHORING_PLAN.md, Phase 3). Deliberately distinct from
# the autosave above, exactly as /api/chains/create is distinct from /api/chains/save: allow-listing the
# autosave would have let a caller replace every board in the project with one request, and the server
# could not have validated a single field of it.
#
# 409 on a duplicate name, 422 on a spec the project cannot plot (unknown plot id, a chart that spec
# doesn't offer, a population that doesn't exist) — rejected BEFORE writing, because a bad `tkey`
# renders an empty panel with no error at all. The expansion and every check live in the package
# (`expand_board`), so they are headless-testable and identical from the REPL.
function api_boards_add(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    _add_board(_wstr(body, :projectUid), _wstr(body, :name), get(body, :plots, nothing);
               template = _wstr(body, :template), compare_by = _wstr(body, :compareBy))
end

# The add itself. `on_layout(layout)` may write into the expanded board before it is saved: what the app puts on a
# slot and no caller of the route may (a lead's id, leads/plot.jl).
function _add_board(uid::AbstractString, name::AbstractString, plots; template::AbstractString = "",
                    compare_by::AbstractString = "", measure_checked::Bool = false, on_layout::Function = identity)
    isempty(uid) && return 400, JSON3.write((; error="projectUid required"))
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error="Project not found: $uid"))
    proj = try load_project(uid) catch e
        return 404, JSON3.write((; error="Could not load project: $(sprint(showerror, e))"))
    end
    # Normalised on the way IN, so the duplicate check below, the stored tab and the response all talk
    # about the same string. `append_board` normalises again (it owns the invariant, and the REPL reaches
    # it without this route); `board_display_name` is idempotent, so doing both costs nothing. Without
    # this, an agent that HTML-escaped an ampersand got a tab titled "Behaviour &amp; tracking" that it
    # could not rename — add_analysis_board is add-only.
    name = board_display_name(name)
    path = boards_doc_path(joinpath(projects_dir(), uid))
    try
        doc = read_boards_doc(path)
        doc.present && !doc.readable &&
            return 409, JSON3.write((; error="The project's boards file could not be read; not adding to it"))
        # Name collision is 409 (a conflict with existing state) rather than 422 (a bad spec), and is
        # checked before expanding so the caller is told the cheap thing first. `append_board` asserts
        # it again — it is the invariant's owner, and the REPL reaches it without this route.
        if any(t -> t isa AbstractDict &&
                    strip(string(get(t, :name, get(t, "name", "")))) == strip(name), doc.tabs)
            return 409, JSON3.write((; error="A board named \"$(strip(name))\" already exists in this project",
                                       code="duplicate_board_name"))
        end
        resolved = Any[]
        layout = expand_board(proj, name, plots; template = template,
                              compare_by, resolved_pops = resolved, measure_checked)
        on_layout(layout)
        updated, id = append_board(doc, name, layout; created_by = author_stamp())
        version = write_boards_doc(path, updated; version = doc.version + 1)
        broadcast_ws(Dict{String,Any}("type" => "boards:changed", "projectUid" => uid, "version" => version))
        # `resolvedPops`: every population stored under a different path than asked (a `_tracked` the
        # picker hides as a copy → the offered set it copies). Always present, so "none" is explicit.
        return 200, JSON3.write((; ok=true, tabId=id, name=strip(name), version,
                                   slots=length(layout["contents"]), resolvedPops=resolved))
    catch e
        e isa BoardSpecError && return 422, JSON3.write((; error=e.msg, code="invalid_board_spec"))
        return 500, JSON3.write((; error=sprint(showerror, e)))
    end
end

# POST /api/canvas/add  { projectUid, setUid, page?, plots:[…] }
# CREATE-ONLY: appends the agent's plots to ONE page's canvas of ONE set — the write behind the MCP
# `add_to_canvas` tool (docs/todo/WORKBENCH_PLAN.md → P2, Step 1). `page` is "workbench" (default) or a
# module page's key (`canvas_pages`). The set is named by the caller and never read from the active set,
# so a unit cannot land on a set the user has just switched away from. The units go to a list the browser
# never writes (`app/src/workbench_units.jl`), and `canvas:changed` (with the page) tells an open canvas
# to place them. 422 on a plot the page cannot show, or a bad `replaces`, before writing.
# `entry` + `section` (optional, together) put the add in a Blackboard thread as one round
# (docs/todo/WORKBENCH_ROUNDS_PLAN.md → Decision 3): the entry must be in this project and the section a
# `### sNN · ` heading of its live text, so the round's question is written before its figures.
# `at` and `backfill` are route fields of a transcript backfill (`scripts/agent_eval/workbench_backfill.py`,
# WORKBENCH_ROUNDS Decision 11), never in `tools.json` and refused from a Claude session: `at` dates the
# add at the call it recovers (a scratch file written after it is refused), and `backfill {session, call}`
# marks its units and stamps them as that session's (`createdBy` `via: "claude"`).
function _canvas_set(body)
    uid = _wstr(body, :projectUid)
    isempty(uid) && return 400, JSON3.write((; error="projectUid required"))
    sid = _wstr(body, :setUid)
    isempty(sid) && return 400, JSON3.write((; error="setUid required"))
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error="Project not found: $uid"))
    proj = try load_project(uid) catch e
        return 404, JSON3.write((; error="Could not load project: $(sprint(showerror, e))"))
    end
    i = findfirst(s -> s.uid == sid, sets(proj))
    i === nothing && return 404, JSON3.write((; error="No set \"$sid\" in this project. Sets: " *
                                                join((s.uid for s in sets(proj)), ", ")))
    uid, proj, sets(proj)[i]
end

_canvas_page(body) = (p = _wstr(body, :page); isempty(p) ? WORKBENCH_PAGE : p)

# The thread an add names: `nothing`, `(entry, section)`, or a 422 reply saying what is wrong.
function _canvas_thread(uid::AbstractString, body)
    entry, section = _wstr(body, :entry), _wstr(body, :section)
    isempty(entry) && isempty(section) && return nothing
    bad(msg) = (422, JSON3.write((; error = msg, code = "invalid_canvas_thread")))
    isempty(entry) && return bad("`section` needs its `entry`")
    isempty(section) && return bad("name the `section` of entry \"$entry\" this round answers (write it first)")
    _bb_entry_exists(uid, entry) || return bad("no Blackboard entry \"$entry\" in this project")
    refused = _bb_backfill_refusal(uid, entry)
    refused === nothing || return refused
    ids = _bb_section_ids(uid, entry)
    section in ids || return bad("entry \"$entry\" has no section \"$section\"" *
        (isempty(ids) ? " (it has no `### sNN · ` sections yet)" : "; it has: $(join(ids, ", "))") *
        ". Write the section first, then add its figures")
    (entry, section)
end

# A backfill add's route fields: `(at, backfill, created_by)`, or a 422 reply. Both absent → the plain add.
function _canvas_backfill(body)
    at_in, bf_in = get(body, :at, nothing), get(body, :backfill, nothing)
    at_in === nothing && bf_in === nothing && return (nothing, nothing, author_stamp())
    bad(msg) = (422, JSON3.write((; error = msg, code = "invalid_canvas_backfill")))
    get(author_stamp(), "via", "") == "claude" && return bad("`at` and `backfill` are written by workbench-backfill, not a session")
    at = at_in isa AbstractString ? parse_iso_utc(at_in) : nothing
    at === nothing && return bad("`at` must be an ISO-8601 UTC time (yyyy-mm-ddTHH:MM:SS.sssZ)")
    bf_in isa AbstractDict || return bad("`backfill` must be {session, call}")
    session, call = get(bf_in, :session, nothing), get(bf_in, :call, nothing)
    # the session id as a Claude caller's stamp takes it (`request_caller`), since it becomes `createdBy.session`
    session isa AbstractString && !isempty(request_caller("", session).session) || return bad("`backfill.session` must be a session id")
    call isa Integer && call >= 1 || return bad("`backfill.call` must be a positive integer")
    by = merge(author_stamp(), Dict{String,Any}("via" => "claude", "session" => String(session)))
    (iso_utc(at), Dict{String,Any}("session" => String(session), "call" => Int(call)), by)
end

# A backfill add recovers a call made at `at`: a scratch figure written after it is not what that call
# showed (the session redrew it since), so the add names it and is refused.
function _written_after(proj_dir::AbstractString, units, at::AbstractString)
    t = parse_iso_utc(at)
    for u in units
        string(get(u, "ref", "")) == "scratch" || continue
        st = get(u, "state", nothing)
        file = st isa AbstractDict ? string(get(st, "file", "")) : ""
        f = Cecelia.scratch_file(proj_dir, file)
        f !== nothing && Dates.unix2datetime(mtime(f)) > t && return file
    end
    nothing
end

function api_canvas_add(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    r = _canvas_set(body)
    r[1] isa Integer && return r
    uid, proj, set = r
    page = _canvas_page(body)
    thread = _canvas_thread(uid, body)
    thread isa Tuple{Integer,String} && return thread
    bf = _canvas_backfill(body)
    bf isa Tuple{Integer,String} && return bf
    at, backfill, created_by = bf
    try
        resolved = Any[]
        units = expand_workbench_units(proj, get(body, :plots, nothing); page, resolved_pops = resolved)
        late = at === nothing ? nothing : _written_after(joinpath(projects_dir(), uid), units, at)
        late === nothing || return 422, JSON3.write((; error = "`$late` was written after the call ($at)",
                                                        code = "written_after_call"))
        added = append_workbench_units!(set, units; created_by, thread, at, backfill)
        # a round added to a thread already parked or resolved is kept at once (WORKBENCH_ROUNDS Decision 9)
        if thread !== nothing && _bb_keeps_figures(_status_from_meta(something(_read_bb_meta(uid, thread[1]), Dict())))
            _keep_into_closed_entry!(uid, thread[1], [set])
        end
        broadcast_ws(Dict{String,Any}("type" => "canvas:changed", "projectUid" => uid, "setUid" => set.uid,
                                      "page" => page))
        return 200, JSON3.write((; ok=true, setUid=set.uid, page, added=[u["id"] for u in added],
                                   units=length(added), resolvedPops=resolved))
    catch e
        e isa BoardSpecError && return 422, JSON3.write((; error=e.msg, code="invalid_canvas_spec"))
        return 500, JSON3.write((; error=sprint(showerror, e)))
    end
end

# GET /api/canvas/units?projectUid&setUid&page — the agent's units on that page's canvas of that set,
# oldest first (page default "workbench"). With them `kept`, the Workbench's kept-figure records. Read by every summary canvas on open and on `canvas:changed`.
function api_canvas_units(req::HTTP.Request)
    q = HTTP.queryparams(HTTP.URI(req.target))
    r = _canvas_set(Dict{Symbol,Any}(:projectUid => get(q, "projectUid", ""), :setUid => get(q, "setUid", "")))
    r[1] isa Integer && return r
    try
        page = _canvas_page(Dict{Symbol,Any}(:page => get(q, "page", "")))
        # `kept`: the Workbench's figures kept with a parked or resolved thread (WORKBENCH_ROUNDS Decision 9);
        # a module page keeps none
        kept = page == WORKBENCH_PAGE ? read_workbench_kept(r[3]) : Any[]
        # `links`: units put in a thread after they were added (WORKBENCH_ROUNDS Decision 11)
        links = page == WORKBENCH_PAGE ? read_workbench_links(r[3]) : Any[]
        return 200, JSON3.write((; units=read_workbench_units(r[3]; page), kept, links))
    catch e
        return 500, JSON3.write((; error=sprint(showerror, e)))
    end
end

# POST /api/canvas/link  { projectUid, setUid, links:[{unitId, entry, section}] }
# Puts Workbench units already on the set into a Blackboard thread after the fact: the write behind a
# transcript backfill (`scripts/agent_eval/workbench_backfill.py`, WORKBENCH_ROUNDS Decision 11), never a
# Claude session's (409). Units are add-only, so a link is its own record (`link_workbench_units!`); a
# unit already in that section is not linked again. Each entry must exist and have the section, as for an
# add (`_canvas_thread`); a link into a parked or resolved thread keeps its figure at once (Decision 9).
# → `{ok, setUid, linked}`; `canvas:changed` when something was linked.
function api_canvas_link(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    get(author_stamp(), "via", "") == "claude" &&
        return 409, JSON3.write((; error = "links are written by workbench-backfill, not a session", code = "backfill_record"))
    r = _canvas_set(body)
    r[1] isa Integer && return r
    uid, _, set = r
    raw = get(body, :links, nothing)
    raw isa AbstractVector && !isempty(raw) || return 400, JSON3.write((; error = "links required"))
    links = Tuple{String,String,String}[]
    for (i, lk) in enumerate(raw)
        lk isa AbstractDict || return 400, JSON3.write((; error = "links[$i] must be {unitId, entry, section}"))
        unit = _wstr(lk, :unitId)
        isempty(unit) && return 400, JSON3.write((; error = "links[$i]: unitId required"))
        th = _canvas_thread(uid, lk)
        th isa Tuple{Integer,String} && return th
        th === nothing && return 400, JSON3.write((; error = "links[$i]: entry and section required"))
        push!(links, (unit, th[1], th[2]))
    end
    try
        added = link_workbench_units!(set, links; exists = e -> _bb_entry_exists(uid, e))
        for e in unique(String(l["entryId"]) for l in added)
            _bb_keeps_figures(_status_from_meta(something(_read_bb_meta(uid, e), Dict()))) &&
                _keep_into_closed_entry!(uid, e, [set])
        end
        isempty(added) || broadcast_ws(Dict{String,Any}("type" => "canvas:changed", "projectUid" => uid,
                                                        "setUid" => set.uid, "page" => WORKBENCH_PAGE))
        return 200, JSON3.write((; ok = true, setUid = set.uid, linked = length(added)))
    catch e
        e isa BoardSpecError && return 422, JSON3.write((; error = e.msg, code = "invalid_canvas_link"))
        return 500, JSON3.write((; error = sprint(showerror, e)))
    end
end

# GET /api/projects/boards?projectUid — the boards document on its own, with its `version`.
# The cheap read behind both recovery paths: a 409'd autosave reloading before it retries, and a client
# reacting to the `boards:changed` broadcast. Project OPEN still gets boards inline in
# api_projects_load — this exists so neither of those has to re-run a whole project load.
function api_projects_boards_get(req::HTTP.Request)
    uid = String(get(HTTP.queryparams(HTTP.URI(req.target)), "projectUid", ""))
    isempty(uid) && return 400, JSON3.write((; error="projectUid required"))
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error="Project not found: $uid"))
    200, JSON3.write((; boards=boards_doc_payload(read_boards_doc(boards_doc_path(joinpath(projects_dir(), uid))))))
end

# POST /api/projects/animations  { projectUid, animations }
# Debounced AUTOSAVE of the Animation page's captured view snapshots → settings/animations.json. The
# frame PNGs are sidecar files (board-assets/, shared with the board strip), so this JSON stays small.
# Mirrors api_projects_boards. Opaque frontend JSON, stored verbatim.
function api_projects_animations(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :projectUid)
    isempty(uid) && return 400, JSON3.write((; error="projectUid required"))
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error="Project not found: $uid"))
    animations = get(body, :animations, nothing)
    if animations !== nothing
        try
            settings = _settings_dir_for_project(uid); mkpath(settings)
            write_json_atomic(joinpath(settings, "animations.json"), animations)
        catch e
            return 500, JSON3.write((; error=sprint(showerror, e)))
        end
    end
    200, JSON3.write((; ok=true))
end

# POST /api/board-assets/save  { projectUid, png(base64) }  → { assetId }
# Write a board image to a sidecar PNG (settings/board-assets/<id>.png) and return its id. Used to
# MIGRATE legacy boards that still carry inline base64 in a cell's `src` into a sidecar on first load.
# (Fresh captures are saved directly by the screenshot endpoint — no base64 round-trip.)
function api_board_asset_save(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :projectUid); png = _wstr(body, :png)
    (isempty(uid) || isempty(png)) && return 400, JSON3.write((; error="projectUid and png required"))
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error="Project not found: $uid"))
    b64 = replace(png, r"^data:image/[^;]+;base64," => "")   # tolerate a data-URL prefix
    bytes = try Base64.base64decode(b64) catch
        return 400, JSON3.write((; error="Invalid base64 png"))
    end
    try
        dir = _board_assets_dir(uid); mkpath(dir); id = gen_uid()
        write(joinpath(dir, id * ".png"), bytes)
        return 200, JSON3.write((; assetId = id))
    catch e
        return 500, JSON3.write((; error=sprint(showerror, e)))
    end
end

# POST /api/board-assets/delete  { projectUid, assetId }  → { ok }
# Best-effort removal of a sidecar board image (when a frame/board is deleted). Missing file is fine.
function api_board_asset_delete(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :projectUid); aid = _wstr(body, :assetId)
    (isempty(uid) || isempty(aid)) && return 400, JSON3.write((; error="projectUid and assetId required"))
    _valid_asset_id(aid) || return 400, JSON3.write((; error="Invalid assetId"))
    f = joinpath(_board_assets_dir(uid), aid * ".png")
    isfile(f) && rm(f; force=true)
    200, JSON3.write((; ok=true))
end

# POST /api/board-assets/copy  { projectUid, assetId }  → { assetId }
# Duplicate a sidecar board image to a NEW id — so a duplicated board owns independent asset files
# (deleting a frame in one board must not orphan the copy that shares it). Missing source → 404.
function api_board_asset_copy(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :projectUid); aid = _wstr(body, :assetId)
    (isempty(uid) || isempty(aid)) && return 400, JSON3.write((; error="projectUid and assetId required"))
    _valid_asset_id(aid) || return 400, JSON3.write((; error="Invalid assetId"))
    src = joinpath(_board_assets_dir(uid), aid * ".png")
    isfile(src) || return 404, JSON3.write((; error="Asset not found: $aid"))
    try
        dir = _board_assets_dir(uid); mkpath(dir); id = gen_uid()
        cp(src, joinpath(dir, id * ".png"); force=true)
        return 200, JSON3.write((; assetId = id))
    catch e
        return 500, JSON3.write((; error=sprint(showerror, e)))
    end
end

# POST /api/projects/canvases  { projectUid, objects: { <objUid>: {entries, geom} } }
# Autosaved module-page canvas layouts, written PER OBJECT to 1/{objUid}/moduleCanvases.json (the
# object = the image or set the canvas is scoped to; frontend groups by canvas key). Stored with the
# object → survives with it and is removed when it's deleted; the debounced autosave rewrites only the
# object(s) that changed, never a global blob. Opaque frontend JSON, stored verbatim.
function api_projects_canvases(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :projectUid)
    isempty(uid) && return 400, JSON3.write((; error="projectUid required"))
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error="Project not found: $uid"))
    objects = get(body, :objects, nothing)
    if objects !== nothing
        for (objUid, data) in pairs(objects)
            objdir = obj_meta_dir(joinpath(projects_dir(), uid), String(objUid))
            isdir(objdir) || continue   # object deleted/unknown → skip (no stray files)
            try
                write_json_atomic(joinpath(objdir, "moduleCanvases.json"), data)
            catch e
                @warn "Could not save module canvases" uid obj=String(objUid) exception=e
            end
        end
    end
    200, JSON3.write((; ok=true))
end

# POST /api/images/value-name-check  { projectUid, valueName, imageUids: [...] }
# Partition images by whether they carry the labelProps value_name (segmentation) — a generic
# building block for any feature that must skip images lacking a value_name (e.g. copy gating across
# images). Just a value_name-presence check per image (img_has_value_name); returns {available, missing}.
# Optional `popType` (a gating type, flow/track) adds `gated`: the available images that already have
# that gating on the value_name (`has_gating`) — what a gating copy would replace.
function api_images_value_name_check(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    proj = _wstr(body, :projectUid)
    vn   = _wstr(body, :valueName)
    uids = get(body, :imageUids, nothing)
    (uids isa AbstractVector) || return 400, JSON3.write((; error="imageUids required"))
    pt   = _wstr(body, :popType)
    (isempty(pt) || is_gating_pop_type(pt)) ||
        return 400, JSON3.write((; error="Not a gating population type: $pt (only flow/track)"))
    isdir(joinpath(projects_dir(), proj)) || return 404, JSON3.write((; error="Project not found: $proj"))
    available = String[]; missing = String[]; gated = String[]
    for u in uids
        uid = String(u)
        img = try init_object(proj, uid) catch; nothing end
        ok = img isa CciaImage && (try img_has_value_name(img, vn) catch; false end)
        ok || (push!(missing, uid); continue)
        push!(available, uid)
        # an unreadable map is still a file the copy would overwrite → counted as gated
        !isempty(pt) && (try has_gating(img, vn, pt) catch; true end) && push!(gated, uid)
    end
    200, isempty(pt) ? JSON3.write((; available, missing)) : JSON3.write((; available, missing, gated))
end

# ── Project ownership (USER_PROFILE_PLAN Phase 5) ─────────────────────────────────
#
# `owners: [profile-name, …]` in ccid.json — empty/missing = visible to every profile (the safe
# default for PRE-EXISTING projects, Decision 8). A NEWLY created project is stamped with the
# active profile at create-time (see `api_projects_create` above) — the server already knows who's
# creating it, so requiring a follow-up Claim was busywork. Presence in the list is the grant;
# there is no owner-vs-collaborator distinction (Decision 5). The load-screen filter in the
# frontend keys off this field. Migration is a no-op — see the plan for the reasoning.

# POST /api/projects/claim   { uid }  → { ok, owners }
# Add the active profile to the project's owners. Idempotent — a second claim is a no-op.
function api_projects_claim(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :uid)
    isempty(uid) && return 400, JSON3.write((; error="uid required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    proj_dir = joinpath(projects_dir(), uid)
    isdir(proj_dir) || return 404, JSON3.write((; error="Project not found"))
    meta_file = joinpath(proj_dir, "project.json")
    profile = active_profile_name()
    try
        raw = read_ccid_raw(meta_file)
        # Coerce whatever ccid.json holds into a fresh String[] — a legacy project with no `owners`
        # field is treated as [] rather than an error.
        owners = String[]
        for x in get(raw, "owners", Any[])
            s = string(x); isempty(s) || s in owners || push!(owners, s)
        end
        profile in owners || push!(owners, profile)
        raw["owners"] = owners
        write_json_atomic(meta_file, raw)
        return 200, JSON3.write((; ok=true, uid, owners))
    catch e
        return 500, JSON3.write((; error="Failed to update project owners: " * sprint(showerror, e)))
    end
end

# Apply `f(owners) -> owners` to every project's `owners` — the profile rename/delete routes keep
# ownership pointing at a live profile (a rename carries it over; a delete drops it, and a project
# left with no owner falls back to visible-to-all). Untouched files are not rewritten. Returns the
# number of projects changed; a malformed project.json is skipped with a warning.
function rewrite_project_owners!(f)::Int
    isdir(projects_dir()) || return 0
    n = 0
    for entry in readdir(projects_dir(); join = true)
        meta_file = joinpath(entry, "project.json")
        isfile(meta_file) || continue
        try
            raw = read_ccid_raw(meta_file)
            haskey(raw, "owners") || continue
            old = String[string(x) for x in raw["owners"] if !isempty(string(x))]
            new = unique(f(old))
            new == old && continue
            raw["owners"] = new
            write_json_atomic(meta_file, raw)
            n += 1
        catch e
            @warn "Could not rewrite project owners" dir = entry exception = e
        end
    end
    n
end

# POST /api/projects/unclaim  { uid }  → { ok, owners }
# Remove the active profile from the project's owners. Idempotent. When `owners` empties out the
# key stays as an empty array (not deleted) so a reader can tell "explicitly cleared" apart from
# "pre-identity, never owned" — both fall through to visible-to-all, but the write is intentional.
function api_projects_unclaim(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :uid)
    isempty(uid) && return 400, JSON3.write((; error="uid required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    proj_dir = joinpath(projects_dir(), uid)
    isdir(proj_dir) || return 404, JSON3.write((; error="Project not found"))
    meta_file = joinpath(proj_dir, "project.json")
    profile = active_profile_name()
    try
        raw = read_ccid_raw(meta_file)
        owners = String[string(x) for x in get(raw, "owners", Any[]) if !isempty(string(x))]
        raw["owners"] = filter(o -> o != profile, owners)
        write_json_atomic(meta_file, raw)
        return 200, JSON3.write((; ok=true, uid, owners=raw["owners"]))
    catch e
        return 500, JSON3.write((; error="Failed to update project owners: " * sprint(showerror, e)))
    end
end

# POST /api/projects/share  { uid }  → { ok, owners }
# Clear every owner, so the project is visible to every profile — the state a pre-identity project
# and a `shared: true` create are in. Idempotent. Like unclaim, it writes an explicit `[]` rather
# than deleting the key. Claim turns it back into an owned project.
# Only the SOLE owner may share (403 otherwise): claim adds you to anyone's project, so "any owner"
# would let claim → share → claim take a project over. Profiles have no password, so this stops
# accidents, not someone who switches profile.
function api_projects_share(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :uid)
    isempty(uid) && return 400, JSON3.write((; error="uid required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    proj_dir = joinpath(projects_dir(), uid)
    isdir(proj_dir) || return 404, JSON3.write((; error="Project not found"))
    meta_file = joinpath(proj_dir, "project.json")
    try
        raw = read_ccid_raw(meta_file)
        owners = String[string(x) for x in get(raw, "owners", Any[]) if !isempty(string(x))]
        isempty(owners) && return 200, JSON3.write((; ok=true, uid, owners))
        owners == [active_profile_name()] ||
            return 403, JSON3.write((; error="Only the project's sole owner can share it"))
        raw["owners"] = String[]
        write_json_atomic(meta_file, raw)
        return 200, JSON3.write((; ok=true, uid, owners=raw["owners"]))
    catch e
        return 500, JSON3.write((; error="Failed to update project owners: " * sprint(showerror, e)))
    end
end

function api_projects_rename(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid  = _wstr(body, :uid)
    name = String(strip(_wstr(body, :name)))
    isempty(uid)  && return 400, JSON3.write((; error="uid required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    isempty(name) && return 400, JSON3.write((; error="name required"))
    proj_dir = joinpath(projects_dir(), uid)
    isdir(proj_dir) || return 404, JSON3.write((; error="Project not found"))

    meta_file = joinpath(proj_dir, "project.json")
    try
        raw = read_ccid_raw(meta_file)
        raw["name"] = name
        write_json_atomic(meta_file, raw)
    catch
        return 500, JSON3.write((; error="Failed to write project metadata"))
    end
    200, JSON3.write((; ok=true, name))
end

# delete → permanently remove a project directory from disk. Body {uid}. The frontend guards against
# deleting the currently-open project. `discard!` (app/src/discard.jl) moves the tree aside instantly,
# so the project is gone from the list the moment this returns; the rm runs in the background.
# Destructive + irreversible.
function api_projects_delete(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :uid)
    isempty(uid) && return 400, JSON3.write((; error="uid required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    proj_dir = joinpath(projects_dir(), uid)
    isdir(proj_dir) || return 404, JSON3.write((; error="Project not found"))
    try
        discard!(proj_dir)
    catch e
        return 500, JSON3.write((; error="Failed to delete project: " * sprint(showerror, e)))
    end
    200, JSON3.write((; ok=true, uid))
end

