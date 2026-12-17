# Notes on a canvas plot ("stickies", docs/todo/WORKBENCH_PLAN.md → Step 3).
#
# A note is a Blackboard entry like any other, with a `plotNote` meta key (`{plotId?, unitId?, setUid?}`,
# carried through every other write by `_BB_PASSTHROUGH_KEYS`) and, when it names a panel, a Kiwi `plot`
# ref. It anchors to a panel (`plotId` = the panel's persist key, `<canvasKey>:<panelId>`) or to an agent
# unit (`unitId` + `setUid`), so the agent can note a unit it just added before any page placed it.
# Written by `POST /api/blackboard/plot-note`, which checks the anchor exists, caps the text and refuses an
# exact duplicate; read by `GET /api/blackboard/plot-notes`. Only the user changes a note's status
# (`api_blackboard_status`): the agent writes notes, it never resolves one.

const _PLOT_NOTE_MAX_CHARS = 140

"""
    plot_note_anchor(plot_id) -> Union{Nothing,NamedTuple}

Split a panel's persist key `<canvasKey>:<panelId>` into `(canvasKey, panelId, obj)`, where `obj` is the
key's object segment (the set or image whose `moduleCanvases.json` holds the canvas, as `objectOf` in
`frontend/src/stores/canvasPanels.ts`). `nothing` for a key of another shape.
"""
function plot_note_anchor(plot_id::AbstractString)
    m = match(r"^(.+):(\d+)$", plot_id)
    m === nothing && return nothing
    ck = String(m.captures[1])
    parts = split(ck, ':')
    length(parts) >= 3 && Cecelia.valid_uid(parts[3]) || return nothing
    (canvasKey = ck, panelId = parse(Int, m.captures[2]), obj = String(parts[3]))
end

# Is panel `panelId` in canvas `canvasKey` as last saved (`1/{obj}/moduleCanvases.json`)?
function _plot_panel_saved(uid::AbstractString, a)
    f = joinpath(obj_meta_dir(joinpath(projects_dir(), uid), a.obj), "moduleCanvases.json")
    isfile(f) || return false
    d = try JSON3.read(read(f, String)) catch; return false end
    entries = get(d, :entries, nothing)
    entries isa AbstractDict || return false
    e = get(entries, Symbol(a.canvasKey), nothing)
    e isa AbstractDict || return false
    panels = get(e, :panels, nothing)
    panels isa AbstractVector || return false
    any(p -> p isa AbstractDict && get(p, :id, nothing) == a.panelId, panels)
end

_plot_note_of(meta) = (n = get(meta, "plotNote", nothing); n isa AbstractDict ? n : nothing)

# Every plot note in the project, newest first.
function _plot_notes(uid::AbstractString)
    dir = _blackboard_dir_for_project(uid)
    isdir(dir) || return Any[]
    out = Any[]
    for id in sort!(String[e for e in readdir(dir) if _valid_bb_entry_id(e)], rev = true)
        meta = _read_bb_meta(uid, id)
        meta === nothing && continue
        n = _plot_note_of(meta)
        n === nothing && continue
        row = Dict{String,Any}("entryId" => id, "text" => String(get(meta, "title", "")),
                               "status" => _status_from_meta(meta),
                               "createdAt" => String(get(meta, "createdAt", "")))
        for k in ("plotId", "unitId", "setUid")
            v = get(n, k, nothing)
            v isa AbstractString && !isempty(v) && (row[k] = v)
        end
        by = _by_from_meta(meta, "createdBy")
        by === nothing || (row["createdBy"] = by)
        push!(out, row)
    end
    out
end

"""
    POST /api/blackboard/plot-note

Body: `{ projectUid, text, plotId?, unitId?, setUid? }` → `{ ok:true, entryId }`.
A note on one canvas plot: `plotId` (a panel's persist key, which must be in its canvas as last saved) or
`unitId` + `setUid` (an agent unit on that set's canvases). Text 1–140 characters. Always `open`, stamped
`createdBy`. 409 for the same text already open on the same anchor; 422 for an anchor that does not exist.
"""
function api_blackboard_plot_note(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :projectUid)
    isempty(uid) && return 400, JSON3.write((; error = "projectUid required"))
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error = "Project not found"))
    text = String(strip(_wstr(body, :text)))
    isempty(text) && return 400, JSON3.write((; error = "text required"))
    length(text) > _PLOT_NOTE_MAX_CHARS &&
        return 400, JSON3.write((; error = "a note is at most $_PLOT_NOTE_MAX_CHARS characters (got $(length(text)))"))
    plot_id, unit_id, set_uid = _wstr(body, :plotId), _wstr(body, :unitId), _wstr(body, :setUid)
    isempty(plot_id) == isempty(unit_id) &&
        return 400, JSON3.write((; error = "name the plot: plotId (an open plot, list_open_plots) or unitId with setUid"))
    anchor = Dict{String,Any}()
    if !isempty(plot_id)
        a = plot_note_anchor(plot_id)
        a === nothing && return 422, JSON3.write((; error = "plotId \"$plot_id\" is not a canvas plot (<canvasKey>:<panelId>)"))
        _plot_panel_saved(uid, a) || return 422, JSON3.write((;
            error = "no plot \"$plot_id\" on that canvas (closed, or not saved yet: a unit you just added has its unitId)"))
        anchor["plotId"] = plot_id
    else
        r = _canvas_set(Dict{Symbol,Any}(:projectUid => uid, :setUid => set_uid))
        r[1] isa Integer && return r
        any(u -> string(get(u, :id, get(u, "id", ""))) == unit_id, read_workbench_units(r[3])) ||
            return 422, JSON3.write((; error = "no unit \"$unit_id\" on set \"$set_uid\" (add_to_canvas returns the ids)"))
        anchor["unitId"] = unit_id; anchor["setUid"] = set_uid
    end
    same = n -> get(n, "status", "") == "open" && get(n, "text", "") == text &&
                all(k -> get(n, k, nothing) == get(anchor, k, nothing), ("plotId", "unitId"))
    any(same, _plot_notes(uid)) && return 409, JSON3.write((; error = "that note is already open on this plot"))

    create = Dict{String,Any}("projectUid" => uid, "title" => text, "content" => text, "status" => "open")
    isempty(plot_id) || (create["kiwiRefs"] = Dict(
        JSON3.write([["kind", "plot"], ["plotId", plot_id]]) =>   # refKey (frontend utils/kiwiTurn.ts)
            Dict("ref" => Dict("kind" => "plot", "plotId" => plot_id), "label" => "plot",
                 "savedAt" => string(Dates.now()))))
    st, reply = api_blackboard_create(Vector{UInt8}(JSON3.write(create)))
    st == 200 || return st, reply
    id = String(JSON3.read(reply).entryId)
    _set_bb_meta_field!(uid, id, "plotNote", anchor)
    broadcast_ws(Dict{String,Any}("type" => "blackboard:changed", "projectUid" => uid))
    200, JSON3.write((; ok = true, entryId = id))
end

"""
    GET /api/blackboard/plot-notes?projectUid&prefix?

The project's plot notes, newest first: `{notes: [{entryId, text, status, plotId?, unitId?, setUid?,
createdBy?, createdAt}]}`. `prefix` keeps the notes whose `plotId` starts with it (a canvas key) or whose
`setUid` it names. Read by every canvas for its badges, and by the agent (`get_plot_notes`).
"""
function api_blackboard_plot_notes(req::HTTP.Request)
    q = HTTP.queryparams(HTTP.URI(req.target))
    uid = get(q, "projectUid", "")
    isempty(uid) && return 400, JSON3.write((; error = "projectUid required"))
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error = "Project not found"))
    prefix = get(q, "prefix", "")
    notes = _plot_notes(uid)
    isempty(prefix) || filter!(n -> startswith(get(n, "plotId", ""), prefix) || get(n, "setUid", "") == prefix, notes)
    200, JSON3.write((; notes))
end
