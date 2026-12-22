# ── Bidirectional context — Part 2 (share-in) captures ─────────────────────────
# `docs/todo/BIDIR_CONTEXT_PLAN.md` Part 2. A CAPTURE is what the user shows Claude: a frozen
# viewer frame (this PR — `surface: "viewer_frame"`) with an annotation overlay drawn on top,
# addressed by project / image / t / z / extent so the MCP side never has to ask "which image".
# UI, plot and slab surfaces (`"ui"`, `"plot"`, `"viewer_slab"`) share the same envelope and are
# added by PR #5 / PR #6.
#
# Storage. Per-project `<proj>/captures/<captureId>/{meta.json, frame.png}`, one dir per capture.
# No mutate; the only delete is the user's (Kiwi's per-row × and "Clear all captures"). Matches the
# notebook-registry / movies-registry pattern —
# a directory listing IS the truth (Decision 6 in the movies plan), and a corrupt `meta.json`
# is skipped rather than taking the list down.
#
# MCP surface (`mcp/cecelia_mcp/server.py`): `get_capture(captureId)` reads one full envelope;
# `get_recent_captures(projectUid, limit)` lists newest-first. The write route is called from
# the FRONTEND only (Share button in the pop-out viewer) — the MCP client never authors a
# capture, so `POST /api/viewer/capture` is deliberately NOT on `ALLOWED_ROUTES`.
using Base64
using Dates

_captures_dir_for_project(uid::AbstractString) = joinpath(projects_dir(), uid, "captures")

# ── Capture id ────────────────────────────────────────────────────────────────
# Short, sortable, no filesystem-hostile chars. Format: `cap-<yyyymmddThhmmss>-<6 hex>`. The
# timestamp gives newest-first ordering by name alone (no sidecar sort key), and the hex tail
# makes a race between two captures in the same second impossible in practice. `T` separator +
# no colons so it's Windows-safe (same rule as viewer screenshots).
const _CAPTURE_ID_RE = r"^cap-[0-9]{8}T[0-9]{6}-[0-9a-f]{6}$"
function _new_capture_id()::String
    ts = Dates.format(Dates.now(), dateformat"yyyymmddTHHMMSS")
    tail = bytes2hex(rand(UInt8, 3))
    string("cap-", ts, "-", tail)
end
_valid_capture_id(id::AbstractString)::Bool = !isnothing(match(_CAPTURE_ID_RE, String(id)))

# ── Payload shaping ───────────────────────────────────────────────────────────
# The envelope the plan defines (Part 2 → "Captured payload shape"). We validate the small set of
# structural fields we can and pass the rest through — the caller (frontend) is the one place
# that assembles a shape from its own state, and a strict schema here would need updating
# every time the frontend adds a field. Anything unknown at read time is ignored by Claude.
# `agent_run`: the evidence an unattended agent run looked at, written by its harness into the SOURCE
# project's run record (docs/todo/AGENT_RUN_REVIEW_PLAN.md Decision 6). Not something the user
# shared, so the list route leaves it out unless asked for and "Clear all captures" keeps it.
const _AGENT_RUN_SURFACE = "agent_run"
const _CAPTURE_SURFACES = Set(["viewer_frame", "viewer_slab", "ui", "plot", _AGENT_RUN_SURFACE])
const _CAPTURE_OVERLAY_KINDS = Set(["rect", "poly", "stroke", "circle", "arrow"])
# CVD-safe palette locked 2026-09-19 (see `frontend/src/utils/overlayCompose.ts`). Safelisted so
# a tampered payload can't smuggle arbitrary CSS through; unknown names are DROPPED (the frontend
# resolver then falls back to `white`), not stored — a value that would render is a value the
# canvas already treats as legitimate.
const _CAPTURE_OVERLAY_COLORS = Set(["magenta", "cyan", "yellow", "white", "black"])
# Stroke thickness preset. Named strings (not raw pixels) so a single value renders consistently
# across capture resolutions — the frontend composite (`overlayCompose.ts::STROKE_WIDTH_SCALES`)
# multiplies each preset against the auto width. Absent ⇒ `medium` at render time (matches every
# capture written before this field existed). Same safelist discipline as `_CAPTURE_OVERLAY_COLORS`.
const _CAPTURE_OVERLAY_STROKE_WIDTHS = Set(["thin", "medium", "thick"])

# The PNG can be a base64 data URL (`data:image/png;base64,...`) or bare base64 bytes. We accept
# both and store the raw bytes on disk so downstream readers don't repeat the prefix strip. Cap
# at 8 MiB — a viewer frame is well under that (a 2048×2048 8-bit-RGBA compresses to <2 MiB),
# and a runaway browser upload should be rejected, not silently written to the project.
const _CAPTURE_PNG_MAX_BYTES = 8 * 1024 * 1024

# Free-text notes cap. 2 KB fits a couple of paragraphs — the notes field is a context line, not a
# lab log. Anything longer belongs on the Blackboard entry the user should attach the capture to.
const _CAPTURE_NOTES_MAX_BYTES = 2048
_clean_notes(v) = begin
    v isa AbstractString || return ""
    s = strip(String(v))
    isempty(s) && return ""
    sizeof(s) > _CAPTURE_NOTES_MAX_BYTES ? String(first(s, _CAPTURE_NOTES_MAX_BYTES)) : String(s)
end

# Strip an optional data-URL prefix, decode base64. Returns `nothing` on any failure — the caller
# turns that into a 400 rather than surfacing decode internals to the client.
function _decode_capture_png(raw)::Union{Vector{UInt8},Nothing}
    raw isa AbstractString || return nothing
    s = String(raw)
    isempty(s) && return nothing
    payload = startswith(s, "data:") ? (i = findfirst(',', s); isnothing(i) ? "" : String(SubString(s, i+1))) : s
    isempty(payload) && return nothing
    try
        bytes = Base64.base64decode(payload)
        length(bytes) > _CAPTURE_PNG_MAX_BYTES && return nothing
        # PNG magic: 89 50 4E 47 0D 0A 1A 0A — reject anything that isn't a PNG so a stray JPEG
        # or empty buffer surfaces as 400 rather than sitting broken in the project.
        length(bytes) >= 8 &&
            bytes[1] == 0x89 && bytes[2] == 0x50 && bytes[3] == 0x4E && bytes[4] == 0x47 || return nothing
        bytes
    catch
        nothing
    end
end

# Coerce a `Union{Nothing, JSON3.Object, Dict}` field into a plain `Dict{String,Any}`.
_capture_dict(v)::Dict{String,Any} =
    v isa AbstractDict ? Dict{String,Any}(String(k) => x for (k, x) in v) : Dict{String,Any}()
_capture_vec(v)::Vector{Any} =
    v isa AbstractVector ? Any[x for x in v] : Any[]

# One overlay mark. `kind` is validated; `geom` is a bag of numbers/strings the caller assembled
# in the same coord system as the frame (payload-relative 0..1, `viewerScreenshot.ts` shape) —
# we don't second-guess it because the renderer on the far side is what actually consumes it.
function _clean_overlay_mark(m)::Union{Dict{String,Any},Nothing}
    m isa AbstractDict || return nothing
    kind = String(get(m, "kind", get(m, :kind, "")))
    kind in _CAPTURE_OVERLAY_KINDS || return nothing
    out = Dict{String,Any}("kind" => kind)
    for k in ("geom", "label")
        v = get(m, k, get(m, Symbol(k), nothing))
        v === nothing || (out[k] = v)
    end
    # Colour name — safelisted against `_CAPTURE_OVERLAY_COLORS`. An unknown name is silently
    # dropped so the mark still stores + renders (frontend resolves the absent field to `white`);
    # a nil-payload capture never gains a stray CSS value it didn't send. Symbol lookup first
    # because the body arrives as a `JSON3.Object` (native `Symbol` keys); the String fallback
    # covers a caller that hands over a plain `Dict{String,Any}`.
    color_v = get(m, :color, get(m, "color", nothing))
    if color_v isa AbstractString
        c = String(color_v)
        c in _CAPTURE_OVERLAY_COLORS && (out["color"] = c)
    end
    # Stroke thickness — same safelist discipline as `color`. Unknown / absent ⇒ dropped, and the
    # frontend renderer falls back to `medium` (the previous fixed behaviour) so the mark still
    # composes rather than crashes the read path.
    sw_v = get(m, :strokeWidth, get(m, "strokeWidth", nothing))
    if sw_v isa AbstractString
        sw = String(sw_v)
        sw in _CAPTURE_OVERLAY_STROKE_WIDTHS && (out["strokeWidth"] = sw)
    end
    # Rotation in degrees, clockwise, around the mark's centroid. Bounded to [-360, 360] so a
    # tampered payload can't stuff a value that overflows a downstream renderer; absent / non-
    # numeric ⇒ dropped, which the frontend treats as 0 (un-rotated). Zero is kept off the wire
    # to keep older captures' envelopes byte-identical after a re-save round-trip.
    rot_v = get(m, :rotate, get(m, "rotate", nothing))
    if rot_v isa Real
        rot = Float64(rot_v)
        if isfinite(rot) && -360.0 <= rot <= 360.0 && rot != 0.0
            out["rotate"] = rot
        end
    end
    out
end
_clean_overlay(raw)::Vector{Dict{String,Any}} =
    filter(!isnothing, [_clean_overlay_mark(m) for m in _capture_vec(raw)])

# One entry in a `panels[]` payload — the structured half of a canvas Share (multi-panel plot
# capture). Everything except `panelId` is passed through as-is; each panel's exact `plotRef` /
# `dataSlice` shape is decided by the module page that authored it (behaviourAnalysis today,
# others tomorrow), and pinning a schema here would force server churn every time a page adds
# a field Claude never had to interpret. The MCP reader hands the whole panel back to Claude,
# who reads it as a bag of keys.
#
# Validated fields:
#   panelId  — required, coerced to a short string (the same id the compositor tagged the
#              panel's slot with, so a downstream renderer can line up a mark to its panel).
#   position — required, `{x, y, w, h}` in the composite's OWN CSS-px frame (relative to the
#              composite's top-left, NOT the workspace) so a reader knows where each panel sits
#              in the shared PNG without reproducing the compositor's math.
# The rest (`plotRef`, `dataSlice`, anything else) rides through untouched.
function _clean_panel(p)::Union{Dict{String,Any},Nothing}
    p isa AbstractDict || return nothing
    panel_id_v = get(p, :panelId, get(p, "panelId", nothing))
    panel_id = panel_id_v === nothing ? "" : String(panel_id_v)
    isempty(panel_id) && return nothing
    pos_v = get(p, :position, get(p, "position", nothing))
    pos_v isa AbstractDict || return nothing
    # Coerce numeric fields; a non-numeric position is a bug in the caller, not a shape we store.
    xf(k) = let v = get(pos_v, Symbol(k), get(pos_v, k, nothing))
        v isa Real ? Float64(v) : nothing
    end
    x, y, w, h = xf("x"), xf("y"), xf("w"), xf("h")
    (x === nothing || y === nothing || w === nothing || h === nothing) && return nothing
    out = Dict{String,Any}(
        "panelId"  => panel_id,
        "position" => Dict{String,Any}("x"=>x, "y"=>y, "w"=>w, "h"=>h),
    )
    for k in ("plotRef", "dataSlice")
        v = get(p, Symbol(k), get(p, k, nothing))
        v === nothing || (out[k] = v)
    end
    out
end
_clean_panels(raw)::Vector{Dict{String,Any}} =
    filter(!isnothing, [_clean_panel(p) for p in _capture_vec(raw)])

# The envelope written to `meta.json`. Everything except `captureId` / `createdAt` / `frames` comes
# from the request; the frame PNG is written separately as `frame.png` and the meta records the
# byte count only (so a diff shows a real change, not a re-encoded but equivalent blob).
function _build_capture_envelope(body::AbstractDict, id::String, ts::String,
                                  png_bytes::Vector{UInt8})::Dict{String,Any}
    surface = String(get(body, :surface, "viewer_frame"))
    surface in _CAPTURE_SURFACES || (surface = "viewer_frame")
    envelope = Dict{String,Any}(
        "captureId"       => id,
        "createdAt"       => ts,
        "surface"         => surface,
        "address"         => _capture_dict(get(body, :address, nothing)),
        # `frames` is the plan's shape ({png, overlayLayers?}) — this PR emits ONE frame; slabs
        # (PR #6) push additional entries in the same array. The `png` field is the RELATIVE
        # filename inside the capture dir (`frame.png`), not the bytes — bytes live on disk.
        "frames"          => Any[Dict{String,Any}("png" => "frame.png", "bytes" => length(png_bytes))],
        "overlay"          => _clean_overlay(get(body, :overlay, nothing)),
        "viewStateSnapshot" => get(body, :viewStateSnapshot, nothing),
        "viewerPropsRef"    => get(body, :viewerPropsRef, nothing),
        # Landscape at share-time (BIDIR PR #6, Decision 14): a cheap tile-level semantic map the
        # frontend computes over the shown frame's pixels. Attached ONLY when the user has the
        # overlay toggled on; snapshotting it here means `get_capture(id)` returns pixels + marks +
        # view state + landscape in ONE call, and the map stays with the capture past the 1-hour
        # in-memory TTL of `landscape_api.jl`'s live-view bag. Passed through verbatim — the
        # frontend is the authoritative computer; a schema drift is a bug better caught in one
        # place (`utils/landscape.ts` tests) than in a per-field guard here.
        "landscape"         => get(body, :landscape, nothing),
        # Free-text notes the user typed on DrawSurface (BIDIR follow-up 2026-09-20). Session-wide
        # context that travels alongside the pixels + marks — replaces the earlier per-mark `label`
        # inputs. Trimmed + length-capped (2 KB), then passed through verbatim. Nothing here is
        # user-input-executed, so we keep prose intact rather than sanitising HTML — a downstream
        # reader treats it as untrusted text.
        "notes"             => _clean_notes(get(body, :notes, nothing)),
    )
    # Multi-panel plot capture (canvas Share). Additive; absent for viewer / single-plot / UI
    # surfaces. A malformed entry is silently dropped rather than 400'd — one bad panel should
    # not kill the whole capture; the composite PNG still ships and Claude gracefully degrades to
    # "N panels total but I only know the shape of some" from the surviving entries.
    panels = _clean_panels(get(body, :panels, nothing))
    isempty(panels) || (envelope["panels"] = panels)
    # Workspace origin: `{x, y}` in workspace CSS px. When a "zoom to source" restores the panels
    # underneath a capture, positions get shifted back by this so they land at the SAME workspace
    # pixels the user was looking at when they shared. Absent = restore falls back to composite
    # coordinates (a tight cluster near the top-left) — the pre-workspaceOrigin capture shape.
    wo_v = get(body, :workspaceOrigin, nothing)
    if wo_v isa AbstractDict
        xf(k) = let v = get(wo_v, Symbol(k), get(wo_v, k, nothing))
            v isa Real ? Float64(v) : nothing
        end
        xw, yw = xf("x"), xf("y")
        if xw !== nothing && yw !== nothing
            envelope["workspaceOrigin"] = Dict{String,Any}("x"=>xw, "y"=>yw)
        end
    end
    # Re-annotation lineage (Kiwi PR B): a capture created by drawing MORE marks on top of a
    # frozen frame carries the previous capture's id so the two can be linked in the Kiwi list
    # ("this refines cap-…"). Additive; validated only for shape (a real capture id string). An
    # unknown / malformed value is dropped — an unlinked capture is fine, a lie is not.
    prev = get(body, :previousCaptureId, nothing)
    if prev isa AbstractString && _valid_capture_id(String(prev))
        envelope["previousCaptureId"] = String(prev)
    end
    envelope
end

# The one capture writer: `<proj>/captures/<captureId>/{frame.png, meta.json}`, both atomic. `body` is
# the request shape `_build_capture_envelope` reads (Symbol keys). Used by the capture route and by the
# Blackboard status route when it keeps a thread's Workbench figures (`_keep_thread_figures!`).
function _write_capture!(uid::AbstractString, body::AbstractDict, png_bytes::Vector{UInt8})
    id  = _new_capture_id()
    ts  = string(Dates.now())
    dir = joinpath(_captures_dir_for_project(uid), id)
    mkpath(dir)
    envelope = _build_capture_envelope(body, id, ts, png_bytes)
    write_atomic(joinpath(dir, "frame.png")) do io
        write(io, png_bytes)
    end
    write_json_atomic(joinpath(dir, "meta.json"), envelope)
    id, dir, envelope
end

# ── Handlers ──────────────────────────────────────────────────────────────────

"""
    POST /api/viewer/capture

Body: `{ projectUid, surface?, address, frames:[{png:<dataURL|base64>}], overlay?, viewStateSnapshot?, viewerPropsRef?, landscape?, notes?, noPush? }`
Reply: `{ ok:true, captureId, path, push }`

Writes `<proj>/captures/<captureId>/{meta.json, frame.png}` atomically (via `write_json_atomic` +
`write_atomic`). Rejects a missing/unknown project (404), a missing project uid (400), an
unreadable PNG (400).

`noPush=true` suppresses `push_capture_notification` so the paired Claude Code session does not
receive an inbox notification for this capture (the overlay's Send-to-paired toggle is off, see
`docs/todo/KIWI_CAPTURE_AND_BLACKBOARD_PLAN.md` Decision 5). The reply's `push` field is then
`"not_requested"` — treated by the frontend the same as `"fallback"` / `"not_paired"` (anything
other than `"sent"` takes the clipboard path); the frontend can additionally choose to skip the
clipboard announcement when it was the one that asked for suppression.
"""
function api_viewer_capture(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :projectUid)
    isempty(uid) && return 400, JSON3.write((; error = "projectUid required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error = "Project not found"))

    frames = get(body, :frames, nothing)
    frames isa AbstractVector && !isempty(frames) ||
        return 400, JSON3.write((; error = "frames required (a non-empty list; frame 1 must carry a PNG)"))
    first_frame = first(frames)
    first_frame isa AbstractDict ||
        return 400, JSON3.write((; error = "frames[0] must be an object"))
    png_bytes = _decode_capture_png(get(first_frame, :png, nothing))
    isnothing(png_bytes) &&
        return 400, JSON3.write((; error = "frames[0].png must be a PNG (data URL or base64, ≤ 8 MiB)"))

    id, dir, envelope = _write_capture!(uid, body, png_bytes)

    # BIDIR PR #2: try to push a plain-text notification to the paired Claude Code session
    # over its inbox socket. Any failure ⇒ `:fallback`, and the frontend keeps the existing
    # clipboard/toast path — a broken push never blocks a share. `:not_paired` is the normal
    # unpaired case; the frontend renders it the same as `:fallback` today (both mean "no
    # push happened"). The address here is the same envelope dict the meta.json carries; the
    # writer picks the fields it needs (surface / imageUid / t / z).
    # `noPush` (KIWI_CAPTURE_AND_BLACKBOARD_PLAN Decision 5) suppresses the push entirely; the
    # outcome reported is a new `:not_requested` so a reader can distinguish "we chose not to"
    # from "we tried and no one was there".
    push_outcome = if get(body, :noPush, false) === true
        :not_requested
    else
        outcome, _msg = push_capture_notification(uid, id, get(envelope, "address", nothing),
                                                   String(get(envelope, "notes", "")))
        outcome
    end

    # Nudge any open Kiwi (this window OR another Cecelia session on this project) to refresh its
    # Recent-captures list. Symmetric with delete/clear — both surfaces should reflect a WRITE the
    # same way they reflect a delete. Kiwi PR B (re-annotate) needs this so a follow-up capture
    # from CaptureViewSurface shows up in the list without a page reload.
    broadcast_ws(Dict{String,Any}(
        "type" => "captures:changed", "projectUid" => uid,
    ))

    200, JSON3.write((; ok = true, captureId = id, path = dir, push = String(push_outcome)))
end

"""
    GET /api/viewer/captures?projectUid=…&limit=N[&surface=S]

Reply: `{ items: [{ captureId, createdAt, surface, address }, …] }`, newest-first, capped. Without
`surface`, every capture the user shared — `agent_run` evidence is left out; with it, only that
surface.
Skips a corrupt `meta.json` (never takes the list down for it — captures are additive decoration
on top of a project, not core data).
"""
const _CAPTURES_LIST_DEFAULT_LIMIT = 10
const _CAPTURES_LIST_MAX_LIMIT     = 100
function api_viewer_captures_list(req::HTTP.Request)
    query = HTTP.queryparams(HTTP.URI(req.target))
    uid = get(query, "projectUid", "")
    isempty(uid) && return 400, JSON3.write((; error = "projectUid required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error = "Project not found"))
    limit = try
        clamp(parse(Int, get(query, "limit", string(_CAPTURES_LIST_DEFAULT_LIMIT))), 1, _CAPTURES_LIST_MAX_LIMIT)
    catch
        _CAPTURES_LIST_DEFAULT_LIMIT
    end

    want_surface = get(query, "surface", "")
    dir = _captures_dir_for_project(uid)
    isdir(dir) || return 200, JSON3.write((; items = Any[]))

    # Newest-first by name — the id encodes a sortable timestamp so a name sort is a time sort
    # (see `_new_capture_id`). Cheaper than opening each `meta.json` just to read `createdAt`.
    entries = sort!(String[e for e in readdir(dir) if _valid_capture_id(e)], rev = true)
    items = Any[]
    for id in entries
        length(items) >= limit && break
        meta_path = joinpath(dir, id, "meta.json")
        isfile(meta_path) || continue
        try
            meta = JSON3.read(read(meta_path, String))
            surface = String(get(meta, :surface, ""))
            (isempty(want_surface) ? surface == _AGENT_RUN_SURFACE : surface != want_surface) && continue
            row = Dict{String,Any}(
                "captureId" => String(get(meta, :captureId, id)),
                "createdAt" => String(get(meta, :createdAt, "")),
                "surface"   => surface,
                "address"   => _capture_dict(get(meta, :address, nothing)),
            )
            prev = get(meta, :previousCaptureId, nothing)
            prev isa AbstractString && (row["previousCaptureId"] = String(prev))
            # Multi-panel plot capture: surface the panel COUNT on the list row so Kiwi can render
            # "3 panels" without fetching each envelope. The full `panels[]` shape stays in the
            # detail read; the count is enough for the list glance.
            panels = get(meta, :panels, nothing)
            panels isa AbstractVector && !isempty(panels) &&
                (row["panelCount"] = length(panels))
            push!(items, row)
        catch e
            @warn "Skipping unreadable capture meta" path = meta_path exception = e
        end
    end
    200, JSON3.write((; items = items))
end

"""
    GET /api/viewer/capture?projectUid=…&captureId=…

Reply: `{ capture: <envelope>, frame: "<data URL>" }`. The frame is inlined as a data URL
because the MCP client returns it as a single-shot image content block; a separate binary
fetch would double the round-trip for no gain.
"""
function api_viewer_capture_get(req::HTTP.Request)
    query = HTTP.queryparams(HTTP.URI(req.target))
    uid = get(query, "projectUid", "")
    id  = get(query, "captureId", "")
    isempty(uid) && return 400, JSON3.write((; error = "projectUid required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    isempty(id)  && return 400, JSON3.write((; error = "captureId required"))
    _valid_capture_id(id) || return 400, JSON3.write((; error = "Invalid captureId"))
    dir = joinpath(_captures_dir_for_project(uid), id)
    meta_path = joinpath(dir, "meta.json")
    isfile(meta_path) || return 404, JSON3.write((; error = "Capture not found"))

    envelope = try
        JSON3.read(read(meta_path, String), Dict{String,Any})
    catch
        return 500, JSON3.write((; error = "Capture meta unreadable"))
    end
    png_path = joinpath(dir, "frame.png")
    frame = if isfile(png_path)
        string("data:image/png;base64,", Base64.base64encode(read(png_path)))
    else
        ""
    end
    200, JSON3.write((; capture = envelope, frame = frame))
end

"""
    POST /api/viewer/capture/delete

Body: `{projectUid, captureId}`. User-driven single-capture delete from Kiwi
(docs/todo/KIWI_PLAN.md — post-PR #3 follow-up). Removes `<proj>/captures/<captureId>/`
recursively. Idempotent: missing captureId returns 200 `deleted:false`.

Why this endpoint exists at all: BIDIR_CONTEXT_PLAN.md ruled out a delete tool on the
*MCP surface* (additive-write discipline for assistant-authored writes). This is different —
a user driving the frontend can prune their own capture directory the way they can prune a
notebook or a movie. Same shape as `POST /api/notebooks/delete`.

The captureId regex + directory containment check keep this from turning into a "delete an
arbitrary path" surface: `_valid_capture_id` rejects anything that isn't `cap-…`, and the
joinpath is anchored under `_captures_dir_for_project(uid)`, so a `..` in a payload gets
regex-rejected before it can escape the tree.
"""
function api_viewer_capture_delete(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :projectUid)
    id  = _wstr(body, :captureId)
    isempty(uid) && return 400, JSON3.write((; error = "projectUid required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    isempty(id)  && return 400, JSON3.write((; error = "captureId required"))
    _valid_capture_id(id) || return 400, JSON3.write((; error = "Invalid captureId"))
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error = "Project not found"))

    dir = joinpath(_captures_dir_for_project(uid), id)
    existed = isdir(dir)
    existed && rm(dir; recursive = true, force = true)
    # Broadcast so any open Kiwi in another window (or a second Cecelia session on this
    # project) drops the row from its recent-captures list without a manual refresh.
    broadcast_ws(Dict{String,Any}(
        "type" => "captures:changed", "projectUid" => uid,
    ))
    200, JSON3.write((; ok = true, deleted = existed))
end

# A capture dir's `surface`; "" when its meta is missing or unreadable.
function _capture_surface(dir::AbstractString)::String
    p = joinpath(dir, "meta.json")
    isfile(p) || return ""
    try
        String(get(JSON3.read(read(p, String)), :surface, ""))
    catch
        ""
    end
end

"""
    POST /api/viewer/captures/clear

Body: `{projectUid}`. User-driven bulk delete — the "Clear all captures" button in Kiwi.
Removes every `cap-…` subdir under `<proj>/captures/` except `agent_run` evidence (a run record's
pictures, not the user's shares — the list Kiwi clears never showed them). Skips non-matching
entries so a stray file or a future format lives on. Returns the count so the UI can report
"cleared 42".
"""
function api_viewer_captures_clear(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid = _wstr(body, :projectUid)
    isempty(uid) && return 400, JSON3.write((; error = "projectUid required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error = "Project not found"))

    dir = _captures_dir_for_project(uid)
    cleared = 0
    if isdir(dir)
        for name in readdir(dir)
            _valid_capture_id(name) || continue
            entry = joinpath(dir, name)
            isdir(entry) || continue
            _capture_surface(entry) == _AGENT_RUN_SURFACE && continue
            try
                rm(entry; recursive = true, force = true)
                cleared += 1
            catch e
                @warn "captures/clear: rm failed" path = entry exception = e
            end
        end
    end
    broadcast_ws(Dict{String,Any}(
        "type" => "captures:changed", "projectUid" => uid,
    ))
    200, JSON3.write((; ok = true, cleared = cleared))
end
