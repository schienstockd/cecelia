# ── WebSocket helpers ─────────────────────────────────────────────────────────

# Task events (log / status / progress / result) are keyed by taskId and BROADCAST to every connected
# client — not just the socket that launched the task. So a second GUI tab AND the read-only task
# console (api/task_console.jl) both get live progress; previously these went point-to-point to the
# launching socket, which is why the console (a separate client) showed chain runs — those already
# broadcast — but never a module task's progress. The `ws` arg is kept for call-site compatibility.
_broadcast_task(msg::NamedTuple) = broadcast_ws(Dict{String,Any}(String(k) => v for (k, v) in pairs(msg)))

ws_log(_ws, task_id, line)             = _broadcast_task((; type="task:log",      taskId=task_id, line=line))
# A cluster run's stage (HPC_PLAN Q4): "sync" | "queued" | "running" | "pull" | "" (over), + the job id.
ws_hpc(_ws, task_id, stage, job)       = _broadcast_task((; type="task:hpc", taskId=task_id, stage=stage, jobId=job))
# `image_uids` carries ALL images a task touched — for a set/combined task, `uid` is just the
# representative (first) member, so the frontend needs the full list to invalidate every member's plots
# (task-refresh; see docs/todo/TASK_DATA_REFRESH_PLAN.md). Defaults empty → single-image tasks fall back
# to `imageUid` on the frontend.
# `fun` carries the task fun_name so a WS observer (mcp/) can attribute a module-page run to a
# function for the 10-attempts pattern (chain nodes already carry `fn`; module tasks didn't).
# `pool` ATTRIBUTES the work to what governs it — scheduler tasks get theirs from the /api/tasks
# snapshot (cpu/gpu/io/hpc), but non-scheduler producers (batch movies, background jobs) never
# hit that snapshot, so they pass it here ("viewer" for a UI-serial viewer, "job" for jobs.jl work).
# Without it those show a BLANK pool in the task console. NOT a real scheduler pool (no slot budget) —
# purely a label so they read as intentional instead of floating unattributed. The frontend ignores
# both extra fields.
#
# THE rail's status sink — and therefore the one place a terminal outcome is banked for replay
# (`record_task_outcome!`, `app/src/tasks/task_outcomes.jl`; a no-op for queued/running). This frame is
# the only carrier of "how did it end" and it is droppable, so without the bank a client that missed it
# could never find out: the task console reported a whole successful batch as "outcome unseen", and the
# browser left the task pinned at `running`. Banking HERE rather than in the scheduler is what makes that
# true for every producer — background jobs and batch movies never enter the scheduler's registry at all.
# Emit a terminal frame from anywhere and it is recoverable; don't add a second bank.
# Every status frame carries the task's TIMES, so a client shows a real elapsed instead of counting from
# when it happened to see the task. `running` also NOTES the start on the rail — that's what covers the
# producers with no `TaskRecord` (background jobs, batch movies): their only announcement comes through
# here, and `note_task_started!` is first-write-wins, so a scheduler task that already stamped it in
# `_set_status!` reads back its own (earlier, exact) value rather than being overwritten by this one.
# `finishedAt` comes from the banked outcome row so the live frame and the replayable row cannot disagree
# about when the task ended.
# `started_at`/`finished_at` are for a frame this process did NOT produce — the detached task runner
# relaying one it stamped itself. Empty (the normal case) means "derive them here", exactly as before.
# They exist because re-deriving a relayed task's times is the elapsed-timer bug one process boundary
# out: a task the runner has been running for twenty minutes would be stamped as starting when the
# relay first saw it, and a restarted API server would restart every timer on reconnect. Seeding
# through `note_relayed_start!`: a different start from the runner is a restart reusing the id, which
# replaces the note (first-write-wins would hand the restart the old run's start).
"""
    _wstr(data, key, default = "") -> String

A string field off a WS message, treating an explicit JSON **null** as absent.

`String(get(data, :setUid, ""))` looks safe and is not: `get`'s default only fires when the key
is MISSING, and JSON3 parses `null` to `nothing`, so a client that sends `{"setUid": null}` reaches
`String(nothing)` — a `MethodError` that aborts the whole handler. It surfaced as
`WS message error — MethodError: no method matching String(::Nothing)` on a `task:run` from a canvas
whose panels legitimately have no set: the correction never ran and the only clue was a warn line.

Sending `null` for "I have no value" is ordinary JSON, and the boundary is where that has to be
absorbed — not in every caller, and not once per field.
"""
_wstr(data, key::Symbol, default::AbstractString = "") =
    (v = get(data, key, nothing); v === nothing ? String(default) : String(v))

# String-key variant — some handlers `JSON3.read(bytes, Dict{String,Any})` up front (viewer_api's
# view-state and pop-selection endpoints) rather than working directly with a JSON3.Object. The
# null-tolerance contract is identical; only the key type differs.
_wstr(data, key::AbstractString, default::AbstractString = "") =
    (v = get(data, key, nothing); v === nothing ? String(default) : String(v))

"""
    _wbool(data, key, default = false) -> Bool

Same shape as `_wstr` for a Bool field. `Bool(get(body, :dismissed, false))` has the same latent
bug: a client sending `{"dismissed": null}` reaches `Bool(nothing)` — MethodError. Missing key OR
JSON null both fall back to `default`; anything else is coerced through `Bool`.
"""
_wbool(data, key::Symbol, default::Bool = false)::Bool =
    (v = get(data, key, nothing); v === nothing ? default : Bool(v))
_wbool(data, key::AbstractString, default::Bool = false)::Bool =
    (v = get(data, key, nothing); v === nothing ? default : Bool(v))

"""
    _wstr_any(data, keys...; default = "") -> String

Try each key in turn; first non-nothing value → coerced to String. All missing / null → `default`.

Handles the String/Symbol fallback chain that some payloads carry
(`get(src, "valueName", get(src, :valueName, ""))`) without the crash a compound
`String(get(get))` throws on an outer null. Same null-tolerance contract as `_wstr` — the previous
sweep landed the single-key case; this closes the remaining nested-fallback holdouts.
"""
function _wstr_any(data, keys::Vararg{Union{Symbol,AbstractString}}; default::AbstractString = "")::String
    for k in keys
        v = get(data, k, nothing)
        v === nothing || return String(v)
    end
    String(default)
end

# `look` uses camelCase from the frontend but AbstractDict-safe lookups: try both String and
# Symbol keys before falling back. JSON3 yields Symbol keys but a hand-authored test may pass
# a Dict{String,Any}, and we want both to work.
_ov_look_str(cfg, k::AbstractString, dflt::AbstractString) = begin
    (cfg isa AbstractDict) || return String(dflt)
    v = get(cfg, k, nothing); v === nothing && (v = get(cfg, Symbol(k), nothing))
    v === nothing ? String(dflt) : String(v)
end
_ov_look_int(cfg, k::AbstractString, dflt::Int) = begin
    (cfg isa AbstractDict) || return dflt
    v = get(cfg, k, nothing); v === nothing && (v = get(cfg, Symbol(k), nothing))
    v isa Real ? Int(round(Float64(v))) : dflt
end

# Which segmentation an animation's overlays come from: the look's `popValueName`, else its legacy
# `valueName`, else the request's `mask` (the segmentation it draws — what the 3D batch and title card
# fall back to, `_config_pop_segmentation`), else `dflt`. Empty strings fall through.
function _ov_look_seg(cfg, dflt::AbstractString; mask::Union{Nothing,AbstractString} = nothing)
    for k in ("popValueName", "valueName")
        v = _ov_look_str(cfg, k, "")
        isempty(v) || return v
    end
    (mask === nothing || isempty(mask)) ? String(dflt) : String(mask)
end

# The one mask a keyframe animation draws (`nothing` = none). An animation has no compare grid, so
# 2+ `labelValueNames` mean nothing to it — and with no mask to hand `_ov_look_seg` the overlays would
# silently come from the image version instead of a segmentation. Refused rather than guessed.
function _keyframe_mask(label_vns)::Union{Nothing,String}
    (label_vns === nothing || isempty(label_vns)) && return nothing
    length(label_vns) == 1 ||
        throw(ArgumentError("an animation draws at most one mask — got $(length(label_vns)) labelValueNames"))
    String(only(label_vns))
end

# The one image version a keyframe animation renders (`""` = the default). Same reasoning as
# `_keyframe_mask`: an animation has no compare grid, so 2+ `valueNames` would silently render only
# the first. And it never draws legacy `branchValueNames` skeletons (skeletons ride in the look's
# `skeletons`), so a request naming any is refused rather than recorded without them.
function _keyframe_version(value_names, branch_vns)::String
    (branch_vns === nothing || isempty(branch_vns)) ||
        throw(ArgumentError("an animation draws skeletons from its look, not branchValueNames — got $(length(branch_vns))"))
    isempty(value_names) && return ""
    length(value_names) == 1 ||
        throw(ArgumentError("an animation renders one image version — got $(length(value_names)) valueNames"))
    String(only(value_names))
end

# The mask a keyframe request's `look` shows, for a request that names none at the top level (the
# viewer's 3D Record and the animation page send only the look). One mask, or `nothing`: the look's
# `labelValueNames` is what `viewerLook` writes from the viewer's mask picker, 0 or 1 long.
function _look_keyframe_mask(look)::Union{Nothing,@NamedTuple{name::String, contour::Int}}
    look isa AbstractDict || return nothing
    raw = _cfg_maybe(look, "labelValueNames")
    (raw isa AbstractVector && length(raw) == 1) || return nothing
    name = String(only(raw))
    isempty(name) ? nothing : (name = name, contour = _label_contour(look))
end

function ws_status(_ws, task_id, status, uid=""; image_uids=String[], fun="", pool="",
                   started_at=nothing, finished_at="")
    # `started_at` is passed only by a relay (the runner's stamp, authoritative even when ""); `nothing`
    # lets `record_task_outcome!` derive it from this process's own note.
    if string(status) == "running"
        seed = isnothing(started_at) ? nothing : parse_iso_utc(started_at)
        isnothing(seed) ? note_task_started!(task_id) : note_relayed_start!(task_id, seed)
    end
    row = record_task_outcome!(task_id, status;
                               image_uid=uid, image_uids=image_uids, fun=fun, pool=pool,
                               started_at=started_at, finished_at=finished_at)
    _broadcast_task((; type="task:status", taskId=task_id, status=status, imageUid=uid,
                       imageUids=image_uids, fun=fun, pool=pool,
                       startedAt  = isnothing(row) ? iso_utc(task_started_at(task_id)) : row.started_at,
                       finishedAt = isnothing(row) ? "" : row.finished_at))
end
ws_result(_ws, task_id, uid, meta)     = _broadcast_task((; type="task:result",    taskId=task_id, imageUid=uid, meta=meta))

ws_progress(_ws, task_id, fraction::Float64) =
    _broadcast_task((; type="task:progress", taskId=task_id, progress=clamp(fraction, 0.0, 1.0)))
ws_progress(ws, task_id, n::Int, total::Int) =
    ws_progress(ws, task_id, total > 0 ? n / total : 0.0)

# ── WS message dispatch ───────────────────────────────────────────────────────

function _to_str_dict(params)::Dict{String,Any}
    isnothing(params) && return Dict{String,Any}()
    params isa AbstractDict && return Dict{String,Any}(String(k) => v for (k, v) in params)
    Dict{String,Any}()
end

# The wire-facing verb every frame carries in its `type` field (`task:run`, `movie:record`, …). The
# dispatch used to compare a bare String against ~12 literals; a stray typo in the handler switch
# looked exactly like a client-side bug because the fallback branch was already `@warn "unknown"`.
# Parsing the string ONCE at the boundary and switching on the enum makes the shape of the protocol
# visible (`_WS_MSG_TYPE_STR` is the whole registry) and closes that class of typo — the compiler
# refuses `kind === WS_TASK_CANCLE`. `WS_UNKNOWN` is the parse's out-of-band value; the handler still
# treats it as log-and-drop, so wire-level behaviour is unchanged. Enforced by the WS-message-typing
# testset in `app/test/suite.jl`.
@enum WsMsgType begin
    WS_PING
    WS_TASK_RUN
    WS_TASK_RESTART
    WS_TASK_CANCEL
    WS_MOVIE_BATCH
    WS_MOVIE_RECORD
    WS_CHAIN_RUN
    WS_CHAIN_CANCEL
    WS_CHAIN_CONTINUE
    WS_MAINT_RUN
    WS_MAINT_CANCEL
    WS_PROJ_EXPORT
    WS_PROJ_IMPORT
    WS_VIEWER_HELLO
    WS_UNKNOWN
end

const _WS_MSG_TYPE_STR = Dict{WsMsgType,String}(
    WS_PING         => "ping",
    WS_TASK_RUN     => "task:run",
    WS_TASK_RESTART => "task:restart",
    WS_TASK_CANCEL  => "task:cancel",
    WS_MOVIE_BATCH  => "movie:batch",
    WS_MOVIE_RECORD => "movie:record",
    WS_CHAIN_RUN    => "chain:run",
    WS_CHAIN_CANCEL => "chain:cancel",
    WS_CHAIN_CONTINUE => "chain:continue",
    WS_MAINT_RUN    => "maintenance:run",
    WS_MAINT_CANCEL => "maintenance:cancel",
    WS_PROJ_EXPORT  => "project:export",
    WS_PROJ_IMPORT  => "project:import",
    WS_VIEWER_HELLO => "viewer:hello",
    WS_UNKNOWN      => "unknown",
)
const _WS_MSG_TYPE_PARSE = Dict{String,WsMsgType}(
    v => k for (k, v) in _WS_MSG_TYPE_STR if k != WS_UNKNOWN)
Base.string(t::WsMsgType) = _WS_MSG_TYPE_STR[t]
Base.print(io::IO, t::WsMsgType) = print(io, string(t))

# A malformed WS frame from a client is not fatal to the server: unrecognised (or missing) `type`
# parses to WS_UNKNOWN and the caller logs + drops it. That is the ONLY exit for garbage input, so
# the enum can appear unadorned everywhere else — no `Union{WsMsgType,Nothing}` in call sites.
parse_ws_msg_type(s::AbstractString)::WsMsgType =
    get(_WS_MSG_TYPE_PARSE, String(s), WS_UNKNOWN)

function handle_message(ws, raw::AbstractString)
    # Security audit F7: a project uid in any message must be a uid before a handler joins it to a path.
    bad = Cecelia.bad_uid_in_json(raw)
    if bad !== nothing
        @warn "WS message refused: invalid project id" uid = bad
        return
    end
    data = JSON3.read(raw)
    type_str = String(get(data, :type, ""))
    kind = parse_ws_msg_type(type_str)

    if kind === WS_PING
        HTTP.WebSockets.send(ws, JSON3.write((; type="pong")))
    elseif kind === WS_VIEWER_HELLO
        # BIDIR PR #8 — stamp this socket's client id so per-tab bags (plot registry) can key
        # cleanup by clientId when the socket disconnects. Empty id → ignore (defensive).
        cid = _wstr(data, :clientId)
        isempty(cid) || set_ws_client_id!(ws, cid)
    elseif kind === WS_TASK_RUN || kind === WS_TASK_RESTART
        handle_task_run(ws, data)
    elseif kind === WS_TASK_CANCEL
        task_id = _wstr(data, :taskId)
        isempty(task_id) || handle_task_cancel(ws, task_id)
    elseif kind === WS_MOVIE_BATCH
        handle_movie_batch(ws, data)
    elseif kind === WS_MOVIE_RECORD
        handle_movie_record(ws, data)
    elseif kind === WS_CHAIN_RUN
        handle_chain_run(ws, data)
    elseif kind === WS_CHAIN_CANCEL
        run_id = _wstr(data, :runId)
        # Both processes: the run may be executing here (fallback) or on the runner. Each is a no-op
        # for an id it does not know, so asking both is free — asking one is a Cancel that silently
        # does nothing depending on where the run happens to be.
        isempty(run_id) || (cancel_chain_run!(run_id); _cancel_chain_on_runner(run_id))
    elseif kind === WS_CHAIN_CONTINUE
        handle_chain_continue(ws, data)
    elseif kind === WS_MAINT_RUN
        handle_maintenance_run(ws, data)
    elseif kind === WS_MAINT_CANCEL
        task_id = _wstr(data, :taskId)
        isempty(task_id) || cancel_maintenance!(task_id)
    elseif kind === WS_PROJ_EXPORT
        handle_project_export(ws, data)
    elseif kind === WS_PROJ_IMPORT
        handle_project_import(ws, data)
    else
        @warn "Unknown WS message type" type = type_str
    end
end

# An ACKNOWLEDGED cancel. Asks every place a task id can live: the scheduler here, a background job
# (cancel_job! — data patches, project export/import, movies), and the detached runner, where a
# scheduler task most likely actually IS. All are no-ops for an unknown id, so asking all three is free;
# asking fewer is a Cancel that silently does nothing depending on where the task happens to run.
#
# `task:cancel:ack` says whether any of them had it. A hit needs nothing more — the task announces its
# own terminal status — but a miss must be answered: the client shows "cancelling…" until one or the
# other arrives. The miss is NOT also sent as a `task:log`: a log frame for an id the task console
# never saw finish mints a row there that nothing retires (`api/task_console.jl`), so the client that
# asked writes the line into its own row instead.
function handle_task_cancel(ws, task_id::AbstractString)
    # `|`, not `||` — every place must be asked; a task lives in only one, and which is not knowable here.
    found = cancel_task!(task_id) | cancel_job!(task_id) | _cancel_on_runner(task_id)
    found || @info "task:cancel — not running in this backend" task_id
    _broadcast_task((; type = "task:cancel:ack", taskId = task_id, found = found))
end

# Project Manager Export / Import — background jobs (jobs.jl / project_io.jl) that stream over the task
# rail like a data patch, cancellable via task:cancel → cancel_job!. NEITHER needs an open project:
# export reads a project dir off disk by uid; import creates a new one. See docs/JOBS.md.
function handle_project_export(ws, data)
    task_id     = _wstr(data, :taskId)
    project_uid = _wstr(data, :projectUid)
    out_dir     = _wstr(data, :outDir)
    isempty(task_id) && return
    if isempty(project_uid) || !isdir(joinpath(projects_dir(), project_uid))
        ws_log(ws, task_id, "[ERROR] Project not found: $project_uid")
        ws_status(ws, task_id, "failed"; fun="project:export", pool="job"); return
    end
    Threads.@spawn begin
        ws_status(ws, task_id, "running"; fun="project:export", pool="job")
        bundle = try
            export_project(project_uid;
                out_dir     = isempty(out_dir) ? default_export_dir() : out_dir,
                task_id     = task_id,
                on_log      = line -> ws_log(ws, task_id, line),
                on_progress = (n, t) -> ws_progress(ws, task_id, n, t))
        catch ex
            ws_log(ws, task_id, "[ERROR] " * sprint(showerror, ex)); ""
        end
        ws_status(ws, task_id, isempty(bundle) ? "failed" : "done"; fun="project:export", pool="job")
    end
end

function handle_project_import(ws, data)
    task_id = _wstr(data, :taskId)
    bundle  = _wstr(data, :bundle)
    mode    = _wstr(data, :mode, "error")   # error (default) | replace | copy — on uid collision
    isempty(task_id) && return
    if isempty(bundle) || !isdir(bundle)
        ws_log(ws, task_id, "[ERROR] Bundle not found: $bundle")
        ws_status(ws, task_id, "failed"; fun="project:import", pool="job"); return
    end
    Threads.@spawn begin
        ws_status(ws, task_id, "running"; fun="project:import", pool="job")
        uid = try
            import_project(bundle;
                mode        = mode,
                task_id     = task_id,
                on_log      = line -> ws_log(ws, task_id, line),
                on_progress = (n, t) -> ws_progress(ws, task_id, n, t))
        catch ex
            ws_log(ws, task_id, "[ERROR] " * sprint(showerror, ex)); ""
        end
        ws_status(ws, task_id, isempty(uid) ? "failed" : "done"; fun="project:import", pool="job")
    end
end

# Data patches (project-scoped maintenance, e.g. the centroid-axis converter). Runs the patch's Python
# via `run_maintenance_patch` and streams over the task rail (task:log/progress/status keyed by taskId)
# so it shows live progress + a working Cancel (maintenance:cancel → cancel_maintenance!), like an HPC
# task spin-off. Confined to the ONE project the payload names. See docs/DEV.md → "Data patches".
function handle_maintenance_run(ws, data)
    task_id     = _wstr(data, :taskId)
    patch_id    = _wstr(data, :patchId)
    project_uid = _wstr(data, :projectUid)
    apply       = Bool(get(data, :apply, false))
    fun_lbl     = isempty(patch_id) ? "maintenance" : "maintenance:$patch_id"   # task-console attribution

    patch = maintenance_patch(patch_id)
    if isnothing(patch)
        ws_log(ws, task_id, "[ERROR] Unknown data patch: $patch_id")
        ws_status(ws, task_id, "failed"; fun=fun_lbl, pool="job"); return
    end
    if !isdir(joinpath(projects_dir(), project_uid))
        ws_log(ws, task_id, "[ERROR] Project not found: $project_uid")
        ws_status(ws, task_id, "failed"; fun=fun_lbl, pool="job"); return
    end

    Threads.@spawn begin
        ws_status(ws, task_id, "running"; fun=fun_lbl, pool="job")
        ok = try
            proj = load_project(project_uid)
            run_maintenance_patch(patch, proj; apply = apply, task_id = task_id,
                                  on_log      = line -> ws_log(ws, task_id, line),
                                  on_progress = (n, t) -> ws_progress(ws, task_id, n, t))
        catch ex
            ws_log(ws, task_id, "[ERROR] " * sprint(showerror, ex)); false
        end
        ws_status(ws, task_id, ok ? "done" : "failed"; fun=fun_lbl, pool="job")
    end
end

# A SINGLE recording (the viewer's Record button, or the animation page's render) on the same rail as
# the batch below: async, `task:progress` per frame, `task:status`/`task:result`, and a Cancel that works.
# All three shapes run through the offline renderer (`api/src/movie_rail.jl`) — plain timelapse
# (`run_single_offline`), compare grid (`run_single_grid_offline`), keyframe animation
# (`run_single_keyframes_offline`).
function handle_movie_record(ws, data)
    task_id     = _wstr(data, :taskId)
    project_uid = _wstr(data, :projectUid)
    image_uid   = _wstr(data, :imageUid)
    isempty(task_id) && return
    fps         = Int(get(data, :fps, 15))
    size_x, size_y = _movie_size_params(data)   # blank = the viewer's canvas size
    suffix      = _wstr(data, :suffix)
    numbered    = _wbool(data, :numbered)   # the viewer's "number if taken"
    kf_raw      = get(data, :keyframes, nothing)
    keyframes   = (kf_raw === nothing || length(kf_raw) == 0) ? nothing : kf_raw
    fun         = keyframes === nothing ? "movie:record" : "movie:animation"
    tc          = get(data, :titleCard, nothing)
    card        = (tc isa AbstractDict && Bool(get(tc, :enabled, false))) ? tc : nothing
    # Side-by-side comparison (docs/todo/MOVIE_COMPARE_PLAN.md): versions across the columns, masks
    # down the rows, one pass per cell into a single file. A single cell is the plain record it was.
    vns_raw     = get(data, :valueNames, nothing)
    value_names = vns_raw === nothing ? String[] : collect(String, vns_raw)
    # The segmentation masks to show. ABSENT and EMPTY differ: absent leaves the canvas alone (what a
    # plain "record what's on screen" wants), empty is an explicit no-masks. 2+ also makes them the
    # grid's ROWS.
    lvns_raw    = get(data, :labelValueNames, nothing)
    label_vns   = lvns_raw === nothing ? nothing : collect(String, lvns_raw)
    # A keyframe render (3D Record, the animation page) has no canvas to "leave alone": absent means
    # the mask the look shows (`_look_keyframe_mask`), else the render drew none.
    kf_look_mask = lvns_raw === nothing ? _look_keyframe_mask(get(data, :look, nothing)) : nothing
    # skeletons (`segment.branching`) by name — LEGACY-ONLY: the frontend sends skeletons in the look
    # (`skeletons`) now, so this is set only by a replayed pre-skeleton request; it still counts
    # toward the compare-grid decision for that one
    bvns_raw    = get(data, :branchValueNames, nothing)
    branch_vns  = bvns_raw === nothing ? nothing : collect(String, bvns_raw)
    contour     = _label_contour(data)          # mask outline width, 0 = filled
    # which stretch of the timelapse to sweep (frame indices; end `nothing` = the last frame). An
    # animation ignores it — its keyframes carry their own dims, so the timeline IS the range.
    t_start, t_end = _t_range(data)
    show_3d     = _show_3d(data)                # whole z stack as a 3D render…
    z_slice     = _z_slice(data)                # …or one slice in 2D (nothing = whatever is showing)
    z_range     = _z_range(data)                # …or the max over a range of them (the ±n window)
    share_ctr   = _share_contrast(get(data, :compareContrast, ""))
    layout      = _wstr(data, :compareLayout, "row")
    # Baked overlays, burnt into every frame. Default true = what every movie was.
    # …at the viewer's sizes when the request's look has them (`FrameTextShow`)
    show_ts     = _frame_text(data, "showTimestamp", "timestampPx", get(data, :look, nothing))
    show_sb     = _frame_text(data, "showScaleBar", "scaleBarPx", get(data, :look, nothing))
    # The viewer panel's "Match viewer" record: the request describes the live view (version, mask,
    # overlays, camera) rather than the recorder's own options. A 3D view arrives as keyframes (the
    # only renderer that draws a volume); a 2D one takes the plain path with the view's own contrast.
    match_viewer = Bool(get(data, :matchViewer, false))
    # A keyframe request from the viewer panel (match-viewer, or Record set to 3D) is a timelapse:
    # named and banked as a viewer recording, not an animation.
    from_viewer  = match_viewer || _wstr(data, :source) == "viewer"
    if isempty(image_uid)
        ws_log(ws, task_id, "[ERROR] no image to record")
        ws_status(ws, task_id, "failed", ""; fun=fun, pool="viewer")
        return
    end
    if keyframes !== nothing && length(keyframes) < 2
        ws_log(ws, task_id, "[ERROR] an animation needs at least 2 keyframes")
        ws_status(ws, task_id, "failed", image_uid; fun=fun, pool="viewer")
        return
    end
    kf_mask = nothing
    if keyframes !== nothing && kf_look_mask !== nothing
        label_vns = [kf_look_mask.name]
        haskey(data, :labelContour) || (contour = kf_look_mask.contour)
    end
    kf_version = ""
    if keyframes !== nothing
        kf_mask, kf_version = try
            _keyframe_mask(label_vns), _keyframe_version(value_names, branch_vns)
        catch e
            e isa ArgumentError || rethrow()
            ws_log(ws, task_id, "[ERROR] $(e.msg)")
            ws_status(ws, task_id, "failed", image_uid; fun=fun, pool="viewer")
            return
        end
    end
    # the card's populations / tracks / colour-by from the look the movie draws (`_title_card_from_look`)
    # and the masks resolved above (none = no mask drawn)
    look_tc     = get(data, :look, nothing)
    if card !== nothing && look_tc isa AbstractDict
        img_tc, err_tc = _gating_image(project_uid, image_uid)
        err_tc === nothing && (card = try
            _title_card_from_look(img_tc, card, look_tc; mask_vns = something(label_vns, String[]))
        catch e
            @warn "movie:record: title card from look failed — keeping the client's" exception = e
            card
        end)
    end
    # The browser viewer's viewState snapshot rides on the record request when it's the source
    # (`QuickMovie.vue` `recordTimelapse` publishes it). Threaded to every recorder that crops against
    # the visible rectangle — single, compare grid, and keyframe animation (which reads it per
    # keyframe). Absent snapshot (an old client) leaves the record path at whole-image aspect.
    view_state_raw = get(data, :viewState, nothing)
    view_state     = view_state_raw isa AbstractDict ? view_state_raw : nothing
    # blank sizes: the viewer's canvas, or native pixels ("full") — the movie options' `res`
    resolution     = _movie_resolution(data)
    # What produced this movie, banked into settings/movies.json once the bytes land (Phase 4 of
    # docs/todo/MOVIE_MANAGEMENT_PLAN.md). Assembled HERE rather than inside the recorder, so the
    # recorder keeps knowing nothing about the request shape. `look` is the viewer's live channels +
    # overlays, seeded frontend-side from the view state it already reads for the title card; the
    # keyframes ARE the config for an animation.
    #
    # `imageUid` and `keyframeMeta` are here for the EDIT side (Phase 6, utils/movieRestore.ts). A movie
    # is named after its image but nothing could turn that name back into a uid, so which image a look
    # was recorded on was simply unrecoverable. And `keyframes` is the RENDER payload — `{viewState,
    # steps}` — which is everything the recorder needs and none of what the timeline editor needs, so
    # the thumbnail/title/seconds ride along in a parallel array rather than doubling every view state.
    movie_config = MovieRecordConfig(;
        imageUid = image_uid,
        keyframeMeta = get(data, :keyframeMeta, nothing),
        fps = fps, sizeX = size_x, sizeY = size_y, resolution = String(resolution), suffix = suffix,
        titleCard = tc,
        valueNames = value_names, labelValueNames = label_vns,
        branchValueNames = branch_vns, labelContour = contour,
        show3D = show_3d, zSlice = z_slice, tStart = t_start, tEnd = t_end,
        zRange = z_range === nothing ? nothing : [first(z_range), last(z_range)],
        compareLayout = layout,
        compareContrast = String(get(data, :compareContrast, "")),
        showTimestamp = _text_on(show_ts), showScaleBar = _text_on(show_sb),
        look = get(data, :look, nothing), keyframes = keyframes, viewState = view_state,
        rois = get(data, :rois, nothing))
    # Route decision: everything runs through the offline renderer — plain timelapse, compare grids,
    # and keyframe animations.
    n_vns = max(1, length(value_names))
    n_lvns = label_vns === nothing ? 0 : length(label_vns)
    n_bvns = branch_vns === nothing ? 0 : length(branch_vns)
    is_compare = n_vns > 1 || n_lvns > 1 || n_bvns > 1
    if keyframes !== nothing
        first_vn  = kf_version   # the one version — `_keyframe_version` refused 2+ above
        # `renderQuality` picks the 3D ray-cast sample density: a preset, or the viewer's Steps (the
        # look's `steps`). Meaningless for 2D keyframes — one plane is one sample — but harmless to thread.
        rq_sym = _render_quality(data, get(data, :look, nothing))
        # Overlays for the animation — the frontend's per-set settings (colourBy, pointsSize,
        # tailWidth, showPopulations, showTracks, showGatedTracks, popType, popsFilter, etc.) ride
        # inside `look`, seeded once from the viewer state the title card already reads. Absent
        # `look` → nothing → channels-only movie (pre-P5.5 behaviour).
        look_cfg = get(data, :look, nothing)
        # One mask asked for (the viewer's 3D Record sends its mask; the animation page sends none)
        # → the 3D renderer draws it the way the viewer's shader does. `kf_mask` was resolved above
        # (`_keyframe_mask`), which refused 2+.
        ovs_cfg  = look_cfg isa AbstractDict ? _overlays_raw_from_config(look_cfg, kf_mask !== nothing) : nothing
        # `valueName` lives on `look` (populations + tracks belong to a segmentation), fall back to
        # the request's first valueName. Same for `pointsSize`, `tailWidth`, `tailLength`, `popType`
        # — the author reads them all from `overlays_config`, so seed it here from `look`.
        if ovs_cfg !== nothing
            # The SEGMENTATION the overlays come from. `popValueName` is the look's name for it (what
            # `viewerLook` writes); a bare `valueName` is what older animation looks carried.
            ovs_cfg["valueName"] = _ov_look_seg(look_cfg, first_vn; mask = kf_mask)
            # `look` carries the resolved per-set settings; a missing tailLength defaults to 30
            # (matches `_overlays_raw_from_config`).
            ovs_cfg["tailLength"] = _ov_look_int(look_cfg, "tailLength", 30)
            # `colourBy` + `colourOverrides` — per-set settings the animation-page emit resolved at
            # snapshot time (frontend's AnimationPanel.vue pulls `settings.getColourBy(setUid)`
            # / `settings.getColourOverrides(setUid, colourBy)` and threads them onto `look`).
            # Absent / empty → author falls back to pop-derived colours.
            cb_raw = get(look_cfg, "colourBy", nothing)
            cb_raw === nothing && (cb_raw = get(look_cfg, :colourBy, nothing))
            if cb_raw !== nothing && !(cb_raw isa AbstractString && isempty(String(cb_raw)))
                ovs_cfg["colourBy"] = String(cb_raw)
            end
            co_raw = get(look_cfg, "colourOverrides", nothing)
            co_raw === nothing && (co_raw = get(look_cfg, :colourOverrides, nothing))
            co_raw isa AbstractDict && (ovs_cfg["colourOverrides"] = co_raw)
            if kf_mask !== nothing
                ovs_cfg["maskValueName"] = kf_mask
                # the outline width rides the request, not `look` (`_single_record_look`)
                ovs_cfg["maskContourPx"] = contour
            end
        end
        @async try
            run_single_keyframes_offline(task_id, project_uid, image_uid; fps = fps,
                                          size_x = size_x, size_y = size_y, suffix = suffix, numbered = numbered,
                                          title_card = card, keyframes = keyframes,
                                          value_name = first_vn,
                                          render_quality = rq_sym,
                                          show_timestamp = show_ts, show_scale_bar = show_sb,
                                          overlays_config = ovs_cfg,
                                          from_viewer = from_viewer,
                                          movie_config = movie_config)
        catch e
            @warn "offline animation crashed" exception = e
            ws_log(ws, task_id, "[ERROR] record crashed: $(sprint(showerror, e))")
            ws_status(ws, task_id, "failed", image_uid; fun=fun, pool="job")
        end
        return
    end
    if keyframes === nothing && is_compare
        # Build the same config a batch would author (versions + masks + share_contrast + layout + the
        # pop/track flags read from `look`) so `_compare_grid` produces the same MovieRow vector.
        look_cfg = movie_config.look
        compare_cfg = Dict{Symbol,Any}()
        look_cfg isa AbstractDict &&
            (for (k, v) in look_cfg; compare_cfg[Symbol(k)] = v; end)
        compare_cfg[:valueNames]       = value_names
        compare_cfg[:labelValueNames]  = (label_vns  === nothing) ? String[] : label_vns
        compare_cfg[:branchValueNames] = (branch_vns === nothing) ? String[] : branch_vns
        compare_cfg[:labelContour]     = contour
        compare_cfg[:show3D]           = show_3d
        z_slice === nothing || (compare_cfg[:zSlice] = z_slice)
        # the request's range, never the look's: this recorder's own z pick is the authority
        compare_cfg[:zRange] = z_range === nothing ? nothing : [first(z_range), last(z_range)]
        compare_cfg[:compareLayout]    = layout
        compare_cfg[:compareContrast]  = String(get(data, :compareContrast, ""))
        @async try
            run_single_grid_offline(task_id, project_uid, image_uid; fps = fps,
                                    size_x = size_x, size_y = size_y, suffix = suffix, numbered = numbered,
                                    title_card = card,
                                    compare_config = compare_cfg,
                                    share_contrast = share_ctr, layout = layout,
                                    t_start = t_start, t_end = t_end,
                                    show_timestamp = show_ts, show_scale_bar = show_sb,
                                    view_state = view_state, resolution = resolution,
                                    movie_config = movie_config)
        catch e
            @warn "offline compare grid crashed" exception = e
            ws_log(ws, task_id, "[ERROR] record crashed: $(sprint(showerror, e))")
            ws_status(ws, task_id, "failed", image_uid; fun=fun, pool="job")
        end
        return
    end
    # Plain single-cell timelapse — the base case. Compare + keyframes are handled above.
    first_lvn = (label_vns !== nothing && !isempty(label_vns)) ? String(first(label_vns)) : nothing
    first_vn  = isempty(value_names) ? "" : String(first(value_names))
    # "What: ROIs" (ROI_TRIAGE_PLAN Decision 12): the same look, one movie per ROI of a set — its box,
    # planes and frames instead of the screen's — plus an optional contact sheet. 2D only: a 3D view
    # arrives as keyframes and is handled above.
    rois_req = get(data, :rois, nothing)
    if rois_req isa AbstractDict
        ids_raw = get(rois_req, :ids, nothing)
        @async try
            run_roi_offline(task_id, project_uid, image_uid;
                            roi_suffix = String(get(rois_req, :suffix, "")),
                            roi_ids = ids_raw isa AbstractVector ? collect(String, ids_raw) : String[],
                            pad_frames = clamp(Int(get(rois_req, :padFrames, 2)), 0, ROI_PAD_MAX),
                            sheet = Bool(get(rois_req, :sheet, false)),
                            sheet_only = Bool(get(rois_req, :sheetOnly, false)),
                            n_frames = clamp(Int(get(rois_req, :nFrames, 0)), 0, 100_000),
                            fps = fps, suffix = suffix, numbered = numbered,
                            # a size typed into the movie options is the tile's long side; blank = the default
                            min_px = something(_roi_min_px(size_x, size_y), ROI_MOVIE_MIN_PX),
                            value_name = first_vn, label_value_name = first_lvn, label_contour = contour,
                            show_timestamp = show_ts, show_scale_bar = show_sb,
                            view_state = view_state, match_viewer = match_viewer,
                            movie_config = movie_config)
        catch e
            @warn "offline ROI record crashed" exception = e
            ws_log(ws, task_id, "[ERROR] record crashed: $(sprint(showerror, e))")
            ws_status(ws, task_id, "failed", image_uid; fun=fun, pool="job")
        end
        return
    end
    overlays_raw = get(data, :overlays, nothing)
    @async try
        run_single_offline(task_id, project_uid, image_uid; fps = fps,
                           size_x = size_x, size_y = size_y, suffix = suffix, numbered = numbered,
                           title_card = card,
                           value_name = first_vn,
                           label_value_name = first_lvn,
                           label_contour = contour,
                           z_slice = _z_planes(data),
                           t_start = t_start, t_end = t_end,
                           show_timestamp = show_ts, show_scale_bar = show_sb,
                           overlays_raw = overlays_raw,
                           view_state = view_state,
                           match_viewer = match_viewer || Bool(get(data, :liveSpecs, false)),
                           resolution = resolution,
                           movie_config = movie_config)
    catch e
        @warn "offline record crashed" exception = e
        ws_log(ws, task_id, "[ERROR] record crashed: $(sprint(showerror, e))")
        ws_status(ws, task_id, "failed", image_uid; fun=fun, pool="job")
    end
end

# F1.3 batch movies: apply one authored config across the selected images → one attr-named mp4 each,
# through the offline renderer. Runs async (recording is minutes-long) and reports over the normal
# task events (task:progress/log/status/result) keyed by the client's taskId, so it appears in the
# task list with a progress bar + a working Cancel (see request_batch_cancel!). See
# docs/todo/ANIMATION_PLAN.md → F1.3.
function handle_movie_batch(ws, data)
    task_id     = _wstr(data, :taskId)
    project_uid = _wstr(data, :projectUid)
    isempty(task_id) && return
    uids_raw    = get(data, :imageUids, nothing)
    image_uids  = uids_raw === nothing ? String[] : collect(String, uids_raw)
    config      = get(data, :config, Dict{String,Any}())
    attrs_raw   = get(data, :fileAttrs, nothing)
    file_attrs  = attrs_raw === nothing ? String[] : collect(String, attrs_raw)
    fps         = Int(get(data, :fps, 15))
    size_x, size_y = _movie_size_params(data)   # blank = the viewer's canvas size
    suffix      = _wstr(data, :suffix)
    if isempty(image_uids)
        ws_log(ws, task_id, "[ERROR] no images selected for batch movies")
        ws_status(ws, task_id, "failed", ""; fun="movie:batch", pool="viewer")
        return
    end
    # The authored config IS the batch's provenance — one config, one movie per image (Phase 4).
    # `imageUids` is the whole selection, banked on EVERY movie in the batch: the edit side reopens the
    # authoring page, and the run it is reproducing was over all of them, not just the one row clicked.
    movie_config = MovieBatchConfig(;
        config = config, fileAttrs = file_attrs, fps = fps,
        sizeX = size_x, sizeY = size_y, suffix = suffix,
        imageUids = image_uids)
    # `run_batch_offline` detects a compare grid per image and dispatches to `_render_grid_offline`.
    @async try
        run_batch_offline(task_id, project_uid, image_uids, config, file_attrs, fps;
                          size_x = size_x, size_y = size_y, suffix = suffix,
                          movie_config = movie_config)
    catch e
        @warn "offline batch crashed" exception = e
        ws_log(ws, task_id, "[ERROR] batch crashed: $(sprint(showerror, e))")
        ws_status(ws, task_id, "failed", first(image_uids); fun="movie:batch", pool="job")
    end
end

# Drop images the user has excluded from further processing (CciaImage.included == false) before a
# run. This is the backend half of the include/exclude feature — the GUI already makes excluded
# images unselectable, so this is belt-and-suspenders for run paths that bypass the checkboxes (chain
# resume from disk, the REPL, a stale selection). Returns the included uids; `on_skip(uid, img)` is
# called for each dropped one so the caller can log AND record it (nothing is ever silently dropped):
# a chain run banks them in run.json `excluded_images`, a task run writes a `skipped` entry into each
# dropped image's run log. Images that fail to load are kept — let the downstream loader report the
# real error.
function _drop_excluded(project_uid::String, uids::Vector{String}, on_skip::Function)
    keep = String[]
    for u in uids
        obj = try init_object(project_uid, u) catch; nothing end
        if obj isa CciaImage && !image_included(obj)
            on_skip(u, obj)
        else
            push!(keep, u)
        end
    end
    keep
end

function handle_chain_run(ws, data)
    project_uid = _wstr(data, :projectUid)
    chain_name  = _wstr(data, :chain)
    image_uids  = String[String(u) for u in get(data, :imageUids, [])]
    # Resume: a `runId` re-runs a persisted run (restore from disk, re-do failed/incomplete/changed
    # nodes). An optional `startNode` force-restarts that node + everything downstream ("resume from
    # here"). When resuming, `chain`/`imageUids` are read from the run, so they're not required.
    run_id      = _wstr(data, :runId)
    start_node  = _wstr(data, :startNode)
    resuming    = !isempty(run_id)
    # Replay: `fromRun` starts a NEW run from a past run's frozen template + recorded overrides
    # (`run_chain(...; from_run)`). No `chain` needed; no `imageUids` = the past run's images.
    from_run    = resuming ? "" : _wstr(data, :fromRun)
    replaying   = !isempty(from_run)
    # Inline: `template` is a chain built on the spot and never saved — the runner's "Queue after"
    # (chain/after_live.jl). Its name stands in for `chain`; the executing process parses + validates it.
    template    = (resuming || replaying) ? Dict{String,Any}() : _to_str_dict(get(data, :template, nothing))
    isempty(template) || isempty(chain_name) && (chain_name = string(get(template, "name", "Queue after")))
    # "Reuse unchanged steps" (chain/reuse.jl): opt-in, off unless the payload says `true`
    reuse       = get(data, :reuse, false) === true

    if !isempty(project_uid) && replaying
        src = _chain_run_header(project_uid, from_run)
        if isnothing(src)
            HTTP.WebSockets.send(ws, JSON3.write((; type="chain:run:failed",
                                                   error="Run not found: $from_run")))
            return
        end
        isempty(chain_name) && (chain_name = string(get(src, :chain_name, "")))
        isempty(image_uids) && (image_uids = String[string(u) for u in get(src, :image_uids, [])])
    end

    if isempty(project_uid) || (!resuming && !replaying && isempty(chain_name))
        HTTP.WebSockets.send(ws, JSON3.write((; type="chain:run:failed",
                                               error="projectUid and chain are required")))
        return
    end
    if !resuming && isempty(image_uids)
        HTTP.WebSockets.send(ws, JSON3.write((; type="chain:run:failed",
                                               error="No images selected")))
        return
    end
    proj_dir = joinpath(projects_dir(), project_uid)
    if !isdir(proj_dir)
        HTTP.WebSockets.send(ws, JSON3.write((; type="chain:run:failed",
                                               error="Project not found: $project_uid")))
        return
    end

    # NOTE: no `load_project` here any more. The EXECUTING process loads it (`execute_chain`), which is
    # the whole point — the runner resolves the project against its own `projects_dir()`. Loading it
    # here too was a wasted read of every ccid.json in the project on the dispatch path.

    # Hard-skip excluded images (belt-and-suspenders — the GUI already blocks selecting them).
    excluded = Dict{String,String}()
    if !resuming
        image_uids = _drop_excluded(project_uid, image_uids, (u, _) -> begin
            excluded[u] = IMAGE_EXCLUDED_REASON
            broadcast_ws(Dict{String,Any}("type" => "chain:log",
                                          "line" => "[INFO] Skipping excluded image $u"))
        end)
        if isempty(image_uids)
            HTTP.WebSockets.send(ws, JSON3.write((; type="chain:run:failed",
                                                   error="All selected images are excluded")))
            return
        end
    end

    HTTP.WebSockets.send(ws, JSON3.write((; type="chain:run:started",
                                           chain=chain_name,
                                           runId=(resuming ? run_id : nothing),
                                           imageCount=length(image_uids))))

    # Hand it to the detached runner if there is one. A REFUSAL is not a fallback: it means that run id
    # is already executing there, and starting a second execution would have two processes writing the
    # same `run.json`. That is the corruption the runner's claim exists to prevent, so we stop instead.
    creq = ChainRequest(; project_uid, chain_name, image_uids, run_id, start_node, from_run, excluded,
                          by = active_profile_name(), caller = caller_stamp(), template, reuse)
    outcome = _submit_chain_to_runner(creq)
    outcome === :accepted && return
    if outcome === :refused
        broadcast_ws(Dict{String,Any}("type" => "chain:run:failed", "chain" => chain_name,
                                      "error" => "This run is already executing on the task runner."))
        return
    end

    Threads.@spawn execute_chain(creq;
        on_log = line -> begin
            println(line)
            broadcast_ws(Dict{String,Any}("type" => "chain:log", "line" => line))
        end,
        on_finished = (ok, err) -> broadcast_ws(Dict{String,Any}(
            "type"  => ok ? "chain:run:done" : "chain:run:failed",
            "chain" => chain_name, "error" => err)))
end

# Continue a parked manual step (chain/manual.jl). The run may be parked in this process, on the runner,
# or nowhere live (its process restarted while it waited) — tried in that order. In the last case the
# step is continued in run.json and the run resumed, so the user's click means the same thing either way.
# Replies `chain:continue:result` with the images that went on and the checks that refused.
function handle_chain_continue(ws, data)
    project_uid = _wstr(data, :projectUid)
    run_id      = _wstr(data, :runId)
    node_id     = _wstr(data, :nodeId)
    raw_uids    = get(data, :imageUids, nothing)
    image_uids  = raw_uids isa AbstractVector ? String[String(u) for u in raw_uids] : nothing
    reply(r) = HTTP.WebSockets.send(ws, JSON3.write(merge(Dict{String,Any}(
        "type" => "chain:continue:result", "runId" => run_id, "nodeId" => node_id), r)))
    if isempty(project_uid) || isempty(run_id) || isempty(node_id)
        return reply(Dict{String,Any}("error" => "projectUid, runId and nodeId are required"))
    end
    answered(r) = !isnothing(r) && (!isempty(get(r, "continued", [])) || !isempty(get(r, "refused", Dict())))
    r = continue_chain_node!(run_id, node_id; image_uids)
    answered(r) && return reply(r)
    r = _continue_chain_on_runner(run_id, node_id, image_uids)
    answered(r) && return reply(r)
    r = try
        continue_parked_on_disk!(load_project(project_uid), run_id, node_id; image_uids)
    catch e
        return reply(Dict{String,Any}("error" => sprint(showerror, e)))
    end
    reply(r)
    isempty(r["continued"]) ||
        handle_chain_run(ws, Dict{Symbol,Any}(:projectUid => project_uid, :runId => run_id))
end

# Persist last-used params to each image dir + the set dir ({proj}/1/{uid}/ccid.json → meta.funParams).
# Dir-based (no object load) — see write_module_fun_params! in app/src/model/image.jl.
#
# Also banked under the name this run wrote (`Cecelia.task_params_name`: the spec's output `namespace`
# — the name lives under six different keys depending on the task — or, for a task that writes into
# its input like tracking, that input). That is what lets the form restore Tcell's parameters when
# you pick Tcell, instead of showing whatever ran last. `""` for a task that names neither, and then
# only the flat blob is written, exactly as before.
function _remember_fun_params(proj_root::String, fun::String, params::Dict{String,Any},
                              image_uid::String, image_uids::Vector{String}, set_uid::String)
    uids = !isempty(image_uids) ? image_uids : (isempty(image_uid) ? String[] : [image_uid])
    try
        vn = Cecelia.task_params_name(fun, params)
        # a caller that sends only some params (an agent) banks the default its run gets for a param
        # with an `absentDefault`, so the record never reads back as the pre-param behaviour
        params = Cecelia.fun_params_to_bank(fun, params)
        for u in uids
            write_module_fun_params!(obj_meta_dir(proj_root, u), fun, params; value_name = vn)
        end
        isempty(set_uid) ||
            write_module_fun_params!(obj_meta_dir(proj_root, set_uid), fun, params; value_name = vn)
    catch ex
        @warn "Could not persist funParams" fun exception=ex   # best-effort; never block the run
    end
end

function handle_task_run(ws, data)
    task_id     = _wstr(data, :taskId)
    fun_name    = _wstr(data, :funName)
    project_uid = _wstr(data, :projectUid)
    image_uid   = _wstr(data, :imageUid)
    image_uids  = String[String(u) for u in get(data, :imageUids, [])]
    set_uid     = _wstr(data, :setUid)
    pool_name   = _wstr(data, :poolName)
    params      = _to_str_dict(get(data, :params, nothing))
    # Where it runs (the env chip, HPC_PLAN code reality 11) and the run's cluster resources.
    target = try
        run_target(_wstr(data, :target))
    catch e
        ws_log(ws, task_id, "[ERROR] $(e.msg)")
        ws_status(ws, task_id, "failed"; fun=fun_name)
        return
    end
    hpc = _to_str_dict(get(data, :hpc, nothing))

    proj_root = joinpath(projects_dir(), project_uid)
    if !isdir(proj_root)
        ws_log(ws, task_id, "[ERROR] Project not found: $project_uid")
        ws_status(ws, task_id, "failed"; fun=fun_name)
        return
    end

    # Hard-skip excluded images before dispatch (belt-and-suspenders; the GUI already blocks them).
    # Each dropped image gets a `skipped` run-log entry under this task id, so the record says the run
    # was asked for on it and why it was left out (once per image: `image_uid` may repeat in `image_uids`).
    noted = Set{String}()
    function _skip(u, img)
        ws_log(ws, task_id, "[INFO] Skipping excluded image $u")
        u in noted && return
        push!(noted, u)
        try
            skip_run_log!(img, fun_name, IMAGE_EXCLUDED_REASON;
                          value_name = string(get(params, "valueName", "")), params,
                          task_id, by = active_profile_name())
        catch e
            @warn "Could not record skipped image in its run log" uid = u exception = e
        end
    end
    isempty(image_uids) || (image_uids = _drop_excluded(project_uid, image_uids, _skip))
    if !isempty(image_uid) && isempty(_drop_excluded(project_uid, [image_uid], _skip))
        image_uid = ""
    end
    if isempty(image_uids) && isempty(image_uid)
        ws_log(ws, task_id, "[ERROR] No images to run (all selected images are excluded).")
        ws_status(ws, task_id, "failed"; fun=fun_name)
        return
    end

    # Remember the params for this run (R parity: saveModuleFunParams). Persist to each processed
    # image and to the set (the shared last-used default) so the module-page form is pre-populated
    # next time (image → set → task-defaults). Done here, at dispatch, so it sticks regardless of run
    # outcome — like the old taskManager did at launch: after a failure the form comes back with what
    # was tried. So this is a FORM DEFAULT, not a record of what produced an output — that is the run
    # log (`run_log_params_for_output`, done runs only).
    _remember_fun_params(proj_root, fun_name, params, image_uid, image_uids, set_uid)

    # Everything above is the ASKING side — guards and project-state edits this process owns. The run
    # itself is `execute_task` (app/src/tasks/scheduler/execute.jl), which knows nothing about sockets: scope
    # dispatch, the pre-job throw guard, and the result→terminal-status ordering all live there, so the
    # detached runner executes the identical code rather than a second copy of it.
    # See docs/todo/TASK_RUNNER_PLAN.md (Decision 1).
    req = TaskRequest(; task_id, fun_name, project_uid, image_uid, image_uids, pool_name, params,
                        target, hpc, by = active_profile_name(), caller = caller_stamp())

    # Run it in THIS process — the fallback whenever no runner takes it. Dies with this server.
    run_in_process() = execute_task(req;
        on_log      = line -> ws_log(ws, task_id, line),
        on_progress = (n, t) -> ws_progress(ws, task_id, n, t),
        on_status   = (status, uid, uids, pool) ->
                          ws_status(ws, task_id, status, uid; image_uids=uids, fun=fun_name, pool),
        on_result   = (uid, meta) -> ws_result(ws, task_id, uid, meta),
        on_hpc      = (stage, job) -> ws_hpc(ws, task_id, stage, job))

    # Hand it to the detached runner if there is one — then this server can restart without taking the
    # run with it, and its frames arrive back through the relay into these same sinks.
    #
    # `:unavailable` — the runner is ENABLED but nothing answered — is the interesting case, and it used
    # to fall straight through to in-process. Silently: a runner that died mid-session then turned every
    # later run into one that dies with the next restart, which is the single thing enabling it was
    # meant to prevent, and the only tell was a 20-second-polled label on the Run panel. So we bring it
    # back instead, and only fall back if we cannot.
    #
    # That relaunch is a COLD START (~45 s), and `handle_message` runs INLINE on the WS receive loop —
    # blocking here would stall this client's entire stream, pings included, and on a set it would do so
    # once per image. Hence the spawn. The task's row stays `queued` meanwhile, which is exactly true.
    st = _submit_to_runner(req)
    st === :accepted && return
    if st === :unavailable && _runner_enabled()
        Threads.@spawn begin
            (_ensure_runner!() && _submit_to_runner(req) === :accepted) || run_in_process()
        end
        return
    end
    # `:refused` (a live runner said no) or the runner is switched off — neither is worth a relaunch.
    Threads.@spawn run_in_process()
end

