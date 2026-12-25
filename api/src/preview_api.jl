# ── Task preview — the API layer ───────────────────────────────────────────────
#
# Routes for the resident preview worker (`preview/preview_worker.py`, :7656). "A resident Python
# process we talk to over WS" is shaped with one adopted-or-launched process behind a reentrant
# lock, an async launch with a `starting` flag, and a status route — the same shape the napari
# bridge used before it was retired.
#
# The one rule this file exists to enforce: **a preview never guesses which image it is looking at.**
# The browser viewer sends its open image (`zarrPath`, `taskDir`, `imageUid`) and its visible region
# in the POST body, and the API checks that against the store the task would read. A mismatch is a
# 409 with the version to open, never a silent switch. See docs/todo/WEB_VIEWER_PLAN.md → P7.

# `send` is exported by BOTH `Cecelia` and `Sockets` (`Sockets` is transitively `using`d via HTTP).
# In `Main` — where every `api/src/*.jl` gets included — those two exports collide, and an unqualified
# `send(w, …)` raises `UndefVarError: send not defined`. Both this file and `optical_flow_api.jl` need
# the pin. Was the load-bearing name-resolution failure behind the duplicate-launch bug — see the
# rewrite of `_preview_worker_alive` below for the design-level fix that superseded relying on the
# `_preview_ping` catch to protect us.
import Cecelia: send

const _preview_ref      = Ref{Union{PreviewWorker,Nothing}}(nothing)
const _preview_lock     = ReentrantLock()

# Serialise all interaction with the single worker, for the same reason as `_with_viewer`: under
# `-t auto` two concurrent previews would interleave on one process, and the debounced re-preview
# (#19) makes overlapping requests the normal case rather than an edge case.
_with_preview(f) = lock(f, _preview_lock)

_preview()::Union{PreviewWorker,Nothing} = _preview_ref[]

# A launch is in flight — read off the worker's own lifecycle (`PreviewWorker.state`), not a flag kept
# beside it that every path had to remember to reset.
_preview_starting()::Bool = (w = _preview_ref[]; w !== nothing && w.state === Cecelia.PREVIEW_STARTING)

# The held worker when it is READY — bound and answering — else `nothing`. Every send to the worker
# takes its handle from here, at the moment it sends: `_ensure_preview!` returning true holds only as
# of its own lock, and an env `:switch` or a toggle-off in between swaps in a STARTING worker (port not
# bound yet — connection refused) or clears the handle (`send(nothing, …)` is a MethodError).
# `env` is what the caller passed `_ensure_preview!`: a switch can finish its warm-up while a request
# waits on `_with_preview`, and a model is never run in the other env (#1555).
_ready_preview(env::Union{Symbol,Nothing} = :any)::Union{PreviewWorker,Nothing} =
    (w = _preview_ref[]; w !== nothing && w.state === Cecelia.PREVIEW_READY &&
                         (env === :any || w.env === env) ? w : nothing)

"""
    _stop_preview_worker!()

Stop the worker and forget it. Shared by the user's toggle-off (`api_preview_stop`) and app
shutdown/restart (`_stop_children_for_exit`), because "stop the worker" must mean the same thing
however it is reached — every code path (toggle, shutdown, restart) comes through here so a stopped
worker is stopped everywhere.

A worker we merely ADOPTED (a backend restart found it on the port) has no process handle, so
`close!` alone is a no-op on it — the held worker's port is freed here too, or toggle-off would leave
it running and holding VRAM while the UI says stopped. A worker nothing holds (one that outlived a
crash and was never adopted) is the shutdown path's own port-level kill.
"""
function _stop_preview_worker!()
    lock(_preview_lock) do
        w = _preview_ref[]
        w === nothing || try; close!(w); catch e
            @warn "Could not stop preview worker" exception = e
        end
        _preview_ref[] = nothing
        w === nothing || _free_preview_port!(w.port)
    end
end

"""
`(reachable, protocol)` for a worker — protocol 1 when it answers but names none, which is what every
worker built before the handshake existed does.

`Cecelia._is_probe_code_bug` rethrows the two Julia-language shapes that must surface (see its
docstring for why blacklist over whitelist); everything else is treated as "not reachable".
"""
function _preview_ping(w::PreviewWorker)
    ok, protocol, _ = _preview_ping_env(w)
    (ok, protocol)
end

# `_preview_ping` plus the env the worker says it runs in (`""` when it names none — protocol < 18).
function _preview_ping_env(w::PreviewWorker)
    try
        reply = send(w, Dict("type" => "ping"))
        (true, Int(get(reply, "protocol", 1)), String(get(reply, "env", "")))
    catch e
        Cecelia._is_probe_code_bug(e) && rethrow()
        (false, 0, "")
    end
end

"""
    _preview_env_action(have, want; alive, starting) -> Symbol

What `_ensure_preview!` does about the worker's env — pure, so the routing is testable without a
process. `have` is the env of the worker we hold (`missing` when there is none); `want` is `:any` for
a compute that runs in either env (rendering, flow, AF — everything but cellpose), which keeps whatever
is up rather than paying a warm-up to switch:

- `:ready`  — alive and in the wanted env
- `:wait`   — a launch into the wanted env is already in flight
- `:switch` — the worker (alive or starting) is in the OTHER env: stop it, launch the wanted one
- `:launch` — nothing held

A model is never run in the env that happens to be up (#1555): cellpose 4 handed a cellpose 3 name
loads `cpsam_v2` and says so only in a log line.
"""
function _preview_env_action(have, want::Union{Symbol,Nothing}; alive::Bool, starting::Bool)::Symbol
    have === missing && return :launch
    want === :any && (want = have)
    have !== want && return :switch
    alive && return :ready
    starting && return :wait
    :launch
end

# ── The hot-path alive check ─────────────────────────────────────────────────
#
# This function is hit on every incoming preview / optical-flow / notebooks-adjacent request that
# calls into `_ensure_preview!`, which during a live FlowMetricsView means 1.5 s polling — dozens of
# calls during the 17.7 s a fresh worker pays for its Python imports. Making it fast and reliable
# matters far more than making it exhaustively correct on every path.
#
# **Trust the OS, not the network.** When we launched the worker ourselves we hold its `Base.Process`
# handle, so "is it alive" is a syscall (`process_running`), not a WebSocket round-trip. Trading a
# ping per poll for a syscall per poll eliminates a whole class of failure: a probe that flakes for
# any reason (a transient WS handshake failure, an upstream exception type we don't recognise, the
# worker briefly busy on a real request) was reading as "not alive" and driving the caller into the
# launch path, which then hit `EADDRINUSE` against the very worker the probe couldn't reach. That
# was the loop behind the reported duplicate-spawn bug.
#
# The protocol check — the whole reason `_preview_ping` existed on this path — is a startup-time
# concern, not a per-poll one: a worker whose protocol matched when `launch!` returned cannot start
# mismatching without exiting, which the proc-handle check catches too. Adopted workers have no proc
# handle we own, so they fall back to the ping — but adoption happens at most once per backend
# lifecycle, not per request, so the ping cost is bounded.
function _preview_worker_alive()::Bool
    w = _preview_ref[]
    w === nothing && return false
    w.state === Cecelia.PREVIEW_READY || return false   # starting, or stopped under us
    w.proc !== nothing && return preview_alive(w)   # hot path — no I/O
    # Adopted (no proc handle) — the ping is the only signal we have.
    ok, protocol = _preview_ping(w)
    ok && protocol == PREVIEW_PROTOCOL
end

"""
Launch the worker if it isn't up — in `env`, the pixi env the preview's model needs (`preview_env`).
Returns true when it is ready NOW, false when a launch is in flight — the caller reports `starting`
rather than blocking, because the worker pays 17.7 s of torch and cellpose imports before it can
answer (that cost is the whole reason it is resident).

A worker in the OTHER env is stopped and replaced (`_preview_env_action`): one worker at a time, and
switching model family costs one warm-up. A missing opt-in env raises before anything is stopped, with
the install action in the message — never a fallback to the default env (#1555).

Adopts a worker already listening on the port — one that survived a backend restart is still
perfectly good, and a second process on the port would just fail to bind. It is adopted only when
its `PREVIEW_PROTOCOL` matches and it names the wanted env: a worker running older code pings fine and
then fails the real request, so a mismatch is STOPPED and replaced rather than trusted.
"""
# Another Cecelia's worker holds our preview port (`_preview_port_foreign`): it refuses our token, so
# it is never adopted, and a launch of ours could not bind — it would wait out its whole readiness
# timeout and fail with nothing to say why. Raised instead; a route answers it as a coded 409.
struct PreviewPortForeign <: Exception
    port::Int
end
Base.showerror(io::IO, e::PreviewPortForeign) =
    print(io, "Port $(e.port) is held by another Cecelia's preview worker.")
_preview_foreign_error(e::PreviewPortForeign) =
    (409, JSON3.write((; error = sprint(showerror, e), code = "preview-port-foreign")))

function _ensure_preview!(env::Union{Symbol,Nothing} = :any)::Bool
    lock(_preview_lock) do
        env in (nothing, :any) || Cecelia.python_bin_for(env)   # raises when the env isn't installed
        w = _preview_ref[]
        action = _preview_env_action(w === nothing ? missing : w.env, env;
                                     alive = _preview_worker_alive(), starting = _preview_starting())
        action === :ready && return true
        action === :wait  && return false
        if action === :switch
            @info "Switching preview worker to the $(Cecelia.pixi_env_name(env)) env"
            _stop_preview_worker!()   # frees the port too — the replacement must be able to bind
        elseif _preview_ref[] === nothing
            probe = PreviewWorker()
            ok, protocol, probe_env = _preview_ping_env(probe)
            if ok && protocol == PREVIEW_PROTOCOL &&
               (env === :any || probe_env == Cecelia.pixi_env_name(env))
                probe.env = _preview_env_symbol(probe_env)
                probe.state = Cecelia.PREVIEW_READY
                _preview_ref[] = probe
                @info "Adopted existing preview worker on port $(probe.port)"
                return true
            elseif ok
                protocol == PREVIEW_PROTOCOL ?
                    @info("Replacing preview worker: it runs in the '$probe_env' env, this preview " *
                          "needs '$(Cecelia.pixi_env_name(env))'") :
                    @warn("Replacing preview worker: it speaks protocol $protocol, this backend needs " *
                          "$PREVIEW_PROTOCOL (its code predates a change to what a preview answers — " *
                          "the reply shape, the previewable tasks, or a bug fixed since)")
                _free_preview_port!()
            elseif _preview_port_foreign(probe.port)
                throw(PreviewPortForeign(probe.port))
            end
        end
        env === :any && (env = nothing)   # nothing up and no preference: the default env
        @info "Launching preview worker..." env = Cecelia.pixi_env_name(env)
        w = PreviewWorker(; env = env)
        _preview_ref[] = w
        w.state = Cecelia.PREVIEW_STARTING   # now, not when the task runs: a status poll must already say so
        @async begin
            try
                launch!(w)
                preview_stopping(w) && @info "Preview worker start cancelled"
            catch e
                # a stop that lands mid-launch can still surface as a dead child — it is the cancel,
                # not a failure, so it does not log as one (#1559)
                preview_stopping(w) ? @info("Preview worker start cancelled") :
                                      @error("Preview worker failed to start", exception = e)
                close!(w)
                lock(_preview_lock) do; _preview_ref[] === w && (_preview_ref[] = nothing); end
            end
        end
        false
    end
end

# The ping's env name back to `PreviewWorker.env` — the inverse of `Cecelia.pixi_env_name`.
_preview_env_symbol(name::AbstractString) =
    name == "default" ? nothing : Symbol(replace(String(name), "-" => "_"))

# Kill whatever holds the preview port and wait for it to let go.
# Kill by PORT, not `close!(probe)` — an adopted or probed worker has no `proc`, so `close!` is a silent
# no-op. The stale worker then keeps the port, the replacement cannot bind, and its readiness ping is
# answered by the very process we meant to remove: a relaunch loop that serves the old code.
# …and WAIT, because the kill is asynchronous: launching straight away races the old process's exit, the
# replacement loses the bind and dies, which `launch!` reports as an error the user sees once before
# the next attempt succeeds. Cheap to just wait.
# Never another Cecelia's worker (`_preview_port_foreign`): the slot does not protect this port — only
# the user's explicit `force` (Settings → Stop it). Returns whether it killed.
function _free_preview_port!(port::Int = service_port(:preview); force::Bool = false)::Bool
    if !force && _preview_port_foreign(port)
        @warn "Not stopping the preview worker on this port — it belongs to another Cecelia" port
        return false
    end
    probe = PreviewWorker(; port)
    Cecelia._kill_listeners_on_port(port)
    for _ in 1:20
        first(_preview_ping(probe)) || break
        sleep(0.25)
    end
    true
end

# Is the worker on `port` another Cecelia's? It refuses a handshake without the token of the backend
# that launched it with 401 (ours gets 426 — a GET that is not an upgrade), and the sticky slot only
# checks API + frontend (app/src/ports.jl), so another config dir's orphaned worker can sit on our
# slot's preview port. No token of ours, or nothing answering, reads as "not foreign" (the kill
# proceeds as it always did). `api/portkill.jl` asks the same question for `pixi run stop` and dev.jl.
function _preview_port_foreign(port::Integer;
                               token::Union{AbstractString,Nothing} = Cecelia.read_api_token())::Bool
    token === nothing && return false
    try
        r = HTTP.get("http://127.0.0.1:$port/"; headers = [Cecelia.api_auth_header(token)],
                     retry = false, redirect = false, connect_timeout = 2, read_idle_timeout = 3,
                     status_exception = false)
        r.status == 401
    catch e
        Cecelia._is_probe_code_bug(e) && rethrow()
        false
    end
end

# ── GET /api/preview/status ───────────────────────────────────────────────────
# The route that answers "what is the viewer looking at?" — previously knowable only by guessing.
# Also reports the worker's state so the toggle can show starting/ready without a second call.
function api_preview_status(req::HTTP.Request)
    # Server-side "open image" fields were populated by the napari bridge until P9; the browser
    # viewer is authoritative for what's on screen now (client posts `zarrPath`/`taskDir`/
    # `imageUid` on `/api/preview/run`), so this route reports the worker's state only. Kept as
    # null fields so any client relying on the shape still parses.
    w = _preview()
    200, JSON3.write((;
        alive    = _preview_worker_alive(),
        starting = _preview_starting(),
        # another Cecelia's worker holds our port (only probed when we hold none) — Settings offers
        # the confirmed stop
        foreign  = w === nothing && _preview_port_foreign(service_port(:preview)),
        port     = service_port(:preview),
        # the pixi env of the worker held (running or starting), so the toggle can say a warm-up is
        # cellpose 3's; `nothing` when none is held
        env      = w === nothing ? nothing : Cecelia.pixi_env_name(w.env),
        imageUid = nothing,
        zarrPath = nothing,
        taskDir  = nothing,
    ))
end

# ── POST /api/preview/start ───────────────────────────────────────────────────
# Warm the worker without previewing anything, so the import cost is paid at toggle-on rather than on
# the user's first parameter change.
# Body (optional): `{ funName, params }` — the task about to be previewed, so the worker is warmed in
# the env its model needs. Without it the default env is warmed and the first cellpose 3 preview would
# pay a second warm-up switching over.
function api_preview_start(body_bytes::Vector{UInt8})
    data = try; JSON3.read(String(body_bytes), Dict{String,Any}); catch; Dict{String,Any}(); end
    env, bad = _preview_env_for(_wstr(data, "funName"), get(data, "params", nothing))
    bad === nothing || return bad
    ready = try
        _ensure_preview!(env)
    catch e
        return e isa PreviewPortForeign ? _preview_foreign_error(e) : _preview_env_error(e)
    end
    w = _preview()
    200, JSON3.write((; alive = ready, starting = _preview_starting(), port = service_port(:preview),
                        env = w === nothing ? nothing : Cecelia.pixi_env_name(w.env)))
end

# `(env, nothing)` for a task's params, or `(nothing, 400-response)` when they cannot be previewed in
# any one env (cellpose 3 and 4 models mixed). An unknown task or no params → `:any`.
function _preview_env_for(fun_name::AbstractString, params)
    task = try Cecelia._task_from_fun_name(fun_name) catch; nothing end
    (task === nothing || !(params isa AbstractDict)) && return (:any, nothing)
    try
        (Cecelia.preview_env(task, params), nothing)
    catch e
        (nothing, (400, JSON3.write((; error = e isa ErrorException ? e.msg : sprint(showerror, e),
                                       code = "params-not-previewable"))))
    end
end

# The opt-in env isn't installed: a refusal with the install action, coded so the UI can say it short.
_preview_env_error(e) = (409, JSON3.write((;
    error = e isa ErrorException ? e.msg : sprint(showerror, e), code = "env-missing")))

# `task_dir` normalised, when it is an image's meta dir — `{projects_dir}/{projectUid}/1/{imageUid}` with
# a `ccid.json` — else `nothing`. The cleanup path's only input is this client string, and the worker
# deletes preview stores under it, so it must name a place a preview could have been written.
function _preview_task_dir(task_dir::AbstractString)::Union{Nothing,String}
    isempty(task_dir) && return nothing
    root  = normpath(abspath(projects_dir()))
    td    = normpath(abspath(task_dir))
    parts = try splitpath(relpath(td, root)) catch; return nothing end   # e.g. another drive
    (length(parts) == 3 && !any(==(".."), parts)) || return nothing
    proj_dir = joinpath(root, parts[1])
    meta = obj_meta_dir(proj_dir, parts[3])
    (meta == joinpath(root, parts...) && isfile(state_file(proj_dir, parts[3]))) ? meta : nothing
end

# ── POST /api/preview/stop ────────────────────────────────────────────────────
# Toggle-off: sweep the preview labels store on disk, then stop the worker. Stopping is the ONLY
# thing that releases the VRAM a warm cellpose model holds, which is why this is a real user action
# and not just cleanup.
function api_preview_stop(body_bytes::Vector{UInt8})
    data = try; JSON3.read(String(body_bytes), Dict{String,Any}); catch; Dict{String,Any}(); end
    # The worker deletes every `*__preview*` store under `{taskDir}/labels/` and `{taskDir}/`, so the
    # client's path is only honoured when it IS an image meta dir in the projects dir. Anything else
    # skips the sweep (a later run wipes its own store on entry) — the worker is still stopped,
    # because that is what frees the VRAM.
    task_dir = _preview_task_dir(_wstr(data, "taskDir"))

    # sweep first — if stopping the worker throws, the browser is not left with a preview slab route
    # pointing at debris
    if task_dir !== nothing
        try
            _with_preview() do
                # Only a READY worker is bound to answer. One still starting has written nothing to
                # sweep, and the send would only fail against an unbound port.
                w = _ready_preview()
                w === nothing || send(w, Dict{String,Any}("type" => "cleanup", "taskDir" => task_dir))
            end
        catch e
            @warn "Preview scratch sweep failed" exception = e
        end
    end
    _stop_preview_worker!()
    # `force`: the user's confirmed "Stop it" on another Cecelia's worker holding our port
    _wbool(data, "force") && _free_preview_port!(; force = true)
    200, JSON3.write((; alive = false, stopped = true))
end

# ── POST /api/preview/run ─────────────────────────────────────────────────────
# Body: `{ projectUid, imageUid, valueName, params, region, zarrPath, taskDir, compare? }`. Runs the task's
# real compute over the visible region THE BROWSER VIEWER REPORTED IN THE BODY and writes the mask
# to a scratch labels store the browser fetches via `/api/viewer/slab?labels=<vn>&preview=1`.
#
# `region` (level-0 pixel bounds) and the open-image fields come from the browser viewer directly.
# The old napari-bridge detour is gone: the client posts what it's looking at, the server checks it
# against the store the task would read.
#
# `imageUid`/`valueName` are still CHECKED (against the store version the task would read), not used
# to pick one. A version-mismatch is a 409, because the alternatives are both silently wrong: acting
# on a different pixel version shows a result the run would not produce.
function api_preview_run(body_bytes::Vector{UInt8})
    data = try; JSON3.read(String(body_bytes), Dict{String,Any}); catch
        return 400, JSON3.write((; error = "invalid JSON body")); end

    project_uid = _wstr(data, "projectUid")
    image_uid   = _wstr(data, "imageUid")
    value_name  = _wstr(data, "valueName", VERSIONED_DEFAULT_VAL)
    # the worker removes and rewrites `{taskDir}/labels/{vn}__preview.ome.zarr` — one path component
    (bad = _value_name_400(value_name)) === nothing || return bad
    params      = get(data, "params", nothing)
    region      = get(data, "region", nothing)
    isempty(project_uid) && return 400, JSON3.write((; error = "projectUid required"))
    isempty(image_uid)   && return 400, JSON3.write((; error = "imageUid required"))
    params isa AbstractDict || return 400, JSON3.write((; error = "params required"))
    region isa AbstractDict || return 400, JSON3.write((;
        error = "region required — POST the viewer's visible region in the body",
        code  = "no-region"))

    # The browser viewer is the source of truth for what's on screen. It writes into
    # `useViewerStore().openImage` and the FE body-carries those fields. No viewer open ⇒ no region
    # to preview; the FE's `previewBlocker` catches this before the POST, and this refusal is the
    # server-side belt for anything that gets past it.
    open_zarr_path = _wstr(data, "zarrPath")
    open_task_dir  = _wstr(data, "taskDir")
    (isempty(open_zarr_path) || isempty(open_task_dir)) &&
        return 409, JSON3.write((;
            error = "Open the image in the browser viewer window to preview.",
            code  = "no-viewer-open"))

    # Which version would the RUN read? If that isn't what the browser has open, previewing either
    # the wrong pixels or the wrong region — refuse and say which version to open.
    in_value_name = String(get(params, "valueName", VERSIONED_DEFAULT_VAL))
    proj_dir  = joinpath(projects_dir(), project_uid)
    meta_file = state_file(proj_dir, image_uid)
    isfile(meta_file) || return 404, JSON3.write((; error = "Image metadata not found: $image_uid"))
    # the leaf the run reads: `_latest`, or the pinned `params.version`
    filename = Cecelia.versioned_get_field_at(read_ccid_raw(meta_file), "filepath", in_value_name;
                                              version = Cecelia.parse_version_pin(Cecelia.json_native(params)))
    isnothing(filename) &&
        return 404, JSON3.write((; error = "No filepath registered (valueName=$in_value_name). Run a conversion task first."))
    wanted = joinpath(obj_zero_dir(proj_dir, image_uid), string(filename))
    # Where the worker writes the scratch store: the image's meta dir, DERIVED here rather than taken
    # from the body's `taskDir` (which only says a viewer is open). It is the same dir the viewer meta
    # route reported as `taskDir` and the one the `preview=1` slab routes read back from.
    task_dir = obj_meta_dir(proj_dir, image_uid)
    _same_store(wanted, open_zarr_path) ||
        # The message is the frontend's TOOLTIP DETAIL — the short amber label comes from `code`
        # (frontend `ERROR_SHORT`), so this carries the two concrete names instead of restating the
        # problem. See docs/UI.md → warning copy: short = problem, detail = the action + the numbers.
        return 409, JSON3.write((;
            error = "The viewer is showing '$(basename(open_zarr_path))'; this task " *
                    "reads '$in_value_name'. Open that version to preview it.",
            code = "version-mismatch",
            wantedValueName = in_value_name,
            openZarr = basename(open_zarr_path)))

    # The env the model needs (#1555): a cellpose 3 model is previewed in the cellpose-v3 env or not at
    # all — cellpose 4 would silently segment it with `cpsam_v2`.
    env, bad = _preview_env_for(_wstr(data, "funName"), params)
    bad === nothing || return bad
    ready = try
        _ensure_preview!(env)
    catch e
        return e isa PreviewPortForeign ? _preview_foreign_error(e) : _preview_env_error(e)
    end
    ready || return 202, JSON3.write((; starting = true, alive = false,
                                        env = (w = _preview(); w === nothing ? nothing :
                                               Cecelia.pixi_env_name(w.env)),
                                        message = "Preview worker is starting."))

    # Params as a real RUN would prepare them: section sub-params lifted to the top level, then the
    # task's own translation. Both dispatch on the task, so neither can be guessed at here — see
    # `preview_params_for_run`, which documents the two live bugs that come from skipping either half
    # (`"CH3"` where an int was expected; a nested `blockSize` silently defaulting to 512). A missing
    # custom checkpoint raises with a message worth showing.
    task = try
        Cecelia._task_from_fun_name(_wstr(data, "funName"))
    catch
        nothing
    end
    # Loaded unconditionally: the params translation needs it, and so do the channel DISPLAY names,
    # which only `ccid.json` knows (see `preview_request` — deriving them in the worker instead is what
    # made every corrected layer render grey).
    img_for_params = try
        init_object(project_uid, image_uid)      # already validated against the open image above
    catch e
        return 500, JSON3.write((; error = "could not load image metadata: " * sprint(showerror, e)))
    end
    if task !== nothing
        params = try
            preview_params_for_run(task, params, img_for_params)
        catch e
            return 400, JSON3.write((;
                error = e isa ErrorException ? e.msg : sprint(showerror, e),
                code = "params-not-previewable"))
        end
    end
    chan_names = something(channel_names(img_for_params; value_name = in_value_name), String[])

    # Missing built-in weights are never downloaded inside this request: loading `cpsam_v2` cold pulls
    # ~1.2 GB and outlasts the browser's timeout. Start (or join) the visible weights job and say so;
    # the frontend re-requests when that job finishes (system_api.jl → *Model weights*).
    dl = missing_weights_job(params)
    dl === nothing || return 409, JSON3.write((;
        error = "Downloading $(dl.label) (~$(round(dl.approx_size_mb / 1000; digits = 1)) GB) — " *
                "the preview runs when it finishes.",
        code  = "weights-downloading",
        jobId = dl.job_id))

    reply = try
        _with_preview() do
            w = _ready_preview(env)
            w === nothing && return nothing   # switched or stopped since `_ensure_preview!`
            send(w, preview_request(open_zarr_path, task_dir, params, region;
                                    value_name = value_name,
                                    fun_name = _wstr(data, "funName"),
                                    channel_names = chan_names,
                                    compare = (c = get(data, "compare", nothing); c isa AbstractDict ? c : nothing)))
        end
    catch e
        raw = sprint(showerror, e)
        # The worker dispatches on `funName` and raises naming every backend it knows. That message
        # is for whoever debugs the registry, not for the person who pressed Preview — uncoded, it
        # reached the tooltip as a repr'd Python list. Code it so the UI can say something true and
        # short; the raw text still goes to the log.
        occursin("no preview backend", raw) &&
            return 500, JSON3.write((; error = "This task has no preview — run it to see the result",
                                       code = "no-preview-backend", detail = raw))
        return 500, JSON3.write((; error = raw))
    end
    reply === nothing && return 202, JSON3.write((; starting = true, alive = false,
                                                   env = (w = _preview(); w === nothing ? nothing :
                                                          Cecelia.pixi_env_name(w.env)),
                                                   message = "Preview worker is starting."))

    # Sanity-check the reply shape (labels layer needs valueName/path on disk; AF `previewImages`
    # entries need the same plus `sourceChannel`). Flow-plane replies (`planes`) skip this — they
    # carry PNGs, not layers.
    has_layer_reply = (get(reply, "layers", nothing) isa AbstractVector && !isempty(reply["layers"])) ||
                      (get(reply, "previewImages", nothing) isa AbstractVector && !isempty(reply["previewImages"]))
    payload = if has_layer_reply
        try
            preview_reply_payload(reply; value_name = value_name)
        catch e
            return 500, JSON3.write((; error = "preview reply invalid: " * sprint(showerror, e)))
        end
    else
        Dict{String,Any}()
    end

    # The browser fetches the preview labels store through the slab route — the flag `preview=1`
    # points the reader at `<vn>__preview.ome.zarr` rather than the finished store, but everything
    # else is the same. Returned as data the FE composes into a URL rather than a URL the API
    # composes, so a project uid change doesn't require an API redeploy.
    preview_labels = if !isempty(payload) &&
                        !isempty(get(payload, "layers", Any[])) &&
                        any(String(l["kind"]) == "labels" for l in payload["layers"])
        Dict{String,Any}(
            "valueName" => String(get(payload, "valueName", value_name)),
            "imageUid"  => image_uid,
            "projectUid" => project_uid,
        )
    else
        nothing
    end

    # Same story for AF: one entry per corrected channel, each with the source channel index the
    # browser needs to know which channel's slab URL to swap. The scratch store's path convention is
    # fixed and IS the slab route's contract (`{img_dir}/{vn}__preview_af_ch{N}.ome.zarr`) — the FE
    # doesn't need the path field, only `{sourceChannel, valueName, imageUid, projectUid}`.
    preview_images = if !isempty(payload) && !isempty(get(payload, "previewImages", Any[]))
        [Dict{String,Any}(
            "sourceChannel" => Int(m["sourceChannel"]),
            "name"          => String(get(m, "name", "")),
            # the viewer's per-channel compare badge ("AF", "Smooth") — which preview this channel reads
            "badge"         => String(get(m, "badge", "AF")),
            "valueName"     => String(get(m, "valueName", value_name)),
            "imageUid"      => image_uid,
            "projectUid"    => project_uid,
        ) for m in payload["previewImages"]]
    else
        nothing
    end

    200, JSON3.write((;
        counts     = get(reply, "counts", Dict{String,Any}()),
        # per model group, for a multi-pass config: `{group, from, to, objects}`. The merged total
        # cannot say what the SECOND pass added, and on two near-identical passes that number is
        # zero — a result indistinguishable from a single-pass run while the form says two.
        passes     = get(reply, "passes", Any[]),
        region     = get(reply, "region", Dict{String,Any}()),
        fallback2d = Bool(get(reply, "fallback2d", false)),
        # lets the UI tell "your parameters found nothing" from "there is nothing here" — a padded
        # plane returns 0 cells and otherwise looks exactly like a bad diameter
        hasSignal   = Bool(get(reply, "hasSignal", true)),
        noSignalWhy = String(get(reply, "noSignalWhy", "")),
        # tile seams the RUN would place inside this region; the preview segments it as one tile
        runSeams    = get(reply, "runSeams", Dict{String,Any}()),
        blockSize   = get(reply, "blockSize", 0),
        # values the task DERIVED for this image rather than took from params (AF: the two background
        # levels and the output ceiling), so the UI can show what it chose
        derived     = get(reply, "derived", Dict{String,Any}()),
        # what `counts.base` counts when it is not cells ("tissue"), and whether the preview covers the
        # whole image rather than the region sent (split into tissues) — the viewer then draws no box
        countNoun   = get(reply, "countNoun", nothing),
        wholeImage  = Bool(get(reply, "wholeImage", false)),
        # for a composite, the steps this preview does not run — the run does more than you see
        notPreviewed = task === nothing ? Dict{String,Any}[] : preview_steps_not_previewed(task),
        valueName    = value_name,
        # the disk-backed layers (protocol 13): `{kind, name, valueName, path, shape, axes}`
        layers       = get(payload, "layers", Any[]),
        # one model of a comparison: cell counts against the form's model, and outlines as SVG paths
        compare      = get(reply, "compare", nothing),
        # nothing = no labels layer in this reply (e.g. flow-planes response, or an AF reply)
        previewLabels = preview_labels,
        # nothing = no AF corrected channels in this reply (labels/flow-plane responses)
        previewImages = preview_images,
        # unchanged: flow-plane backends answer with `planes` (PNGs) instead of layers
        planes       = get(reply, "planes", nothing),
        metricKeys   = get(reply, "metricKeys", nothing),
        temporalScales = get(reply, "temporalScales", nothing),
    ))
end

# Two paths naming the same store. Compared with the staging suffix stripped, because a RUNNING
# segmentation has the viewer on `X.ome.zarr.partial` while `ccid.json` still resolves `X.ome.zarr` —
# refusing then would be wrong, it is the same store mid-write.
function _same_store(a::AbstractString, b::AbstractString)::Bool
    suffix = Cecelia.STORE_STAGING_SUFFIX      # not exported; the one spelling of `.partial`
    strip_suffix(p) = endswith(p, suffix) ? p[1:end-length(suffix)] : String(p)
    normpath(strip_suffix(String(a))) == normpath(strip_suffix(String(b)))
end
