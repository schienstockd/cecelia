# ── Task preview — the Julia half ─────────────────────────────────────────────
#
# A preview runs a task's REAL compute over the one region you are looking at, so params can be
# judged before committing to a full run. The compute lives in `preview/preview_worker.py`, a
# resident process; this file is its lifecycle and its request shape, and nothing else.
#
# Why resident, and why not a scheduler task: the fixed cost of a Python process that can segment is
# 17.7 s of imports, and the whole-image normalisation statistic another ~24 s on a single-level
# store — both wasted per invocation, both free once. And a preview must NOT queue in a resource
# pool: one that waits behind a full segmentation is not a preview. So it sits on the un-pooled rail,
# like the napari bridge and the notebooks server. Measurements + the decisions they forced:
# docs/todo/TASK_PREVIEW_PLAN.md.
#
# Same struct shape, same `send`, same launch-then-ping, same kill-the-tree close as the retired
# napari bridge did — "a resident Python process we talk to over WS" already has one way to be done
# here and a second variant would be the bug.

using HTTP    # napari.jl carried this at file scope for the Cecelia module; keep it here.

"""
    _is_probe_code_bug(e) -> Bool

Predicate shared by every "is the resident worker there?" probe (`_preview_ping`,
`_notebook_server_alive`, `runner_ping`, `launch!`'s wait loop). True iff the exception is a Julia
language shape — a `MethodError` or an `UndefVarError` — that names a code bug the probe MUST NOT
silently treat as "not there".

**Blacklist, not whitelist, on purpose.** The obvious shape is to catch known network types
(`IOError`, `HTTP.ConnectError`, `Reseau.OpError`, `SystemError`, …) and rethrow the rest. That
turns out to be fragile: `HTTP.jl` and its transport reorganise their exception hierarchies between
versions, so the whitelist springs a leak every time an upstream renames a type or introduces a new
one — and each leak looks like the app 500ing a routine ping while the worker isn't up yet. This
was demonstrated live in the send-ambiguity fix: two rounds of whitelist expansion (adding
`SystemError`, then `Reseau.OpError`) still weren't enough.

`MethodError` and `UndefVarError` are the two shapes a code bug in a probe actually takes: a rename
of `send`/`get`, an ambiguous export (`send` from both `Cecelia` and `Sockets`), a signature drift
in a helper. Both are Julia-language shapes, not library types, so they don't drift as HTTP.jl
evolves. Anything else — including exception classes we've never seen from Reseau or HTTP — is
assumed to be a network condition the caller wanted to swallow.

Called by:
- `_preview_ping`, `_preview_worker_alive` (api/src/preview_api.jl)
- `_notebook_server_alive` (api/src/notebooks_api.jl)
- `runner_ping` (app/src/runner/client.jl)
- `launch!` inner ping loop (this file)
"""
_is_probe_code_bug(e) = e isa MethodError || e isa UndefVarError

# Reply-shape + backend-set version the backend expects, mirroring `preview_worker.PROTOCOL`. A worker
# already listening on the port is ADOPTED rather than relaunched, which saves its 17.7 s of imports —
# but that means stale worker code can outlive a backend it was not started by.
#
# Adoption is now the CRASH path, not the normal one: an explicit Quit or Restart stops the worker with
# the other resident children (`_stop_children_for_exit`). What still leaves one running is the backend
# going away without that route — Ctrl-C on `pixi run dev`, or a kill — which in dev is common enough
# that adoption stays worth having.
#
# Stale code presented as a bare "Preview failed": a worker predating the AF backend ignored
# `funName`, fell through to the segmentation path and raised "no models in preview params", with
# nothing anywhere reporting that the process was old.
#
# So the rule is BEHAVIOURAL, not structural: bump BOTH sides together whenever an adopted older worker
# would answer differently — a changed reply shape, a changed set of previewable tasks, OR a bug fixed
# inside the worker. The version is the only thing that can refuse a process we did not start, so
# anything we would not want served from the old code has to move it. 5 is that case with nothing else
# attached: the reply shape is identical to 4, and the fix (a preview crashing on every AF request) is
# invisible to any check but this one.
# 11 is the "a bug fixed inside the worker" case again: AF correction now unmixes bleedthrough before
# the dominance weight, so an adopted protocol-10 worker would keep previewing a correction in which a
# leaked channel erases the target it leaked into.
# 12 is the same "fixed inside the worker" case as 11: the estimator for that unmix is now chosen per
# combination by `exclusive`, and an adopted protocol-11 worker always uses the envelope — ~5x too small
# a coefficient on a pair of distinct cell types, i.e. a preview that visibly leaves the overspill in.
# 13 is the browser-viewer cut-over (P7): labels layers carry `valueName`/`path` and the mask is on
# disk; the browser fetches it through the `preview=1` slab route rather than decoding an inline block.
# The load-bearing kind of bump — a protocol-12 worker would still send a block that no browser
# receiver decodes, and a napari-era rendering path no longer exists to consume it.
# 14 is the AF preview cut-over (P7.1): AF replies carry `previewImages` (per-corrected-channel scratch
# image stores on disk, at `{task_dir}/{value_name}__preview_af_ch{N}.ome.zarr`) instead of an
# inline block or a 501. The browser flips each corrected channel's slab URL onto the scratch store
# through `preview_af=1&sourceChannel=N`. A protocol-13 worker would still raise `NotImplementedError`
# on AF against a backend that believes it works.
# 15 adds `segment.ridges` to the previewable set. A protocol-14 worker answers "no preview backend
# for 'segment.ridges'", which reads on the page as the preview button being dead.
# 16 adds the `render` command (stills on the shared shader, `api/src/movie_render.jl`). The backend
# falls back to a one-off renderer when the worker can't answer, which would hide a stale worker
# forever — the bump is what replaces it.
# 17 adds `cleanupImages.smooth` to the previewable set — the same "dead button" case as 15.
# 18: the ping names the worker's pixi env (`env`), because a worker now runs in the env its model needs
# (cellpose 3 models in `cellpose-v3`, #1555) and adoption has to know which one it is adopting; and
# cellpose 4 refuses a model name it does not know instead of silently loading `cpsam_v2`. A protocol-17
# worker can say neither.
# 19: the socket needs the API token. A protocol-18 worker answers any account on the machine.
# 20: AF combinations take `afChannels` (an AF-only reference that masks the target). A protocol-19
# worker ignores the key and would preview the AF the run removes — the "fixed inside the worker" case.
# 21: the AF-reference mask removes the leak into the reference first; a protocol-20 worker hollows
# bright cells.
# 22: new backend `segment.ridgesMeasure`; a protocol-21 worker answers "no preview backend" for it.
# 23: new backend `editImages.splitTissues` (whole image, `wholeImage`/`countNoun` in the reply); a
# protocol-22 worker answers "no preview backend" for it.
# 24: new backend `spatialAnalysis.regionEdge` (the region's shape, whole image); a protocol-23 worker
# answers "no preview backend" for it.
# 25: `compare` on a segmentation preview (several models, one region); a protocol-24 worker ignores it,
# so each compared model would overwrite the form's mask and send no outlines.
# 26: the smoothing preview takes the gate's noise from the data area and scales the flow guide, as the run
# does; a protocol-25 worker would show the old smoothing.
# 27: AF correction inside the worker samples bleedthrough over the whole frame; an older worker previews a
# different correction from the one the run writes.
# 28: AF correction handles floating-point images and leaves the empty part of an AF reference out of its
# threshold; an older worker previews a different correction from the one the run writes.
const PREVIEW_PROTOCOL = 28
const PREVIEW_WORKER = joinpath(@__DIR__, "..", "..", "preview", "preview_worker.py")

# `env` is the pixi env the worker runs in — `nothing` for the default (cellpose 4), `:cellpose_v3` for
# the opt-in sidecar — same meaning as `run_py`'s `env`. One worker at a time: a preview that needs the
# other env replaces it (`_ensure_preview!`), because the two cannot share a process.
#
# `state` is the worker's lifecycle, set explicitly rather than inferred from whether `proc` happens to
# be set: `PREVIEW_IDLE` → `PREVIEW_STARTING` (spawned, importing) → `PREVIEW_READY` (answered with our
# protocol and env), and `PREVIEW_STOPPING` → `PREVIEW_STOPPED` from any of them. A stop during the
# warm-up is therefore a cancel `launch!` can see, not a `proc` cleared under its poll. An adopted
# worker is `PREVIEW_READY` from the start.
@enum PreviewState PREVIEW_IDLE PREVIEW_STARTING PREVIEW_READY PREVIEW_STOPPING PREVIEW_STOPPED

mutable struct PreviewWorker
    port::Int
    proc::Union{Base.Process, Nothing}
    env::Union{Symbol, Nothing}
    state::PreviewState
end

PreviewWorker(; port::Int=service_port(:preview), env::Union{Symbol,Nothing}=nothing) =
    PreviewWorker(port, nothing, env, PREVIEW_IDLE)

# Stopped, or on its way: a launch in flight gives up quietly, and nothing is sent to it.
preview_stopping(w::PreviewWorker)::Bool = w.state in (PREVIEW_STOPPING, PREVIEW_STOPPED)

"""
    send(w::PreviewWorker, msg) -> Dict

One JSON message, one reply — a method of the same `send` generic the napari bridge uses, so both
resident processes are addressed identically. Raises on the worker's `{"type": "error"}`.
"""
function send(w::PreviewWorker, msg::Dict)::Dict{String,Any}
    result = Dict{String,Any}()
    # Same cap as the napari leg — a preview reply carries whole label blocks, corrected channels and
    # PNG contact sheets in one frame. See `WS_MAX_FRAME_SIZE` (utils.jl).
    # The worker refuses a handshake without the API token (preview_worker.py `_check_token`).
    HTTP.WebSockets.open("ws://localhost:$(w.port)"; maxframesize = WS_MAX_FRAME_SIZE,
                         headers = [api_auth_header(something(read_api_token(), ""))]) do ws
        HTTP.WebSockets.send(ws, JSON3.write(msg))
        result = JSON3.read(HTTP.WebSockets.receive(ws), Dict{String,Any})
    end
    get(result, "type", "") == "error" &&
        error("preview worker: $(get(result, "msg", "unknown error"))")
    result
end

"""
    launch!(w::PreviewWorker) -> PreviewWorker

Start the worker and wait until it answers a ping **with our own protocol**. The wait is generous on
purpose: the process imports torch and cellpose before it can serve anything (~18 s measured), which is
the cost being amortised — a short timeout would just make the first toggle look broken.

Readiness is the protocol, not merely a reply, because the port may already be held by a worker running
older code. That process answers a ping perfectly, so a reply-only check reports "connected" for a
process we did not start and cannot use — while the one we just spawned has already died unable to bind.
The result is a relaunch loop that keeps serving the stale worker, which is strictly worse than the
mismatch it was meant to repair. A dead child is also detected directly, so a bind failure surfaces in a
second rather than after the full 90.
"""
function launch!(w::PreviewWorker)::PreviewWorker
    preview_stopping(w) && return w
    w.state = PREVIEW_STARTING
    # PYTHONPATH pins `import cecelia.*` to THIS checkout's `python/`, exactly as `run_py` does for
    # task runners. Without it the worker runs this worktree's `preview_worker.py` while importing
    # whatever `cecelia` pip has installed — in dev an editable install pointing at the MAIN checkout.
    # The two then silently disagree: a helper added here raised `module 'cecelia.utils.correction_utils'
    # has no attribute ...` in a worker that was, by its own path, running the new code. Harmless in the
    # main checkout, where both resolve to the same directory, which is why it hid until a worktree.
    # Same BLAS budget as a real task (`BLAS_THREADS_PER_TASK`, py_runner.jl): this worker runs the
    # tasks' OWN compute, so it hits the same many-small-matmuls slowness — uncapped drift
    # estimation is ~1.8x slower even with the machine to itself. Not applied to the napari bridge:
    # that is an un-pooled interactive viewer, not BLAS-bound, and unmeasured.
    # `spawn_logged` (see napari.jl for the same change): `run(...; wait=false)` swallowed stdio, so
    # the worker's `traceback.print_exc()` was discarded and the only thing Julia ever saw of a failure
    # was the `{"type":"error","msg":"TypeName: message"}` reply — the exception type and message with
    # no stack. The traceback now reaches the console under `source = "preview"`.
    # The env comes from the model (`PreviewWorker.env`); the worker echoes `CECELIA_PY_ENV` in its
    # ping so a worker adopted after a backend restart can be matched against what a preview needs.
    # `lifeline`: the worker exits when this backend dies by any route (app/src/lifeline.jl) — an
    # orphan would hold VRAM and the port forever, since nothing else stops it.
    proc = w.proc = spawn_logged(LOG_SOURCE_PREVIEW,
                          addenv(`$(python_bin_for(w.env)) $PREVIEW_WORKER`,
                                 "PYTHONPATH" => _python_dir(),
                                 "CECELIA_PY_ENV" => pixi_env_name(w.env),
                                 # the worker binds this (preview_worker.py); slot-shifted, ports.jl
                                 "CECELIA_PREVIEW_PORT" => string(w.port),
                                 "OPENBLAS_NUM_THREADS" => string(BLAS_THREADS_PER_TASK),
                                 # Same reason as the BLAS budget, for the OTHER parallelism this
                                 # compute uses: coastal's flow stage is `Parallel(n_jobs=-1)`, so
                                 # uncapped a preview forks a worker per core — while a real task is
                                 # running, and for a region the size of the viewport. See
                                 # `_py_task_env` in py_runner.jl.
                                 "LOKY_MAX_CPU_COUNT" => string(task_worker_threads()));
                          lifeline = true)
    deadline = time() + 90
    squatter = nothing
    while time() < deadline
        # A stop during the warm-up is a CANCEL (the user's second click on the bolt), not a failure:
        # return without raising, so nothing logs an error for what the user asked for.
        preview_stopping(w) && return w
        try
            reply = send(w, Dict("type" => "ping"))
            protocol = Int(get(reply, "protocol", 1))
            # The ENV too, not only the protocol: on a switch the old worker (same protocol, other env)
            # may still be answering when this loop starts, and accepting it would serve a cellpose 3
            # preview from cellpose 4 — the bug the switch exists to fix (#1555).
            env_ok = String(get(reply, "env", "")) == pixi_env_name(w.env)
            if protocol == PREVIEW_PROTOCOL && env_ok
                preview_stopping(w) && return w
                w.state = PREVIEW_READY
                @info "Preview worker connected" port=w.port env=pixi_env_name(w.env)
                return w
            end
            # Someone else holds the port. Keep waiting — it may be on its way out (a kill is async, and
            # the process we just spawned cannot bind until it goes) — but remember what answered so the
            # timeout can name the cause instead of blaming the launch.
            squatter = env_ok ? "protocol $protocol" :
                       "protocol $protocol in the '$(get(reply, "env", "?"))' env"
        catch e
            # Anything not a code-bug shape is treated as "still not up" — the child pays 17.7 s
            # of Python imports before it can bind, so a stream of connect-refused / read-timeout /
            # transport errors is the normal case here. `_is_probe_code_bug` rethrows the two
            # Julia-language shapes that MUST surface (a `MethodError` in `send` would otherwise
            # look like "still waiting" for the full 90 s and then blame the launch for something
            # that never even tried to bind). See its docstring for why blacklist over whitelist.
            _is_probe_code_bug(e) && rethrow()
        end
        # the handle this launch spawned, not `w.proc` — `close!` clears that from another task
        preview_stopping(w) && return w
        if !process_running(proc)
            error("Preview worker exited immediately" *
                  (squatter === nothing ? "" :
                   " — port $(w.port) is held by a worker speaking $squatter, which is why it " *
                   "could not bind. Stop that process (Settings → Restart stops it with the backend)."))
        end
        sleep(0.5)
    end
    error("Preview worker did not start within 90 seconds" *
          (squatter === nothing ? "" :
           " — port $(w.port) is answering with $squatter, not protocol $PREVIEW_PROTOCOL in " *
           "the '$(pixi_env_name(w.env))' env"))
end

"""
    close!(w::PreviewWorker)

Stop the worker and release its VRAM. Toggling a preview off is the only thing that frees the GPU
memory a warm cellpose model holds, which is why this is a real user-facing action and not just
cleanup. Kills the tree — torch spawns children a bare `kill` would orphan.
"""
function close!(w::PreviewWorker)
    w.state = PREVIEW_STOPPING   # first, so a launch in flight sees a cancel, not a dead child
    w.proc !== nothing && try; _kill_proc_tree(w.proc); catch; end
    w.proc = nothing
    w.state = PREVIEW_STOPPED
end

# Ready AND its process still running. `PREVIEW_READY` is part of it: a worker still importing has a live
# process but nothing bound, and treating that as alive sent the first preview to a refused port.
preview_alive(w::PreviewWorker)::Bool =
    w.state === PREVIEW_READY && w.proc !== nothing && process_running(w.proc)

"""
    preview_request(img, params, region; value_name) -> Dict

Build the worker's `preview` message for an image. Resolves the input zarr the same way the
segmentation task does — through `img_filepath` on the task's `valueName` — so a preview reads
exactly the image version the run would.

`region` is the viewer's report: `xy` (level-0 pixel bounds), `z`, `t`, `ndisplay`. The worker owns
the decision of what that becomes (`preview_region_bounds`): one z-plane, clamped to the image, with
a 2D fallback flagged when the viewer is in 3D. Julia does not second-guess it — one place decides.

The output value_name is the REAL one, unsuffixed — the preview writes no store, so a suffix would
only stop the preview layer from sharing a stem with `({vn}) Labels`, which is exactly what makes
the two evict each other instead of stacking.
"""
function preview_request(img::CciaImage, params::AbstractDict, region::AbstractDict;
                         value_name::AbstractString = VERSIONED_DEFAULT_VAL,
                         fun_name::AbstractString = "")::Dict{String,Any}
    in_value_name = string(get(params, "valueName", VERSIONED_DEFAULT_VAL))
    im_path = img_filepath(img, in_value_name)
    isnothing(im_path) && error("no image filepath for valueName='$in_value_name'")
    preview_request(im_path, img._dir, params, region;
                    value_name = value_name, fun_name = fun_name,
                    channel_names = something(channel_names(img; value_name = in_value_name), String[]))
end

"""
    preview_request(im_path, task_dir, params, region; value_name) -> Dict

The explicit-paths form. The API layer uses this with the store the VIEWER currently has open, rather
than re-resolving from `ccid.json`: the region comes from that same open layer's `corner_pixels`, so
resolving the pixels independently could pair a region with a differently-shaped version of the image
(a drift-corrected store is padded larger than its source) and silently preview the wrong area. One
store supplies both, or neither.

The API separately refuses to preview at all when the open version isn't the one the task would read —
see `api/src/preview_api.jl`. That check is what makes this pairing safe rather than merely consistent.

`channel_names` is the DISPLAY name per channel index, and Julia has to supply it: `ccid.json` is
authoritative for channel names (they are user-editable), so it is the only half of this conversation
that knows them. The worker used to read them from the store's OME-XML instead, which is a different copy
— on a real image that copy still said `CH1..CH4` while the viewer, named from `ccid.json`, showed
`SHG`/`nuc-GFP`/`mem-TOM`/`CD169-Kat`. The corrected layer was therefore called `CH3 AF`, and its
`source` pointed at a layer named `CH3` that does not exist, so the colormap mirror silently found
nothing and every corrected channel rendered GREY — the one thing that makes it useless to compare
against its original. Same shape as the calibration rule: several copies exist, exactly one is
authoritative, and nobody re-derives it.
"""
function preview_request(im_path::AbstractString, task_dir::AbstractString,
                         params::AbstractDict, region::AbstractDict;
                         value_name::AbstractString = VERSIONED_DEFAULT_VAL,
                         fun_name::AbstractString = "",
                         channel_names::AbstractVector{<:AbstractString} = String[],
                         compare::Union{AbstractDict,Nothing} = nothing)::Dict{String,Any}
    req = Dict{String,Any}(
        "type"            => "preview",
        "imPath"          => String(im_path),
        "taskDir"         => String(task_dir),
        "outputValueName" => String(value_name),
        "region"          => Dict{String,Any}(String(k) => v for (k, v) in region),
        "params"          => Dict{String,Any}(String(k) => v for (k, v) in params),
    )
    isempty(channel_names) || (req["channelNames"] = String[String(n) for n in channel_names])
    # which compute to run. The worker dispatches on it (`preview_worker._BACKENDS`) because the params
    # alone cannot say: a `models` bag means cellpose and AF channel roles mean AF correction,
    # and inferring the task from the shape of its params is exactly the guess `task_previewable`
    # exists to replace.
    isempty(fun_name) || (req["funName"] = String(fun_name))
    # one model of a comparison: `{id, reference}` (`preview_worker._labels_reply`)
    compare === nothing || (req["compare"] = Dict{String,Any}(
        "id" => string(get(compare, "id", "")), "reference" => get(compare, "reference", false) === true))
    req
end

"""
    preview_reply_payload(reply; value_name) -> Dict

Build the JSON body the API returns to the FE from a worker reply.

Two kinds of layer live in a reply — asserted separately so field-name discipline is enforced in
ONE place rather than at runtime. A LABELS preview carries `layers` (a segmentation mask on disk,
one entry with `kind='labels'`) and the browser fetches it through
`/api/viewer/slab?labels=<vn>&preview=1`. An AF preview carries `previewImages` (one entry per
CORRECTED channel, no `kind` field — the whole array IS `image`) and the browser swaps each source
channel's slab URL through `/api/viewer/slab?preview_af=1&sourceChannel=N`. Both ride the same slab
reader as their non-preview counterparts, so this route is small on purpose.

A reply must carry at least one — an empty reply is a bug in the backend, not a valid case. The
labels path never sets `previewImages` and the AF path never sets `layers`, so exclusivity is a
runtime invariant, not a schema one; both being present is not asserted against, because a future
composite backend could legitimately return both.
"""
function preview_reply_payload(reply::AbstractDict;
                               value_name::AbstractString = VERSIONED_DEFAULT_VAL)::Dict{String,Any}
    layers = get(reply, "layers", nothing)
    preview_images = get(reply, "previewImages", nothing)
    has_layers = layers isa AbstractVector && !isempty(layers)
    has_images = preview_images isa AbstractVector && !isempty(preview_images)
    (has_layers || has_images) ||
        error("preview reply has no 'layers' and no 'previewImages'")
    if has_layers
        for (i, l) in enumerate(layers)
            l isa AbstractDict || error("preview layer $i is not a dict")
            for key in ("kind", "name", "valueName", "path", "shape", "axes")
                haskey(l, key) || error("preview layer $i is missing '$key'")
            end
            haskey(l, "block") &&
                error("preview layer $i still carries an inline 'block' — protocol 13+ previews are on disk")
            kind = String(l["kind"])
            kind in ("labels", "image") ||
                error("preview layer $i has unknown kind '$kind' (expected labels or image)")
        end
    end
    if has_images
        for (i, m) in enumerate(preview_images)
            m isa AbstractDict || error("previewImages[$i] is not a dict")
            for key in ("sourceChannel", "valueName", "path", "shape", "axes")
                haskey(m, key) || error("previewImages[$i] is missing '$key'")
            end
            haskey(m, "block") &&
                error("previewImages[$i] still carries an inline 'block' — protocol 14+ previews are on disk")
        end
    end
    Dict{String,Any}(
        "layers"        => has_layers ? layers         : Any[],
        "previewImages" => has_images ? preview_images : Any[],
        "region"        => get(reply, "region", Dict{String,Any}()),
        "valueName"     => String(get(reply, "valueName", value_name)),
        "funName"       => String(get(reply, "funName", "")),
    )
end
