using Cecelia
using HTTP
using JSON3
using Reseau: TLS

# ── Bootstrap ─────────────────────────────────────────────────────────────────

# This user's port slot (app/src/ports.jl): inherited from the launcher when it resolved one, else
# resolved here. FIRST, before any include — several files build port-holding handles at include time
# (`_RUNNER` in runner_api.jl), and one built before this line points at slot 0, i.e. possibly at
# another session's runner, which Quit then stops. Children read the slot from the env this sets.
# Skipped under CECELIA_NO_SERVE (tests, REPL): nothing binds, so the slot-0 numbers are only labels.
get(ENV, "CECELIA_NO_SERVE", "") == "1" || Cecelia.resolve_port_slot!()

init_cecelia!()

# Load user drop-in task modules from <config_dir>/modules (no rebuild needed). Safe/never-throws;
# a broken module is logged, not fatal. See docs/CUSTOM_MODULES.md.
Cecelia.load_custom_modules!()

# ── Sub-modules ───────────────────────────────────────────────────────────────

include("tls.jl")             # self-signed dev cert bootstrap for HTTP/2 via ALPN
include("movie_config.jl")    # MovieConfig / MovieRecordConfig / MovieBatchConfig — used from sockets.jl onward
include("sockets.jl")
include("routes.jl")
include("movie_helpers.jl")   # shared movie / legend / view helpers (formerly napari_api.jl)
include("preview_api.jl")     # task preview; the browser viewer is authoritative for the open image
include("observer_api.jl")
include("gating_api.jl")
include("gating_overlays.jl")   # a layer from another image / segmentation on a gate plot (plotdata + plot-image)
include("plotting_api.jl")
include("tracking_api.jl")
include("task_validate_api.jl")     # POST /api/tasks/validate — uses _gating_image (gating_api.jl)
include("pixi_bin.jl")       # _find_pixi — the one pixi lookup (update_api.jl + system_api.jl)
include("update_api.jl")
include("system_api.jl")    # /api/system/envs — opt-in pixi env probe + install job (cellpose-v3 on Mac)
include("plugins_api.jl")   # plugin install/remove; uses update_api.jl's Downloads + routes.jl's payload
include("maintenance_api.jl")
include("repl_api.jl")
include("runner_api.jl")     # detached task runner; uses repl_api.jl's _GIT_COMMIT for staleness
include("notebooks_api.jl")
include("movies_api.jl")     # movie registry; builds on routes.jl's movies-dir + name guard
include("vault_api.jl")         # shared model-vault primitives (used by the two below)
include("optical_flow_api.jl")
include("denoise_api.jl")
include("image_geometry.jl")
include("image_render.jl")   # builds on image_geometry.jl
include("shader_constants.jl") # the defaults the viewer, its shaders and the movie renderer share
include("overlay_author.jl") # resolves populations/tracks into the primitives' columnar shape
include("viewer_api.jl")     # browser WebGPU renderer: volume slabs + display metadata
include("thumbnails_api.jl") # image-table thumbnails + set montage, on image_render.jl
include("movie_render.jl")   # the offline renderer's timelapse sweep — builds on image_render.jl + read_slab
include("movie_rail.jl")     # movie rail (record button + batch) routed through the offline renderer, off napari
include("movie_rois.jl")     # Record → What: ROIs — one movie per ROI of a set (+ contact sheet), on the rail's preparation
include("behaviour_cards.jl") # shared filmstrip renderer for cell/motif/hmm cards (docs/todo/BEHAVIOUR_CARDS_PLAN.md Decision 5)
include("cell_cards_api.jl") # /api/cell_cards — snapshot cards on the offline renderer (docs/todo/CELL_CARDS_PLAN.md)
include("gate_plot_render.jl") # the gate plot as a PNG — pure raster (uses overlay_author.jl::hex_to_rgb)
include("gating_views_api.jl") # /api/gating/plot-image + cells-image — gating as pictures for MCP clients
include("motif_cards_api.jl") # /api/motif_cards — motif-class snapshot cards (docs/todo/BEHAVIOUR_CARDS_PLAN.md Phase 2)
include("hmm_state_cards_api.jl") # /api/hmm_state_cards — HMM-state snapshot cards (docs/todo/BEHAVIOUR_CARDS_PLAN.md Phase 3)
include("app_api.jl")
include("storage_api.jl")
include("setup_api.jl")
include("captures_api.jl")   # bidirectional context — share-in capture envelopes (BIDIR_CONTEXT_PLAN Part 2)
include("marks_api.jl")      # bidirectional context — point-out marks (BIDIR_CONTEXT_PLAN Part 3)
include("viewer_nav_api.jl") # viewer navigation — Claude → browser (RUBBER_DUCK_FIT_PLAN P2)
include("rois_api.jl")       # ROI list + reviews (ROI_TRIAGE_PLAN)
include("figures_api.jl")    # still figures in {proj}/figures/, one registry with the movies (FIGURES_PLAN)
include("blackboard_api.jl") # bidirectional context — Blackboard entries (BIDIR_CONTEXT_PLAN Part 4)
include("blackboard_run_review.jl") # agent run records: per-section verdicts (AGENT_RUN_REVIEW_PLAN P2)
include("blackboard_plot_notes.jl") # notes on a canvas plot, the user resolves (WORKBENCH_PLAN step 3)
include("viewer_request.jl") # ask the open viewer — request/answer over WS (screenshot, view, landscape)
include("gpu_lend.jl")       # lend the GPU: open viewers free their VRAM for an offline movie render
include("landscape_api.jl")  # bidirectional context — landscape heatmap (BIDIR_CONTEXT_PLAN PR #6, Decision 14)
include("push_api.jl")       # bidirectional context — Part 5 push pairing (BIDIR_PUSH_PLAN PR #1)
include("push_writer.jl")    # bidirectional context — Part 5 push writer (BIDIR_PUSH_PLAN PR #2)
include("labels_api.jl")     # bidirectional context — cell/track id enumeration (uses gating_api.jl::_gating_image)
include("label_edits_api.jl")   # hand edits on a mask: the log laid over every mask read, and the Edit routes
include("track_edits_api.jl")   # hand edits of tracks, in the same log
include("labels_by_category_api.jl")  # linked brushing category-source (cell-scope) (LINKED_BRUSHING_PLAN.md P2)
include("plots_registry_api.jl") # bidirectional context — live plot registry for list_open_plots MCP (BIDIR PR #8)
include("kiwi_refs.jl")      # Kiwi — does a KiwiRef name a real object? (KIWI_ASSISTANT_PLAN Phase 2; needs the captures/blackboard/landscape/plots files above)
include("kiwi_turn.jl")      # Kiwi — one structured, validated assistant turn (KIWI_ASSISTANT_PLAN Phase 3)
include("kiwi_api.jl")       # Kiwi — the cockpit's turn routes: background run, WS steps, kept replies (Phase 4)
include("review_turn.jl")    # model review turns — the pieces the claim and acquisition reviews share
include("claim_review.jl")   # claim recital — the one model turn, run as a Kiwi turn with the analyst's reasoning withheld
include("acq_review.jl")     # test-acquisition check — the one model turn on a set's plan, the user's reasoning withheld
include("leads.jl")          # find leads — a run's two model turns, its ledger and its entry (FIND_LEADS_PLAN)
include("kiwi_profile_api.jl") # Kiwi profile roster + picker (LOGIN_CREDENTIAL_ISOLATION_PLAN P3 + P6)
include("profile_settings_api.jl") # Per-profile settings (USER_PROFILE_PLAN Phase 4)
include("hpc_api.jl")          # Settings → HPC: site/profile/project settings + connection test (HPC_PLAN P1)

# ── WS broadcast ──────────────────────────────────────────────────────────────

# Outbound broadcast is DECOUPLED from the caller, with a PER-CLIENT queue. Task events fan out on
# every log/progress/status line from many worker threads; writing sockets inline would (a) let
# concurrent worker threads write the SAME socket at once (frame corruption) and (b) let one
# slow/half-open client BLOCK a worker — which stalls a pool slot and, cascaded, leaves every task
# stuck at :queued. Instead each client gets its own bounded queue drained by its own background
# task: callers enqueue a pre-serialised frame per client (non-blocking, DROP on overflow), so a
# stuck client backs up ONLY its own queue and is dropped alone — it can neither block a worker nor,
# via head-of-line blocking on a shared sender, freeze telemetry for the other clients. WS telemetry
# is lossy-safe (the console reconciles from GET /api/tasks); a worker thread must never block on WS I/O.
const _WS_OUT_CAP      = 4096
const _ws_clients      = Dict{Any,Channel{String}}()   # ws => its private outbound queue
const _ws_clients_lock = ReentrantLock()

# ── WS client identity + disconnect hooks (BIDIR PR #8) ───────────────────────
# The frontend sends `{type:"viewer:hello", clientId}` on every WS connect (see stores/ws.ts's
# `wsClientId`). We stamp that id against the ws object so per-tab bags (today: the plot registry
# in `plots_registry_api.jl`; tomorrow: any registry that wants "the tab I registered under went
# away") can key their cleanup by clientId. The disconnect hook is the reusable primitive — one
# push_ + one snapshot-and-fire in `handle_ws`'s finally block, and every future consumer
# subscribes without touching this file again.
const _ws_client_ids       = Dict{Any,String}()
const _ws_disconnect_hooks = Function[]

set_ws_client_id!(ws, id::AbstractString) = lock(_ws_clients_lock) do
    _ws_client_ids[ws] = String(id)
end

ws_client_id(ws)::Union{String,Nothing} = lock(_ws_clients_lock) do
    get(_ws_client_ids, ws, nothing)
end

"""
    register_ws_disconnect_hook!(cb::Function)

Register a callback invoked when a WS client disconnects. Signature:
`hook(ws, client_id::Union{String,Nothing})`. Hooks run OUTSIDE `_ws_clients_lock` so a hook may
take its own lock safely. Exceptions inside a hook are logged and swallowed — one broken hook must
not stop the others or leave the finally block half-done.
"""
function register_ws_disconnect_hook!(cb::Function)
    push!(_ws_disconnect_hooks, cb)
    cb
end

# Register the plot-registry cleanup hook here (not from `plots_registry_api.jl`) because the
# registry module is included ABOVE this block, before `register_ws_disconnect_hook!` exists. The
# hook function itself lives in that module; only the wiring lives here — same pattern as
# `subscribe_chain_frames!(broadcast_ws)` a few lines further down.
register_ws_disconnect_hook!(_plots_registry_ws_disconnect_hook)

# One sender per client: drains that client's queue in order and writes frames. Exits when the queue
# is closed (on disconnect) or a send fails; either way the client is removed.
function _ws_client_sender(ws, q::Channel{String})
    try
        for json in q
            HTTP.WebSockets.send(ws, json)
        end
    catch
        # send failed / client gone — drop it (handle_ws's finally also cleans up on the receive side)
        lock(_ws_clients_lock) do; delete!(_ws_clients, ws); end
        try; close(ws); catch; end
    end
end

function broadcast_ws(msg::Dict)
    json   = JSON3.write(msg)
    queues = lock(_ws_clients_lock) do; collect(values(_ws_clients)); end
    for q in queues
        # non-blocking, per-client: skip this frame for a client whose queue is full (it's stuck),
        # never block the caller (a worker thread). The check-then-put race can only ever cost a
        # microsecond wait behind a HEALTHY client's drain, never a block behind a stuck one.
        isopen(q) && Base.n_avail(q) < _WS_OUT_CAP && try; put!(q, json); catch; end
    end
    nothing
end

# ── Server-log tee → WS (the "pixi console" in the browser) ─────────────────────
# The console streams the backend's OWN @info/@warn/@error (startup banner, handler faults, napari
# warnings, …), not just task logs — plus, since the log rail landed, every line the napari bridge,
# the preview worker and the notebook server print, and everything the detached runner says over its
# own stream. Installed in `start()` only (never under CECELIA_NO_SERVE) so the test harness keeps
# the plain logger.
#
# The logger, the record shape and the ring all live in the PACKAGE (`app/src/log_stream.jl`), because
# the runner needs the identical three and a second copy is how the two consoles would drift. This
# file supplies only the SINK: stamp into the ring, broadcast the stamped record.
const _log_ring = Cecelia.LogRing()

# One record → the ring (which stamps `seq` + `ts`) → the wire. The BROADCAST carries the stamped copy,
# so a client can spot a gap in `seq` and ask for it; see `LogRing`'s docstring for why log lines need
# that when task frames do not.
function _log_sink(rec::Dict{String,Any})
    stamped = Cecelia.log_ring_push!(_log_ring, rec)
    broadcast_ws(merge(stamped, Dict{String,Any}("type" => "server:log")))
end

_install_log_tee!() = Cecelia.install_log_tee!(_log_sink)

# GET /api/logs/recent[?since=<seq>] → { logs: [{seq,ts,level,source,message,detail?}, …], seq, ringId }
# `since` omitted → the whole ring (a cold console's backfill); `since=n` → only what came after, which
# is how a client repairs a gap it detected in the live stream without re-adding what it already has.
# `ringId` tells a client whether its cursor still refers to THIS ring — see `LogRing`.
function api_logs_recent(req::HTTP.Request)
    since = tryparse(Int, get(HTTP.queryparams(HTTP.URI(req.target)), "since", "0"))
    logs  = Cecelia.log_ring_since(_log_ring, since === nothing ? 0 : max(since, 0))
    200, JSON3.write((; logs = logs, seq = Cecelia.log_ring_seq(_log_ring),
                        ringId = Cecelia.log_ring_id(_log_ring)))
end

# ── Chain event → WS bridge ───────────────────────────────────────────────────
# The frames themselves — and the terminal-outcome banking that goes with them — are built by
# `subscribe_chain_frames!` in the package, so the detached runner emits byte-identical frames from its
# own process rather than carrying a second copy of this. That copy is the thing to avoid: the builder
# BANKS (`record_task_outcome!`), and a chain run emits no `task:status` at all, so this is one of only
# two carriers that can make a chain node's outcome recoverable. See app/src/runner/chain_frames.jl.
#
# Registered unconditionally, for the in-process path (the runner disabled, or a chain that fell back).
# When a chain runs on the runner these never fire here — the events happen in that process — and the
# frames arrive over the relay instead.
subscribe_chain_frames!(broadcast_ws)

# ── HTTP router ───────────────────────────────────────────────────────────────

# Routing is a LOOKUP TABLE, not an if/elseif chain. It used to be one — 156 branches — and that
# cost 42s of a 53s server boot, on every restart (measured with --trace-compile-timing; it showed
# up as ONE method, the handle_stream closure that inlines the chain). Compiling the chain forces
# the compiler to infer EVERY handler call even though exactly one runs. With a table only the
# invoked handler compiles: boot 54s -> 11s, compile 50s -> 6s.
#
# Splitting the chain into per-method functions does NOT fix it — measured, no change — because it
# is still one compilation request over the same call tree. The win comes from never putting all
# the handler calls in one inferable unit. (Same shape as the 8k-line @testset that cost ~90s of a
# 200s test run: one oversized unit dominating compilation.)
#
# Add a route by adding a table entry. Do NOT merge these back into a chain — the
# "HTTP router — the full route table still dispatches" testset pins every path.
function handle_http(req::HTTP.Request, body_bytes::Vector{UInt8})
    target = String(req.target)
    path   = split(HTTP.URI(target).path, '?')[1]
    method = req.method

    table = method == "GET"  ? _GET_ROUTES :
            method == "POST" ? _POST_ROUTES : nothing
    table === nothing && return 405, JSON3.write((; error="Method not allowed: $method"))

    handler = get(table, path, nothing)   # SubString hashes as its String — no copy per request
    handler === nothing && return 404, JSON3.write((; error = _no_route_text(req, path)))
    bad = _bad_request_uid(req, path, isempty(body_bytes) ? "" : String(copy(body_bytes)))
    bad === nothing || return _bad_uid_response(bad)
    # Bind who's asking for the whole handler, so a writer stamps `author_stamp()` without threading it.
    _with_request_author(() -> handler(req, body_bytes), req)
end

# The 404 for a path no table holds. A Claude session's MCP servers load their routes when they start, so
# one that outlives an update keeps calling a route the update renamed: say so, since a bare 404 reads as
# "the app was closed". A handler's own 404 (no such image) never comes through here. The MCP client says
# the same for an app too old to (`http_json`, mcp/cecelia_mcp/client.py).
_no_route_text(req::HTTP.Request, path::AbstractString)::String = "Not found: $path" * (_from_claude(req) ?
    " — this session's Cecelia tools and the running app are from different versions, so nothing was done. " *
    "Tell the user to restart this Claude session (and Cecelia, if the app is the older one), then call it again." : "")

# Run `f` with REQUEST_VIA / REQUEST_CALLER bound from `req`'s headers. Used for every HTTP request AND
# for a WebSocket upgrade — the bindings then hold for the whole connection, so a `task:run` from the
# autonomous MCP (which marks its /ws connect like its HTTP calls) is stamped `via: claude`, not "app".
function _with_request_author(f, req::HTTP.Request)
    via = _from_claude(req) ? "claude" : "app"
    caller = via == "claude" ?
        request_caller(HTTP.header(req, "X-Cecelia-Model", ""), HTTP.header(req, "X-Cecelia-Session", "")) :
        REQUEST_CALLER[]
    Base.ScopedValues.with(f, REQUEST_VIA => via, REQUEST_CALLER => caller)
end

# A request from a Claude session (the MCP observer / autonomous servers mark every call, HTTP and
# WebSocket alike — mcp/cecelia_mcp/client.py `claude_headers`). A label, not a credential: the API
# token is the gate; this says who is asking, for stamping and for the AI switch.
_from_claude(req::HTTP.Request)::Bool = HTTP.header(req, "X-Cecelia-Client", "") == "claude"

# The AI switch on a route that hands out a model path or touches a Claude login (AI_SURFACES_AUDIT.md
# §8.7.3): with AI off for the active profile it answers 403 `{error, setBy}` and never runs the handler.
# Logout, cancel and the conversation purge stay open — they remove credentials.
_ai_gated(handler::Function) = function (req, body_bytes)
    refusal = Cecelia.ai_refusal()
    refusal === nothing ? handler(req, body_bytes) : (403, JSON3.write(refusal))
end

# ── GET ─────────────────────────────────────────────────────────────────────
const _GET_ROUTES = Dict{String, Function}(
    "/api/health" => (req, body_bytes) -> (200, JSON3.write((; ok=true, version="CeceliaAPI"))),
    "/api/diagnostics" => (req, body_bytes) -> (api_diagnostics(req)),
    "/api/app/worktrees" => (req, body_bytes) -> (api_app_worktrees(req)),
    "/api/diagnostics/packages" => (req, body_bytes) -> (api_packages(req)),
    "/api/version" => (req, body_bytes) -> (api_version(req)),
    "/api/update/check" => (req, body_bytes) -> (api_update_check(req)),
    "/api/system/envs" => (req, body_bytes) -> (api_system_envs(req)),
    "/api/system/weights" => (req, body_bytes) -> (api_system_weights(req)),   # ARCH-EXEMPT: manual status of the model-weights job (curl / script); installer, boot and preview start it
    "/api/setup/defaults" => (req, body_bytes) -> (api_setup_defaults(req)),
    "/api/setup/validate" => (req, body_bytes) -> (api_setup_validate(req)),
    "/api/projects" => (req, body_bytes) -> (api_projects_list(req)),
    "/api/projects/bundles" => (req, body_bytes) -> (api_projects_bundles(req)),
    "/api/projects/bundle-info" => (req, body_bytes) -> (api_projects_bundle_info(req)),
    "/api/fs/list" => (req, body_bytes) -> (api_fs_list(req)),
    "/api/images" => (req, body_bytes) -> (api_images_list(req)),
    "/api/images/meta" => (req, body_bytes) -> (api_images_meta(req)),
    # Not under /api/images: it answers for sets and projects too, and it is the only route that
    # starts from a uid with no project in hand (see api_objects_find).
    "/api/objects/find" => (req, body_bytes) -> (api_objects_find(req)),
    "/api/images/tasklog" => (req, body_bytes) -> (api_images_tasklog(req)),
    "/api/tasks/history" => (req, body_bytes) -> (api_tasks_history(req)),
    "/api/tasks/recent" => (req, body_bytes) -> (api_tasks_recent(req)),
    "/api/qc/cohort" => (req, body_bytes) -> (api_qc_cohort(req)),
    "/api/qc/cohort/runs" => (req, body_bytes) -> (api_qc_cohort_runs(req)),
    "/api/qc/cohort/state" => (req, body_bytes) -> (api_qc_cohort_state(req)),
    "/api/claim/checks" => (req, body_bytes) -> (api_claim_checks(req)),
    "/api/claim/open" => (req, body_bytes) -> (api_claim_open(req)),
    "/api/acqcheck" => (req, body_bytes) -> (api_acqcheck(req)),
    "/api/leads/status" => (req, body_bytes) -> (api_leads_status(req)),
    "/api/analysis/lineage" => (req, body_bytes) -> (api_analysis_lineage(req)),
    "/api/analysis/board-provenance" => (req, body_bytes) -> (api_analysis_board_provenance(req)),
    "/api/analysis/methods" => (req, body_bytes) -> (api_analysis_methods(req)),
    "/api/analysis/populations" => (req, body_bytes) -> (api_analysis_populations(req)),
    "/api/analysis/boards" => (req, body_bytes) -> (api_analysis_boards(req)),
    # NB same path as the POST autosave, different method — the cheap reload behind a 409'd write and
    # the boards:changed broadcast (see api_projects_boards_get).
    "/api/projects/boards" => (req, body_bytes) -> (api_projects_boards_get(req)),
    "/api/canvas/units" => (req, body_bytes) -> (api_canvas_units(req)),
    "/api/blackboard/plot-notes" => (req, body_bytes) -> (api_blackboard_plot_notes(req)),   # notes on canvas plots
    "/api/analysis/measures" => (req, body_bytes) -> (api_analysis_measures(req)),
    "/api/analysis/behaviour" => (req, body_bytes) -> (api_analysis_behaviour(req)),
    "/api/analysis/clusters" => (req, body_bytes) -> (api_analysis_clusters(req)),
    "/api/analysis/spatial" => (req, body_bytes) -> (api_analysis_spatial(req)),
    "/api/analysis/chains" => (req, body_bytes) -> (api_analysis_chains(req)),
    "/api/repl/api" => (req, body_bytes) -> (api_repl_api(req)),
    "/api/observer/briefing" => (req, body_bytes) -> (api_observer_briefing(req)),
    "/api/observer/labarchives" => (req, body_bytes) -> (api_observer_labarchives(req)),
    "/api/mcp/connections" => (req, body_bytes) -> (api_mcp_connections(req)),
    "/api/lablog" => (req, body_bytes) -> (api_lablog_read(req)),
    "/api/tasks/definitions" => (req, body_bytes) -> (api_task_definitions(req)),
    "/api/maintenance/patches" => (req, body_bytes) -> (api_maintenance_patches(req)),
    "/api/tasks/custom-modules" => (req, body_bytes) -> (api_custom_modules_status(req)),
    "/api/profiles" => (req, body_bytes) -> (api_view_profiles(req)),
    "/api/tasks/funparams" => (req, body_bytes) -> (api_task_fun_params(req)),
    "/api/tasks/funparams/sources" => (req, body_bytes) -> (api_task_fun_params_sources(req)),
    "/api/pools" => (req, body_bytes) -> (api_pools_list(req)),
    "/api/tasks/threads" => (req, body_bytes) -> (api_task_threads_get(req)),
    "/api/runner/status" => (req, body_bytes) -> (api_runner_status(req)),
    "/api/storage/compressor" => (req, body_bytes) -> (api_compressor_get(req)),
    "/api/storage/layout" => (req, body_bytes) -> (api_store_layout_get(req)),
    "/api/storage/keep-previous-version" => (req, body_bytes) -> (api_keep_previous_version_get(req)),
    "/api/viewer/chunk-cache" => (req, body_bytes) -> (api_viewer_chunk_cache_get(req)),
    "/api/versions" => (req, body_bytes) -> (api_versions_list(req)),
    "/api/versions/inventory" => (req, body_bytes) -> (api_versions_inventory(req)),
    "/api/config/tls" => (req, body_bytes) -> (api_tls_get(req)),
    "/api/config/shared-workstation" => (req, body_bytes) -> (api_shared_workstation_get(req)),
    "/api/config/threads" => (req, body_bytes) -> (api_threads_get(req)),
    "/api/tasks" => (req, body_bytes) -> (api_tasks_list(req)),
    "/api/chains" => (req, body_bytes) -> (api_chains_list(req)),
    "/api/chains/get" => (req, body_bytes) -> (api_chains_get(req)),
    "/api/chains/runs" => (req, body_bytes) -> (api_chains_runs(req)),
    "/api/chains/run" => (req, body_bytes) -> (api_chains_run(req)),
    "/api/chains/suggest" => (req, body_bytes) -> (api_chains_suggest(req)),
    "/api/chains/history-params" => (req, body_bytes) -> (api_chains_history_params(req)),
    "/api/chains/runs/ro-crate" => (req, body_bytes) -> (api_chains_run_ro_crate(req)),
    "/api/logs/recent" => (req, body_bytes) -> (api_logs_recent(req)),
    "/api/observer/status" => (req, body_bytes) -> (api_observer_status(req)),
    "/api/observer/chat"     => _ai_gated((req, body_bytes) -> (api_observer_chat(req))),
    "/api/kiwi/turns" => (req, body_bytes) -> (api_kiwi_turns(req)),
    "/api/preview/status" => (req, body_bytes) -> (api_preview_status(req)),
    "/api/optical-flow/models" => (req, body_bytes) -> (api_optical_flow_models(req)),
    "/api/denoise/models" => (req, body_bytes) -> (api_denoise_models(req)),
    "/api/notebooks" => (req, body_bytes) -> (api_notebooks_list(req)),
    "/api/notebooks/content" => (req, body_bytes) -> (api_notebooks_content(req)),
    "/api/notebooks/status" => (req, body_bytes) -> (api_notebooks_status(req)),
    "/api/notebooks/snapshots" => (req, body_bytes) -> (api_notebooks_snapshots(req)),
    # bidir Blackboard (BIDIR_CONTEXT_PLAN Part 4) — Markdown notes + attached captureIds,
    # versioned like notebooks. Read routes are GET; writes are POSTs below.
    "/api/blackboard" => (req, body_bytes) -> (api_blackboard_list(req)),
    "/api/blackboard/entry" => (req, body_bytes) -> (api_blackboard_entry_get(req)),
    "/api/gating/channels" => (req, body_bytes) -> (api_gating_channels(req)),
    "/api/gating/pop-tree" => (req, body_bytes) -> (api_gating_pop_tree(req)),
    "/api/gating/stats" => (req, body_bytes) -> (api_gating_stats(req)),
    "/api/gating/track-classes" => (req, body_bytes) -> (api_gating_track_classes(req)),
    "/api/rois" => (req, body_bytes) -> (api_rois_list(req)),
    "/api/gating/membership" => (req, body_bytes) -> (api_gating_membership(req)),
    "/api/gating/plotmeta" => (req, body_bytes) -> (api_gating_plotmeta(req)),
    "/api/gating/plotdata" => (req, body_bytes) -> (api_gating_plotdata(req)),
    "/api/gating/summary" => (req, body_bytes) -> (api_gating_summary(req)),
    "/api/gating/plot-image" => (req, body_bytes) -> (api_gating_plot_image(req)),
    "/api/gating/rule-preview" => (req, body_bytes) -> (api_gating_rule_preview(req)),
    "/api/gating/cells-image" => (req, body_bytes) -> (api_gating_cells_image(req)),
    "/api/gating/examples" => (req, body_bytes) -> (api_gating_examples(req)),
    "/api/images/geometry" => (req, body_bytes) -> (api_image_geometry(req)),
    "/api/images/stores" => (req, body_bytes) -> (api_image_stores(req)),
    "/api/images/thumbnail" => (req, body_bytes) -> (api_image_thumbnail(req)),
    "/api/sets/thumbnails" => (req, body_bytes) -> (api_set_thumbnails(req)),
    "/api/sets/experiment-design" => (req, body_bytes) -> (api_sets_experiment_design(req)),
    "/api/data-source" => (req, body_bytes) -> (api_data_source(req)),
    "/api/viewer/meta" => (req, body_bytes) -> (api_viewer_meta(req)),
    "/api/viewer/gpu-lend" => (req, body_bytes) -> (api_viewer_gpu_lend_get()),   # is an offline render holding the GPU
    "/api/viewer/overlays" => (req, body_bytes) -> (api_viewer_overlays(req)),
    "/api/viewer/pop-types" => (req, body_bytes) -> (api_viewer_pop_types(req)),
    "/api/viewer/skeletons" => (req, body_bytes) -> (api_viewer_skeletons(req)),
    "/api/viewer/spatial-graphs" => (req, body_bytes) -> (api_viewer_spatial_graphs(req)),
    "/api/viewer/region-edges" => (req, body_bytes) -> (api_viewer_region_edges(req)),
    "/api/viewer/props" => (req, body_bytes) -> (api_viewer_props_get(req)),
    "/api/viewer/marks" => (req, body_bytes) -> (api_viewer_marks_list(req)),
    # bidir PR #8 — live plot registry read (MCP `list_open_plots`); browser populates via the two POSTs.
    "/api/viewer/plots" => (req, body_bytes) -> (api_viewer_plots_list(req)),
    "/api/viewer/captures" => (req, body_bytes) -> (api_viewer_captures_list(req)),
    "/api/viewer/capture" => (req, body_bytes) -> (api_viewer_capture_get(req)),
    "/api/push/target" => (req, body_bytes) -> (api_push_target_get(req)),
    "/api/labels/ids" => (req, body_bytes) -> (api_labels_ids(req)),
    "/api/labels/edits" => (req, body_bytes) -> (api_label_edits_get(req)),
    "/api/labels/edits/cell" => (req, body_bytes) -> (api_label_edits_cell(req)),
    "/api/labels/edits/tracks" => (req, body_bytes) -> (api_label_edits_tracks(req)),
    "/api/plots/cluster-map" => (req, body_bytes) -> (api_plots_cluster_map(req)),
    "/api/plots/pop-positions" => (req, body_bytes) -> (api_plots_pop_positions(req)),
    "/api/plots/definitions" => (req, body_bytes) -> (api_plot_definitions(req)),
    "/api/plots/populations" => (req, body_bytes) -> (api_plot_populations(req)),
    "/api/plots/attrs" => (req, body_bytes) -> (api_plot_attrs(req)),
    "/api/tracking/motion-dims" => (req, body_bytes) -> (api_motion_dims(req)),
    "/api/tracking/issues" => (req, body_bytes) -> (api_track_issues(req)),
    "/api/tracking/paths" => (req, body_bytes) -> (api_track_paths(req)),
    "/api/tracking/diagnostics" => (req, body_bytes) -> (api_track_diagnostics(req)),
    "/api/tracking/selection" => (req, body_bytes) -> (api_track_selection(req)),
    "/api/tracking/detections" => (req, body_bytes) -> (api_track_detections(req)),
    "/api/storage/summary" => (req, body_bytes) -> (api_storage_summary(req)),
    "/api/movies" => (req, body_bytes) -> (api_movies_list(req)),
    "/api/movies/meta" => (req, body_bytes) -> (api_movies_meta_get(req)),
    "/api/figures/style" => (req, body_bytes) -> (api_figures_style_get(req)),
    # Kiwi profile roster + terminal one-liner (LOGIN_CREDENTIAL_ISOLATION_PLAN P3 + P6).
    "/api/kiwi/profiles"          => (req, body_bytes) -> (api_kiwi_profiles_list(req)),
    "/api/kiwi/terminal/command"  => _ai_gated((req, body_bytes) -> (api_kiwi_terminal_command(req))),
    "/api/kiwi/profiles/auth"     => _ai_gated((req, body_bytes) -> (api_kiwi_profiles_auth(req))),
    "/api/kiwi/profiles/login"    => (req, body_bytes) -> (api_kiwi_profiles_login_status(req)),
    # Per-profile settings (USER_PROFILE_PLAN Phase 4). Hydrates the frontend Pinia store on launch.
    "/api/profile/settings"       => (req, body_bytes) -> (api_profile_settings_get(req)),
    "/api/hpc/settings"           => (req, body_bytes) -> (api_hpc_settings_get(req)),
    "/api/hpc/env"                => (req, body_bytes) -> (api_hpc_env_get(req)),
    "/api/hpc/nodes"              => (req, body_bytes) -> (api_hpc_nodes(req)),
)

# ── POST ─────────────────────────────────────────────────────────────────────
const _POST_ROUTES = Dict{String, Function}(
    "/api/pools/set" => (req, body_bytes) -> (api_pool_set(body_bytes)),
    "/api/tasks/threads/set" => (req, body_bytes) -> (api_task_threads_set(body_bytes)),
    "/api/runner/restart" => (req, body_bytes) -> (api_runner_restart(body_bytes)),
    "/api/runner/enabled" => (req, body_bytes) -> (api_runner_set_enabled(body_bytes)),
    "/api/storage/compressor/set" => (req, body_bytes) -> (api_compressor_set(body_bytes)),
    "/api/storage/layout/set" => (req, body_bytes) -> (api_store_layout_set(body_bytes)),
    "/api/storage/keep-previous-version/set" => (req, body_bytes) -> (api_keep_previous_version_set(body_bytes)),
    "/api/viewer/chunk-cache/set" => (req, body_bytes) -> (api_viewer_chunk_cache_set(body_bytes)),
    "/api/config/tls/set" => (req, body_bytes) -> (api_tls_set(body_bytes)),
    "/api/config/shared-workstation/set" => (req, body_bytes) -> (api_shared_workstation_set(body_bytes)),
    "/api/config/threads/set" => (req, body_bytes) -> (api_threads_set(body_bytes)),
    "/api/tasks/custom-modules/reload" => (req, body_bytes) -> (api_custom_modules_reload(body_bytes)),
    "/api/tasks/validate" => (req, body_bytes) -> (api_task_validate(req, body_bytes)),
    "/api/tasks/write-check" => (req, body_bytes) -> (api_task_write_check(body_bytes)),
    "/api/plugins/install" => (req, body_bytes) -> (api_plugins_install(body_bytes)),
    "/api/plugins/install-local" => (req, body_bytes) -> (api_plugins_install_local(body_bytes)),
    "/api/plugins/remove"  => (req, body_bytes) -> (api_plugins_remove(body_bytes)),
    "/api/profiles/save" => (req, body_bytes) -> (api_view_profile_save(body_bytes)),
    "/api/profiles/delete" => (req, body_bytes) -> (api_view_profile_delete(body_bytes)),
    "/api/projects/create" => (req, body_bytes) -> (api_projects_create(body_bytes)),
    "/api/projects/load" => (req, body_bytes) -> (api_projects_load(body_bytes)),
    "/api/projects/boards" => (req, body_bytes) -> (api_projects_boards(body_bytes)),
    "/api/projects/animations" => (req, body_bytes) -> (api_projects_animations(body_bytes)),
    "/api/projects/canvases" => (req, body_bytes) -> (api_projects_canvases(body_bytes)),
    "/api/board-assets/save" => (req, body_bytes) -> (api_board_asset_save(body_bytes)),
    "/api/board-assets/delete" => (req, body_bytes) -> (api_board_asset_delete(body_bytes)),
    "/api/board-assets/copy" => (req, body_bytes) -> (api_board_asset_copy(body_bytes)),
    "/api/cell_cards" => (req, body_bytes) -> (api_cell_cards(body_bytes)),
    "/api/motif_cards" => (req, body_bytes) -> (api_motif_cards(body_bytes)),
    "/api/hmm_state_cards" => (req, body_bytes) -> (api_hmm_state_cards(body_bytes)),
    "/api/projects/rename" => (req, body_bytes) -> (api_projects_rename(body_bytes)),
    "/api/projects/delete" => (req, body_bytes) -> (api_projects_delete(body_bytes)),
    # Project ownership (USER_PROFILE_PLAN Phase 5): claim adds the active profile to `owners`;
    # unclaim removes it; share clears every owner. Empty/missing `owners` = visible to all (Decision 8).
    "/api/projects/claim"   => (req, body_bytes) -> (api_projects_claim(body_bytes)),
    "/api/projects/unclaim" => (req, body_bytes) -> (api_projects_unclaim(body_bytes)),
    "/api/projects/share"   => (req, body_bytes) -> (api_projects_share(body_bytes)),
    "/api/sets/create" => (req, body_bytes) -> (api_sets_create(body_bytes)),
    "/api/sets/rename" => (req, body_bytes) -> (api_sets_rename(body_bytes)),
    "/api/sets/recipe" => (req, body_bytes) -> (api_sets_recipe(body_bytes)),
    "/api/sets/attr-rules" => (req, body_bytes) -> (api_sets_attr_rules(body_bytes)),
    "/api/sets/experiment-design" => (req, body_bytes) -> (api_sets_experiment_design_save(body_bytes)),
    "/api/data-source" => (req, body_bytes) -> (api_data_source_save(body_bytes)),
    "/api/sets/experiment-design/preview" => (req, body_bytes) -> (api_sets_experiment_design_preview(body_bytes)),
    "/api/sets/delete" => (req, body_bytes) -> (api_sets_delete(body_bytes)),
    "/api/images/register" => (req, body_bytes) -> (api_images_register(body_bytes)),
    "/api/import/scan-legacy" => (req, body_bytes) -> (api_import_scan_legacy(body_bytes)),
    "/api/import/register-legacy" => (req, body_bytes) -> (api_import_register_legacy(body_bytes)),
    "/api/import/scan-immunemap" => (req, body_bytes) -> (api_import_scan_immunemap(body_bytes)),
    "/api/import/register-immunemap" => (req, body_bytes) -> (api_import_register_immunemap(body_bytes)),
    "/api/import/series/probe" => (req, body_bytes) -> (api_import_series_probe(body_bytes)),
    "/api/import/peek-pyramid" => (req, body_bytes) -> (api_import_peek_pyramid(body_bytes)),
    "/api/images/delete" => (req, body_bytes) -> (api_images_delete(body_bytes)),
    "/api/images/move" => (req, body_bytes) -> (api_images_move(body_bytes)),
    "/api/images/version/remove" => (req, body_bytes) -> (api_images_version_remove(body_bytes)),
    "/api/images/analysis/reset" => (req, body_bytes) -> (api_images_analysis_reset(body_bytes)),
    "/api/images/analysis/runs" => (req, body_bytes) -> (api_images_analysis_runs(body_bytes)),
    "/api/images/analysis/runs/delete" => (req, body_bytes) -> (api_images_analysis_runs_delete(body_bytes)),
    "/api/images/attr/create" => (req, body_bytes) -> (api_images_attr_create(body_bytes)),
    "/api/images/attr/delete" => (req, body_bytes) -> (api_images_attr_delete(body_bytes)),
    "/api/images/attr/set" => (req, body_bytes) -> (api_images_attr_set(body_bytes)),
    "/api/images/attr/rename" => (req, body_bytes) -> (api_images_attr_rename(body_bytes)),
    "/api/images/channelnames" => (req, body_bytes) -> (api_images_channelnames(body_bytes)),
    "/api/images/meta/set" => (req, body_bytes) -> (api_images_meta_set(body_bytes)),
    "/api/images/inclusion/set" => (req, body_bytes) -> (api_images_inclusion_set(body_bytes)),
    "/api/qc/cohort/check" => (req, body_bytes) -> (api_qc_cohort_check(body_bytes)),
    "/api/claim/state" => (req, body_bytes) -> (api_claim_state(body_bytes)),
    "/api/claim/check" => (req, body_bytes) -> (api_claim_check(body_bytes)),
    "/api/claim/review" => (req, body_bytes) -> (api_claim_review(body_bytes)),
    "/api/acqcheck/plan" => (req, body_bytes) -> (api_acqcheck_plan(body_bytes)),
    "/api/acqcheck/review" => (req, body_bytes) -> (api_acqcheck_review(body_bytes)),   # AI switch: kiwi_start_turn refuses
    "/api/leads/start" => (req, body_bytes) -> (api_leads_start(body_bytes)),   # AI switch: refused here and by kiwi_start_turn
    "/api/leads/stop" => (req, body_bytes) -> (api_leads_stop(body_bytes)),
    "/api/leads/compare" => (req, body_bytes) -> (api_leads_compare(body_bytes)),   # the MCP tool `compare`, only while a run is finding
    "/api/leads/decide" => (req, body_bytes) -> (api_leads_decide(body_bytes)),
    "/api/leads/plot" => (req, body_bytes) -> (api_leads_plot(body_bytes)),
    "/api/lablog/append" => (req, body_bytes) -> (api_lablog_append(body_bytes)),
    "/api/lablog/capture" => (req, body_bytes) -> (api_lablog_capture(body_bytes)),
    "/api/observer/register" => _ai_gated((req, body_bytes) -> (api_observer_register(body_bytes))),
    "/api/observer/labarchives/set" => (req, body_bytes) -> (api_observer_labarchives_set(body_bytes)),
    "/api/lablog/dismiss" => (req, body_bytes) -> (api_lablog_dismiss(body_bytes)),
    "/api/images/meta/resync" => (req, body_bytes) -> (api_images_meta_resync(body_bytes)),
    "/api/images/labels/delete" => (req, body_bytes) -> (api_images_delete_labels(body_bytes)),
    "/api/images/labels/rename" => (req, body_bytes) -> (api_images_rename_labels(body_bytes)),
    "/api/images/labels/active" => (req, body_bytes) -> (api_images_set_active_labels(body_bytes)),
    "/api/images/handcheck" => (req, body_bytes) -> (api_images_handcheck(body_bytes)),
    "/api/chains/save" => (req, body_bytes) -> (api_chains_save(body_bytes)),
    "/api/chains/create" => (req, body_bytes) -> (api_chains_create(body_bytes)),
    "/api/chains/preflight" => (req, body_bytes) -> (api_chains_preflight(body_bytes)),
    "/api/analysis/gate-edits" => (req, body_bytes) -> (api_analysis_gate_edits(body_bytes)),
    # create-only: adds ONE board, never edits one. NOT /api/projects/boards, which overwrites the
    # whole document (see api_boards_add).
    "/api/boards/add" => (req, body_bytes) -> (api_boards_add(body_bytes)),
    # create-only: the agent adds plots to one page's canvas of one set (see api_canvas_add)
    "/api/canvas/add" => (req, body_bytes) -> (api_canvas_add(body_bytes)),
    "/api/canvas/link" => (req, body_bytes) -> (api_canvas_link(body_bytes)),
    "/api/chains/rename" => (req, body_bytes) -> (api_chains_rename(body_bytes)),
    "/api/chains/delete" => (req, body_bytes) -> (api_chains_delete(body_bytes)),
    "/api/optical-flow/inspect" => (req, body_bytes) -> (api_optical_flow_inspect(body_bytes)),
    "/api/optical-flow/rename" => (req, body_bytes) -> (api_optical_flow_rename(body_bytes)),
    "/api/optical-flow/delete" => (req, body_bytes) -> (api_optical_flow_delete(body_bytes)),
    "/api/denoise/rename" => (req, body_bytes) -> (api_denoise_rename(body_bytes)),
    "/api/denoise/delete" => (req, body_bytes) -> (api_denoise_delete(body_bytes)),
    # bidir share-in — POST-only; MCP client never authors a capture (see captures_api.jl).
    "/api/viewer/capture" => (req, body_bytes) -> (api_viewer_capture(body_bytes)),
    # Kiwi capture management — user-driven, not on MCP surface (additive-write discipline).
    "/api/viewer/capture/delete" => (req, body_bytes) -> (api_viewer_capture_delete(body_bytes)),
    "/api/viewer/captures/clear" => (req, body_bytes) -> (api_viewer_captures_clear(body_bytes)),
    # bidir Part 5 (push pairing) — MCP client auto-pairs via middleware; also called by the
    # explicit register_push_target tool. See push_api.jl.
    "/api/push/target" => (req, body_bytes) -> (api_push_target_post(body_bytes)),
    # Kiwi PR #3 — manual unpair. Deletes the pairing record; next MCP tool call re-pairs.
    "/api/push/target/clear" => (req, body_bytes) -> (api_push_target_clear(body_bytes)),
    # Kiwi probe (post-PR #3 follow-up) — connect-only liveness check; clears + broadcasts if dead.
    "/api/push/target/probe" => (req, body_bytes) -> (api_push_target_probe(body_bytes)),
    "/api/notebooks/launch" => (req, body_bytes) -> (api_notebooks_launch(body_bytes)),
    "/api/notebooks/write" => (req, body_bytes) -> (api_notebooks_write(body_bytes)),
    "/api/notebooks/create" => (req, body_bytes) -> (api_notebooks_create(body_bytes)),
    "/api/notebooks/describe" => (req, body_bytes) -> (api_notebooks_describe(body_bytes)),
    "/api/notebooks/delete" => (req, body_bytes) -> (api_notebooks_delete(body_bytes)),
    "/api/movies/meta" => (req, body_bytes) -> (api_movies_meta_set(body_bytes)),
    "/api/movies/delete" => (req, body_bytes) -> (api_movies_delete(body_bytes)),
    "/api/figures/render" => (req, body_bytes) -> (api_figures_render(body_bytes)),
    "/api/figures/delete-own" => (req, body_bytes) -> (api_figures_delete_own(body_bytes)),
    "/api/figures/style" => (req, body_bytes) -> (api_figures_style_set(body_bytes)),
    "/api/notebooks/duplicate" => (req, body_bytes) -> (api_notebooks_duplicate(body_bytes)),
    "/api/notebooks/revise" => (req, body_bytes) -> (api_notebooks_revise(body_bytes)),
    "/api/notebooks/snapshot" => (req, body_bytes) -> (api_notebooks_snapshot(body_bytes)),
    "/api/notebooks/restore" => (req, body_bytes) -> (api_notebooks_restore(body_bytes)),
    "/api/notebooks/prune" => (req, body_bytes) -> (api_notebooks_prune(body_bytes)),
    "/api/notebooks/shutdown" => (req, body_bytes) -> (api_notebooks_shutdown(body_bytes)),
    "/api/notebooks/restart" => (req, body_bytes) -> (api_notebooks_restart(body_bytes)),
    "/api/notebooks/build-sysimage" => (req, body_bytes) -> (api_notebooks_build_sysimage(body_bytes)),
    # bidir Blackboard writes — create + revise are MCP-facing; restore / prune / delete are user-only.
    "/api/kiwi/refs/resolve" => (req, body_bytes) -> (api_kiwi_refs_resolve(body_bytes)),   # read-only POST (a list body)
    "/api/kiwi/refs/cells" => (req, body_bytes) -> (api_kiwi_refs_cells(body_bytes)),       # read-only POST: a population's label ids. ARCH-EXEMPT: kept for MCP / overlay consumers (docs/API.md)
    "/api/kiwi/plot/open" => (req, body_bytes) -> (api_kiwi_plot_open(body_bytes)),         # a click on a proposed plot: open or add ONE board
    "/api/kiwi/turn" => (req, body_bytes) -> (api_kiwi_turn(body_bytes)),
    "/api/kiwi/turn/cancel" => (req, body_bytes) -> (api_kiwi_turn_cancel(body_bytes)),
    "/api/kiwi/turns/clear" => (req, body_bytes) -> (api_kiwi_turns_clear(body_bytes)),
    # Kiwi profile picker (LOGIN_CREDENTIAL_ISOLATION_PLAN P3 + D11) — writes only; GET siblings live in _GET_ROUTES.
    "/api/kiwi/profiles/select"     => (req, body_bytes) -> (api_kiwi_profiles_select(body_bytes)),
    "/api/kiwi/profiles/create"     => (req, body_bytes) -> (api_kiwi_profiles_create(body_bytes)),
    "/api/kiwi/profiles/retire"     => (req, body_bytes) -> (api_kiwi_profiles_retire(body_bytes)),
    "/api/kiwi/profiles/rename"     => (req, body_bytes) -> (api_kiwi_profiles_rename(body_bytes)),
    "/api/kiwi/profiles/delete"     => (req, body_bytes) -> (api_kiwi_profiles_delete(body_bytes)),
    "/api/kiwi/profiles/logout"     => (req, body_bytes) -> (api_kiwi_profiles_logout(body_bytes)),
    "/api/kiwi/profiles/end-session" => (req, body_bytes) -> (api_kiwi_profiles_end_session(body_bytes)),
    "/api/kiwi/profiles/login"        => _ai_gated((req, body_bytes) -> (api_kiwi_profiles_login_start(body_bytes))),
    "/api/kiwi/profiles/login/code"   => _ai_gated((req, body_bytes) -> (api_kiwi_profiles_login_code(body_bytes))),
    "/api/kiwi/profiles/login/cancel" => (req, body_bytes) -> (api_kiwi_profiles_login_cancel(body_bytes)),
    # Per-profile settings — partial-dict merge (USER_PROFILE_PLAN Phase 4). Value `null` deletes.
    "/api/profile/settings/patch"   => (req, body_bytes) -> (api_profile_settings_patch(body_bytes)),
    "/api/hpc/settings/set"         => (req, body_bytes) -> (api_hpc_settings_set(body_bytes)),
    "/api/hpc/test"                 => (req, body_bytes) -> (api_hpc_test(body_bytes)),
    "/api/hpc/env/install"          => (req, body_bytes) -> (api_hpc_env_install(body_bytes)),
    "/api/hpc/env/cleanup"          => (req, body_bytes) -> (api_hpc_env_cleanup(body_bytes)),
    "/api/blackboard/create"  => (req, body_bytes) -> (api_blackboard_create(body_bytes)),
    "/api/blackboard/revise"  => (req, body_bytes) -> (api_blackboard_revise(body_bytes)),
    "/api/blackboard/status"  => (req, body_bytes) -> (api_blackboard_status(body_bytes)),
    # a note on one canvas plot (or agent unit): checked anchor, ≤140 chars, no duplicate (WORKBENCH_PLAN step 3)
    "/api/blackboard/plot-note" => (req, body_bytes) -> (api_blackboard_plot_note(body_bytes)),
    "/api/blackboard/outcome" => (req, body_bytes) -> (api_blackboard_outcome(body_bytes)),
    "/api/blackboard/section-outcome" => (req, body_bytes) -> (api_blackboard_section_outcome(body_bytes)),
    "/api/blackboard/knowledge" => (req, body_bytes) -> (api_blackboard_knowledge(body_bytes)),
    "/api/blackboard/search"  => (req, body_bytes) -> (api_blackboard_search(body_bytes)),
    "/api/blackboard/restore" => (req, body_bytes) -> (api_blackboard_restore(body_bytes)),
    "/api/blackboard/prune"   => (req, body_bytes) -> (api_blackboard_prune(body_bytes)),
    "/api/blackboard/delete"  => (req, body_bytes) -> (api_blackboard_delete(body_bytes)),
    "/api/setup/init" => (req, body_bytes) -> (api_setup_init(body_bytes)),
    "/api/app/shutdown" => (req, body_bytes) -> (api_app_shutdown(body_bytes)),
    "/api/app/restart" => (req, body_bytes) -> (api_app_restart(body_bytes)),
    "/api/app/switch-worktree" => (req, body_bytes) -> (api_app_switch_worktree(body_bytes)),
    "/api/viewer/props" => (req, body_bytes) -> (api_viewer_props_post(body_bytes)),
    # bidir point-out (BIDIR_CONTEXT_PLAN Part 3) — Claude authors these via MCP; not user-facing.
    "/api/viewer/marks/tracks"   => (req, body_bytes) -> (api_viewer_marks_tracks(body_bytes)),
    "/api/viewer/marks/cells"    => (req, body_bytes) -> (api_viewer_marks_cells(body_bytes)),
    "/api/viewer/marks/ui"       => (req, body_bytes) -> (api_viewer_marks_ui(body_bytes)),
    "/api/viewer/marks/freeform" => (req, body_bytes) -> (api_viewer_marks_freeform(body_bytes)),
    "/api/viewer/marks/tile"     => (req, body_bytes) -> (api_viewer_marks_tile(body_bytes)),
    "/api/viewer/marks/plot"     => (req, body_bytes) -> (api_viewer_marks_plot(body_bytes)),
    "/api/viewer/marks/select"   => (req, body_bytes) -> (api_viewer_marks_select(body_bytes)),
    "/api/viewer/scratch-layer"  => (req, body_bytes) -> (api_viewer_scratch_layer(body_bytes)),   # an agent's scratch layer → viewer:scratchLayer
    "/api/viewer/seek"           => (req, body_bytes) -> (api_viewer_seek(body_bytes)),
    "/api/rois/review"           => (req, body_bytes) -> (api_rois_review(body_bytes)),
    "/api/rois/add"              => (req, body_bytes) -> (api_rois_add(body_bytes)),
    "/api/viewer/navigate"       => (req, body_bytes) -> (api_viewer_navigate(body_bytes)),
    # bidir PR #8 — plot registry writes. Frontend authors via `stores/plotRegistry.ts` on panel
    # mount/unmount; not on the MCP surface (Claude only READS the registry via `list_open_plots`).
    "/api/viewer/plots/register"   => (req, body_bytes) -> (api_viewer_plots_register(body_bytes)),
    "/api/viewer/plots/deregister" => (req, body_bytes) -> (api_viewer_plots_deregister(body_bytes)),
    # bidir landscape — browser publishes (POST); MCP `get_landscape` ASKS the open viewer via
    # `/request` and gets the viewer's answer back. Never Claude-authored.
    "/api/viewer/landscape"      => (req, body_bytes) -> (api_viewer_landscape_publish(body_bytes)),
    "/api/viewer/landscape/request" => (req, body_bytes) -> (api_viewer_landscape_request(body_bytes)),
    # ask the open viewer / a plot panel: MCP get_viewer_screenshot / set_viewer_view / get_plot_image / set_plot_view;
    # `/reply` is the browser's answer
    "/api/viewer/screenshot"     => (req, body_bytes) -> (api_viewer_screenshot(body_bytes)),
    "/api/viewer/view"           => (req, body_bytes) -> (api_viewer_view(body_bytes)),
    "/api/viewer/open"           => (req, body_bytes) -> (api_viewer_open(body_bytes)),     # MCP open_in_viewer (the main window answers)
    "/api/viewer/roi"            => (req, body_bytes) -> (api_viewer_roi(body_bytes)),      # MCP seek_roi
    "/api/viewer/plots/image"    => (req, body_bytes) -> (api_viewer_plot_image(body_bytes)),   # MCP get_plot_image
    "/api/viewer/plots/view"     => (req, body_bytes) -> (api_viewer_plot_view(body_bytes)),    # MCP set_plot_view
    "/api/viewer/plots/arrange"  => (req, body_bytes) -> (api_viewer_plot_arrange(body_bytes)), # MCP arrange_plots
    "/api/viewer/reply"          => (req, body_bytes) -> (api_viewer_reply(body_bytes)),
    "/api/viewer/gpu-lend/ack"   => (req, body_bytes) -> (api_viewer_gpu_lend_ack(body_bytes)),   # a viewer gave up the GPU for a render
    "/api/viewer/landscape/compute" => (req, body_bytes) -> (api_viewer_landscape_compute(body_bytes)),
    "/api/labels/edits" => (req, body_bytes) -> (api_label_edits_post(body_bytes)),
    "/api/labels/edits/link-preview" => (req, body_bytes) -> (api_label_edits_link_preview(body_bytes)),
    "/api/tracking/flag-fine" => (req, body_bytes) -> (api_track_flag_fine(body_bytes)),   # nothing to fix here
    "/api/viewer/pick-cell" => (req, body_bytes) -> (api_viewer_pick_cell(body_bytes)),
    "/api/viewer/peek" => (req, body_bytes) -> (api_viewer_peek(body_bytes)),   # cursor readout, read-only
    "/api/viewer/pick-rect" => (req, body_bytes) -> (api_viewer_pick_rect(body_bytes)),
    "/api/viewer/pick-clear" => (req, body_bytes) -> (api_viewer_pick_clear(body_bytes)),
    "/api/viewer/pick-set" => (req, body_bytes) -> (api_viewer_pick_set(body_bytes)),
    "/api/viewer/overlay-legend" => (req, body_bytes) -> (api_viewer_overlay_legend(body_bytes)),
    "/api/viewer/record-test" => (req, body_bytes) -> (api_viewer_record_test(body_bytes)),   # ARCH-EXEMPT: smoke test of the offline renderer, called from api/test
    "/api/viewer/thumbnail" => (req, body_bytes) -> (api_viewer_thumbnail(body_bytes)),
    "/api/preview/start" => (req, body_bytes) -> (api_preview_start(body_bytes)),
    "/api/preview/stop" => (req, body_bytes) -> (api_preview_stop(body_bytes)),
    "/api/preview/run" => (req, body_bytes) -> (api_preview_run(body_bytes)),
    "/api/gating/pop/add" => (req, body_bytes) -> (api_gating_pop_add(body_bytes)),
    "/api/gating/pop/add-split" => (req, body_bytes) -> (api_gating_pop_add_split(body_bytes)),
    "/api/gating/pop/add-track-classes" => (req, body_bytes) -> (api_gating_pop_add_track_classes(body_bytes)),
    "/api/gating/pop/add-gate" => (req, body_bytes) -> (api_gating_pop_add_gate(body_bytes)),
    "/api/gating/pop/add-boolean" => (req, body_bytes) -> (api_gating_pop_add_boolean(body_bytes)),
    "/api/gating/pop/add-filter" => (req, body_bytes) -> (api_gating_pop_add_filter(body_bytes)),
    "/api/gating/pop/add-cluster-pops" => (req, body_bytes) -> (api_gating_pop_add_cluster_pops(body_bytes)),
    "/api/gating/pop/set-cluster-pops" => (req, body_bytes) -> (api_gating_pop_set_cluster_pops(body_bytes)),
    "/api/gating/pop/set-gate" => (req, body_bytes) -> (api_gating_pop_set_gate(body_bytes)),
    "/api/gating/pop/set-own-gate" => (req, body_bytes) -> (api_gating_pop_set_own_gate(body_bytes)),
    "/api/gating/pop/delete-own" => (req, body_bytes) -> (api_gating_pop_delete_own(body_bytes)),
    "/api/gating/pop/delete" => (req, body_bytes) -> (api_gating_pop_delete(body_bytes)),
    "/api/gating/pop/update" => (req, body_bytes) -> (api_gating_pop_update(body_bytes)),
    "/api/gating/pop/rename" => (req, body_bytes) -> (api_gating_pop_rename(body_bytes)),
    "/api/gating/pop/move" => (req, body_bytes) -> (api_gating_pop_move(body_bytes)),
    "/api/gating/copy" => (req, body_bytes) -> (api_gating_copy(body_bytes)),
    "/api/gating/pop/copy-own" => (req, body_bytes) -> (api_gating_pop_copy_own(body_bytes)),
    "/api/gating/evaluate-table" => (req, body_bytes) -> (api_gating_evaluate_table(body_bytes)),
    "/api/gating/undo" => (req, body_bytes) -> (api_gating_undo(body_bytes)),
    "/api/gating/redo" => (req, body_bytes) -> (api_gating_redo(body_bytes)),
    "/api/images/value-name-check" => (req, body_bytes) -> (api_images_value_name_check(body_bytes)),
    "/api/plot_data" => (req, body_bytes) -> (api_plot_data(body_bytes)),
    "/api/labels/by_category" => (req, body_bytes) -> (api_labels_by_category(body_bytes)),
    "/api/repl" => (req, body_bytes) -> (api_repl(body_bytes)),
    "/api/repl/config" => (req, body_bytes) -> (api_repl_config(body_bytes)),
    "/api/update/apply" => (req, body_bytes) -> (api_update_apply(body_bytes)),
    "/api/update/revert" => (req, body_bytes) -> (api_update_revert(body_bytes)),
    "/api/system/envs/install" => (req, body_bytes) -> (api_system_envs_install(body_bytes)),
    "/api/system/weights/fetch" => (req, body_bytes) -> (api_system_weights_fetch(body_bytes)),   # ARCH-EXEMPT: manual re-fetch of missing weights, e.g. after an offline first start
    "/api/storage/reclaim" => (req, body_bytes) -> (api_storage_reclaim(body_bytes)),
    "/api/versions/prune" => (req, body_bytes) -> (api_versions_prune(body_bytes)),
)


# ── WebSocket handler ─────────────────────────────────────────────────────────

function handle_ws(ws)
    q = Channel{String}(_WS_OUT_CAP)
    lock(_ws_clients_lock) do; _ws_clients[ws] = q; end
    Threads.@spawn _ws_client_sender(ws, q)   # per-client drain (see broadcast_ws)
    try
        while true
            raw = HTTP.WebSockets.receive(ws)
            raw isa String || continue
            try
                handle_message(ws, raw)
            catch e
                @warn "WS message error" exception = e
            end
        end
    catch e
        e isa HTTP.WebSockets.WebSocketError || @warn "WS error" exception = e
    finally
        # Snapshot the client id BEFORE dropping the dict entries — hooks receive `(ws, cid)` and
        # need the id that WAS on this socket. Hooks fire outside the lock so a hook may take its
        # own lock safely (the plot registry does).
        cid = lock(_ws_clients_lock) do
            get(_ws_client_ids, ws, nothing)
        end
        for hook in _ws_disconnect_hooks
            try
                hook(ws, cid)
            catch e
                @warn "WS disconnect hook failed" exception = e
            end
        end
        lock(_ws_clients_lock) do
            delete!(_ws_clients, ws)
            delete!(_ws_client_ids, ws)
        end
        close(q)   # signal this client's sender task to exit
    end
end

# ── Static frontend serving ───────────────────────────────────────────────────
# In production the Julia server serves the built Vue app (frontend/dist) at the same origin, so
# the whole app is reachable at one origin (https://localhost:8080 when TLS is on) — no CORS, no dev proxy. In dev you still use
# the Vite server (:5173), which proxies /api + /ws here. If dist/ is absent (dev), these no-op and
# requests fall through to the API router. See docs/SHIPPING.md.

const _DIST_DIR = abspath(joinpath(@__DIR__, "..", "..", "frontend", "dist"))

const _STATIC_MIME = Dict(
    ".html" => "text/html; charset=utf-8", ".js"  => "text/javascript; charset=utf-8",
    ".mjs"  => "text/javascript; charset=utf-8", ".css" => "text/css; charset=utf-8",
    ".json" => "application/json", ".svg" => "image/svg+xml", ".png" => "image/png",
    ".jpg"  => "image/jpeg", ".jpeg" => "image/jpeg", ".gif" => "image/gif",
    ".webp" => "image/webp", ".ico" => "image/x-icon", ".woff" => "font/woff",
    ".woff2" => "font/woff2", ".ttf" => "font/ttf", ".wasm" => "application/wasm",
    ".map"  => "application/json", ".txt" => "text/plain; charset=utf-8",
    ".csv"  => "text/csv; charset=utf-8", ".tsv" => "text/tab-separated-values; charset=utf-8",
)

_static_content_type(p) = get(_STATIC_MIME, lowercase(splitext(p)[2]), "application/octet-stream")

# Resolve a request path to an existing file under dist/, guarding against path traversal.
function _resolve_static(reqpath::AbstractString)::Union{String,Nothing}
    isdir(_DIST_DIR) || return nothing
    rel = lstrip(reqpath, '/')
    isempty(rel) && (rel = "index.html")
    full = abspath(joinpath(_DIST_DIR, rel))
    (Cecelia.path_inside(_DIST_DIR, full) && isfile(full)) || return nothing   # not a bare prefix (audit F14)
    full
end

# Serve a built-frontend file for a non-API GET; SPA-fallback to index.html for extensionless
# (client-route) paths so Vue Router handles them. Returns true if it wrote a response.
function try_serve_static(stream::HTTP.Stream, reqpath::AbstractString)::Bool
    isdir(_DIST_DIR) || return false
    full = _resolve_static(reqpath)
    if full === nothing
        isempty(splitext(reqpath)[2]) || return false      # genuine missing asset → let it 404
        idx = joinpath(_DIST_DIR, "index.html")
        isfile(idx) || return false
        full = idx
    end
    data = read(full)
    HTTP.setstatus(stream, 200)
    HTTP.setheader(stream, "Content-Type" => _static_content_type(full))
    HTTP.startwrite(stream)
    write_http_body!(stream, data)
    true
end

# Serve a board-image sidecar (settings/board-assets/<assetId>.png) as image/png for an <img> src.
# GET /api/board-assets?projectUid=…&assetId=…  — set the mime explicitly (the generic API response
# path only does octet-stream/JSON). Returns true if it wrote a response.
function try_serve_board_asset(stream::HTTP.Stream, target::AbstractString)::Bool
    q = HTTP.queryparams(HTTP.URI(target))
    uid = get(q, "projectUid", ""); aid = get(q, "assetId", "")
    (isempty(uid) || isempty(aid) || !_valid_asset_id(aid)) && return false
    f = joinpath(_board_assets_dir(String(uid)), String(aid) * ".png")
    isfile(f) || return false
    data = read(f)
    HTTP.setstatus(stream, 200)
    HTTP.setheader(stream, "Content-Type"                => "image/png")
    HTTP.setheader(stream, "Access-Control-Allow-Origin" => "*")
    HTTP.startwrite(stream)
    write_http_body!(stream, data)
    true
end

# Serve one output file of a kept analysis run (a CSV table, a PNG / SVG figure) for the Workbench's
# Kept analysis unit. GET /api/analyses/file?projectUid=…&name=…&run=…&file=… — only a file the run's
# `_run.json` lists (`Cecelia.kept_analysis_file`). Returns true if it wrote a response.
function try_serve_kept_analysis_file(stream::HTTP.Stream, target::AbstractString)::Bool
    q = HTTP.queryparams(HTTP.URI(target))
    uid = String(get(q, "projectUid", ""))
    _valid_asset_id(uid) || return false
    f = Cecelia.kept_analysis_file(joinpath(projects_dir(), uid), String(get(q, "name", "")),
                                   String(get(q, "run", "")), String(get(q, "file", "")))
    f === nothing && return false
    data = read(f)
    HTTP.setstatus(stream, 200)
    _set_agent_file_headers!(stream, f)
    HTTP.startwrite(stream)
    write_http_body!(stream, data)
    true
end

# A file the agent's code wrote (a kept run's output, a scratch figure): its type, and sandboxed, so an
# SVG opened on its own runs no script in this origin (an <img> never runs one).
function _set_agent_file_headers!(stream::HTTP.Stream, f::AbstractString)
    HTTP.setheader(stream, "Content-Type" => _static_content_type(f))
    HTTP.setheader(stream, "Content-Security-Policy" => "sandbox")
    HTTP.setheader(stream, "X-Content-Type-Options" => "nosniff")
end

# Serve one figure or table from the agent's scratch for the Workbench's Scratch unit (shown, not kept).
# GET /api/scratch/file?projectUid=…&file=<session>/<name>[&sha256=…] — `Cecelia.scratch_file`
# refuses anything outside `<project>/scratch/` once symlinks are resolved and, with the unit's
# `sha256`, a file rewritten since the unit was added.
function try_serve_scratch_file(stream::HTTP.Stream, target::AbstractString)::Bool
    q = HTTP.queryparams(HTTP.URI(target))
    uid = String(get(q, "projectUid", ""))
    _valid_asset_id(uid) || return false
    file = String(get(q, "file", ""))
    isabspath(file) && return false          # the unit stores it relative to scratch/
    h = String(get(q, "sha256", ""))
    f = Cecelia.scratch_file(joinpath(projects_dir(), uid), file; sha256 = isempty(h) ? nothing : h)
    f === nothing && return false
    data = read(f)
    HTTP.setstatus(stream, 200)
    _set_agent_file_headers!(stream, f)
    HTTP.setheader(stream, "Cache-Control" => "no-store")
    HTTP.startwrite(stream)
    write_http_body!(stream, data)
    true
end

# Copy `n` bytes from `io` to the response stream in bounded chunks — never slurp a whole movie (or a
# large range slice) into memory just to hand it to the socket.
#
# 64 KB writes are only HALF of what makes that true, and for a long time the other half was missing:
# HTTP.jl BUFFERS the entire body of any response that carries a `Content-Length`
# (`_server_stream_buffered_fixed_h1` — the head is only written at `closewrite`, so the body has
# nowhere to go until then), and it streams straight to the socket only when the response is CHUNKED.
# So this loop handed its bounded chunks to a buffer that grew to the whole file. Measured, serving one
# file through both framings: `Content-Length` peaked at +390 MB for a 210 MB file and +1022 MB for a
# 420 MB one (~2.4x the file, buffer plus copies), against a FLAT ~30 MB either chunked or with the
# range clamped. Confirmed through the ROUTE itself (`/api/movies/file`, warmed up so JIT is not being
# measured): +506 MB before, +24 MB after, on the same 210 MB file. `_movie_plan` is what keeps it flat.
function _stream_file!(stream::HTTP.Stream, io::IO, n::Integer)
    remaining = Int(n)
    buf = Vector{UInt8}(undef, 64 * 1024)
    while remaining > 0 && !eof(io)
        nread = readbytes!(io, buf, min(length(buf), remaining))
        nread == 0 && break
        write_http_body!(stream, view(buf, 1:nread))
        remaining -= nread
    end
end

# Parse an HTTP `Range` header value into inclusive (start, stop) byte offsets clamped to the file, or
# `nothing` if absent/unsatisfiable. Handles the forms a <video> element sends: "bytes=START-" (open
# ended), "bytes=START-END", and "bytes=-SUFFIX" (last N bytes). Single range only (all browsers do).
function _parse_range(header::AbstractString, total::Integer)
    m = match(r"^bytes=(\d*)-(\d*)$", strip(header))
    m === nothing && return nothing
    s, e = m.captures[1], m.captures[2]
    if isempty(s)                          # suffix form: last `e` bytes
        (isempty(e) || total == 0) && return nothing
        n = parse(Int, e)
        n <= 0 && return nothing
        return (max(0, total - n), total - 1)
    end
    start = parse(Int, s)
    start >= total && return nothing       # unsatisfiable → caller falls back to 200
    stop = isempty(e) ? total - 1 : min(parse(Int, e), total - 1)
    stop < start && return nothing
    (start, stop)
end

# How much of a movie ONE response may carry. A `Content-Length` response is buffered whole by HTTP.jl
# (see `_stream_file!`), so this is the ceiling on that buffer — the reason memory no longer tracks the
# file size. 8 MB is ~7 responses for the largest movie in a real project (57 MB) and a handful of
# extra `open`s; a player that seeks was going to issue several range requests anyway.
const MOVIE_RANGE_MAX = 8 * 1024 * 1024

"""
    _movie_plan(range_header, total) -> (status, start, stop, framing)

The response plan for a movie GET: which bytes, and how they are FRAMED. Pure, because framing is what
bounds memory and `api/test` has no live server to measure through — so the rules are asserted here
instead of on a socket.

  * a Range request → `206` for at most `MOVIE_RANGE_MAX` bytes, `:length` (a `Content-Length`, which a
    `<video>` needs to seek). Short is legal and ordinary: `Content-Range` tells the player what it
    got, and it asks for the next slice. This is the clamp that bounds the buffer.
  * no Range → `200` for the whole file, `:chunked`. A 200 must carry the WHOLE body, so it cannot be
    clamped — but omitting `Content-Length` moves it to chunked framing, which HTTP.jl streams instead
    of buffering. `Accept-Ranges` still rides on the response, so a player can switch to ranges to seek.
"""
function _movie_plan(range_header::AbstractString, total::Integer)
    rng = _parse_range(range_header, total)
    rng === nothing && return (200, 0, Int(total) - 1, :chunked)
    start, stop = rng
    (206, start, min(stop, start + MOVIE_RANGE_MAX - 1), :length)
end

# Serve a rendered project movie as video/mp4 for the /movies player, honouring HTTP Range so seeking
# works. GET /api/movies/file?projectUid=…&name=….mp4 — a Range → 206 with Content-Range for at most
# `MOVIE_RANGE_MAX`; no Range → 200, chunked, whole file. `_movie_plan` owns both rules and why.
# This is the server's ONLY range-capable route, and a <video> element issues Range requests in every
# browser, so this is what makes scrubbing work at all. Returns true iff it wrote a response.
function try_serve_movie(stream::HTTP.Stream, target::AbstractString)::Bool
    q = HTTP.queryparams(HTTP.URI(target))
    uid = get(q, "projectUid", ""); name = get(q, "name", "")
    (isempty(uid) || !_valid_movie_name(name)) && return false
    f = _media_path(String(uid), String(name))
    isfile(f) || return false
    total = filesize(f)
    status, start, stop, framing = _movie_plan(HTTP.header(stream.message, "Range", ""), total)
    n = stop - start + 1

    HTTP.setheader(stream, "Content-Type" => _movie_kind(name) == "figure" ? "image/png" : "video/mp4")
    HTTP.setheader(stream, "Accept-Ranges"               => "bytes")
    HTTP.setheader(stream, "Access-Control-Allow-Origin" => "*")
    if status == 206
        HTTP.setheader(stream, "Content-Range" => "bytes $start-$stop/$total")
    end
    # `Content-Length` ONLY on the clamped 206 — setting it is what makes HTTP.jl buffer the body, so
    # the unclamped 200 deliberately goes out chunked instead (see `_movie_plan`/`_stream_file!`).
    framing == :length && HTTP.setheader(stream, "Content-Length" => string(n))
    HTTP.setstatus(stream, status)
    HTTP.startwrite(stream)
    open(f) do io
        start > 0 && seek(io, start)
        _stream_file!(stream, io, n)
    end
    true
end

# ── The API token gate (app/src/api_token.jl) ─────────────────────────────────
#
# Every request but the health probe and the sign-in link must carry the token — as a Bearer header
# (programmatic clients) or as this backend's cookie (the browser). Checked HERE, in the stream
# handler, so it covers the router, the static frontend, the binary routes and the WebSocket upgrade
# alike. Set in `start()`: an empty token means nothing is being served (tests, REPL `include`).

const _API_TOKEN = Ref("")

_auth_exempt(method::AbstractString, path::AbstractString)::Bool =
    method == "OPTIONS" || path in ("/api/health", "/api/auth")

_request_authorized(req::HTTP.Request)::Bool =
    isempty(_API_TOKEN[]) ||
    Cecelia.token_authorized(_API_TOKEN[], HTTP.header(req, "Authorization", ""),
                             HTTP.header(req, "Cookie", ""), PORT)

# A browser request must come from a page this backend served — the Lax cookie alone does not show
# that, because every localhost port is one site (security audit F3). Pure check in api_token.jl.
_request_from_own_page(req::HTTP.Request, path::AbstractString)::Bool =
    Cecelia.request_origin_ok(req.method, path, HTTP.header(req, "Sec-Fetch-Site", ""),
                              HTTP.header(req, "Sec-Fetch-Mode", ""), HTTP.header(req, "Origin", ""),
                              HTTP.header(req, "Host", ""))

# Security audit F7: a project uid from a request is joined onto `projects_dir()` by ~40 handlers, most
# guarded only by `isdir` — which an absolute or `../` path to an existing directory passes. Checked
# once at the door instead: the query and the body (a scan, any depth) of every request, and every
# WebSocket message. On the project-manager routes whose body is `{uid, …}`, the bare `uid` is the
# project's too (not on boards/canvases, whose nested `uid`s are panels and images).
const _PROJECT_UID_ROUTES = Set(["/api/projects/load", "/api/projects/rename", "/api/projects/delete",
                                 "/api/projects/claim", "/api/projects/unclaim", "/api/projects/share"])
_uid_keys(path::AbstractString) = path in _PROJECT_UID_ROUTES ? ("projectUid", "uid") : ("projectUid",)

function _bad_request_uid(req::HTTP.Request, path::AbstractString, body::AbstractString = "")::Union{String,Nothing}
    keys = _uid_keys(path)
    q = try HTTP.queryparams(HTTP.URI(req.target)) catch; Dict{String,String}() end
    for k in keys
        v = get(q, k, "")
        isempty(v) || Cecelia.valid_uid(v) || return v
    end
    isempty(body) ? nothing : Cecelia.bad_uid_in_json(body; keys)
end

_bad_uid_response(v) = 400, JSON3.write((; error = "Invalid project id: $(repr(v))"))

# Where `/api/auth` may redirect: a path on this server, never `//elsewhere` or a full URL.
_safe_next(next::AbstractString)::String =
    (startswith(next, "/") && !startswith(next, "//") && !occursin('\\', next)) ? String(next) : "/"

const _SIGN_IN_HTML = """<!doctype html><meta charset="utf-8"><title>Cecelia</title>
<body style="font-family:sans-serif;max-width:32em;margin:4em auto;color:#333">
<h3>Open Cecelia from its launcher</h3>
<p>This Cecelia only answers the account that started it. Use the launcher (it opens the right
link), or the link printed in the terminal that started Cecelia.</p></body>"""

function _write_response!(stream::HTTP.Stream, status::Integer, body, headers::Pair...)
    HTTP.setstatus(stream, status)
    for h in headers
        HTTP.setheader(stream, h)
    end
    HTTP.startwrite(stream)
    write_http_body!(stream, body)
    nothing
end

# 401 — JSON for the API and the socket, the sign-in page for anything a browser navigates to.
function _write_unauthorized!(stream::HTTP.Stream, path::AbstractString)
    api = startswith(path, "/api/") || path == "/ws"
    _write_response!(stream, 401,
                     api ? JSON3.write((; error = "Not signed in to this Cecelia — open it from its launcher")) :
                           _SIGN_IN_HTML,
                     "Content-Type" => (api ? "application/json" : "text/html; charset=utf-8"))
end

# `/api/auth?token=…&next=…` — the launch link. A right token sets the cookie and redirects.
function _handle_auth!(stream::HTTP.Stream, req::HTTP.Request)
    q   = HTTP.queryparams(HTTP.URI(req.target))
    tok = get(q, "token", "")
    if isempty(_API_TOKEN[]) || !Cecelia._token_eq(tok, _API_TOKEN[])
        return _write_unauthorized!(stream, "/")
    end
    secure = startswith(_PROTOCOL[], "HTTPS") ? "; Secure" : ""
    _write_response!(stream, 302, "",
                     "Location"   => _safe_next(get(q, "next", "/")),
                     "Set-Cookie" => "$(Cecelia.api_cookie_name(PORT))=$(tok); Path=/; HttpOnly; " *
                                     "SameSite=Lax; Max-Age=31536000$(secure)",
                     "Cache-Control" => "no-store")
end

# ── Mixed HTTP + WebSocket stream handler ─────────────────────────────────────

function handle_stream(stream::HTTP.Stream)
    req = stream.message
    path = HTTP.URI(req.target).path

    path == "/api/auth" && return _handle_auth!(stream, req)
    if !_auth_exempt(req.method, path) && !_request_authorized(req)
        read(stream)
        return _write_unauthorized!(stream, path)
    end
    if !_auth_exempt(req.method, path) && !_request_from_own_page(req, path)
        read(stream)
        return _write_response!(stream, 403, JSON3.write((; error = "Request from another site's page refused")),
                                "Content-Type" => "application/json")
    end
    # AI off ⇒ refuse every request from Claude (AI_TOGGLE_PLAN D1). Here, beside the token check,
    # because the WS upgrade and the binary routes below never reach `handle_http`.
    if _from_claude(req) && !_auth_exempt(req.method, path)
        refusal = Cecelia.ai_refusal()
        if refusal !== nothing
            read(stream)
            return _write_response!(stream, 403, JSON3.write(refusal), "Content-Type" => "application/json")
        end
    end

    if HTTP.WebSockets.isupgrade(req)
        _with_request_author(req) do
            HTTP.WebSockets.upgrade(handle_ws, stream; check_origin=(r, _) -> _request_from_own_page(r, path))
        end
        return
    end

    if req.method == "OPTIONS"
        HTTP.setstatus(stream, 204)
        HTTP.setheader(stream, "Access-Control-Allow-Origin"  => "*")
        HTTP.setheader(stream, "Access-Control-Allow-Methods" => "GET, POST, OPTIONS")
        HTTP.setheader(stream, "Access-Control-Allow-Headers" => "Content-Type")
        HTTP.startwrite(stream)
        return
    end

    # Serve the built frontend (same-origin) for non-API GETs; falls through to the API router
    # when dist/ is absent (dev) or the path is /api/*.
    if req.method == "GET"
        spath = split(HTTP.URI(req.target).path, '?')[1]
        # the binary routes below skip `handle_http`, so its uid check runs here for them
        if spath in ("/api/board-assets", "/api/analyses/file", "/api/scratch/file", "/api/movies/file", "/api/viewer/slab")
            bad = _bad_request_uid(req, spath)
            if bad !== nothing
                read(stream)
                st, b = _bad_uid_response(bad)
                return _write_response!(stream, st, b, "Content-Type" => "application/json")
            end
        end
        if spath == "/api/viewer/slab"
            try_serve_slab(stream, req.target) && return          # raw voxels + Content-Encoding (hops itself)
        elseif spath in ("/api/board-assets", "/api/analyses/file", "/api/scratch/file", "/api/movies/file") || (!startswith(spath, "/api/") && spath != "/ws")
            # Written from the thread POOL, like the router's responses below and the slab's: this task
            # is on HTTP.jl's single `:interactive` thread, and a movie body is up to MOVIE_RANGE_MAX per
            # 206 or the whole file chunked for a 200 — streamed here, every other response on that
            # thread waited its turn behind it (SLAB_READ_PERF_PLAN.md, Phase 5). Board assets and the
            # built frontend's bundles ride along: same shape, and one rule — no file or router body is
            # written on the interactive thread (the small fixed refusals above still are). Only one task
            # touches the stream at a time: the pool task, while this one waits in `fetch`. A false
            # return (no such file) falls through to the router → 404.
            served = _fetch_unwrapped(Threads.@spawn begin
                spath == "/api/board-assets" ? try_serve_board_asset(stream, req.target) :
                spath == "/api/analyses/file" ? try_serve_kept_analysis_file(stream, req.target) :
                spath == "/api/scratch/file"  ? try_serve_scratch_file(stream, req.target) :
                spath == "/api/movies/file"  ? try_serve_movie(stream, req.target) :   # range-served mp4
                                               try_serve_static(stream, spath)
            end)
            served && return
        end
    end

    body_bytes = read(stream)
    # Run the handler on the thread POOL (not this connection's task), so a CPU/IO-bound handler — e.g.
    # a big HDF5 label-table read, a blocking C call that never yields — doesn't stall the accept loop
    # or other in-flight requests (a napari open would otherwise queue behind it). Under `-t 1` this is
    # just a cooperative task (no behaviour change); under `-t auto` it's real parallelism. Shared state
    # is already lock-guarded (WS clients, napari, chain runs) and Julia HDF5 is serialised via
    # `_with_h5`. A HANDLER error is caught inside the spawned task and becomes a 500.
    #
    # The response WRITE runs in that same pool task, for the reason `try_serve_slab` writes from its
    # own (docs/todo/SLAB_READ_PERF_PLAN.md, Phase 5): this connection's task is on HTTP.jl's single
    # `:interactive` thread, so writing here makes every concurrent response — multi-MB gating
    # plotdata/membership bodies included — copy onto the socket one after another. Only one
    # task touches the stream at a time: the pool task, while this one waits in `fetch`.
    _fetch_unwrapped(Threads.@spawn begin
        status, body = try
            _with_client_watch(() -> handle_http(req, body_bytes), stream, path)
        catch e
            if e isa Cecelia.RequestCancelledError
                # no one is listening; the write below fails like any write to a client that has gone
                499, JSON3.write((; error = "request cancelled"))
            else
                @error "Unhandled error in $(req.method) $(req.target)" exception = (e, catch_backtrace())
                500, JSON3.write((; error = sprint(showerror, e)))
            end
        end
        _write_router_response!(stream, status, body)
    end)
end

# ── Stopping work for a client that has gone (app/src/request_cancel.jl) ─────────────────────────────
#
# The frontend cancels a plot request a newer one replaced (`debouncedLatest`), but a Julia handler
# can't be killed from outside: it runs to the end unless it checks. On these routes the handler runs
# with `Cecelia.request_cancelled()` bound to the request's `HTTP.RequestContext`, and the long reads
# call `check_request_cancelled()` between images. Only routes that READ: a write must not stop halfway.
# HTTP/2 cancels the context itself when the stream is reset. HTTP/1 doesn't watch the connection while
# a handler runs, so a watcher waits for the client to close it (`eof` peeks, consuming nothing) and is
# woken by an expired read deadline when the handler finishes, before HTTP.jl reads the connection again.
# TLS over HTTP/1 is not watched: its `eof` reads a record. The watcher reaches HTTP.jl's internal
# `stream.tracked.conn` / `stream.h2_conn`; `api/test/suite/client_cancel.jl` pins the HTTP/1 path over
# a real connection (the HTTP/2 path is HTTP.jl's own, documented on `RequestContext`).
const _CANCELLABLE_ROUTES = Set(["/api/plot_data"])

function _with_client_watch(f::Function, stream::HTTP.Stream, path::AbstractString)
    path in _CANCELLABLE_ROUTES || return f()
    ctx = HTTP.get_request_context(stream.message)
    conn = _watchable_conn(stream)
    watcher = conn === nothing ? nothing : Threads.@spawn _watch_client_close(conn, ctx)
    try
        Cecelia.with_request_cancel(f, () -> HTTP.canceled(ctx))
    finally
        watcher === nothing || _stop_client_watch(conn, watcher)
    end
end

# The plain-TCP connection of an HTTP/1 request, or `nothing` (HTTP/2, TLS, a test's fake stream).
function _watchable_conn(stream::HTTP.Stream)
    stream.h2_conn === nothing || return nothing
    tracked = stream.tracked
    tracked === nothing && return nothing
    conn = tracked.conn
    conn isa HTTP.TCP.Conn ? conn : nothing
end

function _watch_client_close(conn, ctx)
    try
        eof(conn) && HTTP.cancel!(ctx; message = "client closed the connection")
    catch e
        e isa HTTP.TCP.DeadlineExceededError && return     # stopped: the handler finished
        HTTP.cancel!(ctx; message = "client connection failed")   # a reset is a client gone too
    end
    nothing
end

function _stop_client_watch(conn, watcher::Task)
    if !istaskdone(watcher)
        HTTP.TCP.set_read_deadline!(conn, 1)   # already past: wakes the parked peek
        wait(watcher)
    end
    HTTP.TCP.set_read_deadline!(conn, 0)       # clear it before HTTP.jl reads the next request
    nothing
end

# A failed WRITE (the client went away) has no response left to shape, so it propagates — but as the
# IOError itself, not wrapped in the TaskFailedException `fetch` raises: HTTP.jl logs a client
# disconnect at Debug only when it can see the `IOError` (EPIPE/ECONNRESET), and at Error otherwise.
function _fetch_unwrapped(t::Task)
    try
        fetch(t)
    catch e
        e isa TaskFailedException && throw(e.task.exception)
        rethrow()
    end
end

# The router's response: binary handlers (gating plotdata/density/membership) return a byte vector →
# octet-stream; everything else returns a JSON string.
function _write_router_response!(stream::HTTP.Stream, status::Integer, body)
    content_type = body isa AbstractVector{UInt8} ? "application/octet-stream" : "application/json"
    _write_response!(stream, status, body,
                     "Content-Type"                 => content_type,
                     "Access-Control-Allow-Origin"  => "*",
                     "Access-Control-Allow-Methods" => "GET, POST, OPTIONS",
                     "Access-Control-Allow-Headers" => "Content-Type")
end

# ── Entry point ───────────────────────────────────────────────────────────────

# Cecelia is a LOCAL app, so bind loopback by default — not reachable from the network, which is both
# the safer default and what lets the debug console run (its hard gate is a loopback bind). Set
# CECELIA_HOST=0.0.0.0 to deliberately expose it (the console then refuses to run).
const HOST = get(ENV, "CECELIA_HOST", "127.0.0.1")
const PORT = Cecelia.service_port(:backend)   # this user's slot — resolved at the top of this file
# The address the server is ACTUALLY bound to (set in `start`). The debug REPL keys off this: it only
# runs when the bind is loopback, so a loopback bind — not a spoofable header — is the network control.
const _BOUND_HOST = Ref{String}("")
# Effective server protocol, set once inside `start()` after the TLS handshake is either up
# or has fallen back. Read by `api_diagnostics` — a client wanting to confirm "am I really
# on HTTP/2?" reads this instead of guessing from `tls_desired` (which can disagree with
# reality when openssl is missing).
const _PROTOCOL = Ref{String}("HTTP/1.1")

# Stop when our SUPERVISOR goes away without stopping us.
#
# `dev.jl` runs the backend in its own process group (so a terminal Ctrl-C reaches only the
# supervisor, which then stops us in an orderly way — see its `detach = true` comment). The price of
# that isolation is that a supervisor killed OUTRIGHT — `kill -9`, or the terminal window closed —
# can no longer take us with it, and we would sit on :8080 with no UI attached and nothing able to
# reach us. Watching for it is the cheap half of the trade.
#
# The signal is our lifeline (app/src/lifeline.jl): both supervisors (`api/dev.jl`, `app.py`) hand us
# a stdin pipe only they hold, which the OS closes when they die by any route — on every OS. No
# lifeline (a bare `julia src/server.jl`) → nothing to watch.
function _watch_supervisor!()
    # EVERY step here is wrapped, because of WHERE this runs: the supervisor owned our stdout/stderr,
    # so by the time this fires those streams are usually a closed pipe or a dead PTY (the terminal
    # window was closed — that is the case this exists for). An unguarded `@warn` then throws EIO,
    # kills this task, and the shutdown it was about to do never happens. Measured exactly that: the
    # watchdog fired, died on its own log line, and left the backend holding :8080.
    Cecelia.exit_with_parent!(; on_exit = () -> begin
        try; @warn "Supervisor exited without stopping us — shutting down"; catch; end
        try; _stop_children_for_exit(); catch; end
        _exit_now(0)                                   # flushes defensively; never throws
    end)
    nothing
end

# What opening the viewer and its Edit mode asks for. Julia compiles a handler on its first call, which made the
# first opening after a start wait half a minute for its tracks.
const _VIEWER_OPEN_ROUTES = (api_viewer_overlays, api_viewer_meta, api_label_edits_get, api_label_edits_tracks, api_label_edits_cell,
                             api_track_issues)
"""Compile those in the background, for the type of a request with no body. A type HTTP.jl no longer uses costs only the head start."""
_compile_viewer_routes() = all([precompile(f, (HTTP.Request{HTTP.EmptyBody},)) for f in _VIEWER_OPEN_ROUTES]) ||
    @warn "The viewer's routes were not compiled ahead; its first opening will be slow"

# Ctrl-C must stop this server's CHILDREN too, not just this process. Nothing else will: the
# preview worker (:7656), Pluto (:7660) and the task runner (:7657) are grandchildren in their
# own process groups, and an in-flight task's Python child is only reparented. Before this hook,
# a Ctrl-C left every one of them running — verified live: the task runner survived on :7657 with
# nothing able to reach it again.
#
# **It has to be an `atexit` hook, not a caught `InterruptException`.** Julia's default for a
# non-interactive process does not unwind to us, and the obvious fix — `exit_on_sigint(false)` so it
# throws instead — is WRONG here and was measured to be: under `-t auto` the InterruptException is
# delivered to whichever task is at a safepoint, routinely an idle worker inside the scheduler's own
# `poptask`/`task_done_hook`. Nothing there handles it, so the process dies on the spot with
# `fatal: error thrown and no exception handler available` — skipping the teardown entirely, which is
# worse than the bug. `api/test` asserts this file contains no `exit_on_sigint`, to keep it out.
#
# An `atexit` hook has none of that fragility: `jl_exit` runs hooks, and it was verified to run on
# SIGINT *and* SIGTERM, with worker threads idle *and* busy. So the children are stopped however we
# are asked to go.
#
# The Quit/Restart routes are unaffected: they call `_stop_children_for_exit` themselves and leave via
# `_exit_now`, which skips atexit — so the teardown runs exactly once, in the order those routes want
# (`stop_runner = false` for a restart), and never twice.
#
# Registered INSIDE `start`, so `CECELIA_NO_SERVE=1` (the test suite, the REPL) never installs it.
function start(; host=HOST, port=PORT)
    # Single-instance guard (LOGIN_CREDENTIAL_ISOLATION_PLAN D7 / P5) — refuse a second launch on
    # this host with a clear message BEFORE any component tries to bind. Fixed ports today mean a
    # second launch already crashed on whichever bound first, with whatever error that component
    # threw — fine on a local screen, unreadable over SSH/VNC. Catch the typed exception here so
    # the remote user sees the one-liner not a Julia traceback, and exit cleanly (dev.jl treats
    # any non-42 exit as "stop"; nothing to restart). Registers atexit-release itself.
    # The API token, before the lock: a launcher waits for the lock and then reads the token, so it
    # must already exist by then. Gate on from the first request (app/src/api_token.jl).
    _API_TOKEN[] = Cecelia.ensure_api_token!()
    ENV[Cecelia.API_TOKEN_ENV] = _API_TOKEN[]   # every child we spawn (runner, preview worker) inherits it
    try
        Cecelia.acquire_single_instance!(host, port)
    catch e
        e isa Cecelia.AlreadyRunningError || rethrow()
        println(stderr, e.message)
        exit(1)
    end
    _BOUND_HOST[] = string(host)
    Cecelia.persist_port_slot!(Cecelia.port_slot())   # ours now (we hold the lock) — reuse it next launch
    _install_log_tee!()   # tee server logs to the WS console (only when actually serving)
    _start_runner!()      # launch or ADOPT the detached task runner (no-op unless CECELIA_RUNNER=1)
    Cecelia.set_peer_live_tasks!(_runner_live_tasks)   # a "Queue after" wait here sees the runner's runs too
    # Guarded for the same reason as `_watch_supervisor!`: on a Ctrl-C or a closed window our streams
    # may already be gone, and a throwing log line here would take the teardown with it.
    atexit() do
        try; @info "Server exiting — stopping children"; catch; end
        try; _stop_children_for_exit(); catch; end
    end
    _watch_supervisor!()
    fetch_missing_weights_at_boot!()   # a visible background job; never blocks the boot
    # HTTP/2 requires TLS (browsers refuse cleartext h2). Bootstrap a self-signed dev cert
    # on first launch; on failure fall back to HTTP/1.1 so the server never fails to start
    # just because openssl isn't available.
    #
    # Default: TLS OFF, dev and installed app alike — in Chromium, HTTP/2 loads bricks slower than
    # plain HTTP/1.1 (`docs/todo/WEBGPU_UPLOAD_PATH_PLAN.md` → U4, outcome). `api/dev.jl` pins
    # `CECELIA_TLS` so Vite's proxy and this server always agree. Every client finds the scheme
    # rather than assuming it — the launchers and the MCP probe both.
    #
    # `Cecelia.tls_desired` resolves order: `CECELIA_TLS` env → `[tls].enabled` in
    # custom.toml (Settings toggle) → default (off). The effective protocol is
    # published to `/api/diagnostics` via `_PROTOCOL[]` — separate from `tls_desired`
    # because openssl-missing falls back to HTTP/1.1 with a warning.
    # `enable_blosc_nolock!` ran at load (image_render.jl). If it did not reach the C runtime blosc
    # reads, every zarr decode in this process queues on blosc's global lock and the viewer's
    # concurrent slab reads run one at a time — loud in dev, a warning in an installed app.
    if !blosc_nolock()
        msg = "BLOSC_NOLOCK is not visible to c-blosc — zarr decodes will serialise on its global lock"
        _is_dev() ? error(msg) : @warn msg
    end
    # The decoded-chunk cache is off until given a budget (chunk_cache.jl) — serving is when it is wanted.
    chunk_cache_budget!(Cecelia.viewer_chunk_cache_bytes())
    # Finish any delete a previous run stopped mid-way (app/src/discard.jl) — off the start path.
    errormonitor(Threads.@spawn sweep_discarded!())
    errormonitor(Threads.@spawn _compile_viewer_routes())
    want_tls = Cecelia.tls_desired()
    tls = want_tls ? ensure_dev_cert() : nothing
    if tls === nothing
        _PROTOCOL[] = "HTTP/1.1"
        if want_tls
            @info "CeceliaAPI starting (HTTP/1.1 — TLS wanted but cert unavailable)" host port threads=Threads.nthreads() projects_dir=projects_dir()
        else
            @info "CeceliaAPI starting (HTTP/1.1)" host port threads=Threads.nthreads() projects_dir=projects_dir()
        end
        HTTP.listen(handle_stream, host, port)
    else
        cert_path, key_path = tls
        # ALPN advertises `h2` first, `http/1.1` as fallback — Chromium picks h2. `verify_peer`
        # is false because this is a public-facing localhost server; there is no client PKI to
        # verify against, and clients don't send client certs.
        tls_config = TLS.Config(;
            cert_file=cert_path, key_file=key_path,
            verify_peer=false,
            alpn_protocols=["h2", "http/1.1"],
        )
        address = string(host, ":", port)
        listener = TLS.listen("tcp", address, tls_config)
        _PROTOCOL[] = "HTTPS/HTTP2"
        @info "CeceliaAPI starting (HTTPS/HTTP2)" host port threads=Threads.nthreads() projects_dir=projects_dir() cert=cert_path
        server = HTTP.listen!(handle_stream, listener)
        wait(server)
    end
end

# Auto-start on load — EXCEPT when `CECELIA_NO_SERVE` is set, so `api/test/runtests.jl` can `include`
# this file to get the handlers (and shared state like `_BOUND_HOST`) without binding a socket.
haskey(ENV, "CECELIA_NO_SERVE") || start()
