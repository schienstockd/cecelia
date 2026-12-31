# ── Notebook Playground (API layer) ─────────────────────────────────────────────
# Launch / probe the Pluto notebook server (`service_port(:notebooks)`, 7660 in slot 0) and list a project's notebooks. The Pluto
# server runs as its OWN Julia process (the pluto/ env, which path-sources Cecelia) — NOT this API
# server. Lifecycle mirrors the napari bridge: lazy-launch on first request, adopt an already-running
# server of this config dir (e.g. one from `pixi run notebooks`) instead of spawning a
# duplicate. Secret auth stays ON (see launch.jl); launch.jl publishes the session secret to
# `<config_dir>/pluto/.plutosecret` (`pluto_secret_path`) and the frontend appends it to URLs. See docs/todo/NOTEBOOK_PLAYGROUND_PLAN.md.

# Functions, not constants: the port follows this user's port slot (app/src/ports.jl).
_notebooks_url() = "http://localhost:$(service_port(:notebooks))/"

# api/src → repo root → pluto/ (engine env + launch.jl) and notebooks/ (shipped examples).
_pluto_root()          = abspath(joinpath(@__DIR__, "..", "..", "pluto"))
_repo_notebooks_dir()  = abspath(joinpath(@__DIR__, "..", "..", "notebooks"))
_project_notebooks_dir(uid::AbstractString) = joinpath(projects_dir(), uid, "notebooks")

# Can THIS account write the pluto/ env dir? On a shared (system-scope) install only the owner can
# (docs/todo/INSTALL_OWNER_UNINSTALL_PLAN.md), so every write Pluto keeps inside the install — the
# session secret, the fast-plot sysimage — has to go elsewhere or be refused. Memoised per dir: the
# probe creates a file, and the status route is polled every second while the server starts.
const _pluto_writable_cache = Dict{String,Bool}()
_pluto_writable(root::AbstractString = _pluto_root())::Bool =
    get!(() -> _dir_writable(root), _pluto_writable_cache, String(root))

# Pluto's secret protection stays ON (see launch.jl). launch.jl writes the running session's secret
# here; the frontend appends it to URLs (…/?secret=… and …/open?path=…&secret=…) so only this app can
# drive the server. "" if not running / not yet written (frontend only uses URLs once running).
# Per config dir (`pluto_secret_path`, app/src/config_dir.jl): it is also how we tell OUR Pluto from
# another Cecelia's (`_notebook_server_probe`). The launch passes the path to launch.jl as
# CECELIA_PLUTO_SECRET_FILE; a standalone `pixi run notebooks` defaults to the same one.
_notebook_secret() = read_pluto_secret()

# The Pluto server's lifecycle state, one struct instead of four separately-locked Refs. Every
# transition (spawn / mark starting / clear starting / record an error) went through `_nb_lock`,
# but the four Refs were written and READ independently and could drift if a caller took the lock
# for one and not the others. Bundling names the invariant: `lock` guards every field, and
# `_with_pluto_state_lock` is the only sanctioned entry to a mutation.
mutable struct PlutoServerState
    proc::Union{Base.Process,Nothing}
    starting::Bool
    error::Union{String,Nothing}
    lock::ReentrantLock
end
PlutoServerState() = PlutoServerState(nothing, false, nothing, ReentrantLock())

const _pluto_state = PlutoServerState()

_with_pluto_state_lock(f) = lock(f, _pluto_state.lock)

const _SETUP_HINT = "Run `pixi run notebooks-instantiate` once to set up the notebook environment " *
                    "(and optionally `pixi run notebooks-sysimage` for fast plots), then try again."

# Is the pluto/ env provisioned? Heuristic: a resolved Manifest exists. A fresh clone has the committed
# Manifest.toml but no downloaded/precompiled packages — that surfaces as a fast launch failure caught
# below; this pre-check just gives the friendly hint before we even spawn when the Manifest is absent.
_pluto_env_ready() = isfile(joinpath(_pluto_root(), "Manifest.toml"))

# Is the Pluto on our port OURS? `NB_NONE` (nothing answers), `NB_OURS`, or `NB_FOREIGN`.
#
# The session secret is the ownership token: we ask for `/auth-check` (Pluto's cheapest authenticated
# route — "OK!") WITH our secret, and Pluto answers 403 when it is not its own. A slot does not protect this port (the sticky check is API + frontend only —
# app/src/ports.jl), so another config dir's orphaned Pluto (the installed app's, while you run dev)
# can be listening here; adopting it opened ITS notebooks dir with OUR secret, every link 403'd, and
# we never launched our own. A server with the secret disabled accepts any secret and reads as ours,
# as does a `pixi run notebooks` server of this config dir (it publishes to the same secret file).
#
# `Cecelia._is_probe_code_bug` rethrows the two Julia-language shapes that must surface (see its
# docstring — this is the shared predicate every "is the worker there" probe uses). Everything else
# is "nothing there", but a rename of `HTTP.get` or an ambiguous export can no longer hide as "not
# there" and drive a duplicate-launch loop.
#
# Unlike `_preview_worker_alive`, this can't shortcut through a proc handle: the Pluto server is
# addressed by URL rather than by process, and adoption of a pre-existing Pluto is a normal
# lifecycle here, so the ping IS the alive check. Frontend polling is much sparser than the preview
# case, so the per-call ping cost is not the hot-path concern it is there.
@enum NotebookServer NB_NONE NB_OURS NB_FOREIGN

function _notebook_server_probe(; url::AbstractString = _notebooks_url(),
                                  secret::AbstractString = _notebook_secret())::NotebookServer
    try
        r = HTTP.get(url * "auth-check?secret=" * HTTP.escapeuri(secret); retry = false, redirect = false,
                     connect_timeout = 2, read_idle_timeout = 3, status_exception = false)
        r.status == 403 ? NB_FOREIGN : NB_OURS
    catch e
        Cecelia._is_probe_code_bug(e) && rethrow()
        NB_NONE
    end
end

_notebook_server_alive()::Bool = _notebook_server_probe() === NB_OURS
# Is ANY Pluto answering — ours or another Cecelia's? The guards on a notebook FILE ask this: two config
# dirs can point at one projects dir, so another Cecelia's Pluto may have this very file open.
_notebook_server_up()::Bool = _notebook_server_probe() !== NB_NONE

# Short = the problem; the Notebooks page offers the repair (stop it, start ours) beside it.
_foreign_pluto_message() = "Port $(service_port(:notebooks)) is held by another Cecelia's notebook server."

# Kill whatever holds the notebooks port — unless it is another Cecelia's Pluto, which a Quit/Restart
# here must leave alone (same reason as `_notebook_server_probe`): it may be a live standalone server
# with someone's work in it. Only the user, on the Notebooks page, stops one (`force`). Returns
# whether it killed.
function _free_notebooks_port!(; force::Bool = false)::Bool
    if !force && _notebook_server_probe() === NB_FOREIGN
        @warn "Not stopping the notebook server on this port — it belongs to another Cecelia" port = service_port(:notebooks)
        return false
    end
    Cecelia._kill_listeners_on_port(service_port(:notebooks))
    true
end

# The command that launches OUR Pluto — pure but for creating the secret's dir, so the suite builds it.
function _pluto_launch_cmd(notebooks_dir::AbstractString)::Cmd
    pluto_root  = _pluto_root()
    secret_file = pluto_secret_path()
    mkpath(dirname(secret_file))
    julia_exe = joinpath(Sys.BINDIR, Base.julia_exename())
    addenv(Cmd(`$julia_exe --project=$pluto_root $(joinpath(pluto_root, "launch.jl"))`),
        "CECELIA_PLUTO_SECRET_FILE" => secret_file,                   # launch.jl publishes it here
        "CECELIA_NOTEBOOKS_DIR" => abspath(notebooks_dir),
        "CECELIA_PLUTO_PORT"    => string(service_port(:notebooks)),   # launch.jl binds this
        "CECELIA_PLUTO_BROWSER" => "false")
end

# Ensure the Pluto server is up. Returns true if already serving, false if a launch was just kicked
# off (still starting). `notebooks_dir` points Pluto's file picker at the active project's notebooks.
function _ensure_notebook_server!(notebooks_dir::AbstractString)::Bool
    _with_pluto_state_lock() do
        probe = _notebook_server_probe()
        probe === NB_OURS && return true
        probe === NB_FOREIGN && error(_foreign_pluto_message())
        _pluto_state.starting && return false

        pluto_root    = _pluto_root()
        launch_script = joinpath(pluto_root, "launch.jl")
        isfile(launch_script) || error("pluto/launch.jl not found at $launch_script")
        # Friendly first-run guidance before spawning if the env clearly isn't set up.
        _pluto_env_ready() || error("The notebook environment is not set up. $_SETUP_HINT")

        cmd = _pluto_launch_cmd(notebooks_dir)

        @info "Launching Pluto notebook server..." notebooks_dir port = service_port(:notebooks)
        # Onto the log rail with the other children (`spawn_logged`, app/src/log_stream.jl). Pluto was
        # already wired to the parent's streams, so this loses nothing from the terminal — it ADDS the
        # console, which is where a "not instantiated" precompile failure is actually read from.
        # `lifeline`: our Pluto exits when this backend dies by any route (app/src/lifeline.jl), so a
        # crash never leaves it holding the port for the next launch to puzzle over.
        proc = spawn_logged(LOG_SOURCE_NOTEBOOKS, cmd; lifeline = true)
        # ONE atomic transition into "starting" — the three fields move together.
        _pluto_state.proc     = proc
        _pluto_state.starting = true
        _pluto_state.error    = nothing
        # Off the request path: wait for the port, OR detect the process dying during startup (the
        # usual cause: env not instantiated → `using Pluto` fails) and surface a friendly hint.
        @async begin
            try
                for _ in 1:120   # up to ~120 s cold start (first Pluto boot precompiles)
                    probe = _notebook_server_probe()
                    probe === NB_OURS && break
                    # A shutdown during startup moves `_pluto_state.proc` off this launch — that exit
                    # is the user's stop, not a failure, so it records no error.
                    _pluto_state.proc === proc || break
                    # Another Cecelia's server took the port first: ours cannot bind, and the reason is
                    # that, not a missing env.
                    if probe === NB_FOREIGN || process_exited(proc)
                        _with_pluto_state_lock() do
                            _pluto_state.proc === proc &&
                                (_pluto_state.error = probe === NB_FOREIGN ? _foreign_pluto_message() :
                                                      "The notebook server exited during startup. $_SETUP_HINT")
                        end
                        break
                    end
                    sleep(1)
                end
            finally
                # …and a launch that has been replaced does not clear its successor's flag
                _with_pluto_state_lock() do
                    _pluto_state.proc === proc && (_pluto_state.starting = false)
                end
            end
        end
        false
    end
end

# POST /api/notebooks/launch  { projectUid }  → { url, starting }
function api_notebooks_launch(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid  = _wstr(body, :projectUid)
    isempty(uid) && return 400, JSON3.write((; error = "projectUid required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error = "Project not found"))

    _notebook_server_probe() === NB_FOREIGN &&
        return 409, JSON3.write((; error = _foreign_pluto_message(), foreign = true))
    nb_dir = _project_notebooks_dir(uid)
    mkpath(nb_dir)
    ready = try
        _ensure_notebook_server!(nb_dir)
    catch e
        @warn "Pluto launch failed" exception = e
        return 500, JSON3.write((; error = "Could not launch notebook server: $(sprint(showerror, e))"))
    end
    # 202 while starting (mirrors the legacy viewer's starting response), 200 once serving.
    (ready ? 200 : 202), JSON3.write((; url = _notebooks_url(), secret = _notebook_secret(), starting = !ready))
end

# GET /api/notebooks/status  → { running, starting, url, secret, sysimage, error }
# sysimage: "ready" | "stale" | "building" | "error" | "absent" | "shared" (see _classify_sysimage below).
function api_notebooks_status(req::HTTP.Request)
    probe   = _notebook_server_probe()
    running = probe === NB_OURS
    # Read the two mutable fields inside the lock so a mid-transition write cannot split the pair.
    starting, err = _with_pluto_state_lock() do
        (_pluto_state.starting, _pluto_state.error)
    end
    200, JSON3.write((; running = running, starting = starting, url = _notebooks_url(),
                        secret = _notebook_secret(), sysimage = _sysimage_status(),
                        foreign = probe === NB_FOREIGN,
                        error = running ? nothing : probe === NB_FOREIGN ? _foreign_pluto_message() : err))
end

# ── Fast-plot sysimage (pluto/deps.so), built on first run ───────────────────────
# The deps-only sysimage (PackageCompiler) cuts Makie's ~20 s time-to-first-plot to a few seconds. It
# can't be shipped prebuilt (native code tied to this platform + Julia/package versions), so on first
# use we build it here in the BACKGROUND while notebooks stay usable (slow first plot until it lands).
# The freshly-built image is picked up by launch.jl on the NEXT server launch — we don't restart a
# running server out from under an open session. Mirrors the server lifecycle above (one tracked proc,
# atexit cleanup). See docs/NOTEBOOKS.md.
# The stamp format has ONE implementation — pluto/sysimage_stamp.jl — and this file uses it rather
# than keeping a parallel copy. It is deliberately dependency-free so it can be included by path
# from an env that does not depend on the pluto project.
let helper = joinpath(_pluto_root(), "sysimage_stamp.jl")
    # Loaded at server START, so a missing file takes the whole API down, not just notebooks. Say why.
    isfile(helper) || error("pluto/sysimage_stamp.jl not found at $helper — the notebook sysimage " *
                            "stamp helpers live there and the API server needs them at load. " *
                            "A partial checkout/install?")
    include(helper)
end

# Zero-arg conveniences: this server always means THE pluto env, so bind the dir once.
_sysimage_path()  = _sysimage_file(_pluto_root())
_sysimage_stamp() = _sysimage_stamp(_pluto_root())
_manifest_hash()  = _manifest_fingerprint(_pluto_root())

const _nb_build_proc  = Ref{Union{Base.Process,Nothing}}(nothing)
const _nb_build_error = Ref{Union{String,Nothing}}(nothing)

# Pure classifier (testable, no IO): given whether deps.so exists, its stamp contents (or nothing),
# whether a build is running, whether the last build errored, and the current Julia + Manifest hash →
# one of: "ready" (fresh image), "stale" (image exists but built for a different Julia/package set —
# rebuild), "building", "error", "absent", or "shared" (would need a build, but pluto/ is not ours to
# write — a non-owner of a shared install; the owner's build serves every account). The frontend
# offers the build on "absent" / "stale" / "error", and only says why on "shared".
function _classify_sysimage(exists::Bool, stamp::Union{String,Nothing}, building::Bool, errored::Bool,
                            julia::AbstractString, manifest::AbstractString;
                            writable::Bool = true)::String
    if exists
        stamp_matches(stamp, julia, manifest) && return "ready"
        building && return "building"
        return writable ? "stale" : "shared"
    end
    building && return "building"
    writable || return "shared"
    errored  && return "error"
    "absent"
end

function _sysimage_status()::String
    p = _nb_build_proc[]
    building = p !== nothing && process_running(p)
    stamp = isfile(_sysimage_stamp()) ? read(_sysimage_stamp(), String) : nothing
    _classify_sysimage(isfile(_sysimage_path()), stamp, building, _nb_build_error[] !== nothing,
                       string(VERSION), _manifest_hash(); writable = _pluto_writable())
end

const _SHARED_SYSIMAGE_REFUSAL =
    "Shared installation — only the account that installed Cecelia can build fast plots. Notebooks work without them."

# Kick off the background build if the image isn't already fresh or being built. Idempotent; returns
# the resulting status. Rebuilds over a STALE image too (create_sysimage overwrites deps.so). Errors
# (env not set up / script missing) propagate to the caller as a 500.
function _ensure_sysimage_build!()::String
    # The build process is INDEPENDENT of the Pluto server proc — different lifecycle, different
    # state (see `_nb_build_proc` / `_nb_build_error` below). Reusing the server's lock kept both
    # write paths through one gate, so the audit's PlutoServerState covers only the server state;
    # the build state stays its own pair (Refs are fine — they're read/written in ONE place each).
    _with_pluto_state_lock() do
        _sysimage_status() == "ready" && return "ready"
        p = _nb_build_proc[]
        (p !== nothing && process_running(p)) && return "building"

        # Rebuild LIKE FOR LIKE. This always built the deps recipe, so a release shipping a FULL image
        # (Cecelia + CeceliaNb baked in) would silently downgrade to deps the first time it went stale
        # and the user pressed Rebuild: plots stay fast, but the first `pop_df` is slow again, with no
        # error to explain it. The stamp now records which recipe was there, so match it. Absent or
        # pre-variant stamp → deps, which is the safe default and what a first run has always built.
        pluto_root   = _pluto_root()
        onstamp      = isfile(_sysimage_stamp()) ? read(_sysimage_stamp(), String) : nothing
        script_name  = stamp_variant(onstamp) == "full" ? "build_sysimage_full.jl" : "build_sysimage.jl"
        build_script = joinpath(pluto_root, script_name)
        isfile(build_script) || error("pluto/$script_name not found at $build_script")
        _pluto_env_ready() || error("The notebook environment is not set up. $_SETUP_HINT")

        julia_exe = joinpath(Sys.BINDIR, Base.julia_exename())
        cmd = Cmd(`$julia_exe --project=$pluto_root $build_script`)
        @info "Building the notebook fast-plot sysimage in the background (first run, ~10 min)..." out = _sysimage_path()
        _nb_build_error[] = nothing
        # Same rail as the server launch above — a ~10 min sysimage build is the one job where "is it
        # still going?" is the whole question, and its progress was terminal-only.
        proc = spawn_logged(LOG_SOURCE_NOTEBOOKS, cmd)
        _nb_build_proc[] = proc
        # Watch for completion off the request path: success = the file now exists (PackageCompiler
        # can exit 0 without writing on some failures, so trust the file, not the code).
        @async begin
            wait(proc)
            _with_pluto_state_lock() do
                _nb_build_error[] = isfile(_sysimage_path()) ? nothing :
                    "The fast-plot sysimage build failed — notebooks still work (slower first plot). Retry, or run `pixi run notebooks-sysimage`."
            end
        end
        "building"
    end
end

# POST /api/notebooks/build-sysimage  → { status }   (status as _sysimage_status)
# The build writes pluto/deps.so INTO the install, so a non-owner of a shared install is refused up
# front (same as api_system_envs_install) instead of waiting ~10 min for a generic "build failed".
function api_notebooks_build_sysimage(body_bytes::Vector{UInt8})
    _pluto_writable() || return 403, JSON3.write((; error = _SHARED_SYSIMAGE_REFUSAL))
    status = try
        _ensure_sysimage_build!()
    catch e
        @warn "Could not start sysimage build" exception = e
        return 500, JSON3.write((; error = "Could not start the fast-plot build: $(sprint(showerror, e))"))
    end
    200, JSON3.write((; status = status))
end

# Stop the Pluto server. One THIS process spawned is killed by its handle (the launcher process; its
# Malt workers exit when the parent drops). One we adopted (a `pixi run notebooks` of this config dir,
# a survivor of a backend restart) has no handle, so its port is freed. Another Cecelia's only with
# `force` — the user's explicit "stop it" on the Notebooks page.
function _shutdown_notebook_server!(; force::Bool = false)::Tuple{Bool,String}
    _with_pluto_state_lock() do
        proc = _pluto_state.proc
        # ONE atomic transition back to idle — the three fields move together.
        _pluto_state.proc     = nothing
        _pluto_state.starting = false
        _pluto_state.error    = nothing
        if proc !== nothing && process_running(proc)
            kill(proc)
            return true, "stopped"
        end
        probe = _notebook_server_probe()
        probe === NB_NONE && return true, "not running"
        probe === NB_FOREIGN && !force && return false, _foreign_pluto_message()
        _free_notebooks_port!(; force)
        true, "stopped"
    end
end

# POST /api/notebooks/shutdown  { force? }  → { ok, message }
function api_notebooks_shutdown(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes; allow_empty = true)
    body isa Tuple && return body
    ok, msg = _shutdown_notebook_server!(; force = _wbool(body, :force))
    (ok ? 200 : 409), JSON3.write((; ok = ok, message = msg))
end

# POST /api/notebooks/restart  { projectUid }  → { url, starting }  (relaunches after stopping)
function api_notebooks_restart(body_bytes::Vector{UInt8})
    ok, msg = _shutdown_notebook_server!()
    ok || return 409, JSON3.write((; error = msg))
    for _ in 1:20                        # let the port free before rebinding
        _notebook_server_up() || break
        sleep(0.25)
    end
    api_notebooks_launch(body_bytes)
end

# Best-effort: take a server WE spawned down when this API process exits cleanly (so a normal server
# shutdown doesn't orphan Pluto on :7660). Won't fire on SIGKILL — `pixi run stop` also kills :7660.
atexit() do
    try
        p = _pluto_state.proc
        p !== nothing && process_running(p) && kill(p)
    catch
    end
    for r in (_nb_build_proc,)
        try
            p = r[]
            p !== nothing && process_running(p) && kill(p)
        catch
        end
    end
end

# ── Registry (settings/notebooks.json) ──────────────────────────────────────────
# Per-project notebook metadata (description + version), mirroring how chains/boards persist under
# settings/ (routes.jl `_settings_dir_for_project`). Keyed by filename; only PROJECT-scope notebooks
# are registered — shipped examples are read-only (versioned with the code).
using Dates

_registry_path(uid::AbstractString) = joinpath(_settings_dir_for_project(uid), "notebooks.json")

function _read_registry(uid::AbstractString)::Dict{String,Any}
    p = _registry_path(uid)
    isfile(p) || return Dict{String,Any}()
    try
        Dict{String,Any}(String(k) => Dict{String,Any}(v)
                         for (k, v) in Cecelia.read_state_json(p; as = Dict{String,Any}))
    catch
        Dict{String,Any}()
    end
end

function _write_registry!(uid::AbstractString, reg::AbstractDict)
    mkpath(_settings_dir_for_project(uid))
    write_json_atomic(_registry_path(uid), reg)
end

# Sanitise a user-supplied notebook name → a safe `*.jl` basename. Rejects (returns nothing) any
# path-like input — separators or `..` — rather than silently stripping it, plus dotfiles.
function _safe_nb_file(name)::Union{String,Nothing}
    n = strip(String(name))
    isempty(n) && return nothing
    (occursin('/', n) || occursin('\\', n) || occursin("..", n)) && return nothing
    endswith(n, ".jl") || (n = n * ".jl")
    (startswith(n, ".") || !occursin(r"^[A-Za-z0-9._ -]+\.jl$", n)) && return nothing
    n
end

# Descriptions are a one-line label shown in the notebook table — cap so a verbose generator (e.g.
# Claude via the MCP) can't bloat the row. Applied wherever a description is stored.
const _NB_DESC_MAX = 120
_cap_desc(s::AbstractString)::String = (t = strip(String(s)); length(t) > _NB_DESC_MAX ? String(first(t, _NB_DESC_MAX)) : String(t))

_reg_desc(e) = String(get(e, "description", ""))
# `current` = which snapshot version the LIVE notebook currently reflects (0 = never snapshotted).
# This is what the UI shows, so a restore to v3 reads back as "v3" (not a monotonic counter).
_reg_current(e) = Int(get(e, "current", 0))

# Snapshot versions present on disk for a notebook (from .snapshots/<stem>@v<N>.jl). Names are ASCII
# (_safe_nb_file), so the byte-slice between the "…@v" prefix and ".jl" is safe.
function _snapshot_versions(uid::AbstractString, file::AbstractString)::Vector{Int}
    snapdir = joinpath(_project_notebooks_dir(uid), ".snapshots")
    prefix  = "$(splitext(file)[1])@v"
    vs = Int[]
    isdir(snapdir) || return vs
    for f in readdir(snapdir)
        (startswith(f, prefix) && endswith(f, ".jl")) || continue
        v = tryparse(Int, f[(length(prefix) + 1):(length(f) - 3)])
        v === nothing || push!(vs, v)
    end
    vs
end

# Next snapshot number = one past the highest on disk (robust to manual snapshot edits).
_next_snapshot_version(uid, file) = (vs = _snapshot_versions(uid, file); isempty(vs) ? 1 : maximum(vs) + 1)

# GET /api/notebooks?projectUid=…  → { notebooks: [{ name, file, scope, description, version }],
#   keptAnalyses: [{ name, run, outDir, finished, images?, files?, at?, sha256? }] }
# scope: "project" (this project's notebooks/, registry-tracked) or "example" (shipped, read-only).
function api_notebooks_list(req::HTTP.Request)
    query = HTTP.queryparams(HTTP.URI(req.target))
    uid   = get(query, "projectUid", "")
    isempty(uid) && return 400, JSON3.write((; error = "projectUid required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error = "Project not found"))

    reg = _read_registry(uid)
    _files(dir) = isdir(dir) ?
        sort([f for f in readdir(dir) if endswith(f, ".jl") && !startswith(f, ".")]) : String[]

    pdir = _project_notebooks_dir(uid); edir = _repo_notebooks_dir()
    proj = [(; name = splitext(f)[1], file = f, scope = "project", path = joinpath(pdir, f),
             description = _reg_desc(get(reg, f, Dict())), version = _reg_current(get(reg, f, Dict())),
             createdBy = get(get(reg, f, Dict()), "createdBy", nothing),
             updatedBy = get(get(reg, f, Dict()), "updatedBy", nothing))
            for f in _files(pdir)]
    examples = [(; name = splitext(f)[1], file = f, scope = "example", path = joinpath(edir, f),
                 description = "", version = 0, createdBy = nothing, updatedBy = nothing)
                for f in _files(edir)]
    # promote_scratch's kept analyses: set-scope modules whose runs live in <project>/analyses/
    # (docs/CUSTOM_MODULES.md → *Kept analyses*), listed here so a later session finds them
    200, JSON3.write((; notebooks = vcat(proj, examples),
                      keptAnalyses = Cecelia.kept_analysis_runs(joinpath(projects_dir(), uid))))
end

# GET /api/notebooks/content?projectUid=&file=  → { file, scope, content }
# Read a notebook's CURRENT source (including the user's own edits) so the observer can "have a look"
# when the user is stuck — the Phase 2 teaching flow: read, explain, suggest corrected cells to paste;
# never overwrite (a revision becomes a NEW notebook via create_notebook). Resolves under the project's
# notebooks/ dir, then the shipped examples/ dir. `_safe_nb_file` blocks path traversal. Read-only.
function api_notebooks_content(req::HTTP.Request)
    query = HTTP.queryparams(HTTP.URI(req.target))
    uid   = get(query, "projectUid", "")
    file  = _safe_nb_file(get(query, "file", ""))
    (isempty(uid) || file === nothing) && return 400, JSON3.write((; error = "projectUid + file required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error = "Project not found"))

    ppath = joinpath(_project_notebooks_dir(uid), file)
    epath = joinpath(_repo_notebooks_dir(), file)
    path, scope = isfile(ppath) ? (ppath, "project") :
                  isfile(epath) ? (epath, "example") : (nothing, "")
    path === nothing && return 404, JSON3.write((; error = "Notebook not found"))
    200, JSON3.write((; file = file, scope = scope, content = Cecelia._read_state_text(path)))
end

# ── Notebook CRUD (project scope) ────────────────────────────────────────────────
# All resolve the target strictly under {proj}/notebooks/ via _safe_nb_file, so examples (which live
# in the repo, not the project dir) can't be mutated/deleted here — only duplicated into the project.

# POST /api/notebooks/create  { projectUid, name, description? }  → { file }
function api_notebooks_create(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid  = _wstr(body, :projectUid)
    isempty(uid) && return 400, JSON3.write((; error = "projectUid required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error = "Project not found"))
    file = _safe_nb_file(get(body, :name, ""))
    file === nothing && return 400, JSON3.write((; error = "Invalid notebook name"))

    dir = _project_notebooks_dir(uid); mkpath(dir)
    dest = joinpath(dir, file)
    isfile(dest) && return 409, JSON3.write((; error = "Notebook already exists: $file"))
    template = joinpath(_pluto_root(), "notebook_template.jl")
    isfile(template) || return 500, JSON3.write((; error = "Template missing: $template"))
    cp(template, dest)

    reg = _read_registry(uid)
    reg[file] = Dict{String,Any}("description" => _cap_desc(_wstr(body, :description)),
                                 "current" => 0, "updatedAt" => string(Dates.now()),
                                 "createdBy" => author_stamp())
    _write_registry!(uid, reg)
    200, JSON3.write((; ok = true, file = file))
end

# The mandatory first cell — activates the Notebooks engine env so the dev `Cecelia`/`CeceliaNb`
# resolve (mirrors notebook_template.jl). The write route ALWAYS prepends this, so a generated
# notebook is self-contained and runnable regardless of what the caller supplied.
const _NB_ACTIVATION_CELL = """# Activate the Notebooks env (path-sources the dev Cecelia). Keep this as the first cell.
begin
    import Pkg
    Pkg.activate(get(ENV, \"CECELIA_PLUTO_ENV\", joinpath(@__DIR__, \"..\", \"pluto\")))
end"""

# The activation cell's id is PINNED (matches notebook_template.jl) so it's stable across every write.
const _NB_ACTIVATION_ID = "10000000-0000-0000-0000-000000000001"

# A valid v4-UUID string for a Pluto cell id — built from Base rand/bytes2hex so we don't pull the
# UUIDs stdlib into the api env. (Pluto parses cell ids as UUIDs, so they must be well-formed.)
function _cell_uuid()::String
    b = rand(UInt8, 16)
    b[7] = (b[7] & 0x0f) | 0x40   # version 4
    b[9] = (b[9] & 0x3f) | 0x80   # variant 10xx
    h = bytes2hex(b)
    string(h[1:8], "-", h[9:12], "-", h[13:16], "-", h[17:20], "-", h[21:32])
end

# The content-cell ids currently in a notebook file, in body order, EXCLUDING the pinned activation id
# — the ids to REUSE when re-serialising a revised notebook. Preserving them lets Pluto's
# `auto_reload_from_file` reconcile the change in an OPEN notebook by matching cells on their id; a
# fresh id for every cell reads as delete-all + add-all, which auto_reload can't merge in place, so the
# open notebook goes stale (only a manual reload / server restart would then show the new version).
# Matches only the `# ╔═╡ <uuid>` cell-definition markers (never the `# ╠═`/`# ╟─` Cell-order list).
# Best-effort: a missing/garbled file → no ids → revise just falls back to fresh ids (old behaviour).
# The content cells of a notebook file, in order: `(; id, code, disabled)` per cell, activation cell
# and the Cell-order block excluded. The ONE parser of Pluto's on-disk form here — revise needs the ids
# (to merge into an open notebook) and the code + disabled state (to decide what to disable), and two
# parsers could count cells differently. A cell the user disabled or enabled in Pluto reads back as
# they left it.
const _NB_CELL_ID_RE = r"^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$"

function _content_cells(path::AbstractString)
    out = NamedTuple{(:id, :code, :disabled), Tuple{String,String,Bool}}[]
    isfile(path) || return out
    for block in split(Cecelia._read_state_text(path), "# ╔═╡ ")[2:end]
        nl = findfirst('\n', block)
        nl === nothing && continue
        id = String(block[1:prevind(block, nl)])
        (id == _NB_ACTIVATION_ID || !occursin(_NB_CELL_ID_RE, id)) && continue
        lines = split(block[nextind(block, nl):end], '\n')
        meta  = String[]
        while !isempty(lines) && startswith(lines[1], "# ╠═╡ ")
            push!(meta, String(chopprefix(popfirst!(lines), "# ╠═╡ ")))
        end
        code = replace(replace(join(lines, '\n'), "#=╠═╡\n" => ""), "\n  ╠═╡ =#" => "")
        push!(out, (; id, code = String(strip(code, '\n')),
                      disabled = any(m -> replace(m, " " => "") == "disabled=true", meta)))
    end
    out
end

# Which of `cells` (0-based content index, as `_pluto_notebook_source` counts) a revise writes
# DISABLED: every cell whose code is new or changed, and any still disabled from an earlier revision.
# Pluto's auto-reload RUNS added and changed cells of an open notebook, so without this a revision
# Claude made — perhaps steered by text it read — ran with no click (security audit F9). Disabled, it
# shows in Pluto greyed out; the user reads it and enables it. Pure.
function _cells_to_disable(prev::AbstractVector, cells::AbstractVector)::Set{Int}
    out = Set{Int}()
    for (i, code) in enumerate(cells)
        new = String(strip(_wrap_multi_expr(String(code)), '\n'))
        if i > length(prev) || prev[i].code != new || prev[i].disabled
            push!(out, i)
        end
    end
    out
end

_content_cell_ids(path::AbstractString)::Vector{String} = [c.id for c in _content_cells(path)]

# Pluto allows only ONE top-level expression per cell — a cell with several statements fails to load
# ("Multiple expressions in one cell"). Wrap any such cell in `begin … end` (Pluto's own remedy, and
# what the activation cell already uses) so a generated notebook loads and runs as-is. A single
# expression (incl. a `md"…"` block or a lone assignment) is left bare; code that doesn't parse is
# left untouched — don't mask the caller's syntax error behind a wrapper. Pure/testable.
function _wrap_multi_expr(code::AbstractString)::String
    s = rstrip(String(code))
    try
        ex = Meta.parseall(s)   # → Expr(:toplevel, LineNumberNode, expr, …); comments already stripped
        if ex isa Expr && ex.head === :toplevel &&
           count(a -> !(a isa LineNumberNode), ex.args) > 1
            return string("begin\n", s, "\nend")   # verbatim body — don't indent (would corrupt heredocs)
        end
    catch
        # unparseable → leave as the caller wrote it
    end
    s
end

# Serialise a list of Julia cell sources into a valid Pluto notebook `.jl` (the format
# notebook_template.jl uses: a header, one `# ╔═╡ <uuid>` marker per cell, then a `# ╔═╡ Cell order:`
# block). The activation cell is prepended and pinned to the fixed id. `reuse_ids` supplies the prior
# version's content-cell ids (from `_content_cell_ids`): each is reused POSITIONALLY so a revise keeps
# stable ids where the cells line up (letting Pluto's auto_reload update an open notebook in place);
# cells beyond the reused set get fresh uuids. Empty `reuse_ids` (a fresh create) → all fresh. Each cell
# is normalised so multi-statement cells load in Pluto. Pure — unit-tested in api/test.
function _pluto_notebook_source(cells::AbstractVector; reuse_ids::AbstractVector = String[],
                                disabled::AbstractSet{Int} = Set{Int}())::String
    all_cells = vcat(Any[_NB_ACTIVATION_CELL], collect(cells))
    ids  = String[]
    body = IOBuffer()
    for (i, code) in enumerate(all_cells)
        id = i == 1 ? _NB_ACTIVATION_ID :
             (i - 1) <= length(reuse_ids) ? String(reuse_ids[i - 1]) : _cell_uuid()
        push!(ids, id)
        src = _wrap_multi_expr(String(code))
        if (i - 1) in disabled         # Pluto's own on-disk form of a disabled cell: shown, never run
            print(body, "# ╔═╡ ", id, "\n# ╠═╡ disabled = true\n#=╠═╡\n", src, "\n  ╠═╡ =#\n\n")
        else
            print(body, "# ╔═╡ ", id, "\n", src, "\n\n")
        end
    end
    io = IOBuffer()
    print(io, "### A Pluto.jl notebook ###\n# v1.0.3\n\n")
    print(io, "using Markdown\nusing InteractiveUtils\n\n")
    print(io, String(take!(body)))
    print(io, "# ╔═╡ Cell order:\n")
    for id in ids
        print(io, "# ╠═", id, "\n")
    end
    String(take!(io))
end

# POST /api/notebooks/write  { projectUid, name, cells:[code…], description }  → { ok, file }
# Create a NEW notebook FROM CELLS — the observer's "generate a notebook" path, distinct from /create
# (which stamps a blank template). Serialises `cells` to valid Pluto format (env-activation cell
# prepended), registers it, and snapshots v1 so there's an immediate restore point. CREATE-ONLY: 409 if
# the name exists, so it never clobbers a notebook the user may have edited — Claude picks a new name or
# the user iterates in Pluto. The user then owns/edits it freely. Backs the create_notebook MCP tool.
function api_notebooks_write(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid  = _wstr(body, :projectUid)
    isempty(uid) && return 400, JSON3.write((; error = "projectUid required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error = "Project not found"))
    file = _safe_nb_file(get(body, :name, ""))
    file === nothing && return 400, JSON3.write((; error = "Invalid notebook name"))
    cells = get(body, :cells, nothing)
    (cells === nothing || isempty(cells)) && return 400, JSON3.write((; error = "cells required (a non-empty list of Julia cell sources)"))

    dir = _project_notebooks_dir(uid); mkpath(dir)
    dest = joinpath(dir, file)
    isfile(dest) && return 409, JSON3.write((; error = "Notebook already exists: $file (pick a new name; create-only)"))
    write_atomic(io -> write(io, _pluto_notebook_source(collect(cells))), dest)

    reg = _read_registry(uid)
    reg[file] = Dict{String,Any}("description" => _cap_desc(_wstr(body, :description)),
                                 "current" => 0, "updatedAt" => string(Dates.now()),
                                 "createdBy" => author_stamp())
    _write_registry!(uid, reg)
    # snapshot v1 — an immediate restore point before the user starts editing in Pluto
    api_notebooks_snapshot(Vector{UInt8}(JSON3.write((; projectUid = uid, file = file))); stamp = false)
    # nudge an open Notebooks page to refresh (it has no per-notebook poll); harmless if none is open.
    broadcast_ws(Dict{String,Any}("type" => "notebooks_changed", "projectUid" => uid, "file" => file))
    200, JSON3.write((; ok = true, file = file))
end

# POST /api/notebooks/describe  { projectUid, file, description }  → { ok }
function api_notebooks_describe(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid  = _wstr(body, :projectUid)
    file = _safe_nb_file(get(body, :file, ""))
    (isempty(uid) || file === nothing) && return 400, JSON3.write((; error = "projectUid + file required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    isfile(joinpath(_project_notebooks_dir(uid), file)) || return 404, JSON3.write((; error = "Notebook not found"))

    reg = _read_registry(uid)
    e = get(reg, file, Dict{String,Any}("current" => 0))
    e["description"] = _cap_desc(_wstr(body, :description))
    e["updatedAt"]   = string(Dates.now())
    e["updatedBy"]   = author_stamp()
    reg[file] = e
    _write_registry!(uid, reg)
    200, JSON3.write((; ok = true))
end

# POST /api/notebooks/revise  { projectUid, file, cells, description? }  → { ok, file, snapshotVersion }
# A safe in-place revision: SNAPSHOT the current notebook first (freezing whatever is live — including
# the user's un-snapshotted edits — as a restorable version), THEN overwrite it with the new cells.
# This is how a notebook gets a new version from the MCP — never a "<name>-v2" copy. 404 if the file
# doesn't exist (use /write to create a new one). See docs/NOTEBOOKS.md → Versioning.
function api_notebooks_revise(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid  = _wstr(body, :projectUid)
    isempty(uid) && return 400, JSON3.write((; error = "projectUid required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error = "Project not found"))
    file = _safe_nb_file(get(body, :file, ""))
    file === nothing && return 400, JSON3.write((; error = "Invalid notebook name"))
    cells = get(body, :cells, nothing)
    (cells === nothing || isempty(cells)) && return 400, JSON3.write((; error = "cells required (a non-empty list of Julia cell sources)"))
    dir  = _project_notebooks_dir(uid)
    dest = joinpath(dir, file)
    isfile(dest) || return 409, JSON3.write((; error = "Notebook not found: $file (use create for a new one; revise is for existing)"))

    # freeze the current live state first, then overwrite — nothing is lost (restorable via History)
    snap = api_notebooks_snapshot(Vector{UInt8}(JSON3.write((; projectUid = uid, file = file))); stamp = false)
    # Reuse the prior version's cell ids (read BEFORE we truncate) so Pluto's auto_reload_from_file can
    # merge the change into an OPEN notebook in place instead of leaving it stale.
    reuse = _content_cell_ids(dest)
    off   = _cells_to_disable(_content_cells(dest), collect(cells))
    write_atomic(io -> write(io, _pluto_notebook_source(collect(cells); reuse_ids = reuse, disabled = off)), dest)

    reg = _read_registry(uid)
    e = get(reg, file, Dict{String,Any}("current" => 0))
    haskey(body, :description) && (e["description"] = _cap_desc(_wstr(body, :description)))
    e["updatedAt"] = string(Dates.now())
    e["updatedBy"] = author_stamp()
    reg[file] = e
    _write_registry!(uid, reg)
    broadcast_ws(Dict{String,Any}("type" => "notebooks_changed", "projectUid" => uid, "file" => file))
    v = try JSON3.read(snap[2]).version catch; nothing end
    200, JSON3.write((; ok = true, file = file, snapshotVersion = v, disabledCells = length(off)))
end

# POST /api/notebooks/delete  { projectUid, file }  → { ok }
function api_notebooks_delete(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid  = _wstr(body, :projectUid)
    file = _safe_nb_file(get(body, :file, ""))
    (isempty(uid) || file === nothing) && return 400, JSON3.write((; error = "projectUid + file required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    # Guard: Pluto owns an open notebook's file and can re-create it after deletion. If the server is
    # up, require an explicit `force` (the UI's confirm supplies it) and tell the user to close it.
    # ANY Pluto, not just ours (`_notebook_server_up`).
    if get(body, :force, false) !== true && _notebook_server_up()
        return 409, JSON3.write((; error = "The notebook server is running — if \"$file\" is open there, close that tab first (an open notebook can be re-created after deletion), then confirm.", serverRunning = true))
    end
    dest = joinpath(_project_notebooks_dir(uid), file)
    isfile(dest) && rm(dest)
    # Also drop this notebook's snapshots (.snapshots/<stem>@v<N>.jl) — otherwise deleting the
    # notebook orphans its whole version history on disk.
    snapdir = joinpath(_project_notebooks_dir(uid), ".snapshots")
    prefix  = "$(splitext(file)[1])@v"
    if isdir(snapdir)
        for f in readdir(snapdir)
            (startswith(f, prefix) && endswith(f, ".jl")) || continue
            tryparse(Int, f[(length(prefix) + 1):(length(f) - 3)]) === nothing && continue
            rm(joinpath(snapdir, f))
        end
    end
    reg = _read_registry(uid)
    delete!(reg, file)
    _write_registry!(uid, reg)
    200, JSON3.write((; ok = true))
end

# POST /api/notebooks/duplicate  { projectUid, file, scope, newName? }  → { file }
# Copies a project OR example notebook into this project's notebooks/ under a fresh name.
function api_notebooks_duplicate(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid   = _wstr(body, :projectUid)
    file  = _safe_nb_file(get(body, :file, ""))
    scope = _wstr(body, :scope, "project")
    (isempty(uid) || file === nothing) && return 400, JSON3.write((; error = "projectUid + file required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error = "Project not found"))

    src = scope == "example" ? joinpath(_repo_notebooks_dir(), file) : joinpath(_project_notebooks_dir(uid), file)
    isfile(src) || return 404, JSON3.write((; error = "Source notebook not found"))

    dir = _project_notebooks_dir(uid); mkpath(dir)
    base = something(_safe_nb_file(get(body, :newName, "")), splitext(file)[1] * "-copy.jl")
    # Ensure uniqueness: name, name-2, name-3, …
    stem, ext = splitext(base); dest = joinpath(dir, base); n = 2
    while isfile(dest); dest = joinpath(dir, "$(stem)-$(n)$(ext)"); n += 1; end
    cp(src, dest)

    newfile = basename(dest)
    reg = _read_registry(uid)
    reg[newfile] = Dict{String,Any}("description" => "Copied from $(scope)/$(file)",
                                    "current" => 0, "updatedAt" => string(Dates.now()),
                                    "createdBy" => author_stamp())
    _write_registry!(uid, reg)
    200, JSON3.write((; ok = true, file = newfile))
end

# POST /api/notebooks/snapshot  { projectUid, file }  → { snapshot, version }
# Freeze an immutable copy to notebooks/.snapshots/<name>@v<N>.jl (N = next number on disk) and set
# the notebook's `current` to N. Answers "which version made Figure 3" without git/file-watching.
# A direct snapshot is the user freezing their Pluto edits, so it stamps `updatedBy`; `stamp = false`
# for the internal call inside write/revise, which stamp their own authorship.
function api_notebooks_snapshot(body_bytes::Vector{UInt8}; stamp::Bool = true)
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid  = _wstr(body, :projectUid)
    file = _safe_nb_file(get(body, :file, ""))
    (isempty(uid) || file === nothing) && return 400, JSON3.write((; error = "projectUid + file required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    dir  = _project_notebooks_dir(uid)
    src  = joinpath(dir, file)
    isfile(src) || return 404, JSON3.write((; error = "Notebook not found"))

    v = _next_snapshot_version(uid, file)
    snapdir = joinpath(dir, ".snapshots"); mkpath(snapdir)
    snapname = "$(splitext(file)[1])@v$(v).jl"
    cp(src, joinpath(snapdir, snapname); force = true)

    reg = _read_registry(uid)
    e   = get(reg, file, Dict{String,Any}())
    e["current"]   = v                 # the live notebook now IS this snapshot
    e["updatedAt"] = string(Dates.now())
    stamp && (e["updatedBy"] = author_stamp())
    reg[file] = e
    _write_registry!(uid, reg)
    200, JSON3.write((; ok = true, snapshot = snapname, version = v))
end

# List a notebook's snapshots (newest version first). GET /api/notebooks/snapshots?projectUid=&file=
function api_notebooks_snapshots(req::HTTP.Request)
    query = HTTP.queryparams(HTTP.URI(req.target))
    uid   = get(query, "projectUid", "")
    file  = _safe_nb_file(get(query, "file", ""))
    (isempty(uid) || file === nothing) && return 400, JSON3.write((; error = "projectUid + file required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)

    stem  = splitext(file)[1]
    snaps = sort(_snapshot_versions(uid, file); rev = true)
    200, JSON3.write((; snapshots = [(; version = v, file = "$(stem)@v$(v).jl") for v in snaps]))
end

# Restore a snapshot into the live notebook. POST /api/notebooks/restore { projectUid, file, version }
# Plain overwrite of the live .jl with the chosen snapshot — it does NOT create a snapshot and does
# NOT bump the version (Snapshot is the explicit way to freeze a version; restore just goes back).
# Pluto auto-reloads the file (launch.jl `auto_reload_from_file`). The UI two-click-confirms to guard
# against losing un-snapshotted edits.
function api_notebooks_restore(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid     = _wstr(body, :projectUid)
    file    = _safe_nb_file(get(body, :file, ""))
    version = get(body, :version, nothing)
    (isempty(uid) || file === nothing || version === nothing) &&
        return 400, JSON3.write((; error = "projectUid + file + version required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    ver = version isa Integer ? Int(version) : tryparse(Int, string(version))
    ver === nothing && return 400, JSON3.write((; error = "version must be an integer"))

    dir    = _project_notebooks_dir(uid)
    live   = joinpath(dir, file)
    isfile(live) || return 404, JSON3.write((; error = "Notebook not found"))
    chosen = joinpath(dir, ".snapshots", "$(splitext(file)[1])@v$(ver).jl")
    isfile(chosen) || return 404, JSON3.write((; error = "Snapshot v$ver not found"))
    # Guard: restoring overwrites the live file, which Pluto may have open (and could re-save its own
    # copy over). If the server is up, require explicit `force` (UI confirm) and warn to close it.
    # ANY Pluto, not just ours (`_notebook_server_up`).
    if get(body, :force, false) !== true && _notebook_server_up()
        return 409, JSON3.write((; error = "The notebook server is running — if \"$file\" is open there, close that tab first (Pluto may re-save its copy over the restore), then confirm.", serverRunning = true))
    end

    cp(chosen, live; force = true)   # overwrite live with the chosen snapshot — no implicit snapshot
    reg = _read_registry(uid)
    e = get(reg, file, Dict{String,Any}())
    e["current"]   = ver             # the live notebook now IS version `ver` → the table shows "v{ver}"
    e["updatedAt"] = string(Dates.now())
    e["updatedBy"] = author_stamp()
    reg[file] = e
    _write_registry!(uid, reg)
    200, JSON3.write((; ok = true, restoredFrom = ver, version = ver))
end

# POST /api/notebooks/prune  { projectUid, file }  → { ok, kept, removed }
# Trim version history down to the CURRENT version: delete every snapshot on disk EXCEPT the one the
# live notebook currently reflects (registry `current`). The live notebook (.jl) and its registry entry
# — crucially its description — are left untouched; prune only removes older .snapshots/ files. Answers
# "I'm happy with this version, drop the rest." No-op-safe: if `current` is 0 or its snapshot is missing,
# it aborts rather than wiping the whole history (so an unset pointer can't nuke everything).
function api_notebooks_prune(body_bytes::Vector{UInt8})
    body = _parse_body(body_bytes)
    body isa Tuple && return body
    uid  = _wstr(body, :projectUid)
    file = _safe_nb_file(get(body, :file, ""))
    (isempty(uid) || file === nothing) && return 400, JSON3.write((; error = "projectUid + file required"))
    Cecelia.valid_uid(uid) || return _bad_uid_response(uid)
    isdir(joinpath(projects_dir(), uid)) || return 404, JSON3.write((; error = "Project not found"))

    reg = _read_registry(uid)
    cur = _reg_current(get(reg, file, Dict{String,Any}()))
    cur == 0 && return 409, JSON3.write((; error = "No current version to keep — snapshot this notebook first, then prune."))

    snapdir = joinpath(_project_notebooks_dir(uid), ".snapshots")
    stem    = splitext(file)[1]
    isfile(joinpath(snapdir, "$(stem)@v$(cur).jl")) ||
        return 409, JSON3.write((; error = "Current version v$cur has no snapshot on disk — nothing pruned."))

    removed = String[]
    for v in _snapshot_versions(uid, file)
        v == cur && continue
        p = joinpath(snapdir, "$(stem)@v$(v).jl")
        isfile(p) && (rm(p); push!(removed, "$(stem)@v$(v).jl"))
    end
    # Registry (incl. description) is deliberately NOT rewritten — prune never changes the description.
    200, JSON3.write((; ok = true, kept = cur, removed = removed))
end
