# ── Plugins API — install / remove a distributable module set ─────────────────────────────────────
#
# POST /api/plugins/install  {url, ref?}  → fetch a PINNED plugin and put it in place
# POST /api/plugins/remove   {name}       → unregister its tasks and delete its directory
#
# Listing lives on the existing `/api/tasks/custom-modules` payload (`plugins`), not a second endpoint:
# a plugin IS a custom module set, and the Settings panel that shows one shows the other.
# See docs/todo/PLUGINS_PLAN.md → P2.
#
# **The fetch is a tarball, never `git`.** An installed app has no git — both installers pull tarballs
# over plain HTTP, and `_is_installed` is defined as "has a VERSION file and has NO `.git`". Download
# is `Downloads` (stdlib, already used by the updater); unpack + verify + place is
# `Cecelia.plugin_unpack!`, which keeps the testable half in the package.
#
# **No auto-update, no background fetch, no install-on-startup.** Every install is one explicit user
# action against one explicit ref. The confirm dialog is the frontend's job; this layer refuses nothing
# on the user's behalf beyond validating the request, because the trust decision is theirs to make and
# a plugin is NOT sandboxed either way.

# Installing a NEW plugin takes effect on a reload; UPDATING one that is already loaded does not.
# Re-`include`ing a Julia struct errors, so a replaced `.jl` cannot be swapped into a running session
# (`load_custom_modules!` skips files it has already loaded). Say so in the response rather than
# letting the user wonder why their edit did nothing — Decision 7.
function _plugin_restart_needed(name::AbstractString)::Bool
    any(m -> m.status == "ok" && m.plugin == String(name), Cecelia.custom_modules_report())
end

# The restart fields of an install/remove reply. `runnerRestartRequired`: the task runner — which a
# backend restart ADOPTS rather than replaces — still holds this plugin's old handlers (or could not be
# reloaded at all), so the server restart alone would leave the new form driving the old code there.
_plugin_restart_reply(name, was_loaded::Bool, load) =
    (; restartRequired       = was_loaded || _runner_restart_needed(load, name),
       runnerRestartRequired = _runner_restart_needed(load, name))

# Refuse to delete or replace plugin `name`'s folder while one of its tasks will still run: a live task
# or an unreached chain step, here (`Cecelia.plugin_busy_funs`) or on the runner. Strict on the runner:
# one that cannot be read is not "idle", and deleting the folder under a running `_run.py` is what the
# check exists to prevent. `nothing` = go ahead; otherwise the `(status, body)` reply. Shared by remove
# and both install routes — an update deletes the same folder a remove does.
function _plugin_busy_reply(name::AbstractString)
    mine = Cecelia.plugin_fun_names(name)
    isempty(mine) && return nothing                 # a new plugin: nothing of it can be running
    busy = Cecelia.plugin_busy_funs(mine)
    if _runner_enabled()
        remote = try
            tasks = something(_runner_live_tasks(), Any[])
            vcat(String[String(get(t, "fun_name", "")) for t in tasks if t isa AbstractDict],
                 Cecelia.runner_chain_funs(_RUNNER))
        catch e
            return 409, JSON3.write((; error = "could not ask the task runner what is running — try again " *
                                               "($(sprint(showerror, e)))"))
        end
        append!(busy, f for f in remote if f in mine)
    end
    unique!(busy)
    isempty(busy) && return nothing
    409, JSON3.write((; error = "still running: $(join(busy, ", ")) — cancel it first"))
end

# 409, not 400: "still running" is a state that will pass later, not a malformed request.
_is_still_running(err) = occursin("still running", something(err, ""))

function api_plugins_install(body::Vector{UInt8})
    req = try
        JSON3.read(String(body), Dict{String,Any})
    catch
        return 400, JSON3.write((; error = "invalid JSON body"))
    end
    url = strip(string(get(req, "url", "")))
    ref = strip(string(get(req, "ref", "")))
    isempty(url) && return 400, JSON3.write((; error = "url is required"))
    # https only: a plugin is code that runs as you, and plain http lets anyone on the network swap it
    startswith(url, "https://") || return 400, JSON3.write((; error = "url must be https"))

    name = Cecelia.plugin_name_from_url(url)
    was_loaded = _plugin_restart_needed(name)
    # Checked before the download too, so a busy update is refused before minutes of fetching; the
    # package re-checks this process at the moment it replaces the folder (`_plugin_place!`).
    busy = _plugin_busy_reply(name)
    busy === nothing || return busy

    tmp = mktempdir()
    try
        tarball = joinpath(tmp, "plugin.tar.gz")
        src     = Cecelia.plugin_tarball_url(url, ref)
        try
            # No total timeout, matching the updater: Downloads.jl already aborts on a stalled
            # connection, and a wall-clock cap would kill a legitimately slow large download.
            Downloads.download(src, tarball)
        catch e
            return 502, JSON3.write((; error = "download failed: $(sprint(showerror, e))", source = src))
        end
        res = Cecelia.plugin_unpack!(tarball, url; ref = ref, busy_funs = Cecelia.plugin_busy_funs)
        res.ok || return (_is_still_running(res.error) ? 409 : 400),
                         JSON3.write((; error = res.error, source = src))

        # Pick up the newly-dropped .jl immediately — installing a plugin whose tasks only appear after
        # a manual Reload would read as a failed install.
        load = _load_custom_modules_everywhere!()
        200, JSON3.write((; ok = true, name = res.name, dir = res.dir, source = src, ref = ref,
                            loaded = load.loaded, failed = [(; path = p, error = m) for (p, m) in load.failed],
                            _plugin_restart_reply(res.name, was_loaded, load)...,
                            _custom_modules_payload()...))
    catch e
        500, JSON3.write((; error = sprint(showerror, e)))
    finally
        rm(tmp; recursive = true, force = true)
    end
end

"""
POST /api/plugins/install-local {name} — install an example plugin from THIS checkout.

`docs/examples/plugins/<name>/` is the source and the GitHub repo is a mirror published at release
time, so on a checkout the newest copy is already on disk. Without this, updating a plugin you are
editing meant pushing to GitHub and pulling the same files back — and the window where the two
disagree is exactly how a stale form reached the screen while the fix sat in the worktree.

No network, no tarball, no `gh`. Offers nothing when `docs/examples/plugins` is absent, which is the
structural test for "is this a checkout".
"""
function api_plugins_install_local(body::Vector{UInt8})
    req = try
        JSON3.read(String(body), Dict{String,Any})
    catch
        return 400, JSON3.write((; error = "invalid JSON body"))
    end
    name = strip(string(get(req, "name", "")))
    isempty(name) && return 400, JSON3.write((; error = "name is required"))

    was_loaded = _plugin_restart_needed(name)
    busy = _plugin_busy_reply(name)
    busy === nothing || return busy
    res = Cecelia.plugin_install_local!(name; busy_funs = Cecelia.plugin_busy_funs)
    res.ok || return (_is_still_running(res.error) ? 409 : 400), JSON3.write((; error = res.error))

    load = _load_custom_modules_everywhere!()
    200, JSON3.write((; ok = true, name = res.name, dir = res.dir, source = "bundled:$name", ref = "",
                        loaded = load.loaded,
                        failed = [(; path = p, error = m) for (p, m) in load.failed],
                        _plugin_restart_reply(res.name, was_loaded, load)...,
                        _custom_modules_payload()...))
end

function api_plugins_remove(body::Vector{UInt8})
    req = try
        JSON3.read(String(body), Dict{String,Any})
    catch
        return 400, JSON3.write((; error = "invalid JSON body"))
    end
    name = strip(string(get(req, "name", "")))
    isempty(name) && return 400, JSON3.write((; error = "name is required"))
    # The name indexes a directory under the plugins root, so it must not be able to escape it.
    (occursin('/', name) || occursin('\\', name) || name in (".", "..")) &&
        return 400, JSON3.write((; error = "invalid plugin name"))

    # `plugin_remove!` checks this process only. With the runner on, the plugin's tasks (and chains)
    # run THERE, so it is asked too — `_plugin_busy_reply`.
    busy = _plugin_busy_reply(name)
    busy === nothing || return busy

    res = Cecelia.plugin_remove!(name)
    # 409, not 400: "still running" is a state that will pass later, not a malformed request.
    res.ok || return (_is_still_running(res.error) ? 409 : 404),
                     JSON3.write((; error = res.error))
    # Prunes the deleted files from the runner's registry as well; here they are already unregistered.
    # When that fails the runner still holds the plugin's handlers — and a reinstall at the same path
    # would then be skipped there as already loaded — so the reply says the runner needs a restart.
    load = _load_custom_modules_everywhere!()
    200, JSON3.write((; ok = true, name = name, unregistered = res.removed,
                        _plugin_restart_reply(name, false, load)...,
                        _custom_modules_payload()...))
end
