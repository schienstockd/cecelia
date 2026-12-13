import TOML
# config.jl is included before utils.jl (which also imports it), so declare it here rather than
# relying on a later include having bound the name by the time a body first runs.
import JSON3

# Bootstrap: config-dir resolution + custom.toml merge + hot-reload. The domain-specific accessors
# and mutators live in `config/*.jl`, included at the bottom of this file — split out to keep this
# file scoped to the runtime state and its lifecycle (top-churned in git history; no invariants at
# stake in the split).

const _DEFAULT_CONF_PATH = joinpath(@__DIR__, "..", "config.toml")
const _CONF = Ref(Dict{String,Any}())

# `config_dir` / `ensure_config_dir` / `expand_user` live in `config_dir.jl` (included before this file):
# Base-only, so the dev supervisor and `pixi run stop` resolve the same dir without loading Cecelia.

function _deep_merge(a::Dict, b::Dict)::Dict
    result = copy(a)
    for (k, v) in b
        result[k] = (v isa Dict && get(a, k, nothing) isa Dict) ?
            _deep_merge(a[k], v) : v
    end
    result
end

# custom.toml keys that were RENAMED, as `(table, old, new)`. A user who set the old key keeps their
# value under the new name; `init_cecelia!` rewrites the file once so the old key does not linger
# and later writers (`set_pool_limit!`) do not have two names for one setting.
const _CUSTOM_CONF_RENAMES = (
    ("pools", "network", "hpc"),   # the unused `network` pool became the HPC lane (HPC_PLAN.md D6)
)

"""
    migrate_custom_conf!(cfg) -> Vector{String}

Apply [`_CUSTOM_CONF_RENAMES`](@ref) to a parsed `custom.toml` in place. Returns one note per change,
empty when nothing needed migrating. When both names are present the NEW one wins and the old is
dropped: it was written later, by a version that already knew the new name.
"""
function migrate_custom_conf!(cfg::AbstractDict)::Vector{String}
    notes = String[]
    for (tbl, old, new) in _CUSTOM_CONF_RENAMES
        t = get(cfg, tbl, nothing)
        (t isa AbstractDict && haskey(t, old)) || continue
        v = pop!(t, old)
        if haskey(t, new)
            push!(notes, "[$tbl] $old dropped: $new is already set")
        else
            t[new] = v
            push!(notes, "[$tbl] $old renamed to $new")
        end
    end
    notes
end

"""
    _renamed_pool(name) -> String

`name`, or the pool it was renamed to. For pool names stored OUTSIDE custom.toml, which
`migrate_custom_conf!` cannot rewrite: a saved chain node's override, a drop-in module's spec.
"""
function _renamed_pool(name::String)::String
    for (tbl, old, new) in _CUSTOM_CONF_RENAMES
        tbl == "pools" && old == name && return new
    end
    name
end

"""
    custom_toml_path([dev_dir]) -> String

Absolute path to the user's `custom.toml`, inside [`config_dir`](@ref). The one path the setup
wizard writes and `init_cecelia!` reads.
"""
custom_toml_path(dev_dir::Union{String,Nothing} = nothing)::String =
    joinpath(config_dir(dev_dir), "custom.toml")

"""
Initialise Cecelia configuration. Merges the bundled `config.toml` with the user `custom.toml`
found at [`custom_toml_path`](@ref) (see [`config_dir`](@ref) for how the location is resolved).
"""
function init_cecelia!(dev_dir::Union{String,Nothing} = nothing)
    resolved = config_dir(dev_dir)

    cfg = if isfile(_DEFAULT_CONF_PATH)
        @info "Loaded default config" path = _DEFAULT_CONF_PATH
        TOML.parsefile(_DEFAULT_CONF_PATH)
    else
        @warn "Default config not found" path = _DEFAULT_CONF_PATH
        Dict{String,Any}()
    end

    custom = joinpath(resolved, "custom.toml")
    if isfile(custom)
        @info "Merging custom config" path = custom
        user = TOML.parsefile(custom)
        notes = migrate_custom_conf!(user)
        if !isempty(notes)
            # The merge below uses the migrated dict either way; a failed rewrite only means the
            # migration runs again next launch.
            try
                write_atomic(io -> TOML.print(io, user), custom)
                @info "Migrated custom config" path = custom changes = notes
            catch e
                @warn "Could not rewrite migrated custom config; applied in memory" path = custom exception = e
            end
        end
        cfg = _deep_merge(cfg, user)
    else
        @warn "Custom config not found, using defaults only" path = custom
    end

    _CONF[] = cfg
    nothing
end

function cecelia_conf()::Dict{String,Any}
    isempty(_CONF[]) && init_cecelia!()
    _CONF[]
end

"""
    cecelia_version() -> String

The package version, from `app/Project.toml`. **The one runtime reader.** `CITATION.cff` and
`frontend/package.json` carry the same string for user-facing tools that cannot see Julia; the
release-cutting checklist (`docs/RELEASING.md`) bumps all three together, and a testset in
`app/test/suite.jl` fails the suite if they diverge.
"""
cecelia_version()::String = string(pkgversion(@__MODULE__))

const _CECELIA_COMMIT = Ref{Union{Nothing,String}}(nothing)
const _CECELIA_COMMIT_AT = Ref(0.0)     # `time()` of the read `_CECELIA_COMMIT` holds
const _CECELIA_COMMIT_TTL = 30.0        # seconds a read is trusted for (a long-lived dev backend sees a pull)
# Does this process's loaded code follow HEAD? `nothing` = ask (`isdefined(Main, :Revise)`); tests pin it.
const _COMMIT_FOLLOWS_HEAD = Ref{Union{Nothing,Bool}}(nothing)
_commit_follows_head()::Bool = something(_COMMIT_FOLLOWS_HEAD[], isdefined(Main, :Revise))

"""
    cecelia_commit(root; fresh = false) -> String

The git commit the running code came from, or `""` for a tagged release (its version already names
the code). A release tag in `VERSION` means a release. Otherwise a dev-channel install's `.cecelia-version`
(`dev @ <branch> <sha>`, written by `install.sh` / `install.ps1` and the dev-channel apply), then
`git rev-parse HEAD` in a source checkout.
It names the code this process RUNS. Without Revise (`pixi run prod`, the detached runner) that is the
code it loaded, so the commit is read once and kept — a `git pull` under it changes nothing it runs.
With Revise (`pixi run dev`), a pull or checkout reloads the code, so the commit follows HEAD: cached
for `_CECELIA_COMMIT_TTL` seconds, and `fresh = true` re-reads now — every caller that records or
compares code identity passes it (the run-log stamp, board export provenance, chain reuse), so the TTL
only spares a `git` spawn for a display. A dev
checkout with uncommitted edits still reports its HEAD; the commit names the base, not the working tree.
Stamped as `ceceliaCommit` beside `ceceliaVersion` (run log, board export provenance). See
`docs/todo/GALAXY_LESSONS_PLAN.md` (L0).
"""
function cecelia_commit(root::AbstractString = dirname(pkgdir(@__MODULE__)); fresh::Bool = false)::String
    c = _CECELIA_COMMIT[]
    c === nothing || _commit_follows_head() || return c       # the code this process loaded
    (c === nothing || fresh || time() - _CECELIA_COMMIT_AT[] > _CECELIA_COMMIT_TTL) || return c
    c = _read_commit(root)
    _CECELIA_COMMIT_AT[] = time()
    _CECELIA_COMMIT[] = c
end

function _read_commit(root::AbstractString)::String
    _rd(f) = (p = joinpath(root, f); isfile(p) ? String(strip(try read(p, String) catch; "" end)) : "")
    ver, marker = _rd("VERSION"), _rd(".cecelia-version")
    # A release tag in VERSION is the answer whatever marker is left over: a dev → stable update ships
    # VERSION but not `.cecelia-version`. A dev-channel apply writes VERSION = "dev" beside its marker
    # (`api/src/update_api.jl`, the dev branch of the apply), so "dev" or no VERSION reads the marker.
    !isempty(ver) && ver != "dev" && return ""
    if startswith(marker, "dev ")
        sha = String(last(split(marker)))
        return occursin(r"^[0-9a-f]{7,40}$", sha) ? sha : ""
    end
    isempty(marker) || return ""                            # an installed release's provenance line
    sha = git_probe("rev-parse", "HEAD"; dir = root)
    occursin(r"^[0-9a-f]{40}$", sha) ? sha : ""
end

function _cfg_dir(key::String, default::String)::String
    d = get(cecelia_conf(), "dirs", Dict{String,Any}())
    expand_user(string(get(d, key, default)))
end

const _PROJECTS_DIR_PLACEHOLDER = "/path/to/projects"

projects_dir()::String = _cfg_dir("projects", _PROJECTS_DIR_PLACEHOLDER)

"""
    default_export_dir() -> String

Where bundles land when the caller doesn't pick a destination: a `cecelia_exports/` sibling of the
projects dir (next to — not inside — the projects tree). Both separators are stripped: the setup
screen stores the typed path verbatim, and on Windows `D:\\Cecelia\\projects\\` would otherwise give
`dirname` the projects dir itself, landing exports inside it."""
default_export_dir()::String = joinpath(dirname(rstrip(projects_dir(), ['/', '\\'])), "cecelia_exports")

"""
    setup_required() -> Bool

`true` when first-launch setup is still needed: no `custom.toml` yet, or the projects dir is
unconfigured / still the placeholder / not an existing directory. The API exposes this as
`setup_required` so the frontend can route to `/setup`. See `docs/todo/ONBOARDING_PLAN.md`.
"""
function setup_required()::Bool
    isfile(custom_toml_path()) || return true
    p = projects_dir()
    isempty(p) || p == _PROJECTS_DIR_PLACEHOLDER || !isdir(p)
end

"""
    set_projects_dir!(path) -> String

Persist `path` as `dirs.projects` in the user's `custom.toml` (creating the file/dir if needed,
**merging** so other keys survive) and hot-reload config. Writer half of the config pair — it
targets the same [`custom_toml_path`](@ref) the reader uses. The literal string is stored (so a
leading `~` stays portable across users); `expand_user` happens on read in `_cfg_dir`. Returns the
stored path. Creating/validating the projects directory itself is the caller's job (the setup
endpoint). See `docs/todo/ONBOARDING_PLAN.md` (D1/D3).
"""
function set_projects_dir!(path::AbstractString)::String
    stored   = strip(String(path))
    ensure_config_dir()
    cfg_path = custom_toml_path()
    cfg = isfile(cfg_path) ? TOML.parsefile(cfg_path) : Dict{String,Any}()
    dirs = get(cfg, "dirs", Dict{String,Any}())
    dirs["projects"] = stored
    cfg["dirs"] = dirs
    write_atomic(io -> TOML.print(io, cfg), cfg_path)
    init_cecelia!()   # hot-reload: _CONF[] refreshed in place, accessors read it live (D3)
    stored
end

# ── User modules + plugins: where they live ──
# Paths only. Loading them is tasks/custom_modules.jl + tasks/plugins.jl; the python bridge reads
# `plugin_roots` too (each plugin's `python/` goes on PYTHONPATH), so they sit at the bottom tier.
const PLUGINS_SUBDIR = "plugins"

"""
    custom_modules_dir([dev_dir]) -> String

The per-user custom-modules root, `<config_dir>/modules` (see [`config_dir`](@ref)).
"""
custom_modules_dir(dev_dir::Union{String,Nothing} = nothing)::String =
    joinpath(config_dir(dev_dir), "modules")

"""
    plugins_dir([dev_dir]) -> String

The plugin root, `<config_dir>/modules/plugins` (see [`custom_modules_dir`](@ref)).
"""
plugins_dir(dev_dir::Union{String,Nothing} = nothing)::String =
    joinpath(custom_modules_dir(dev_dir), PLUGINS_SUBDIR)

"""
    plugin_roots(; dev_dir=nothing) -> Vector{String}

Absolute path of every installed plugin directory, **sorted**.

Sorted on purpose: precedence between two same-tier plugins is first-wins, and `readdir` yields
filesystem order — which differs between machines. Without the sort, which plugin won a `fun_name`
clash would depend on the disk.
"""
function plugin_roots(; dev_dir::Union{String,Nothing} = nothing)::Vector{String}
    _plugin_roots_at(plugins_dir(dev_dir))
end

_plugin_roots_at(root::AbstractString)::Vector{String} =
    isdir(root) ? sort!(String[e for e in readdir(root; join = true) if isdir(e)]) : String[]

# A plugin's OPTIONAL shared Python package folder (docs/CUSTOM_MODULES.md → plugin layout).
const PLUGIN_PYTHON_SUBDIR = "python"

"""
    plugin_python_dirs(roots = plugin_roots()) -> Vector{String}

Each plugin root's shared `python/` folder that exists, in `roots`' order — the ONE list both
`run_py`'s `PYTHONPATH` (`_custom_modules_pydirs`) and a plugin step's code hash
(`plugins_python_files`) are built from, so every plugin package a PLUGIN step's runner can import is
in its hash. Not hashed: these packages in a hand-dropped step's stamp, and the `<config_dir>/modules`
root ahead of them on `PYTHONPATH`, for either tier — Python imported from there is not followed
(`module_code_files`).
"""
plugin_python_dirs(roots::AbstractVector{<:AbstractString} = plugin_roots())::Vector{String} =
    String[d for d in (joinpath(p, PLUGIN_PYTHON_SUBDIR) for p in roots) if isdir(d)]

# ── The active user profile ──
const _DEFAULT_PROFILE = "default"

"""
    active_profile_name() -> String

Active user-profile name from `custom.toml [ai].profile`, defaulting to `"default"`. Kiwi turns,
per-profile settings and project ownership all read this — see `docs/todo/USER_PROFILE_PLAN.md`
(the primitive was originally Kiwi-scoped in `LOGIN_CREDENTIAL_ISOLATION_PLAN`; the `[ai]` TOML
section stays put per Phase 3, only the code identifiers renamed).
"""
active_profile_name()::String =
    string(get(get(cecelia_conf(), "ai", Dict{String,Any}()), "profile", _DEFAULT_PROFILE))

# ── Domain-specific config surfaces (all in the Cecelia module namespace) ──────
# Order: models → binaries → throttle → image_format. `binaries.jl` uses `_cfg_dir`/`expand_user`
# from above; `throttle.jl` and `image_format.jl` use `custom_toml_path`/`ensure_config_dir`/
# `init_cecelia!`/`write_atomic` (the last comes from utils.jl and is call-time, not load-time).
# `image_format.jl`'s `_bf2raw_lib_dir` default uses `bioformats2raw_bin` from binaries.jl.
include("config/models.jl")
include("config/binaries.jl")
include("config/throttle.jl")
include("config/image_format.jl")
include("config/tls.jl")
include("config/server_threads.jl")
include("config/viewer_cache.jl")
include("config/shared_workstation.jl")
# ── Per-profile settings — config/profile_settings.jl is included from Cecelia.jl, beside the AI block.
