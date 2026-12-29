# ── Task registries: built-in and custom (user drop-in) ──────────────────────
#
# Every task registers itself at include time, beside its struct: a built-in with
# `register_builtin_task!` (composites, which have no .jl, in task_registry.jl), a user module dropped
# into `<config_dir>/modules/` with `register_task!`. Both fill runtime dicts that
# `_task_from_fun_name` and the default `_spec_path` consult, so the framework never names a concrete
# task type. Built-ins always win on a fun_name clash. See `load_custom_modules!` (custom_modules.jl),
# docs/MODULES.md and docs/CUSTOM_MODULES.md.

const _BUILTIN_TASKS      = Dict{String, CciaTask}()   # fun_name     => instance
const _BUILTIN_SPEC_PATHS = Dict{DataType, String}()   # concrete type => spec .json path

"""
    register_builtin_task!(fun_name, task; spec) -> CciaTask

Register a task that ships with Cecelia — called once at top level, right after the task's struct, with
its spec beside it: `register_builtin_task!("cleanupImages.denoise", Denoise(); spec = joinpath(@__DIR__,
"denoise.json"))`. One `fun_name` per concrete type, and a name registers once: a duplicate is an error
at load, not a silent overwrite. A `CompositeTask` (one type for every composite) keys its spec by name.
"""
function register_builtin_task!(fun_name::AbstractString, task::CciaTask; spec::AbstractString)
    fn = String(fun_name)
    haskey(_BUILTIN_TASKS, fn) && error("built-in task \"$fn\" is registered twice")
    if task isa CompositeTask
        _COMPOSITE_SPEC_PATHS[fn] = String(spec)
        _register_cohort_composite!(fn, task, spec)
    else
        T = typeof(task)
        haskey(_BUILTIN_SPEC_PATHS, T) && error("built-in task type $T is registered twice (\"$fn\")")
        _BUILTIN_SPEC_PATHS[T] = String(spec)
    end
    _BUILTIN_TASKS[fn] = task
    task
end

"""
    _fun_name_map() -> Dict{String,CciaTask}

Every built-in task by `fun_name` — a fresh copy, so a caller may mutate it. Custom tasks are not in it
(they live in `_CUSTOM_TASKS`).
"""
_fun_name_map()::Dict{String, CciaTask} = copy(_BUILTIN_TASKS)

# ── Custom (user-drop-in) task registry ───────────────────────────────────────
const _CUSTOM_TASKS      = Dict{String, CciaTask}()   # fun_name       => instance
const _CUSTOM_SPEC_PATHS = Dict{String, String}()     # _custom_spec_key(fun_name, task) => spec .json path
const _CUSTOM_TASK_LOCK  = ReentrantLock()

# The `_CUSTOM_SPEC_PATHS` key for a custom task: its concrete type name — except a `CompositeTask`, one
# type shared by every composite, which is keyed by name (`"CompositeTask:<fun_name>"`, the same key its
# `_task_spec` caches under). Keyed by type alone, every custom composite shared one slot, and
# `_spec_path(::CompositeTask)` never found any of them: no steps, no cohort parts.
_custom_spec_key(fun_name::AbstractString, task::CciaTask)::String =
    task isa CompositeTask ? "CompositeTask:" * String(fun_name) : string(typeof(task))

# Drop a custom task's cached spec, so a re-registration (a module edited, or deleted and replaced under
# the same name) is read fresh — else a composite keeps running its OLD steps. The cache key is
# `_custom_spec_key`. Call OUTSIDE `_CUSTOM_TASK_LOCK`: `_task_spec` takes that lock while holding
# `_SPEC_CACHE_LOCK`, so the reverse nesting could deadlock.
function _forget_custom_spec!(key::AbstractString)
    lock(_SPEC_CACHE_LOCK) do
        delete!(_SPEC_CACHE, String(key))
    end
    nothing
end

# ── fun_name precedence: built-in > hand-dropped > plugin (PLUGINS_PLAN Decision 3) ───────────────
#
# Who currently owns each registered fun_name, so a later registration can be judged against it
# instead of blindly overwriting it (which is what `register_task!` used to do — silent last-one-wins,
# with the winner decided by `walkdir`'s filesystem order).
const _CUSTOM_TASK_SOURCE = Dict{String, @NamedTuple{path::String, tier::Int,
                                                     plugin::Union{String,Nothing}}}()

# Which module files registered each concrete task type, and the types two of them did. Every module is
# `include`d into the one `Cecelia` module and Julia accepts an identical struct twice, so a fork that
# kept the struct name shares the TYPE: the file loaded last supplies the methods, whichever file holds
# the `fun_name`. Losing registrations count: their methods are loaded too. A conflict stays until
# restart even when a file is deleted (its methods stay loaded), unless every other file is gone when
# the type is registered again.
const _CUSTOM_TYPE_FILES     = Dict{DataType, Vector{String}}()
const _CUSTOM_TYPE_CONFLICTS = Dict{DataType, Vector{String}}()

# Note that module file `path` registers `task`'s type. Not a `CompositeTask`: one type for every composite.
function _note_task_type_file!(task::CciaTask, path::String)
    task isa CompositeTask && return
    T = typeof(task)
    lock(_CUSTOM_TASK_LOCK) do
        files = filter(p -> p == path || isfile(p), get(_CUSTOM_TYPE_FILES, T, String[]))
        path in files || push!(files, path)
        _CUSTOM_TYPE_FILES[T] = files
        length(files) > 1 ? (_CUSTOM_TYPE_CONFLICTS[T] = sort(files; by = splitpath)) :
                            delete!(_CUSTOM_TYPE_CONFLICTS, T)
    end
    nothing
end

# The files that share the type behind `fun_name` — `(type name, files)`, no files when only one defines
# it. A module may register a built-in's type under its own name and define nothing, so a built-in's
# counts only when the module's file replaced its `_run_task`.
function _task_type_conflict(fun_name::AbstractString)::Tuple{String, Vector{String}}
    fn = String(fun_name)
    lock(_CUSTOM_TASK_LOCK) do
        task = @something(get(_BUILTIN_TASKS, fn, nothing), get(_CUSTOM_TASKS, fn, nothing), Some(nothing))
        task === nothing && return ("", String[])
        T = typeof(task)
        haskey(_BUILTIN_SPEC_PATHS, T) || return (string(nameof(T)), copy(get(_CUSTOM_TYPE_CONFLICTS, T, String[])))
        noted = get(_CUSTOM_TYPE_FILES, T, String[])
        isempty(noted) && return (string(nameof(T)), String[])
        ran = Set(String(m.file) for m in methods(_run_task, Tuple{T, Vararg}))
        files = filter(in(ran), noted)
        (string(nameof(T)), isempty(files) ? files : ["(built-in)"; files])
    end
end

# Set by `load_custom_modules!` around each `Base.include` so `register_task!` can tell WHICH file is
# registering without changing its signature — a dropped module's `.jl` calls `register_task!` exactly
# as documented, and stays unaware that tiers exist.
const _LOADING_SOURCE = Ref{Any}(nothing)

# Refused registrations, keyed by losing-path + fun_name so re-running the loader cannot double-count.
const _CUSTOM_TASK_CLASHES = Dict{String, Any}()

function _record_task_clash!(fn, path, plugin, tier, winner, winner_tier)
    lock(_CUSTOM_TASK_LOCK) do
        _CUSTOM_TASK_CLASHES[string(path, "::", fn)] =
            (; fun_name = String(fn), path = String(path), plugin, tier,
               winner = winner === nothing ? nothing : String(winner), winner_tier)
    end
    @warn "Custom task name clash — this task was NOT registered" fun_name = fn losing = path winner =
        something(winner, "(built-in)")
    nothing
end

"""
    custom_task_clashes() -> Vector{NamedTuple}

Every `fun_name` collision seen this session: `(; funName, path, plugin, tier, winner, winnerTier)`,
tiers already rendered as words for display. Backs the clash list in Settings → Custom modules.

A clash is NOT a load failure — the losing file `include`s perfectly well, it just doesn't get the
name — so it cannot be reported through `custom_modules_report`, which only knows `ok` vs `error`.
Without this the losing task is simply absent from the UI with nothing anywhere saying why.

Entries whose losing file no longer exists are dropped, so deleting a module stops it being reported
without needing a restart (same rule `custom_modules_report` uses).
"""
function custom_task_clashes()
    lock(_CUSTOM_TASK_LOCK) do
        [(; funName    = c.fun_name,
            path       = c.path,
            plugin     = c.plugin,
            tier       = tier_name(c.tier),
            winner     = c.winner,
            winnerTier = tier_name(c.winner_tier))
         for c in values(_CUSTOM_TASK_CLASHES) if isfile(c.path)]
    end
end

"""
    register_task!(fun_name, task; spec) -> CciaTask

Register a user/custom task at runtime — called from a dropped module's `.jl` at include time. Records
the instance under `fun_name` and its JSON spec path (keyed by concrete type) so `_task_from_fun_name`
and `_spec_path` resolve it exactly like a built-in. `spec` must be an existing `.json` file.
Idempotent: re-registering from the SAME file replaces the entry. See `load_custom_modules!` and
docs/CUSTOM_MODULES.md.

**A clash with a different file does not overwrite** (PLUGINS_PLAN Decision 3). Precedence is
built-in > hand-dropped > plugin, and within a tier the file with the earlier PATH wins — whenever it
was loaded. A fresh process loads path-sorted (`load_custom_modules!`), so there that is also "the
first file loaded"; but a long-lived process (the detached runner) that loads `alpha/` after `zeta/`
already holds the name must still hand it to `alpha/`, or it disagrees with a freshly started API
process about whose handler a `fun_name` runs.
The loser is recorded in [`custom_task_clashes`](@ref) and surfaced in Settings; it is never silently
dropped. This is what stops an installed plugin quietly taking over a name the user's own drop-in
module already uses.

A second file registering the same task TYPE makes every name of that type refuse to run
(`custom_task_conflict_error`): the two files share its methods.

Always returns `task`, registered or not: a module's `.jl` must not fail to load merely because it
lost a name — its other tasks may be fine, and the clash is reported rather than thrown.
"""
function register_task!(fun_name::AbstractString, task::CciaTask; spec::AbstractString)
    # first: a registration that fails or loses the name below still has its methods loaded
    _LOADING_SOURCE[] === nothing || _note_task_type_file!(task, String(_LOADING_SOURCE[].path))
    isfile(spec) ||
        throw(ArgumentError("register_task!(\"$fun_name\"): spec file not found: $spec"))
    fn  = String(fun_name)
    src = _LOADING_SOURCE[]
    # No loading context = a direct call (REPL, a test). Treat it as hand-dropped: it is the user
    # acting on their own machine, which is exactly that tier.
    tier   = src === nothing ? TIER_USER    : src.tier
    path   = src === nothing ? String(spec) : src.path
    plugin = src === nothing ? nothing      : src.plugin

    # Built-ins outrank everything and are resolved AHEAD of this registry by `_task_from_fun_name`,
    # so such a registration is already inert. Record it so Settings can say why the task never shows
    # up, rather than leaving the author to guess.
    if haskey(_BUILTIN_TASKS, fn)
        _record_task_clash!(fn, path, plugin, tier, nothing, TIER_BUILTIN)
        return task
    end
    lock(_CUSTOM_TASK_LOCK) do
        prev = get(_CUSTOM_TASK_SOURCE, fn, nothing)
        if prev !== nothing && prev.path != path
            # Decided by (tier, path) alone — never by which file happened to load first — so every
            # process that has loaded both files names the same winner, whatever its load history.
            # Path compared per COMPONENT, the order `user_task_specs` walks to pick the form: as whole
            # strings `plugins/ccia-x/` sorts before `plugins/ccia/` ('-' < '/'), and the form would be
            # one plugin's while the other's handler ran.
            if prev.tier > tier || (prev.tier == tier && splitpath(prev.path) < splitpath(path))
                _record_task_clash!(fn, path, plugin, tier, prev.path, prev.tier)
                return   # incumbent keeps the slot
            end
            _record_task_clash!(fn, prev.path, prev.plugin, prev.tier, path, tier)
        end
        # The winner is not a loser: a record left from when this file lost the name would keep
        # naming a winner that no longer holds it.
        delete!(_CUSTOM_TASK_CLASHES, string(path, "::", fn))
        _CUSTOM_TASKS[fn]                        = task
        _CUSTOM_SPEC_PATHS[_custom_spec_key(fn, task)] = String(spec)
        _CUSTOM_TASK_SOURCE[fn]                  = (; path, tier, plugin)
        _register_cohort_composite!(fn, task, spec)
    end
    _forget_custom_spec!(_custom_spec_key(fn, task))
    task
end

# Hand a composite's declared steps down to the cohort check (`COHORT_COMPOSITE_STEPS`, qc_cohort.jl),
# which needs them to answer for a composite (`cohort_parts`) but sits below the task layer. Read off the
# raw spec — no `_task_spec` cache entry made at registration. No-op for a non-composite.
function _register_cohort_composite!(fn::String, task::CciaTask, spec::AbstractString)
    task isa CompositeTask && isfile(spec) || return
    register_cohort_composite!(fn, _composite_names_in(JSON3.read(read(spec, String), Dict{String,Any})))
end

"""
    task_source_stamp(fun_name; bank_in = nothing) -> Union{Dict{String,Any},Nothing}

Where a registered non-built-in task came from, for its run-log entry (`source`, see the run-log
header): `{tier: "plugin", plugin, version, ref?, sha256?, changedSinceLoad?}` from the plugin's manifest
and install record plus a hash of the step's code files (`_stamp_code_hash!`), or
`{tier: "hand-dropped", file, sha256, files, changedSinceLoad?, snapshot?}` for a hand-dropped module
(`_hand_dropped_stamp`; tiers spelled by `tier_name`, as the clash report does). `bank_in` = the
project dir to keep a copy of a hand-dropped module's code in (`bank_module_code!`). `nothing` for a built-in or an unknown name: the
app version and commit already name a built-in's code. Never throws.
"""
function task_source_stamp(fun_name::AbstractString; bank_in::Union{AbstractString,Nothing} = nothing)::Union{Dict{String,Any},Nothing}
    src = lock(_CUSTOM_TASK_LOCK) do
        get(_CUSTOM_TASK_SOURCE, String(fun_name), nothing)
    end
    src === nothing && return nothing
    src.tier == TIER_PLUGIN && src.plugin !== nothing ||
        return _hand_dropped_stamp(String(fun_name), src.path, src.tier; bank_in)
    d = Dict{String,Any}("tier" => tier_name(src.tier), "plugin" => String(src.plugin))
    dir = _plugin_dir_of(src.path, String(src.plugin))
    # a reinstall can change the code under the same version — the step's own files or a shared
    # `python/` package its runner imports: every plugin's is on its PYTHONPATH (`plugins_python_files`)
    _stamp_code_hash!(d, String(fun_name), src.path;
                      extra = dir === nothing ? Pair{String,String}[] : plugins_python_files(dirname(dir)))
    dir === nothing && return d
    m = read_plugin_manifest(dir)
    isempty(m.version) || (d["version"] = m.version)
    ref = string(get(read_install_record(dir), "ref", ""))
    isempty(ref) || (d["ref"] = ref)
    d
end

# A hand-dropped module has no version or install record, and is often written for one analysis (by the
# user or by Claude) and edited between runs — so its stamp carries the code itself: `sha256` over the
# files that make the step (`module_code_files`), the file names, and `snapshot`, the project-relative
# folder holding a copy (`bank_module_code!`) when the caller names a project. `changedSinceLoad` = the
# `.jl` on disk is newer than the one `include`d this session (only a restart loads it), so the Julia
# half that RAN may differ from the hashed one; the spec and `_run.py` are read fresh on every run.
# `sha256` (+ `changedSinceLoad`) over a module's code files — a plugin's step too: its `version` is a
# label a reinstall or a branch update keeps, so chain reuse (`_reuse_source_same`) compares the hash.
# `extra` = further files the step runs (the plugins' shared packages), hashed after its own. Returns the
# step's OWN files only (`module_code_files`) — what a hand-dropped stamp lists and banks.
function _stamp_code_hash!(d::Dict{String,Any}, fn::String, path::String;
                           extra::AbstractVector{<:Pair} = Pair{String,String}[])
    own = module_code_files(fn, path)
    files = vcat(own, extra)
    isempty(files) && return own
    d["sha256"] = module_code_hash(files)
    _custom_module_stale(path) && (d["changedSinceLoad"] = true)
    own
end

function _hand_dropped_stamp(fn::String, path::String, tier::Int; bank_in = nothing)::Dict{String,Any}
    d = Dict{String,Any}("tier" => tier_name(tier), "file" => basename(path))
    # its runner can `import` any plugin's shared package — the ones `run_py` puts on PYTHONPATH, read off
    # `plugins_dir()` as `_custom_modules_pydirs` reads them — so those count toward the hash; only its
    # own files are listed and banked: plugin code has its own version and install record
    files = _stamp_code_hash!(d, fn, path; extra = plugins_python_files(plugins_dir()))
    isempty(files) && return d
    d["files"]  = first.(files)
    if bank_in !== nothing
        try
            d["snapshot"] = bank_module_code!(bank_in, d["sha256"], files)
        catch e
            @warn "could not bank the module's code with the project" fun_name = fn exception = e
        end
    end
    d
end

"""
    module_code_files(fun_name, path) -> Vector{Pair{String,String}}

The files that make a hand-dropped step, as `name => path` sorted by name — a name is the path below the
`.jl`'s folder with `/` separators (a spec kept elsewhere: its base name): the `.jl` that registered it, the spec it
registered, and every `.py` in the `.jl`'s folder and below it — its `<stem>_run.py` and the helpers
and packages it can import, since the runner's folder is on its `sys.path` (docs/CUSTOM_MODULES.md →
*The three files*) — except other modules' code: a `<other>_run.py` beside an `<other>.jl` in the same
folder or any folder below it (a subfolder holding another module's `.jl` is still walked, since this
step's runner can import its other `.py` files), and `plugins/`. A symlinked subfolder (a package
developed in a checkout elsewhere) is followed like a real one (`_walk_code_tree`). Python imported from
anywhere else is not followed — but every stamp, a hand-dropped step's and a plugin step's, adds every
plugin's shared `python/` (`plugins_python_files`), which `run_py` puts on every runner's PYTHONPATH.
"""
function module_code_files(fun_name::AbstractString, path::AbstractString)::Vector{Pair{String,String}}
    task = lock(_CUSTOM_TASK_LOCK) do
        get(_CUSTOM_TASKS, String(fun_name), nothing)
    end
    spec = task === nothing ? nothing : get(_CUSTOM_SPEC_PATHS, _custom_spec_key(fun_name, task), nothing)
    dir  = dirname(path)
    pys  = String[]
    if isdir(dir)
        _walk_code_tree(dir) do d, subs, fs
            filter!(s -> s != "__pycache__" && s != PLUGINS_SUBDIR, subs)
            # another module's runner, beside its `.jl` — at the top or in a subfolder
            others = Set(string(splitext(f)[1], "_run.py") for f in fs
                         if endswith(f, ".jl") && joinpath(d, f) != path)
            append!(pys, (joinpath(d, f) for f in fs if endswith(f, ".py") && !(f in others)))
        end
    end
    files = unique(String[f for f in vcat([path, spec], pys) if f !== nothing && isfile(f)])
    sort!([_module_code_name(f, dir) => f for f in files]; by = first)
end

"""
    plugins_python_files(plugins_root) -> Vector{Pair{String,String}}

Every file of every plugin's shared package under `plugins_root` (`plugin_python_dirs`, the folders
`run_py` puts on `PYTHONPATH`), as `"@plugins/<plugin>/python/<rel>" => path` sorted by name — the
prefix keeps them apart from a step folder's own names. Every file, not only `.py`: a package also
imports compiled extensions (`.so`/`.pyd`) and loads data it ships (a `.json`/`.yaml` table), and a
reinstall can change only those. Skipped: `__pycache__/`, `*.pyc`/`*.pyo` (Python's own byproducts) and
dot-folders (`.git`, which no import reads). A symlinked subfolder is followed (`_walk_code_tree`). All
plugins', not only the step's own: a top-level package name two plugins share resolves to whichever
comes first on the path, and a step may import another plugin's package by name. Hashing more only
costs a re-run. Empty when there are none.
"""
function plugins_python_files(plugins_root::AbstractString)::Vector{Pair{String,String}}
    out = Pair{String,String}[]
    for root in plugin_python_dirs(_plugin_roots_at(plugins_root))
        _walk_code_tree(root) do d, subs, fs
            filter!(s -> s != "__pycache__" && !startswith(s, "."), subs)
            for f in fs
                (endswith(f, ".pyc") || endswith(f, ".pyo")) && continue
                p = joinpath(d, f)
                push!(out, "@plugins/" * replace(relpath(p, plugins_root), '\\' => '/') => p)
            end
        end
    end
    sort!(out; by = first)
end

# `walkdir` for code a runner can import: calls `f(dir, subs, files)` top-down (`f` may `filter!` `subs`
# to prune), FOLLOWING symlinked folders — Python imports through them, `walkdir` lists them as files —
# with each real folder visited once, so a symlink cycle ends. A dangling link is neither, and skipped.
function _walk_code_tree(f, root::AbstractString)
    seen = Set{String}()
    function visit(d)
        real = try realpath(d) catch; return end
        real in seen && return
        push!(seen, real)
        names = try readdir(d) catch; return end
        subs  = String[n for n in names if isdir(joinpath(d, n))]
        fs    = String[n for n in names if isfile(joinpath(d, n))]
        f(d, subs, fs)
        foreach(s -> visit(joinpath(d, s)), subs)
    end
    visit(String(root))
    nothing
end

function _module_code_name(f::AbstractString, dir::AbstractString)::String
    rel = relpath(f, dir)
    startswith(rel, "..") ? basename(f) : replace(rel, '\\' => '/')
end

"""
    module_code_hash(files) -> String

SHA-256 over each `name => path`'s name and bytes (`files_content_hash`), in the order given
(`module_code_files`'): two runs carry the same hash only if the same files held the same code.
"""
module_code_hash(files::AbstractVector{<:Pair})::String = files_content_hash(files)

const MODULE_CODE_DIR = "moduleCode"

"""
    bank_module_code!(project_dir, sha, files) -> String

Copy `files` (`name => path`) into `<project_dir>/moduleCode/<sha>/<name>` once (content-addressed: a folder that exists already
holds this code) and return the project-relative folder. It lives in the project, so an export carries
it, and it outlives the module being edited or deleted from the modules folder.
"""
function bank_module_code!(project_dir::AbstractString, sha::AbstractString, files)::String
    rel = joinpath(MODULE_CODE_DIR, String(sha))
    dest = joinpath(project_dir, rel)
    isdir(dest) && return rel
    tmp = dest * ".tmp-" * string(rand(UInt32); base = 16)
    mkpath(tmp)
    for (name, f) in files
        out = joinpath(tmp, split(name, '/')...)
        mkpath(dirname(out))
        cp(f, out; force = true, follow_symlinks = true)   # the code, not a link to code that moves on
    end
    try
        mv(tmp, dest)
    catch
        rm(tmp; recursive = true, force = true)   # a concurrent run banked the same code first
        isdir(dest) || rethrow()
    end
    rel
end

# The plugin directory holding `path`: the ancestor named `plugin` that sits in a `plugins/` folder,
# else the nearest ancestor named `plugin` — so a category folder that shares the plugin's name
# (`plugins/seg/seg/step.jl`) is not taken for the plugin. Walks the path instead of re-deriving
# `plugins_dir`, which depends on the dev dir the modules were loaded with.
function _plugin_dir_of(path::AbstractString, plugin::AbstractString)::Union{String,Nothing}
    nearest = nothing
    cur = dirname(abspath(String(path)))
    while true
        parent = dirname(cur)
        if basename(cur) == plugin
            basename(parent) == PLUGINS_SUBDIR && return cur
            nearest === nothing && (nearest = cur)
        end
        parent == cur && return nearest
        cur = parent
    end
end

"""
    _unregister_task!(fun_name) -> Bool

Remove a custom task from the runtime registry (used by `load_custom_modules!` when a module file is
deleted). Drops both the fun_name → instance and the type → spec entries. Returns `true` if it was
registered. The struct/methods the module defined remain in the module (Julia can't undefine them),
but with no registry entry the task is no longer dispatchable or visible.
"""
function _unregister_task!(fun_name::AbstractString)::Bool
    key = lock(_CUSTOM_TASK_LOCK) do
        t = get(_CUSTOM_TASKS, String(fun_name), nothing)
        isnothing(t) && return nothing
        delete!(_CUSTOM_TASKS, String(fun_name))
        delete!(_CUSTOM_SPEC_PATHS, _custom_spec_key(fun_name, t))
        # Drop the ownership record too, or the name stays "taken" by a file that is gone and the
        # module that was losing the clash could never take it over on a later reload.
        delete!(_CUSTOM_TASK_SOURCE, String(fun_name))
        t isa CompositeTask && unregister_cohort_composite!(fun_name)
        _custom_spec_key(fun_name, t)
    end
    isnothing(key) && return false
    _forget_custom_spec!(key)
    true
end

"""
    _unregister_builtin_task!(fun_name) -> Bool

The built-in counterpart of `_unregister_task!`: drop a built-in's name → instance entry and its spec
(by type, or by name for a composite) and its cohort-composite entry, so `register_builtin_task!` can
run for it again. Returns `true` if it was registered.
"""
function _unregister_builtin_task!(fun_name::AbstractString)::Bool
    fn = String(fun_name)
    t = pop!(_BUILTIN_TASKS, fn, nothing)
    isnothing(t) && return false
    if t isa CompositeTask
        delete!(_COMPOSITE_SPEC_PATHS, fn)
        unregister_cohort_composite!(fn)
    else
        delete!(_BUILTIN_SPEC_PATHS, typeof(t))
    end
    true
end

"""
    _unregister_builtin_tasks_in!(text) -> Vector{String}

Unregister every built-in that the source `text` would register, by name and by type (a `fun_name` the
text spells differently still holds the type), so the text can be `include_string`ed into the loaded
package again. For tools that swap a task file in place: the test-value on-base run
(`scripts/julia_on_base.jl`) and mutation (`scripts/julia_mutate.jl`). Returns the names dropped.
"""
function _unregister_builtin_tasks_in!(text::AbstractString)::Vector{String}
    dropped = String[]
    for m in eachmatch(r"register_builtin_task!\(\s*\"([^\"]+)\"\s*,\s*([A-Za-z_]\w*)\(", text)
        T = isdefined(@__MODULE__, Symbol(m[2])) ? getfield(@__MODULE__, Symbol(m[2])) : nothing
        same_type = T isa Type ? [k for (k, v) in _BUILTIN_TASKS if v isa T && !(v isa CompositeTask)] : String[]
        for fn in unique([String(m[1]); same_type])
            _unregister_builtin_task!(fn) && push!(dropped, fn)
        end
    end
    dropped
end

# A task instance -> the `fun_name` it was registered under (falls back to the type name for a task
# with no spec). Used by the scheduler, validation and the HPC dispatch to key logs / records.
function _fun_name_from_task(task::CciaTask)::String
    spec = _task_spec(task)
    isnothing(spec) && return string(typeof(task))
    string(get(spec, "fun_name", string(typeof(task))))
end
