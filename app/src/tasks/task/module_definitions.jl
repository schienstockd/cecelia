# ── module_definitions.jl — two module files that define one name differently ────────────────────
#
# Every drop-in module and plugin is `include`d into the one `Cecelia` module, so their top-level
# names share one namespace: a fork that keeps `_mean(x)` or `const CUTOFF` replaces the original's,
# and the original's task then computes with the fork's version under its own name. (A shared task
# STRUCT is the other half: `_task_type_conflict`, registry.jl.)
#
# One rule: two files that define one name with DIFFERENT text conflict when the name was bound to
# different values, or when a call could reach either file's methods (their signatures intersect).
# Neither file's tasks run then: which code a call gets depends on load order and on whose signature is
# narrower. An identical helper, or methods of one function on their own types (`_run_task`), are fine.
# Between user modules only.

# file => what it defined when it was `include`d: `order`, `plugin`, `uses` (every name it mentions) and
# `defs`, name => (; src, value, sigs). Kept until restart, also for a deleted file: its code stays loaded.
const _LOADED_DEFINITIONS = Dict{String, NamedTuple}()

# The function name in a definition's signature: `f`, `Cecelia.f`, through `where` and `::T`.
_def_name(x::Symbol) = x
_def_name(x::QuoteNode) = _def_name(x.value)
_def_name(::Any) = nothing
_def_name(x::Expr) = x.head in (:call, :where, :curly, :<:, :(::)) ? _def_name(x.args[1]) :
                     x.head === :. ? _def_name(x.args[end]) : nothing

# The file's parsed code, `nothing` when it can't be read.
_module_expr(path::AbstractString) = try Meta.parseall(read(path, String)) catch; nothing end

# Every name an expression mentions.
_names_in!(out, x::Symbol) = push!(out, x)
_names_in!(out, x::QuoteNode) = _names_in!(out, x.value)
_names_in!(out, x::Expr) = (foreach(a -> _names_in!(out, a), x.args); out)
_names_in!(out, ::Any) = out

"""
    _module_definitions(path) -> Dict{Symbol,String}

The top-level names a module file defines (functions, constants, structs, macros) → the source of
their definitions, comments and line numbers dropped. One that uses `@__DIR__` or `@__FILE__` also
carries what that means in this file: the same text in another folder reads other files. Empty for a file
that can't be read or parsed.
"""
function _module_definitions(path::AbstractString)::Dict{Symbol,String}
    out = Dict{Symbol,String}()
    place = (Symbol("@__DIR__") => dirname(path), Symbol("@__FILE__") => path)
    function add!(name, ex)
        name isa Symbol || return
        used = _names_in!(Set{Symbol}(), ex)
        out[name] = string(get(out, name, ""), Base.remove_linenums!(deepcopy(ex)), "\n",
                           ("# $m = $at\n" for (m, at) in place if m in used)...)
    end
    # `A, B = 1, 2` defines both
    assigned!(lhs, ex) = foreach(x -> add!(_def_name(x), ex), lhs isa Expr && lhs.head === :tuple ? lhs.args : [lhs])
    function walk(ex)
        ex isa Expr || return
        if ex.head in (:toplevel, :block)
            foreach(walk, ex.args)
        elseif ex.head === :macrocall                       # a docstring, `@inline`, `Base.@kwdef`
            walk(ex.args[end])
        elseif ex.head in (:const, :global)
            a = ex.args[1]
            a isa Expr && a.head === :(=) ? assigned!(a.args[1], ex) : walk(a)
        elseif ex.head in (:function, :(=))
            assigned!(ex.args[1], ex)
        elseif ex.head === :macro
            n = _def_name(ex.args[1]); n === nothing || add!(Symbol("@", n), ex)
        elseif ex.head === :struct
            add!(_def_name(ex.args[2]), ex)
        elseif ex.head in (:abstract, :primitive)
            add!(_def_name(ex.args[1]), ex)
        end
    end
    walk(_module_expr(path))
    out
end

# What `name` is bound to in the module now, `nothing` when unbound.
_bound(name::Symbol) = Base.invokelatest() do
    isdefined(Cecelia, name) ? getglobal(Cecelia, name) : nothing
end

# The signatures of `f`'s methods defined in `file`; none for a value that isn't callable.
function _sigs_in(f, file::AbstractString)::Vector{Any}
    f isa Union{Function,Type} || return Any[]
    Base.invokelatest(() -> Any[m.sig for m in methods(f) if String(m.file) == file])
end

"""
    _note_module_definitions!(path, plugin)

Record what `path` defines, right after its `include`, while its own methods and values are the live
ones. Also after a failed `include`: what ran before the error is loaded.
"""
function _note_module_definitions!(path::AbstractString, plugin)
    p = String(path)
    defs = Dict{Symbol,NamedTuple}()
    for (name, src) in _module_definitions(p)
        value = _bound(name)
        defs[name] = (; src, value, sigs = _sigs_in(value, p))
    end
    order = 1 + maximum(r -> r.order, values(_LOADED_DEFINITIONS); init = 0)
    _LOADED_DEFINITIONS[p] = (; order, plugin, uses = _names_in!(Set{Symbol}(), _module_expr(p)), defs)
    nothing
end

# Whether two files' definitions of one name conflict (the rule at the top). `gone`: `theirs` was deleted
# and loaded before `mine` (a file moved, then edited), so what `mine` redefined exactly is `mine`'s.
function _definitions_conflict(mine, theirs, gone::Bool)::Bool
    mine.src == theirs.src && return false
    mine.value === theirs.value || return !gone
    any(t -> !(gone && t in mine.sigs) && any(m -> typeintersect(m, t) !== Union{}, mine.sigs), theirs.sigs)
end

# The loaded files a task from `src` (`_CUSTOM_TASK_SOURCE`) runs code from: its own, and a plugin's
# others. A hand-dropped module has no such folder: the hand-dropped files defining a name it mentions
# and doesn't define itself, and theirs in turn.
function _files_run_by(src)::Vector{String}
    present = filter(isfile, collect(keys(_LOADED_DEFINITIONS)))
    root = _plugin_root_of(src.path, src.plugin)
    root === nothing || return sort!(filter(f -> f == src.path || path_inside(root, f), present))
    out = filter(==(src.path), present)
    for file in out                                         # grows while it is walked
        r = _LOADED_DEFINITIONS[file]
        wanted = setdiff(r.uses, keys(r.defs))
        for f in present
            d = _LOADED_DEFINITIONS[f]
            d.plugin === nothing && !(f in out) && !isdisjoint(wanted, keys(d.defs)) && push!(out, f)
        end
    end
    sort!(out)
end

# The first conflicting definition among the files a task runs: `(file, name, the other file)`.
function _definition_conflict(src)::Union{Nothing,Tuple{String,Symbol,String}}
    for file in _files_run_by(src)
        r = _LOADED_DEFINITIONS[file]
        for other in sort!(collect(keys(_LOADED_DEFINITIONS)))
            other == file && continue
            o = _LOADED_DEFINITIONS[other]
            gone = o.order < r.order && !isfile(other)
            for name in sort!(collect(intersect(keys(r.defs), keys(o.defs))))
                _definitions_conflict(r.defs[name], o.defs[name], gone) && return (file, name, other)
            end
        end
    end
    nothing
end
