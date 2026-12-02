# Generates docs/architecture/julia/*.md from the loaded `Cecelia` package — no hand-drawn boxes.
#
#   pixi run arch-diagrams          (runs this + the Python and Vue extractors)
#
# Two views:
#   interfaces.md — every abstract type in Cecelia, the functions that form its contract (a method on
#                   the abstract type and/or on a concrete subtype) and which subtypes override them;
#                   plus the Project/Set/Image data model from the structs' own fields.
#   areas.md      — which area of the code calls into which. The backend is one module, so the edges
#                   come from name references: a call `foo(` in a file of area A to a function whose
#                   methods are defined in area B is an A → B edge. Comments and the text of strings
#                   don't count; a `$(…)` interpolation does (`strip_comments`). Areas: julia_areas.toml.
#
# Introspection (subtypes, methods, fieldnames) is exact for what it sees. The name-reference graph
# is static and approximate: a closure or local assignment inside a block shadows a package function
# of the same name for that block (`local_names`), but a shadowing argument or loop variable would still
# count, and a call through a variable (`f = foo; f(x)`) would not. Good enough for a map, not for
# proofs.
#
# `upward_gaps()` is also the package test's `julia-upward` ratchet (app/test/suite/ratchets.jl), which
# `include`s this file into a scratch module: the files are written only when it runs as the script.

using InteractiveUtils
using TOML
using JSON3
using Cecelia

const C = Cecelia
const REPO = normpath(joinpath(@__DIR__, "..", ".."))
# CECELIA_ARCH_OUT redirects every extractor's output (see gaps.py).
const ARCH = something(get(ENV, "CECELIA_ARCH_OUT", nothing), joinpath(REPO, "docs", "architecture"))
const OUT = joinpath(ARCH, "julia")

# repo-relative, always with `/` — the area map in julia_areas.toml is written that way, and on Windows
# `relpath` gives `\\` (every file then fell outside every area and the upward count read 0)
rel(p) = replace(relpath(normpath(string(p)), REPO), Base.Filesystem.path_separator => "/")

# ── areas ─────────────────────────────────────────────────────────────────────

const AREA_SPEC = TOML.parsefile(joinpath(@__DIR__, "julia_areas.toml"))["areas"]
# TOML tables are unordered; first-match-wins needs the file order, so re-read keys in order.
const AREA_ORDER = let ks = String[]
    for ln in eachline(joinpath(@__DIR__, "julia_areas.toml"))
        m = match(r"^\"([^\"]+)\"\s*=", ln)
        m === nothing || push!(ks, m[1])
    end
    ks
end

# Declared layer order (julia_areas.toml [layers]): area => tier, bottom = 1.
const TIER = Dict(a => i for (i, t) in enumerate(TOML.parsefile(joinpath(@__DIR__, "julia_areas.toml"))["layers"]["tiers"]) for a in t)

function area_of(path::AbstractString)
    for a in AREA_ORDER, pat in AREA_SPEC[a]
        (endswith(pat, "/") || !endswith(pat, ".jl")) ? (startswith(path, pat) && return a) :
                                                        (path == pat && return a)
    end
    return nothing
end

source_files() = sort!(vcat(
    [rel(joinpath(r, f)) for d in ("app/src", "api/src") for (r, _, fs) in walkdir(joinpath(REPO, d))
     for f in fs if endswith(f, ".jl")]))

# ── what Cecelia defines, and where ───────────────────────────────────────────

owned(x) = try parentmodule(x) === C catch; false end

const FUNCS = Dict{Symbol,Function}()
const TYPES = Dict{Symbol,DataType}()
for n in names(C; all = true)
    isdefined(C, n) || continue
    x = getfield(C, n)
    startswith(string(n), "#") && continue
    if x isa Function && !(x isa Type) && owned(x)
        FUNCS[n] = x
    elseif x isa DataType && owned(x)
        TYPES[n] = x
    end
end

"Majority area of a function's methods (only methods defined in this repo)."
function def_area(f)
    counts = Dict{String,Int}()
    for m in methods(f)
        p = rel(m.file)
        a = area_of(p)
        a === nothing && continue
        counts[a] = get(counts, a, 0) + 1
    end
    isempty(counts) ? nothing : first(sort(collect(counts); by = kv -> (-kv[2], kv[1])))[1]
end

type_file(T) = (ms = methods(T); isempty(ms) ? nothing : rel(first(ms).file))

# ── area graph from name references ───────────────────────────────────────────

"""
    strip_comments(src) -> String

The code of `src` with only what can name a function or type left: comments (`#`, nestable `#= =#`)
and triple-quoted strings (docstrings) removed, and ordinary `"…"` strings reduced to `""` followed by
their `\$(…)` / `\$name` interpolations — those are code, so a call inside one still counts, but a
name in the string's text does not (`"Denoise before segmenting"` is not a reference to `Denoise`).
Prefixed literals (`r"…"`, `raw"…"`) don't interpolate and are dropped whole; char literals are
skipped so `'"'` cannot open a string. Newlines are kept.
"""
function strip_comments(src::String)
    s = collect(src)
    out = IOBuffer()
    scan_code!(out, s, 1, false)
    String(take!(out))
end

isident(c::Char) = isletter(c) || isdigit(c) || c == '_'

# Copy code from s[i] on into `out`; inside an interpolation (`interp`) stop after the `)` that closes
# it. Returns the index after the last character consumed.
function scan_code!(out, s, i, interp)
    depth = 0
    n = length(s)
    while i <= n
        c = s[i]
        if c == '#'
            if i < n && s[i+1] == '='                     # block comment, nests
                d = 1; i += 2
                while i <= n && d > 0
                    if s[i] == '#' && i < n && s[i+1] == '='
                        d += 1; i += 2
                    elseif s[i] == '=' && i < n && s[i+1] == '#'
                        d -= 1; i += 2
                    else
                        s[i] == '\n' && write(out, '\n'); i += 1
                    end
                end
            else                                           # line comment
                while i <= n && s[i] != '\n'; i += 1; end
            end
        elseif c == '"'
            prefixed = i > 1 && isident(s[i-1])
            if i + 2 <= n && s[i+1] == '"' && s[i+2] == '"'   # triple-quoted: dropped whole
                i += 3
                while i <= n && !(s[i] == '"' && i + 2 <= n && s[i+1] == '"' && s[i+2] == '"')
                    s[i] == '\\' && (i += 1)
                    i <= n && s[i] == '\n' && write(out, '\n')
                    i += 1
                end
                i += 3
                write(out, "\"\"")
            else
                i = scan_string!(out, s, i + 1, !prefixed)
            end
        elseif c == '\'' && !(i > 1 && (isident(s[i-1]) || s[i-1] in (')', ']', '}', '\'', '.')))
            # char literal (an apostrophe after a value is the adjoint operator)
            j = i + 1
            j <= n && s[j] == '\\' && (j += 1)
            j += 1
            while j <= n && s[j] != '\'' && s[j] != '\n'; j += 1; end
            i = j + 1
        else
            if interp
                c == '(' && (depth += 1)
                if c == ')'
                    depth == 0 && return i + 1
                    depth -= 1
                end
            end
            write(out, c); i += 1
        end
    end
    i
end

# A `"…"` string from s[i] (just past the opening quote): writes `""` plus, when it interpolates, each
# `$(…)` as `(…)` and each `$name` as `name`. Returns the index after the closing quote.
function scan_string!(out, s, i, interpolates)
    n = length(s)
    write(out, "\"\"")
    while i <= n
        c = s[i]
        if c == '\\'
            i += 2
        elseif c == '"'
            return i + 1
        elseif interpolates && c == '$' && i < n && s[i+1] == '('
            write(out, " (")
            i = scan_code!(out, s, i + 2, true)
            write(out, ") ")
        elseif interpolates && c == '$' && i < n && (isletter(s[i+1]) || s[i+1] == '_')
            j = i + 1
            while j <= n && (isletter(s[j]) || isdigit(s[j]) || s[j] == '_'); j += 1; end
            write(out, ' ', String(s[i+1:j-1]), ' ')
            i = j
        else
            c == '\n' && write(out, '\n')
            i += 1
        end
    end
    i
end

# An indented closure (`f(x) = …`), `function f(` or assignment (`f = …`, `local f`): a local binding.
const _LOCAL_BINDING = r"(?m)^[ \t]+(?:(?:function|local)[ \t]+([A-Za-z_][A-Za-z0-9_]*!?)|([A-Za-z_][A-Za-z0-9_]*!?)(?:\([^\n]*\)[ \t]*(?:::[^=\n]+)?)?[ \t]*=(?![=>]))"

"""
    local_names(code) -> Vector{Tuple{UnitRange{Int},Set{String}}}

Each top-level block of `code` (already through `strip_comments`) with the names bound locally inside it:
an indented closure (`_finite(v) = …`), `function f(`, `local f` or assignment (`f = …`). A block runs from
a line that starts at column 0 to the next such line. A call to one of those names inside the block is to
the local, not to a package function of the same name: `behaviour/hmm.jl`'s `_finite` closure is not
`plotting`'s `_finite`. A line that starts inside an unclosed `(`/`[`/`{` is a continuation of a call or
literal, so its `name = …` is a keyword argument or field, not a binding (counting brackets is safe here:
`strip_comments` has already emptied strings and dropped char literals).
"""
function local_names(code::AbstractString)
    starts = [1; [i + 1 for i in findall(==('\n'), code) if i < ncodeunits(code) && !isspace(code[i + 1])]]
    stops = [starts[2:end] .- 1; ncodeunits(code)]
    blocks = Tuple{UnitRange{Int},Set{String}}[]
    for (a, b) in zip(starts, stops)
        block = SubString(code, a, b)
        open_at = _open_brackets_at_line_starts(block)
        names = Set{String}(something(m[1], m[2]) for m in eachmatch(_LOCAL_BINDING, block)
                            if get(open_at, m.offset, 0) == 0)
        isempty(names) || push!(blocks, (a:b, names))
    end
    blocks
end

# Offset of each line start in `s` => how many brackets are still open there.
function _open_brackets_at_line_starts(s::AbstractString)
    out = Dict{Int,Int}(1 => 0)
    depth = 0
    for (i, c) in pairs(s)
        if c in ('(', '[', '{')
            depth += 1
        elseif c in (')', ']', '}')
            depth = max(depth - 1, 0)
        elseif c == '\n'
            out[nextind(s, i)] = depth
        end
    end
    out
end

_is_local(blocks, name, at) = any(((r, ns),) -> at in r && name in ns, blocks)

function area_graph()
    fn_area = Dict{String,String}()
    fn_areas = Dict{String,Set}()   # every area that defines a method of the function
    for (n, f) in FUNCS
        length(string(n)) >= 4 || continue
        a = def_area(f); a === nothing || (fn_area[string(n)] = a)
        fn_areas[string(n)] = Set(filter(!isnothing, [area_of(rel(m.file)) for m in methods(f)]))
    end
    ty_area = Dict{String,String}()
    for (n, T) in TYPES
        p = type_file(T); p === nothing && continue
        a = area_of(p); a === nothing || (ty_area[string(n)] = a)
    end
    edges = Dict{Tuple{String,String},Set{String}}()
    loc = Dict{String,Int}()
    nfiles = Dict{String,Int}()
    unmapped = String[]
    for p in source_files()
        a = area_of(p)
        if a === nothing
            push!(unmapped, p); continue
        end
        src = read(joinpath(REPO, p), String)
        loc[a] = get(loc, a, 0) + count(==('\n'), src)
        nfiles[a] = get(nfiles, a, 0) + 1
        code = strip_comments(src)
        locals = local_names(code)
        for m in eachmatch(r"(?<![\w.:])(?:Cecelia\.)?([A-Za-z_][A-Za-z0-9_]*!?)(\.?\()?", code)
            name, called = m[1], m[2] !== nothing
            # a call to a closure / local of the same name is not a call into the package function
            called && !startswith(m.match, "Cecelia.") && _is_local(locals, name, m.offset) && continue
            b = called ? get(fn_area, name, get(ty_area, name, nothing)) : get(ty_area, name, nothing)
            (b === nothing || b == a) && continue
            # Calling a function your own area adds a method to is dispatch into your own extension
            # point (the framework calling `_run_task`), not a dependency on the majority owner.
            called && a in get(fn_areas, name, ()) && continue
            push!(get!(edges, (a, b), Set{String}()), name)
        end
    end
    return edges, loc, nfiles, unmapped
end

# ── interfaces ────────────────────────────────────────────────────────────────

sig_params(m) = (s = Base.unwrap_unionall(m.sig); s isa DataType ? collect(s.parameters[2:end]) : Any[])

function leaf_subtypes(A)
    out = DataType[]
    for S in subtypes(A)
        S isa DataType || continue
        isabstracttype(S) ? append!(out, leaf_subtypes(S)) : push!(out, S)
    end
    out
end

"For abstract type A: fn => (has_default, overriders::Set{DataType}, file of the default)"
function contract(A, leaves)
    leafset = Set(leaves)
    out = Dict{String,Tuple{Bool,Set{DataType},Union{String,Nothing}}}()
    for (n, f) in FUNCS
        f isa Type && continue
        dflt, deffile, ov = false, nothing, Set{DataType}()
        for m in methods(f)
            for P in sig_params(m)
                P = P isa Type ? P : continue
                if P === A
                    dflt = true; deffile = rel(m.file)
                elseif P isa DataType && P in leafset
                    push!(ov, P)
                end
            end
        end
        (dflt || !isempty(ov)) || continue
        out[string(n)] = (dflt, ov, deffile)
    end
    out
end

function abstract_file(A)
    pat = Regex("^\\s*abstract type \\Q$(nameof(A))\\E\\b")
    for p in source_files(), (i, l) in enumerate(eachline(joinpath(REPO, p)))
        occursin(pat, l) && return "$p:$i"
    end
    "?"
end

short(T) = replace(string(T), "Cecelia." => "")
mm(s) = replace(replace(replace(s, "{" => "~"), "}" => "~"), r"~([^~]*)~([^~]*)~" => s"~\1\2~")

function group_of(T)
    p = type_file(T)
    p === nothing && return "?"
    parts = split(p, '/')
    i = findfirst(==("tasks"), parts)
    (i !== nothing && i < length(parts) - 1) ? "tasks/" * parts[i+1] : dirname(p)
end

function interfaces_md(io)
    println(io, "# Julia — abstract types and their contracts\n")
    println(io, GENERATED)
    println(io, """
A Julia "interface" is an abstract type plus the functions its subtypes are expected to implement
(multiple dispatch — there are no classes). For each abstract type in `Cecelia`:

- **contract** — functions with a method specialised on a concrete subtype. **Required**: no
  default, every subtype implements it. *Optional*: a default on the abstract type that some subtypes
  override (a default can itself raise, as `_run_task`'s does). A function with no default that only
  some subtypes have is listed apart as *subtype-specific* — it belongs to those subtypes, not the type.
- **operations** — functions that take the abstract type but that no subtype overrides: the shared
  API every subtype gets for free.

Each type opens with the checklist for adding a subtype. Up to 10 subtypes: a class diagram, each
subtype with the functions it overrides. More: a table of subtypes by directory (a diagram of 60
names shows nothing). How to add a task end to end: [`docs/MODULES.md`](../../MODULES.md).
""")
    absts = sort([T for T in values(TYPES) if isabstracttype(T)]; by = T -> (-length(leaf_subtypes(T)), short(T)))
    for A in absts
        leaves = leaf_subtypes(A)
        con = contract(A, leaves)
        isempty(leaves) && isempty(con) && continue
        overridden = sort([k for (k, v) in con if !isempty(v[2])])
        shared = sort([k for (k, v) in con if isempty(v[2])])
        a = short(A)
        println(io, "## `$a`\n")
        n_req = count(f -> !con[f][1] && length(con[f][2]) == length(leaves), overridden)
        n_spec = count(f -> !con[f][1] && length(con[f][2]) < length(leaves), overridden)
        println(io, "Defined in `$(abstract_file(A))` · $(length(leaves)) subtypes · $n_req required, ",
                "$(length(overridden) - n_req - n_spec) with a default", n_spec > 0 ? ", $n_spec subtype-specific" : "", "\n")
        # 1 required · 2 expected (a default exists, but ≥ 90% of subtypes override it — in practice part of
        # the contract) · 3 optional · 4 subtype-specific
        kind_of(f) = (d = con[f][1]; n = length(con[f][2]);
                      d ? (n >= 0.9 * length(leaves) && length(leaves) > 2 ? 2 : 3) : n == length(leaves) ? 1 : 4)
        checklist = sort([f for f in overridden if kind_of(f) != 4]; by = f -> (kind_of(f), f))
        specific = [f for f in overridden if kind_of(f) == 4]
        if !isempty(checklist)
            println(io, "**To add a subtype** — implement the required and expected functions; override an optional one only to change its default.\n")
            println(io, "| Function | Kind | Implemented by |\n|---|---|---|")
            for f in checklist
                names_ = sort(short.(collect(con[f][2])))
                shown = length(names_) > 8 ? join(names_[1:8], ", ") * ", … ($(length(names_)) of $(length(leaves)))" :
                                             join(names_, ", ") * (length(leaves) > 8 ? " ($(length(names_)) of $(length(leaves)))" : "")
                println(io, "| `$f` | ", ("**required**", "**expected** — has a default, but nearly every subtype overrides it", "optional", "")[kind_of(f)], " | $shown |")
            end
            println(io)
        end
        if !isempty(specific)
            println(io, "Subtype-specific (no default; only these subtypes have one, so not part of the contract): ",
                    join(("`$f` ($(join(sort(short.(collect(con[f][2]))), ", ")))" for f in specific), "; "), "\n")
        end
        if length(leaves) <= 10
            println(io, "```mermaid\nclassDiagram")
            println(io, "  class $a {\n    <<abstract>>")
            for f in overridden; println(io, "    +$f()"); end
            println(io, "  }")
            for S in sort(leaves; by = short)
                s = short(S)
                fs = sort([f for f in overridden if S in con[f][2]])
                println(io, "  class $s {"); for f in fs; println(io, "    +$f()"); end; println(io, "  }")
                println(io, "  $a <|-- $s")
            end
            println(io, "```\n")
        else
            groups = Dict{String,Vector{DataType}}()
            for S in leaves; push!(get!(groups, group_of(S), DataType[]), S); end
            println(io, "Subtypes by where they are defined:\n")
            println(io, "| Directory | Subtypes |\n|---|---|")
            for (g, ss) in sort(collect(groups); by = first)
                println(io, "| `$g` | ", join(sort(short.(ss)), ", "), " |")
            end
            println(io)
        end
        isempty(shared) || println(io, "<details><summary>$(length(shared)) shared operations — take any `$a`, no subtype overrides them</summary>\n\n",
                                    join(("`$f`" for f in shared), ", "), "\n\n</details>\n")
    end
end

function datamodel_md(io)
    println(io, "# Julia — the data model\n")
    println(io, GENERATED)
    println(io, """
The three persisted objects, from their struct definitions. Fields starting with `_` (and `root`)
are runtime-only, not written to `ccid.json` / `project.json`. On-disk shape and the versioned-field
convention: [`docs/OBJECTMODEL.md`](../../OBJECTMODEL.md).
""")
    roots = [C.CciaProject, C.CciaSet, C.CciaImage]
    println(io, "```mermaid\nclassDiagram")
    for T in roots
        println(io, "  class $(short(T)) {")
        for (f, FT) in zip(fieldnames(T), fieldtypes(T))
            t = short(FT)
            t = length(t) > 40 ? first(split(t, "{")) * "{…}" : t
            println(io, "    $(mm(t)) $f")
        end
        println(io, "  }")
    end
    for T in roots, (f, FT) in zip(fieldnames(T), fieldtypes(T)), R in roots
        R === T && continue
        (FT === R || FT === Vector{R}) && println(io, "  $(short(T)) \"1\" --> \"$(FT === R ? "1" : "*")\" $(short(R)) : $f")
    end
    println(io, "```\n")
    println(io, "Functions taking each object as their first argument, by area — where the code that works on it lives:\n")
    println(io, "| Area | " * join(("`$(short(T))`" for T in roots), " | ") * " |")
    println(io, "|---|" * repeat("---|", length(roots)))
    counts = Dict{Tuple{String,DataType},Int}()
    for (n, f) in FUNCS, m in methods(f)
        ps = sig_params(m); isempty(ps) && continue
        P = ps[1]
        P in roots || continue
        a = something(area_of(rel(m.file)), "?")
        counts[(a, P)] = get(counts, (a, P), 0) + 1
    end
    for a in sort(unique(first.(collect(keys(counts)))); by = a -> (-sum(get(counts, (a, T), 0) for T in roots), a))
        println(io, "| $a | " * join((string(get(counts, (a, T), "")) for T in roots), " | ") * " |")
    end
    println(io)
end

function areas_md(io)
    edges, loc, nfiles, unmapped = area_graph()
    println(io, "# Julia — areas and who calls whom\n")
    println(io, GENERATED)
    println(io, """
The backend is **one module** (`Cecelia`, every file `include`d), so there is no module graph. These
areas are a curated grouping of files (`scripts/architecture/julia_areas.toml`); the arrows are from
the code: `A → B (n)` means files in A call `n` distinct functions (or name `n` types) defined in B.
Static name matching — approximate, see the script header.

**Read it as a size map.** Big areas call more, so the thickest arrows mostly show where the code
is, not where it is wrong. What to act on is the calls up the declared layer order (below, and
listed by name in [`gaps.md`](../gaps.md#julia-upward)). Diagram rule: the strongest $(MAX_EDGES) arrows per diagram
(ties at the cut-off included); every count is in the full matrix at the bottom.
""")
    pkg = [a for a in AREA_ORDER if !startswith(a, "api:") && haskey(loc, a)]
    api = [a for a in AREA_ORDER if startswith(a, "api:") && haskey(loc, a)]
    id(a) = replace(a, r"[^A-Za-z0-9]" => "_")
    label(a) = "$a<br/><small>$(nfiles[a]) files · $(round(loc[a]/1000; digits=1))k lines</small>"
    for (title, srcs, dsts, note) in (
            ("Inside the package (`app/src`)", pkg, pkg, ""),
            ("API server → package (`api/src` → `app/src`)", api, pkg,
             "The API server's own files are grouped on the left; arrows into the package only."))
        println(io, "## $title\n")
        isempty(note) || println(io, note, "\n")
        println(io, "```mermaid\nflowchart LR")
        used = Set{String}()
        lines = String[]
        cand = sort([kv for kv in edges if kv[1][1] in srcs && kv[1][2] in dsts]; by = kv -> (-length(kv[2]), kv[1]))
        cut = isempty(cand) ? 0 : length(cand[min(MAX_EDGES, length(cand))][2])
        for ((a, b), ns) in cand
            length(ns) >= cut || continue
            push!(lines, "  $(id(a)) -->|$(length(ns))| $(id(b))"); push!(used, a, b)
        end
        if srcs === api
            println(io, "  subgraph API[\"api/src\"]"); for a in api; a in used && println(io, "    $(id(a))[\"$(label(a))\"]"); end; println(io, "  end")
            println(io, "  subgraph PKG[\"app/src — Cecelia.jl\"]"); for a in pkg; a in used && println(io, "    $(id(a))[\"$(label(a))\"]"); end; println(io, "  end")
        else
            for a in pkg; a in used && println(io, "  $(id(a))[\"$(label(a))\"]"); end
        end
        foreach(l -> println(io, l), lines)
        println(io, "```\n")
    end
    println(io, "## Two-way dependencies between package areas\n")
    println(io, "Both directions present (any n). In one module these are legal, but each pair is two areas that cannot be understood apart.\n")
    println(io, "| Areas | → | ← |\n|---|---|---|")
    for (i, a) in enumerate(pkg), b in pkg[i+1:end]
        x, y = get(edges, (a, b), Set{String}()), get(edges, (b, a), Set{String}())
        (isempty(x) || isempty(y)) && continue
        ex(s) = "$(length(s)): " * join(("`$n`" for n in first(sort(collect(s)), 4)), ", ") * (length(s) > 4 ? ", …" : "")
        println(io, "| $a ↔ $b | $(ex(x)) | $(ex(y)) |")
    end
    println(io)
    # ── upward calls against the declared layer order ──
    tiers = TOML.parsefile(joinpath(@__DIR__, "julia_areas.toml"))["layers"]["tiers"]
    println(io, "## Layers — calls up the declared order\n")
    println(io, "The declared order, bottom first (`[layers]` in `julia_areas.toml`). An area may call its own tier and the ones below; a call up the order is a gap, listed by name in [`gaps.md`](../gaps.md#julia-upward).\n")
    println(io, "| Tier | Areas |\n|---|---|")
    for (i, t) in enumerate(tiers); println(io, "| $i | ", join(t, ", "), " |"); end
    println(io)
    append!(GAPS, upward_gaps(edges))
    println(io, "<details><summary>Full matrix (rows call columns)</summary>\n")
    println(io, "| | " * join(pkg, " | ") * " |")
    println(io, "|---|" * repeat("---|", length(pkg)))
    for a in vcat(pkg, api)
        println(io, "| **$a** | " * join((a == b ? "·" : (n = length(get(edges, (a, b), Set{String}())); n == 0 ? "" : string(n)) for b in pkg), " | ") * " |")
    end
    println(io)
    println(io, "</details>\n")
    if !isempty(unmapped)
        println(io, "## Unmapped files\n\nAdd these to `julia_areas.toml`:\n")
        foreach(p -> println(io, "- `$p`"), unmapped); println(io)
    end
    return unmapped
end

"""
The `julia-upward` gaps: calls from an area to a function (or type) defined in an area of a higher
tier, one item per name, with the concrete subtypes of one abstract type folded into one item.
Also the package ratchet's entry point (`app/test/suite/ratchets.jl`), so it writes nothing.
"""
function upward_gaps(edges = first(area_graph()))
    gaps = NamedTuple[]
    owner = Dict{String,Set{String}}()           # name => areas it is called from, below its owner
    owned_by = Dict{String,String}()
    for ((a, b), ns) in edges
        (haskey(TIER, a) && haskey(TIER, b) && TIER[a] < TIER[b]) || continue
        for n in ns
            push!(get!(owner, n, Set{String}()), a); owned_by[n] = b
        end
    end
    # Naming the concrete subtypes of one abstract type from the same places (a registry listing every
    # task) is one dependency, not one per subtype: fold them into a single item.
    parent_of(n) = (T = get(TYPES, Symbol(n), nothing); T === nothing || isabstracttype(T) ? nothing : supertype(T))
    folded = Dict{Tuple{Any,String,Vector{String}},Vector{String}}()
    for (n, froms) in collect(owner)
        P = parent_of(n)
        (P === nothing || P === Any || parentmodule(P) !== C) && continue
        push!(get!(folded, (P, owned_by[n], sort(collect(froms))), String[]), n)
    end
    for ((P, b, froms), ns) in folded
        length(ns) < 3 && continue
        foreach(n -> delete!(owner, n), ns)
        push!(gaps, (kind = "julia-upward", subject = "$(length(ns)) `$(short(P))` subtypes", rank = -length(froms) - length(ns),
                     detail = "defined in $b (tier $(TIER[b])), named from " * join(("$f (tier $(TIER[f]))" for f in froms), ", ") *
                              " — a list of every subtype; deriving it (`subtypes`, self-registration) closes it",
                     where = String[]))
    end
    for (n, froms) in owner
        b = owned_by[n]
        push!(gaps, (kind = "julia-upward", subject = "`$n`", rank = -length(froms),
                     detail = "defined in $b (tier $(TIER[b])), called from " *
                              join(("$f (tier $(TIER[f]))" for f in sort(collect(froms))), ", "),
                     where = String[]))
    end
    return gaps
end

const MAX_EDGES = 25
const GAPS = NamedTuple[]

"Write the Julia gaps in the shape `gaps.py` reads (`docs/architecture/gaps/julia.json`)."
function write_gaps(path)
    order = Dict("julia-upward" => 1)
    open(io -> JSON3.pretty(io, sort(GAPS; by = g -> (order[g.kind], g.rank, g.subject))), path, "w")
end
const GENERATED = "> **Generated** by `scripts/architecture/julia_extract.jl` — do not edit; run `pixi run arch-diagrams`.\n"

# Included by the package ratchet for `upward_gaps` alone: write only when run as the script.
if abspath(PROGRAM_FILE) == @__FILE__
    mkpath(OUT)
    open(io -> interfaces_md(io), joinpath(OUT, "interfaces.md"), "w")
    open(io -> datamodel_md(io), joinpath(OUT, "datamodel.md"), "w")
    unmapped = open(io -> areas_md(io), joinpath(OUT, "areas.md"), "w")
    mkpath(joinpath(ARCH, "gaps"))
    write_gaps(joinpath(ARCH, "gaps", "julia.json"))
    isempty(unmapped) || (println(stderr, "unmapped Julia files (add to julia_areas.toml):"); foreach(p -> println(stderr, "  ", p), unmapped))
    println("wrote ", OUT)
end
