# Find leads, the engine: one comparison Claude asks for, computed per replicate, checked, and judged
# against the number of comparisons made. Plan: docs/todo/FIND_LEADS_PLAN.md (Decisions 2–9).
#
#   leads/measures.jl — which measures belong together (one table)
#   this file         — PURE: a contrast + a `LeadTable` (cells or tracks with their image, replicate and
#                       group) → `LeadComparison`; `lead_verdicts` turns a list of them into leads and maybes
#   leads/read.jl     — reads a set's table through `pop_df` and its design
#
# No model turn, no ledger and no route here: the API layer asks, stores and renders.

include("leads/measures.jl")

# Why a comparison can't be made. A request to correct and a difference true by definition say nothing about the
# data. LEAD_NO_MEASURE and LEAD_TOO_FEW do: a measure without values, too few replicates with the cells. The last two are
# limits of the comparison: the set has the measure at another level only, or it has no mean to compare.
@enum LeadRefusal LEAD_REQUEST LEAD_BY_DEFINITION LEAD_NO_MEASURE LEAD_TOO_FEW LEAD_WRONG_LEVEL LEAD_UNSUPPORTED

"""A comparison that can't be made: which kind of refusal, and the reason in words a model can act on."""
struct LeadRefused <: Exception
    code::LeadRefusal
    reason::String
end
LeadRefused(reason::AbstractString) = LeadRefused(LEAD_REQUEST, reason)
Base.showerror(io::IO, e::LeadRefused) = print(io, e.reason)
_lead_refuse(code::LeadRefusal, parts...) = throw(LeadRefused(code, string(parts...)))
_lead_refuse(parts...) = _lead_refuse(LEAD_REQUEST, parts...)

@enum LeadContrastKind LEAD_POPS LEAD_ATTR
@enum LeadCheckKind LEAD_DEFINITION LEAD_AGREE LEAD_ONE_OUT LEAD_MATCHED LEAD_OTHER_LEVELS
@enum LeadStatus LEAD_PASSED LEAD_FAILED LEAD_NOT_RUN
@enum LeadVerdictKind LEAD_FOUND LEAD_MAYBE LEAD_REJECTED
# lowercase wire names via `Base.string`, the `DesignMode` pattern
const _LEAD_KIND_STR    = Dict(LEAD_POPS => "pops", LEAD_ATTR => "attr")
const _LEAD_CHECK_STR   = Dict(LEAD_DEFINITION => "definition", LEAD_AGREE => "agree", LEAD_ONE_OUT => "oneOut",
                               LEAD_MATCHED => "matched", LEAD_OTHER_LEVELS => "otherLevels")
const _LEAD_STATUS_STR  = Dict(LEAD_PASSED => "passed", LEAD_FAILED => "failed", LEAD_NOT_RUN => "notRun")
const _LEAD_REFUSAL_STR = Dict(LEAD_REQUEST => "request", LEAD_BY_DEFINITION => "definition", LEAD_NO_MEASURE => "measure",
                               LEAD_TOO_FEW => "replicates", LEAD_WRONG_LEVEL => "level", LEAD_UNSUPPORTED => "unsupported")
const _LEAD_VERDICT_STR = Dict(LEAD_FOUND => "lead", LEAD_MAYBE => "maybe", LEAD_REJECTED => "failed")
Base.string(x::LeadContrastKind) = _LEAD_KIND_STR[x]
Base.string(x::LeadCheckKind)    = _LEAD_CHECK_STR[x]
Base.string(x::LeadStatus)       = _LEAD_STATUS_STR[x]
Base.string(x::LeadVerdictKind)  = _LEAD_VERDICT_STR[x]
Base.string(x::LeadRefusal)      = _LEAD_REFUSAL_STR[x]

"""Replicates a comparison needs: holding both groups when paired, per group when not (Decision 9)."""
const LEAD_MIN_REPLICATES = 3
"""Up to this many replicates all must agree; above it, all but one (Decision 5)."""
const LEAD_ALL_AGREE_UP_TO = 6
"""The share of the effect that has to be left without one replicate, and when matched (Decision 5)."""
const LEAD_KEEP = 0.5
"""Replicates a level of another attribute needs before it is looked at (Decision 5)."""
const LEAD_MIN_LEVEL_REPLICATES = 2

# ── The contrast ───────────────────────────────────────────────────────────────────────────────────

"""
    LeadContrast

What to compare: `measure` between two populations (`LEAD_POPS`), or on one population between two
`groups` of images (`LEAD_ATTR`), values of the design's group attribute(s) `attr`. The effect is always
the second minus the first. Populations are `"<segmentation>/<path>"`. Build it with `lead_contrast`.
"""
struct LeadContrast
    kind::LeadContrastKind
    measure::String
    granularity::Symbol          # :cell | :track
    pop_type::String
    pops::Vector{String}
    attr::Vector{String}
    groups::Vector{String}
end

_lead_strings(x)::Vector{String} =
    x === nothing ? String[] : x isa AbstractString ? [String(strip(x))] : String[strip(string(v)) for v in x]

function _lead_pop(ref::AbstractString, pop_type::AbstractString)::String
    vn, path = _split_pop_ref(ref, "")
    isempty(vn) && _lead_refuse("Population \"$(ref)\" doesn't name its segmentation: write \"<segmentation>/<path>\", like \"T/qc/CD4\"")
    pop_type == "labels" && return vn * "/labels"
    is_root(path) ? vn * "/" : vn * rstrip(path, '/')
end

"""
    lead_contrast(; measure, pops, groups = [], attr = [], granularity = :cell, pop_type = "live")

A validated `LeadContrast`. Two `pops` compare populations of the same images; one population with two
`groups` compares values of the design's group (`attr` may be left out: it is the design's). Throws
`LeadRefused` with a readable reason.
"""
function lead_contrast(; measure, pops, groups = String[], attr = String[], granularity = :cell, pop_type = "live")::LeadContrast
    m = strip(string(something(measure, "")))
    isempty(m) && _lead_refuse("Name the measure to compare, like \"live.track.speed\"")
    g = lowercase(strip(string(granularity)))
    gran = g in ("cell", "cells") ? :cell : g in ("track", "tracks") ? :track :
           _lead_refuse("Granularity is \"cell\" or \"track\", not \"$(granularity)\"")
    (gran == :cell && startswith(m, "live.track.")) &&
        _lead_refuse("\"$(m)\" is measured per track: ask for granularity \"track\"")
    pt = lowercase(strip(string(pop_type)))
    pt == "flow" && (pt = "live")       # the same cells; `live` also resolves the derived `_tracked` sets
    allowed = [string(i.type) for i in POP_TYPE_REGISTRY if i.grain != :branch && i.type != POP_FLOW]
    pt in allowed || _lead_refuse("Population type \"$(pop_type)\" can't be compared (one of $(join(allowed, ", ")))")
    (pt == "labels" && gran == :track) && _lead_refuse("\"labels\" are cells: for all tracks use type \"live\" and \"<segmentation>/_tracked\"")
    ps = String[_lead_pop(p, pt) for p in _lead_strings(pops)]
    gs = _lead_strings(groups)
    any(isempty, gs) && _lead_refuse("A group value is blank")
    if isempty(gs)
        length(ps) == 2 || _lead_refuse("Compare two populations, or one population and two groups (got $(length(ps)) population(s) and no group)")
        _lead_same_pop(gran, ps...) && _lead_refuse("\"$(ps[1])\" and \"$(ps[2])\" are the same $(gran)s")
        isempty(_lead_strings(attr)) || _lead_refuse("\"attr\" goes with two groups, not with two populations")
        return LeadContrast(LEAD_POPS, m, gran, pt, ps, String[], String[])
    end
    length(ps) == 1 || _lead_refuse("Comparing two groups takes one population (got $(length(ps)))")
    (length(gs) == 2 && gs[1] != gs[2]) || _lead_refuse("Name two different groups to compare (got $(join(gs, ", ")))")
    LeadContrast(LEAD_ATTR, m, gran, pt, ps, claim_unit_attrs(attr), gs)
end

const _LEAD_CONTRAST_KEYS = ("measure", "pops", "groups", "attr", "granularity", "popType")

"""
    lead_contrast_from(raw) -> LeadContrast

Read a contrast from its dict (a request or a ledger row): `measure`, `pops`, `groups`, `attr`,
`granularity`, `popType`. An unknown key is refused, so a misspelt one can't change what is compared.
"""
function lead_contrast_from(raw::AbstractDict)::LeadContrast
    d = Dict{String,Any}(string(k) => v for (k, v) in raw if string(k) != "kind")
    odd = sort!(setdiff(collect(keys(d)), _LEAD_CONTRAST_KEYS))
    isempty(odd) || _lead_refuse("Unknown field(s) $(join(odd, ", ")); a comparison takes $(join(_LEAD_CONTRAST_KEYS, ", "))")
    g(k, default) = something(get(d, k, nothing), default)
    lead_contrast(; measure = g("measure", ""), pops = g("pops", String[]), groups = g("groups", String[]),
                  attr = g("attr", String[]), granularity = g("granularity", "cell"), pop_type = g("popType", "live"))
end

"""The contrast as its stored / API dict; `lead_contrast_from` reads it back."""
lead_contrast_dict(c::LeadContrast)::Dict{String,Any} = Dict{String,Any}(
    "kind" => string(c.kind), "measure" => c.measure, "granularity" => string(c.granularity),
    "popType" => c.pop_type, "pops" => c.pops, "attr" => c.attr, "groups" => c.groups)

# On tracks `P` and `P/_tracked` are the same tracks (a track belongs to a population if any of its cells do).
function _lead_pop_id(gran::Symbol, pop::AbstractString)::String
    vn, path = _split_pop_ref(pop, "")
    (gran == :track && pop_name(path) == TRACKED_LEAF) || return String(pop)
    vn * something(tracked_owner(path), "/")
end
_lead_same_pop(gran, a, b) = _lead_pop_id(gran, a) == _lead_pop_id(gran, b)

"""
    lead_contrast_key(c) -> String

What makes two comparisons the same one: (A, B) and (B, A) share a key. The chance rule counts keys. Take
it from the comparison's own `contrast`, which `lead_table` has completed (channel name, group attribute).
"""
lead_contrast_key(c::LeadContrast)::String = JSON3.write((string(c.kind), c.measure, string(c.granularity),
    something(pop_tree_type(c.pop_type), c.pop_type), sort([_lead_pop_id(c.granularity, p) for p in c.pops]),
    c.attr, sort(c.groups)))

# ── The table ──────────────────────────────────────────────────────────────────────────────────────

"""
    LeadTable(cells; replicates, groups, levels, nuisances, channels, definition, sources)

What a comparison runs on. `cells`: one row per cell or track, with `uID`, `value_name`, `pop`, the measure
and the nuisance columns (`pop_df`'s shape). `replicates` / `groups`: image uID → its replicate / its group
value. `levels`: per other attribute of the design, image uID → value. `nuisances`: name => column, what
*matched* matches for. `channels`: the images' channel names. `definition`: the measures that tell the two
populations apart (for groups: that define the population, the measures of those of its gates that are not the same on every image), `sources`: the columns the compared measure is made of when it is not one of its own (an
HMM state's share comes from the measures the model was fitted on); empty = the measure itself. `images`: every
image looked at, `lacking`: population → those of them with no cell of it, whether or not it is drawn there.
"""
Base.@kwdef struct LeadTable
    cells::DataFrame
    replicates::Dict{String,String}
    groups::Dict{String,String} = Dict{String,String}()
    levels::Vector{Pair{String,Dict{String,String}}} = Pair{String,Dict{String,String}}[]
    nuisances::Vector{Pair{String,String}} = Pair{String,String}[]
    channels::Vector{String} = String[]
    definition::Vector{String} = String[]
    sources::Vector{String} = String[]
    images::Vector{String} = String[]
    lacking::Dict{String,Vector{String}} = Dict{String,Vector{String}}()
end
LeadTable(cells::DataFrame; kw...) = LeadTable(; cells, kw...)

"""One check: what it looked `at` (a nuisance, an attribute), its `status`, its numbers, and `note` — why it could not run, or what failed."""
struct LeadCheck
    check::LeadCheckKind
    at::String
    status::LeadStatus
    numbers::Dict{String,Any}
    note::String
end

"""One replicate's value: `side` 1 or 2 (the contrast's first or second), over `n` cells or tracks."""
struct LeadValue
    side::Int
    replicate::String
    value::Float64
    n::Int
end

"""
    LeadComparison

One comparison's result. `effect` = second minus first over the replicates used; `percent` = the effect as
a share of the first, `nothing` where a percentage means nothing. `n_agree` of `n_replicates` replicates
agree (`LEAD_AGREE`). `values` hold every replicate, also those `replicates_left_out` (partly paired: they
hold one side only); `images_dropped` are image uIDs with no replicate in the design. `images_of` is how many
images each side was looked for in, `images_lacking` those of them with no cell of its population.
"""
struct LeadComparison
    contrast::LeadContrast
    key::String
    pairing::Symbol                  # :paired | :partial | :unpaired (`replicate_pairing`)
    values::Vector{LeadValue}
    n::Tuple{Int,Int}
    effect::Float64
    percent::Union{Float64,Nothing}
    n_agree::Int
    n_replicates::Int
    p::Float64
    test::String
    replicates_left_out::Vector{String}
    images_dropped::Vector{String}
    images_of::Tuple{Int,Int}
    images_lacking::Tuple{Vector{String},Vector{String}}
    checks::Vector{LeadCheck}
end

"""True when no check failed. One that could not run is an open question, not a failure."""
lead_holds(r::LeadComparison)::Bool = !any(ch -> ch.status == LEAD_FAILED, r.checks)
"""The checks that could not run: the open questions a lead carries."""
lead_open_questions(r::LeadComparison)::Vector{LeadCheck} = filter(ch -> ch.status == LEAD_NOT_RUN, r.checks)

lead_check_dict(ch::LeadCheck)::Dict{String,Any} = Dict{String,Any}(
    "check" => string(ch.check), "at" => ch.at, "status" => string(ch.status), "numbers" => ch.numbers, "note" => ch.note)

_lead_num(x) = (x === nothing || !isfinite(x)) ? nothing : x

"""The comparison as a JSON-ready dict: what a ledger row holds. `lead_verdicts` reads it back."""
lead_comparison_dict(r::LeadComparison)::Dict{String,Any} = Dict{String,Any}(
    "contrast" => lead_contrast_dict(r.contrast), "key" => r.key, "pairing" => string(r.pairing),
    "values" => [Dict{String,Any}("side" => v.side, "replicate" => v.replicate, "value" => v.value, "n" => v.n) for v in r.values],
    "n" => collect(r.n), "effect" => r.effect, "percent" => _lead_num(r.percent), "nAgree" => r.n_agree,
    "nReplicates" => r.n_replicates, "p" => _lead_num(r.p), "test" => r.test, "holds" => lead_holds(r),
    "replicatesLeftOut" => r.replicates_left_out, "imagesDropped" => r.images_dropped,
    "imagesLacking" => [Dict{String,Any}("of" => n, "uids" => u) for (n, u) in zip(r.images_of, r.images_lacking)],
    "checks" => lead_check_dict.(r.checks))

# ── Cells to replicates ────────────────────────────────────────────────────────────────────────────

# The compared rows as plain columns: side, replicate, image, value (NaN = none).
struct _LeadRows
    row::Vector{Int}             # row of `t.cells`
    side::Vector{Int}
    rep::Vector{String}
    uid::Vector{String}
    x::Vector{Float64}
end

_lead_float(v)::Float64 = (v isa Real && !ismissing(v)) ? Float64(v) : NaN

function _lead_rows(t::LeadTable, c::LeadContrast)
    for col in ("uID", "value_name", "pop", c.measure)
        col in names(t.cells) || _lead_refuse(LEAD_NO_MEASURE, "No measure \"$(col)\" on these $(c.granularity)s")
    end
    uids, vns, pops, xs = t.cells.uID, t.cells.value_name, t.cells.pop, t.cells[!, c.measure]
    rows = _LeadRows(Int[], Int[], String[], String[], Float64[])
    dropped = Set{String}()
    for i in eachindex(uids)
        k = findfirst(==(string(vns[i], pops[i])), c.pops)
        k === nothing && continue
        uid = String(uids[i])
        c.kind == LEAD_ATTR && (k = findfirst(==(get(t.groups, uid, "")), c.groups))
        k === nothing && continue
        rep = get(t.replicates, uid, nothing)
        rep === nothing && (push!(dropped, uid); continue)
        push!(rows.row, i); push!(rows.side, k); push!(rows.rep, rep); push!(rows.uid, uid)
        push!(rows.x, _lead_float(xs[i]))
    end
    rows, sort!(collect(dropped))
end

# Each side's value per replicate, through the replicate plot's own two steps: `_replicate_frame` gives a
# row its replicate's key, `_image_agg_frame` takes the mean per key — so a lead's numbers are the plot's.
function _lead_values(t::LeadTable, c::LeadContrast, rows::_LeadRows, keep = trues(length(rows.row)))
    v = (Dict{String,Float64}(), Dict{String,Float64}())
    any(keep) || return v
    df = t.cells[rows.row[keep], ["value_name", "pop", "uID", c.measure]]
    frame, group_of, units = _replicate_frame(df, t.replicates, c.kind == LEAD_ATTR ? t.groups : nothing)
    for r in eachrow(_image_agg_frame(frame, c.measure))
        side = c.kind == LEAD_ATTR ? findfirst(==(group_of[r.uID]), c.groups) :
                                     findfirst(==(string(r.value_name, r.pop)), c.pops)
        v[side][units[r.uID].replicate] = r[c.measure]
    end
    v
end

# mean of the second side minus the mean of the first; over the same replicates this is the mean of the
# paired differences
_lead_effect(v, used) = mean(v[2][r] for r in used[2]) - mean(v[1][r] for r in used[1])

# ── The checks (Decision 5) ────────────────────────────────────────────────────────────────────────

# How many replicates agree with the effect's direction. Paired: those whose own difference has its sign.
# Unpaired, a replicate has no difference of its own, so the question is whether the groups separate: the
# most replicates one dividing line leaves on their own group's side. That is the paired count's twin (all
# agree = no overlap, all but one = one replicate sits among the others), and it looks at order only, so
# one far-off replicate can't move the line and make the rest disagree.
function _lead_agree_count(v, used, paired::Bool, effect::Real)::Int
    s = sign(effect)
    s == 0 && return 0
    paired && return count(r -> sign(v[2][r] - v[1][r]) == s, used[1])
    lo = [s * v[1][r] for r in used[1]]; hi = [s * v[2][r] for r in used[2]]
    cuts = sort!(unique(vcat(lo, hi)))
    # a line between two neighbouring values: everything up to `cut` below it, the rest above
    maximum(count(<=(cut), lo) + count(>(cut), hi) for cut in cuts)
end

function _lead_check_agree(n_agree::Int, n::Int)::LeadCheck
    need = n <= LEAD_ALL_AGREE_UP_TO ? n : n - 1
    LeadCheck(LEAD_AGREE, "", n_agree >= need ? LEAD_PASSED : LEAD_FAILED,
              Dict{String,Any}("agree" => n_agree, "of" => n, "needed" => need),
              n_agree >= need ? "" : "Only $(n_agree) of $(n) replicates agree")
end

function _lead_check_one_out(v, used, paired::Bool, effect::Real)::LeadCheck
    worst, who, left = Inf, "", 0.0
    for side in (paired ? (1,) : (1, 2)), r in used[side]
        without(k) = (paired || k == side) ? filter(!=(r), used[k]) : used[k]
        e = _lead_effect(v, (without(1), without(2)))
        kept = effect == 0 ? 0.0 : e / effect
        kept < worst && ((worst, who, left) = (kept, r, e))
    end
    ok = worst >= LEAD_KEEP
    LeadCheck(LEAD_ONE_OUT, "", ok ? LEAD_PASSED : LEAD_FAILED,
              Dict{String,Any}("kept" => worst, "without" => who, "effect" => left),
              ok ? "" : "Without $(who), $(_lead_kept(worst)) of the effect is left")
end
_lead_kept(share) = share <= 0 ? "nothing" : string(round(Int, 100share), " %")

# Which third (1–3) of `z` each value falls in; ties stay together, so a constant is one third.
function _lead_thirds(z::AbstractVector{Float64})::Vector{Int}
    a, b = quantile(z, (1 / 3, 2 / 3))
    Int[1 + (x > a) + (x > b) for x in z]
end

"""
The effect left when like is compared with like: the difference within each third of the nuisance `z`,
averaged over the thirds. Paired: thirds of each replicate's own cells, then the mean over replicates.
Unpaired: thirds of all cells, the replicate means compared within each. A third weighs n₁n₂/(n₁+n₂) by its
cells on each side (Cochran 1954, Biometrics 10:417, doi:10.2307/3001616), so one that lacks a side
weighs nothing. Three strata take out about 79 % of a bias that comes from the nuisance alone (Cochran
1968, Biometrics 24:295, doi:10.2307/2528036), well past the half `LEAD_KEEP` allows.

Returns `(effect, used, share)`: the replicates that have a shared third, per side, and the share of the
compared cells in one; or `nothing` when fewer than `LEAD_MIN_REPLICATES` do.
"""
function _lead_matched_effect(rows::_LeadRows, z::Vector{Float64}, used, paired::Bool)
    inuse = [Set(used[1]), Set(used[2])]
    idx = [i for i in eachindex(z) if isfinite(z[i]) && isfinite(rows.x[i]) && rows.rep[i] in inuse[rows.side[i]]]
    isempty(idx) && return nothing
    compared = count(i -> isfinite(rows.x[i]) && rows.rep[i] in inuse[rows.side[i]], eachindex(z))
    strata = zeros(Int, length(z))
    for g in (paired ? [filter(i -> rows.rep[i] == r, idx) for r in used[1]] : [idx])
        isempty(g) || (strata[g] = _lead_thirds(z[g]))
    end
    sums = Dict{Tuple{Int,String,Int},Tuple{Float64,Int}}()       # (side, replicate, third) → (sum, n)
    for i in idx
        k = (rows.side[i], rows.rep[i], strata[i])
        s, n = get(sums, k, (0.0, 0))
        sums[k] = (s + rows.x[i], n + 1)
    end
    # the weighted difference over the thirds, with `reps(side)` the replicates it is taken over
    function over_thirds(reps)
        total = weight = 0.0; cells = 0; held = (Set{String}(), Set{String}())
        for q in 1:3
            got = [[(r, sums[(side, r, q)]) for r in reps[side] if haskey(sums, (side, r, q))] for side in 1:2]
            any(isempty, got) && continue
            n = [sum(last(last(g)) for g in got[side]) for side in 1:2]
            w = n[1] * n[2] / (n[1] + n[2])
            m = [mean(first(last(g)) / last(last(g)) for g in got[side]) for side in 1:2]
            total += w * (m[2] - m[1]); weight += w; cells += sum(n)
            foreach(side -> union!(held[side], first.(got[side])), 1:2)
        end
        (; effect = total / weight, cells, held)
    end
    if paired
        parts = [r => over_thirds(([r], [r])) for r in used[1]]
        filter!(p -> last(p).cells > 0, parts)
        length(parts) >= LEAD_MIN_REPLICATES || return nothing
        reps = first.(parts)
        return (; effect = mean(last(p).effect for p in parts), used = (reps, reps),
                share = sum(last(p).cells for p in parts) / compared)
    end
    r = over_thirds(used)
    held = (sort!(collect(r.held[1])), sort!(collect(r.held[2])))
    minimum(length.(held)) >= LEAD_MIN_REPLICATES || return nothing
    (; r.effect, used = held, share = r.cells / compared)
end

function _lead_check_matched(t::LeadTable, c::LeadContrast, rows::_LeadRows, v, used, paired::Bool,
                             name::AbstractString, col::AbstractString)::LeadCheck
    not_run(note, numbers = Dict{String,Any}()) = LeadCheck(LEAD_MATCHED, name, LEAD_NOT_RUN, numbers, note)
    built = _lead_any((s, n) -> lead_built_from(n, s; channels = t.channels), _lead_sources(t, c), [col])
    built === true && return not_run("$(name) is $(c.measure) or built from it, so it can't be matched for")
    z = [_lead_float(t.cells[i, col]) for i in rows.row]
    m = _lead_matched_effect(rows, z, used, paired)
    m === nothing && return not_run("Fewer than $(LEAD_MIN_REPLICATES) replicates have both sides at a similar $(name)")
    # against the effect in the SAME cells and replicates (only some cells may have a track length), so
    # only the matching differs
    reference = _lead_effect(_lead_values(t, c, rows, isfinite.(z)), m.used)
    effect = _lead_effect(v, used)
    shown = effect == 0 ? 0.0 : reference / effect
    shown >= LEAD_KEEP || return not_run("The cells with a known $(name) show $(_lead_kept(shown)) of the effect, too little to match for it",
                                         Dict{String,Any}("shown" => shown, "share" => m.share))
    kept = reference == 0 ? 0.0 : m.effect / reference
    ok = kept >= LEAD_KEEP && sign(m.effect) == sign(effect)
    numbers = Dict{String,Any}("kept" => kept, "effect" => m.effect, "replicates" => collect(length.(m.used)),
                               "share" => m.share)
    note = ok ? "" : "$(_lead_kept(kept)) of the effect is left when matched for $(name)"
    # a loss means little when the nuisance may be made of the measure: open, not failed
    (!ok && built === nothing) && return not_run("$(note), but it is not known whether $(name) is built from $(c.measure)", numbers)
    LeadCheck(LEAD_MATCHED, name, ok ? LEAD_PASSED : LEAD_FAILED, numbers, note)
end

# The same sign at each level of one other attribute (panel A alone, panel B alone).
function _lead_check_levels(t::LeadTable, c::LeadContrast, rows::_LeadRows, used, paired::Bool, effect::Real,
                            attr::AbstractString, level_of::AbstractDict)::LeadCheck
    lv = [get(level_of, u, "") for u in rows.uid]
    levels = sort!(unique(filter(!isempty, lv)))
    effects, skipped = Dict{String,Any}(), String[]
    for l in levels
        v = _lead_values(t, c, rows, lv .== l)
        here = paired ? (rs = [r for r in used[1] if haskey(v[1], r) && haskey(v[2], r)]; (rs, rs)) :
               Tuple([r for r in used[k] if haskey(v[k], r)] for k in 1:2)
        minimum(length.(here)) >= LEAD_MIN_LEVEL_REPLICATES ? (effects[l] = _lead_effect(v, here)) : push!(skipped, l)
    end
    numbers = Dict{String,Any}("effects" => effects, "skipped" => skipped)
    not_run(note) = LeadCheck(LEAD_OTHER_LEVELS, attr, LEAD_NOT_RUN, numbers, note)
    length(levels) < 2 && return not_run("Only one $(attr) here, so the effect can't be looked at in another")
    isempty(effects) && return not_run("No $(attr) holds both sides in $(LEAD_MIN_LEVEL_REPLICATES) or more replicates")
    against = sort!([l for (l, e) in effects if sign(e) != sign(effect)])
    LeadCheck(LEAD_OTHER_LEVELS, attr, isempty(against) ? LEAD_PASSED : LEAD_FAILED, numbers,
              isempty(against) ? "" : "The effect is not the same way round in $(attr) $(join(against, ", "))")
end

# ── The comparison ─────────────────────────────────────────────────────────────────────────────────

_lead_sources(t::LeadTable, c::LeadContrast) = isempty(t.sources) ? [c.measure] : t.sources

# Refuse two populations told apart BY the compared measure (Decision 6). One population compared between
# groups of images is cut alike in both, unless its gate is not the same on every image: then a related
# measure is an open question, since a gate is drawn per image to catch the same cells.
function _lead_check_definition(t::LeadTable, c::LeadContrast)::Union{LeadCheck,Nothing}
    c.kind == LEAD_ATTR && isempty(t.definition) && return nothing
    src = _lead_sources(t, c)
    how = Dict(d => _lead_any((a, b) -> lead_measures_related(a, b; channels = t.channels), src, [d]) for d in t.definition)
    hit = sort!([d for (d, r) in how if r === true])
    c.kind == LEAD_ATTR && !isempty(hit) && return LeadCheck(LEAD_DEFINITION, "", LEAD_NOT_RUN, Dict{String,Any}("definedBy" => sort(t.definition)),
        "$(only(c.pops)) is cut on $(_lead_named(hit)), and not the same way on every image compared, which alone could make $(c.measure) differ")
    isempty(hit) || _lead_refuse(LEAD_BY_DEFINITION, "$(c.pops[1]) and $(c.pops[2]) are told apart by $(join(hit, ", ")), which $(c.measure) " *
        "is, is built from or shares its steps with: they differ by definition. Compare a measure that did not define them")
    unknown = sort!([d for (d, r) in how if r === nothing])
    numbers = Dict{String,Any}("definedBy" => sort(t.definition))
    isempty(unknown) && return LeadCheck(LEAD_DEFINITION, "", LEAD_PASSED, numbers, "")
    numbers["unknown"] = unknown
    LeadCheck(LEAD_DEFINITION, "", LEAD_NOT_RUN, numbers, _lead_definition_note(c.measure, unknown; groups = c.kind == LEAD_ATTR))
end

# A cluster run or a gate can use dozens of measures: three are named, the rest counted.
_lead_named(names)::String = join(names[1:min(3, end)], ", ") * (length(names) > 3 ? " and $(length(names) - 3) more" : "")

# The open question of the definition check.
function _lead_definition_note(measure::AbstractString, names; groups::Bool)::String
    string("Not known whether ", measure, " is linked to what ", groups ? "the gate uses, which differs between images" : "tells the populations apart", ": ", _lead_named(names))
end

# What every entry point needs first: the rows, each side's replicate values, and which replicates count.
function _lead_setup(t::LeadTable, c::LeadContrast)
    rows, dropped = _lead_rows(t, c)
    v = _lead_values(t, c, rows)
    side(k) = c.kind == LEAD_ATTR ? c.groups[k] : c.pops[k]
    # enough replicates hold the cells: then it is the measure that is short, and more replicates wouldn't help
    held = _lead_replicates_holding(t, c)
    short = held >= LEAD_MIN_REPLICATES ? LEAD_NO_MEASURE : LEAD_TOO_FEW
    for k in 1:2
        isempty(v[k]) && _lead_refuse(short, "No replicate has a value of $(c.measure) for $(side(k))")
    end
    pairing, shared = replicate_pairing(Dict(k => collect(keys(v[k])) for k in 1:2))
    paired = pairing != :unpaired
    used = paired ? (s = sort!(collect(shared)); (s, s)) : Tuple(sort!(collect(keys(v[k]))) for k in 1:2)
    if paired
        length(used[1]) >= LEAD_MIN_REPLICATES || _lead_refuse(short, short == LEAD_NO_MEASURE ?
            "Only $(length(used[1])) of the $(held) replicates with both $(side(1)) and $(side(2)) have $(c.measure) for both" :
            "Only $(length(used[1])) replicate(s) hold both $(side(1)) and $(side(2))", "; a comparison needs $(LEAD_MIN_REPLICATES)")
    else
        k = argmin(length.(used))
        length(used[k]) >= LEAD_MIN_REPLICATES || _lead_refuse(short, "$(side(k)) has $(length(used[k])) replicate(s)",
            short == LEAD_NO_MEASURE ? " with $(c.measure)" : "", "; a comparison needs $(LEAD_MIN_REPLICATES) in each group")
    end
    left_out = sort!(setdiff(collect(union(keys(v[1]), keys(v[2]))), used[1], used[2]))
    (; rows, dropped, v, pairing, paired, used, left_out)
end

# How many replicates could be compared going by their cells alone, whatever the measure: those with both sides (two
# populations: in one image), or those of the smaller group. 0 for a table that doesn't say which images it is from.
function _lead_replicates_holding(t::LeadTable, c::LeadContrast)::Int
    has(u, p) = haskey(t.replicates, u) && !(u in get(t.lacking, p, String[]))
    of(us) = Set(t.replicates[u] for u in us)
    c.kind == LEAD_POPS && return length(of(filter(u -> all(p -> has(u, p), c.pops), t.images)))
    sides = Dict(g => of(filter(u -> get(t.groups, u, "") == g && has(u, only(c.pops)), t.images)) for g in c.groups)
    pairing, shared = replicate_pairing(sides)
    pairing == :unpaired ? minimum(length, values(sides)) : length(shared)
end

# Per side, the images it was looked for in and those without its population: a group's side is its own images.
function _lead_images(t::LeadTable, c::LeadContrast)
    of(k) = c.kind == LEAD_ATTR ? filter(u -> get(t.groups, u, "") == c.groups[k], t.images) : t.images
    pop(k) = c.kind == LEAD_ATTR ? only(c.pops) : c.pops[k]
    (length(of(1)), length(of(2))), Tuple(sort!(intersect(of(k), get(t.lacking, pop(k), String[]))) for k in 1:2)
end

# The effect as a percentage of the first side. Only where zero means none: no negative value anywhere,
# and not a position or a point in time.
function _lead_percent(t::LeadTable, c::LeadContrast, s, effect::Real)::Union{Float64,Nothing}
    any(<(0), s.rows.x) && return nothing
    f = lead_measure_family(c.measure; channels = t.channels)
    (f !== nothing && (f.family == "time" || startswith(f.family, "position "))) && return nothing
    base = mean(s.v[1][r] for r in s.used[1])
    base > 0 ? 100 * effect / base : nothing
end

"""
    lead_compare(t::LeadTable, c::LeadContrast) -> LeadComparison
    lead_compare(set::CciaSet, c::LeadContrast) -> LeadComparison

Compare, per replicate, and run the checks. A replicate's value is the replicate plot's (the mean of its
cells); `replicate_pairing` decides paired or not, and a partly paired contrast uses the replicates that
hold both sides. p is from the paired or Welch's t-test. Throws `LeadRefused` when the contrast is true by
definition or has too few replicates. Whether a result is a lead depends on every comparison made:
`lead_verdicts`.
"""
function lead_compare(t::LeadTable, c::LeadContrast)::LeadComparison
    definition = _lead_check_definition(t, c)
    s = _lead_setup(t, c)
    (; rows, v, paired, used) = s
    effect = _lead_effect(v, used)
    n = (length(used[1]), length(used[2]))
    n_replicates = paired ? n[1] : sum(n)
    n_agree = _lead_agree_count(v, used, paired, effect)
    vals = [[v[k][r] for r in used[k]] for k in 1:2]
    st = paired ? run_stats_paired(["1", "2"], hcat(vals...); test = :ttest) :
                  run_stats(["1" => vals[1], "2" => vals[2]]; test = :ttest)

    checks = LeadCheck[_lead_check_agree(n_agree, n_replicates), _lead_check_one_out(v, used, paired, effect)]
    definition === nothing || pushfirst!(checks, definition)
    for (name, col) in t.nuisances
        push!(checks, _lead_check_matched(t, c, rows, v, used, paired, name, col))
    end
    isempty(t.nuisances) && push!(checks, LeadCheck(LEAD_MATCHED, "", LEAD_NOT_RUN, Dict{String,Any}(),
                                                    "No size, depth, time or track duration to match for"))
    for (attr, level_of) in t.levels
        push!(checks, _lead_check_levels(t, c, rows, used, paired, effect, attr, level_of))
    end
    isempty(t.levels) && push!(checks, LeadCheck(LEAD_OTHER_LEVELS, "", LEAD_NOT_RUN, Dict{String,Any}(),
                                                 "The design names no other attribute to look at the effect in"))

    counts = Dict{Tuple{Int,String},Int}()
    for i in eachindex(rows.x)
        isfinite(rows.x[i]) && (k = (rows.side[i], rows.rep[i]); counts[k] = get(counts, k, 0) + 1)
    end
    values = [LeadValue(k, r, v[k][r], counts[(k, r)]) for k in 1:2 for r in sort!(collect(keys(v[k])))]
    LeadComparison(c, lead_contrast_key(c), s.pairing, values, n, effect, _lead_percent(t, c, s, effect),
                   n_agree, n_replicates, st.p_value, st.method_note, s.left_out, s.dropped, _lead_images(t, c)..., checks)
end

"""
    lead_match(t::LeadTable, c::LeadContrast, column; name = column) -> LeadCheck
    lead_match(set::CciaSet, c::LeadContrast, measure) -> LeadCheck

The *matched* check on one further measure: what a second reader thinks could fake the difference
(Decision 7). The same rule and numbers as the built-in nuisances; a failure is an open question for the
user, never a demotion, so it is not part of `lead_compare`.
"""
function lead_match(t::LeadTable, c::LeadContrast, column::AbstractString; name::AbstractString = column)::LeadCheck
    column in names(t.cells) || _lead_refuse(LEAD_NO_MEASURE, "No measure \"$(column)\" on these $(c.granularity)s")
    s = _lead_setup(t, c)
    _lead_check_matched(t, c, s.rows, s.v, s.used, s.paired, name, column)
end

# ── Chance (Decision 6) ────────────────────────────────────────────────────────────────────────────

"""One contrast's verdict: `p_adjusted` is Holm's over the `n_contrasts` comparisons made."""
struct LeadVerdict
    verdict::LeadVerdictKind
    p::Float64
    p_adjusted::Float64
    n_contrasts::Int
end

# A p without its last digits, so (A, B) and (B, A) are one comparison
_lead_p(p) = p === nothing || isnan(p) ? 1.0 : round(Float64(p); sigdigits = 10)
_lead_chance_row(r::LeadComparison) = (r.key, _lead_p(r.p), lead_holds(r))
_lead_chance_row(d::AbstractDict) = (g(k) = get(d, k, get(d, Symbol(k), nothing));
                                     (String(g("key")), _lead_p(g("p")), g("holds") === true))

"""
    lead_verdicts(comparisons; alpha = CLAIM_ALPHA) -> Dict{String,LeadVerdict}

Contrast key → lead, maybe or failed, over EVERY comparison made on the set in any run: `LeadComparison`s or
the dicts `lead_comparison_dict` stored, oldest first. A failed check, or a p not below `alpha` on its own, is
`LEAD_REJECTED`; the rest is a lead only when it survives Holm's correction over every comparison made, failed ones
included, and a maybe otherwise: clear alone, but not after the count.
Asking again on the same data changes nothing: the same contrast with the same p counts once. When its p
changed (a gate edited, an image excluded) both count, and the latest is the one judged, so trying again on
altered data has its price. More comparisons only make Holm's correction harder, so a longer list never
promotes a maybe. A p that could not be computed counts as 1.
"""
function lead_verdicts(comparisons; alpha::Real = CLAIM_ALPHA)::Dict{String,LeadVerdict}
    latest = Dict{String,Tuple{Float64,Bool}}()
    made = Set{Tuple{String,Float64}}()
    for r in comparisons
        k, p, holds = _lead_chance_row(r)
        latest[k] = (p, holds)
        push!(made, (k, p))
    end
    tried = collect(made)
    adjusted = Dict(zip(tried, _holm(Float64[last(x) for x in tried])))
    Dict(k => (a = adjusted[(k, p)];
               LeadVerdict(!holds || p >= alpha ? LEAD_REJECTED : a <= alpha ? LEAD_FOUND : LEAD_MAYBE, p, a, length(tried)))
         for (k, (p, holds)) in latest)
end

include("leads/read.jl")
