# ── Gating engine: recompute, membership ─────────────────────────────────────────
#
# Walks a PopulationTree and derives membership (child = parent ∩ own definition) in
# topological order, caching the result on the map. Membership is derived here, never
# stored in the H5AD (docs/POPULATION.md). The pop_type-agnostic `pop_df` accessor that
# builds on this lives with the pop-tree infrastructure in population_manager.jl.

# ── Filter mask for filtered populations (clust/live; e.g. tracked = track_id > 0) ─
# `fun` is `FilterFun | Nothing` — the `Nothing` branch is the "no filter" fast path used by
# _tracked-style pops. Any string coming in from JSON is coerced to the enum at
# `_normalise_conditions` / `add_pop!`, so this function never sees raw strings anymore.
function _filter_mask(col::AbstractVector, fun::Union{FilterFun,Nothing}, vals, default_all::Bool)::BitVector
    n = length(col)
    fun === nothing && return default_all ? trues(n) : falses(n)
    if fun === FILTER_IN
        s = Set(vals isa AbstractVector ? vals : [vals])
        return BitVector(!ismissing(x) && (x in s) for x in col)
    end
    cmp = fun === FILTER_GT  ? (>)  : fun === FILTER_GTE ? (>=) :
          fun === FILTER_LT  ? (<)  : fun === FILTER_LTE ? (<=) :
          fun === FILTER_EQ  ? (==) : fun === FILTER_NEQ ? (!=) :
          error("Unknown filter_fun: $fun")
    BitVector(!ismissing(x) && cmp(x, vals) for x in col)
end

# A gate/filter column the map references isn't in the fetched frame → the population resolves to no
# members (empty mask) rather than crashing the whole recompute. Warns once per (pop, column) so the
# cause is visible in the server log without spamming. See the call sites in `recompute!`.
function _missing_col_mask(n::Int, path::AbstractString, col::AbstractString)::BitVector
    @warn "gating: column '$col' absent from the fetched data for population '$path' — treating as \
           empty (no members). For a cluster pop this usually means it's being evaluated against a \
           segmentation that didn't take part in its clustering run."
    falses(n)
end

# A boolean pop references a population that isn't in this map (deleted behind its back, or a
# hand-edited sidecar) → empty membership + a warning, the same degrade as a missing column. Never a
# 500: one broken reference must not take down every other population on the map.
function _missing_ref_mask(n::Int, path::AbstractString, ref::AbstractString)::BitVector
    @warn "gating: population '$path' combines '$ref', which no longer exists — treating as empty \
           (no members). Edit it to point at a population that is still there."
    falses(n)
end

# ── Boolean membership (Decision 16) ──────────────────────────────────────────────
# Included terms combined with AND or OR, then every excluded term subtracted:
#   op="or",  pops=[GFP,TOM]              → GFP ∪ TOM
#   op="and", pops=[TOM,GFP], not=[CD169] → (TOM ∩ GFP) ∖ CD169
#   op="and", pops=[],        not=[CD169] → ∖ CD169 alone, i.e. "everything here except CD169"
# The referenced masks are each pop's OWN membership, which already includes its ancestors — so a
# combination of two gates in different branches means what it reads as. `∩ parent` is applied by the
# caller, as for every other population.
function _boolean_mask(p, memb::Dict{String,BitVector}, n::Int, path::AbstractString)::BitVector
    inc = p.boolean_pops === nothing ? String[] : p.boolean_pops
    exc = p.boolean_not  === nothing ? String[] : p.boolean_not
    orop = p.boolean_op == BOOL_OR
    mask = trues(n)                        # no included term ⇒ start from the parent's cells
    if !isempty(inc)
        mask = orop ? falses(n) : trues(n)
        for r in inc
            haskey(memb, r) || return _missing_ref_mask(n, path, r)
            mask = orop ? (mask .| memb[r]) : (mask .& memb[r])
        end
    end
    for r in exc
        haskey(memb, r) || return _missing_ref_mask(n, path, r)
        mask = mask .& .!memb[r]
    end
    mask
end

# columns ONE population's own membership reads — the same branch order as `recompute!` (label set,
# then boolean, then gate, then compound filter, then single filter; first one present wins), so a pop
# carrying two definitions is never reported missing a column its membership doesn't read
function _pop_columns(p)::Vector{String}
    (p.explicit_labels !== nothing || p.boolean_op !== nothing) && return String[]
    p.track_class_of !== nothing && return String["track_id"]
    p.gate !== nothing && return String[p.gate.x_channel, p.gate.y_channel]
    p.filter_conditions !== nothing && return String[c.measure for c in p.filter_conditions]
    p.filter_measure !== nothing && return String[p.filter_measure]
    String[]
end

# columns the gates + filters in this map need from the H5AD
_needed_columns(m::PopulationTree)::Vector{String} =
    unique(String[c for path in m.order for c in _pop_columns(m.pops[path])])

"""
    pop_read_columns(m, paths) -> Vector{String}

The table columns the membership of `paths` rests on: their own (`_pop_columns`) and those of every
population they depend on (`_pop_deps`: the parent chain, a combination's terms).
"""
function pop_read_columns(m::PopulationTree, paths)::Vector{String}
    seen, todo = Set{String}(), String[String(p) for p in paths]
    while !isempty(todo)
        p = pop!(todo)
        (p in seen || !has_pop(m, p)) && continue
        push!(seen, p); append!(todo, _pop_deps(m, p))
    end
    unique(String[c for p in m.order if p in seen for c in _pop_columns(m.pops[p])])
end

# One column of a JSON table as `as_df` types it: numbers as floats (null = NaN), anything else as strings.
_table_column(v) = all(x -> x === nothing || x isa Real, v) ?
    Float64[x === nothing ? NaN : Float64(x) for x in v] :
    Union{String,Missing}[x === nothing ? missing : string(x) for x in v]

"""
    pops_on_table(m, columns, paths) -> Dict{String,BitVector}

`m`'s populations `paths` evaluated on a table that is not in the project (a segmentation still in an agent's
scratch), one mask over its rows each. `columns` is `{name => values}` of equal length, holding every
`pop_read_columns(m, paths)`: raw values, positions in the image's level-0 px, as the cell table stores
them. The evaluation is `recompute!`, so transforms, rule gates and units are the ones every other read of
these gates uses. Throws `ArgumentError` for a missing column, where `recompute!` would give an empty
population.
"""
function pops_on_table(m::PopulationTree, columns::AbstractDict, paths)::Dict{String,BitVector}
    cols = Dict{String,Any}(String(k) => v for (k, v) in columns)
    absent = [c for c in pop_read_columns(m, paths) if !haskey(cols, c)]
    isempty(absent) || throw(ArgumentError("the table lacks $(join(absent, ", ")), which these populations are gated on"))
    isempty(cols) && throw(ArgumentError("the table has no columns"))
    n = length(first(values(cols)))
    all(v -> length(v) == n, values(cols)) || throw(ArgumentError("the table's columns differ in length"))
    df = DataFrame("label" => haskey(cols, "label") ? _table_column(cols["label"]) : collect(1:n))
    for (k, v) in cols
        k == "label" || (df[!, k] = _table_column(v))
    end
    # a population outside `paths` may lack its column here: it comes out empty and is not returned
    recompute!(m, _ -> df)
    Dict(String(p) => pop_membership(m, p) for p in paths)
end

_rename_gate(g::RectangleGate, f) = RectangleGate(f(g.x_channel), f(g.y_channel), g.x_transform, g.y_transform,
                                                  g.x_min, g.x_max, g.y_min, g.y_max, g.rule)
_rename_gate(g::PolygonGate, f)   = PolygonGate(f(g.x_channel), f(g.y_channel), g.x_transform, g.y_transform,
                                                g.vertices, g.rule)
_rename_gate(g::SliceGate, f)     = SliceGate(f(g.x_channel), f(g.y_channel), g.x_transform, g.y_transform,
                                              g.vertices, g.side, g.group)
_rename_gate(g::QuadrantGate, f)  = QuadrantGate(f(g.x_channel), f(g.y_channel), g.x_transform, g.y_transform,
                                                 g.centre, g.arms, g.quadrant, g.group)
_rename_gate(g::RangeGate, f)     = RangeGate(f(g.x_channel), f(g.y_channel), g.x_transform, g.y_transform, g.lo, g.hi,
                                              g.lo_rule, g.hi_rule)
_rename_gate(g::BisectorGate, f)  = BisectorGate(f(g.x_channel), f(g.y_channel), g.x_transform, g.y_transform,
                                                 g.cut, g.side, g.group, g.rule)

"""
    rename_pop_columns(m, rename::AbstractDict) -> PopulationTree

A copy of `m` with every column a population reads (`_pop_columns`: gate x/y channels, the single
filter measure, each compound-filter condition) renamed through `rename`; columns not in it are kept.
`m` is untouched. Used by `copy_gating!` to point a copied gate at the target's column for the same
channel name (`match_channel_columns`).
"""
function rename_pop_columns(m::PopulationTree, rename::AbstractDict)::PopulationTree
    out = deepcopy(m); out._labels = nothing; out._membership = nothing
    isempty(rename) && return out
    f(c) = get(rename, c, c)
    for p in values(out.pops)
        p.gate === nothing || (p.gate = _rename_gate(p.gate, f))
        p.filter_measure === nothing || (p.filter_measure = f(p.filter_measure))
        p.filter_conditions === nothing ||
            (p.filter_conditions = [FilterCondition(f(c.measure), c.fun, c.values) for c in p.filter_conditions])
    end
    out
end

"""
    missing_gate_columns(m, available) -> Vector{(column, pops)}

The columns `m`'s gates and filters read that `available` (the columns an image's table actually
has) lacks, each with the populations it leaves EMPTY: the ones reading it directly plus all their
descendants (`recompute!` degrades a pop with an absent column to no members — `_missing_col_mask` —
and a child is `parent ∩ own`). Paths in map order; columns in first-use order. A boolean pop that
combines an emptied pop is not listed — `not X` or `X or Y` keeps members, so "empty" would be wrong.
Empty result ⇒ every column is there. Used by the gating copy to warn per target (docs/POPULATION.md).
"""
function missing_gate_columns(m::PopulationTree, available)::Vector{@NamedTuple{column::String, pops::Vector{String}}}
    have = Set{String}(String(c) for c in available)
    out = @NamedTuple{column::String, pops::Vector{String}}[]
    for col in _needed_columns(m)
        col in have && continue
        hit = Set{String}()
        for path in m.order
            col in _pop_columns(m.pops[path]) || continue
            push!(hit, path); union!(hit, descendants(m, path))
        end
        push!(out, (column = col, pops = String[p for p in m.order if p in hit]))
    end
    out
end

"""
    gates_in_um(m) -> Bool

Whether `m`'s spatial gates are in µm — the map is stamped `"um"` AND its image supplied a real pixel
size. The ONE test for "convert pixel centroids into the gates' unit": `recompute!` scales the data it
evaluates by it, and `gate_axis_scale` scales the data a gate plot DISPLAYS by it, so the dots, the
ticks and the gate outlines cannot end up in different units (docs/todo/SPATIAL_GATE_UNITS_PLAN.md
decision 3). A legacy (unstamped, px) map and an uncalibrated image are both `false`.
"""
gates_in_um(m::PopulationTree)::Bool = m.spatial_unit == SPATIAL_UNIT_UM && m.physical_sizes !== nothing

"""
    gate_axis_scale(m, col) -> Float64

µm/px to multiply a STORED column by so it reads in the unit `m`'s gates are drawn in. `1.0` — no
conversion — for a non-spatial column (`centroid_t` included: it stays a frame index), a px map, or an
uncalibrated image. The labels-version pin never enters: the scale describes the gate geometry, not
which labels version the cells come from.
"""
gate_axis_scale(m::PopulationTree, col::AbstractString)::Float64 =
    (is_spatial_axis(String(col)) && gates_in_um(m)) ?
        physical_size_for_axis(m.physical_sizes, axis_of(String(col))) : 1.0

# A pop's gate as it applies to this parent: a rule gate resolved on the parent's raw values. With
# `anchor`, a follow rule saved without its anchor is anchored on them first, and the pop keeps it.
function _parent_resolved!(p, df, parent_mask, anchor::Bool)
    g = p.gate
    needs_parent_data(g) || return g
    xr = df[parent_mask, g.x_channel]; yr = df[parent_mask, g.y_channel]
    anchor && needs_anchor(g) && (p.gate = g = anchor_rule(g, xr, yr))
    resolve_gate(g, xr, yr)
end

# `parent_mask .& inside(g, x, y)`, tested only on the parent's rows: a child of a 7 % population
# costs 7 % of a full pass. A slice gate is tested on every row — its half-plane is clipped to a box
# around the points it is given, and the full column keeps that box exactly what `inside` uses.
function _gate_mask(g::Gate, parent_mask::BitVector, tcol)::BitVector
    xt = tcol(g.x_channel, g.x_transform); yt = tcol(g.y_channel, g.y_transform)
    g isa SliceGate && return parent_mask .& inside_t(g, xt, yt)
    idx = findall(parent_mask)
    mask = falses(length(parent_mask))
    mask[idx[inside_t(g, view(xt, idx), view(yt, idx))]] .= true
    mask
end

"""
    recompute!(m, fetch_cols; anchor = false, valley = valley_cut) -> m

Derive membership for every population. `fetch_cols(cols::Vector{String})` must return a
`DataFrame` with a `label` column plus the requested columns (production wraps
`label_props`; tests pass an in-memory closure). Result cached on the map. `anchor = true` anchors each
follow rule saved without an anchor on its parent's cells and keeps it on the pop (the save path does
this before writing — follow_rule.jl); otherwise an unanchored follow rule stays where it was drawn.
"""
function recompute!(m::PopulationTree, fetch_cols::Function; anchor::Bool = false, valley = valley_cut)
    df = fetch_cols(_needed_columns(m))
    "label" in names(df) || error("recompute!: fetch_cols must return a `label` column")
    # ── spatial axes: put the DATA in the same unit as the GATE, here and nowhere else ──
    # Gate coordinates on a `centroid_x`/`_y`/`_z` axis are stored in µm (once the map says so), while
    # the cell table always holds pixels (docs/DATAMODEL.md). Converting here — not in each caller's
    # fetch closure — is deliberate: `recompute!` has SIX call sites, five of which build their own
    # closure (gating_api, _pop_df, _pop_df_tracks, resolve_pops, bayesian_tracking, branching), so a
    # per-caller conversion would drift and a population's members would depend on which code path
    # resolved it. See docs/todo/SPATIAL_GATE_UNITS_PLAN.md decision 3.
    #
    # Only when the map is stamped "um" AND its image supplied a real pixel size: a legacy (unstamped)
    # file holds pixel coordinates and must keep comparing against pixels, and an uncalibrated image has
    # no µm to convert to. `scale_centroids!` is the one shared conversion; it is a no-op on a frame
    # with no centroid columns, which is every intensity-only gate.
    if gates_in_um(m)
        df = scale_centroids!(copy(df), m.physical_sizes)   # copy: never mutate the caller's frame
    end
    labels = df.label
    n = length(labels)
    cols = Set(names(df))
    # Each (column, transform) is transformed ONCE per evaluation: sibling gates drawn on the same axes
    # share it (a logicle column of a 600k-cell movie is ~0.1 s, and every gate used to redo it).
    tcols = Dict{Tuple{String,String},Vector{Float64}}()
    tcol(ch, t) = get!(() -> transform_column(t, df[!, ch]), tcols, (String(ch), transform_key(t)))
    # A 1D rule gate resolves on its parent's cells — that column cut from the shared transform, and each
    # valley search done once per (parent, column, transform, window): the two halves of a bisector group
    # share one search, as their cut is one cut. `valley` is the search (`valley_cut`; a test counts it).
    rule_cols = Dict{Tuple{String,String,String},Vector{Float64}}()
    searches = Dict{Tuple{String,String,String,Float64,Float64,Float64},Union{Nothing,Float64}}()
    function resolved(g::Gate, parent::String, parent_mask::BitVector)
        ch, tk = String(g.x_channel), transform_key(g.x_transform)
        v = get!(() -> tcol(ch, g.x_transform)[parent_mask], rule_cols, (parent, ch, tk))
        memo(v, lo, hi; adjust) = get!(() -> valley(v, lo, hi; adjust), searches, (parent, ch, tk, lo, hi, adjust))
        first(resolve_rules(g, v; valley = memo))
    end
    memb = Dict{String,BitVector}()
    memb[ROOT] = trues(n)
    track_class_cache = Dict{String,Dict{String,Set{Int}}}()     # parent → class → its track ids
    for path in topo_order(m)
        p = m.pops[path]
        parent_mask = get(memb, p.parent, trues(n))
        mask = if p.explicit_labels !== nothing
            # membership IS this label set (∩ parent) — the pick selection (docs/POPULATION.md)
            sel = Set(p.explicit_labels)
            parent_mask .& BitVector(l in sel for l in labels)
        elseif p.boolean_op !== nothing
            # a set operation over other populations — no data column of its own (Decision 16)
            parent_mask .& _boolean_mask(p, memb, n, path)
        elseif p.track_class_of !== nothing
            # "mostly <child>": the parent's cells whose track's class is that child (track_classes.jl)
            parent_mask .& _track_class_mask(m, p, memb, df, path, track_class_cache)
        elseif p.gate !== nothing
            # a gate whose axis column is absent from the fetched frame → no members, not a crash. See
            # the filter case below for the rationale (missing column ≠ hard 500).
            # a rule gate (a valley-following bisector, a cloud-following shape) is first resolved on its
            # PARENT's cells; `anchor` first anchors a follow rule saved without one (follow_rule.jl)
            (p.gate.x_channel in cols && p.gate.y_channel in cols) ?
                _gate_mask(p.gate isa HistGate && needs_parent_data(p.gate) ? resolved(p.gate, p.parent, parent_mask) :
                               _parent_resolved!(p, df, parent_mask, anchor), parent_mask, tcol) :
                _missing_col_mask(n, path, string(p.gate.x_channel, " / ", p.gate.y_channel))
        elseif p.filter_conditions !== nothing
            # compound filter (Decision 15): AND every condition's mask. A missing column degrades the
            # WHOLE pop to empty + a warning (same rationale as the single-filter case below), never a 500.
            cmask = trues(n)
            for c in p.filter_conditions
                if c.measure in cols
                    cmask .&= _filter_mask(df[!, c.measure], c.fun, c.values, false)
                else
                    cmask = _missing_col_mask(n, path, String(c.measure)); break
                end
            end
            parent_mask .& cmask
        elseif p.filter_measure !== nothing
            # A filter's column can legitimately be absent from THIS frame — e.g. a cluster pop
            # (`clusters.{suffix}`) evaluated against a segmentation that didn't take part in that
            # clustering run. `fetch_cols` intersects with the table's columns and silently drops the
            # missing one, so an unguarded `df[!, col]` would raise `ArgumentError: column name … not
            # found` and 500 the whole plot. Degrade to empty membership + a warning instead: the pop
            # shows no members rather than taking down every other population on the map.
            (p.filter_measure in cols) ?
                parent_mask .& _filter_mask(df[!, p.filter_measure], p.filter_fun, p.filter_values, p.filter_default_all) :
                _missing_col_mask(n, path, string(p.filter_measure))
        else
            copy(parent_mask)
        end
        memb[path] = mask
    end
    m._labels = labels
    m._membership = memb
    m
end

_check_recomputed(m::PopulationTree) =
    m._membership === nothing && error("PopulationTree not computed — call recompute! first")

"""Boolean membership mask for a population (over the recompute row order)."""
function pop_membership(m::PopulationTree, path::AbstractString)::BitVector
    _check_recomputed(m)
    is_root(path) && return trues(length(m._labels))
    has_pop(m, path) || error("pop_membership: not found: $path")
    m._membership[String(path)]
end

"""Label IDs belonging to a population."""
cells_in_pop(m::PopulationTree, path::AbstractString) = m._labels[pop_membership(m, path)]

"""Count + percent-of-parent for a population."""
function pop_stats(m::PopulationTree, path::AbstractString)
    cnt = sum(pop_membership(m, path))
    parent = is_root(path) ? ROOT : m.pops[String(path)].parent
    pcnt = sum(pop_membership(m, parent))
    (count = cnt, parent_count = pcnt, pct_parent = pcnt > 0 ? 100 * cnt / pcnt : 0.0)
end
