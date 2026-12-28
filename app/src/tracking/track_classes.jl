# ── Track class — one sub-population call per track (compute-on-read) ─────────────
#
# A tracked population's cells flicker between its sub-populations from frame to frame (a cell just
# under a quadrant line one frame, just over it the next). The class gives each TRACK one call:
# the fraction of its cells in each sub-population, and the sub-population holding a STRICT majority
# above the threshold — else `mixed`. docs/todo/TRACK_SUBPOP_GATING_PLAN.md Decisions 5 and 8.
#
# - Sub-populations: the parent's children `level` levels down (a leaf above that level stands for
#   itself). Its `tracked` child (`track_id > 0`, "Add tracked cells") is the parent again, not a
#   sub-population, and is skipped.
# - Tracks: every track with at least one cell in the parent ("any cell", as track gating).
# - Denominator: every cell of the track, wherever it now sits — a cell outside every sub-population
#   (a gate moved after tracking) counts against purity. Two cells of one track in one frame (a
#   merge) count once each; a gap adds nothing.
# - Overlapping sub-populations (two gates that share cells) are each counted on their own; the class
#   is the one largest fraction above the threshold, a tie is `mixed`.
#
# Nothing is stored but the threshold and level, on the parent (`Population.track_class`), so a change
# re-stamps the map and every cached read.

const TRACK_CLASS_THRESHOLD = 0.5
const TRACK_CLASS_MIXED = "mixed"

"""
    track_class_settings(p) -> (; threshold, level)

The class settings stored on population `p` (`trackClass`), else the defaults (a strict majority,
the children one level down). `p === nothing` (root) gets the defaults.
"""
function track_class_settings(p)
    tc = p === nothing ? nothing : p.track_class
    th = tc === nothing ? TRACK_CLASS_THRESHOLD : Float64(get(tc, "threshold", TRACK_CLASS_THRESHOLD))
    lv = tc === nothing ? 1 : Int(get(tc, "level", 1))
    (; threshold = th, level = lv)
end

"""Is `(threshold, level)` a usable class setting? → `nothing`, or the reason it is not."""
function track_class_setting_error(threshold, level)
    (threshold isa Real && 0 <= threshold < 1) || return "threshold must be at least 0 and below 1"
    (level isa Integer && level >= 1) || return "level must be 1 or more"
    nothing
end

# `P/tracked` ("Add tracked cells") holds the parent's tracked cells — the parent again, not a class.
# It carries the derived `_tracked`'s rule (`_DERIVED_POPS`), so that spec is what it is matched on.
function _is_tracked_child(p)
    spec = _DERIVED_POPS["_tracked"]
    p.filter_measure == spec.filter_measure && p.filter_fun == _coerce_filter_fun(spec.filter_fun) &&
        (p.filter_conditions === nothing || length(p.filter_conditions) == 1) &&
        length(vcat(p.filter_values)) == 1 && Float64(only(vcat(p.filter_values))) == spec.filter_values
end

# the parent's `tracked` child and its own "mostly <child>" pops are not sub-populations
_class_kids(m::PopulationTree, path) =
    [c for c in direct_children(m, path)
     if !m.pops[c].transient && !_is_tracked_child(m.pops[c]) && m.pops[c].track_class_of === nothing]

"""
    track_class_children(m, parent; level = 1) -> Vector{String}

The sub-populations a track of `parent` is called among: its children `level` levels down, a leaf
above that level standing for itself. Transient pops and the `tracked` child are skipped.
"""
function track_class_children(m::PopulationTree, parent::AbstractString; level::Integer = 1)::Vector{String}
    front = _class_kids(m, parent)
    for _ in 2:level
        front = reduce(vcat, [(k = _class_kids(m, c); isempty(k) ? [c] : k) for c in front]; init = String[])
    end
    front
end

"""How many levels of sub-populations sit under `parent` (0 = none) — the level picker's range."""
function track_class_max_level(m::PopulationTree, parent::AbstractString)::Int
    kids = _class_kids(m, parent)
    isempty(kids) ? 0 : 1 + maximum(track_class_max_level(m, c) for c in kids)
end

"""
    track_class_table(track_ids, members, children; threshold) -> DataFrame

The pure core. `track_ids[i]` is cell i's track, `members[j][i]` whether cell i is in sub-population
`children[j]`. One row per track (sorted): `track_id`, `num_cells`, one `frac.<child>` column per
sub-population (its cells over all the track's cells), and `class` — the child with the single largest
fraction when that fraction is **above** `threshold`, else `TRACK_CLASS_MIXED`.
"""
function track_class_table(track_ids::AbstractVector{<:Integer}, members::AbstractVector,
                           children::AbstractVector{<:AbstractString};
                           threshold::Real = TRACK_CLASS_THRESHOLD)::DataFrame
    length(members) == length(children) || error("track_class_table: one member vector per child")
    ids = sort(unique(track_ids))
    row = Dict(t => i for (i, t) in enumerate(ids))
    n = zeros(Int, length(ids)); cnt = zeros(Int, length(ids), length(children))
    for (c, t) in enumerate(track_ids)
        i = row[t]; n[i] += 1
        for j in eachindex(members)
            members[j][c] && (cnt[i, j] += 1)
        end
    end
    frac = cnt ./ max.(n, 1)
    class = map(eachindex(ids)) do i
        isempty(children) && return TRACK_CLASS_MIXED
        best = maximum(@view frac[i, :])
        top = findall(==(best), @view frac[i, :])
        length(top) == 1 && best > threshold ? String(children[top[1]]) : TRACK_CLASS_MIXED
    end
    df = DataFrame(track_id = collect(Int, ids), num_cells = n)
    for (j, c) in enumerate(children)
        df[!, "frac.$c"] = frac[:, j]
    end
    df[!, :class] = class
    df
end

"""
    track_classes(img; value_name, parent, threshold = nothing, level = nothing)
        -> (; parent, children, threshold, level, max_level, table)

The class of every track of `parent` (a `flow` population) — `track_class_table` over the image's
cells. `threshold` / `level` default to what `parent` stores (`track_class_settings`). An untracked
segmentation, or a parent with no sub-populations, gives an empty table.
"""
function track_classes(img::CciaImage; value_name::Union{AbstractString,Nothing} = nothing,
                       parent::AbstractString, threshold::Union{Real,Nothing} = nothing,
                       level::Union{Integer,Nothing} = nothing)
    vn = resolve_value_name(img, value_name)
    m = load_pop_tree(img; value_name = vn, pop_type = "flow")
    par = is_root(parent) ? ROOT : String(parent)
    (par == ROOT || has_pop(m, par)) || error("track_classes: population not found: $parent")
    s = track_class_settings(par == ROOT ? nothing : m.pops[par])
    th = something(threshold, s.threshold); lv = something(level, s.level)
    kids = track_class_children(m, par; level = lv)
    maxl = track_class_max_level(m, par)
    empty_out = (; parent = par, children = kids, threshold = th, level = lv, max_level = maxl,
                 table = track_class_table(Int[], [Bool[] for _ in kids], kids; threshold = th))
    (isempty(kids) || !is_tracked(img; value_name = vn)) && return empty_out
    df = pop_df(img, "flow", unique(vcat(ROOT, par, kids)); value_name = vn, pop_cols = ["track_id"],
                unique_labels = false)
    nrow(df) == 0 && return empty_out
    labels_of(p) = Set(df.label[df.pop .== p])
    all_rows = findall(==(ROOT), df.pop)
    tracked = [i for i in all_rows if is_track_id(df.track_id[i])]
    tid = Int[Int(df.track_id[i]) for i in tracked]
    lab = df.label[tracked]
    # the parent's tracks: any cell in it
    par_labels = par == ROOT ? nothing : labels_of(par)
    in_par = par == ROOT ? Set(tid) : Set(t for (t, l) in zip(tid, lab) if l in par_labels)
    keep = [t in in_par for t in tid]
    members = [(s = labels_of(k); BitVector(l in s for l in lab[keep])) for k in kids]
    (; parent = par, children = kids, threshold = th, level = lv, max_level = maxl,
       table = track_class_table(tid[keep], members, kids; threshold = th))
end

"""Tracks per class (`children` order, then `mixed`) and the share that is mixed (0–100; NaN with no tracks)."""
function track_class_summary(r)
    counts = [count(==(c), r.table.class) for c in r.children]
    mixed = count(==(TRACK_CLASS_MIXED), r.table.class)
    total = nrow(r.table)
    (; counts, mixed, total, mixed_pct = total == 0 ? NaN : 100 * mixed / total)
end

"""
    track_step_children(img; value_name, parent, level = nothing) -> (; children, step)

Each tracked cell of `parent`'s sub-populations, keyed `(track_id, frame)` → the index (into
`children`) of the first sub-population holding it — the per-step ("sub-population") ribbon colour.
A step whose cell is in none is absent; a step two sub-populations share (overlapping gates, or two
cells of one track in one frame) takes the first in `children` order.
"""
function track_step_children(img::CciaImage; value_name::Union{AbstractString,Nothing} = nothing,
                             parent::AbstractString, level::Union{Integer,Nothing} = nothing)
    vn = resolve_value_name(img, value_name)
    m = load_pop_tree(img; value_name = vn, pop_type = "flow")
    par = is_root(parent) ? ROOT : String(parent)
    (par == ROOT || has_pop(m, par)) || error("track_step_children: population not found: $parent")
    lv = something(level, track_class_settings(par == ROOT ? nothing : m.pops[par]).level)
    kids = track_class_children(m, par; level = lv)
    step = Dict{Tuple{Int,Int},Int}()
    (isempty(kids) || !is_tracked(img; value_name = vn)) && return (; children = kids, step)
    df = pop_df(img, "flow", kids; value_name = vn, pop_cols = ["track_id", "centroid_t"], unique_labels = false)
    nrow(df) == 0 && return (; children = kids, step)
    order = Dict(k => j for (j, k) in enumerate(kids))
    for i in 1:nrow(df)
        t = df.track_id[i]; f = df.centroid_t[i]
        (is_track_id(t) && f isa Real && isfinite(f)) || continue
        key = (Int(t), Int(round(f))); j = order[df.pop[i]]
        step[key] = min(get(step, key, j), j)
    end
    (; children = kids, step)
end

"""
    _track_class_mask(m, p, memb, df, path, cache) -> BitVector

A "mostly <child>" population's own cells (`recompute!` ∩ its parent): every cell whose track's class
among the parent's sub-populations is `p.track_class_of` — `track_class_table` over the evaluated
sub-populations (`memb`) and the table's `track_id`, with the parent's stored threshold, at the level
that child sits on (`_class_level_for`). The classes are worked out once per parent and level per
evaluation (`cache`). No `track_id` column, or a
sub-population that is gone, is no members and a warning, as a missing gate column or boolean term.
"""
function _track_class_mask(m::PopulationTree, p, memb::Dict{String,BitVector}, df, path::AbstractString,
                           cache::Dict{String,Dict{String,Set{Int}}})::BitVector
    n = nrow(df)
    "track_id" in names(df) || return _missing_col_mask(n, path, "track_id")
    want = String(p.track_class_of)
    has_pop(m, want) || return _missing_ref_mask(n, path, want)
    tid = df.track_id
    s = track_class_settings(get(m.pops, p.parent, nothing))
    lv = _class_level_for(m, p.parent, want, s.level)
    lv === nothing && return _missing_ref_mask(n, path, want)        # no longer one of the parent's sub-populations
    classes = get!(cache, "$(p.parent)@$lv") do
        kids = track_class_children(m, p.parent; level = lv)
        rows = [i for i in 1:n if is_track_id(tid[i])]
        ids = Int[Int(tid[i]) for i in rows]
        pm = get(memb, p.parent, trues(n))
        in_par = Set(ids[k] for (k, i) in enumerate(rows) if pm[i])     # the parent's tracks: any cell
        keep = rows[[t in in_par for t in ids]]
        members = [haskey(memb, k) ? memb[k][keep] : falses(length(keep)) for k in kids]
        tab = track_class_table(Int[Int(tid[i]) for i in keep], members, kids; threshold = s.threshold)
        Dict(c => Set(tab.track_id[tab.class .== c]) for c in kids)
    end
    tracks = classes[want]
    BitVector(is_track_id(t) && Int(t) in tracks for t in tid)
end

# The level a "mostly <child>" pop reads: the parent's stored level when `child` is a sub-population
# there, else the first level that has it — so changing the ribbon's level does not empty the pops made
# at another one. `nothing` when no level has it (moved out from under the parent).
function _class_level_for(m::PopulationTree, parent::AbstractString, child::AbstractString, stored::Integer)
    child in track_class_children(m, parent; level = stored) && return stored
    for l in 1:track_class_max_level(m, parent)
        child in track_class_children(m, parent; level = l) && return l
    end
    nothing
end

"""Name of the "mostly <child>" population for sub-population `child`."""
track_class_pop_name(child::AbstractString) = "mostly " * pop_name(child)

# ── Population fractions as track features (Cluster tracks' "Populations" group) ───────────────────
# A feature token `popfrac:<flow pop path>` = the share of a track's cells in that population, over
# every cell of the track (the class's denominator). The shares of a population's sub-populations sum
# to at most 1 per track (exactly 1 when they tile it), so together they carry one redundant column —
# kept, as a clustering on cell fractions would; docs/POPULATION.md → *Track class*.

const POP_FRACTION_PREFIX = "popfrac:"
is_pop_fraction(col::AbstractString) = startswith(col, POP_FRACTION_PREFIX)
pop_fraction_token(path::AbstractString) = POP_FRACTION_PREFIX * String(path)
pop_fraction_path(token::AbstractString) = String(chopprefix(token, POP_FRACTION_PREFIX))
# a feature label for each token — its pop's display label among the picked ones (`pop_display_labels`:
# the leaf name, climbing the path where two picked pops share it) + " share" — stored with the run
function pop_fraction_labels(tokens)::Dict{String,String}
    lab = pop_display_labels([pop_fraction_path(t) for t in tokens])
    Dict{String,String}(t => lab[pop_fraction_path(t)] * " share" for t in tokens)
end

"""The `popfrac:` tokens a Cluster tracks run on segmentation `vn` can pick: one per stored flow pop."""
function track_pop_fraction_options(img::CciaImage, vn::AbstractString)::Vector{String}
    is_tracked(img; value_name = vn) || return String[]
    m = load_pop_tree(img; value_name = vn, pop_type = "flow")
    String[pop_fraction_token(p) for p in m.order if !m.pops[p].transient]
end

"""
    track_pop_fractions(img; value_name, pop) -> Union{Nothing, Dict{track_id => share}}

Each track's share of cells in flow population `pop` (cells in it / all the track's cells — the
`track_class_table` fraction with `pop` as the one child). A track with no cell in it reads 0.
`nothing` when the image lacks `pop`, so a caller can tell "not there" from "0 %". Untracked → empty.
"""
function track_pop_fractions(img::CciaImage; value_name::Union{AbstractString,Nothing} = nothing,
                             pop::AbstractString)::Union{Nothing,Dict{Int,Float64}}
    vn = resolve_value_name(img, value_name)
    has_pop(load_pop_tree(img; value_name = vn, pop_type = "flow"), pop) || return nothing
    is_tracked(img; value_name = vn) || return Dict{Int,Float64}()
    track_pop_fractions(pop_df(img, "flow", [ROOT, String(pop)]; value_name = vn, pop_cols = ["track_id"],
                               unique_labels = false), pop)
end

# The shares from the cell table itself: one row per (cell, population) — `pop` = ROOT for every cell,
# `pop` = `pop` for those in it — with `label` and `track_id`, as `pop_df(…; unique_labels = false)`.
function track_pop_fractions(df::AbstractDataFrame, pop::AbstractString)::Dict{Int,Float64}
    nrow(df) == 0 && return Dict{Int,Float64}()
    in_pop = Set(df.label[df.pop .== String(pop)])
    rows = [i for i in 1:nrow(df) if df.pop[i] == ROOT && is_track_id(df.track_id[i])]
    tab = track_class_table(Int[Int(df.track_id[i]) for i in rows], [BitVector(df.label[i] in in_pop for i in rows)],
                            [String(pop)])
    Dict(zip(tab.track_id, tab[!, "frac.$pop"]))
end

"""
    track_pop_fraction_column(img, vn, token, track_ids) -> Union{Nothing, Vector{Float64}}

The `popfrac:<path>` column for these tracks of one segmentation — `nothing` when the image lacks the
population. `_pop_df_tracks` (plots, the cluster heatmap), the behaviour cards and Cluster tracks read it.
"""
function track_pop_fraction_column(img::CciaImage, vn::AbstractString, token::AbstractString, track_ids)
    fr = track_pop_fractions(img; value_name = vn, pop = pop_fraction_path(token))
    fr === nothing ? nothing : Float64[get(fr, Int(t), NaN) for t in track_ids]
end

"""
    add_pop_fraction_cols!(tab, img, vn, cols; key = :label) -> tab

Add a `popfrac:<path>` column to a per-track table of one segmentation (track id in column `key`) for
each such token in `cols` — NaN where the image lacks the population. The shares live in no table, so
every per-track read that names one calls this: both track `pop_df` paths (the cluster heatmap, track
plots) and the behaviour cards' pooled features.
"""
function add_pop_fraction_cols!(tab, img::CciaImage, vn::AbstractString, cols; key = :label)
    for tok in String.(collect(cols))
        is_pop_fraction(tok) || continue
        tab[!, tok] = something(track_pop_fraction_column(img, vn, tok, tab[!, key]), fill(NaN, nrow(tab)))
    end
    tab
end

"""
    add_track_pop_fractions!(df, imgs, tokens) -> Vector{String}

One column per `popfrac:<path>` token on a pooled per-track frame (`uID`, `value_name`, `label` =
track id). Returns the problems — each `uid/segmentation` that has no such population: its share
would be missing, and the clustering would read it as 0 %, so the caller refuses the run.
"""
function add_track_pop_fractions!(df, imgs, tokens)::Vector{String}
    by_uid = Dict(img.uid => img for img in imgs)
    problems = String[]
    for tok in tokens
        col = fill(NaN, nrow(df))
        for g in groupby(df, [:uID, :value_name]; sort = false)
            uid, vn = string(first(g.uID)), string(first(g.value_name))
            img = get(by_uid, uid, nothing)
            v = img === nothing ? nothing : track_pop_fraction_column(img, vn, tok, g.label)
            v === nothing && (push!(problems, "$uid/$vn has no $(pop_fraction_path(tok))"); continue)
            col[parentindices(g)[1]] = v
        end
        df[!, tok] = col
    end
    problems
end

"""
    pop_fraction_record(df, uid, vn, tokens) -> Union{Nothing, Dict}

What a Cluster tracks run saves of the shares it clustered on, for one segmentation of its pooled
frame (`uID`, `value_name`, `label` = track id): the tracks' ids and each token's shares in that
order, NaN as null. `nothing` without share features. Read back by `run_pop_fractions`.
"""
function pop_fraction_record(df, uid::AbstractString, vn::AbstractString, tokens)
    isempty(tokens) && return nothing
    # each column once, never `df[i, name]` per row
    cu = df.uID; cv = df.value_name; cl = df.label
    rows = [i for i in eachindex(cu) if string(cu[i]) == uid && string(cv[i]) == vn]
    share(v) = (v isa Real && isfinite(v)) ? Float64(v) : nothing
    Dict{String,Any}("trackIds" => Int[Int(cl[i]) for i in rows],
                     "shares" => Dict{String,Any}(String(t) => (c = df[!, t]; Any[share(c[i]) for i in rows])
                                                  for t in tokens))
end

"""
    freeze_run_pop_fractions!(df, imgs, suffix; pop_type = nothing) -> Bool

Swap each `popfrac:` column of a track run's frame (`value_name`, `label` = track id, plus `uID` on a
set read — else every row is `imgs[1]`'s) for the shares saved when the run clustered
(`run_pop_fractions`): a heatmap describes the clusters by the numbers they were built on, not by the
current gates. The run is each row's cluster population's own (`cluster_pop_suffix`, with `pop_type`
and a `pop` column — a board can show pops of several runs), else `suffix`. A group read from a save
takes every value from it — NaN for a track the run left out — so no series mixes two gate states.
Returns whether a saved share differs from today's — a gate changed since the run, which only
re-running the clustering brings the clusters up to. A run that saved none keeps today's values.
"""
function freeze_run_pop_fractions!(df, imgs, suffix; pop_type = nothing)::Bool
    toks = filter(is_pop_fraction, names(df))
    (isempty(toks) || nrow(df) == 0 || isempty(imgs)) && return false
    by_uid = Dict(img.uid => img for img in imgs)
    set_read = "uID" in names(df)
    per_pop = pop_type !== nothing && "pop" in names(df)
    keys_ = vcat(set_read ? [:uID] : Symbol[], [:value_name], per_pop ? [:pop] : Symbol[])
    trees = Dict{Tuple{String,String},PopulationTree}()
    changed = false
    for g in groupby(df, keys_; sort = false)
        img = set_read ? get(by_uid, string(first(g.uID)), nothing) : first(imgs)
        img === nothing && continue
        vn = string(first(g.value_name))
        run = suffix
        if per_pop
            m = get!(() -> load_pop_tree(img; value_name = vn, pop_type = pop_type), trees, (img.uid, vn))
            path = string(first(g.pop))
            own = has_pop(m, path) ? cluster_pop_suffix(m.pops[path]) : nothing
            own === nothing || (run = own)
        end
        run === nothing && continue
        saved = run_pop_fractions(img_track_props_path(img, vn), String(run))
        saved === nothing && continue
        for t in toks
            s = get(saved, t, nothing)
            s === nothing && continue
            col = g[!, t]                                   # a view: writes land in `df`
            for (j, tid) in enumerate(g.label)
                v = get(s, Int(tid), nothing)
                live = col[j] isa Real ? Float64(col[j]) : NaN
                v === nothing || (changed |= !(isnan(v) && isnan(live)) && !isapprox(v, live; atol = 1e-9))
                col[j] = something(v, NaN)                  # not in the run: no clustered-on share
            end
        end
    end
    changed
end
