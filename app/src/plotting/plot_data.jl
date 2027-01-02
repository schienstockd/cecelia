# ── Summary-plot data aggregation ────────────────────────────────────────────────
#
# Server-side aggregation for the analysis-plot canvas (docs/UI.md plotting canvas). Vue's
# Vega-Lite panels render *summaries* — histogram bins, frequency counts — never raw cell arrays,
# so payloads stay tiny regardless of N (the big point clouds stay on regl-scatterplot). All data
# flows through the unified `pop_df` accessor, so a summary plot pools across populations and
# segmentations exactly like everything else (e.g. compare `live.track.speed` of A/B/C on one
# histogram), and `granularity=:track` gives the one-point-per-track view.
#
# Each requested population is one SERIES (its path encodes the value_name; the frontend colours it
# by the population's manager colour). Aggregation is pure over the `pop_df` frame and headless-
# testable — the API route (`/api/plot_data`) is a thin wrapper.

using DataFrames: DataFrame, nrow, groupby, propertynames, rename!
using Statistics: mean, median, std, quantile

# `_hist_edges` / `_hist_counts` (equal-width binning) live in gating/density.jl, beside the other
# binning they share a bin rule with; so do the category keys (`_catkey`, `_sort_cats`,
# `_ordered_cats`) — the track plots in tracking/ use them too.

# Split a pop_df frame into one series per distinct group; the series axis is category-sorted via
# `_sort_cats` on the primary image key (attribute value when `attr_map` is set, else uID) so
# multi-attribute crosses like "Treatment.Mouse" read by category rather than image-import order.
# The group key
# is `(value_name, pop)` — plus `uID` when `by_image=true` and a `uID` column is present (set-level
# pooling), so each image becomes its own series for cross-image comparison; with `by_image=false`
# the images are pooled (uID ignored). `pop_df` stores the pop PATH (e.g. "/_tracked") and the
# value_name SEPARATELY, so pooled requests share the path and differ only by value_name — hence the
# pair key. The series id is rebuilt in the manager's prefixed form (value_name + path → "B/_tracked").
#
# `group_col` adds a GENERIC categorical sub-axis: each (uid, vn, pop) is split again by the distinct
# levels of that column, and the level lands in the `grp` field. This ports the old behaviour
# "hmmPlotParams" (a measure split by HMM state) but is column-agnostic — any categorical obs column
# (state, transitions, generation, a cluster id, …) works. Rows where `group_col` is missing/NaN are
# dropped (mirrors R `drop_na`). Returns NamedTuples `(uid, vn, sid, grp, sub)`; `uid`/`grp` are ""
# when not grouping by image / not group-splitting.
# `attr_map` (uID → attribute value, e.g. "Treatment") groups cross-image series by that ATTRIBUTE
# instead of by image: each image's uID is mapped to its attribute value, so images sharing a value
# pool into one series labelled by the value (the "compare by attribute" scope). Images with no value
# fall back to their uID. Pure relabelling of the image key — per-track aggregation (done upstream in
# `pop_df`) is unaffected. `nothing` → group by image as before.
function _series_groups(df::DataFrame; by_image::Bool=false,
                        group_col::Union{Nothing,AbstractString}=nothing,
                        collapse::Bool=false,
                        attr_map::Union{Nothing,AbstractDict}=nothing,
                        pop_order=nothing, attr_order=nothing)
    out = NamedTuple[]
    (nrow(df) == 0 || !(:pop in propertynames(df))) && return out
    has_vn  = :value_name in propertynames(df)
    has_uid = by_image && (:uID in propertynames(df))
    # image key per row: the raw uID, or its attribute value when grouping by attribute.
    imgkeys = has_uid ?
        (attr_map === nothing ? String[String(u) for u in df.uID] :
         String[string(get(attr_map, String(u), String(u))) for u in df.uID]) : String[]
    gcol = (group_col !== nothing && String(group_col) in names(df)) ? String(group_col) : nothing
    # per-row group key ("" placeholder unused); `nothing` for missing/NaN rows (dropped from grouping)
    gvals = gcol === nothing ? nothing :
            Union{Nothing,String}[(ismissing(v) || (v isa Real && !isfinite(v))) ? nothing : _catkey(v)
                                  for v in df[!, gcol]]
    # COLLAPSE: pool across pop/segmentation/image — series form ONLY by the groupBy level (or a
    # single pooled series when there's no groupBy). The "no separation by population or image" view:
    # one series per groupBy level over every selected population and image (generic — any categorical).
    if collapse
        if gcol === nothing
            return [(uid="", vn="", sid="", grp="", sub=df)]
        end
        levels = String[]; seenl = Set{String}()
        for g in gvals; (g === nothing || g in seenl) || (push!(levels, g); push!(seenl, g)); end
        for lvl in _sort_cats(levels)
            push!(out, (uid="", vn="", sid="", grp=lvl, sub=df[gvals .=== lvl, :]))
        end
        return out
    end
    order = Tuple{String,String,String,String}[]; seen = Set{Tuple{String,String,String,String}}()
    for i in 1:nrow(df)
        grp = gcol === nothing ? "" : gvals[i]
        grp === nothing && continue                      # drop missing-group rows
        k = (has_uid ? imgkeys[i] : "",
             has_vn  ? String(df.value_name[i]) : "", String(df.pop[i]), grp)
        (k in seen) || (push!(order, k); push!(seen, k))
    end
    # Category-sort the series axis so composed multi-attribute keys ("WT.M1", "MerTK.M2", …) group
    # cleanly instead of reading in first-appearance-of-row order. `_sort_cats` on the primary axis
    # (imgkey — the attribute value when `attr_map` is set, else uID); then the populations in the
    # order the user picked them (`_pop_rank`), grp last. `attr_order` (the user's dragged order of the
    # attribute groups) wins over the category sort; a group it doesn't name follows, category-sorted.
    if !isempty(order)
        img_rank = Dict(k => i for (i, k) in enumerate(_ordered_cats(unique(String[t[1] for t in order]), attr_order)))
        prank = _pop_rank(pop_order)
        sort!(order, by = t -> (img_rank[t[1]], prank(t[2], t[3])..., t[4]))
    end
    for (uid, vn, pop, grp) in order
        mask = trues(nrow(df))
        has_uid && (mask .&= (imgkeys .== uid))
        has_vn  && (mask .&= (df.value_name .== vn))
        mask .&= (df.pop .== pop)
        gcol === nothing || (mask .&= (gvals .=== grp))   # === so `nothing` rows never match a level
        sid = (!isempty(vn) && startswith(pop, "/")) ? vn * pop : pop
        push!(out, (uid=uid, vn=vn, sid=sid, grp=grp, sub=df[mask, :]))
    end
    out
end

# A series' place among the populations: its index in `pop_order` — the picked `(value_name, pop)`
# targets, or bare pop paths — matched on the pair, else on the pop alone; one not picked sorts after
# every picked one, by name. `nothing` = by name (vn, pop).
function _pop_rank(pop_order)
    pair = Dict{Tuple{String,String},Int}(); bare = Dict{String,Int}()
    for (i, t) in enumerate(something(pop_order, ()))
        if t isa Tuple || t isa AbstractVector
            k = (String(t[1]), String(t[2]))
            haskey(pair, k) || (pair[k] = i)
            haskey(bare, k[2]) || (bare[k[2]] = i)
        else
            haskey(bare, String(t)) || (bare[String(t)] = i)
        end
    end
    (vn, pop) -> (get(pair, (vn, pop), get(bare, pop, typemax(Int))), vn, pop)
end

# The one temporal column — `label_props` refuses any other name (`_check_centroid_names`).
const _TIME_COL = "centroid_t"

# COMPLETE CASES over time (the per-frame twin of `_population_metric_frame`'s completion): within
# each (image, segmentation), every plotted pop gets a series for every frame ANY of them occupies, so
# a frame where a pop has no cells is a 0 rather than a gap the trend line silently bridges. No-op
# unless the split is the time column. Rendering sorts by frame, so the filled series are appended.
function _complete_time_groups(groups::AbstractVector, group_col)
    (group_col == _TIME_COL && !isempty(groups)) || return groups
    frames = Dict{Tuple{String,String},Set{String}}()
    pops   = Dict{Tuple{String,String},Vector{String}}()
    have   = Set{NTuple{4,String}}()
    tmpl   = Dict{Tuple{String,String,String},Any}()
    for g in groups
        k = (g.uid, g.vn)
        push!(get!(frames, k, Set{String}()), g.grp)
        ps = get!(pops, k, String[]); g.sid in ps || push!(ps, g.sid)
        push!(have, (g.uid, g.vn, g.sid, g.grp))
        haskey(tmpl, (g.uid, g.vn, g.sid)) || (tmpl[(g.uid, g.vn, g.sid)] = g.sub[1:0, :])
    end
    out = collect(groups)
    for (k, ps) in pops, sid in ps, t in _sort_cats(collect(frames[k]))
        (k[1], k[2], sid, t) in have && continue
        push!(out, (uid=k[1], vn=k[2], sid=sid, grp=t, sub=tmpl[(k[1], k[2], sid)]))
    end
    out
end

# The `count` chart's numbers, one per series group: row count, or (`normalize` :fraction/:total) its
# FRACTION of the plotted total within its own tracked population per image — keyed by (uID,
# value_name), so B and T clusters are each a share of their own cells. Split by TIME (`centroid_t`)
# is "populations over time": the denominator is then per FRAME — (uID, value_name, t) — and frames a
# plotted pop is absent from are zero-filled (`_complete_time_groups`). A categorical split keeps the
# image-wide denominator: "share within a level" would read 1.0 for a single plotted pop. Shared by
# the plotted series and the raw CSV export, so the two cannot disagree.
function _count_series(groups::AbstractVector, normalize::Symbol, group_col)
    groups = _complete_time_groups(groups, group_col)
    frac = normalize == :fraction || normalize == :total
    tkey(g) = group_col == _TIME_COL ? (g.uid, g.vn, g.grp) : (g.uid, g.vn, "")
    totals = Dict{Tuple{String,String,String},Int}()
    frac && for g in groups; k = tkey(g); totals[k] = get(totals, k, 0) + nrow(g.sub); end
    map(groups) do g
        n = nrow(g.sub); tot = get(totals, tkey(g), 0)
        (g = g, n = n, value = frac ? (tot == 0 ? 0.0 : n / tot) : Float64(n))
    end
end

# a series group's population as the raw export names it — without the value_name prefix `sid` carries
_raw_pop(g) = (!isempty(g.vn) && startswith(g.sid, g.vn * "/")) ? g.sid[ncodeunits(g.vn)+1:end] : g.sid

# finite Float64 values of a measure column
_finite(vals) = Float64[Float64(v) for v in vals if v isa Real && isfinite(v)]

# ── Between-series stats (STATS_ANNOTATIONS_PLAN.md) ─────────────────────────────
#
# Called from the applicable `_summary_agg` branches (bar / boxplot / points) when the caller
# opts in via `stats_enabled=true`. Groups the raw values by whatever `_series_groups` yielded
# for THIS chart (so the stats operate on exactly what the user sees), then delegates to
# `run_stats` and packages the result as a JSON-serialisable Dict.
#
# Label choice: prefer `grp` (the groupBy level) when set, else `sid` (segmentation+pop), else
# `uid`. Matches the chart's own series labelling.
function _stats_result_dict(r)
    Dict{String,Any}(
        "test"            => String(r.test),
        "groups"          => r.groups,
        "n"               => r.n,
        "means"           => r.means,
        "medians"         => r.medians,
        "statistic"       => r.statistic,
        "pValue"          => r.p_value,
        "significance"    => r.significance,
        "methodNote"      => r.method_note,
        # only non-empty when the user left the test on `auto` — the basis for the choice, so the UI can
        # answer "why this test?" without re-deriving the rule (see stats.jl _auto_reason)
        "autoReason"      => r.auto_reason,
        "comparisonPairs" => [Dict("a" => a, "b" => b, "pAdj" => p, "significance" => s)
                              for (a, b, p, s) in r.comparison_pairs],
        "letters"         => r.letters,
    )
end

# Compose one label per series by joining ONLY the dims that vary across the series set — same
# convention as frontend's `keyFor` (dimsOf → parts joined with " · "). Ensures a bracket can be
# matched back to the correct chart position by label. See `serverStatsLabels` in frontend/plot.ts.
#
# CRITICAL: derive the path from the SAME string the frontend receives, which is `g.sid` (== `vn *
# pop` when the raw pop starts with "/", per `_series_groups` line 113) — NOT the raw pop column in
# the subframe. The frontend runs `pathOf` on the received pop (i.e. sid), stripping the `vn/`
# prefix; we mirror that here or the two label sets desync and no bracket ever maps to a chart
# position (was the population-summary "stats does nothing" bug).
function _path_from_sid(vn::AbstractString, sid::AbstractString)::String
    if !isempty(vn) && startswith(sid, vn * "/")
        return String(chopprefix(sid, vn * "/"))   # bytes, not chars: vn may be non-ASCII
    end
    return String(sid)
end

function _stats_labels(groups)
    isempty(groups) && return String[]
    d_uid  = length(unique(String[g.uid for g in groups])) > 1
    d_seg  = length(unique(String[g.vn  for g in groups])) > 1
    d_path = length(unique(String[_path_from_sid(g.vn, g.sid) for g in groups])) > 1
    d_grp  = length(unique(String[g.grp for g in groups])) > 1
    labels = String[]
    for g in groups
        parts = String[]
        d_uid  && push!(parts, g.uid)
        d_seg  && push!(parts, g.vn)
        d_path && push!(parts, _path_from_sid(g.vn, g.sid))
        d_grp  && push!(parts, g.grp)
        push!(labels, isempty(parts) ? (isempty(g.sid) ? g.uid : g.sid) : join(parts, " · "))
    end
    labels
end

# How many distinct images a series' finite values came from: its `uID`s, or 1 for a single-image
# frame (`pop_df` on one image carries no `uID` column). Feeds `stats_qc_findings`.
function _series_n_images(sub::DataFrame, measure::AbstractString)::Int
    :uID in propertynames(sub) || return 1
    col = sub[!, measure]
    length(unique(String(sub.uID[i]) for i in eachindex(col)
                  if col[i] isa Real && isfinite(col[i]) && !isempty(String(sub.uID[i]))))
end

function _stats_from_series(groups, measure::AbstractString, test::Symbol;
                            labels::AbstractVector{<:AbstractString} = _stats_labels(groups),
                            paired::Bool = false)
    isempty(measure) && return nothing
    pairs = Pair{String,Vector{Float64}}[]
    n_images = Int[]
    units = Dict{String,Float64}[]      # per kept series: unit → its one value (`_series_units`)
    for (i, s) in enumerate(groups)
        (Symbol(measure) in propertynames(s.sub)) || continue
        vals = _finite(s.sub[!, measure])
        length(vals) < 2 && continue
        push!(pairs, labels[i] => vals)
        push!(n_images, _series_n_images(s.sub, measure))
        push!(units, _series_units(s.sub, measure))
    end
    length(pairs) < 2 && return nothing
    # how the units sit across the series (`replicate_pairing`, the design grid's and the claim check's
    # rule): reported always, so the panel offers "Paired" only where the dots do pair
    unit_sets = all(!isempty, units) ? Dict(i => collect(keys(u)) for (i, u) in enumerate(units)) : nothing
    kind, shared = unit_sets === nothing ? (:none, Set{String}()) : replicate_pairing(unit_sets)
    try
        r = if paired && kind in (:paired, :partial) && length(shared) >= 2
            us = sort!(collect(shared))
            m = [units[j][u] for u in us, j in eachindex(units)]
            pr = _stats_result_dict(run_stats_paired(String.(first.(pairs)), m; test = test))
            pr["findings"] = stats_paired_qc_findings(length(us), length(pairs),
                                                     length(reduce(union, values(unit_sets)));
                                                     test = Symbol(pr["test"]))
            pr["paired"] = true
            pr
        else
            ur = _stats_result_dict(run_stats(pairs; test=test))
            ur["findings"] = stats_qc_findings(ur["n"], n_images; test = Symbol(ur["test"]),
                                              exact = rank_tests_exact(last.(pairs)))
            # asked for paired, but the dots don't pair (cells, or no image in two groups): say so
            paired && push!(ur["findings"], qc_finding("info", "stats.not_paired"))
            ur
        end
        r["pairing"] = String(kind)
        r
    catch e
        Dict{String,Any}("error" => sprint(showerror, e), "pairing" => String(kind))
    end
end

# A series' values keyed by their unit — the `uID` of each row, which is the image, or the design's
# replicate after `_replicate_frame` — when every unit holds exactly one value (the image or replicate
# is the unit, `_image_agg_frame`). Empty when the values are cells or tracks (several per image) or
# carry no unit: then nothing pairs.
function _series_units(sub::DataFrame, measure::AbstractString)::Dict{String,Float64}
    out = Dict{String,Float64}()
    :uID in propertynames(sub) || return out
    col = sub[!, measure]
    for i in eachindex(col)
        v = col[i]
        (v isa Real && isfinite(v)) || continue
        u = String(sub.uID[i])
        (isempty(u) || haskey(out, u)) && return Dict{String,Float64}()
        out[u] = Float64(v)
    end
    out
end

# WITHIN-POPULATION stats: the series are populations × image-attribute groups, and the question is
# "do the groups differ FOR THIS population" — one test per population, never one omnibus across every
# box (that compares DAPI/A in WT with DAPI/B in KO). A `group_by` sub-axis level (an HMM state, a
# composition category) splits the same way: WT vs KO for state 1, never state 1 in WT vs state 2 in KO. Each population is its own family: its pairs are
# adjusted among themselves, as if plotted alone. The parts merge into ONE result in the renderer's
# shape — pairs only within a population (a 2-group test's omnibus becomes its pair) — with the labels
# computed over the WHOLE series set, so they match the chart's (`serverStatsLabels`). No omnibus p: it
# has no meaning across populations. Letters are each population's own compact letter display, so they
# compare within a population only — "a" in one and "a" in another say nothing about each other; the
# result carries `lettersScope = "population"` and the renderer draws each family in its series colour.
# A 2-group population gets letters from its one pair, so no population drops out of the letter view.
# One population = the plain test, unchanged. `by_level = false`: the `group_by` levels are the groups compared.
function _stats_within_pops(groups, measure::AbstractString, test::Symbol; paired::Bool = false, by_level::Bool = true)
    pkey(g) = (g.vn, g.sid, by_level ? g.grp : "")
    pk = pkey.(groups)
    keys = unique(pk)
    # one population, or series that never took the attribute (each population a single box): the
    # populations are what is compared, so the plain test across them
    (length(keys) < 2 || all(k -> count(==(k), pk) < 2, keys)) &&
        return _stats_from_series(groups, measure, test; paired = paired)
    # attribute groups hold different images, so within a population nothing pairs: a Paired request
    # runs unpaired through the same path, which says so (`stats.not_paired`)
    labels = _stats_labels(groups)
    parts = Dict{String,Any}[]
    for k in keys
        idx = findall(g -> pkey(g) == k, groups)
        r = _stats_from_series(groups[idx], measure, test; labels = labels[idx], paired = paired)
        (r === nothing || haskey(r, "error")) && continue
        push!(parts, r)
    end
    isempty(parts) && return nothing
    # only one population could be tested: still its own family, so nothing pairs across to the others
    length(parts) == 1 && return by_level ? only(parts) : merge(only(parts), Dict{String,Any}("lettersScope" => "population"))
    pairs = Dict{String,Any}[]
    letters = String[]
    for r in parts
        ps = r["comparisonPairs"]
        if isempty(ps) && length(r["groups"]) == 2
            g1, g2 = r["groups"]
            push!(pairs, Dict{String,Any}("a" => g1, "b" => g2,
                                          "pAdj" => r["pValue"], "significance" => r["significance"]))
            append!(letters, _cld_letters(String[g1, g2], [(g1, g2, Float64(r["pValue"]), r["significance"])]))
        else
            append!(pairs, ps)
            append!(letters, r["letters"])
        end
    end
    tests = unique(String[r["test"] for r in parts])
    groups_out = reduce(vcat, [r["groups"] for r in parts])
    # the levels of one population can hold the same units, where attribute groups never do
    kinds = unique(String[r["pairing"] for r in parts])
    how = by_level ? Dict{String,Any}() : Dict{String,Any}("pairing" => length(kinds) == 1 ? only(kinds) : "partial",
                                                           "paired" => all(r -> get(r, "paired", false), parts))
    merge(how, Dict{String,Any}(
        "test"            => length(tests) == 1 ? only(tests) : join(tests, "+"),
        "groups"          => groups_out,
        "n"               => reduce(vcat, [r["n"] for r in parts]),
        "means"           => reduce(vcat, [r["means"] for r in parts]),
        "medians"         => reduce(vcat, [r["medians"] for r in parts]),
        "statistic"       => NaN,
        "pValue"          => NaN,
        "significance"    => "",
        "methodNote"      => join(unique(String[r["methodNote"] for r in parts]), "; ") *
                             (length(unique(last.(keys))) > 1 ? ", within each population and level" :
                                                                ", within each population"),
        "autoReason"      => join(unique(filter(!isempty, String[r["autoReason"] for r in parts])), "; "),
        "comparisonPairs" => pairs,
        "letters"         => letters,
        "lettersScope"    => "population",
        "findings"        => _merge_part_findings(reduce(vcat, [r["findings"] for r in parts])),
    ))
end

# One finding per code across the per-population parts: each part's copy carries its own counts in
# `detail`, so plain `unique` kept one "counts each cell as a replicate" per population. For the
# replicate floor the binding one is kept (highest `minP` — the population whose brackets can't
# reach alpha by the widest margin); otherwise the first.
function _merge_part_findings(fs::AbstractVector)
    out = Dict{String,Any}[]
    for f in fs
        i = findfirst(g -> g["code"] == f["code"], out)
        if i === nothing
            push!(out, f)
        elseif get(get(f, "detail", Dict()), "minP", -Inf) > get(get(out[i], "detail", Dict()), "minP", -Inf)
            out[i] = f
        end
    end
    out
end

# Evenly-strided downsample to ≤ cap values (keeps the distribution shape; deterministic, so it is
# test-stable and resume-safe — no RNG). Used for raw-point overlays (boxplot/violin) + strip charts,
# so payloads stay bounded regardless of N (docs/PLOTS.md §6.2).
function _downsample(vals::Vector{Float64}, cap::Int)::Vector{Float64}
    n = length(vals)
    (n <= cap || cap <= 0) && return vals
    vals[_downsample_keep(n, cap)]
end

# Same stride, but keeps a parallel id vector aligned so a downsampled point still knows which
# track/cell it came from. Used by point-source linked brushing (LINKED_BRUSHING_PLAN.md
# Option B) on strip/violin/boxplot jitter — a click on the dot needs the identity, not the
# value. Called AFTER the paired sort so the stride still samples across the distribution.
function _downsample_pairs(vals::Vector{Float64}, ids::Vector{Int},
                           cap::Int)::Tuple{Vector{Float64}, Vector{Int}}
    n = length(vals)
    (n <= cap || cap <= 0) && return (vals, ids)
    keep = _downsample_keep(n, cap)
    (vals[keep], ids[keep])
end

# Triples variant: also keeps a per-row uID aligned with (val, id). Needed for cross-image
# POOLED plots — track_id/label are per-(image, vn) numeric spaces, so `track_id=5` in image A
# and image B are different tracks. Without a per-dot uID the frontend collapses every dot to
# a single fake uid and the brush picks up numeric collisions across every image. See
# LINKED_BRUSHING_PLAN.md follow-up "cross-image pooled plots need per-dot uids".
function _downsample_triples(vals::Vector{Float64}, ids::Vector{Int}, uids::Vector{String},
                             cap::Int)::Tuple{Vector{Float64}, Vector{Int}, Vector{String}}
    n = length(vals)
    (n <= cap || cap <= 0) && return (vals, ids, uids)
    keep = _downsample_keep(n, cap)
    (vals[keep], ids[keep], uids[keep])
end

# Drop rows where the measure or the id is missing/non-finite/non-positive — mirrors `_finite`
# but preserves the (value, id) pairing so a later sort/downsample doesn't shear them apart.
function _finite_pairs(vs::AbstractVector, ids::AbstractVector)::Tuple{Vector{Float64}, Vector{Int}}
    fv = Float64[]; fi = Int[]
    n = min(length(vs), length(ids))
    for k in 1:n
        v = vs[k]; i = ids[k]
        (ismissing(v) || !(v isa Real) || !isfinite(v)) && continue
        (ismissing(i) || i <= 0) && continue
        push!(fv, Float64(v)); push!(fi, Int(i))
    end
    fv, fi
end

# Triples variant of `_finite_pairs` — same drop rules, plus a per-row uID kept in step. A
# missing/empty uID is kept as `""` (the caller may fill from the panel's fallback, but the
# missing-uID case is only expected for single-image responses where the whole series shares
# one uid already).
function _finite_triples(vs::AbstractVector, ids::AbstractVector,
                         uids::AbstractVector)::Tuple{Vector{Float64}, Vector{Int}, Vector{String}}
    fv = Float64[]; fi = Int[]; fu = String[]
    n = min(length(vs), length(ids), length(uids))
    for k in 1:n
        v = vs[k]; i = ids[k]; u = uids[k]
        (ismissing(v) || !(v isa Real) || !isfinite(v)) && continue
        (ismissing(i) || i <= 0) && continue
        push!(fv, Float64(v)); push!(fi, Int(i))
        push!(fu, ismissing(u) ? "" : String(u))
    end
    fv, fi, fu
end

# One place that emits the per-dot (value, id, uid) triples for point-source linked brushing —
# used by boxplot's jitter overlay AND strip/violin's raw-point payload. Returns
# (pts, pids, puids, has_id, has_uid). `has_uid` is true only for the POOLED cross-image case
# (`g.uid == ""` + row-level `:uID` on the sub). Keeping this in one function is the fix for
# the class of bug where two branches drift and one collapses per-dot uid → the panel fallback,
# which is what caused the boxplot bleed before commit cad78b0a.
function _emit_points_with_identity(g, m::AbstractString, id_col::Symbol,
                                    max_points::Int)::Tuple{Vector{Float64}, Vector{Int}, Vector{String}, Bool, Bool}
    if !(id_col in propertynames(g.sub))
        return (Float64[], Int[], String[], false, false)
    end
    if isempty(g.uid) && (:uID in propertynames(g.sub))
        fv, fi, fu = _finite_triples(g.sub[!, m], g.sub[!, id_col], g.sub[!, :uID])
        perm = sortperm(fv)
        pts, pids, puids = _downsample_triples(fv[perm], fi[perm], fu[perm], max_points)
        return (pts, pids, puids, true, true)
    end
    fv, fi = _finite_pairs(g.sub[!, m], g.sub[!, id_col])
    perm = sortperm(fv)
    pts, pids = _downsample_pairs(fv[perm], fi[perm], max_points)
    return (pts, pids, String[], true, false)
end

# `_var_measure_set` — which plotted measures are `var` columns (always numeric) — lives in
# label_props.jl, beside the channel-name rule it uses; tracking reads it too.

# The columns `_summary_agg` must never sniff as categorical: the `var` columns, and — on a track-grained
# plot — a measure `track_props` BUILDS (a named aggregate `{base}.sum`, a category share
# `clusters.x.1`). Those are quantities by construction, while `_is_categorical_col` calls a share a code
# set by its `clusters.` name and a short-track `.sum` of a 0/1 flag one by its few integer levels — the
# panel then narrowed the chart list or switched to composition. The same `built` rule as the track
# colour (`_track_colour_reads`).
function _plot_quantity_set(imgs::AbstractVector{<:CciaImage}, value_name, measure,
                            granularity::Symbol; pop_type = nothing)::Set{String}
    (pop_type !== nothing && is_branch_grained(pop_type)) && return _branch_channel_set(imgs, value_name)
    s = _var_measure_set(imgs, value_name)
    (granularity == :track && measure !== nothing && !isempty(imgs)) || return s
    # ANY image that builds it: the column is a quantity wherever it exists, and the first image may lack
    # the base (a run whose `partOf` covered only some of the plotted images)
    built = any(imgs) do img
        try
            !isempty(track_aggregate_measures(img, resolve_value_name(img, value_name), [String(measure)]))
        catch
            false
        end
    end
    built && push!(s, String(measure))
    s
end
_plot_quantity_set(img::CciaImage, value_name, measure, granularity::Symbol; pop_type = nothing) =
    _plot_quantity_set([img], value_name, measure, granularity; pop_type)
# a plot of picked (segmentation, population) pairs: over every segmentation picked
_targets_quantity_set(imgs, targets, measure, granularity::Symbol; pop_type = nothing)::Set{String} =
    reduce(union!, (_plot_quantity_set(imgs, vn, measure, granularity; pop_type) for vn in unique(first.(targets))); init = Set{String}())

# The branch tables' intensity columns, raw and by name. Not every `var` column as for cells: the skeleton
# table keeps codes (`branch-type`) in `var` too, and those plot as categories.
function _branch_channel_set(imgs, value_name)::Set{String}
    s = Set{String}()
    for (img, vn) in _branch_segments(imgs, value_name)
        lp = branch_props(img, vn)
        raw = channel_columns(lp)
        union!(s, raw, canonical_channel_columns(raw, lp.channel_names;
                                                 shadow = vcat(col_names(lp), col_names(lp; data_type = :obs))))
    end
    s
end

# `(image, skeleton)` for the images that have this skeleton's branch table. Without a value_name, the
# image's first skeleton: the active CELL segmentation usually has none.
function _branch_segments(imgs, value_name)
    segs = Tuple{CciaImage,String}[]
    for img in imgs
        have = img_branch_value_names(img)
        vn = value_name === nothing ? get(have, 1, nothing) : String(value_name)
        vn in have && push!(segs, (img, vn))
    end
    segs
end

# The plotted measure with an intensity column as its channel NAME — what `pop_df` hands back (it renames
# intensity columns), so a raw request (`mean_intensity_3`: a notebook, a saved panel) finds its column, and
# on a multi-image plot each image reads the marker by name rather than by an index that may differ. A
# channel an image lacks or holds twice throws, the same message a heatmap row gives.
_named_measure(imgs, value_name, measure; kwargs...) =
    measure === nothing ? nothing : only(_named_plot_cols(imgs, value_name, [String(measure)]; kwargs...))

# POPULATION SUMMARY backbone: collapse a cell/track pop_df to ONE ROW PER (value_name, pop, uID),
# whose value is the population's COUNT — or, when `normalize`, its FRACTION of that image's plotted
# total (across the plotted pops; pooled over the whole set when there's no uID). Feeding these
# per-image rows to the normal distribution builders (boxplot/violin/strip/bar) makes each IMAGE a
# data point grouped by pop → within-pop variability + between-pop comparison (R popsSummary port).
const _POP_METRIC_COL = "__pop_metric"
function _population_metric_frame(df::DataFrame; normalize::Symbol=:none,
                                  col::AbstractString=_POP_METRIC_COL)::DataFrame
    has_uid = :uID in propertynames(df); has_vn = :value_name in propertynames(df)
    vn  = has_vn  ? String.(df.value_name) : fill("", nrow(df))
    pop = String.(df.pop)
    uid = has_uid ? String.(df.uID) : fill("", nrow(df))
    # count per (value_name, pop, uID), tracking first-appearance order of pops/images per segmentation.
    cnt = Dict{Tuple{String,String,String},Int}()
    vn_order = String[]; seen_vn = Set{String}()
    pop_order = Dict{String,Vector{String}}(); uid_order = Dict{String,Vector{String}}()
    for i in 1:nrow(df)
        v = vn[i]; p = pop[i]; u = uid[i]
        cnt[(v, p, u)] = get(cnt, (v, p, u), 0) + 1
        if !(v in seen_vn); push!(vn_order, v); push!(seen_vn, v); pop_order[v] = String[]; uid_order[v] = String[]; end
        p in pop_order[v] || push!(pop_order[v], p)
        u in uid_order[v] || push!(uid_order[v], u)
    end
    # COMPLETE CASES (R tidyr::complete / expand.grid): within each segmentation (value_name), every
    # population seen in ANY image gets a row for EVERY image that has that segmentation — a missing
    # (pop, image) is a genuine 0, not absent data. Without this, the boxplot/strip of a cluster's
    # per-image count/proportion silently DROPS the images lacking that cluster, biasing the
    # distribution (n too small, median/mean shifted up). Universe is derived per value_name (pops seen
    # under vn × images seen under vn), so we never fabricate a 0 for an image not segmented for that vn.
    order = Tuple{String,String,String}[]
    for v in vn_order, p in pop_order[v], u in uid_order[v]
        k = (v, p, u); haskey(cnt, k) || (cnt[k] = 0); push!(order, k)
    end
    # proportion denominator = the tracked population's total per image → keyed by (uID, value_name),
    # so clusters within B and within T are each normalised to their OWN population (not pooled B+T).
    frac = normalize in (:fraction, :total)
    tot = Dict{Tuple{String,String},Int}()   # (uid, vn) → total
    frac && for (k, n) in cnt; tk = (k[3], k[1]); tot[tk] = get(tot, tk, 0) + n; end
    vns = String[]; pops = String[]; uids = String[]; vals = Float64[]
    for k in order
        n = cnt[k]; push!(vns, k[1]); push!(pops, k[2]); push!(uids, k[3])
        d = frac ? get(tot, (k[3], k[1]), 0) : 0
        push!(vals, frac ? (d == 0 ? 0.0 : n / d) : Float64(n))
    end
    DataFrame("value_name" => vns, "pop" => pops, "uID" => uids, String(col) => vals)
end

# COMPOSITION per image: a CATEGORICAL measure on a distribution chart (box/violin/strip/bar) — each
# image becomes one point per (population, category) whose value is the FRACTION of that population's
# objects in that image in that category ("what fraction of the OTI tracks is Directed, per mouse?").
# The population summary's per-image idea with a category axis added. COMPLETE CASES, as there: within a
# segmentation, every category seen anywhere gets a row for every (population, image) that has objects,
# so an image with no Directed tracks is a 0, not a missing dot (which would bias the box upward). A
# (population, image) with no categorised object has no denominator and gives no rows. The category
# lands in the `cat` column, for `_series_groups` to split by.
#
# "Seen anywhere" is within a SCOPE — per row, `scope` (default: its segmentation). A cluster column
# across images of different clustering runs is scoped by run (`_composition_scope`): an image whose run
# has no "Directed" gives no Directed point rather than a false 0, since two runs' categories are not one
# set. A unit pooling several scopes ("pool populations") takes the union of their categories.
function _composition_frame(df::DataFrame, cat::AbstractString; col::AbstractString="proportion",
                            scope::Union{Nothing,AbstractVector}=nothing)::DataFrame
    has_uid = :uID in propertynames(df); has_vn = :value_name in propertynames(df)
    vn  = has_vn  ? String.(df.value_name) : fill("", nrow(df))
    uid = has_uid ? String.(df.uID) : fill("", nrow(df))
    pop = String.(df.pop)
    sc  = scope === nothing ? vn : String.(scope)
    cnt = Dict{NTuple{4,String},Int}(); tot = Dict{NTuple{3,String},Int}()
    units = NTuple{3,String}[]; levels = Dict{String,Vector{String}}()   # scope → categories
    uscopes = Dict{NTuple{3,String},Vector{String}}()                    # unit → its scopes
    for (i, v) in enumerate(df[!, cat])
        (ismissing(v) || (v isa Real && !isfinite(v))) && continue
        k = _catkey(v); u = (vn[i], pop[i], uid[i])
        haskey(tot, u) || push!(units, u)
        tot[u] = get(tot, u, 0) + 1
        cnt[(u..., k)] = get(cnt, (u..., k), 0) + 1
        lv = get!(levels, sc[i], String[]); k in lv || push!(lv, k)
        us = get!(uscopes, u, String[]); sc[i] in us || push!(us, sc[i])
    end
    vns = String[]; pops = String[]; uids = String[]; ks = String[]; vals = Float64[]
    for u in units, k in _sort_cats(unique(reduce(vcat, (levels[s] for s in uscopes[u]); init = String[])))
        push!(vns, u[1]); push!(pops, u[2]); push!(uids, u[3]); push!(ks, k)
        push!(vals, get(cnt, (u..., k), 0) / tot[u])
    end
    DataFrame("value_name" => vns, "pop" => pops, "uID" => uids, String(cat) => ks, String(col) => vals)
end

# Each row's composition scope: its clustering run (`level_runs[(uID, value_name)]`, the run ids
# `_cluster_category_names` resolved) where one is known, else its segmentation.
function _composition_scope(df::DataFrame, level_runs)
    vn  = :value_name in propertynames(df) ? String.(df.value_name) : fill("", nrow(df))
    level_runs === nothing && return vn
    uid = :uID in propertynames(df) ? String.(df.uID) : fill("", nrow(df))
    String[get(level_runs, (uid[i], vn[i]), vn[i]) for i in 1:nrow(df)]
end

# IMAGE as the statistical unit: collapse each image to ONE datapoint per series — the MEAN, MEDIAN or
# SUM (the image's TOTAL, e.g. the summed area of its specks; per `agg`) of `measure` within each (value_name, pop, uID[, group-level]) group. Feeding these
# per-image summaries to the distribution builders (boxplot/strip/bar) makes each IMAGE a data point
# (n = #images) instead of each cell/track — "each dot is an image", the pseudoreplication-safe view
# where the image is the unit (biologists' n = animals/images, not cells). Rows with a missing/non-finite
# measure (or group level) are dropped. `group_col` is preserved so the caller can still split the
# resulting points by that level. `uID` absent (single image) → one row per (value_name, pop[, group]).
# Mirrors `_population_metric_frame`.
function _image_agg_frame(df::DataFrame, measure::AbstractString;
                          group_col::Union{Nothing,AbstractString}=nothing, agg::Symbol=:mean)::DataFrame
    m = String(measure)
    (nrow(df) == 0 || !(m in names(df))) && return DataFrame()
    reduce_fn = agg == :median ? median : agg == :sum ? sum : mean
    has_uid = :uID in propertynames(df); has_vn = :value_name in propertynames(df)
    gcol = (group_col !== nothing && String(group_col) in names(df)) ? String(group_col) : nothing
    acc = Dict{NTuple{4,String},Vector{Float64}}(); order = NTuple{4,String}[]
    # each column looked up ONCE, never `df[i, name]` / `df.name[i]` per cell
    cm = df[!, m]; cg = gcol === nothing ? nothing : df[!, gcol]
    cvn = has_vn ? df.value_name : nothing; cpop = df.pop; cuid = has_uid ? df.uID : nothing
    for i in 1:nrow(df)
        v = cm[i]
        (ismissing(v) || !(v isa Real) || !isfinite(v)) && continue
        g = ""
        if cg !== nothing
            gv = cg[i]
            (ismissing(gv) || (gv isa Real && !isfinite(gv))) && continue
            g = _catkey(gv)
        end
        k = (cvn === nothing ? "" : String(cvn[i]), String(cpop[i]),
             cuid === nothing ? "" : String(cuid[i]), g)
        haskey(acc, k) || (acc[k] = Float64[]; push!(order, k))
        push!(acc[k], Float64(v))
    end
    vns = String[]; pops = String[]; uids = String[]; grps = String[]; vals = Float64[]
    for k in order
        push!(vns, k[1]); push!(pops, k[2]); push!(uids, k[3]); push!(grps, k[4]); push!(vals, reduce_fn(acc[k]))
    end
    out = DataFrame("value_name" => vns, "pop" => pops, "uID" => uids, m => vals)
    gcol === nothing || (out[!, gcol] = grps)
    out
end

# REPLICATE as the statistical unit (docs/todo/EXPERIMENT_DESIGN_PLAN.md, step 2): relabel each row's
# `uID` with its replicate from `unit_map` (the design's parents joined, `image_attr_groups`), so the
# per-image collapse (`_image_agg_frame`) becomes one value per replicate — the mean over the
# replicate's cells, as Lord et al. 2020 (SuperPlots, J Cell Biol 219(6):e202001064,
# doi:10.1083/jcb.202001064) take the replicate's mean. When grouping by an attribute, the unit key
# carries the image's group too, so a mouse imaged in two panels is a unit in each and never pools
# across groups; the returned attr_map names the new keys. An image with no replicate value stays its
# own unit. Returns `(frame, attr_map, units)`: `units` maps each new key to its replicate (the
# design's value, without the group) and the image uIDs pooled under it, in first-seen order — what a
# raw export writes instead of the key, which is no image's uID.
function _replicate_frame(df::DataFrame, unit_map::AbstractDict, attr_map)
    units = Dict{String,@NamedTuple{replicate::String, images::Vector{String}}}()
    (:uID in propertynames(df) && nrow(df) > 0) || return (df, attr_map, units)
    out = copy(df)
    am = attr_map === nothing ? nothing : Dict{String,String}(string(k) => string(v) for (k, v) in attr_map)
    keys_ = Vector{String}(undef, nrow(out))
    for i in 1:nrow(out)
        uid = String(out.uID[i])
        k, grp = _replicate_key(uid, unit_map, attr_map)
        keys_[i] = k
        grp === nothing || (am[k] = string(grp))
        if haskey(unit_map, uid)
            u = get!(units, k, (replicate = string(unit_map[uid]), images = String[]))
            uid in u.images || push!(u.images, uid)
        end
    end
    out[!, :uID] = keys_
    (out, am, units)
end

# The unit key an image's rows take when the replicate is the unit: its replicate, with its attribute
# group after it when grouping by one; an image with no replicate stays its own unit. Returns
# `(key, group)` — `group` is `nothing` unless the key carries one.
function _replicate_key(uid::AbstractString, unit_map::AbstractDict, attr_map)
    rep = get(unit_map, uid, nothing)
    rep === nothing && return (String(uid), nothing)
    grp = attr_map === nothing ? nothing : get(attr_map, uid, nothing)
    (grp === nothing ? string(rep) : string(rep, " | ", grp), grp)
end

# The images that hold some of their replicate's series but not all: a series is a population, split by the
# `group_col` level when there is one (`pooled`: the level alone). The replicate's value of each is then taken
# over different images, so a difference between images reads as one between the series (Find leads drops such
# movies: `_lead_same_movies`). Within one unit key, so a population a whole attribute group lacks flags nothing.
function _uneven_images(df::DataFrame, col::AbstractString, unit_map::AbstractDict, attr_map;
                        group_col::Union{Nothing,AbstractString}=nothing, pooled::Bool=false)::Set{String}
    out = Set{String}()
    issubset((:uID, :pop), propertynames(df)) || return out
    held = Dict{String,Dict{NTuple{3,String},Set{String}}}()   # unit → series → its images
    v = df[!, col]; pop = df.pop; uid = df.uID
    vn = :value_name in propertynames(df) ? df.value_name : nothing
    lv = group_col !== nothing && String(group_col) in names(df) ? df[!, String(group_col)] : nothing
    for i in 1:nrow(df)
        (v[i] isa Real && isfinite(v[i])) || continue
        l = lv === nothing ? "" : lv[i]
        (ismissing(l) || (l isa Real && !isfinite(l))) && continue
        u = String(uid[i])
        k = (pooled || vn === nothing ? "" : String(vn[i]), pooled ? "" : String(pop[i]), lv === nothing ? "" : _catkey(l))
        unit = get!(() -> valtype(held)(), held, first(_replicate_key(u, unit_map, attr_map)))
        push!(get!(() -> Set{String}(), unit, k), u)
    end
    for series in values(held)
        union!(out, setdiff(union(values(series)...), intersect(values(series)...)))
    end
    out
end

# PER ANOTHER POPULATION: divide each unit's value by the size of a population in that same unit —
# "specks in contact per nucleus", "contact area per nucleus". `per_counts` maps a unit key (the frame's
# `uID`: an image, or a replicate after `_replicate_frame`) to that population's count there; it may be
# drawn from another segmentation than the plotted cells. Only for values that ADD UP over a unit (a
# count, an image's sum): a mean per nucleus means nothing, and the API refuses it.
#
# COMPLETE CASES first (`fill_zero`): a unit the denominator covers but where a plotted population has no
# cells is a genuine 0 — an image with no specks touching a nucleus — not a missing dot, which would bias
# the box upward. A unit with no denominator (no nuclei, or not in `per_counts`) has no ratio and is
# dropped. Rows of a group level (`group_col`) are never zero-filled: which levels a unit lacks is not
# known here.
function _per_population_frame(df::DataFrame, col::AbstractString, per_counts::AbstractDict;
                               fill_zero::Bool = true)::DataFrame
    c = String(col)
    has_uid = :uID in propertynames(df)
    out = copy(df)
    if fill_zero && nrow(out) > 0 && issubset(names(out), ("value_name", "pop", "uID", c))
        seen = Set{Tuple{String,String,String}}()
        series = Tuple{String,String}[]
        for i in 1:nrow(out)
            v = String(out.value_name[i]); p = String(out.pop[i])
            push!(seen, (v, p, has_uid ? String(out.uID[i]) : ""))
            (v, p) in series || push!(series, (v, p))
        end
        for (v, p) in series, u in _sort_cats(collect(String, keys(per_counts)))
            (v, p, u) in seen && continue
            push!(out, Dict{String,Any}("value_name" => v, "pop" => p, "uID" => u, c => 0.0); cols = :subset)
        end
    end
    keep = falses(nrow(out)); vals = Vector{Float64}(undef, nrow(out))
    for i in 1:nrow(out)
        d = get(per_counts, has_uid ? String(out.uID[i]) : "", 0)
        x = out[i, c]
        (d > 0 && !ismissing(x) && x isa Real && isfinite(x)) || continue
        keep[i] = true; vals[i] = Float64(x) / d
    end
    out[!, c] = vals
    out[keep, :]
end

# The denominator for `_per_population_frame`: `per = (value_name, pop)`'s cell count in each image,
# keyed by uID (`""` for a single image, matching the frame), read through `pop_df` like the plotted
# populations. An image where the population is empty gets no entry, so its ratio is dropped.
function _per_counts(imgs::AbstractVector{<:CciaImage}, uids::AbstractVector, pop_type::PopTypeArg,
                     per::Tuple{<:AbstractString,<:AbstractString})::Dict{String,Int}
    out = Dict{String,Int}()
    for (img, uid) in zip(imgs, uids)
        check_request_cancelled()   # a replaced plot request stops here too (app/src/request_cancel.jl)
        n = nrow(pop_df(img, pop_type, [String(per[2])]; value_name = String(per[1]),
                        include_obs = false, expand_cluster_pops = false))
        n > 0 && (out[String(uid)] = n)
    end
    out
end
_per_counts(imgs, uids, pop_type, ::Nothing) = nothing

# Replicate keys sum the counts of their images, as the replicate's own value sums its images' cells.
function _per_counts_by_unit(per_counts::AbstractDict, unit_map::AbstractDict, attr_map)
    out = Dict{String,Int}()
    for (uid, n) in per_counts
        k = first(_replicate_key(String(uid), unit_map, attr_map))
        out[k] = get(out, k, 0) + n
    end
    out
end

_attach_per!(result::Dict{String,Any}, ::Nothing) = result
# the response names the denominator, and its measure says so — the axis title ("count per nuclei/nuc")
# and the CSV header are read from `measure`
function _attach_per!(result::Dict{String,Any}, per::Tuple)
    result["per"] = Dict{String,Any}("valueName" => String(per[1]), "pop" => String(per[2]))
    m = get(result, "measure", nothing)
    m isa AbstractString && (result["measure"] = string(m, " per ", per[1], per[2]))
    result
end

# `stale_cluster_pops` of the plotted `refs` as `result["stalePops"]`, absent when none is. `per` is read
# too: it divides them.
function _attach_stale_pops!(result::Dict{String,Any}, imgs, pop_type::PopTypeArg, refs;
                             default_vn = nothing, per = nothing, expand::Bool = false)
    all_refs = per === nothing ? refs : vcat(String[String(r) for r in refs], [string(per[1], per[2])])
    stale = stale_cluster_pops(imgs, pop_type, all_refs; default_vn, expand)
    stale === nothing || (result["stalePops"] = stale)
    result
end
_target_refs(targets) = String[string(t[1], t[2]) for t in targets]

# The SuperPlot layer (Lord et al. 2020, SuperPlots, J Cell Biol 219(6):e202001064,
# doi:10.1083/jcb.202001064): with the replicate as the unit, a dot is a replicate's mean, and the cells
# it summarises are drawn underneath, coloured by the replicate they belong to — the spread between
# cells stays visible while the test runs on the means. Per series group, its finite values sorted and
# strided down to `max_points`, each with its unit (the frame's `uID`, the replicate key after
# `_replicate_frame`). Keyed like `_superplot!` reads it.
function _superplot_values(groups, m::AbstractString, max_points::Int)
    out = Dict{NTuple{4,String},Tuple{Vector{Float64},Vector{String}}}()
    for g in groups
        (:uID in propertynames(g.sub) && m in names(g.sub)) || continue
        v = g.sub[!, m]; u = g.sub[!, :uID]
        keep = [i for i in eachindex(v) if v[i] isa Real && isfinite(v[i])]
        vals = Float64[v[i] for i in keep]; units = String[string(u[i]) for i in keep]
        perm = sortperm(vals); vals = vals[perm]; units = units[perm]
        idx = _downsample_keep(length(vals), max_points)
        vals = vals[idx]; units = units[idx]
        out[(String(g.sid), String(g.vn), String(g.uid), String(g.grp))] = (vals, units)
    end
    out
end

# Give each series its unit means with their units (`points` + `pointUnits`: an image, or the replicate)
# and, with the replicate as the unit, the cells under
# them (`cellPoints` + `cellUnits`). `groups` and `series` are parallel (the series are mapped from them).
function _superplot!(series, groups, cell_groups, m::AbstractString, max_points::Int)
    means = _superplot_values(groups, m, max_points)
    cells = _superplot_values(cell_groups, m, max_points)
    for (s, g) in zip(series, groups)
        k = (String(g.sid), String(g.vn), String(g.uid), String(g.grp))
        if haskey(means, k)
            s["points"], s["pointUnits"] = means[k]
        end
        if haskey(cells, k)
            s["cellPoints"], s["cellUnits"] = cells[k]
        end
    end
    series
end

# The units behind each series when each point is an image, a design unit or a replicate: their keys
# (the frame's `uID` after `_replicate_frame`), sorted, NOT parallel to `points`. The panel maps them to
# the design's replicate to say when the test counts more points than replicates ("9 locations from
# 3 mice" — `unitsBelowReplicate`, frontend utils/experimentDesign.ts).
function _unit_keys!(series, groups)
    for (s, g) in zip(series, groups)
        :uID in propertynames(g.sub) && (s["unitKeys"] = sort!(unique(String[string(u) for u in g.sub.uID])))
    end
    series
end

# Shared aggregation core over an already-built pop_df frame. `by_image` → one series per source
# image (cross-image comparison); else images (if any) are pooled. Used by both the single-image
# and the multi-image `plot_summary_data` methods so the chart logic lives in one place.
# ── Boolean (0/1) measures and the "% positive" readout ───────────────────────────
#
# Several of the most useful spatial questions are one question: what FRACTION of a population has a
# 0/1 property? "% of B cells in contact with a T cell" is `flow.cell.contact#flow.T_qc`; "how many T
# cells are clustered" is `flow.cell.is.aggregate`. Both are written as 0/1 per cell, so a mean bar
# already answers them numerically — as an unlabelled fraction between 0 and 1, which nobody reads as a
# percentage. The `percent` chart makes it the readout it actually is.
#
# Deliberately a property of the DATA, not a list of blessed column names: any obs column that is 0/1
# throughout gets the readout, so a later boolean measure needs no registration.

"""True when every non-missing, finite value is 0 or 1 (and there is at least one)."""
function _is_boolean_measure(v)::Bool
    seen = false
    for x in v
        ismissing(x) && continue
        x isa Real || return false
        isfinite(x) || continue
        (x == 0 || x == 1) || return false
        seen = true
    end
    seen
end

"""
    _wilson_ci(k, n; z=1.96) -> (lo, hi)

Wilson score interval for a binomial proportion — Wilson, E.B. (1927) *Probable inference, the law of
succession, and statistical inference*, JASA 22(158):209–212, doi:10.1080/01621459.1927.10502953.

Used instead of the normal (Wald) interval `p ± z·√(p(1−p)/n)` because a contact/aggregate fraction is
routinely near 0 or 1, exactly where Wald degenerates: it gives a zero-width interval at p=0 (claiming
certainty from "no contacts observed") and reaches outside [0,1] just off the boundary. Wilson stays
inside [0,1] and keeps width at the boundaries. Asymmetric about p̂ by construction, so the bounds are
reported, not just a half-width.
"""
function _wilson_ci(k::Integer, n::Integer; z::Float64 = 1.959963984540054)
    n <= 0 && return (NaN, NaN)
    p = k / n
    d = 1 + z^2 / n
    c = (p + z^2 / (2n)) / d
    h = (z / d) * sqrt(p * (1 - p) / n + z^2 / (4n^2))
    (max(0.0, c - h), min(1.0, c + h))
end

# ── State-signature rows follow the HMM run (docs/todo/HMM_FIT_QUALITY_PLAN.md, Decision 8) ─────
# A profile heatmap over an HMM state column shows the measures the run was FITTED on first, then the
# requested extras — the spec's fixed rows otherwise show speed/angle whatever the run modelled, and
# nothing tells a modelled row from a plotted correlate. Resolved before the frame is read (the rows
# must be requested from pop_df). One joint fit writes the same record into every segmentation it
# decoded, so one record speaks for all — but only while they ARE the same run: a column re-run on a
# subset of the images leaves the others holding the earlier run's record, and their states are pooled
# into the same rows. Records that disagree (`_hmm_same_fit`) → `:mixed`: no caption, no modelled-rows
# order, and the response says the column mixes runs. So does an image whose column holds decoded states
# with NO record beside an image with one (the column predates records): no record speaks for its states.
# An all-NaN column plots nothing and is skipped. `nothing` = not an HMM profile, or no record.
function _hmm_profile_fit(imgs::AbstractVector{<:CciaImage}, vns, chart_type::AbstractString,
                          matrix_mode, category)
    (chart_type == "matrix" && matrix_mode !== nothing && String(matrix_mode) == "profile" &&
     category !== nothing && startswith(String(category), _HMM_STATE_PREFIX)) || return nothing
    run = String(category)[ncodeunits(_HMM_STATE_PREFIX)+1:end]
    found = nothing
    unrecorded = false   # a plotted image holds decoded states under the column but no record of their run
    for img in imgs, vn in vns
        props = try img_label_props_path(img, resolve_value_name(img, vn)) catch; nothing end
        props === nothing && continue
        e = try hmm_fit_entry(props, run) catch; nothing end
        if e === nothing
            # no record: an all-NaN column (a re-run that decoded nothing drops its record) plots no state,
            # so it is skipped; DECODED states with no record (a column fitted before records existed)
            # are some run no record describes, pooled into the same rows
            unrecorded = unrecorded || _hmm_has_states(props, String(category))
            continue
        end
        if found === nothing
            found = e
        elseif !_hmm_same_fit(found, e)
            @warn "HMM state column $(category) holds different runs across the plotted images — no fit caption"
            return :mixed
        end
    end
    if found !== nothing && unrecorded
        @warn "HMM state column $(category) holds states with no fit record beside recorded ones — no fit caption"
        return :mixed
    end
    found
end

# Whether the column holds any decoded (finite) state in this props table.
function _hmm_has_states(props::AbstractString, col::AbstractString)::Bool
    try
        col in col_names(label_props(props); data_type = :obs) || return false
        any(v -> v isa Real && isfinite(v), (label_props(props) |> select_cols([col]) |> as_df)[!, col])
    catch
        false
    end
end

# Two fit records describe the same run: every field but the write time (`at`, stamped per image).
_hmm_same_fit(a::AbstractDict, b::AbstractDict) =
    Dict(k => v for (k, v) in a if k != "at") == Dict(k => v for (k, v) in b if k != "at")

# profile rows: the modelled measures, then the requested ones not already among them
_hmm_profile_rows(measures, fit) = (fit === nothing || fit === :mixed) ? measures :
    unique(vcat(String[string(m) for m in get(fit, "modelMeasurements", String[])],
                String[string(m) for m in something(measures, String[])]))

# what the panel captions — the comparison numbers, not the whole record
_hmm_fit_caption(fit) = Dict{String,Any}(k => get(fit, k, nothing) for k in
    ("modelMeasurements", "numStates", "logLik", "bic", "converged"))

function _attach_hmm_fit!(result::Dict{String,Any}, fit)
    fit === :mixed ? (result["fitMixed"] = true) :
    fit === nothing || (result["fit"] = _hmm_fit_caption(fit))
    result
end

function _summary_agg(df::DataFrame, chart_type::AbstractString;
                      measure::Union{AbstractString,Nothing}, granularity::Symbol,
                      nbins::Int, normalize::Symbol, by_image::Bool,
                      var_cols::Set{String}=Set{String}(),
                      group_by::Union{AbstractString,Nothing}=nothing, collapse_series::Bool=false,
                      raw_points::Bool=false, max_points::Int=1500, raw::Bool=false,
                      stat_unit::Symbol=:individual, image_agg::Symbol=:mean, composition::Bool=false,
                      unit_map::Union{Nothing,AbstractDict}=nothing, shared_images::Bool=false,
                      per_counts::Union{Nothing,AbstractDict}=nothing,
                      matrix_mode::Union{AbstractString,Nothing}=nothing,
                      measures::Union{Nothing,AbstractVector{<:AbstractString}}=nothing,
                      category::Union{AbstractString,Nothing}=nothing,
                      separator::AbstractString="_", zscore::Bool=false,
                      matrix_normalize::Symbol=:none,
                      attr_map::Union{Nothing,AbstractDict}=nothing,
                      pop_order=nothing, attr_order=nothing,
                      level_runs::Union{Nothing,AbstractDict}=nothing,
                      stats_enabled::Bool=false, stats_test::Symbol=:auto, stats_paired::Bool=false,
                      stats_across_groups::Bool=false)::Dict{String,Any}
    # `stats_across_groups`: the `group_by` levels are what is compared, within each population.
    # grouped by image attribute: the boxes are population × attribute group, so test the attribute
    # groups within each population (`_stats_within_pops`); otherwise the populations ARE the comparison.
    # Pooled series (`collapse_series`) never carry the attribute — they are the groupBy levels alone.
    stats_fn = (attr_map !== nothing && !collapse_series) ? _stats_within_pops :
               stats_across_groups ? (a...; kw...) -> _stats_within_pops(a...; by_level = false, kw...) : _stats_from_series
    cells_df = nothing    # set when the replicate is the unit: the cells under each replicate mean
    # the replicate keys a raw export must not write as uIDs (`_replicate_frame`): key → replicate + images
    rep_units = Dict{String,@NamedTuple{replicate::String, images::Vector{String}}}()
    # each point is an image or a design unit/replicate: series carry `unitKeys`, and each dot its unit
    # (`pointUnits`, `_superplot!`) — what a paired test pairs and the plot links
    unit_points = false
    # replicate as the unit: the images that hold only some of its series, left out with `shared_images`
    uneven = Set{String}()
    share_images(d, col; group_col = nothing) = (uneven = _uneven_images(d, col, unit_map, attr_map; group_col, pooled = collapse_series);
                            shared_images && !isempty(uneven) ? d[.!in.(String.(d.uID), Ref(uneven)), :] : d)
    # matrix/heatmap pools the whole frame into one grid — handled before the per-series charts below.
    if chart_type == "matrix"
        matrix_mode === nothing && error("plot_summary_data: matrix needs a `matrix_mode` (profile | crosstab)")
        ms = measures !== nothing ? String[String(m) for m in measures] :
             (measure === nothing ? String[] : String[String(measure)])
        return _matrix_agg(df; mode = String(matrix_mode), measures = ms, category = category,
                           separator = separator, zscore = zscore, normalize = matrix_normalize,
                           granularity = granularity, pop_order = pop_order)
    end
    # POPULATION SUMMARY — a distribution/bar chart with NO cell `measure`: each IMAGE becomes one data
    # point whose value is the pop's count (or its fraction of the image's plotted total). Pre-aggregate
    # to per-(value_name, pop, uID) rows, then run the normal distribution builder over those per-image
    # values (series = pop, points = images) → boxplot/violin/strip/beeswarm/bar show within-pop
    # variability and compare pops. `count` keeps its per-(pop, image) bar view (handled below).
    # remembered before the population-summary substitution below swaps in a synthetic "count"/
    # "proportion" measure — a per-image count that happens to be all-0/1 is not a boolean MEASURE, and
    # offering "% positive" on it would be nonsense.
    asked_for_measure = measure !== nothing
    # COMPOSITION (`composition=true`, request field `composition`): a categorical measure on a
    # distribution chart becomes its per-image category fractions (`_composition_frame`) split by
    # category — the per-image, by-attribute, statistically-tested twin of the 100%-stacked bar. OPT-IN,
    # never inferred from the column: the integer-level sniff calls plenty of real measures categorical
    # (a test frame's 1/2/3 values, a 0/1 flag), and those must keep their ordinary boxes. The panel sets
    # it for a categorical measure on these charts (plot.ts COMPOSITION_CHARTS).
    composed = composition && measure !== nothing && chart_type in _COMPOSITION_CHARTS &&
               String(measure) in names(df) && !_is_var_measure(var_cols, String(measure)) &&
               _is_categorical_col(df[!, String(measure)], String(measure))
    if composed
        group_by = String(measure)
        # each row's category scope — its clustering run where the frame spans runs (`level_runs`,
        # `_named_cluster_frame`), read before "pool populations" blanks the segmentation
        scope = _composition_scope(df, level_runs)
        # "pool populations": the fractions are of the POOLED objects per image — boxes of the separate
        # populations' fractions side by side would read between-population difference as image spread
        if collapse_series
            df = copy(df); df[!, :pop] = fill("", nrow(df))
            :value_name in propertynames(df) && (df[!, :value_name] = fill("", nrow(df)))
        end
        df = _composition_frame(df, group_by; col="proportion", scope=scope)
        measure = "proportion"; normalize = :none
        by_image = attr_map !== nothing          # as the population summary: images are the points
    elseif measure === nothing && chart_type in ("boxplot", "violin", "strip", "points", "bar")
        # friendly axis label (also the df column name so the builders read it) — count vs proportion
        metric_label = normalize in (:fraction, :total) ? "proportion" : "count"
        df = _population_metric_frame(df; normalize=normalize, col=metric_label)
        # "per nucleus": each image's count over another population's count in it (`_per_population_frame`)
        per_counts === nothing || (df = _per_population_frame(df, metric_label, per_counts))
        measure = metric_label
        # `by_image=false` pools images into ONE series per pop with each image's count as a dot.
        # With `attr_map` the caller asked to compare *by attribute*, so keep the per-image rows and
        # let `_series_groups` relabel them by attribute value — otherwise the population summary
        # ignores groupAttr and pools every image into a single per-pop box regardless of the mode.
        # REPLICATE as the unit: the images of one replicate become one point, the MEAN of their
        # per-image values, so each image weighs the same (complete-case zeros from
        # `_population_metric_frame` count). A count may sum (image_agg = sum); a share, or a count per
        # nucleus, summed is no longer one, so those take the mean. Per nucleus this is the mean of the
        # images' ratios, where the measure branch below divides the replicate's totals.
        if stat_unit == :image && unit_map !== nothing
            df = share_images(df, metric_label)
            (df, attr_map, rep_units) = _replicate_frame(df, unit_map, attr_map)
            ratio = metric_label == "proportion" || per_counts !== nothing
            df = _image_agg_frame(df, metric_label; agg = (image_agg == :sum && ratio) ? :mean : image_agg)
            unit_points = true
        end
        by_image = attr_map !== nothing
        normalize = :none
    elseif stat_unit == :image && measure !== nothing && chart_type in ("boxplot", "points", "bar")
        # REPLICATE as the unit (`unit_map`: uID → the experiment design's replicate, e.g. date × mouse;
        # `_replicate_frame`): the images of one replicate pool into one unit before the collapse below,
        # so each dot is a mouse and n counts mice.
        # not under a total: an image without a population adds nothing to it
        (unit_map === nothing || image_agg == :sum) || (df = share_images(df, String(measure); group_col = group_by))
        # a replicate's denominator sums its images' counts — keyed before `attr_map` takes the unit keys
        (per_counts !== nothing && unit_map !== nothing) &&
            (per_counts = _per_counts_by_unit(per_counts, unit_map, attr_map))
        unit_map === nothing || ((df, attr_map, rep_units) = _replicate_frame(df, unit_map, attr_map))
        # the cells under each replicate, before the collapse — the SuperPlot layer (`_superplot!`). Not
        # under a total: a sum (or a sum per nucleus) is on another scale than the cells it adds up.
        (unit_map === nothing || image_agg == :sum) || (cells_df = df)
        # IMAGE is the statistical unit: collapse each image to its per-series MEAN/MEDIAN, then plot
        # those per-image summaries (each dot = one image). Pool images into ONE series (by_image=false)
        # unless grouping by an image attribute — then keep one series per attribute value, points = its
        # images.
        df = _image_agg_frame(df, String(measure);
                              group_col = (group_by === nothing ? nothing : String(group_by)), agg = image_agg)
        per_counts === nothing ||
            (df = _per_population_frame(df, String(measure), per_counts; fill_zero = group_by === nothing))
        by_image = attr_map !== nothing
        unit_points = true
    end
    # `group` is the optional categorical sub-axis level (e.g. an HMM state) — "" when not grouping.
    base(g) = Dict{String,Any}("pop" => g.sid, "value_name" => g.vn, "uID" => g.uid, "group" => g.grp)
    gb = group_by === nothing ? nothing : String(group_by)
    sgroups(d) = _series_groups(d; by_image=by_image, group_col=gb, collapse=collapse_series, attr_map=attr_map,
                                pop_order=pop_order, attr_order=attr_order)
    # every per-series response reports whether the measure is BOOLEAN, so the panel can offer the
    # "% positive" chart without a second probe (it learns the measure TYPE the same way).
    mbool = !composed && asked_for_measure && measure !== nothing && String(measure) in names(df) &&
            _is_boolean_measure(df[!, String(measure)])
    withgb(r) = (r["groupBy"] = (gb === nothing ? nothing : gb); r["measureBoolean"] = mbool;
                 isempty(uneven) || (r["unevenImages"] = Dict("images" => sort!(collect(uneven)), "leftOut" => shared_images)); r)
    # detected measure type (numeric vs categorical) so the panel can offer only the applicable
    # chart types (docs/PLOTS.md §2). Auto-detection is shared with track_props (`_is_categorical_col`).
    #
    # NEVER SNIFF A COLUMN WE CREATED. `_is_categorical_col` guesses from the values, and the
    # population summary's substituted metric is a per-image COUNT — small integers, which the
    # integer-level heuristic reads as categorical. The response then said "categorical", the panel
    # intersected the spec's numeric charts with the categorical set, and everything except `count`
    # (kept explicitly as measure-independent) vanished: "population summary always defaults back to
    # count and you cannot select anything else". A synthetic metric is quantitative BY CONSTRUCTION —
    # `asked_for_measure` is exactly "the user named this column", so it is the right gate, and it
    # covers `proportion` and any future synthetic metric without another name to remember.
    # a composition stays CATEGORICAL — the measure the user picked is the category, its fractions are
    # ours — so the panel keeps offering the same chart list whichever of them is showing
    mtype = composed ? "categorical" : !asked_for_measure ? "numeric" :
            (measure !== nothing && String(measure) in names(df)) ?
            (_is_var_measure(var_cols, String(measure)) ? "numeric" :         # var (or its per-track summary) = quantitative
             _is_categorical_col(df[!, String(measure)], String(measure)) ? "categorical" : "numeric") : "numeric"
    # RAW EXPORT: emit the tidy per-datapoint rows behind the plot — identity (uID, label/track_id,
    # value_name, pop) + the optional groupBy level + the measure value — so the board CSV export can
    # be re-plotted in external software (Prism etc). Not an on-screen path: fired only on export, so
    # payload size (all N points) is a deliberate one-off, not a per-render cost. A measure-less `count`
    # chart collapses to per-image counts (the boxplot/violin/… population summary already substituted a
    # metric above); non-finite/missing values are dropped to mirror the plotted distribution. Matrix is
    # handled earlier and never reaches here.
    if raw && measure === nothing && chart_type == "count" && gb == _TIME_COL && gb in names(df)
        # populations over time: one row per (image, segmentation, pop, frame) — exactly the plotted
        # numbers, zero frames included (the per-image collapse below would drop the time axis)
        mcol = normalize in (:fraction, :total) ? "proportion" : "count"
        rows = [Dict{String,Any}("uID" => c.g.uid, "value_name" => c.g.vn, "pop" => _raw_pop(c.g),
                                 "group" => c.g.grp, "value" => c.value)
                for c in _count_series(sgroups(df), normalize, gb)]
        return Dict{String,Any}("chartType" => "raw", "measure" => mcol, "measureType" => mtype,
                                "granularity" => String(granularity), "groupBy" => gb,
                                "rows" => rows, "series" => Any[])
    end
    if raw
        rdf = df; mcol = measure === nothing ? nothing : String(measure)
        if mcol === nothing
            mcol = normalize in (:fraction, :total) ? "proportion" : "count"
            rdf = _population_metric_frame(df; normalize=normalize, col=mcol)
        end
        nms = names(rdf)
        # only emit columns that carry real identity: `label` is the CELL id (meaningless for the track
        # table, where it duplicates `track_id`), so drop it for track granularity; `track_id` only when
        # present; `group` only when the groupBy column was actually applied (a cell-level groupBy on a
        # track measure is echoed but never applied — it would be an empty column). The frontend also
        # drops any column left all-empty (single-image uID, population-summary label) as a backstop.
        gb_applied = gb !== nothing && gb in nms
        emit_label = granularity == :cell && "label" in nms
        emit_track = "track_id" in nms
        # a per-image metric's second dimension (a proximity run's band, `image_metric_frame`): the
        # held band or each row's band, so an export says which band its numbers are for
        emit_slice = "slice" in nms
        rows = Vector{Dict{String,Any}}()
        # each column looked up ONCE, never `rdf[i, name]` per row (a raw export is the whole cell table)
        C(c, on = c in nms) = on ? rdf[!, c] : nothing
        cv = rdf[!, mcol]; cuid = C("uID"); cvn = C("value_name"); cpop = C("pop")
        clab = C("label", emit_label); ctrk = C("track_id", emit_track); cslc = C("slice", emit_slice)
        cgb = gb_applied ? rdf[!, gb] : nothing
        for i in 1:nrow(rdf)
            v = cv[i]
            (ismissing(v) || (v isa Real && !isfinite(v))) && continue
            uid = cuid === nothing ? "" : String(cuid[i])
            # a replicate row (`_replicate_frame`) pools several images under a key that is no image's
            # uID: write the replicate and the images behind it, never the key as a uID
            ru = get(rep_units, uid, nothing)
            rec = Dict{String,Any}(
                "uID"        => ru === nothing ? uid : "",
                "value_name" => cvn === nothing ? "" : String(cvn[i]),
                "pop"        => cpop === nothing ? "" : String(cpop[i]),
                # keep the actual number for a numeric measure (so Prism etc. read it as numeric); a
                # genuinely non-numeric (string) category is emitted as its label.
                "value"      => (v isa Real ? Float64(v) : _catkey(v)))
            if ru !== nothing
                rec["replicate"] = ru.replicate; rec["imageUids"] = ru.images; rec["n_images"] = length(ru.images)
            end
            clab === nothing || (rec["label"] = _catkey(clab[i]))
            ctrk === nothing || (rec["track_id"] = _catkey(ctrk[i]))
            cslc === nothing || (rec["slice"] = String(cslc[i]))
            if cgb !== nothing
                gv = cgb[i]
                rec["group"] = (ismissing(gv) || (gv isa Real && !isfinite(gv))) ? "" : _catkey(gv)
            end
            push!(rows, rec)
        end
        return Dict{String,Any}("chartType" => "raw", "measure" => mcol, "measureType" => mtype,
                                "granularity" => String(granularity),
                                "groupBy" => (gb_applied ? gb : nothing), "rows" => rows,
                                # empty, but present: every response carries `series` (the frontend's
                                # PlotDataResponse requires it; the matrix branches do the same)
                                "series" => Any[])
    end
    if chart_type == "points"
        # raw (downsampled) values per series — the data source for strip/jitter and (client-side
        # density) violin charts. No server aggregation beyond the per-group downsample.
        #
        # POINT-SOURCE BRUSHING — same channel as boxplot: when the group's frame carries a stable
        # identity column (`track_id` for per-track, `label` for per-cell), each downsampled dot is
        # emitted with its id in `pointIds`; the pooled cross-image case also emits per-dot
        # `pointUids`. The strip chart's dot delegate reads these via `stampBrushIds`. Violin is a
        # density and has no per-point marks, so the ids ride along unused — cheap and future-proof
        # if we ever overlay a jitter on it.
        measure === nothing && error("plot_summary_data: points needs a `measure`")
        m = String(measure); groups = sgroups(df)
        id_col = granularity == :track ? :track_id : :label
        any_ids = false
        series = map(groups) do g
            pts, pids, puids, has_id_here, has_uid_here = _emit_points_with_identity(g, m, id_col, max_points)
            has_id_here || (pts = _downsample(_finite(g.sub[!, m]), max_points))
            has_id_here && (any_ids = true)
            base_rec = merge(base(g), Dict("points" => pts, "pointIds" => pids))
            has_uid_here ? merge(base_rec, Dict("pointUids" => puids)) : base_rec
        end
        unit_points && _superplot!(series, groups, cells_df === nothing ? [] : sgroups(cells_df), m, max_points)
        unit_points && _unit_keys!(series, groups)
        result = withgb(Dict{String,Any}("chartType" => "points", "measure" => m, "measureType" => mtype,
                                "granularity" => String(granularity), "series" => series))
        any_ids && (result["pointIdKind"] = granularity == :track ? "track" : "cell")
        stats_enabled && (cmp = stats_fn(groups, m, stats_test; paired = stats_paired)) !== nothing && (result["comparisons"] = cmp)
        return result

    elseif chart_type == "histogram"
        measure === nothing && error("plot_summary_data: histogram needs a `measure`")
        m = String(measure); groups = sgroups(df)
        allvals = Float64[]
        for g in groups; append!(allvals, _finite(g.sub[!, m])); end
        edges = _hist_edges(allvals, nbins)
        series = [merge(base(g),
                        Dict("counts" => _hist_counts(g.sub[!, m], edges))) for g in groups]
        return withgb(Dict{String,Any}("chartType" => "histogram", "measure" => m, "measureType" => mtype,
                                "granularity" => String(granularity), "binEdges" => edges, "series" => series))

    elseif chart_type == "frequency"
        measure === nothing && error("plot_summary_data: frequency needs a `measure`")
        m = String(measure); groups = sgroups(df)
        catorder = String[]; catset = Set{String}()
        percounts = Vector{Tuple{NamedTuple,Dict{String,Int}}}()
        for g in groups
            counts = Dict{String,Int}()
            for v in g.sub[!, m]
                ismissing(v) && continue
                (v isa Real && !isfinite(v)) && continue
                k = _catkey(v)
                counts[k] = get(counts, k, 0) + 1
                (k in catset) || (push!(catorder, k); push!(catset, k))
            end
            push!(percounts, (g, counts))
        end
        cats = _sort_cats(catorder)
        series = map(percounts) do (g, counts)
            cvec = [get(counts, c, 0) for c in cats]; tot = sum(cvec)
            merge(base(g),
                  Dict("counts" => cvec, "values" => normalize == :fraction ?
                       [tot == 0 ? 0.0 : c / tot for c in cvec] : Float64.(cvec)))
        end
        return withgb(Dict{String,Any}("chartType" => "frequency", "measure" => m, "measureType" => mtype,
                                "granularity" => String(granularity), "normalize" => String(normalize),
                                "categories" => cats, "series" => series))

    elseif chart_type == "bar"
        # one bar per series = the mean of a continuous measure, with all three error metrics so the
        # panel can switch between them: sd (spread), sem (= sd/√n), ci95 (half-width of the 95% CI of
        # the mean). ci95 uses the normal approximation (1.96·sem) — fine for the n we plot; a t-based
        # interval would need a stats dep (docs/PLOTS.md §6.3). Chart type ⊥ data source.
        measure === nothing && error("plot_summary_data: bar needs a `measure`")
        m = String(measure); groups = sgroups(df)
        series = map(groups) do g
            vals = _finite(g.sub[!, m]); n = length(vals)
            sd  = n < 2 ? NaN : std(vals)
            sem = n < 2 ? NaN : sd / sqrt(n)
            merge(base(g),
                  Dict("value" => isempty(vals) ? NaN : mean(vals),
                       "sd" => sd, "sem" => sem, "ci95" => n < 2 ? NaN : 1.96 * sem, "n" => n))
        end
        unit_points && _unit_keys!(series, groups)
        result = withgb(Dict{String,Any}("chartType" => "bar", "measure" => m, "measureType" => mtype,
                                "granularity" => String(granularity), "series" => series))
        stats_enabled && (cmp = stats_fn(groups, m, stats_test; paired = stats_paired)) !== nothing && (result["comparisons"] = cmp)
        return result

    elseif chart_type == "percent"
        # "% of this population that is positive" for a 0/1 measure — see _is_boolean_measure. This is
        # the answer to "% of B cells in contact with a T cell" (contact#) and "how many T cells are
        # clustered" (is.aggregate); one chart, because they are one question.
        #
        # `value` is the OBSERVED percentage; `lower`/`upper` are the Wilson bounds (asymmetric about it,
        # so both are sent). `ci95` carries the wider half-width purely so the generic bar renderer and
        # the CSV export have a single symmetric number to fall back on.
        #
        # No `comparisons`: a between-group test on 0/1 data is a proportion test (chi-square/Fisher),
        # not the rank/ANOVA family `_stats_from_series` runs, and silently applying the wrong one is
        # worse than offering none.
        measure === nothing && error("plot_summary_data: percent needs a `measure`")
        m = String(measure); groups = sgroups(df)
        series = map(groups) do g
            vals = _finite(g.sub[!, m]); n = length(vals)
            k = count(!=(0), vals)
            lo, hi = _wilson_ci(k, n)
            p = n == 0 ? NaN : k / n
            merge(base(g),
                  Dict("value" => n == 0 ? NaN : 100p, "n" => n, "nPositive" => k,
                       "lower" => 100lo, "upper" => 100hi,
                       "ci95" => n == 0 ? NaN : 100 * max(hi - p, p - lo)))
        end
        return withgb(Dict{String,Any}("chartType" => "percent", "measure" => m, "measureType" => mtype,
                                "granularity" => String(granularity),
                                "valueLabel" => "% positive", "series" => series))

    elseif chart_type == "count"
        # # objects per series (row count) — the segmentation-integrity headline. Needs NO measure.
        # With by_image + group_by="t" each series is one (image, timepoint) bucket, so this yields
        # cell count per timepoint per image — the temporal-consistency time series (drops/spikes are
        # visible). Series shape mirrors `bar` (`value` = count) so the frontend renders it as a bar
        # or a line over the ordered group (t). See docs/PLOTS.md → Segmentation QC plot.
        #
        # `normalize` → a fraction; the denominators (per image, or per frame when split by time) are
        # `_count_series`'s.
        series = [merge(base(c.g), Dict("value" => c.value, "n" => c.n))
                  for c in _count_series(sgroups(df), normalize, gb)]
        return withgb(Dict{String,Any}("chartType" => "count", "measureType" => "numeric",
                                "normalize" => String(normalize),
                                "granularity" => String(granularity), "series" => series))

    elseif chart_type == "boxplot"
        # per-series box statistics of a continuous measure (Tukey: box = q1..q3, whiskers to the
        # furthest point within 1.5·IQR, + median and mean). This is the cross-image "compare track
        # speed across images X/Y/Z" chart (one box per image in per_image scope). Outliers omitted
        # to keep the payload tiny; `n` carries the sample size.
        #
        # POINT-SOURCE BRUSHING (LINKED_BRUSHING_PLAN.md Option B): when raw_points is on AND the
        # group's frame carries a stable identity column (`track_id` for per-track granularity,
        # `label` for per-cell), each downsampled jitter dot is emitted with its id in `points_ids`.
        # Frontend uses that to write the shared linkedSelection bag on click and to dim non-
        # selected dots. `points_id_kind` on the response tells the frontend which bag scope to
        # use. When the id column is absent, `points_ids` is empty and interaction is inert.
        measure === nothing && error("plot_summary_data: boxplot needs a `measure`")
        m = String(measure); groups = sgroups(df)
        # Box stats come from `_finite(vals)` (unchanged behaviour), independent of the id-paired
        # path below — a row whose value is finite but whose id is missing must still count toward
        # the box; it just doesn't emit a brushable dot. This keeps a stats-only view identical to
        # what it rendered before pointIds shipped.
        id_col = granularity == :track ? :track_id : :label
        any_ids = false
        series = map(groups) do g
            vals = sort(_finite(g.sub[!, m]))
            # Emit per-dot ids (+uids in the pooled cross-image case) through the SHARED helper —
            # points/strip goes through the same path. Falls back to a plain downsample of the
            # box's own values when the id column isn't present or raw_points was turned off (the
            # stats-only view — box stays identical to what it rendered before pointIds shipped).
            pts, pids, puids, has_id_here, has_uid_here = raw_points ?
                _emit_points_with_identity(g, m, id_col, max_points) :
                (Float64[], Int[], String[], false, false)
            (raw_points && !has_id_here) && (pts = _downsample(vals, max_points))
            has_id_here && (any_ids = true)
            base_rec = if isempty(vals)
                merge(base(g),
                      Dict("q1"=>NaN,"median"=>NaN,"q3"=>NaN,"lower"=>NaN,"upper"=>NaN,"mean"=>NaN,"n"=>0,"points"=>pts,"pointIds"=>pids))
            else
                q1 = quantile(vals, 0.25); q2 = quantile(vals, 0.5); q3 = quantile(vals, 0.75)
                iqr = q3 - q1
                lo = q1 - 1.5*iqr; hi = q3 + 1.5*iqr
                lower = minimum(v for v in vals if v >= lo)   # furthest point within the fence
                upper = maximum(v for v in vals if v <= hi)
                merge(base(g),
                      Dict("q1"=>q1, "median"=>q2, "q3"=>q3, "lower"=>lower, "upper"=>upper,
                           "mean"=>mean(vals), "n"=>length(vals), "points"=>pts, "pointIds"=>pids))
            end
            has_uid_here ? merge(base_rec, Dict("pointUids" => puids)) : base_rec
        end
        (unit_points && raw_points) &&
            _superplot!(series, groups, cells_df === nothing ? [] : sgroups(cells_df), m, max_points)
        unit_points && _unit_keys!(series, groups)
        result = withgb(Dict{String,Any}("chartType" => "boxplot", "measure" => m, "measureType" => mtype,
                                "granularity" => String(granularity), "series" => series))
        any_ids && (result["pointIdKind"] = granularity == :track ? "track" : "cell")
        stats_enabled && (cmp = stats_fn(groups, m, stats_test; paired = stats_paired)) !== nothing && (result["comparisons"] = cmp)
        return result
    else
        error("plot_summary_data: unknown chart_type '$chart_type' (expected points | histogram | frequency | bar | percent | count | boxplot)")
    end
end

# ── Matrix / heatmap aggregation (Plot.cell renderer) ─────────────────────────────
# A matrix pools the whole `pop_df` frame (every selected population/segmentation/image) into ONE
# grid — it's a composition view, not a per-series overlay. Three modes (docs/PLOTS.md §9):
#
#   profile  — rows = `measures`, columns = the levels of a categorical `category` column; each cell
#              is the MEAN of that measure for cells in that level. `zscore` standardises each row
#              (per measure) across the levels so differently-scaled measures are comparable — the
#              "state signature" (what properties do cells in each HMM state have).
#   crosstab — a single categorical `category` column whose values encode a pair "from<sep>to" (e.g.
#              HMM transitions "1_2", or the cross-model hybrid "1.2_3.4" — the hybrid joins state
#              columns with '.', so the FIRST `sep` splits prev|cur). Cell = count of from→to, or a
#              normalised rate (`:row` = P(to|from), `:col` = P(from|to), `:total` = fraction).
#   composition — rows = the selected populations (`pop`), columns = the levels of a categorical
#              `category` (spatial regions); cell = count, fraction of region / of population, or log2
#              enrichment. See `_composition_matrix`.
#
# Returns a flat `cells` list `[{x, y, value, n|count}]` plus ordered `xLabels`/`yLabels` (so the
# renderer lays out a fixed grid even where a cell is absent). Pure over the frame, headless-testable.
# The crosstab's value label — what the cell NUMBER is once `normalize` is applied. One derivation,
# shared by the populated grid and the empty one below (the legend title must not depend on the data).
_crosstab_value_label(normalize::Symbol) =
    normalize == :row ? "P(to|from)" : normalize == :col ? "P(from|to)" :
    normalize == :total ? "fraction" : "count"

# The composition's value label — what the cell number is under each `normalize` (see `_matrix_agg`).
_composition_value_label(normalize::Symbol) =
    normalize == :density ? "cells per mm² of region" :
    normalize == :row ? "fraction of population" : normalize == :col ? "fraction of region" :
    normalize == :total ? "fraction" : normalize == :enrichment ? "log2 enrichment" : "count"

# The SAME response shape with an empty grid, for a request whose frame has no rows (an absent
# population). Keys mirror each mode's populated return exactly — the renderer reads `cells` to decide
# it has nothing to draw, so a missing key would break the empty state rather than show it.
function _empty_matrix(mode::AbstractString, cat::AbstractString, normalize::Symbol,
                       zscore::Bool, granularity::Symbol)::Dict{String,Any}
    base = Dict{String,Any}("chartType" => "matrix", "matrixMode" => String(mode),
        "xLabels" => String[], "yLabels" => String[], "cells" => Dict{String,Any}[],
        "category" => cat, "granularity" => String(granularity), "series" => Any[])
    mode == "profile"  && return merge(base, Dict{String,Any}(
        "zscore" => zscore, "valueLabel" => zscore ? "z-score" : "mean", "xCounts" => Int[]))
    mode == "crosstab" && return merge(base, Dict{String,Any}(
        "normalize" => String(normalize), "valueLabel" => _crosstab_value_label(normalize)))
    mode == "composition" && return merge(base, Dict{String,Any}(
        "normalize" => String(normalize), "valueLabel" => _composition_value_label(normalize),
        "xCounts" => Int[]))
    error("plot_summary_data: unknown matrix mode '$mode' (expected profile | crosstab | composition)")
end

# Most columns (or rows) a matrix plot is built with. Each one is an SVG column with its own axis label,
# so a run with thousands of clusters makes a heatmap no one can read and the browser cannot draw.
const MATRIX_MAX_LEVELS = 200

# Names the COLUMN: the category is often not a cluster run at all.
_check_matrix_columns(n::Integer, col::AbstractString) = n > MATRIX_MAX_LEVELS &&
    error("$col has $n values — too many to draw (limit $MATRIX_MAX_LEVELS). Pick a grouping column, " *
          "or re-run the clustering with fewer.")

function _matrix_agg(df::DataFrame; mode::AbstractString,
                     measures::AbstractVector{<:AbstractString}=String[],
                     category::Union{Nothing,AbstractString}=nothing,
                     separator::AbstractString="_", zscore::Bool=false,
                     normalize::Symbol=:none, granularity::Symbol=:cell,
                     pop_order=nothing)::Dict{String,Any}
    cat = category === nothing ? nothing : String(category)
    cat === nothing &&
        error("plot_summary_data: matrix needs a `category` column present in the data (got none)")
    # A population with NO rows here is an EMPTY PLOT, not a spec error. pop_df returns a frame with no
    # columns at all in that case, so the presence check below would fail on a perfectly valid request
    # and put a raw error string in the panel — which is what a per-image board of cluster pops shows
    # whenever one cluster is absent from one image (cluster "Directed" exists in 3 of 7 images here).
    # Every other chart type answers an empty frame with an empty series and the panel renders its
    # normal "No data for the selected populations."; a matrix must behave the same. A MISSING column on
    # a NON-empty frame is still a real error.
    nrow(df) == 0 && return _empty_matrix(mode, cat, normalize, zscore, granularity)
    !(cat in names(df)) &&
        error("plot_summary_data: matrix needs a `category` column present in the data (got $(repr(cat)))")
    catvals = df[!, cat]
    # finite/non-missing category key per row (`nothing` for dropped rows)
    catkeys = Union{Nothing,String}[(ismissing(v) || (v isa Real && !isfinite(v))) ? nothing :
                                    (v isa AbstractString ? String(v) : _catkey(v)) for v in catvals]

    if mode == "profile"
        ms = String[String(m) for m in measures if String(m) in names(df)]
        isempty(ms) && error("plot_summary_data: matrix profile needs at least one measure column present in the data")
        bouts_as_features!(df, ms)     # as the clusters were built: a track never inside is 0 min, not left out
        levels = String[]; seen = Set{String}()
        for k in catkeys; (k === nothing || k in seen) || (push!(levels, k); push!(seen, k)); end
        levels = _sort_cats(levels)
        _check_matrix_columns(length(levels), cat)
        # rows of each level, found in ONE pass — a scan per level was levels × rows per measure
        rows_of = Dict{String,Vector{Int}}(l => Int[] for l in levels)
        for (i, k) in enumerate(catkeys); k === nothing || push!(rows_of[k], i); end
        cells = Dict{String,Any}[]
        for m in ms
            col = df[!, m]
            means = Dict{String,Float64}(); ns = Dict{String,Int}()
            for lvl in levels
                vals = Float64[Float64(col[i]) for i in rows_of[lvl] if col[i] isa Real && isfinite(col[i])]
                means[lvl] = isempty(vals) ? NaN : mean(vals); ns[lvl] = length(vals)
            end
            if zscore                                  # standardise the row across its levels
                present = Float64[means[l] for l in levels if !isnan(means[l])]
                if length(present) >= 2
                    μ = mean(present); σ = std(present)
                    for l in levels
                        means[l] = (isnan(means[l]) || σ == 0) ? NaN : (means[l] - μ) / σ
                    end
                end
            end
            for lvl in levels
                v = means[lvl]
                # NaN (empty level, zero-variance z-score row, or a non-numeric measure) → JSON null —
                # JSON3 rejects NaN, and the renderer skips null cells. Keeps the grid axes intact.
                push!(cells, Dict{String,Any}("x" => lvl, "y" => m,
                                              "value" => isnan(v) ? nothing : v, "n" => ns[lvl]))
            end
        end
        # rows per level (a cluster's size), parallel to `xLabels` — a cell's `n` counts only the rows
        # FINITE in that measure, so it is not the level's size where a measure has gaps
        xcounts = Int[length(rows_of[lvl]) for lvl in levels]
        return Dict{String,Any}("chartType" => "matrix", "matrixMode" => "profile",
            "xLabels" => levels, "yLabels" => ms, "cells" => cells, "category" => cat,
            "xCounts" => xcounts,
            "zscore" => zscore, "valueLabel" => zscore ? "z-score" : "mean",
            "granularity" => String(granularity), "series" => Any[])

    elseif mode == "crosstab"
        sep = isempty(String(separator)) ? "_" : String(separator)
        counts = Dict{Tuple{String,String},Int}()
        froms = String[]; fseen = Set{String}(); tos = String[]; tseen = Set{String}()
        for k in catkeys
            k === nothing && continue
            parts = split(k, sep; limit = 2)               # hybrid uses '.', so the first sep splits prev|cur
            length(parts) == 2 || continue
            f = String(parts[1]); t = String(parts[2])
            (isempty(f) || isempty(t)) && continue
            (f in fseen) || (push!(froms, f); push!(fseen, f))
            (t in tseen) || (push!(tos, t); push!(tseen, t))
            counts[(f, t)] = get(counts, (f, t), 0) + 1
        end
        froms = _sort_cats(froms); tos = _sort_cats(tos)
        _check_matrix_columns(max(length(froms), length(tos)), cat)
        rowtot = Dict{String,Int}(); coltot = Dict{String,Int}(); total = 0
        for ((f, t), c) in counts
            rowtot[f] = get(rowtot, f, 0) + c; coltot[t] = get(coltot, t, 0) + c; total += c
        end
        cells = Dict{String,Any}[]
        for f in froms, t in tos
            c = get(counts, (f, t), 0)
            val = normalize == :row   ? (get(rowtot, f, 0) == 0 ? 0.0 : c / rowtot[f]) :
                  normalize == :col   ? (get(coltot, t, 0) == 0 ? 0.0 : c / coltot[t]) :
                  normalize == :total ? (total == 0 ? 0.0 : c / total) : Float64(c)
            push!(cells, Dict{String,Any}("x" => t, "y" => f, "value" => val, "count" => c))
        end
        vlabel = _crosstab_value_label(normalize)
        return Dict{String,Any}("chartType" => "matrix", "matrixMode" => "crosstab",
            "xLabels" => tos, "yLabels" => froms, "cells" => cells, "category" => cat,
            "normalize" => String(normalize), "valueLabel" => vlabel,
            "granularity" => String(granularity), "series" => Any[])
    elseif mode == "composition"
        return _composition_matrix(df, cat, catkeys, normalize, granularity, pop_order)
    else
        error("plot_summary_data: unknown matrix mode '$mode' (expected profile | crosstab | composition)")
    end
end

# COMPOSITION — population × the levels of a categorical cell column (spatial regions: "how many B cells
# sit in which region"). Both labels are on the same cell row, so this is a crosstab of `pop` against
# `category`, not a join. One count grid, four readings (CytoMAP region heatmap; Schürch 2020 CN
# enrichment):
#   :col        — fraction of the REGION each population makes up (what is region R made of?)
#   :row        — fraction of the POPULATION in each region (where do B cells live?)
#   :total      — fraction of all counted cells
#   :enrichment — log2(observed / expected), expected = pop total × region total / all: > 0 = the
#                 population is over-represented in that region. A zero count has no log → null.
#   :none       — counts
# Margins are over the SELECTED populations (their union), so "fraction of region" is of the cells those
# populations cover — tick every cell type to read the region's whole make-up. Images pool by count.
function _composition_matrix(df::DataFrame, cat::AbstractString, catkeys, normalize::Symbol,
                             granularity::Symbol, pop_order)::Dict{String,Any}
    :pop in propertynames(df) ||
        error("plot_summary_data: a composition matrix needs the population column (got none)")
    popkeys = String[string(p) for p in df.pop]
    counts = Dict{Tuple{String,String},Int}()
    for (p, k) in zip(popkeys, catkeys)
        k === nothing && continue
        counts[(p, k)] = get(counts, (p, k), 0) + 1
    end
    levels = _sort_cats(unique(String[k for k in catkeys if k !== nothing]))
    _check_matrix_columns(length(levels), cat)
    present = unique(popkeys)
    # rows follow the caller's population order (the picker's), then any it didn't name
    want = pop_order === nothing ? String[] :
           String[p isa Tuple ? string(p[end]) : string(p) for p in pop_order]
    rows = vcat(String[p for p in want if p in present], String[p for p in present if !(p in want)])
    rowtot = Dict{String,Int}(); coltot = Dict{String,Int}(); total = 0
    for ((p, k), c) in counts
        rowtot[p] = get(rowtot, p, 0) + c; coltot[k] = get(coltot, k, 0) + c; total += c
    end
    cells = Dict{String,Any}[]
    for p in rows, k in levels
        c = get(counts, (p, k), 0)
        rt = get(rowtot, p, 0); ct = get(coltot, k, 0)
        val = normalize == :row   ? (rt == 0 ? 0.0 : c / rt) :
              normalize == :col   ? (ct == 0 ? 0.0 : c / ct) :
              normalize == :total ? (total == 0 ? 0.0 : c / total) :
              normalize == :enrichment ?
                  ((c == 0 || rt == 0 || ct == 0) ? nothing : log2(c * total / (rt * ct))) :
              Float64(c)
        push!(cells, Dict{String,Any}("x" => k, "y" => p, "value" => val, "count" => c))
    end
    Dict{String,Any}("chartType" => "matrix", "matrixMode" => "composition",
        "xLabels" => levels, "yLabels" => rows, "cells" => cells, "category" => cat,
        "xCounts" => Int[get(coltot, k, 0) for k in levels],
        "normalize" => String(normalize), "valueLabel" => _composition_value_label(normalize),
        "granularity" => String(granularity), "series" => Any[])
end

# ── Named clusters on a frequency chart ──────────────────────────────────────────────
# A frequency chart over a cluster column (`clusters.{suffix}`, `regions.{suffix}`) counts cluster IDs.
# Where the user has NAMED clusters — a cluster population selecting IDs of that column (Directed = IDs
# 3 and 4) — the chart reads the name, and the IDs sharing a name pool into ONE category: "what fraction
# of the OTI tracks are Directed?" is the question; five raw IDs answer a different one. An ID no
# population claims keeps its number. Colour stays the category's own palette slot — a population lends
# its name, never its colour.
#
# PER RUN, never across runs, and the SAME names the viewer colour-by legend reads: each (image,
# segmentation) resolves through `cluster_run_names` (gating/popmanager/cluster_names.jl) — its own
# cluster populations, then, per ID, the names another image of the same clustering run gave. That file
# holds the rule (an image's own name never gains IDs it does not hold; copies that disagree are logged).
# `keys` parallels `imgs` — the `uID` a multi-image frame carries, or "" for a single-image frame.
#
# `nothing` when `measure` is not a cluster column; else `(names, run_of)`: `names[(key, vn)]` is
# `{id key → name}` (absent where nothing names it), `run_of[(key, vn)]` the run id
# (`cluster_recorded_run`; absent for a run that recorded no members) — what the per-image composition
# scopes its categories by.
function _cluster_category_names(imgs, keys, value_names, measure, granularity::Symbol)
    measure === nothing && return nothing
    m = String(measure)
    pt = cluster_column_pop_type(m, granularity)
    pt === nothing && return nothing
    c = ClusterNames(collect(imgs))
    names = Dict{Tuple{String,String},Dict{String,String}}(); run_of = Dict{Tuple{String,String},String}()
    for (img, key) in zip(imgs, keys), vn in unique(resolve_value_name(img, v) for v in value_names)
        rid = cluster_recorded_run(img, vn, pt, m)
        rid === nothing || (run_of[(String(key), vn)] = rid)
        nm = cluster_run_names(c, img, vn, pt, m)
        isempty(nm) || (names[(String(key), vn)] = nm)
    end
    (names = names, run_of = run_of)
end

# The name a row of (key, vn) reads for cluster ID `k`, or `nothing` (it keeps its number).
function _row_cluster_name(named, key, vn, k)
    d = get(named.names, (key, vn), nothing)
    d === nothing ? nothing : get(d, k, nothing)
end

# A chart over images of more than one clustering run of a segmentation: an UNNAMED ID is that
# run's cluster, not the other run's ID of the same number, so it is qualified by the run's members —
# "1 (run a, b)". Every member, not just the first: a run re-run on a subset of its images shares its
# first image with the earlier run. Names are the user's and stay shared.
_run_qualified(k::AbstractString, rid::AbstractString) =
    string(k, " (run ", join(split(last(split(rid, "@"; limit = 2)), ","), ", "), ")")
# a legacy entry recorded no members: its run is unknown, and the segmentation name is not one
_run_qualified(k::AbstractString, ::Nothing) = string(k, " (unrecorded run)")

# The segmentations whose plotted (key, vn) pairs span more than one clustering run. A pair with no
# recorded run (`run_of` has no entry — a legacy clustfeatures entry) counts as one more run beside the
# recorded ones: a recorded run names its members, so it is not the legacy image's run, and pooling
# their bare IDs would merge two runs' unrelated cluster 1s. Legacy pairs together are one run — they
# cannot be told apart.
function _multi_run_segmentations(pairs, run_of)::Set{String}
    runs = Dict{String,Set{Union{Nothing,String}}}()
    for (key, vn) in pairs
        push!(get!(runs, vn, Set{Union{Nothing,String}}()), get(run_of, (key, vn), nothing))
    end
    Set{String}(vn for (vn, r) in runs if length(r) > 1)
end

# The charts that read a categorical measure's levels: the frequency family, and the per-image
# composition (`_composition_frame`) behind box/violin/strip/bar.
const _COMPOSITION_CHARTS = ("boxplot", "violin", "strip", "points", "bar")
const _CATEGORY_LEVEL_CHARTS = ("frequency", _COMPOSITION_CHARTS...)

"""
    _named_cluster_frame(df, imgs, keys, value_names, measure, granularity, chart_type; composition) -> (df, named)

Rewrite a cluster column to the names the user gave its IDs (see `_cluster_category_names`), each row
by its own run's names, so every chart that reads the levels — frequency and the per-image composition —
pools the IDs that share a name (Directed = 3 + 4); an unnamed ID keeps its number — qualified by its run
when the plotted images span more than one run of a segmentation (`_run_qualified`), on a frequency, a
composition heatmap or a per-image composition. Returns a COPY (a `pop_df`
frame may be cached) and `(members, run_of)`: `members` — per `"{key}|{vn}"`, category → the ID keys
pooled under it there — so a linked-brush chip resolves against the TARGET image's own names, and
`run_of` — each (key, vn)'s run, the composition's category scope. The frame comes back untouched when
nothing is renamed, and with `nothing` when the chart doesn't read levels or the column isn't a cluster one.
"""
function _named_cluster_frame(df::DataFrame, imgs, keys, value_names, measure, granularity::Symbol,
                              chart_type::AbstractString; matrix_mode=nothing, category=nothing,
                              composition::Bool=false)
    # a composition heatmap's columns ARE the category's levels — named regions read as their names
    matrix_comp = chart_type == "matrix" && matrix_mode !== nothing && String(matrix_mode) == "composition"
    if matrix_comp
        measure = category
    else
        chart_type in _CATEGORY_LEVEL_CHARTS || return (df, nothing)
    end
    m = measure === nothing ? "" : String(measure)
    (nrow(df) == 0 || !(m in names(df))) && return (df, nothing)
    named = _cluster_category_names(imgs, keys, value_names, m, granularity)
    named === nothing && return (df, nothing)
    members = Dict{String,Dict{String,Set{String}}}()
    has_uid = :uID in propertynames(df); has_vn = :value_name in propertynames(df)
    fallback_vn = resolve_value_name(first(imgs), isempty(value_names) ? nothing : first(value_names))
    # the segmentations whose plotted images span more than one run (`_run_qualified`), a legacy
    # (unrecorded) image counting as a run of its own — on every chart whose categories ARE the levels:
    # a frequency, a composition heatmap, a per-image composition. (A box over the column NOT composed
    # plots the IDs as numbers: nothing to qualify.)
    multi = if matrix_comp || chart_type == "frequency" || (composition && chart_type in _COMPOSITION_CHARTS)
        pairs = Set{Tuple{String,String}}()
        # only rows that carry a cluster ID: an image never clustered for this column plots no ID, so
        # it is no run (else one recorded run's IDs were qualified for nothing)
        for (i, v) in enumerate(df[!, m])
            (ismissing(v) || (v isa Real && !isfinite(v))) && continue
            push!(pairs, (has_uid ? String(df.uID[i]) : "", has_vn ? String(df.value_name[i]) : fallback_vn))
        end
        _multi_run_segmentations(pairs, named.run_of)
    else
        Set{String}()
    end
    claims = (members = members, run_of = named.run_of)
    isempty(named.names) && isempty(multi) && return (df, claims)
    col = Vector{Union{Missing,String}}(undef, nrow(df))
    for (i, v) in enumerate(df[!, m])
        (ismissing(v) || (v isa Real && !isfinite(v))) && (col[i] = missing; continue)
        k = _val_key(v)
        key = has_uid ? String(df.uID[i]) : ""; vn = has_vn ? String(df.value_name[i]) : fallback_vn
        nm = _row_cluster_name(named, key, vn, k)
        if nm === nothing && vn in multi
            col[i] = _run_qualified(_catkey(v), get(named.run_of, (key, vn), nothing))
            push!(get!(get!(members, "$key|$vn", Dict{String,Set{String}}()), col[i], Set{String}()), k)
        elseif nm === nothing
            col[i] = _catkey(v)
        else
            col[i] = nm
            push!(get!(get!(members, "$key|$vn", Dict{String,Set{String}}()), nm, Set{String}()), k)
        end
    end
    out = copy(df); out[!, m] = col
    (out, claims)
end

# `categoryMembers` on the response (`"{uID}|{value_name}"` → name → the IDs pooled under it there; uID
# "" on a single-image plot) lets a linked-brush chip select a named category's rows in its target image.
function _attach_cluster_names!(result::Dict{String,Any}, named)
    (named === nothing || isempty(named.members)) && return result
    result["categoryMembers"] = Dict{String,Dict{String,Vector{String}}}(
        at => Dict(nm => sort!(collect(ids)) for (nm, ids) in per) for (at, per) in named.members)
    result
end

"""
    plot_summary_data(img, pop_type, pops, chart_type; value_name=nothing, granularity=:cell,
                      measure=nothing, nbins=30, normalize=:none) -> Dict
    plot_summary_data(imgs::Vector{CciaImage}, uids, pop_type, pops, chart_type;
                      scope=:per_image, …) -> Dict

Aggregate a summary plot over `pops` (each a series). `chart_type`:
- `"histogram"` — distribution of a continuous `measure` (one shared set of bin edges across all
  series so they are comparable); each series returns per-bin `counts`.
- `"frequency"` — counts per category of a categorical `measure` (e.g. `live.cell.hmm.state.*`);
  shared category axis. `normalize=:fraction` → within-series proportions instead of raw counts.
- `"bar"` — one bar per series: the `mean` of a continuous `measure` (+ `sd`, `n`).
- `"boxplot"` — per-series Tukey box statistics (`q1`/`median`/`q3`, whiskers, `mean`, `n`) of a
  continuous `measure`.

Chart type is **independent of the data source** — any chart works with a single image or a pooled
set (`scope`). E.g. "compare track speed across images X/Y/Z" can be a boxplot, bar, or overlaid
histogram; the same chart works on one image too.

The **multi-image** method pools across images (`uids` parallel to `imgs`; the API passes a
`CciaSet`'s `_images`+`image_uids`); `scope=:per_image` makes each image its own series (compare
images), `scope=:summarised` pools all images into the per-population series (one curve over the set).

`granularity=:track` reads the per-track table (`measure` ∈ `live.track.*`); `:cell` reads the cell
table. Returns a `Dict` ready to JSON-serialise to the `/api/plot_data` response.
"""
# pop_cols to fetch: the measure AND the optional group_by column (so the categorical sub-axis is
# available to `_series_groups`). `nothing` (fetch all) when neither is set.
function _plot_cols(measure, group_by)
    c = String[]
    measure  === nothing || push!(c, String(measure))
    group_by === nothing || push!(c, String(group_by))
    isempty(c) ? nothing : unique(c)
end

# pop_cols for a matrix: every row measure (profile) or the single `measure`, plus the `category`
# column (profile levels / crosstab from_to). `nothing` (fetch all) when neither is set.
function _matrix_cols(measures, measure, category)
    c = String[]
    if measures !== nothing
        append!(c, String[String(m) for m in measures])
        append!(c, bout_count_cols(measures))       # a profile reads bout lengths as clustering did
    elseif measure !== nothing
        push!(c, String(measure))
    end
    # `pop` is the population category (per-population heatmap) — it's added by pop_df itself, not a
    # real table column, so don't list it for the fetch (avoids a spurious "unknown column" warning).
    category === nothing || String(category) == "pop" || push!(c, String(category))
    isempty(c) ? nothing : unique(c)
end

# pop_cols selector shared by all plot_summary_data methods — matrix needs the measure-list + category.
_cols_for(chart_type, measure, group_by, measures, category) =
    chart_type == "matrix" ? _matrix_cols(measures, measure, category) : _plot_cols(measure, group_by)

# The per-CLUSTER heatmap is a matrix over a `clusters.{suffix}` (or `regions.{suffix}` for spatial
# regions) column (root pop) → its frame must span ALL co-clustered segmentations so the signature
# covers the whole run, not just the active value_name (docs/todo/CLUSTER_POOLING_PLAN.md). Returns the
# run suffix when this applies, else nothing (the normal single-value_name pop_df is used). Per-POPULATION
# heatmaps (category="pop", bare cluster-pop paths) already pool via the bare-pop expansion in pop_df, so
# only the root case needs it.
function _cluster_matrix_suffix(chart_type, category, matrix_mode=nothing)::Union{String,Nothing}
    (chart_type == "matrix" && category !== nothing) || return nothing
    # a composition crosses the TICKED populations with the column — never the run-wide root pooling
    (matrix_mode !== nothing && String(matrix_mode) == "composition") && return nothing
    c = String(category)
    for prefix in ("clusters.", "regions.")
        startswith(c, prefix) && return c[ncodeunits(prefix)+1:end]
    end
    nothing
end

# The (segmentation, images, uids) a per-cluster heatmap over run `sfx` pools: the tables of ONE run
# (`cluster_run_tables`) — `value_name`'s when it carries the run on the first image, else
# `cluster_run_anchor`'s. A segmentation clustered separately under the same suffix, or an image
# re-clustered alone since, is another run with unrelated cluster ids.
function _cluster_pool_tables(imgs, uids, sfx, granularity, family, value_name)
    vns = co_clustered_value_names(first(imgs), sfx; granularity=granularity, family=family)
    anchor = (value_name !== nothing && String(value_name) in vns) ? String(value_name) :
             cluster_run_anchor(first(imgs), sfx; granularity=granularity, family=family)
    tabs = cluster_run_tables(imgs, sfx, first(imgs), anchor; granularity=granularity, family=family)
    [(vn, imgs[idx], uids[idx]) for vn in unique(last.(tabs)) for idx in ([i for (i, v) in tabs if v == vn],)]
end

# vcat pop_df across the co-clustered segmentations (`fetch_vn(vn)` returns ONE segmentation's frame —
# `expand_cluster_pops=false`, as the pooling IS the expansion; left on, a bare cluster-pop path pulled
# every co-clustered segmentation into each call, counting each N times).
_pool_co_clustered(vns, fetch_vn)::DataFrame = begin
    frames = DataFrame[]
    for vn in vns; d = fetch_vn(vn); nrow(d) > 0 && push!(frames, d); end
    isempty(frames) ? DataFrame() : reduce((a, b) -> vcat(a, b; cols=:union), frames)
end

# Per-POPULATION cluster heatmap (category="pop", bare cluster-pop paths): the pops must be evaluated
# against a segmentation that actually took part in the clustering run — NOT the drifting *active*
# value_name, which may not be in the run at all (its track/label table then lacks `clusters.{suffix}`,
# which is exactly what produced the `column name :clusters.default not found` crash). Mirror the UMAP
# endpoint's resolution (api/src/gating_api.jl `api_plots_cluster_map`): the run's anchor segmentation
# (`cluster_run_anchor` — one run when two segmentations were clustered separately under the suffix,
# the same one the per-cluster pooling picks). Only kicks in for cluster pop_types with a known suffix and NO explicit value_name — the
# per-cluster path (category="clusters.{suffix}") still pools via `_pool_co_clustered`, and an explicit
# value_name is always honoured.
function _cluster_pop_vn(img, pop_type, value_name, cluster_suffix, granularity)
    (value_name === nothing && _is_cluster_pop_type(pop_type) &&
        cluster_suffix !== nothing && !isempty(String(cluster_suffix))) || return value_name
    cluster_run_anchor(img, String(cluster_suffix); granularity=granularity,
                       family=_cluster_measure_family(pop_type))
end

"""
    plot_summary_data(img, pop_type, pops, chart_type; measure, granularity, …) -> NamedTuple
    plot_summary_data(imgs, uids, pop_type, pops, chart_type; …)                 -> NamedTuple

Compute the data behind an analysis-board **summary plot** (histogram/box/violin/bar/…) for `pops` and
a `measure`, from `pop_df`. Returns the plot-ready series (not a figure). The vector form pools the
same population across images (tagged by `uID`). Use it to reproduce a board plot's numbers in a
notebook; pick `measure` from the population's columns (`pop_df` / `get_measure_summary`).
"""
function plot_summary_data(img::CciaImage, pop_type::PopTypeArg, pops, chart_type::AbstractString;
                           value_name::Union{AbstractString,Nothing}=nothing,
                           granularity::Symbol=:cell, measure::Union{AbstractString,Nothing}=nothing,
                           nbins::Int=30, normalize::Symbol=:none,
                           group_by::Union{AbstractString,Nothing}=nothing, collapse_series::Bool=false,
                           raw_points::Bool=false, max_points::Int=1500, raw::Bool=false, stat_unit::Symbol=:individual, image_agg::Symbol=:mean, composition::Bool=false,
                           per::Union{Nothing,Tuple{<:AbstractString,<:AbstractString}}=nothing,
                           matrix_mode::Union{AbstractString,Nothing}=nothing,
                           measures::Union{Nothing,AbstractVector{<:AbstractString}}=nothing,
                           category::Union{AbstractString,Nothing}=nothing,
                           separator::AbstractString="_", zscore::Bool=false,
                           matrix_normalize::Symbol=:none, tissue_edge::AbstractString="tissue",
                           cluster_suffix::Union{AbstractString,Nothing}=nothing,
                           stats_enabled::Bool=false, stats_test::Symbol=:auto, stats_paired::Bool=false)::Dict{String,Any}
    pops = String.(collect(pops))
    eff_vn = _cluster_pop_vn(img, pop_type, value_name, cluster_suffix, granularity)
    fit = _hmm_profile_fit([img], [eff_vn], chart_type, matrix_mode, category)
    measures = _hmm_profile_rows(measures, fit)
    chart_type == "matrix" && (measures = _named_plot_cols([img], eff_vn, measures; pop_type))
    measure = _named_measure([img], eff_vn, measure; pop_type)
    cols = _cols_for(chart_type, measure, group_by, measures, category)
    sfx = _cluster_matrix_suffix(chart_type, category, matrix_mode)
    df = (sfx !== nothing && _is_cluster_pop_type(pop_type)) ?
        _pool_co_clustered(first.(_cluster_pool_tables([img], [""], sfx, granularity,
                                                       _cluster_measure_family(pop_type), value_name)),
            vn -> pop_df(img, pop_type, pops; value_name=vn, granularity=granularity,
                         pop_cols=cols, raw_channel_names=true, expand_cluster_pops=false)) :
        pop_df(img, pop_type, pops; value_name=eff_vn, granularity=granularity,
               pop_cols=cols, raw_channel_names=(chart_type == "matrix"))
    shares_changed = _freeze_cluster_shares!(df, [img], pop_type, sfx)
    df, named = _named_cluster_frame(df, [img], [""], [eff_vn], measure, granularity, chart_type; matrix_mode=matrix_mode, category=category)
    _attach_shares_changed!(_attach_hmm_fit!(_summary_agg(df, chart_type; measure=measure, granularity=granularity,
                 nbins=nbins, normalize=normalize, by_image=false, group_by=group_by,
                 var_cols=_plot_quantity_set(img, eff_vn, measure, granularity; pop_type), pop_order=pops,
                 collapse_series=collapse_series, raw_points=raw_points, max_points=max_points, raw=raw, stat_unit=stat_unit, image_agg=image_agg, composition=composition, per_counts=_per_counts([img], [""], pop_type, per),
                 matrix_mode=matrix_mode, measures=measures, category=category,
                 separator=separator, zscore=zscore, matrix_normalize=matrix_normalize,
                 stats_enabled=stats_enabled, stats_test=stats_test, stats_paired=stats_paired), fit), shares_changed) |>
        r -> _attach_cluster_names!(r, named) |>
        r -> _maybe_region_density!(r, [img], [""], matrix_mode, category, matrix_normalize, tissue_edge, granularity, [eff_vn]) |>
        r -> _attach_stale_pops!(r, [img], pop_type, pops; default_vn = eff_vn, per, expand = true) |>
        r -> _attach_per!(r, per)
end

# A track run's share rows (`popfrac:`) read back as the run saved them (`freeze_run_pop_fractions!`):
# a cluster pop's rows from its own run, a per-cluster heatmap's (`sfx`, from the category) from that
# run. Any other pop (the root on a board) keeps today's — its tracks need not all be in a run. True
# when today's gates give other shares — the panel says so.
function _freeze_cluster_shares!(df, imgs, pop_type, sfx)::Bool
    (_is_cluster_pop_type(pop_type) && is_track_grained(pop_type)) || return false
    fill_unseen_level_shares!(df, imgs)     # as clustered: a state no cell of an image is in is a share of 0
    freeze_run_pop_fractions!(df, imgs, sfx; pop_type = pop_type)
end

_attach_shares_changed!(result::Dict{String,Any}, changed::Bool) =
    (changed && (result["popFractionsChanged"] = true); result)

# A heatmap names intensity rows by channel NAME (docs/todo/CHANNEL_NAMES_PLAN.md): a legacy raw request
# (`mean_intensity_N`, a saved panel) is named against the first image, and each image's reader resolves
# the name to its own column — so one row averages one marker even where channel order differs. A channel
# an image lacks, or holds twice, throws (the API turns it into a message on the plot). The matrix
# functions name their `measures` once up front (row keys = names), and every multi-image read checks
# its own segmentation again (a co-clustered run reads several).
function _named_plot_cols(imgs, value_name, cols; pop_type = nothing, also = ())
    (cols === nothing || isempty(imgs)) && return cols
    # a branch plot reads the SKELETON table (`{vn}__branch.h5ad`), on the images that have one; `also`: the
    # other skeletons on the plot, which may have been measured with fewer channels
    if pop_type !== nothing && is_branch_grained(pop_type)
        segs = reduce(vcat, (_branch_segments(imgs, vn) for vn in unique([value_name, also...])))
        _named_segment_cols(segs, cols; branch = true)
    else
        _named_segment_cols([(img, resolve_value_name(img, value_name)) for img in imgs], cols)
    end
end

# the same over explicit `(img, value_name)` tables, for a plot that doesn't read every image
function _named_segment_cols(segs, cols; branch::Bool = false)
    r = resolve_segment_channel_columns(segs, cols; branch)
    isempty(r.problems) ||
        throw(ArgumentError("channels don't match across images — " * join(r.problems, "; ")))
    r.names
end

# `raw_channel_names`: a named column comes back under its name either way; one that has to stay raw
# (no names on the first image, a duplicated name, a name a real column carries) must not be renamed
_pop_df_by_channel_name(imgs, uids, pop_type, pops; value_name, pop_cols, kwargs...) =
    pop_df(imgs, uids, pop_type, pops; value_name=value_name, raw_channel_names=true,
           pop_cols=_named_plot_cols(imgs, value_name, pop_cols; pop_type), kwargs...)

function plot_summary_data(imgs::AbstractVector{<:CciaImage}, uids::AbstractVector,
                           pop_type::PopTypeArg, pops, chart_type::AbstractString;
                           scope::Symbol=:per_image,
                           value_name::Union{AbstractString,Nothing}=nothing,
                           granularity::Symbol=:cell, measure::Union{AbstractString,Nothing}=nothing,
                           nbins::Int=30, normalize::Symbol=:none,
                           group_by::Union{AbstractString,Nothing}=nothing, collapse_series::Bool=false,
                           raw_points::Bool=false, max_points::Int=1500, raw::Bool=false, stat_unit::Symbol=:individual, image_agg::Symbol=:mean, composition::Bool=false,
                           per::Union{Nothing,Tuple{<:AbstractString,<:AbstractString}}=nothing,
                           unit_map::Union{Nothing,AbstractDict}=nothing, shared_images::Bool=false,
                           matrix_mode::Union{AbstractString,Nothing}=nothing,
                           measures::Union{Nothing,AbstractVector{<:AbstractString}}=nothing,
                           category::Union{AbstractString,Nothing}=nothing,
                           separator::AbstractString="_", zscore::Bool=false,
                           matrix_normalize::Symbol=:none, tissue_edge::AbstractString="tissue",
                           attr_map::Union{Nothing,AbstractDict}=nothing, attr_order=nothing,
                           cluster_suffix::Union{AbstractString,Nothing}=nothing,
                           stats_enabled::Bool=false, stats_test::Symbol=:auto, stats_paired::Bool=false)::Dict{String,Any}
    pops = String.(collect(pops))
    # per-population cluster heatmap: resolve value_name to the run's segmentation (see _cluster_pop_vn),
    # taking the run from the first image — clustering is set-scope so the value_name set is consistent.
    eff_vn = isempty(imgs) ? value_name :
             _cluster_pop_vn(first(imgs), pop_type, value_name, cluster_suffix, granularity)
    fit = _hmm_profile_fit(imgs, [eff_vn], chart_type, matrix_mode, category)
    measures = _hmm_profile_rows(measures, fit)
    chart_type == "matrix" && (measures = _named_plot_cols(imgs, eff_vn, measures; pop_type))
    measure = _named_measure(imgs, eff_vn, measure; pop_type)
    cols = _cols_for(chart_type, measure, group_by, measures, category)
    sfx = _cluster_matrix_suffix(chart_type, category, matrix_mode)
    # per-cluster heatmap → pool across the run's co-clustered segmentations (clustering is set-scope,
    # so the value_name set is consistent; take it from the first image). Each vn still pools across
    # images via the multi-image pop_df. An explicit value_name pools only ITS run's tables
    # (`_cluster_pool_tables`).
    pool = (sfx !== nothing && _is_cluster_pop_type(pop_type) && !isempty(imgs)) ?
        _cluster_pool_tables(imgs, collect(uids), sfx, granularity, _cluster_measure_family(pop_type), value_name) :
        nothing
    df = pool !== nothing ?
        _pool_co_clustered(pool,
            ((vn, ims, us),) -> _pop_df_by_channel_name(ims, us, pop_type, pops; value_name=vn, granularity=granularity,
                         pop_cols=cols, expand_cluster_pops=false)) :
        chart_type == "matrix" ?
        _pop_df_by_channel_name(imgs, uids, pop_type, pops; value_name=eff_vn, granularity=granularity,
                                pop_cols=cols) :
        pop_df(imgs, uids, pop_type, pops; value_name=eff_vn, granularity=granularity, pop_cols=cols)
    shares_changed = _freeze_cluster_shares!(df, imgs, pop_type, sfx)
    df, named = _named_cluster_frame(df, imgs, uids, [eff_vn], measure, granularity, chart_type; matrix_mode=matrix_mode, category=category,
                                     composition=composition)
    result = _summary_agg(df, chart_type; measure=measure, granularity=granularity,
                          nbins=nbins, normalize=normalize, by_image=(scope == :per_image),
                          group_by=group_by, var_cols=_plot_quantity_set(imgs, eff_vn, measure, granularity; pop_type), pop_order=pops,
                          collapse_series=collapse_series,
                          raw_points=raw_points, max_points=max_points, raw=raw, stat_unit=stat_unit, image_agg=image_agg, composition=composition, per_counts=_per_counts(imgs, uids, pop_type, per), unit_map=unit_map, shared_images=shared_images,
                          matrix_mode=matrix_mode, measures=measures, category=category,
                          separator=separator, zscore=zscore, matrix_normalize=matrix_normalize,
                          attr_map=attr_map, attr_order=attr_order,
                          level_runs=named === nothing ? nothing : named.run_of,
                          stats_enabled=stats_enabled, stats_test=stats_test, stats_paired=stats_paired)
    result["scope"] = String(scope)
    _attach_per!(result, per)
    _attach_hmm_fit!(result, fit)
    _attach_shares_changed!(result, shares_changed)
    _attach_cluster_names!(result, named)
    _attach_stale_pops!(result, imgs, pop_type, pops; default_vn = eff_vn, per, expand = true)
    _maybe_region_density!(result, imgs, uids, matrix_mode, category, matrix_normalize, tissue_edge, granularity, [eff_vn])
end

# ── Multiple SEGMENTATIONS on one plot ────────────────────────────────────────────
# A "target" is a `(value_name, pop)` pair — a population from a specific segmentation. Plotting
# several lets the user overlay populations drawn on DIFFERENT segmentations (e.g. `/T cells` from
# the `base` labels next to `/macrophages` from `nuc`). Targets are grouped by `value_name`, each
# group read through `pop_df` with that segmentation, then `vcat`-ed into one frame. `_series_groups`
# keys by `(uID, value_name, pop)`, so each (segmentation, pop) — and each image, when cross-image —
# becomes its own series. Series axis is category-sorted by `_series_groups` (`_sort_cats`), so the
# order/colouring is stable across runs regardless of the caller's target list order.

# ── Interaction matrix (a PRECOMPUTED, per-population-PAIR statistic) ─────────────────────────────
#
# The third matrix shape. `profile`/`crosstab` aggregate a `pop_df` frame; this one has no frame at all —
# `spatialAnalysis.neighbourStats` already computed it and wrote `spatialStats/{suffix}.json`. It is a
# population × population grid of the CODEX contact log-odds plus the permutation z/p.
#
# It lives here, behind the ONE aggregator, rather than in a bespoke route + component (which is what it
# had, and what `docs/PLOTS.md` → *Hosting* forbids): the plot is then an ordinary registry spec rendered
# by SummaryPanel/PlotChart, so it duplicates, arranges, exports and goes on the Analysis board like
# everything else. Reads through the package's `contact_matrix` — the SAME reader MCP uses; no second
# copy of the sidecar format.
#
# `value` is the log-odds (the effect size, diverging around 0). `count` carries the observed contacts so
# a tooltip/CSV keeps the raw number, and `zScore`/`pValue` ride along per cell so significance is
# available to the renderer without a second request.
function _interaction_matrix(img::CciaImage; suffix::AbstractString="")
    m = contact_matrix(img; suffix = suffix)
    labels = String[String(b) for b in m.basis]
    byxy = Dict{Tuple{String,String},Any}()
    for c in m.cells; byxy[(String(c.x), String(c.y))] = c; end
    stats = _collect_contact_stats(img)
    idx = findfirst(s -> s.suffix == m.suffix, stats)
    pairstat = Dict{Tuple{String,String},Any}()
    if idx !== nothing
        for p in stats[idx].pairs
            pairstat[(p.popA, p.popB)] = p
            pairstat[(p.popB, p.popA)] = p
        end
    end
    cells = Any[]
    for y in labels, x in labels
        c = get(byxy, (x, y), nothing); c === nothing && continue
        p = get(pairstat, (x, y), nothing)
        push!(cells, Dict{String,Any}("x" => x, "y" => y, "value" => c.value,
            "count" => p === nothing ? nothing : p.observed,
            "zScore" => p === nothing ? nothing : p.zScore,
            "pValue" => p === nothing ? nothing : p.pValue,
            # the star ladder from the SAME function the hypothesis-test path uses (stats.jl
            # `_significance`) — a second ladder in the renderer would be a fork waiting to disagree
            "significance" => (p === nothing || p.pValue === nothing) ? "" : _significance(p.pValue)))
    end
    Dict{String,Any}("chartType" => "matrix", "matrixMode" => "interaction",
        "xLabels" => labels, "yLabels" => labels, "cells" => cells,
        "valueLabel" => "log-odds", "suffix" => m.suffix,
        "nullNote" => idx === nothing ? "" : null_model_note(stats[idx].stratify),
        "suffixes" => String[String(s) for s in m.suffixes],
        "nCells" => m.nCells, "nEdges" => m.nEdges,
        "granularity" => "cell", "series" => Any[])
end

# ── Proximity matrix (a PRECOMPUTED population × distance-band grid) ─────────────────────────────
#
# `spatialAnalysis.proximityProfile` wrote, per image, each population's log2 enrichment in distance
# bands around a structure (`proximity/{suffix}.json`). Rows = the run's populations, columns = its bands
# (nearest first), value = the MEAN enrichment over the selected images that have the run — unlike the
# interaction matrix, every image's grid has the same rows and columns, so the mean is well defined.
# `count` sums the cells behind each cell; `nImages` says how many images went into the mean. Only runs
# that measured the SAME thing are averaged (`matching_run_images`, the most common structure, counted
# and reference populations and bands); a same-named run built differently is left out and counted in
# `nSkipped`, which the panel shows. Comparing groups of images is the per-image metric plot
# (`image_metrics.jl`, source `proximityProfile`). The SAME response draws the wave line (chart `wave`):
# each cell carries its band's `lo`/`hi` (signed µm for a region-edge run, `signed` = true) and the mean
# `share` (and `density`, when the run measured band areas), so the line needs no second reader.
function _proximity_matrix(imgs::AbstractVector{<:CciaImage}; suffix::AbstractString = "")
    src = IMAGE_METRIC_SOURCES["proximityProfile"]
    chosen, suffixes = _image_metric_run(imgs, src, suffix)
    keep, n_skipped = matching_run_images(imgs, src, chosen)
    rows = String[]; cols = String[]
    acc = Dict{Tuple{String,String},Vector{Float64}}(); counts = Dict{Tuple{String,String},Int}()
    shares = Dict{Tuple{String,String},Vector{Float64}}()
    dens = Dict{Tuple{String,String},Vector{Float64}}(); density_units = Set{String}()
    band_lo = Dict{String,Any}(); band_hi = Dict{String,Any}()
    n_images = 0; signed = false; edge_name = ""
    for (img, k) in zip(imgs, keep)
        k || continue
        runs = _collect_proximity_stats(img)
        run = runs[findfirst(r -> r.suffix == chosen, runs)]
        n_images += 1
        signed = run.distanceSource == "regionEdge"; edge_name = run.edgeName
        run.densityUnit === nothing || push!(density_units, run.densityUnit)
        for r in run.records
            pop, band = String(r[:pop]), String(r[:band])
            pop in rows || push!(rows, pop); band in cols || push!(cols, band)
            band_lo[band] = get(r, :lo, nothing); band_hi[band] = get(r, :hi, nothing)
            v = _metric_value(get(r, :log2Enrichment, nothing))
            isnan(v) || push!(get!(acc, (band, pop), Float64[]), v)
            f = _metric_value(get(r, :fraction, nothing))
            isnan(f) || push!(get!(shares, (band, pop), Float64[]), f)
            dv = _metric_value(get(r, :density, nothing))
            isnan(dv) || push!(get!(dens, (band, pop), Float64[]), dv)
            counts[(band, pop)] = get(counts, (band, pop), 0) + Int(something(get(r, :n, 0), 0))
        end
    end
    # density: over the images whose run measured band areas (`nDensityImages`); per mm² and per mm³
    # (a 2D and a stack run of one name) do not average, so then there is none
    density_unit = length(density_units) == 1 ? only(density_units) : nothing
    density_unit === nothing && empty!(dens)
    # `lo`/`hi` place a band on the distance axis (the wave line); `share` is the mean share in it
    cells = Any[Dict{String,Any}("x" => x, "y" => y, "value" => mean(acc[(x, y)]),
                                 "count" => counts[(x, y)], "nImages" => length(acc[(x, y)]),
                                 "lo" => band_lo[x], "hi" => band_hi[x],
                                 "share" => isempty(get(shares, (x, y), Float64[])) ? nothing : mean(shares[(x, y)]),
                                 "density" => isempty(get(dens, (x, y), Float64[])) ? nothing : mean(dens[(x, y)]),
                                 "nDensityImages" => length(get(dens, (x, y), Float64[])))
                for y in rows for x in cols if !isempty(get(acc, (x, y), Float64[]))]
    Dict{String,Any}("chartType" => "matrix", "matrixMode" => "proximity",
        "xLabels" => cols, "yLabels" => rows, "cells" => cells, "valueLabel" => "log2 enrichment",
        "suffix" => chosen, "suffixes" => suffixes, "nImages" => n_images, "nSkipped" => n_skipped,
        # a region-edge run: the axis is signed (negative inside) and 0 is the edge
        "signed" => signed, "edgeName" => edge_name,
        # each cell's mean `density` (cells per mm² / mm³ of the band's area), when the run measured one
        "densityUnit" => density_unit,
        "bandLo" => Any[band_lo[c] for c in cols], "bandHi" => Any[band_hi[c] for c in cols],
        "granularity" => "cell", "series" => Any[])
end

# One interaction PAIR across images is a per-image metric: `image_metric_summary` with source
# `neighbourStats` (app/src/plotting/image_metrics.jl).

# group `(value_name, pop)` targets → ordered [(value_name, [pop…])]; vcat per-vn frames (cols union).
# One read holds each cell once, so a cell two of its populations share goes to one of them (the deeper, or
# the first listed). `whole_pops`: each population is read on its own and keeps all its cells.
function _targets_frame(targets, fetch_vn; whole_pops::Bool = false)::DataFrame
    if whole_pops
        frames = [fetch_vn(String(vn), [String(pop)]) for (vn, pop) in unique(targets)]
        return reduce((a, b) -> vcat(a, b; cols=:union), filter!(d -> nrow(d) > 0, frames); init = DataFrame())
    end
    order = String[]; byvn = Dict{String,Vector{String}}()
    for (vn, pop) in targets
        v = String(vn)
        haskey(byvn, v) || (push!(order, v); byvn[v] = String[])
        push!(byvn[v], String(pop))
    end
    frames = DataFrame[]
    for vn in order
        d = fetch_vn(vn, byvn[vn])
        nrow(d) == 0 || push!(frames, d)
    end
    isempty(frames) ? DataFrame() : reduce((a, b) -> vcat(a, b; cols=:union), frames)
end

# Whole populations are for series side by side. Where the plot pools its populations (one grid, one series),
# a shared cell would count twice.
_reads_whole_pops(whole_pops, chart_type, collapse_series) = whole_pops && !collapse_series && chart_type != "matrix"

# single image, multiple segmentations (one series per (value_name, pop)).
function plot_summary_data(img::CciaImage, pop_type::PopTypeArg,
                           targets::AbstractVector{<:Tuple}, chart_type::AbstractString;
                           granularity::Symbol=:cell, measure::Union{AbstractString,Nothing}=nothing,
                           nbins::Int=30, normalize::Symbol=:none,
                           group_by::Union{AbstractString,Nothing}=nothing, collapse_series::Bool=false,
                           raw_points::Bool=false, max_points::Int=1500, raw::Bool=false, stat_unit::Symbol=:individual, image_agg::Symbol=:mean, composition::Bool=false,
                           per::Union{Nothing,Tuple{<:AbstractString,<:AbstractString}}=nothing,
                           matrix_mode::Union{AbstractString,Nothing}=nothing,
                           measures::Union{Nothing,AbstractVector{<:AbstractString}}=nothing,
                           category::Union{AbstractString,Nothing}=nothing,
                           separator::AbstractString="_", zscore::Bool=false,
                           matrix_normalize::Symbol=:none, tissue_edge::AbstractString="tissue",
                           stats_suffix::AbstractString="", whole_pops::Bool=false,
                           stats_enabled::Bool=false, stats_test::Symbol=:auto, stats_paired::Bool=false)::Dict{String,Any}
    # A PRECOMPUTED per-population-PAIR statistic has no pop_df frame — it comes from the
    # `spatialStats/{suffix}.json` sidecar. Intercept before any membership work (see _interaction_matrix).
    chart_type == "matrix" && matrix_mode !== nothing && String(matrix_mode) == "interaction" &&
        return _interaction_matrix(img; suffix = stats_suffix)
    chart_type == "matrix" && matrix_mode !== nothing && String(matrix_mode) == "proximity" &&
        return _proximity_matrix([img]; suffix = stats_suffix)
    # the HMM state-count comparison reads the runs' fit records, not cells (hmm_fit_curve.jl)
    chart_type == "elbow" && return hmm_fit_curve_data([img])
    fit = _hmm_profile_fit([img], unique(first.(targets)), chart_type, matrix_mode, category)
    measures = _hmm_profile_rows(measures, fit)
    chart_type == "matrix" && !isempty(targets) && (measures = _named_plot_cols([img], first(targets)[1], measures; pop_type, also = first.(targets)))
    isempty(targets) || (measure = _named_measure([img], first(targets)[1], measure; pop_type, also = first.(targets)))
    pcols = _cols_for(chart_type, measure, group_by, measures, category)
    # expand_cluster_pops=false: each target IS a (segmentation, population) pair the user ticked in
    # the picker, so a bare cluster/region path must resolve under THAT segmentation only. With the
    # run-wide expansion on, ticking 3 region pops under `B` also plotted `T`'s (see pop_df).
    df = _targets_frame(targets, (vn, pops) ->
        pop_df(img, pop_type, pops; value_name=vn, granularity=granularity,
               pop_cols=pcols, raw_channel_names=(chart_type == "matrix"), expand_cluster_pops=false);
        whole_pops = _reads_whole_pops(whole_pops, chart_type, collapse_series))
    shares_changed = _freeze_cluster_shares!(df, [img], pop_type, _cluster_matrix_suffix(chart_type, category, matrix_mode))
    df, named = _named_cluster_frame(df, [img], [""], first.(targets), measure, granularity, chart_type; matrix_mode=matrix_mode, category=category)
    _attach_shares_changed!(_attach_hmm_fit!(_summary_agg(df, chart_type; measure=measure, granularity=granularity,
                 nbins=nbins, normalize=normalize, by_image=false, group_by=group_by,
                 var_cols=_targets_quantity_set(img, targets, measure, granularity; pop_type),
                 pop_order=targets, collapse_series=collapse_series, raw_points=raw_points, max_points=max_points, raw=raw, stat_unit=stat_unit, image_agg=image_agg, composition=composition, per_counts=_per_counts([img], [""], pop_type, per),
                 matrix_mode=matrix_mode, measures=measures, category=category,
                 separator=separator, zscore=zscore, matrix_normalize=matrix_normalize,
                 stats_enabled=stats_enabled, stats_test=stats_test, stats_paired=stats_paired), fit), shares_changed) |>
        r -> _attach_cluster_names!(r, named) |>
        r -> _maybe_region_density!(r, [img], [""], matrix_mode, category, matrix_normalize, tissue_edge, granularity, first.(targets)) |>
        r -> _attach_stale_pops!(r, [img], pop_type, _target_refs(targets); per) |>
        r -> _attach_per!(r, per)
end

# multiple images AND multiple segmentations. `scope=:per_image` → one series per image per
# (value_name, pop); `scope=:summarised` → pool the images per (value_name, pop).
function plot_summary_data(imgs::AbstractVector{<:CciaImage}, uids::AbstractVector,
                           pop_type::PopTypeArg, targets::AbstractVector{<:Tuple},
                           chart_type::AbstractString; scope::Symbol=:per_image,
                           granularity::Symbol=:cell, measure::Union{AbstractString,Nothing}=nothing,
                           nbins::Int=30, normalize::Symbol=:none,
                           group_by::Union{AbstractString,Nothing}=nothing, collapse_series::Bool=false,
                           raw_points::Bool=false, max_points::Int=1500, raw::Bool=false, stat_unit::Symbol=:individual, image_agg::Symbol=:mean, composition::Bool=false,
                           per::Union{Nothing,Tuple{<:AbstractString,<:AbstractString}}=nothing,
                           unit_map::Union{Nothing,AbstractDict}=nothing, shared_images::Bool=false,
                           matrix_mode::Union{AbstractString,Nothing}=nothing,
                           measures::Union{Nothing,AbstractVector{<:AbstractString}}=nothing,
                           category::Union{AbstractString,Nothing}=nothing,
                           separator::AbstractString="_", zscore::Bool=false,
                           matrix_normalize::Symbol=:none, tissue_edge::AbstractString="tissue",
                           attr_map::Union{Nothing,AbstractDict}=nothing, attr_order=nothing,
                           stats_suffix::AbstractString="", whole_pops::Bool=false,
                           stats_enabled::Bool=false, stats_test::Symbol=:auto, stats_paired::Bool=false)::Dict{String,Any}
    # The interaction matrix belongs to ONE image's sidecar (it is a per-image statistic), so a
    # cross-image request shows the first selected image's — never a silent pool of incomparable runs.
    if chart_type == "matrix" && matrix_mode !== nothing && String(matrix_mode) == "interaction"
        isempty(imgs) && return Dict{String,Any}(
            "chartType" => "matrix", "matrixMode" => "interaction",
            "xLabels" => String[], "yLabels" => String[], "cells" => Any[], "series" => Any[])
        return _interaction_matrix(first(imgs); suffix = stats_suffix)
    end
    chart_type == "matrix" && matrix_mode !== nothing && String(matrix_mode) == "proximity" &&
        return _proximity_matrix(imgs; suffix = stats_suffix)
    # every recorded HMM run on the selected images, as state-count curves (hmm_fit_curve.jl)
    if chart_type == "elbow"
        result = hmm_fit_curve_data(imgs); result["scope"] = String(scope)
        return result
    end
    fit = _hmm_profile_fit(imgs, unique(first.(targets)), chart_type, matrix_mode, category)
    measures = _hmm_profile_rows(measures, fit)
    chart_type == "matrix" && !isempty(targets) && (measures = _named_plot_cols(imgs, first(targets)[1], measures; pop_type, also = first.(targets)))
    isempty(targets) || (measure = _named_measure(imgs, first(targets)[1], measure; pop_type, also = first.(targets)))
    pcols = _cols_for(chart_type, measure, group_by, measures, category)
    # see the single-image form above — a picked (segmentation, population) pair is explicit
    df = _targets_frame(targets, (vn, pops) -> chart_type == "matrix" ?
        _pop_df_by_channel_name(imgs, uids, pop_type, pops; value_name=vn, granularity=granularity,
                                pop_cols=pcols, expand_cluster_pops=false) :
        pop_df(imgs, uids, pop_type, pops; value_name=vn, granularity=granularity, pop_cols=pcols,
               expand_cluster_pops=false);
        whole_pops = _reads_whole_pops(whole_pops, chart_type, collapse_series))
    shares_changed = _freeze_cluster_shares!(df, imgs, pop_type, _cluster_matrix_suffix(chart_type, category, matrix_mode))
    df, named = _named_cluster_frame(df, imgs, uids, first.(targets), measure, granularity, chart_type; matrix_mode=matrix_mode, category=category,
                                     composition=composition)
    result = _summary_agg(df, chart_type; measure=measure, granularity=granularity,
                          nbins=nbins, normalize=normalize, by_image=(scope == :per_image),
                          group_by=group_by,
                          var_cols=_targets_quantity_set(imgs, targets, measure, granularity; pop_type),
                          pop_order=targets, collapse_series=collapse_series,
                          raw_points=raw_points, max_points=max_points, raw=raw, stat_unit=stat_unit, image_agg=image_agg, composition=composition, per_counts=_per_counts(imgs, uids, pop_type, per), unit_map=unit_map, shared_images=shared_images,
                          matrix_mode=matrix_mode, measures=measures, category=category,
                          separator=separator, zscore=zscore, matrix_normalize=matrix_normalize,
                          attr_map=attr_map, attr_order=attr_order,
                          level_runs=named === nothing ? nothing : named.run_of,
                          stats_enabled=stats_enabled, stats_test=stats_test, stats_paired=stats_paired)
    result["scope"] = String(scope)
    _attach_per!(result, per)
    _attach_hmm_fit!(result, fit)
    _attach_shares_changed!(result, shares_changed)
    _attach_cluster_names!(result, named)
    _attach_stale_pops!(result, imgs, pop_type, _target_refs(targets); per)
    _maybe_region_density!(result, imgs, uids, matrix_mode, category, matrix_normalize, tissue_edge, granularity, first.(targets))
end
