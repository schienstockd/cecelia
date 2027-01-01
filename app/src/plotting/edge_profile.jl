# ── Measure along the edge: any per-cell measure summarised along the signed distance to a region edge ──
#
# The live half of spatial waves (docs/todo/SPATIAL_WAVES_PLAN.md), and it works on static images too: how
# speed, an HMM state or a cluster label (live), or a marker's intensity (static), changes from deep inside a
# region, across its edge, to outside. The axis is a `spatialAnalysis.regionEdge` run's two columns read as
# one signed distance (`signed_edge_distance`: negative inside, positive outside), never stored.
#
# Bands run symmetrically from the edge: band k on either side holds |d| ∈ [k·w, (k+1)·w), so the edge
# is always a band boundary (an inside cell exactly on it, d = -0, stays inside). A numeric measure gives
# the mean and spread per band, a categorical one the fraction per category per band; both report n.
#
# The unit. Live data has one row per cell-FRAME, so a plain mean lets a cell that dwells in a band for
# 100 frames count 100 times. `weighting = :track` (the default) averages each track's own value within a
# band first, then averages the tracks: n is tracks, the spread is between tracks. An untracked cell (no
# `track_id`, or ≤ 0) is its own unit. Static data has no `track_id`, so it falls back to cells; the
# response says which weighting was applied. `:cell` weights every cell-frame equally.
#
# Plotted through the one aggregator route (`/api/plot_data`, chartType "edge"); the spec is
# `plotDefinitions/edge_profile.json`. Pure over the frame (`edge_profile_summary`) so it tests headless.

using DataFrames: DataFrame, nrow, rename!

const EDGE_WEIGHTINGS = (:track, :cell)
const EDGE_SIGNED_COL = "__signed_edge_dist"
const EDGE_UNIT_COL = "__edge_unit"

"""
    edge_band(d, width) -> Int | nothing

The band of signed distance `d`: k ≥ 0 outside (|d| ∈ [k·w, (k+1)·w)), -(k+1) inside. `nothing` for NaN.
"""
function edge_band(d::Real, width::Real)
    isfinite(d) || return nothing
    k = floor(Int, abs(d) / width)
    signbit(d) ? -(k + 1) : k
end

# a band's x extent and centre: band b spans [b·w, (b+1)·w] on the signed axis (inside bands are negative),
# clipped at ±max_dist, so the outermost band of a cap that isn't a multiple of w is drawn where its
# cells are (width 10, max 15: band 1 is 10–15, centred at 12.5), not at its full extent
function _band_rec(b::Int, w::Float64, max_dist = nothing)
    lo, hi = b * w, (b + 1) * w
    max_dist === nothing || ((lo, hi) = (max(lo, -Float64(max_dist)), min(hi, Float64(max_dist))))
    Dict{String,Any}("band" => b, "lo" => lo, "hi" => hi, "x" => (lo + hi) / 2)
end

# the band of `d` under a cap: a cell exactly at a cap that is a band edge (|d| = max = k·w) belongs to the
# last band inside the cap, not to an empty band starting at the cap
function _capped_band(d::Float64, width::Float64, max_dist)
    b = edge_band(d, width)
    (b === nothing || max_dist === nothing || abs(d) < max_dist) && return b
    abs(d) / width == round(abs(d) / width) && abs(d) > 0 ? (b >= 0 ? b - 1 : b + 1) : b
end

function _check_edge_params(width, max_dist, weighting)
    (width isa Real && isfinite(width) && width > 0) ||
        throw(ArgumentError("band width must be a positive number of µm (got $(repr(width)))"))
    (max_dist === nothing || (max_dist isa Real && isfinite(max_dist) && max_dist > 0)) ||
        throw(ArgumentError("max distance must be a positive number of µm or unset (got $(repr(max_dist)))"))
    weighting in EDGE_WEIGHTINGS || throw(ArgumentError("weighting must be track or cell (got $(repr(weighting)))"))
end

# rows → band => unit => values; rows past `max_dist`, with no distance, or with no value are dropped
function _band_units(dist, vals, units, width, max_dist, keep)
    out = Dict{Int,Dict{Any,Vector{Any}}}()
    for i in eachindex(dist)
        d = dist[i]; v = vals[i]
        (d === missing || v === missing || !keep(v)) && continue
        max_dist === nothing || abs(d) <= max_dist || continue
        b = _capped_band(Float64(d), width, max_dist); b === nothing && continue
        push!(get!(get!(out, b, Dict{Any,Vector{Any}}()), units === nothing ? i : units[i], Any[]), v)
    end
    out
end

_isfin(v) = v isa Real && isfinite(v)

"""
    edge_profile_numeric(dist, vals, units; width, max_dist=nothing) -> Vector{Dict}

Per band (sorted by distance): `mean`, `sd`, `sem`, `ci95` over the UNITS (each unit's own mean within the
band; `units === nothing` = every row is a unit), `n` units and `nObs` rows.
"""
function edge_profile_numeric(dist, vals, units; width::Real, max_dist = nothing)
    _check_edge_params(width, max_dist, :cell)
    bu = _band_units(dist, vals, units, Float64(width), max_dist, _isfin)
    map(sort!(collect(keys(bu)))) do b
        ums = Float64[mean(Float64.(vs)) for vs in values(bu[b])]
        n = length(ums); sd = n < 2 ? NaN : std(ums); sem = n < 2 ? NaN : sd / sqrt(n)
        merge(_band_rec(b, Float64(width), max_dist),
              Dict{String,Any}("mean" => mean(ums), "sd" => sd, "sem" => sem, "ci95" => 1.96 * sem,
                               "n" => n, "nObs" => sum(length, values(bu[b]))))
    end
end

"""
    edge_profile_categorical(dist, cats, units; width, categories, max_dist=nothing) -> Vector{Dict}

Per band: `fractions` aligned to `categories` — the mean over units of each unit's own category shares in
the band (each unit sums to 1, so the band does too) — plus `n` units and `nObs` rows. `cats` holds the
category keys (`nothing` = no value).
"""
function edge_profile_categorical(dist, cats, units; width::Real, categories::AbstractVector{<:AbstractString},
                                  max_dist = nothing)
    _check_edge_params(width, max_dist, :cell)
    idx = Dict(c => i for (i, c) in enumerate(categories))
    bu = _band_units(dist, cats, units, Float64(width), max_dist, v -> v !== nothing && haskey(idx, v))
    map(sort!(collect(keys(bu)))) do b
        acc = zeros(length(categories))
        for vs in values(bu[b])
            cnt = zeros(Int, length(categories))
            for v in vs; cnt[idx[v]] += 1; end
            acc .+= cnt ./ length(vs)
        end
        n = length(bu[b])
        merge(_band_rec(b, Float64(width), max_dist),
              Dict{String,Any}("fractions" => acc ./ n, "n" => n, "nObs" => sum(length, values(bu[b]))))
    end
end

# the unit key per row: a track within its image and segmentation, or the row itself when untracked
function _edge_units(df::DataFrame)
    "track_id" in names(df) || return nothing
    uid = "uID" in names(df) ? df.uID : fill("", nrow(df))
    vn = "value_name" in names(df) ? df.value_name : fill("", nrow(df))
    Any[is_track_id(t) ? (String(uid[i]), String(vn[i]), Int(t)) : i for (i, t) in enumerate(df.track_id)]
end

"""
    edge_profile_summary(df; measure, width, max_dist=nothing, weighting=:track, by_image=false,
                         attr_map=nothing, pop_order=nothing, attr_order=nothing, var_cols=Set()) -> Dict

The plot response from a frame carrying `pop`/`value_name` (+ `uID`, `track_id`), the `measure` and the signed
distance in `EDGE_SIGNED_COL`. Series follow the compare modes like every summary plot (`_series_groups`).
"""
function edge_profile_summary(df::DataFrame; measure::AbstractString, width::Real, max_dist = nothing,
                              weighting::Symbol = :track, by_image::Bool = false,
                              attr_map = nothing, pop_order = nothing, attr_order = nothing,
                              var_cols = Set{String}())::Dict{String,Any}
    _check_edge_params(width, max_dist, weighting)
    m = String(measure)
    has = nrow(df) > 0 && m in names(df)
    categorical = has && !_is_var_measure(var_cols, m) && _is_categorical_col(df[!, m], m)
    applied = weighting == :track && has && "track_id" in names(df) ? :track : :cell
    if has && applied == :track
        df = copy(df); df[!, EDGE_UNIT_COL] = _edge_units(df)
    end
    keyof(v) = (v === missing || (v isa Real && !isfinite(v))) ? nothing : _catkey(v)
    cats = categorical ? _sort_cats(unique(String[k for k in keyof.(df[!, m]) if k !== nothing])) : String[]
    groups = has ? _series_groups(df; by_image = by_image, attr_map = attr_map, pop_order = pop_order,
                                  attr_order = attr_order) : NamedTuple[]
    series = map(groups) do g
        d = g.sub[!, EDGE_SIGNED_COL]; u = applied == :track ? g.sub[!, EDGE_UNIT_COL] : nothing
        bands = categorical ?
            edge_profile_categorical(d, keyof.(g.sub[!, m]), u; width, categories = cats, max_dist) :
            edge_profile_numeric(d, g.sub[!, m], u; width, max_dist)
        Dict{String,Any}("pop" => g.sid, "value_name" => g.vn, "uID" => g.uid, "group" => "",
                         "edgeBands" => bands, "n" => sum(b -> b["n"], bands; init = 0))
    end
    Dict{String,Any}("chartType" => "edge", "measure" => m,
                     "measureType" => categorical ? "categorical" : "numeric", "granularity" => "cell",
                     "categories" => cats, "bandWidth" => Float64(width),
                     "maxDist" => max_dist === nothing ? nothing : Float64(max_dist),
                     "weighting" => String(applied), "series" => series)
end

"""
    edge_profile_data(imgs, uids, pop_type, targets; edge="", measure, band_width, max_dist=nothing,
                      weighting=:track, scope=:per_image, attr_map=nothing, attr_order=nothing) -> Dict

"Measure along the edge": `measure` of the `targets` populations (`(value_name, pop)` pairs) binned by signed
distance to the `regionEdge` run `edge` (the first run on the images when ""). One row per cell — per
cell-frame on a movie. `scope`/`attr_map` are the summary plots' compare modes. The response lists every
edge run on the images (`suffixes`, the run picker) and how many images lacked the run (`nSkipped`).
A channel `measure` is matched by name across the tables that hold the run (a raw column is named by the
first of them); one that lacks it throws, as on the summary plots.
"""
function edge_profile_data(imgs::AbstractVector{<:CciaImage}, uids::AbstractVector, pop_type::PopTypeArg,
                           targets::AbstractVector{<:Tuple}; edge::AbstractString = "",
                           measure::AbstractString, band_width::Real, max_dist = nothing,
                           weighting::Symbol = :track, scope::Symbol = :per_image,
                           attr_map = nothing, attr_order = nothing)::Dict{String,Any}
    _check_edge_params(band_width, max_dist, weighting)
    isempty(measure) && throw(ArgumentError("measure along the edge needs a measure"))
    runs = sort!(unique(reduce(vcat, (img_region_edge_suffixes(im) for im in imgs); init = String[])))
    chosen = isempty(edge) ? (isempty(runs) ? "" : first(runs)) : String(edge)
    frames = DataFrame[]; skipped = Set{String}()
    m = String(measure); var_cols = Set{String}()
    dot = findfirst(==('.'), m); ns = dot === nothing ? nothing : m[1:prevind(m, dot)]
    segs = NamedTuple[]
    for (img, uid) in zip(imgs, uids), vn in unique(String[String(t[1]) for t in targets])
        img_has_value_name(img, vn) || continue
        obs = String.(col_names(label_props(img; value_name = vn); data_type = :obs))
        cols = isempty(chosen) ? nothing : region_edge_columns(obs, chosen; prefer_ns = ns)
        cols === nothing && (push!(skipped, String(uid)); continue)
        push!(segs, (; img, uid, vn, obs, cols))
    end
    # one name for every table read, so each image gives the same marker and one that lacks it throws
    m = only(_named_segment_cols([(s.img, s.vn) for s in segs], [m]))
    for (; img, uid, vn, obs, cols) in segs
        union!(var_cols, _var_measure_set(img, vn))
        want = filter(!isempty, unique(String[m, cols[1], something(cols[2], ""), ("track_id" in obs ? "track_id" : "")]))
        pops = String[String(t[2]) for t in targets if String(t[1]) == vn]
        # `raw_channel_names`: a measure that has to stay raw comes back as `m` too (`_pop_df_by_channel_name`)
        d = pop_df(img, pop_type, pops; value_name = vn, granularity = :cell,
                   pop_cols = want, raw_channel_names = true, expand_cluster_pops = false)
        (nrow(d) == 0 || !(cols[1] in names(d))) && continue
        d[!, EDGE_SIGNED_COL] = signed_edge_distance(d[!, cols[1]], cols[2] === nothing ? nothing : d[!, cols[2]])
        d[!, :uID] = fill(String(uid), nrow(d))
        push!(frames, d[!, intersect(["pop", "value_name", "uID", "track_id", m, EDGE_SIGNED_COL], names(d))])
    end
    df = isempty(frames) ? DataFrame() : reduce((a, b) -> vcat(a, b; cols = :union), frames)
    r = edge_profile_summary(df; measure = m, width = band_width, max_dist, weighting,
                             by_image = scope == :per_image, attr_map, pop_order = targets, attr_order,
                             var_cols)
    r["scope"] = String(scope); r["suffix"] = chosen; r["suffixes"] = runs
    r["nSkipped"] = length(skipped)
    _attach_stale_pops!(r, imgs, pop_type, _target_refs(targets))
end
