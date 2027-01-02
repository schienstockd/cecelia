# ── Cell cards: pooled feature reader, medoid picker, bbox, stats ────────────────
#
# The Julia half of docs/todo/CELL_CARDS_PLAN.md — no rendering, no HTTP. Given a clustering run
# `clusters.{suffix}` on a `trackclust` pop, these four helpers resolve the ONE medoid track (pool-wide),
# its pixel bbox over its own frame span, and per-pop median/IQR of the canonical `live.track.*`
# measures. `render_medoid_filmstrip` (api/) then renders the stills; the route wires it all together.
#
# Pool = `partOf` (clustfeatures.json) × `co_clustered_value_names(img, suffix; granularity=:track)`
# per pool member (`CELL_CARDS_PLAN` Decision 0). A single-image run is a pool of one — the code path
# does not fork.

using DataFrames
using Statistics: median, quantile
using LinearAlgebra: norm
using Random: Xoshiro, shuffle

# The ten canonical per-track measures the card's stats footer summarises. Fixed list, independent of
# which columns clustering happened to consume — so a run over motility + HMM still shows motility
# medians. Order chosen for readability (kinematics → shape → geometry).
const CELL_CARD_STATS_MEASURES = String[
    "live.track.speed",
    "live.track.duration",
    "live.track.trackLength",
    "live.track.displacement",
    "live.track.straightness",
    "live.track.displacementRatio",
    "live.track.outreachRatio",
    "live.track.meanTurningAngle",
    "live.track.overallAngle",
    "live.track.asphericity",
]

"""
    clustering_features_pooled(img, value_name, suffix; proj_uid, family="clusters")
        -> (df::DataFrame, pool::Vector{@NamedTuple{uid::String, value_name::String}})

Concatenate the run's feature columns across every `(uid, value_name)` in the pool. `img` is the
board's root image; `partOf` (from `_clustfeatures_entry`) names the other images in the run; each
image's own `co_clustered_value_names` names the segmentations, a sibling's kept only while it still
carries the same run (`same_cluster_run` — one re-clustered alone under the suffix is out). Each row
tags its origin with `_uid` and `_value_name` so `medoid_track` can return a triple.

`proj_uid` is required when `partOf` names more than the root — it's the only way to open sibling
images. When `partOf` is a single-image run the call works without it (skipping `init_object`).

Returns `(df, pool)` where `df` is stacked feature columns + `_uid` + `_value_name` + `_track_id` +
`clusters.{suffix}` (cluster code). The order of rows follows the pool's iteration order (image ×
value_name, first-appearance). Features are read like clustering read them (`track_props`: motility ⊕
on-read aggregates, each image detecting a base's kind itself, no override); one a sibling lacks — or
never had, because the base read the other kind there — degrades to `NaN` for those rows.
"""
function clustering_features_pooled(img::CciaImage, value_name::AbstractString,
                                    suffix::AbstractString;
                                    proj_uid::Union{Nothing,AbstractString}=nothing,
                                    family::AbstractString="clusters")::Tuple{DataFrame,Vector{@NamedTuple{uid::String, value_name::String}}}
    anchor_props = img_track_props_path(img, value_name)
    entry = _clustfeatures_entry(anchor_props, String(suffix); family=family)
    entry === nothing && error("clustering_features_pooled: no clustfeatures entry for suffix '$suffix' " *
                               "under value_name '$value_name'")
    feats = _card_features(img, value_name, suffix, family)
    isempty(feats) && error("clustering_features_pooled: clustfeatures entry has no features (suffix=$suffix)")
    part_of = _clustfeatures_part_of(entry, img.uid)   # legacy sidecars without partOf → single-image run

    cluster_col = "$(family).$(suffix)"
    pool = @NamedTuple{uid::String, value_name::String}[]
    frames = DataFrame[]
    for uid in part_of
        sib_img = if uid == img.uid
            img
        else
            proj_uid === nothing &&
                error("clustering_features_pooled: partOf spans multiple images ($part_of) but " *
                      "proj_uid was not given — cannot open sibling '$uid'")
            init_object(String(proj_uid), uid)
        end
        for vn in co_clustered_value_names(sib_img, String(suffix); granularity=:track, family=family)
            # a sibling (another image, or the root's other segmentation) re-clustered alone under the same
            # suffix renumbered its clusters: not this run
            (uid == img.uid && vn == value_name) ||
                same_cluster_run(anchor_props, img.uid, img_track_props_path(sib_img, vn), uid,
                                 String(suffix); family = family) || continue
            push!(pool, (uid = uid, value_name = vn))
            isfile(img_track_props_path(sib_img, vn)) || continue
            # the SAME per-track features clustering pooled: motility from `__tracks.h5ad` ⊕ the on-read
            # aggregates (`CD4.mean`, HMM-state frequencies) that table never holds — `track_props`,
            # each image resolving channel names to its own columns. NO `numeric`/`both` override: clustTracks
            # read with none (`pop_df_multi(...; pop_cols = String[])`), so each image decided a base's kind
            # itself — a base that is a code set here and a quantity on a sibling clustered `x.1` here and
            # `x.mean` there, NaN for the rest. Forcing the kind here would hand the medoid values the
            # clustering never saw.
            frame = track_props(sib_img; value_name = vn,
                                cell_measures = track_aggregate_measures(sib_img, vn, feats),
                                bouts = track_bout_cols(feats))
            bouts_as_features!(frame, feats)
            "track_id" in names(frame) ||
                error("clustering_features_pooled: no tracks for $(uid)/$(vn)")
            add_pop_fraction_cols!(frame, sib_img, vn, feats; key = :track_id)   # shares: not in track_props
            select!(frame, intersect(String["track_id"; cluster_col; feats], names(frame)))
            rename!(frame, :track_id => :_track_id)
            # Tag origin, and fill missing features with NaN so vcat aligns.
            frame[!, :_uid] .= uid
            frame[!, :_value_name] .= vn
            gone = String[f for f in feats if !(Symbol(f) in propertynames(frame))]
            zero_share = _zero_share_cols(sib_img, vn, gone)     # a state no cell here is in: clustered as 0
            for f in gone
                frame[!, Symbol(f)] .= f in zero_share ? 0.0 : NaN
            end
            push!(frames, frame)
        end
    end
    isempty(frames) && error("clustering_features_pooled: pool is empty (suffix=$suffix)")
    # `cols = :union` fills anything missing on a per-image basis with `missing`; feature columns are
    # always present after the padding above, so this only touches tag columns.
    df = reduce((a, b) -> vcat(a, b; cols = :union), frames)
    (df, pool)
end

# The run's features as the frame columns `clustering_features_pooled` reads — intensities by channel
# name, a run recorded before that named against the segment it was picked on (`run_reference_names`,
# docs/todo/CHANNEL_NAMES_PLAN.md).
_card_features(img::CciaImage, value_name::AbstractString, suffix::AbstractString, family::AbstractString) =
    _clustfeatures_features(img_track_props_path(img, value_name), String(suffix); family = family,
                            chans_of = run_channel_names(img, String(value_name)), own_uid = img.uid)

"""
    medoid_track(df, cluster_id; features, cluster_col, seed=0, example_frac=0.25)
        -> (uid, value_name, track_id)

The row (over the pooled `df`) whose feature vector has the smallest euclidean distance to the pool's
per-cluster mean. Ties are broken by preferring longer tracks (higher `live.track.duration`, when the
column is present in `df`) — otherwise by row order. Returns a `(uid, value_name, track_id)` triple.

`seed > 0` is the card's "show another example": `pick_card_example` over the cluster's tracks
ranked by distance to its centre, so the example is still representative. `seed == 0` is the medoid.

Errors if the cluster has no rows in the pool, so a caller cannot silently render "the closest thing
to an empty cluster".
"""
function medoid_track(df::DataFrame, cluster_id::Real;
                      features::AbstractVector{<:AbstractString},
                      cluster_col::AbstractString,
                      seed::Integer=0, example_frac::Real=0.25)::@NamedTuple{uid::String, value_name::String, track_id::Int}
    Symbol(cluster_col) in propertynames(df) ||
        error("medoid_track: cluster column '$cluster_col' not in df")
    sub = subset(df, Symbol(cluster_col) => x -> .!ismissing.(x) .& (Float64.(x) .== Float64(cluster_id)))
    nrow(sub) == 0 && error("medoid_track: cluster $cluster_id has no rows in the pool")
    feat_syms = Symbol.(features)
    # Feature matrix: rows × features. Missing/NaN entries treated as the centroid value (contribute
    # zero to the distance) — a track missing a feature does not get penalised out of medoid contention
    # just for that gap, but a track that has the feature still competes on it.
    M = Matrix{Float64}(undef, nrow(sub), length(feat_syms))
    for (j, f) in enumerate(feat_syms)
        col = f in propertynames(sub) ? sub[!, f] : fill(NaN, nrow(sub))
        M[:, j] .= Float64.(coalesce.(col, NaN))
    end
    # Column means over the finite values; if a whole column is missing the mean is 0.0 (no signal).
    _col_mean(v) = (fv = filter(isfinite, v); isempty(fv) ? 0.0 : Float64(mean(fv)))
    centroid = Float64[_col_mean(M[:, j]) for j in axes(M, 2)]
    # Replace any remaining NaN with the centroid so it contributes zero to that dimension's distance.
    for j in axes(M, 2), i in axes(M, 1)
        isfinite(M[i, j]) || (M[i, j] = centroid[j])
    end
    dists = [norm(M[i, :] .- centroid) for i in axes(M, 1)]

    dur_sym = :"live.track.duration"
    if dur_sym in propertynames(sub)
        # Tie-break by duration (longer wins). Multiply distance by (1 - ε·rank(duration)) is too
        # subtle; simpler: pick the min-distance set (within eps), then argmax duration.
        min_d = minimum(dists); eps_d = max(1e-12, 1e-9 * (min_d == 0 ? 1.0 : abs(min_d)))
        cand = findall(d -> d <= min_d + eps_d, dists)
        durs = Float64.(coalesce.(sub[cand, dur_sym], -Inf))
        i = cand[argmax(durs)]
    else
        i = argmin(dists)
    end
    seed > 0 && (i = pick_card_example([i; filter(!=(i), sortperm(dists))], seed; frac=example_frac))
    (uid = String(sub[i, :_uid]), value_name = String(sub[i, :_value_name]),
     track_id = Int(sub[i, :_track_id]))
end

"""
    pick_card_example(ranked, seed; frac=0.25) -> element of `ranked`

A behaviour card's "show another example", shared by every card family. `ranked` is the family's
candidates best-first — `ranked[1]` is the medoid. `seed == 0` returns the medoid; `seed > 0` picks
from the top `frac` of `ranked` (at least 3, so a tiny group still has alternatives), medoid
excluded, walking them in a FIXED shuffled order — seeds 1, 2, 3… are distinct until the set is
exhausted, then wrap. Fixed RNG (not `seed`) is what makes consecutive seeds never repeat.
"""
function pick_card_example(ranked::AbstractVector, seed::Integer; frac::Real=0.25)
    isempty(ranked) && error("pick_card_example: no candidates")
    (seed <= 0 || length(ranked) == 1) && return ranked[1]
    k = min(max(ceil(Int, frac * length(ranked)), 3), length(ranked))
    cand = ranked[2:k]
    shuffle(Xoshiro(0x5eed), cand)[mod1(Int(seed), length(cand))]
end

"""
    track_bbox(img, value_name, track_id; pad_px=8) -> (; x, y, t0, t1)

The pixel-space bounding box of a single track over its own frame span, plus (t0, t1) inclusive. Reads
per-cell centroids via `pop_df` (the label-props view path), so it never hits the h5ad directly.

`pad_px` is applied to (xmin, xmax, ymin, ymax) before returning — enough room for a small crop
around the medoid cell without cropping into its own shape. Not clamped here (`render_medoid_filmstrip`
clamps it to the store's grid).
"""
function track_bbox(img::CciaImage, value_name::AbstractString, track_id::Integer;
                    pad_px::Int=8)::@NamedTuple{x::Tuple{Int,Int}, y::Tuple{Int,Int}, t0::Int, t1::Int}
    df = pop_df(img, "live", ["/_tracked"]; value_name = String(value_name), granularity = :cell,
                include_obs = true, centroids = :pixel)
    :track_id in propertynames(df) ||
        error("track_bbox: pop_df returned no track_id column for $(value_name)")
    # `.&` is elementwise (not short-circuit), so `Int.(x)` used to run across every row regardless
    # of the ismissing mask and blew up on NaNs with InexactError(Int64, NaN). Filter row-by-row.
    match = [(!ismissing(v) && v isa Real && isfinite(v) && Int(round(Float64(v))) == Int(track_id))
             for v in df.track_id]
    sub = df[match, :]
    nrow(sub) == 0 && error("track_bbox: no cells with track_id=$track_id under $(value_name)")
    # A NaN centroid on a matched row would also throw at the Int coercion; drop those.
    fx = Float64[Float64(coalesce(v, NaN)) for v in sub[!, :centroid_x]]
    fy = Float64[Float64(coalesce(v, NaN)) for v in sub[!, :centroid_y]]
    has_t = :centroid_t in propertynames(sub)
    ft = has_t ? Float64[Float64(coalesce(v, NaN)) for v in sub[!, :centroid_t]] :
                 fill(0.0, nrow(sub))
    keep = isfinite.(fx) .& isfinite.(fy) .& isfinite.(ft)
    any(keep) || error("track_bbox: track $track_id has no finite centroids under $(value_name)")
    xs = Int.(round.(fx[keep])); ys = Int.(round.(fy[keep]))
    ts = has_t ? Int.(round.(ft[keep])) : Int[0 for _ in 1:count(keep)]
    (x = (minimum(xs) - pad_px, maximum(xs) + pad_px),
     y = (minimum(ys) - pad_px, maximum(ys) + pad_px),
     t0 = minimum(ts), t1 = maximum(ts))
end

"""
    cell_cards_metadata(img, value_name, suffix, pops; proj_uid=nothing, family="clusters")
        -> (pool, cards)

The rendering-free half of the cell-cards pipeline — everything the frame renderer needs, plus the
stats footer, without touching a zarr. Returns `(pool, cards)` where each card is a NamedTuple with
`path, name, colour, n, medoid, frames_ts, stats` — `medoid` is a `(uid, value_name, track_id)`
triple, `frames_ts` is the three chosen filmstrip timepoints, `stats` is the `card_stats` vector.

`pops` is `Vector{@NamedTuple{path::String, cluster_ids::Vector{Int}}}` — one entry per pop, each
naming one or more cluster codes (usually one) whose union defines that pop. An optional `seed::Int`
field picks another example instead of the medoid (see `medoid_track`); absent = 0 = the medoid.

Frame selection: first, mid, last of the medoid track's frame span — see Decision 4 in
`docs/todo/CELL_CARDS_PLAN.md`. "Max instantaneous speed" is deferred until per-frame speed is a
resolved column here (`live.cell.speed` is per-cell, not per-track-per-t).

Errors on a missing suffix or a cluster with no rows in the pool — callers should let those bubble
up as 4xx/500, not paper over them with an empty card.
"""
function cell_cards_metadata(img::CciaImage, value_name::AbstractString,
                             suffix::AbstractString,
                             pops::AbstractVector;
                             proj_uid::Union{Nothing,AbstractString}=nothing,
                             family::AbstractString="clusters")
    df, pool = clustering_features_pooled(img, value_name, suffix;
                                          proj_uid=proj_uid, family=family)
    feats = _card_features(img, value_name, suffix, family)
    cluster_col = "$(family).$(suffix)"

    # Resolve the pop tree ONCE — we need each pop's colour + name + count.
    # The image form: a segmentation with no sidecar of its own borrows a co-clustered sibling's map.
    m = load_pop_tree(img; value_name=String(value_name), pop_type="trackclust", backfill_save=false)

    cards = @NamedTuple{path::String, name::String, colour::String, n::Int,
                        medoid::@NamedTuple{uid::String, value_name::String, track_id::Int},
                        frames_ts::Vector{Int},
                        stats::Vector{@NamedTuple{name::String, min::Float64, q25::Float64,
                                                  median::Float64, q75::Float64, max::Float64}}}[]

    for p in pops
        path = String(p.path); cids = collect(Int, p.cluster_ids)
        isempty(cids) && continue
        # For "one card = one pop" the medoid is picked over the UNION of the pop's cluster codes
        # (usually one); build a per-pop cluster-code virtual by picking the first non-empty code,
        # then a merged sub-frame. Same code path when cids is a single element.
        sub_rows = falses(nrow(df))
        col = df[!, Symbol(cluster_col)]
        @inbounds for i in eachindex(col)
            v = col[i]; ismissing(v) && continue
            # NaN pad rows from sibling frames (see clustering_features_pooled) slip past `ismissing`
            # (NaN is not missing) — Int(round(NaN)) throws InexactError; skip explicitly.
            fv = Float64(v); isnan(fv) && continue
            sub_rows[i] = Int(round(fv)) in cids
        end
        n = count(sub_rows)
        n == 0 && continue    # pop has no rows in the pool → skip (rather than fake a medoid)
        # medoid over the union: use the whole cluster set at once by passing the union code as a
        # synthetic cluster id — easier to just filter the df first and reuse the primitive.
        sub_df = df[sub_rows, :]
        # Treat the union as one virtual cluster (id 0 arbitrarily) — medoid_track only filters by
        # cluster_col, so overwrite it.
        sub_df = deepcopy(sub_df); sub_df[!, Symbol(cluster_col)] .= 0.0
        seed = hasproperty(p, :seed) ? Int(p.seed) : 0
        medoid = medoid_track(sub_df, 0.0; features=feats, cluster_col=cluster_col, seed=seed)

        # Resolve the medoid's image + bbox + frame span. The `img` we have IS the root; a medoid on
        # a sibling requires init_object under `proj_uid`.
        med_img = medoid.uid == img.uid ? img :
                  (proj_uid === nothing ?
                      error("cell_cards_metadata: medoid on sibling '$(medoid.uid)' needs proj_uid") :
                      init_object(String(proj_uid), medoid.uid))
        bbox = track_bbox(med_img, medoid.value_name, medoid.track_id; pad_px=8)
        # First / mid / last timepoint — the detail panel needs at least three so a reader can see
        # the track's start, middle and end. The grid tile only shows the last
        # one (`filmstrip[end]`), so the extra two ride along cheaply for the detail view.
        mid = (bbox.t0 + bbox.t1) ÷ 2
        frames_ts = bbox.t0 == bbox.t1 ? Int[bbox.t1] : sort!(unique(Int[bbox.t0, mid, bbox.t1]))

        # Stats footer: pop_df over the medoid's (uid, vn) — for the single-image pool this matches
        # the pool-wide pop, and for a multi-image pool the footer intentionally reflects "this pop
        # on this image" (the card's own frame). Whole-pool medians land in Phase 2's detail panel.
        # `expand_cluster_pops=false` keeps it to that segmentation — the run-wide expansion pooled every
        # co-clustered segmentation's tracks into the footer.
        frame = pop_df(med_img, "trackclust", [path]; value_name=medoid.value_name, granularity=:track,
                       expand_cluster_pops=false)
        stats = card_stats(frame)

        # Pop colour + display name from the map — falls back to path segment + white if not found
        # (shouldn't happen: rail restricts to authored pops, but be resilient).
        pop_name = haskey(m.pops, path) ? m.pops[path].name : split(path, "/")[end]
        pop_colour = haskey(m.pops, path) ? m.pops[path].colour : "#ffffff"

        push!(cards, (path=path, name=pop_name, colour=pop_colour, n=n,
                      medoid=medoid, frames_ts=frames_ts, stats=stats))
    end
    (pool, cards)
end

"""
    card_stats(pop_df_frame; measures=CELL_CARD_STATS_MEASURES) -> Vector{@NamedTuple{name,min,q25,median,q75,max}}

Per-pop 5-number summary over `measures`, given a `pop_df(...; pop_type="trackclust", granularity=:track)`
frame. Whiskers are the raw min/max (no Tukey clip) — the pop is small and the shared per-measure
scale across cards is set from these ends, so a Tukey clip would misalign the boxes visually. Skips a
measure that isn't a column in the frame (a run that clustered on a smaller feature set still gets a
stats block; missing measures just don't appear rather than lying with a NaN median).
"""
function card_stats(frame::DataFrame; measures::AbstractVector{<:AbstractString}=CELL_CARD_STATS_MEASURES)::Vector{@NamedTuple{name::String, min::Float64, q25::Float64, median::Float64, q75::Float64, max::Float64}}
    out = @NamedTuple{name::String, min::Float64, q25::Float64, median::Float64, q75::Float64, max::Float64}[]
    for m in measures
        sym = Symbol(m)
        sym in propertynames(frame) || continue
        vals = Float64[Float64(v) for v in skipmissing(frame[!, sym]) if isfinite(Float64(v))]
        isempty(vals) && continue
        qs = quantile(vals, (0.25, 0.75))
        push!(out, (name = m, min = minimum(vals), q25 = qs[1], median = median(vals),
                    q75 = qs[2], max = maximum(vals)))
    end
    out
end
