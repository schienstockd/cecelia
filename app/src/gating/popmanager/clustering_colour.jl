# Co-clustered segmentations + cluster-pop auto-share (docs/todo/CLUSTER_POOLING_PLAN.md) and the
# categorical colour-by palette (the ONE colour-choice rule). Two adjacent concerns joined in one
# file because they are called from the same read paths (a plot resolving a cluster pop and picking
# its colour) and neither is used from mutations/persistence. The palette is the single source of
# truth for categorical colour resolution — a caller building its own is a bug (docs/UI.md → Colours).

# ── Co-clustered segmentations + cluster-pop auto-share (docs/todo/CLUSTER_POOLING_PLAN.md) ────────
# Clustering (clustPops/clustTracks) runs JOINTLY across the selected populations, which may span
# several segmentations (value_names). The engine writes ONE shared `clusters.{suffix}` column + a
# `{props}.clustfeatures.json` sidecar (keyed by suffix) into EVERY input segment. The sidecar's
# readers (`_clustfeatures_entry` / `_suffixes` / `_part_of`) live in run_sidecars.jl beside the
# generic sidecar helpers; the writer and the stale-run prune stay here.

# Persist a clustering run's per-suffix manifest, so the cluster pages can offer EXACTLY the columns
# the run used (heatmap) and know WHICH images were clustered together (the `partOf` set — mirrors the
# old R `attr(clustPath, "partOf") <- uIDs` + `valuePartOf`). Stored as a `{props}.clustfeatures.json`
# sidecar next to the labelProps (cell table for clust, `__tracks` table for trackclust), keyed by
# suffix as `{features, partOf, family, labels}`; merged so multiple runs/suffixes coexist. Shared by
# clustPops + clustTracks + clustRegions (read by api_gating_channels). Cluster pops can only be
# defined for images in `partOf`.
#
# `family` is the obs-column family the run wrote (`_cluster_measure_prefix` without the dot:
# "clusters" for clustPops/clustTracks, "regions" for clustRegions). Two runs of DIFFERENT families may
# legitimately share a suffix on one segmentation (a `clusters.immune` cell clustering and a
# `regions.immune` region clustering are different columns) — without `family` the second write would
# silently clobber the first's features/partOf. Absent `family` reads back as "clusters" (back-compat
# with sidecars written before this field existed).
#
# `labels` optionally maps column name → display label, for runs whose feature columns are machine
# names but whose meaning is a user-facing string (region composition: `spatial.comp.B_qc__tracked.x`
# → "B/qc/_tracked"). Empty for the cluster tasks, whose columns are already channel/measure names
# relabelled via the channels endpoint's nameMap. `behaviour_axes` (track runs only) is the metadata
# `clustering_utils.behaviour_axes` returns — axis names + path root — stored as `behaviourAxes`
# (docs/todo/TRACK_BEHAVIOUR_AXES_PLAN.md, Decision 4). Untyped until a Julia reader needs it.
# `at` = when the run ran, one value for all its segments — a cluster pop's staleness (`cluster_run_at`).
# `params` = the task params that shaped the run (resolution, normalisation); `refines` = the cluster
# population a refine run was restricted to (`refine_source`). docs/todo/CLUSTER_REFINE_PLAN.md
# `pop_fractions` (track runs with share features) = the shares the run clustered on, for this
# segment's tracks (`pop_fraction_record`), read back by `run_pop_fractions`.
function _write_clust_features!(props_path::AbstractString, suffix::AbstractString,
                                features::Vector{String}, part_of::Vector{String};
                                family::AbstractString = "clusters",
                                labels::AbstractDict = Dict{String,String}(),
                                behaviour_axes::Union{Nothing,AbstractDict} = nothing,
                                at::AbstractString = string(Dates.now()),
                                params::AbstractDict = Dict{String,Any}(),
                                refines::Union{Nothing,AbstractDict} = nothing,
                                pop_fractions::Union{Nothing,AbstractDict} = nothing,
                                transform_cols::Union{Nothing,AbstractVector} = nothing)
    entry = Dict{String,Any}("features" => features, "partOf" => part_of,
                             "family" => String(family), "labels" => Dict{String,Any}(labels), "at" => String(at))
    behaviour_axes === nothing || (entry["behaviourAxes"] = behaviour_axes)
    isempty(params) || (entry["params"] = Dict{String,Any}(params))   # CLUSTER_REFINE_PLAN Decision 3
    refines === nothing || (entry["refines"] = refines)               # …and Decision 1 (cluster_refine.jl)
    pop_fractions === nothing || (entry["popFractions"] = pop_fractions)
    transform_cols === nothing || (entry["transformCols"] = transform_cols)   # the features logged, when not all
    put_props_sidecar_entry!(_clustfeatures_path(props_path), _clustfeatures_key(suffix, family), entry)
end

"""
    prune_stale_clustfeatures!(props_path; on_log) -> Vector{String}

Drop the sidecar entries whose cluster column is no longer on `props_path`, returning the dropped keys.
A rebuilt table loses its runs' columns — a re-track writes `{vn}__tracks.h5ad` from scratch — and a
sidecar still naming the run keeps this segmentation in it (`co_clustered_value_names`), so its pops
resolve to nothing without a word. Legacy family-less keys stay while either family's column does.
"""
function prune_stale_clustfeatures!(props_path::AbstractString; on_log = _ -> nothing)::Vector{String}
    raw = _clustfeatures_raw(props_path)
    (isempty(raw) || !isfile(props_path)) && return String[]
    cols = Set(col_names(label_props(props_path); data_type = :obs))
    stale = String[]
    for k in keys(raw)
        sfx, fam = _clustfeatures_split_key(String(k))
        any(f -> "$f.$sfx" in cols, fam === nothing ? _CLUSTFEATURES_FAMILIES : (fam,)) || push!(stale, String(k))
    end
    isempty(stale) && return stale
    on_log("[INFO] $(basename(props_path)) no longer carries cluster run(s) $(join(sort(stale), ", ")) — " *
           "re-run the clustering to restore them")
    drop_props_sidecar_keys!(_clustfeatures_path(props_path), raw, stale)
    stale
end

# The cluster QC funs per table, with the pop type whose obs-column prefix each one's runs write there.
const _CLUSTER_QC_FUNS = Dict(:cell  => ("clustPops.cluster" => "clust", "clustRegions.cluster" => "region"),
                              :track => ("clustTracks.cluster" => "trackclust",))

function _cluster_qc_family(pop_type::AbstractString, table::Symbol)
    prefix = _cluster_measure_prefix(pop_type)
    (; table_path = table === :track ? img_track_props_path : img_label_props_path,
       live = (cols, k) -> prefix * k in cols, any_live = cols -> any(c -> startswith(c, prefix), cols))
end

"""
    prune_stale_cluster_qc!(img, vn; table=:cell, on_log) -> nothing

The QC counterpart of `prune_stale_clustfeatures!`: remove the cluster QC on segmentation `vn` whose run
is gone from its `table` (`:cell` — cell clusters and regions; `:track` — track clusters, read off the
per-track table). Each per-run `{vn}.{suffix}` record whose `{family}.{suffix}` column is gone goes, and
the legacy bare-`vn` record (`write_cluster_qc!` before per-run keys) once no column of that family is
left (`prune_stale_run_qc!`). Every path that drops cluster columns calls it: a run delete, a re-measure,
the correction composite's restore, a track-measures rebuild, a re-track, a track-set delete.
"""
function prune_stale_cluster_qc!(img, vn::AbstractString; table::Symbol = :cell, on_log = _ -> nothing)
    for (fun, pop_type) in _CLUSTER_QC_FUNS[table]
        prune_stale_run_qc!(img, vn, (fun,), _cluster_qc_family(pop_type, table); on_log)
    end
    nothing
end

"""
    cluster_run_at(props_path, suffix; family="clusters") -> String | nothing

When run `suffix` was clustered (its clustfeatures entry's `at`), or `nothing` for a run written before
the stamp existed. A cluster population keeps the `at` it was picked against (`Population.run_at`); a
different one now means the run was re-run under the same name, so its cluster ids may mean other groups.
"""
function cluster_run_at(props_path::AbstractString, suffix::AbstractString;
                        family::AbstractString = "clusters")::Union{String,Nothing}
    e = _clustfeatures_entry(props_path, suffix; family = family)
    v = e === nothing ? nothing : get(e, "at", get(e, :at, nothing))
    v === nothing ? nothing : String(v)
end

"""
    same_cluster_run(anchor_props, anchor_uid, other_props, other_uid, run; family="clusters") -> Bool

Does the table at `other_props` (image `other_uid`) carry the SAME run `run` as the anchor's table at
`anchor_props` (image `anchor_uid`) — not just one of that name? Its entry must list the anchor in
`partOf`, and carry the same `at` when both are stamped: an image re-clustered alone under the same
suffix has renumbered clusters, so the anchor run's cluster ids mean other cells there. THE rule for
narrowing a run's `partOf` to the members that still share it (the gating routes, the cell cards).
"""
function same_cluster_run(anchor_props::AbstractString, anchor_uid::AbstractString,
                          other_props::AbstractString, other_uid::AbstractString,
                          run::AbstractString; family::AbstractString = "clusters")::Bool
    run in _clustfeatures_suffixes(other_props; family = family) || return false
    String(anchor_uid) in _clustfeatures_part_of(_clustfeatures_entry(other_props, run; family = family),
                                                 other_uid) || return false
    a, b = cluster_run_at(anchor_props, run; family = family), cluster_run_at(other_props, run; family = family)
    a === nothing || b === nothing || a == b
end


"""
    run_pop_fractions(props_path, suffix; family="clusters") -> Union{Nothing, Dict{String,Dict{Int,Float64}}}

The population shares a track run clustered on, as saved when it ran: `popfrac:` token → track id →
share (NaN where the track had none). `nothing` for a run that saved none — no share features, or a
run from before the shares were saved.
"""
function run_pop_fractions(props_path::AbstractString, suffix::AbstractString;
                           family::AbstractString = "clusters")::Union{Nothing,Dict{String,Dict{Int,Float64}}}
    e = _clustfeatures_entry(props_path, suffix; family = family)
    r = e === nothing ? nothing : get(e, "popFractions", get(e, :popFractions, nothing))
    r isa AbstractDict || return nothing
    ids = Int[Int(x) for x in get(r, "trackIds", get(r, :trackIds, Int[]))]
    shares = get(r, "shares", get(r, :shares, Dict{String,Any}()))
    Dict{String,Dict{Int,Float64}}(
        String(tok) => Dict{Int,Float64}(zip(ids, Float64[v === nothing ? NaN : Float64(v) for v in vals]))
        for (tok, vals) in shares)
end

"""
    run_channel_names(img, value_name) -> RunChannelNames

The `chans_of` a run's sidecar readers name legacy raw features with (`_clustfeatures_features`,
`_clustfeatures_axes`). Called with a uid it gives that image's channel names under `value_name` (`img`
itself or a sibling image of its project, loaded once; `nothing` when unreadable or none registered).
The readers ask it for the run's REFERENCE segment instead (`run_reference_names`).
"""
struct RunChannelNames
    img::CciaImage
    value_name::String
    sibs::Dict{String,Union{CciaImage,Nothing}}
end
run_channel_names(img::CciaImage, value_name::AbstractString) =
    RunChannelNames(img, String(value_name), Dict{String,Union{CciaImage,Nothing}}())

# A run's image by uid — `img` itself, or the sibling loaded from its state file (`nothing` if none).
function _run_image(r::RunChannelNames, uid::AbstractString)
    String(uid) == r.img.uid && return r.img
    get!(r.sibs, String(uid)) do
        f = state_file(img_project_dir(r.img), String(uid))
        isfile(f) || return nothing
        try _load_image(dirname(f)) catch; nothing end
    end
end

_nonempty_names(n) = (n === nothing || isempty(n)) ? nothing : n
function (r::RunChannelNames)(uid::AbstractString)
    im = _run_image(r, uid)
    im === nothing ? nothing : _nonempty_names(channel_names(im; value_name = r.value_name))
end

"""
    run_reference_names(r, part, props_path, suffix; family) -> Vector{String} | nothing

The channel names a LEGACY run's raw features (`mean_intensity_N`) mean: those of the segment the run
picked them on. The task took the first segment of its pooled cells — the first image of `partOf` with
cells in the clustered populations, under ITS segmentation — not `partOf[1]` (the set's first image,
which may have had none). That segment is the first `(uid in partOf, value_name)` whose own sidecar of
the same kind as `props_path` (cell or `__tracks` table) records this run — same `partOf`, same features
and, when stamped, the same `at`. Two unstamped runs with identical features stay indistinguishable.

The sidecar does not record the task's pooled segment order, so the first match is not provably the
reference: an EARLIER `partOf` image without a matching entry may have been it (an entry pruned since by
`prune_stale_clustfeatures!`, overwritten by a later run under the same suffix, or never written because
a legacy clustTracks dropped all its tracks under `minTracklength`) — or it had no cells, which the
sidecar can't tell apart. Likewise a matching image with several matching segmentations (`versioned_keys`
is Dict order), or another segmentation of that image whose own entry no longer matches. So the names of
every such candidate segment — each segmentation of each earlier image and of the first matching image
— must agree; when they don't, `nothing` (the features
stay raw, `mean_intensity_N`) with a warning, rather than naming them after a guessed marker. An image
that can't be read has no names to disagree with. Falls back to `partOf[1]` under `r.value_name` when no
image of the run matches.
"""
function run_reference_names(r::RunChannelNames, part::AbstractVector, props_path::AbstractString,
                             suffix::AbstractString; family::AbstractString = "clusters")
    track = endswith(basename(props_path), "$(TRACK_PROPS_SUFFIX).h5ad")
    # The same RUN, not just the same suffix: a suffix reused on another segmentation (two `default`
    # runs, one on A pops and one on B pops) or a later re-run over the same images records the same
    # `partOf`, so the candidate must also carry this entry's features and, when stamped, its `at`.
    own_feats = _clustfeatures_features(props_path, suffix; family = family)
    own_at = cluster_run_at(props_path, suffix; family = family)
    function same_run(p)
        e = _clustfeatures_entry(p, suffix; family = family)
        e !== nothing && _clustfeatures_part_of(e) == part &&
            _clustfeatures_features(p, suffix; family = family) == own_feats &&
            (own_at === nothing || cluster_run_at(p, suffix; family = family) == own_at)
    end
    names_of(im, v) = _nonempty_names(channel_names(im; value_name = v))
    earlier = Any[]                         # names of the segments of earlier, unmatched partOf images
    for uid in part
        im = _run_image(r, uid)
        im === nothing && continue
        vns = String.(collect(versioned_keys(im.label_props)))
        hits = filter(v -> same_run(track ? img_track_props_path(im, v) : img_label_props_path(im, v)), vns)
        if isempty(hits)
            append!(earlier, (names_of(im, v) for v in vns))
            continue
        end
        ref = names_of(im, first(hits))
        ref === nothing && return nothing
        # every segmentation of this image too: one whose entry no longer matches may have been it
        cands = filter(!isnothing, vcat(Any[names_of(im, v) for v in vns], earlier))
        all(==(ref), cands) && return ref
        @warn "Cluster run '$(suffix)' ($(basename(props_path))): the segments it may have picked its " *
              "features on order their channels differently — showing the features as raw columns"
        return nothing
    end
    r(first(part))
end

# The names a run's stored features are read against: the run's reference segment for a
# `run_channel_names` (`run_reference_names`); a plain `uid -> names` is asked for `partOf[1]`.
_run_chans(chans_of::RunChannelNames, part, props_path, suffix, family) =
    run_reference_names(chans_of, part, props_path, suffix; family = family)
_run_chans(chans_of, part, props_path, suffix, family) = chans_of(first(part))

"""
    _clustfeatures_axes(props_path, suffix; family, chans_of, own_uid) -> AbstractDict | nothing

A track run's `behaviourAxes` (axis names + top features), with each `top[].feature` named like
`_clustfeatures_features` names the run's features.
"""
function _clustfeatures_axes(props_path::AbstractString, suffix::AbstractString;
                             family::AbstractString = "clusters",
                             chans_of = nothing,
                             own_uid::Union{AbstractString,Nothing} = nothing)
    e = _clustfeatures_entry(props_path, suffix; family = family)
    e === nothing && return nothing
    a = get(e, "behaviourAxes", get(e, :behaviourAxes, nothing))
    a isa AbstractDict || return nothing
    part = _clustfeatures_part_of(e, own_uid)
    (chans_of === nothing || isempty(part)) && return a
    chans = _run_chans(chans_of, part, props_path, suffix, family)
    shadow = _props_real_cols(props_path)
    out = Dict{String,Any}(String(k) => v for (k, v) in a)
    axes = get(out, "axes", nothing)
    axes isa AbstractVector || return out
    out["axes"] = map(axes) do ax
        ax isa AbstractDict || return ax
        d = Dict{String,Any}(String(k) => v for (k, v) in ax)
        top = get(d, "top", nothing)
        top isa AbstractVector && (d["top"] = map(top) do t
            t isa AbstractDict || return t
            tt = Dict{String,Any}(String(k) => v for (k, v) in t)
            haskey(tt, "feature") && (tt["feature"] = only(canonical_channel_columns([string(tt["feature"])], chans;
                                                                                    shadow = shadow)))
            tt
        end)
        d
    end
    out
end

# One run's recorded feature columns (the heatmap's row universe), `String[]` when unrecorded.
# Intensities by channel NAME (docs/todo/CHANNEL_NAMES_PLAN.md): a run recorded before that stored the
# raw columns of its first segment — the one the features were picked on — so `chans_of` (a
# `run_channel_names`, or a plain `uid -> names`) names them against that segment (`run_reference_names`;
# `own_uid` for a run with no `partOf`). Without `chans_of` the features come back as stored.
function _clustfeatures_features(props_path::AbstractString, suffix::AbstractString;
                                 family::AbstractString = "clusters",
                                 chans_of = nothing,
                                 own_uid::Union{AbstractString,Nothing} = nothing)::Vector{String}
    e = _clustfeatures_entry(props_path, suffix; family=family)
    e === nothing && return String[]
    f = get(e, "features", get(e, :features, nothing))
    feats = f isa AbstractVector ? String[string(x) for x in f] : String[]
    chans_of === nothing && return feats
    part = _clustfeatures_part_of(e, own_uid)
    (isempty(part) || !any(c -> _split_channel_column(c) !== nothing, feats)) && return feats
    canonical_channel_columns(feats, _run_chans(chans_of, part, props_path, suffix, family);
                              shadow = _props_real_cols(props_path))
end

# The table's real columns (vars + obs): a legacy raw feature is never renamed to one of them — a
# channel called `area` would otherwise read back as the morphology column (`canonical_channel_columns`).
# A per-track table also takes its cell table's: `track_props` builds `area.mean` on read from the cell
# column `area`, which wins over a channel alias, so a channel `area` must not become `area.mean` either.
function _props_real_cols(props_path::AbstractString)::Vector{String}
    cols(p) = isfile(p) ? (lp = label_props(p);
                           vcat(col_names(lp; data_type = :vars), col_names(lp; data_type = :obs))) : String[]
    tail = "$(TRACK_PROPS_SUFFIX).h5ad"
    endswith(props_path, tail) || return cols(props_path)
    # the cell table beside it, `{vn}.h5ad` (img_track_props_path's own naming, read backwards)
    vcat(cols(props_path), cols(chopsuffix(props_path, tail) * ".h5ad"))   # MAINT-EXEMPT: no img here to resolve it from
end

"""
    co_clustered_value_names(img, suffix; granularity=:cell, family="clusters") -> Vector{String}

The image's segmentations (value_names) that took part in clustering run `suffix` — i.e. whose
clustfeatures sidecar (`{props}.clustfeatures.json`) carries `suffix` for `family`. `granularity=:track`
reads the per-track table's sidecar (`trackclust`), `:cell` the cell table's (`clust`). `family` is the
obs-column family ("clusters" for clust/trackclust, "regions" for region — pass
`_cluster_measure_family(pop_type)`), so a region run and a cell-clustering run that share a suffix
resolve to their own member segmentations. First-appearance order of `versioned_keys(img.label_props)`.
Falls back to the active value_name when nothing is recorded (pre-clustfeatures runs), so callers always
get at least one segmentation.
"""
function co_clustered_value_names(img::CciaImage, suffix::AbstractString;
                                  granularity::Symbol=:cell,
                                  family::AbstractString="clusters")::Vector{String}
    out = String[]
    for vn in versioned_keys(img.label_props)
        v = String(vn)
        p = granularity === :track ? img_track_props_path(img, v) : img_label_props_path(img, v)
        String(suffix) in _clustfeatures_suffixes(p; family=family) && push!(out, v)
    end
    isempty(out) ? String[resolve_value_name(img)] : out
end

"""
    cluster_run_anchor(img, suffix; granularity=:cell, family="clusters") -> String

The segmentation that stands for run `suffix` on `img` when the caller names none: the active one
if it carries the suffix, else the first that does — the pick the cluster page's rail makes
(`/api/gating/channels`), so the pops it lists and the plots and cards beside them read one run. Two
segmentations clustered SEPARATELY under one suffix are two runs, so a caller with no segmentation
must pick one before `cluster_run_tables` narrows to it; `co_clustered_value_names` alone would
pool both. Falls back like `co_clustered_value_names` when nothing is recorded.
"""
function cluster_run_anchor(img::CciaImage, suffix::AbstractString; granularity::Symbol=:cell,
                            family::AbstractString="clusters")::String
    vns = co_clustered_value_names(img, suffix; granularity=granularity, family=family)
    active = resolve_value_name(img)
    active in vns ? active : first(vns)
end

"""
    cluster_run_vns(img, suffix, value_name=nothing; granularity=:cell, family="clusters",
                    anchor_img=img) -> Vector{String}

The segmentations on `img` that belong to ONE run `suffix`: the run of `value_name` when it carries
the suffix on `anchor_img`, else of `cluster_run_anchor(anchor_img, …)`. What a single-image caller
with no segmentation pools. A caller that reads a SET one image at a time passes the set's first image
as `anchor_img` — the image the heatmap anchors on (`_cluster_pool_tables`) — so every image reads that
one run, not the run of its own active segmentation.
"""
function cluster_run_vns(img::CciaImage, suffix::AbstractString, value_name=nothing;
                         granularity::Symbol=:cell, family::AbstractString="clusters",
                         anchor_img::CciaImage=img)::Vector{String}
    vns = co_clustered_value_names(anchor_img, suffix; granularity=granularity, family=family)
    anchor = (value_name !== nothing && String(value_name) in vns) ? String(value_name) :
             cluster_run_anchor(anchor_img, suffix; granularity=granularity, family=family)
    String[v for (_, v) in cluster_run_tables([img], suffix, anchor_img, anchor; granularity=granularity, family=family)]
end

"""
    cluster_run_tables(imgs, suffix, anchor_img, anchor_vn; granularity=:cell, family="clusters")
        -> Vector{Tuple{Int,String}}

The tables (index into `imgs`, segmentation) that carry the SAME run `suffix` as the anchor's table —
not just one of that name: on another image `same_cluster_run`; on the anchor's own image (where
`partOf` has no say) the same `at` when both are stamped. A run is the set of tables it wrote: two
segmentations clustered SEPARATELY under one suffix, or a member image re-clustered alone since, carry
the suffix but other cluster ids. An anchor whose table records no run (pre-sidecar) gets its
segmentation on every image.
"""
function cluster_run_tables(imgs::AbstractVector, suffix::AbstractString, anchor_img::CciaImage,
                            anchor_vn::AbstractString; granularity::Symbol=:cell,
                            family::AbstractString="clusters")::Vector{Tuple{Int,String}}
    path(im, v) = granularity === :track ? img_track_props_path(im, v) : img_label_props_path(im, v)
    ap = path(anchor_img, String(anchor_vn))
    # a pre-sidecar run records nothing to tell runs apart: its segmentation on every image, as before
    String(suffix) in _clustfeatures_suffixes(ap; family=family) ||
        return [(i, String(anchor_vn)) for i in eachindex(imgs)]
    at = cluster_run_at(ap, suffix; family=family)
    function same(im, p)
        im.uid == anchor_img.uid || return same_cluster_run(ap, anchor_img.uid, p, im.uid, suffix; family=family)
        String(suffix) in _clustfeatures_suffixes(p; family=family) || return false
        b = cluster_run_at(p, suffix; family=family)
        at === nothing || b === nothing || at == b
    end
    [(i, String(v)) for (i, im) in enumerate(imgs) for v in versioned_keys(im.label_props)
     if same(im, path(im, String(v)))]
end

# The cluster-style pop types: each is a filter on a per-run `{prefix}{suffix}` obs column written by a
# clustering-family task, with the whole co-clustered-sibling auto-share machinery below applying
# uniformly. `clust`/`trackclust` filter `clusters.{suffix}` (clustPops/clustTracks); `region` filters
# `regions.{suffix}` (clustRegions) — spatial regions are region-clustering output, stored + shared with
# the identical mechanism as cell/track clusters (see docs/todo/SPATIAL_REGIONS_PLAN.md, Decision 5).
# `_is_cluster_pop_type` is the registry's `cluster` flag (registry.jl).

# The obs-column family a cluster-style pop type filters over — the registry's `cluster_prefix`; any
# non-cluster type keeps the `clusters.` answer it always had.
function _cluster_measure_prefix(pop_type)::String
    i = pop_type_info(pop_type)
    (i !== nothing && i.cluster) ? i.cluster_prefix : "clusters."
end
# …and the same decision without the dot, for the clustfeatures sidecar key (`{family}.{suffix}`) and
# any caller that needs the bare family name. Derived, never re-decided.
_cluster_measure_family(pop_type)::String = chopsuffix(_cluster_measure_prefix(pop_type), ".")

# The run a cluster population belongs to — the suffix of its `filter_measure` ("{prefix}{suffix}") — or
# `nothing` for a population that is not one (a gate, a filter on another column).
function cluster_pop_suffix(p::Population)::Union{String,Nothing}
    _is_cluster_pop_type(p.pop_type) || return nothing
    prefix, fm = _cluster_measure_prefix(p.pop_type), p.filter_measure
    (fm === nothing || !startswith(String(fm), prefix)) && return nothing
    String(fm)[ncodeunits(prefix)+1:end]
end

# EVERY run a population's membership reads — the suffix of each `{prefix}{suffix}` column among all its
# filter conditions (`_pop_columns`), not just the first. Unlike `cluster_pop_suffix` (whose run's ids the
# pop claims through `filter_values`, which mirror only condition 1), this is "which runs does it
# depend on": the borrow guard, the bare-pop expansion and the board's history scope ask that.
function cluster_pop_suffixes(p::Population)::Vector{String}
    _is_cluster_pop_type(p.pop_type) || return String[]
    prefix = _cluster_measure_prefix(p.pop_type)
    unique!(String[String(c)[ncodeunits(prefix)+1:end] for c in _pop_columns(p) if startswith(String(c), prefix)])
end

# The table a cluster pop type's runs are recorded on: the per-track table for track-grained types
# (trackclust), else the cell table — its `.clustfeatures.json` holds the run entries.
cluster_props_path(img::CciaImage, value_name::AbstractString, pop_type) =
    is_track_grained(pop_type) ? img_track_props_path(img, value_name) : img_label_props_path(img, value_name)

# The `at` of every run cluster population `p` reads (`cluster_pop_suffixes`, not just condition 1) on
# `img`'s `value_name`, as `suffix => at`; a run written before the stamp existed is left out.
function _cluster_pop_run_ats(p::Population, img::CciaImage, value_name::AbstractString)::Dict{String,String}
    out = Dict{String,String}()
    path, fam = cluster_props_path(img, value_name, p.pop_type), _cluster_measure_family(p.pop_type)
    for s in cluster_pop_suffixes(p)
        at = cluster_run_at(path, s; family = fam)
        at === nothing || (out[s] = at)
    end
    out
end

"""
    cluster_pop_run_stamps(p) -> Dict{String,String}

The run stamps cluster population `p` holds now, `suffix => at`: every entry of `run_ats`, and condition
1's run (`cluster_pop_suffix`) at `run_at`. Taken before an edit and handed to `stamp_cluster_run!`'s
`keep`, so the runs whose ids the edit did not re-pick keep their stamps.
"""
function cluster_pop_run_stamps(p::Population)::Dict{String,String}
    out = p.run_ats === nothing ? Dict{String,String}() : copy(p.run_ats)
    sfx = cluster_pop_suffix(p)
    (sfx !== nothing && p.run_at !== nothing) && (out[sfx] = p.run_at)
    out
end

"""
    stamp_cluster_run!(p, img, value_name) -> Bool

Record on cluster population `p` the `at` of the run its cluster ids are picked against (`cluster_run_at`
of `cluster_pop_suffix`, condition 1 → `run_at`) and, when its conditions read any other run, the `at`
of every run it reads (`run_ats`), on `img`'s `value_name`. Called wherever the ids are chosen — a new
cluster pop, a tick in the manager, a Claude proposal — so a later re-run of any of those runs shows the
population as stale (`cluster_pop_stale`). `false` (and nothing changed) when `p` reads no cluster run.

`keep` (`suffix => at`, from `cluster_pop_run_stamps` taken BEFORE the edit) leaves those runs at the
stamp they had and stamps only the others: an edit that re-picks one run's ids — or adds a condition —
never clears a stale warning on a run whose ids it did not re-pick.
"""
function stamp_cluster_run!(p::Population, img::CciaImage, value_name::AbstractString;
                            keep::AbstractDict = Dict{String,String}())::Bool
    sfxs = cluster_pop_suffixes(p)
    isempty(sfxs) && return false
    sfx = cluster_pop_suffix(p)
    ats = _cluster_pop_run_ats(p, img, value_name)
    for (s, a) in keep
        String(s) in sfxs && (ats[String(s)] = String(a))
    end
    p.run_at = sfx === nothing ? nothing : get(ats, sfx, nothing)
    p.run_ats = sfxs == [something(sfx, "")] ? nothing : ats
    true
end

"""
    cluster_pop_run_at(p, img, value_name) -> String

When the run cluster population `p` picks from (`cluster_pop_suffix`, condition 1) last ran on `img`'s
`value_name` — the run's own `at` (`cluster_run_at`), so a re-run counts as new even before its
populations are re-picked; the pop's own stamp (`p.run_at`) when the run has none; `""` for a pop that
is no cluster pop or has neither. It is paired with that run's name (`pop_run`), and the viewer and the
canvas picker show the newest run by default (frontend/src/utils/popRuns.ts) — so it is THAT run's
time, never a later run of a compound pop's other conditions (staleness reads those: `cluster_pop_stale`).
"""
function cluster_pop_run_at(p::Population, img::CciaImage, value_name::AbstractString)::String
    sfx = cluster_pop_suffix(p)
    sfx === nothing && return ""
    at = cluster_run_at(cluster_props_path(img, value_name, p.pop_type), sfx;
                        family = _cluster_measure_family(p.pop_type))
    something(at, p.run_at, "")
end

"""
    cluster_pop_stale(p, img) -> String | nothing

Why cluster population `p` on `img` no longer matches its runs: a run it reads now has another `at` than
the one stamped when its ids were picked — condition 1's against `runAt`, any other run against its entry
in `runAts` (`stamp_cluster_run!`) — so the cluster ids it holds may now be other groups. `nothing` when
they match, when `p` is not a cluster population, or when a stamp is missing (no evidence it moved: a
sidecar from before `runAts` is checked on condition 1 alone). The manager's warning applies the same rule
in the browser (`clusterPopStale` / `clusterPopRunsMoved`, frontend/src/utils/clusterMeasure.ts); this is
the server's copy, for readers that never see the manager (the MCP's populations and stats).
"""
function cluster_pop_stale(p::Population, img::CciaImage)::Union{String,Nothing}
    (p.run_at === nothing && p.run_ats === nothing) && return nothing
    ats = _cluster_pop_run_ats(p, img, p.value_name)
    sfx = cluster_pop_suffix(p)
    moved = String[]
    (sfx !== nothing && p.run_at !== nothing && haskey(ats, sfx) && ats[sfx] != p.run_at) && push!(moved, sfx)
    if p.run_ats !== nothing
        for (s, a) in ats
            (haskey(p.run_ats, s) && p.run_ats[s] != a && !(s in moved)) && push!(moved, s)
        end
    end
    isempty(moved) && return nothing
    sort!(moved)
    runs = length(moved) == 1 ? "clustering run $(only(moved)) was" : "clustering runs $(join(moved, ", ")) were"
    "$runs re-run after this population picked its clusters; the ids may now be other groups"
end

"""
    cluster_pop_stale_in(m, path, img) -> String | nothing

`cluster_pop_stale` for the population at `path` or any population its cells are built from — its
ancestors, and the pops a combination includes or excludes (and theirs): one built on a stale cluster
population counts cells from the wrong clusters too. The reason names the stale one.
"""
function cluster_pop_stale_in(m::PopulationTree, path::AbstractString, img::CciaImage)::Union{String,Nothing}
    seen = Set{String}(); todo = String[String(path)]
    while !isempty(todo)
        q = pop!(todo)
        (q in seen || !has_pop(m, q)) && continue
        push!(seen, q)
        p = m.pops[q]
        why = cluster_pop_stale(p, img)
        why === nothing || return "$(p.path): $why"
        append!(todo, _pop_deps(m, q))          # parent + what a combination includes / excludes
    end
    nothing
end

"""
    cluster_id_owners(m, suffix; except=nothing) -> Dict{Int,String}

Which population of run `suffix` holds each cluster id on map `m`. A cluster id belongs to at most one
population of a run (the manager's tick moves it); the routes that write cluster ids refuse one another
population holds. `except` leaves out the population(s) being edited: one path, or a collection of them.
Only a population that CLAIMS its values (`_claims_values`: `in`/`eq`/legacy) holds them — a `neq 3`
population holds every cluster but 3, so it never holds 3.
"""
function cluster_id_owners(m::PopulationTree, suffix::AbstractString; except = nothing)::Dict{Int,String}
    out = Dict{Int,String}()
    skip(path) = except === nothing ? false : except isa AbstractString ? path == except : path in except
    for path in m.order
        skip(path) && continue
        p = m.pops[path]
        (cluster_pop_suffix(p) == suffix && _claims_values(p)) || continue
        for v in _as_value_vec(p.filter_values)
            id = as_cluster_id(v)
            id === nothing || get!(out, id, path)
        end
    end
    out
end

# A cluster id as written into a filter — 3, 3.0 or "3" — as the Int it names, or `nothing`.
as_cluster_id(::Bool) = nothing
as_cluster_id(v::Integer) = Int(v)
as_cluster_id(v::Real) = (isfinite(v) && isinteger(v)) ? Int(v) : nothing
as_cluster_id(v::AbstractString) = (x = tryparse(Float64, strip(v)); x === nothing ? nothing : as_cluster_id(x))
as_cluster_id(::Any) = nothing

# Suffixes a cluster pop tree's filters reference — every condition of every pop (`cluster_pop_suffixes`).
function _referenced_cluster_suffixes(m::PopulationTree)::Set{String}
    out = Set{String}()
    for p in values(m.pops)
        union!(out, cluster_pop_suffixes(p))
    end
    out
end

# AUTO-SHARE: a segmentation that took part in a joint clustering but has no OWN named cluster-pop
# sidecar (the names were authored under a sibling value_name — e.g. under B while T got only the
# shared `clusters.{suffix}` column) borrows the sibling's map, RELABELED to itself so membership
# resolves over ITS own table. Guarded per population: a pop is lent only when every run its filter
# conditions read (`cluster_pop_suffixes`) is a run this vn was IN — the same run, not just one of that
# name (`cluster_run_tables`: one clustered separately under the suffix has other ids). Any other pop is
# left out with whatever depends on it (`pops_depending_on`: its subtree, a boolean combining it), so we
# never fabricate cluster pops for a segmentation not in the run while its shared pops still borrow. A
# sibling whose whole map is lendable wins over a pruned one. Returns nothing when no lent pop reads a
# shared run. Read-side only — the SAVE path stays per-vn (editing under a borrowing vn materialises its
# own real sidecar: plain copy semantics); `backfill_save = false` keeps the sibling's sidecar untouched.
# `_borrow_cluster_pop_source` also returns the lender's value_name — whose sidecar defines the map.
_borrow_cluster_pop_tree(img::CciaImage, value_name::AbstractString, pop_type::PopTypeArg; backfill_save::Bool) =
    (b = _borrow_cluster_pop_source(img, value_name, pop_type; backfill_save = backfill_save);
     b === nothing ? nothing : b.tree)

function _borrow_cluster_pop_source(img::CciaImage, value_name::AbstractString, pop_type::PopTypeArg;
                                    backfill_save::Bool)::Union{@NamedTuple{tree::PopulationTree,lender::String},Nothing}
    fam = _cluster_measure_family(pop_type)
    gran = is_track_grained(pop_type) ? :track : :cell
    my_suffixes = _clustfeatures_suffixes(cluster_props_path(img, value_name, pop_type); family=fam)
    isempty(my_suffixes) && return nothing              # this vn wasn't clustered → nothing to share
    partial = nothing; partial_vn = ""
    for vn in versioned_keys(img.label_props)
        v = String(vn); v == value_name && continue
        sib = load_pop_tree(img._dir, v; pop_type=pop_type, backfill_save=backfill_save)
        isempty(sib.pops) && continue
        sib_suffixes = _clustfeatures_suffixes(cluster_props_path(img, v, pop_type); family=fam)
        # a run the sibling's table records: shared when this vn's table is one of that run's; one it
        # doesn't record (pre-sidecar): by name, as before
        in_run(s) = s in sib_suffixes ?
            any(t -> t[2] == value_name, cluster_run_tables([img], s, img, v; granularity=gran, family=fam)) :
            s in my_suffixes
        shared = Set{String}(s for s in _referenced_cluster_suffixes(sib) if in_run(s))
        n = length(sib.pops)
        _prune_foreign_runs!(sib, shared)
        isempty(_referenced_cluster_suffixes(sib)) && continue
        length(sib.pops) == n && return (tree = _relabel_borrowed!(sib, value_name), lender = v)
        partial === nothing && (partial = sib; partial_vn = v)
    end
    partial === nothing ? nothing : (tree = _relabel_borrowed!(partial, value_name), lender = partial_vn)
end

function _relabel_borrowed!(m::PopulationTree, value_name::AbstractString)
    m.value_name = value_name
    for pop in values(m.pops); pop.value_name = value_name; end
    m
end

# Drop from `m` every pop that reads a cluster run outside `runs`, plus every pop whose membership
# depends on it (`pops_depending_on`: its subtree and any boolean combining it, transitively).
function _prune_foreign_runs!(m::PopulationTree, runs)
    seeds = [p for p in m.order if !(cluster_pop_suffixes(m.pops[p]) ⊆ runs)]
    isempty(seeds) && return m
    drop = Set{String}(seeds)
    for s in seeds; union!(drop, pops_depending_on(m, s)); end
    _del_paths!(m, drop)
    m
end

# ── Categorical colour-by palette (the ONE colour-choice rule) ─────────────────────
# The population palette — the default categorical colours. Equal to `population` in
# frontend/src/plots/palettes.json (pinned by frontend/src/utils/cvd.test.ts), so a category reads the
# same colour everywhere. The first 6 sit near Paul Tol's 'bright' hues (the agents-pane badges in
# share/console_palette.json), the rest chosen around them at moderate chroma. Each colour is
# >= 3:1 on the dark plot ground and a black image, >= 2:1 on a white export.
# Among the first 8 every pair is >= dE 8 under protan-, deuter- and tritanopia and >= 15 for normal
# vision; the last 4 hold >= 6 / >= 13 against all (a pop's name is the second cue). Past 12 it repeats.
const POPULATION_PALETTE = ["#1271C5", "#F36E9F", "#547606", "#94C56F", "#45C1FB", "#AD4194", "#BC844A", "#A37EF3",
                            "#D1AFB2", "#3AA085", "#FFA21E", "#826463"]

_as_value_vec(x) = x === nothing ? Any[] : (x isa AbstractVector ? collect(x) : Any[x])
# tolerant value equality: exact, string-wise, or numeric (a filter value stored as 2.0 == column 2)
_val_eq(a, b) = a == b || string(a) == string(b) ||
    (a isa Real && b isa Real && Float64(a) == Float64(b))

# Does `p` CLAIM its `filter_values` — i.e. select exactly those values? Only an `in`/`eq` filter does
# (`nothing` = a legacy cluster pop, stored before the fun was recorded, which was always `in`). A
# `neq 3` or `gt 2` population holds everything EXCEPT/ABOVE its values, so naming value 3 after it
# would label exactly the objects it excludes.
_claims_values(p) = p.filter_fun === nothing || p.filter_fun === FILTER_IN || p.filter_fun === FILTER_EQ

# May `p` name / colour the values of `col` on `img`: it claims them, and its ids are not from before a re-run
_names_values(p, col::String, img) = _claims_column(p, col) && (img === nothing || cluster_pop_stale(p, img) === nothing)
_claims_column(p, col::String) = p.filter_measure !== nothing && String(p.filter_measure) == col && _claims_values(p)

# The value keys of `column` that `m`'s OUT-OF-DATE cluster populations claim — ids their names were taken off
function _stale_claimed_keys(m::PopulationTree, column::AbstractString, img::CciaImage)::Set{String}
    col = String(column)
    Set{String}(_val_key(v) for p in values(m.pops) if _claims_column(p, col) && !_names_values(p, col, img)
                for v in _as_value_vec(p.filter_values))
end

# canonical string key for a category value on the wire (2.0 and 2 → "2") so Julia overrides and the
# bridge's column values match regardless of Int/Float encoding.
_val_key(v) = v isa Real ? (isinteger(v) ? string(Int(v)) : string(v)) : string(v)

"""
    pop_label_overrides(m, column, img) -> Dict{String,String}

The `{value => population name}` a user population gives `column`: for each pop whose
`filter_measure == column`, its `filter_values` → the pop's `name`, keyed by the value's canonical
STRING form. Lets a colour-by legend read the **population name** (e.g. "migratory") instead of the raw
category value (e.g. "2") wherever a population defines that value. First pop in insertion order wins.

A cluster population whose run was re-run on `img` since its ids were picked names nothing
(`cluster_pop_stale`): those numbers may be other groups now, so they stay numbers until it is
re-picked. `img` is required for that reason; pass `nothing` only for a tree with no image.
"""
function pop_label_overrides(m::PopulationTree, column::AbstractString,
                             img::Union{CciaImage,Nothing})::Dict{String,String}
    col = String(column); out = Dict{String,String}()
    for path in m.order
        p = m.pops[path]
        _names_values(p, col, img) || continue
        for fv in _as_value_vec(p.filter_values)
            k = _val_key(fv)
            haskey(out, k) || (out[k] = p.name)
        end
    end
    out
end

"""
    pop_name_colours(m, column, img) -> Dict{String,String}

`{population name => colour}` for the populations of `m` that claim values of `column` (the same
claim and out-of-date rules as `pop_label_overrides`). With the run's names (`cluster_run_names`) it gives each
cluster id its population's colour (`cluster_run_colours`).
"""
function pop_name_colours(m::PopulationTree, column::AbstractString,
                          img::Union{CciaImage,Nothing})::Dict{String,String}
    col = String(column); out = Dict{String,String}()
    for path in m.order
        p = m.pops[path]
        _names_values(p, col, img) || continue
        get!(out, p.name, p.colour)
    end
    out
end

"""
    category_sort_key(v)

The order categories take everywhere — legends, palette slots, the viewer, the UMAP: numbers by value
(so cluster 10 comes after 9, not after 1), then anything else by its text. Mirrored by
`categorySortKey` in frontend/src/plots/categoryColours.ts.
"""
category_sort_key(v) = v isa Real && isfinite(Float64(v)) ? (0, Float64(v), "") : (1, 0.0, string(v))

"""
    category_colours(values; palette=POPULATION_PALETTE) -> Dict{Any,String}

THE category colour rule, pure: every value takes the palette slot of its position among ALL the
distinct values in `category_sort_key` order. A population on a value never repaints it — a cluster
keeps its own colour, so a population and a cluster that happen to share a colour are never mistaken
for one another, and turning a population on or off never repaints a category. General across
clusters, HMM states and any categorical measure. Mirrored by `categoryColours` in
frontend/src/plots/categoryColours.ts; both are checked against share/category_colour_cases.json.
"""
function category_colours(values; palette::AbstractVector{<:AbstractString}=POPULATION_PALETTE)::Dict{Any,String}
    vals = sort!(unique(collect(values)); by = category_sort_key)
    Dict{Any,String}(v => palette[(i - 1) % length(palette) + 1] for (i, v) in enumerate(vals))
end

function load_pop_tree(img::CciaImage; value_name::AbstractString="default", pop_type::PopTypeArg="flow",
                      backfill_save::Bool=true)
    m = load_pop_tree(img._dir, value_name; pop_type=pop_type, backfill_save=backfill_save)
    # Stamp THIS image's µm/px so `recompute!` can put spatial gate axes and the cell data in the same
    # unit. Per image on purpose: the same µm gate copied to another image must be evaluated with that
    # image's own scale (SPATIAL_GATE_UNITS_PLAN.md decision 2). Only for a calibrated image — an
    # uncalibrated one has no µm, and `img_physical_sizes`' 1.0 default would masquerade as one.
    # A map ALREADY in µm keeps the scale its gates were drawn with, even once the unit is known to be
    # only assumed (`PIXEL_UNIT_ASSUMED_KEY`): dropping it would compare those µm gates to raw pixels and
    # silently move every position gate. A new map on such an image stays px (below).
    (img_is_calibrated(img) || (m.spatial_unit == SPATIAL_UNIT_UM && img_xy_size_recorded(img))) &&
        (m.physical_sizes = first(img_physical_sizes(img)))
    # ── adopt µm whenever there is nothing to reinterpret ──
    # The unit stamp only constrains a file that ALREADY holds position coordinates: with no spatial
    # gate in it there are no numbers whose meaning could change, so a calibrated image upgrades the map
    # to µm here — on a brand-new map and equally on a long-standing intensity-only one. That is what
    # makes the migration unnecessary rather than merely unused (SPATIAL_GATE_UNITS_PLAN.md decision 8):
    # every existing gating file adopts µm the next time it is saved, and the first position gate anyone
    # draws is already physical.
    #
    # The two cases it deliberately leaves alone:
    #   • a map that DOES have a position gate — its coordinates were drawn in the stamped unit, and
    #     re-stamping would silently move every one of them;
    #   • an uncalibrated image — there is no µm to adopt, and `img_physical_sizes`' 1.0 default would
    #     masquerade as one, so it stays px until a pixel size is set.
    (img_is_calibrated(img) && !has_spatial_gate(m)) && (m.spatial_unit = SPATIAL_UNIT_UM)
    # cluster pop_types with no own sidecar → try to borrow from a co-clustered sibling (auto-share)
    (_is_cluster_pop_type(pop_type) && isempty(m.pops)) || return m
    borrowed = _borrow_cluster_pop_tree(img, String(value_name), string(pop_type); backfill_save=backfill_save)
    borrowed === nothing && return m
    # a borrowed map came from a sibling segmentation of the SAME image → same pixel sizes
    borrowed.physical_sizes = m.physical_sizes
    borrowed
end

"""
    pop_tree_sidecar(img, value_name; pop_type="flow") -> String | nothing

The gating sidecar that defines `value_name`'s `pop_type` map as `load_pop_tree(img; …)` reads it: its
own `gating_path` when that holds the map, the LENDER's when a cluster map is borrowed from a
co-clustered sibling (`_borrow_cluster_pop_source`), `nothing` when there is none. For readers that
fingerprint or cite the map by its file (share envelopes, figure staleness, export provenance) — an
`isfile` on the own path alone never sees a borrower's map move. Read-only.
"""
function pop_tree_sidecar(img::CciaImage, value_name::AbstractString;
                          pop_type::AbstractString = "flow")::Union{String,Nothing}
    own = gating_path(img._dir, String(value_name); pop_type = String(pop_type))
    _is_cluster_pop_type(pop_type) || return isfile(own) ? own : nothing
    # the same rule as `load_pop_tree(img)`: only a map with no pops of its own borrows
    isfile(own) && !isempty(load_pop_tree(img._dir, String(value_name); pop_type = pop_type,
                                          backfill_save = false).pops) && return own
    b = _borrow_cluster_pop_source(img, String(value_name), String(pop_type); backfill_save = false)
    b === nothing ? (isfile(own) ? own : nothing) : gating_path(img._dir, b.lender; pop_type = String(pop_type))
end

"""
    stored_pop_tree(img, value_name, pop_type) -> Union{PopulationTree,Nothing}

The map holding `value_name`'s stored `pop_type` populations, or `nothing` when it can have none. A
gate-drawn map (flow/track/region…) is per segmentation, so no sidecar file means no pops — the cheap
`isfile` skip. A CLUSTER pop_type often has no sidecar of its own: cluster pops are global to a run and
`load_pop_tree` lends them to every co-clustered sibling (`_borrow_cluster_pop_tree`), so it is always
loaded — skipping on the file hid exactly those borrowers. The one walk every "which pops does this
image have" reader shares (`has_stored_pops`, the observer's population enumerator, the board's
history scope). `backfill_save = false` keeps the load read-only (see `load_pop_tree`).
"""
function stored_pop_tree(img::CciaImage, value_name::AbstractString, pop_type::AbstractString;
                         backfill_save::Bool = true)
    (_is_cluster_pop_type(pop_type) || isfile(gating_path(img._dir, value_name; pop_type = pop_type))) ||
        return nothing
    load_pop_tree(img; value_name = value_name, pop_type = pop_type, backfill_save = backfill_save)
end

"""True when `value_name` has at least one stored (non-transient) `pop_type` population. Membership is
not evaluated — an authored pop that matches no cell still counts: the type exists on this image."""
function has_stored_pops(img::CciaImage, value_name::AbstractString, pop_type::AbstractString)::Bool
    m = stored_pop_tree(img, value_name, pop_type)
    m !== nothing && any(path -> !pop_at(m, path).transient, pop_paths(m))
end

"""Whether the user made the population at `path`: not the root, not transient, and not a task's own
`_`-prefixed one (`_aggregated…`, `_isolated…`, `ensure_filter_pop!`)."""
is_user_made_pop(m::PopulationTree, path::AbstractString)::Bool =
    !is_root(path) && !is_reserved_pop_name(pop_name(path)) && !pop_at(m, path).transient

"""The value_names whose cell gates (`flow`) hold at least one population the user made below the root:
what "this image is gated" means to the sidebar's flow rail (`docs/todo/FLOW_RAIL_PLAN.md`, decision G).
Read-only: it runs inside every image listing (`user_gated_value_names`, qc_gating.jl). A corrupt map
reads as not gated."""
img_gated_value_names(img::CciaImage)::Vector{String} = user_gated_value_names(img, "flow")

# Old-R `popDT(popType="clust", pops=c("A","B","C"))` returned those cluster pops across ALL
# segmentations used in the clustering run — pooled, tagged by value_name. Cluster pops are GLOBAL to a
# run (one shared `clusters.{suffix}` column across its segments), NOT per-segmentation like gates. So a
# BARE cluster-pop reference (root-relative `/A`, no value_name prefix) expands to EVERY co-clustered
# value_name; membership is then evaluated against each segment's own table (own or auto-shared def) and
# the rows pooled + value_name-tagged by the normal pop_df machinery. A value_name-prefixed ref
# ("T/A") is explicit and passes through unchanged (so a single-segmentation request still works). The
# runs are identified from the pop's own definition (every `clusters.{suffix}` its filter conditions read).
function _expand_cluster_pops(img::CciaImage, pops, pop_type::PopTypeArg, default_vn::AbstractString)
    _is_cluster_pop_type(pop_type) || return pops
    granularity = string(pop_type) == "trackclust" ? :track : :cell
    vns = versioned_keys(img.label_props)
    out = String[]
    for p0 in pops
        p = String(p0)
        if !(startswith(p, "/") || is_root(p)); push!(out, p); continue; end   # explicit "vn/path" → keep
        is_root(p) && (push!(out, p); continue)                                # root has no cluster expansion
        # find the run this pop belongs to: a value_name whose OWN sidecar defines it as a cluster filter
        suffixes = String[]; home = ""
        for vn in vns
            m = load_pop_tree(img._dir, String(vn); pop_type=pop_type)
            has_pop(m, p) || continue
            suffixes = cluster_pop_suffixes(m.pops[p])                         # every condition's run
            isempty(suffixes) || (home = String(vn); break)
        end
        isempty(suffixes) && (push!(out, p); continue)                         # unknown → leave to default_vn
        # the segmentations of the defining one's RUN — one clustered separately under the same suffix
        # has its own cluster ids, so its `/A` is another cluster (`cluster_run_tables`); a pop on
        # several runs (a compound filter) lives on the segmentations in ALL of them
        fam = _cluster_measure_family(pop_type)
        in_all = reduce(intersect, ([v for (_, v) in cluster_run_tables([img], sfx, img, home;
                                                                        granularity=granularity, family=fam)]
                                    for sfx in suffixes))
        isempty(in_all) && (push!(out, p); continue)
        for vn in in_all
            push!(out, "$(vn)$(p)")                                            # "/A" → "B/A", "T/A", …
        end
    end
    unique(out)
end

"""
    stale_cluster_pops(imgs, pop_type, refs; expand, default_vn) -> Dict("pops", "images") | nothing

The cluster populations among `refs` (`"vn/path"`, or a bare path read as `pop_df` reads it) whose
clusters were picked before their run was re-run on one of `imgs` (`cluster_pop_stale_in`), so what is
drawn may be of other cells. `nothing` when none is. `expand`: a bare path means every segmentation of its
run, as in `pop_df`. THE rule behind every reply's `stalePops`.
"""
function stale_cluster_pops(imgs, pop_type::PopTypeArg, refs; expand::Bool, default_vn = nothing)
    _is_cluster_pop_type(pop_type) || return nothing
    refs = String[String(r) for r in refs]
    pops = Set{String}(); images = Set{String}()
    for img in imgs
        vn0 = resolve_value_name(img, default_vn)
        read = expand ? _expand_cluster_pops(img, refs, pop_type, vn0) : refs
        for (vn, paths) in _group_pops_by_value_name(read, vn0)
            img_has_value_name(img, vn) || continue
            m = stored_pop_tree(img, vn, string(pop_type); backfill_save = false)
            m === nothing && continue
            for path in paths
                cluster_pop_stale_in(m, path, img) === nothing && continue
                push!(pops, string(vn, path)); push!(images, img.uid)
            end
        end
    end
    _stale_pops_dict(pops, images)
end
_stale_pops_dict(pops, images) = isempty(pops) ? nothing :
    Dict{String,Any}("pops" => sort!(collect(pops)), "images" => sort!(collect(images)))
# several `stale_cluster_pops` answers as one
function _merge_stale_pops(answers)
    pops = Set{String}(); images = Set{String}()
    for a in answers
        a === nothing && continue
        union!(pops, a["pops"]); union!(images, a["images"])
    end
    _stale_pops_dict(pops, images)
end

