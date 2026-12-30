# Reading a set's `LeadTable`: its design, its cells or tracks through `pop_df` — called as the summary
# plot calls it, so the numbers are the plot's — and what tells two populations apart, from their gates,
# filters and clustering runs. Read-only. The engine itself (leads.jl) never touches a project.

# ── What a column is made of ───────────────────────────────────────────────────────────────────────

# The run a column name after its prefix belongs to: the longest recorded name it equals or extends by a
# `.level` share (`movement.1` → `movement`), or nothing.
function _lead_run_key(names, rest::AbstractString)
    hits = [String(k) for k in names if rest == k || startswith(rest, string(k, "."))]
    isempty(hits) ? nothing : argmax(length, hits)
end

"""
    _lead_source_columns(img, vn, col; track = false) -> Vector{String}

The measures `col` is made of on one segmentation, intensities by channel name. A cluster or region code (or
a track's share of one) is made of the features its run recorded (`{props}.clustfeatures.json`), a track
pseudotime of its clustering's, an HMM state of the measures its model was fitted on (`{props}.hmmfit.json`), a
population share of what defines the population; followed until plain measures are left. A run with no
record stays under its own name, which the measure table doesn't know. `track`: the column is on the track table.
"""
function _lead_source_columns(img::CciaImage, vn::AbstractString, col::AbstractString; track::Bool = false,
                              seen::Set{String} = Set{String}())::Vector{String}
    col in seen && return String[]
    push!(seen, String(col))
    cell, tracks = img_label_props_path(img, vn), img_track_props_path(img, vn)
    follow(cols; track = false) = unique!(reduce(vcat, (_lead_source_columns(img, vn, c; track, seen) for c in cols); init = String[]))
    # a run's features, or nothing when it recorded none
    function run_features(props, family, rest)
        run = _lead_run_key(_clustfeatures_suffixes(props; family), rest)
        run === nothing && return nothing
        f = _clustfeatures_features(props, run; family)
        isempty(f) ? nothing : follow(f; track = props == tracks)
    end
    rest, family = _clustfeatures_split_key(col)         # a code column is spelled like its run's record
    if family !== nothing
        # on the track table a code is the track clustering's; a share (`clusters.x.1`) is of the cells' codes
        on_tracks = track && rest in _clustfeatures_suffixes(tracks; family)
        return something(run_features(on_tracks ? tracks : cell, family, rest), [String(col)])
    end
    startswith(col, "path.") && return something(run_features(tracks, "clusters", col[ncodeunits("path.")+1:end]), [String(col)])
    for prefix in (_HMM_STATE_PREFIX, _HMM_TRANS_PREFIX)
        startswith(col, prefix) || continue
        run = _lead_run_key(keys(read_props_sidecar(hmm_fit_path(cell))), col[ncodeunits(prefix)+1:end])
        fit = run === nothing ? nothing : hmm_fit_entry(cell, run)
        on = fit === nothing ? String[] : String[string(m) for m in get(fit, "modelMeasurements", String[])]
        return isempty(on) ? [String(col)] : follow(on)
    end
    if is_pop_fraction(col)
        m = load_pop_tree(img; value_name = vn, pop_type = "flow", backfill_save = false)
        return _lead_defining_columns(img, vn, m, pop_fraction_path(col); seen)
    end
    canonical_channel_columns([col], channel_names(img; value_name = vn); shadow = _props_real_cols(cell))
end

# The path and every population above it, minus a derived leaf (`_tracked`): a filter, not a definition.
function _lead_pop_chain(path::AbstractString)::Vector{String}
    out = String[]
    p = String(path)
    while !is_root(p)
        haskey(_DERIVED_POPS, pop_name(p)) || pushfirst!(out, p)
        p = pop_parent(p)
    end
    out
end

"""
    _lead_defining_columns(img, vn, m, path; shared = []) -> Vector{String}

Every measure that decides membership of `path` in the population tree `m`: the gate axes and filters of the
population and of each one above it, and of every population a boolean or a track class refers to.
Populations in `shared` are left out.
"""
function _lead_defining_columns(img::CciaImage, vn::AbstractString, m::PopulationTree, path::AbstractString;
                                shared = String[], seen::Set{String} = Set{String}())::Vector{String}
    track = is_track_grained(m.pop_type)
    unique!(String[c for node in _lead_defining_pops(m, path; shared) for col in _lead_pop_columns(m, node)
                     for c in _lead_source_columns(img, vn, col; track, seen = copy(seen))])
end

# Every population that decides membership of `path`: itself and all `_pop_deps` reaches, minus `shared`.
function _lead_defining_pops(m::PopulationTree, path::AbstractString; shared = String[])::Vector{String}
    out = String[]; done = Set{String}(shared)
    function walk(node)
        (is_root(node) || node in done) && return
        push!(done, node)
        haskey(_DERIVED_POPS, pop_name(node)) && return walk(pop_parent(node))
        has_pop(m, node) || return
        push!(out, node)
        foreach(walk, _pop_deps(m, node))
    end
    walk(path)
    out
end

# Whether the image has the population at all: one drawn on some images only adds no cells elsewhere, so those
# replicates lack that side. A derived leaf (`_tracked`) is there when its population is.
function _lead_has_pop(img::CciaImage, vn::AbstractString, path::AbstractString, pop_type::AbstractString)::Bool
    tree_type = pop_tree_type(pop_type)
    own = haskey(_DERIVED_POPS, pop_name(path)) ? pop_parent(path) : path
    (tree_type === nothing || is_root(own)) && return true
    has_pop(load_pop_tree(img; value_name = vn, pop_type = tree_type, backfill_save = false), own)
end

# A column these cells or tracks don't have: does the measure exist at another level (`area` on tracks is `area.mean`), or not
# at all? Read from the tables of the images compared, since `lead_measures` leaves out what it doesn't offer (a position, a time).
function _lead_no_column(imgs, c::LeadContrast, col, segmentations)
    alike = String[]
    for vn in segmentations, i in imgs
        img_has_value_name(i, vn) || continue
        for (gran, path) in ((:cell, img_label_props_path(i, vn)), (:track, img_track_props_path(i, vn)))
            isfile(path) || continue
            lp = label_props(path)
            have = vcat(col_names(lp), col_names(lp; data_type = :obs), gran == :cell ? centroid_columns(lp) : String[])
            gran == :cell && (have = canonical_channel_columns(have, channel_names(i; value_name = vn)))
            append!(alike, "$m on $(gran)s" for m in have if _lead_measure_base(m) == _lead_measure_base(col) && (m, gran) != (col, c.granularity))
        end
    end
    isempty(alike) && _lead_refuse(LEAD_NO_MEASURE, "No measure \"$(col)\" on these $(c.granularity)s")
    _lead_refuse(LEAD_WRONG_LEVEL, "No measure \"$(col)\" on these $(c.granularity)s; the set has $(join(unique(alike), ", "))")
end

# Two populations are compared within the same movies: where a replicate has a movie with values on both sides, one with
# values on a single side would put a difference between movies into the effect, so its rows go. A replicate that has no
# movie with both keeps one side only, so it is left out by name. → which rows stay, and whether any movie has one side only.
function _lead_same_movies(df, c::LeadContrast, rep)::Tuple{BitVector,Bool}
    side = [findfirst(==(string(v, p)), c.pops) for (v, p) in zip(df.value_name, df.pop)]
    x, uid = _lead_float.(df[!, c.measure]), string.(df.uID)
    ids = [Set(uid[i] for i in eachindex(uid) if side[i] == k && isfinite(x[i])) for k in 1:2]
    of(u) = get(rep, u, "")
    both = intersect(ids...)
    # without this, populations of different mice would be compared as two groups
    if !any(!isempty ∘ of, both)
        cells = [Set(uid[i] for i in eachindex(uid) if side[i] == k) for k in 1:2]
        held = setdiff(Set(of.(collect(intersect(cells...)))), [""])
        length(held) >= LEAD_MIN_REPLICATES && _lead_refuse(LEAD_NO_MEASURE, "No image has $(c.measure) for both populations, so they can't be compared within one")
        _lead_refuse(LEAD_TOO_FEW, isempty(held) ? "No image has both populations, so they can't be compared within one" :
            "Only $(length(held)) replicate(s) hold both $(c.pops[1]) and $(c.pops[2]); a comparison needs $(LEAD_MIN_REPLICATES)")
    end
    paired, first_side = Set(of.(collect(both))), Set(of.(collect(ids[1])))
    BitVector(uid[i] in ids[3-side[i]] || !(of(uid[i]) in paired || (side[i] == 2 && of(uid[i]) in first_side)) for i in eachindex(uid)), ids[1] != ids[2]
end

# Sizes that count pixels or voxels (docs/DATAMODEL.md): the same cell gives another number at another pixel size.
const _LEAD_PIXEL_SIZE = r"^(?:area|convex_area|perimeter|equivalent_diameter(?:_area)?|feret_diameter_max)(?:\.mean)?$"

# Between groups of images a value has to mean the same in all of them. → may (sizes in pixels, depth) be compared?
function _lead_shared_units(imgs)
    scale(i) = (intersect(img_scale_axes(i), (:XY, :Z)), first(img_physical_sizes(i)))
    same = allequal(scale.(imgs))
    (; size = same, depth = same || all(i -> issubset((:XY, :Z), img_scale_axes(i)), imgs))
end

# The columns one population is cut on itself. A track class has none of its own: it is made of the
# populations it chooses between.
_lead_pop_columns(m::PopulationTree, node::AbstractString)::Vector{String} =
    (p = pop_at(m, node); p.track_class_of === nothing ? _pop_columns(p) : String[])

# Whether population `node` is cut the same way on two images: one definition, and a cluster code from one run.
function _lead_same_cut(node, vn, (img, m), (other, n); track::Bool)::Bool
    has_pop(n, node) || return false
    p, q = pop_at(m, node), pop_at(n, node)
    _gate_canon(_pop_own_defn(m, p)) == _gate_canon(_pop_own_defn(n, q)) || return false
    (pop_has_spatial_gate(p) && m.spatial_unit != n.spatial_unit) && return false
    props(i) = track ? img_track_props_path(i, vn) : img_label_props_path(i, vn)
    all(_lead_pop_columns(m, node)) do col
        rest, family = _clustfeatures_split_key(col)
        family === nothing && return true
        run = something(_lead_run_key(_clustfeatures_suffixes(props(img); family), rest), rest)
        same_cluster_run(props(img), img.uid, props(other), other.uid, run; family)
    end
end

# What defines the one population of a group comparison AND is cut differently between the compared images:
# only that can make the groups differ by itself.
function _lead_group_definition(imgs, c::LeadContrast, groups::AbstractDict)::Vector{String}
    tree_type = pop_tree_type(c.pop_type)
    tree_type === nothing && return String[]
    vn, path = _split_pop_ref(only(c.pops), "")
    at = filter(p -> p == ROOT || !haskey(_DERIVED_POPS, pop_name(p)), [path, pop_parent(path)])
    is_root(first(at)) && return String[]
    trees = [(i, load_pop_tree(i; value_name = vn, pop_type = tree_type, backfill_save = false))
             for i in imgs if get(groups, i.uid, "") in c.groups && img_has_value_name(i, vn)]
    filter!(x -> has_pop(last(x), first(at)), trees)               # an image without the population adds no cells
    track = is_track_grained(tree_type)
    out = String[]
    for (img, m) in trees, node in _lead_defining_pops(m, path)
        all(x -> _lead_same_cut(node, vn, (img, m), x; track), trees) && continue
        p = pop_at(m, node)
        if p.track_class_of !== nothing      # another threshold or level: made of what its sub-populations are cut on
            append!(out, _lead_defining_columns(img, vn, m, node; shared = _lead_pop_chain(p.parent)))
            continue
        end
        for col in _lead_pop_columns(m, node)
            append!(out, _lead_source_columns(img, vn, col; track))
        end
    end
    sort!(unique!(out))
end

# What tells the two populations apart on these images. A gate both sit under (the same `/qc` parent)
# cuts both the same way, so it can't make them differ and is left out.
function _lead_definition(imgs, c::LeadContrast)::Vector{String}
    tree_type = pop_tree_type(c.pop_type)
    tree_type === nothing && return String[]                       # `labels`: every cell, no gate
    (va, pa), (vb, pb) = _split_pop_ref.(c.pops, "")
    shared = va == vb ? intersect(_lead_pop_chain(pa), _lead_pop_chain(pb)) : String[]
    out = String[]
    for img in imgs, (vn, path) in ((va, pa), (vb, pb))
        img_has_value_name(img, vn) || continue
        m = load_pop_tree(img; value_name = vn, pop_type = tree_type, backfill_save = false)
        append!(out, _lead_defining_columns(img, vn, m, path; shared))
    end
    sort!(unique!(out))
end

# ── The design ─────────────────────────────────────────────────────────────────────────────────────

# The design a comparison runs on, or the reason there is none (Decision 9).
function _lead_design(s::CciaSet)::ExperimentDesign
    d = experiment_design(s)
    d === nothing && _lead_refuse("This set has no design yet: name its replicate first")
    (d.status == DESIGN_CONFIRMED || d.mode == DESIGN_EXPLORATORY) ||
        _lead_refuse("The design is only suggested so far: confirm it, or keep it as exploratory")
    isempty(d.parents) && _lead_refuse("The design names no replicate, so nothing can be counted")
    d
end

# The contrast with its group attribute filled in from the design, checked against the images' values.
function _lead_with_group(c::LeadContrast, d::ExperimentDesign, groups::AbstractDict)::LeadContrast
    c.kind == LEAD_ATTR || return c
    isempty(d.group) && _lead_refuse("The design names no group, so there are no groups to compare")
    (isempty(c.attr) || c.attr == d.group) ||
        _lead_refuse("Groups are compared on the design's own group, $(join(d.group, " × ")), not on $(join(c.attr, " × "))")
    have = sort!(unique(values(groups)))
    for g in c.groups
        g in have || _lead_refuse("No image has $(join(d.group, " × ")) \"$(g)\" (there is $(join(have, ", ")))")
    end
    LeadContrast(c.kind, c.measure, c.granularity, c.pop_type, c.pops, d.group, c.groups)
end

# The other attributes to look at the effect in: the design's group and every parent above the innermost.
# The innermost parent and the unit name the replicates themselves (`_design_confounded` leaves them out too).
function _lead_levels(imgs, d::ExperimentDesign, c::LeadContrast)
    attrs = setdiff(vcat(d.group, d.parents[1:end-1]), c.attr)
    Pair{String,Dict{String,String}}[a => Dict{String,String}(
        i.uid => strip(string(get(i.attr, a, ""))) for i in imgs if !isempty(strip(string(get(i.attr, a, ""))))) for a in attrs]
end

# ── The cells ──────────────────────────────────────────────────────────────────────────────────────

const LEAD_DURATION_COL = "live.track.duration"

# (image, track) → value of `col` over a frame with one row per track (`mean` when it has several).
function _lead_by_track(df::DataFrame, tid::AbstractString, col::AbstractString)
    acc = Dict{Tuple{String,Int},Tuple{Float64,Int}}()
    (tid in names(df) && col in names(df)) || return Dict{Tuple{String,Int},Float64}()
    for (u, t, x) in zip(df.uID, df[!, tid], df[!, col])
        z = _lead_float(x)
        (is_track_id(t) && isfinite(z)) || continue
        k = (String(u), Int(t))
        s, n = get(acc, k, (0.0, 0))
        acc[k] = (s + z, n + 1)
    end
    Dict(k => s / n for (k, (s, n)) in acc)
end

# The nuisances *matched* matches for (Decision 5), added to `df` where its own read doesn't carry them: a
# cell's track duration comes from the track table, a track's depth and time from its cells (their mean).
function _lead_add_nuisances!(df::DataFrame, imgs, c::LeadContrast, centroids)::Vector{Pair{String,String}}
    on_tracks = c.granularity == :track
    add!(col, tid, look) = begin
        have = col in names(df) ? _lead_float.(df[!, col]) : fill(NaN, nrow(df))
        tids, vns, uids = df[!, tid], df.value_name, df.uID
        for i in eachindex(tids)
            t = tids[i]
            is_track_id(t) || continue
            z = get(look, (String(vns[i]), String(uids[i]), Int(t)), nothing)
            z === nothing || (have[i] = z)
        end
        df[!, col] = have
    end
    # `read(vn, images, uids, col)` → (image, track) → value, over every tracked segmentation here
    function joined(col, read)
        out = Dict{Tuple{String,String,Int},Float64}()
        for vn in unique(String.(df.value_name))
            ims = filter(i -> img_has_value_name(i, vn) && is_tracked(i; value_name = vn), imgs)
            isempty(ims) && continue
            for ((u, t), z) in read(vn, ims, [i.uid for i in ims], col)
                out[(vn, u, t)] = z
            end
        end
        out
    end
    if on_tracks
        cells(vn, ims, uids, col) = _lead_by_track(pop_df(ims, uids, "labels", ["$vn/labels"]; pop_cols = ["track_id"], centroids),
                                                   "track_id", col)
        foreach(col -> add!(col, "label", joined(col, cells)), ("centroid_z", "centroid_t"))
    elseif "track_id" in names(df)
        tracks(vn, ims, uids, col) = _lead_by_track(pop_df(ims, uids, "live", [ROOT_TRACKED]; value_name = vn, granularity = :track,
                                                           pop_cols = [col]), "label", col)
        LEAD_DURATION_COL in names(df) || add!(LEAD_DURATION_COL, "track_id", joined(LEAD_DURATION_COL, tracks))
    end
    all_ = ["size" => (on_tracks ? "area.mean" : "area"), "depth" => "centroid_z", "time" => "centroid_t",
            "track duration" => LEAD_DURATION_COL]
    [n => col for (n, col) in all_ if col in names(df) && any(isfinite ∘ _lead_float, df[!, col])]
end

"""
    lead_table(set, c; extra = []) -> (; contrast, table, extra, uneven)

The `LeadTable` a contrast runs on: the set's included images, its design's replicates and groups, and the
cells or tracks as the replicate plot reads them. The returned contrast is completed (an intensity by its
channel name, the design's group attribute): its key is the one to store. `extra` measures are read beside,
and come back under their column names. Throws `LeadRefused` when the design isn't ready or the names don't match.
"""
function lead_table(s::CciaSet, c::LeadContrast; extra = String[])
    d = _lead_design(s)
    imgs = filter(image_included, s._images)
    isempty(imgs) && _lead_refuse("The set has no included images")
    uids = [i.uid for i in imgs]
    groups = image_attr_groups(imgs, uids, d.group)
    c = _lead_with_group(c, d, groups)

    targets = [_split_pop_ref(p, "") for p in c.pops]
    of(vn) = filter(i -> img_has_value_name(i, vn), imgs)
    for vn in unique(first.(targets))
        isempty(of(vn)) && _lead_refuse("No included image has a segmentation \"$(vn)\" (there is " *
            "$(join(sort!(unique(reduce(vcat, img_value_names.(imgs); init = String[]))), ", ")))")
    end
    vn1 = first(first(targets))
    named(ms) = _named_plot_cols(of(vn1), vn1, ms; pop_type = c.pop_type)
    asked = vcat(c.measure, String.(extra))
    cols = try named(asked) catch e
        e isa ArgumentError || rethrow()
        # the plot's reason lists image ids; this one ends up in front of the analyst
        reads(m) = try named([m]); true catch err; err isa ArgumentError ? false : rethrow() end
        _lead_refuse(LEAD_NO_MEASURE, join(filter(!reads, asked), " and "), " is not on every image, or is there twice, so it can't be used")
    end
    c = LeadContrast(c.kind, cols[1], c.granularity, c.pop_type, c.pops, c.attr, c.groups)

    on_tracks = c.granularity == :track
    # µm where every image has them, so depths of different movies can be matched and compared
    centroids = all(img_is_calibrated, imgs) ? :physical : :pixel
    units = c.kind == LEAD_ATTR ? _lead_shared_units(imgs) : (; size = true, depth = true)
    !units.depth && cols[1] in ("centroid_x", "centroid_y", "centroid_z") &&
        _lead_refuse(LEAD_NO_MEASURE, "Not every image has a pixel size, so a position can't be compared between groups")
    !units.size && occursin(_LEAD_PIXEL_SIZE, cols[1]) &&
        _lead_refuse(LEAD_NO_MEASURE, "\"$(cols[1])\" counts pixels and the images differ in pixel size, so it can't be compared between groups")
    # each population read on its own: read together, a cell both hold would go to one of them, and the
    # other's value would be of its remaining cells
    lacking = Dict{String,Vector{String}}()      # no cell of it: empty there, not drawn, or not even its segmentation
    frames = map(targets) do (vn, path)
        ims = filter(i -> _lead_has_pop(i, vn, path, c.pop_type), of(vn))
        isempty(ims) && _lead_refuse("No included image has a population \"$(vn)$(path)\"")
        size_cols = on_tracks ? ["area.mean", LEAD_DURATION_COL] :
                    any(i -> is_tracked(i; value_name = vn), ims) ? ["area", "track_id"] : ["area"]
        cells = pop_df(ims, [i.uid for i in ims], c.pop_type, [path]; value_name = vn, granularity = c.granularity,
                       pop_cols = unique(vcat(cols, size_cols)), expand_cluster_pops = false, centroids = on_tracks ? false : centroids)
        lacking[vn * path] = nrow(cells) == 0 ? uids : setdiff(uids, string.(cells.uID))
        cells
    end
    df = reduce((a, b) -> vcat(a, b; cols = :union), filter!(d -> nrow(d) > 0, frames); init = DataFrame())
    have = nrow(df) == 0 ? Set{String}() : Set(string.(df.value_name, df.pop))
    for p in c.pops
        p in have || _lead_refuse(LEAD_TOO_FEW, "Population \"$(p)\" has no $(c.granularity)s on the included images")
    end
    for col in cols
        col in names(df) || _lead_no_column(filter(i -> any(p -> !(i.uid in lacking[p]), c.pops), imgs), c, col, unique(first.(targets)))
        # a code (a cluster, an HMM state, a handful of whole numbers) has no mean: the plot's own rule
        # (`_summary_agg`), with a yes/no measure's mean being its share
        (any(vn -> _is_var_measure(_plot_quantity_set(of(vn), vn, col, c.granularity), col), unique(first.(targets))) ||
         !_is_categorical_col(df[!, col], col) || _is_boolean_measure(df[!, col])) ||
            _lead_refuse(LEAD_UNSUPPORTED, "\"$(col)\" holds codes, not amounts, so it has no mean to compare")
    end
    replicates = design_replicates(imgs, uids, d.parents)
    uneven = false
    if c.kind == LEAD_POPS
        keep, uneven = _lead_same_movies(df, c, replicates)
        df = df[keep, :]
    end
    nuisances = _lead_add_nuisances!(df, imgs, c, centroids)
    # what doesn't mean the same in every image can't be matched for: no values, so that check can't run
    for (k, (name, col)) in enumerate(nuisances)
        (name == "size" && !units.size) || (name == "depth" && !units.depth) || continue
        df[!, "unlike_$name"] = fill(NaN, nrow(df))
        nuisances[k] = name => "unlike_$name"
    end
    units.size || foreach(col -> df[!, col] = fill(NaN, nrow(df)), filter(contains(_LEAD_PIXEL_SIZE), cols[2:end]))
    channels = String[]; sources = String[]
    for vn in unique(first.(targets)), i in of(vn)
        union!(channels, something(channel_names(i; value_name = vn), String[]))
        union!(sources, _lead_source_columns(i, vn, c.measure; track = on_tracks))
    end
    table = LeadTable(df; replicates, groups,
                      levels = _lead_levels(imgs, d, c), nuisances, channels, sources, images = uids, lacking,
                      definition = c.kind == LEAD_POPS ? _lead_definition(imgs, c) : _lead_group_definition(imgs, c, groups))
    (; contrast = c, table, extra = cols[2:end], uneven)
end

function lead_compare(s::CciaSet, c::LeadContrast)::LeadComparison
    r = lead_table(s, c)
    lead_compare(r.table, r.contrast)
end

function lead_match(s::CciaSet, c::LeadContrast, measure::AbstractString)::LeadCheck
    r = lead_table(s, c; extra = [measure])
    lead_match(r.table, r.contrast, only(r.extra); name = measure)
end

# ── What a set offers ──────────────────────────────────────────────────────────────────────────────

"""
    lead_readiness(set) -> (; reason, replicate, group, n, groups)

Whether a set can be searched (Decision 9): a design that is confirmed or kept as exploratory, a named
replicate, and `LEAD_MIN_REPLICATES` of them. With a group that has several values, some two of those values
have to hold that many: the same ones when the values share replicates, each its own when they share none.
`reason` is `:ok`, `:noImages`, `:noDesign`, `:notConfirmed`, `:noReplicate` or `:tooFewReplicates`; `replicate`
and `group` are the design's attributes, `n` the replicates in the included images, `groups` group value => its replicates.
"""
function lead_readiness(s::CciaSet)
    imgs = filter(image_included, s._images)
    d = experiment_design(s)
    parents, group = d === nothing ? (String[], String[]) : (d.parents, d.group)
    uids = [i.uid for i in imgs]
    reps = design_replicates(imgs, uids, parents)
    of = image_attr_groups(imgs, uids, group)
    held = Dict{String,Set{String}}()
    for u in uids
        (haskey(reps, u) && !isempty(get(of, u, ""))) && push!(get!(held, of[u], Set{String}()), reps[u])
    end
    n = length(Set(values(reps)))
    function comparable(a, b)
        kind, shared = replicate_pairing(Dict(1 => held[a], 2 => held[b]))
        kind == :unpaired ? min(length(held[a]), length(held[b])) >= LEAD_MIN_REPLICATES : length(shared) >= LEAD_MIN_REPLICATES
    end
    names = sort!(collect(keys(held)))
    enough = n >= LEAD_MIN_REPLICATES &&
             (length(names) < 2 || any(comparable(a, b) for (k, a) in enumerate(names) for b in names[k+1:end]))
    reason = isempty(imgs) ? :noImages : d === nothing ? :noDesign :
             !(d.status == DESIGN_CONFIRMED || d.mode == DESIGN_EXPLORATORY) ? :notConfirmed :
             isempty(parents) ? :noReplicate : enough ? :ok : :tooFewReplicates
    (; reason, replicate = parents, group, n, groups = [k => length(held[k]) for k in names])
end

"""
    lead_data_stamp(set) -> String

A digest of what a comparison on the set reads: the included images with their replicate and group, and per segmentation the
gates, clustering records, cell and track tables, calibration and channel names (`_gating_inputs_stamp`). The same stamp =
a comparison made again would give the same answer.
"""
function lead_data_stamp(s::CciaSet)::String
    imgs = sort(filter(image_included, s._images); by = i -> i.uid)
    ready, uids = lead_readiness(s), [i.uid for i in imgs]
    reps, of = design_replicates(imgs, uids, ready.replicate), image_attr_groups(imgs, uids, ready.group)
    io = IOBuffer()
    println(io, ready.replicate, ready.group)
    for i in imgs
        println(io, i.uid, "|", get(reps, i.uid, ""), "|", get(of, i.uid, ""))
        for vn in sort(img_value_names(i))
            println(io, vn, "|", _gating_inputs_stamp(i, vn), "|", file_stamp(img_track_props_path(i, vn)))
        end
    end
    bytes2hex(SHA.sha256(take!(io)))
end

# Columns that say which cell or track this is, how it was built, or where its bounding box lies: nothing to compare.
_lead_is_bookkeeping(col) = _is_code_set_name(col) || startswith(col, _HMM_STATE_PREFIX) || startswith(col, _HMM_TRANS_PREFIX) ||
    something(lead_measure_family(col), (; family = "")).family in ("identity", "lineage") ||
    occursin(r"(^track_source$|^bbox-|instance_id$|\.contact_id#|aggregate\.id)", col)

"""
    lead_measures(set) -> Vector{(; segmentation, granularity, measures)}

The measures `lead_compare` can take on a set's included images: per segmentation, those of its cells and
those of its tracks, intensities by channel name. Codes, ids, columns with no value and channels some of the
images lack are left out, by the rules `lead_table` refuses them with. A per-track summary of a cell measure (`area.mean`) also works and isn't listed.
"""
function lead_measures(s::CciaSet)
    imgs = filter(image_included, s._images)
    out = @NamedTuple{segmentation::String, granularity::Symbol, measures::Vector{String}}[]
    # one table's numeric columns, each judged on the first image that holds it
    function offered(paths, named)
        seen = Set{String}(); cols = String[]
        for (img, path) in paths
            isfile(path) || continue
            lp = label_props(path)
            vars, obs = col_names(lp), col_names(lp; data_type = :obs)
            new = filter(c -> !(c in seen) && !_lead_is_bookkeeping(c), vcat(vars, obs))
            isempty(new) && continue
            union!(seen, new)
            df = label_props(path) |> select_cols(new) |> as_df
            for c in new
                c in names(df) || continue
                any(isfinite ∘ _lead_float, df[!, c]) || continue
                (c in vars || !_is_categorical_col(df[!, c], c) || _is_boolean_measure(df[!, c])) && append!(cols, named(img, [c]))
            end
        end
        unique!(cols)
    end
    for vn in sort!(unique(reduce(vcat, (String.(img_value_names(i)) for i in imgs); init = String[])))
        ims = filter(i -> img_has_value_name(i, vn), imgs)
        cells = offered([(i, img_label_props_path(i, vn)) for i in ims],
                        (i, cs) -> canonical_channel_columns(cs, channel_names(i; value_name = vn)))
        chans = [something(channel_names(i; value_name = vn), String[]) for i in ims]
        partial = setdiff(union(chans...), intersect(chans...))
        filter!(c -> !(c in partial), cells)
        # depth, where every image has it in µm
        all(i -> issubset((:XY, :Z), img_scale_axes(i)), imgs) && any(i -> "centroid_z" in centroid_columns(label_props(i; value_name = vn)), ims) && push!(cells, "centroid_z")
        isempty(cells) || push!(out, (; segmentation = vn, granularity = :cell, measures = cells))
        tracks = offered([(i, img_track_props_path(i, vn)) for i in ims], (_, cs) -> cs)
        isempty(tracks) || push!(out, (; segmentation = vn, granularity = :track, measures = tracks))
    end
    out
end

"""
    lead_plot_limits(set, c) -> (; uneven, one_sided, unplaced, share)

What a replicate plot has to be told, or can't show, to draw a comparison's own values. `uneven`: some movie has only
one of the two populations; the comparison leaves it out, so the plot has to (`shared_images`). `one_sided`: a
replicate has no movie with both; the comparison leaves the replicate out, a plot can draw it. `unplaced`: a compared image has no
replicate; the comparison drops it, a plot draws it as a point of its own. `share`: the populations have cells (or
tracks) in common, so the plot has to keep them in both (`whole_pops`).
"""
function lead_plot_limits(s::CciaSet, c::LeadContrast)
    r = lead_table(s, c)
    c, t = r.contrast, r.table
    uids = String.(t.cells.uID)
    compared(u) = c.kind == LEAD_POPS || get(t.groups, u, "") in c.groups
    of(p) = Set((uids[i], String(t.cells.value_name[i]), Int(t.cells.label[i]))
                for i in eachindex(uids) if string(t.cells.value_name[i], t.cells.pop[i]) == p)
    (; uneven = r.uneven, one_sided = c.kind == LEAD_POPS && !isempty(_lead_setup(t, c).left_out),
       unplaced = any(u -> compared(u) && !haskey(t.replicates, u), unique(uids)),
       share = c.kind == LEAD_POPS && !isdisjoint(of(c.pops[1]), of(c.pops[2])))
end
