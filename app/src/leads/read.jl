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
# cell's track length comes from the track table, a track's depth and time from its cells (their mean).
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
            "track length" => LEAD_DURATION_COL]
    [n => col for (n, col) in all_ if col in names(df) && any(isfinite ∘ _lead_float, df[!, col])]
end

"""
    lead_table(set, c; extra = []) -> (contrast, table, extra)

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
    cols = try _named_plot_cols(of(vn1), vn1, vcat(c.measure, String.(extra)); pop_type = c.pop_type) catch e
        e isa ArgumentError ? _lead_refuse(e.msg) : rethrow()
    end
    c = LeadContrast(c.kind, cols[1], c.granularity, c.pop_type, c.pops, c.attr, c.groups)

    on_tracks = c.granularity == :track
    # µm where every image has them, so depths of different movies can be matched
    centroids = all(img_is_calibrated, imgs) ? :physical : :pixel
    # each population read on its own: read together, a cell both hold would go to one of them, and the
    # other's value would be of its remaining cells
    frames = map(targets) do (vn, path)
        ims = of(vn)
        size_cols = on_tracks ? ["area.mean", LEAD_DURATION_COL] :
                    any(i -> is_tracked(i; value_name = vn), ims) ? ["area", "track_id"] : ["area"]
        read(centroids) = pop_df(ims, [i.uid for i in ims], c.pop_type, [path]; value_name = vn, granularity = c.granularity,
                                 pop_cols = unique(vcat(cols, size_cols)), expand_cluster_pops = false, centroids)
        cells = read(on_tracks ? false : centroids)
        # a position compared itself is the plot's, in pixels
        (centroids == :physical && startswith(cols[1], "centroid_") && cols[1] in names(cells)) && (cells[!, cols[1]] = read(:pixel)[!, cols[1]])
        cells
    end
    df = reduce((a, b) -> vcat(a, b; cols = :union), filter!(d -> nrow(d) > 0, frames); init = DataFrame())
    have = nrow(df) == 0 ? Set{String}() : Set(string.(df.value_name, df.pop))
    for p in c.pops
        p in have || _lead_refuse("Population \"$(p)\" has no $(c.granularity)s on the included images")
    end
    for col in cols
        col in names(df) || _lead_refuse("No measure \"$(col)\" on these $(c.granularity)s")
        # a code (a cluster, an HMM state, a handful of whole numbers) has no mean: the plot's own rule
        # (`_summary_agg`), with a yes/no measure's mean being its share
        (any(vn -> _is_var_measure(_plot_quantity_set(of(vn), vn, col, c.granularity), col), unique(first.(targets))) ||
         !_is_categorical_col(df[!, col], col) || _is_boolean_measure(df[!, col])) ||
            _lead_refuse("\"$(col)\" holds codes, not amounts, so it has no mean to compare")
    end
    nuisances = _lead_add_nuisances!(df, imgs, c, centroids)
    channels = String[]; sources = String[]
    for vn in unique(first.(targets)), i in of(vn)
        union!(channels, something(channel_names(i; value_name = vn), String[]))
        union!(sources, _lead_source_columns(i, vn, c.measure; track = on_tracks))
    end
    table = LeadTable(df; replicates = design_replicates(imgs, uids, d.parents), groups,
                      levels = _lead_levels(imgs, d, c), nuisances, channels, sources,
                      definition = c.kind == LEAD_POPS ? _lead_definition(imgs, c) : _lead_group_definition(imgs, c, groups))
    (; contrast = c, table, extra = cols[2:end])
end

function lead_compare(s::CciaSet, c::LeadContrast)::LeadComparison
    r = lead_table(s, c)
    lead_compare(r.table, r.contrast)
end

function lead_match(s::CciaSet, c::LeadContrast, measure::AbstractString)::LeadCheck
    r = lead_table(s, c; extra = [measure])
    lead_match(r.table, r.contrast, only(r.extra); name = measure)
end
