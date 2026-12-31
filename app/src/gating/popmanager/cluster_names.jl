# ── The names a cluster column's IDs read, per (image, segmentation), with the run's fallback ─────────
#
# ONE resolver for every surface that shows a cluster ID by the name the user gave it: the plots
# (`_cluster_category_names`, plotting/plot_data.jl) and the viewer colour-by legend / movie title card
# (`_pop_labels_for`, api/src/movie_helpers.jl). Neither surface spells the rule: a copy that reads only
# the image's own maps numbers the tracks the other one calls "Directed".
#
# Cluster populations are run-global, but each image's sidecar holds them only where the user mirrored
# them. So an image's (segmentation's) names are its OWN cluster populations' (`pop_label_overrides`),
# then, PER ID, the names another image of the SAME clustering run gave (the clustfeatures `partOf`
# set, same segmentation; `cluster_run_members`). Two DIFFERENT runs never share: one run's
# "ID 3 = Directed" says nothing about another run's ID 3.
#
# An image's own name never gains IDs it does not hold: a run name for ID `k` is taken only when this
# image does not use that name at all. Its "Directed = 3" against the run's "Directed = 3, 4" may be a
# deliberate narrowing (not mirrored) as easily as a stale copy, and the image's own Directed
# population holds ID 3 only — so ID 4 stays a number there, as does "Directed = 1" against "3, 4".
# A population picked before its run was re-run names nothing (`pop_label_overrides`), here as on a donor.
# Copies of one run that disagree are logged — the user mirrored one image and not another.

"""
    ClusterNames(imgs = CciaImage[])

A per-request cache for `cluster_run_names`: the images already in hand (by uid), the run members
loaded from their project (`_run_image`), and each (image, segmentation, pop type, column)'s own names.
"""
struct ClusterNames
    known::Dict{String,CciaImage}
    loaded::Dict{String,Union{CciaImage,Nothing}}
    own::Dict{NTuple{4,String},Dict{String,String}}
    warned::Set{String}
end
ClusterNames(imgs = CciaImage[]) =
    ClusterNames(Dict{String,CciaImage}(String(i.uid) => i for i in imgs),
                 Dict{String,Union{CciaImage,Nothing}}(), Dict{NTuple{4,String},Dict{String,String}}(),
                 Set{String}())

# a run member by uid: one in hand, else loaded from the anchor's project (the run-sidecar loader)
_cn_image(c::ClusterNames, anchor::CciaImage, uid::AbstractString) =
    get(c.known, String(uid)) do
        _run_image(RunChannelNames(anchor, "", c.loaded), uid)
    end

function _cn_own(c::ClusterNames, img::CciaImage, vn::AbstractString, pt, column::AbstractString)
    get!(c.own, (String(img.uid), String(vn), string(pt), String(column))) do
        # a plot / legend read never writes
        pop_label_overrides(load_pop_tree(img; value_name = vn, pop_type = pt, backfill_save = false), column, img)
    end
end

"""
    cluster_column_pop_type(column, granularity) -> pop type | nothing

The cluster pop type whose obs-column family `column` carries at `granularity` (`clusters.x` at track
grain → trackclust), or `nothing` for a column no cluster pop type filters.
"""
function cluster_column_pop_type(column::AbstractString, granularity::Symbol)
    i = findfirst(t -> startswith(String(column), _cluster_measure_prefix(t)) &&
                       is_track_grained(t) == (granularity === :track), collect(CLUSTER_POP_TYPES))
    i === nothing ? nothing : CLUSTER_POP_TYPES[i]
end

"""
    cluster_run_members(img, value_name, pop_type, column) -> Vector{String}

The sorted uids of the run that wrote `column` on this image's segmentation (its clustfeatures
`partOf`, plus the image itself); just the image when the run recorded none.
"""
function cluster_run_members(img::CciaImage, vn::AbstractString, pt, column::AbstractString)::Vector{String}
    sort!(unique!(vcat(_clustfeatures_part_of(_cn_entry(img, vn, pt, column), img.uid), [String(img.uid)])))
end

# the column's run: its table, family, suffix and clustfeatures entry (`nothing` when unrecorded)
function _cn_run(img::CciaImage, vn::AbstractString, pt, column::AbstractString)
    family = _cluster_measure_family(pt); suffix = String(column)[ncodeunits(family)+2:end]
    props = cluster_props_path(img, vn, pt)
    (props = props, family = family, suffix = suffix)
end
function _cn_entry(img::CciaImage, vn::AbstractString, pt, column::AbstractString)
    r = _cn_run(img, vn, pt, column)
    isfile(r.props) ? _clustfeatures_entry(r.props, r.suffix; family = r.family) : nothing
end

"""
    cluster_recorded_run(img, value_name, pop_type, column) -> Union{String,Nothing}

The run id (`cluster_run_id`) when the column's run RECORDED its members (`partOf`); `nothing` for a
legacy entry with none, or no entry. Only a recorded run scopes a composition: a legacy joint run must
not read as one run per image.
"""
function cluster_recorded_run(img::CciaImage, vn::AbstractString, pt, column::AbstractString)
    part = _clustfeatures_part_of(_cn_entry(img, vn, pt, column))
    isempty(part) ? nothing : cluster_run_id(vn, sort!(unique!(vcat(part, [String(img.uid)]))))
end

# The run's id (segmentation + members): the SEGMENTATION is part of the run — two segmentations
# clustered separately share image uids but not clusters.
cluster_run_id(vn::AbstractString, members::AbstractVector) = String(vn) * "@" * join(members, ",")

_ids_named(names::AbstractDict, nm) = Set(k for (k, v) in names if v == nm)

"""
    cluster_run_names(c, img, value_name, pop_type, column) -> Dict{String,String}

`{ID key → name}` for `column` on this image's segmentation: its own names, then the run's per ID (see
the file header for the rule). Empty when nothing names the column.
"""
function cluster_run_names(c::ClusterNames, img::CciaImage, vn::AbstractString, pt,
                           column::AbstractString)::Dict{String,String}
    mine = _cn_own(c, img, vn, pt, column)
    donors = _cn_donors(c, img, vn, pt, column)
    isempty(donors) && return copy(mine)
    out = copy(mine)
    named = Dict{String,String}[]
    for d in donors
        names = _cn_own(c, d, vn, pt, column)
        isempty(names) || push!(named, names)
    end
    _warn_diverging_copies(c, cluster_run_id(vn, cluster_run_members(img, vn, pt, column)), column,
                           isempty(mine) ? named : vcat([mine], named))
    decided = Set(keys(mine))
    for d in named, (k, nm) in d
        k in decided && continue
        push!(decided, k)                                 # the first member naming an ID speaks for the run
        nm in values(mine) || (out[k] = nm)               # never widen a name this image uses itself
    end
    out
end

# The OTHER images of the column's run on this segmentation, loaded, in uid order — only members of
# the SAME run (a member re-clustered elsewhere has renumbered IDs); empty for a single-image run.
function _cn_donors(c::ClusterNames, img::CciaImage, vn::AbstractString, pt, column::AbstractString)
    part = cluster_run_members(img, vn, pt, column)
    donors = CciaImage[]
    length(part) == 1 && return donors
    for uid in part                                       # sorted: the same answer in any selection order
        uid == String(img.uid) && continue
        d = _cn_image(c, img, uid)
        d === nothing && continue
        a, b = _cn_run(img, vn, pt, column), _cn_run(d, vn, pt, column)
        same_cluster_run(a.props, img.uid, b.props, uid, a.suffix; family = a.family) || continue
        push!(donors, d)
    end
    donors
end

"""
    cluster_run_colours(c, img, value_name, pop_type, column) -> Dict{String,String}

`{ID key → population colour}` for `column` on this image's segmentation: each ID the run's names give
(`cluster_run_names`) takes the colour of the population of that name — the image's own, else the
first run member's that has one. So a run member without its own copy of the populations draws them
in the same colours as the anchor, as it reads the same names. Empty when nothing names the column.

Empty too while an out-of-date population (`cluster_pop_stale`) claims an ID no current one names: a
caller greys the IDs missing here as "in no population", so every ID keeps its own palette colour until
the run's populations are all re-picked.
"""
function cluster_run_colours(c::ClusterNames, img::CciaImage, vn::AbstractString, pt,
                             column::AbstractString)::Dict{String,String}
    names = cluster_run_names(c, img, vn, pt, column)
    isempty(names) && return Dict{String,String}()
    by_name = Dict{String,String}(); stale = Set{String}()
    for im in vcat([img], _cn_donors(c, img, vn, pt, column))
        m = load_pop_tree(im; value_name = vn, pop_type = pt, backfill_save = false)   # a read never writes
        for (nm, hex) in pop_name_colours(m, column, im)
            get!(by_name, nm, hex)
        end
        union!(stale, _stale_claimed_keys(m, column, im))
    end
    issubset(stale, keys(names)) || return Dict{String,String}()
    Dict{String,String}(k => by_name[nm] for (k, nm) in names if haskey(by_name, nm))
end

# Copies of one run's names that disagree — an ID named differently, or a name over different IDs.
function _warn_diverging_copies(c::ClusterNames, rid::AbstractString, column::AbstractString, copies)
    (length(copies) < 2 || rid in c.warned) && return
    by_id = Dict{String,Set{String}}(); by_name = Dict{String,Set{Set{String}}}()
    for names in copies
        for (k, nm) in names; push!(get!(by_id, k, Set{String}()), nm); end
        for nm in unique(values(names)); push!(get!(by_name, nm, Set{Set{String}}()), _ids_named(names, nm)); end
    end
    bad = sort!(unique!(vcat([k for (k, s) in by_id if length(s) > 1], [nm for (nm, s) in by_name if length(s) > 1])))
    isempty(bad) && return
    push!(c.warned, rid)
    @warn "The images of clustering run $rid name $column differently ($(join(bad, ", "))) — mirror the run's populations to every image to make them agree"
end
