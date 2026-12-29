# ── Region composition per area: cells per mm² of each region ──────────────────────────────────────
#
# A region (`regions.<suffix>`, clustRegions) is a label on cells, not a shape, so its AREA is drawn from
# the tissue: every grid cell of a tissue outline's saved shape (`region_edge_shape` of a regionEdge run
# on the all-cells root) that is inside the tissue goes to the region of the NEAREST cell — the cells'
# Voronoi tiling, cut to the tissue (and clipped to the image, `region_edge_cell_fractions`). The cells
# are those of the plotted run's segmentations. A cell with no region label still claims its space, for
# no region. On a movie the area is summed over frames, as the
# composition pools cell-frames. Density = the population's cells in the region over that area, pooled
# over images like the counts. The heatmap's *Show* = "cells per mm² of region" (`matrixNormalize`
# `density`).

using NearestNeighbors: KDTree, knn

"""
    region_areas(tissue, coords, regions, frames) -> (areas, problem)

Area per region (µm², µm³ on a stack) from `tissue` (a `region_edge_shape`): `coords` is n × ndim µm in
`tissue.axes` order, `regions[i]` the level of cell `i` (`nothing` = unlabelled), `frames[i]` its frame
(-1 on a still). `problem` is `nothing`, or why there is no area: the outline's extent was not read from
the image (`"extent"`), the cells have other axes (`"axes"`), or the outline misses a frame the cells have
(`"frames"`; a still outline stands for every frame).
"""
function region_areas(tissue, coords::AbstractMatrix, regions::AbstractVector, frames::AbstractVector)
    areas = Dict{String,Float64}()
    tissue.extent_from_image || return areas, "extent"
    nd = length(tissue.axes)
    size(coords, 2) == nd || return areas, "axes"
    s = tissue.step
    grid = size(tissue.inside)[2:end]
    still = tissue.t == [-1]
    tframe = Dict(t => k for (k, t) in enumerate(tissue.t))
    for t in unique(frames)
        k = still ? 1 : get(tframe, t, 0)
        k == 0 && return Dict{String,Float64}(), "frames"
        rows = findall(==(t), frames)
        isempty(rows) && continue
        tree = KDTree(permutedims(Float64.(coords[rows, :])))
        cells = CartesianIndex{nd}[]; w = Float64[]
        frac = region_edge_cell_fractions(tissue, k)
        for I in CartesianIndices(grid)
            tissue.inside[k, I] || continue
            f = prod(frac[a][I[a]] for a in 1:nd)
            f > 0 || continue
            push!(cells, I); push!(w, f * s^nd)
        end
        isempty(cells) && continue
        centres = Float64[(cells[j][a] - 0.5) * s for a in 1:nd, j in eachindex(cells)]
        idxs, _ = knn(tree, centres, 1)
        for (j, ix) in enumerate(idxs)
            r = regions[rows[only(ix)]]
            r === nothing && continue
            areas[r] = get(areas, r, 0.0) + w[j]
        end
    end
    areas, nothing
end

# The segmentations whose `cat` column is the plotted run's: a `regions.<suffix>` of one name on another
# segmentation can be a different run (a re-run on fewer segmentations leaves the others' column), and its
# IDs are not this run's. Same run = the same clustfeatures entry (features + images clustered together)
# as a plotted segmentation's; with no entry to compare, only the plotted segmentations.
function _region_run_segmentations(img::CciaImage, cat::AbstractString, plotted::AbstractVector)
    family, suffix = split(cat, "."; limit = 2)
    has(vn) = (p = img_label_props_path(img, vn); isfile(p) && cat in col_names(label_props(p); data_type = :obs))
    sig(vn) = (e = _clustfeatures_entry(img_label_props_path(img, vn), suffix; family = family);
               e === nothing ? nothing : (sort(String[string(x) for x in get(e, "features", [])]),
                                          sort(_clustfeatures_part_of(e, img.uid))))
    mine = filter(has, _plotted_segmentations(img, plotted))
    refs = Set(s for s in (sig(v) for v in mine) if s !== nothing)
    String[vn for vn in img_value_names(img) if has(vn) && (vn in mine || (!isempty(refs) && sig(vn) in refs))]
end

# A plotted name may be `nothing` (the active segmentation).
_plotted_segmentations(img::CciaImage, plotted::AbstractVector) =
    unique(String[String(resolve_value_name(img, v === nothing ? nothing : String(v))) for v in plotted])

# One image's cells of the run's segmentations: µm centroids (`scale_centroids!`) in the outline's axis
# order, the level each reads as on the plot (`name_of(vn, raw)`), and the frame.
function _region_area_cells(img::CciaImage, cat::AbstractString, vns, axes::AbstractVector{<:AbstractString}, name_of)
    coords = Matrix{Float64}(undef, 0, length(axes)); regions = Union{Nothing,String}[]; frames = Int[]
    for vn in vns
        path = img_label_props_path(img, vn)
        lp = label_props(path); view_centroid_cols(lp); select_cols(lp, [cat])
        df = scale_centroids!(as_df(lp), img)
        all(a -> "centroid_$a" in names(df), axes) || continue
        tcol = first(vcat(temporal_columns(label_props(path)), [""]))
        c = hcat((Float64.(df[!, "centroid_$a"]) for a in axes)...)
        keep = vec(all(isfinite, c; dims = 2))
        coords = vcat(coords, c[keep, :])
        append!(regions, [(ismissing(v) || (v isa Real && !isfinite(v))) ? nothing : name_of(vn, v)
                          for v in df[keep, cat]])
        append!(frames, (isempty(tcol) || !(tcol in names(df))) ? fill(-1, count(keep)) :
                        [isfinite(x) ? round(Int, x) : -1 for x in Float64.(df[keep, tcol])])
    end
    coords, regions, frames
end

"""
    _attach_region_density!(result, imgs, keys, cat, tissue_edge, granularity) -> result

Turns a composition heatmap's counts into cells per mm² (mm³) of each region (`region_areas`), pooled
over images: the summed count over the summed area. The levels are named as on the plot (named regions
pool their IDs, `_row_cluster_name`). Adds `tissueEdge`, `densityUnit` and, per column, `xAreas` (mm² /
mm³). `plotted` = the plot's segmentations (`_region_run_segmentations`). Every image needs a usable tissue
outline (`region_edge_outline`, the plotted segmentations' own) — the counts cover every image — so one without (`noShape`, `severalOutlines`,
or a `region_areas` problem) leaves every value `nothing`, and `densityProblems` (problem → images)
says which and why.
"""
function _attach_region_density!(result::Dict{String,Any}, imgs, keys, cat::AbstractString,
                                 tissue_edge::AbstractString, granularity::Symbol, plotted)
    levels = String[string(x) for x in result["xLabels"]]
    # every segmentation of the run claims space, so every one names its levels
    run_vns = [_region_run_segmentations(img, cat, plotted) for img in imgs]
    named = _cluster_category_names(imgs, keys, unique(reduce(vcat, run_vns; init = String[])), cat, granularity)
    area = Dict{String,Float64}()
    problems = Dict{String,Vector{String}}(); nd = 0
    for (img, key, vns) in zip(imgs, keys, run_vns)
        # the plotted segmentations' own outline: another's covers other cells
        prefer = _plotted_segmentations(img, plotted)
        tissue, none = region_edge_outline(img, tissue_edge; prefer)
        tissue === nothing && (push!(get!(problems, none, String[]), img.uid); continue)
        # an outline around a population would cut every region to it while the counts stay whole
        is_tissue_edge(img, tissue_edge; prefer) || (push!(get!(problems, "notTissue", String[]), img.uid); continue)
        name_of(vn, v) = (k = _val_key(v);
                          nm = named === nothing ? nothing : _row_cluster_name(named, String(key), vn, k);
                          nm === nothing ? (v isa AbstractString ? String(v) : _catkey(v)) : nm)
        coords, regions, frames = _region_area_cells(img, cat, vns, tissue.axes, name_of)
        a, problem = region_areas(tissue, coords, regions, frames)
        problem === nothing || (push!(get!(problems, problem, String[]), img.uid); continue)
        nd == 0 || nd == length(tissue.axes) || (push!(get!(problems, "axes", String[]), img.uid); continue)
        nd = length(tissue.axes)
        for (r, v) in a; area[r] = get(area, r, 0.0) + v; end
    end
    # the counts are over every image: an image with no area would bias every density, so then none
    ok = nd > 0 && isempty(problems)
    per = _per_mm(max(nd, 2))
    for c in result["cells"]
        a = get(area, string(c["x"]), 0.0)
        c["value"] = (ok && a > 0) ? Int(c["count"]) / a * per : nothing
    end
    result["tissueEdge"] = String(tissue_edge)
    # the outlines every image has — what the panel's Tissue picker offers
    result["tissueEdges"] = isempty(imgs) ? String[] :
        sort!(filter(e -> all(img -> is_tissue_edge(img, e; prefer = _plotted_segmentations(img, plotted)), imgs),
                     collect(reduce(intersect, (Set(img_region_edge_suffixes(img)) for img in imgs)))))
    result["densityUnit"] = !ok ? nothing : nd == 3 ? "cells/mm³" : "cells/mm²"
    result["xAreas"] = Any[(ok && get(area, l, 0.0) > 0) ? area[l] / per : nothing for l in levels]
    result["densityProblems"] = problems
    result["valueLabel"] = nd == 3 ? "cells per mm³ of region" : "cells per mm² of region"
    result
end

# The hook every composition entry point calls: only a composition heatmap asked for per-area values
_maybe_region_density!(result, imgs, keys, matrix_mode, category, matrix_normalize::Symbol,
                       tissue_edge::AbstractString, granularity::Symbol, plotted) =
    (matrix_normalize === :density && matrix_mode !== nothing && String(matrix_mode) == "composition" &&
     category !== nothing && get(result, "matrixMode", "") == "composition") ?
        _attach_region_density!(result, imgs, keys, String(category), tissue_edge, granularity, plotted) : result
