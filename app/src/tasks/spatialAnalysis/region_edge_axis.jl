# The signed distance to a region edge — the axis that spatial waves (Proximity profile from an edge, a
# measure along the edge) are read along. Derived on read from a `regionEdge` run's two columns, never
# stored: negative inside, positive outside (the QuPath / Enable convention), docs/todo/SPATIAL_WAVES_PLAN.md
# Decision 1.

"""
    signed_edge_distance(edge_dist, inside) -> Vector{Float64}

Per cell: `-edge_dist` inside the region, `+edge_dist` outside. `inside === nothing` is a TISSUE run (the
all-cells root writes no `inside` column): every cell is inside, so the result is `-edge_dist`. A missing or
NaN distance (no boundary in view) stays `NaN`.
"""
function signed_edge_distance(edge_dist::AbstractVector, inside::Union{Nothing,AbstractVector})
    inside === nothing || length(inside) == length(edge_dist) ||
        throw(ArgumentError("edge_dist and inside differ in length"))
    out = Vector{Float64}(undef, length(edge_dist))
    for i in eachindex(edge_dist)
        d = edge_dist[i]
        out[i] = (d === missing || isnan(Float64(d))) ? NaN :
                 (inside === nothing || _edge_is_inside(inside[i])) ? -Float64(d) : Float64(d)
    end
    out
end

_edge_is_inside(v) = v !== missing && !(v isa AbstractFloat && isnan(v)) && v != 0

"""
    region_edge_shape(img, value_name, edge) -> NamedTuple | nothing

A `regionEdge` run's shape on the grid its distances were measured on (`regionEdges/<value_name>/<edge>.h5`,
written by `region_edge_run.py`): `(; t, step, axes, extent, extent_from_image, whole, inside, signed, piece, box)`. `t` is the frame of each
entry (-1 on a still image); `inside` (Bool), `signed` (µm, negative inside, NaN with no boundary in
view — the waves axis, as `signed_edge_distance`) and `piece` (the piece that boundary belongs to,
`edge_piece#`; 0 = no shape) are indexed `[frame, axes...]`, `axes` as stored (`["y","x"]` or
`["z","y","x"]`). Grid cell `i` (1-based) covers `[(i-1)·step, i·step)` µm from the image origin;
`extent` is the image's µm per axis — the cells nearest the far side reach past it (the last starts at or
beyond it), so an area clips every cell to it; `extent_from_image` is false when the run could not read
the image store, and `extent` is then the cells' own extent plus twice the radius, not the frame;
`whole` is whether the region was every cell (a tissue outline), `nothing` on a file that predates it;
`box`, indexed `[frame, axis, 1:2]`, is the µm from–to of each frame's image on the canvas (padding from
drift correction lies outside it), `nothing` on a file that predates it.
`nothing` when the run has no shape file (one made before it was written: re-run it). A file from before
shapes were saved per segmentation doesn't say whose it is: it counts only when this segmentation's
distances are the ones it gives (`_edge_shape_fits`).
"""
function region_edge_shape(img::CciaImage, value_name::AbstractString, edge::AbstractString)
    path = img_region_edge_mask_path(img, value_name, edge)
    isfile(path) && return _read_edge_shape(path)
    path = img_region_edge_mask_path(img, "", edge)
    isfile(path) || return nothing
    sh = _read_edge_shape(path)
    _edge_shape_fits(img, value_name, edge, sh) ? sh : nothing
end

# The segmentation whose outline of run `edge` a reader without one of its own takes → `(vn | nothing, problem)`.
function _outline_segmentation(img::CciaImage, edge::AbstractString, prefer::AbstractVector)
    vns = region_edge_segmentations(img, edge)
    # none left with the distances (re-segmented since): the outlines themselves
    isempty(vns) && (vns = [vn for vn in img_region_edge_folders(img) if isfile(img_region_edge_mask_path(img, vn, edge))])
    near = intersect(vns, String.(prefer))
    isempty(near) || (vns = near)
    isempty(vns) ? (nothing, "noShape") : length(vns) > 1 ? (nothing, "severalOutlines") : (only(vns), nothing)
end

"""
    region_edge_outline(img, edge; prefer = String[]) -> (shape | nothing, problem | nothing)

The shape of run `edge` when the reader has no segmentation of its own to ask for, as a tissue outline:
that of a segmentation in `prefer` which has the run, else of the one that has it. Problem `"noShape"`, or
`"severalOutlines"` when more than one fits and nothing says which.
"""
function region_edge_outline(img::CciaImage, edge::AbstractString; prefer::AbstractVector = String[])
    vn, problem = _outline_segmentation(img, edge, prefer)
    vn === nothing && return nothing, problem
    sh = region_edge_shape(img, vn, edge)
    sh, sh === nothing ? "noShape" : nothing
end

"""
    region_edge_settle_unowned!(img, value_name, edge) -> nothing

Before run `edge` is redone on `value_name`: files saved before runs were kept per segmentation go to the
other segmentation whose distances they gave (`_edge_shape_fits`). With no such one they are this run's own
old ones, or nothing says whose they are, and they are removed.
"""
function region_edge_settle_unowned!(img::CciaImage, value_name::AbstractString, edge::AbstractString)
    shape_path = img_region_edge_mask_path(img, "", edge)
    owner = nothing
    if isfile(shape_path)
        sh = _read_edge_shape(shape_path)
        others = filter(!=(value_name), region_edge_segmentations(img, edge))
        k = findfirst(vn -> _edge_shape_fits(img, vn, edge, sh), others)
        k === nothing || (owner = others[k])
    end
    for path_of in (img_region_edge_path, img_region_edge_mask_path)
        old = path_of(img, "", edge)
        isfile(old) || continue
        new = owner === nothing ? "" : path_of(img, owner, edge)
        (isempty(new) || isfile(new)) ? rm(old) : (mkpath(dirname(new)); mv(old, new))
    end
end

"""
    region_edge_cell_fractions(shape, frame) -> Vector{Vector{Float64}}

Per axis of a `region_edge_shape`, the share of each grid cell that lies on the image of entry `frame`
(1-based): 0 in the padding of a drift-corrected movie (`box`), and less than 1 for the cells its sides cut
(the last cell starts at or beyond the canvas). An area over the grid weights each cell by the product over
its axes. Without a `box` the whole canvas (`extent`) counts as image.
"""
function region_edge_cell_fractions(shape, frame::Integer)
    s = shape.step; box = get(shape, :box, nothing)
    map(eachindex(shape.axes)) do a
        lo, hi = box === nothing ? (0.0, shape.extent[a]) : (box[frame, a, 1], box[frame, a, 2])
        Float64[clamp((min(hi, i * s) - max(lo, (i - 1) * s)) / s, 0.0, 1.0) for i in 1:size(shape.inside, a + 1)]
    end
end

"""
    is_tissue_edge(img, edge; prefer = String[]) -> Bool

Whether regionEdge run `edge` (`region_edge_outline`, same `prefer`) outlines the TISSUE — drawn from every cell, not a population — so an area
inside it leaves out only empty slide. Read off the saved shape (`whole`); a shape that predates that
says it through its cell table, as a run on every cell writes no `inside#` column. Anything unproven —
no shape, a population run, a run whose columns are gone — is not a tissue outline.
"""
function is_tissue_edge(img::CciaImage, edge::AbstractString; prefer::AbstractVector = String[])::Bool
    vn, _ = _outline_segmentation(img, edge, prefer)
    sh = vn === nothing ? nothing : region_edge_shape(img, vn, edge)
    sh === nothing && return false
    sh.whole === nothing || return sh.whole
    # the outline's own segmentation: another's run of that name says nothing about this one
    p = img_label_props_path(img, vn)
    cols = isfile(p) ? region_edge_columns(col_names(label_props(p); data_type = :obs), edge) : nothing
    cols !== nothing && cols[2] === nothing
end
