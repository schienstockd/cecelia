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
    region_edge_columns(obs, edge; prefer_ns = nothing) -> (dist_col, inside_col | nothing) | nothing

A segmentation's columns for `regionEdge` run `edge`, from its obs column names. The run lives under one
namespace (`live.` / `flow.`); when both exist (a run under the other one can linger from an earlier pick)
`prefer_ns` picks, else the first by name. `inside_col` is `nothing` for a tissue run. `nothing` = no run.
The one lookup for every reader of the waves axis.
"""
function region_edge_columns(obs::AbstractVector{<:AbstractString}, edge::AbstractString;
                             prefer_ns::Union{Nothing,AbstractString} = nothing)
    dists = sort!([String(c) for c in obs if (m = match(REGION_EDGE_COL_RE, c)) !== nothing &&
                                             m.captures[2] == "edge_dist" && m.captures[3] == edge])
    isempty(dists) && return nothing
    pick = prefer_ns === nothing ? 1 :
           something(findfirst(c -> match(REGION_EDGE_COL_RE, c).captures[1] == prefer_ns, dists), 1)
    ns = match(REGION_EDGE_COL_RE, dists[pick]).captures[1]
    ins = region_edge_col(ns, "inside", edge)
    (dists[pick], ins in obs ? ins : nothing)
end

"""
    region_edge_shape(img, edge) -> NamedTuple | nothing

A `regionEdge` run's shape on the grid its distances were measured on (`regionEdges/<edge>.h5`,
written by `region_edge_run.py`): `(; t, step, axes, extent, extent_from_image, whole, inside, signed, piece)`. `t` is the frame of each
entry (-1 on a still image); `inside` (Bool), `signed` (µm, negative inside, NaN with no boundary in
view — the waves axis, as `signed_edge_distance`) and `piece` (the piece that boundary belongs to,
`edge_piece#`; 0 = no shape) are indexed `[frame, axes...]`, `axes` as stored (`["y","x"]` or
`["z","y","x"]`). Grid cell `i` (1-based) covers `[(i-1)·step, i·step)` µm from the image origin;
`extent` is the image's µm per axis — the cells nearest the far side reach past it (the last starts at or
beyond it), so an area clips every cell to it; `extent_from_image` is false when the run could not read
the image store, and `extent` is then the cells' own extent plus twice the radius, not the frame;
`whole` is whether the region was every cell (a tissue outline), `nothing` on a file that predates it.
`nothing` when the run has no shape file (one made before it was written: re-run it).
"""
function region_edge_shape(img::CciaImage, edge::AbstractString)
    path = img_region_edge_mask_path(img, edge)
    isfile(path) || return nothing
    # HDF5.jl reads row-major arrays with their axes reversed: put the frame back first, as stored
    file_order(a) = permutedims(a, ndims(a):-1:1)
    _with_h5(path) do f
        (; t = Vector{Int}(read(f["t"])), step = Float64(read_attribute(f, "step")),
           axes = String.(read_attribute(f, "axes")), extent = Float64.(read_attribute(f, "extent")),
           extent_from_image = Bool(read_attribute(f, "extentFromImage")),
           # a file written before this was stored says nothing (`is_tissue_edge` then reads the columns)
           whole = haskey(attributes(f), "wholeTissue") ? Bool(read_attribute(f, "wholeTissue")) : nothing,
           inside = file_order(read(f["inside"])) .!= 0, signed = file_order(read(f["signed"])),
           piece = file_order(read(f["piece"])))
    end
end

"""
    region_edge_cell_fractions(shape) -> Vector{Vector{Float64}}

Per axis of a `region_edge_shape`, the share of each grid cell that lies inside the image (`extent`): 1,
except for the cells nearest the far side, which reach past the frame (the last starts at or beyond it).
An area over the grid weights each cell by the product over its axes.
"""
region_edge_cell_fractions(shape) =
    [Float64[clamp((shape.extent[a] - (i - 1) * shape.step) / shape.step, 0.0, 1.0)
             for i in 1:size(shape.inside, a + 1)] for a in eachindex(shape.axes)]

"""
    is_tissue_edge(img, edge) -> Bool

Whether regionEdge run `edge` outlines the TISSUE — drawn from every cell, not a population — so an area
inside it leaves out only empty slide. Read off the saved shape (`whole`); a shape that predates that
says it through the cell tables, as a run on every cell writes no `inside#` column. Anything unproven —
no shape, a population run, a run whose columns are gone — is not a tissue outline.
"""
function is_tissue_edge(img::CciaImage, edge::AbstractString)::Bool
    sh = region_edge_shape(img, edge)
    sh === nothing && return false
    sh.whole === nothing || return sh.whole
    seen = false
    for vn in img_value_names(img)
        p = img_label_props_path(img, vn)
        isfile(p) || continue
        cols = region_edge_columns(col_names(label_props(p); data_type = :obs), edge)
        cols === nothing && continue
        cols[2] === nothing || return false
        seen = true
    end
    seen
end
