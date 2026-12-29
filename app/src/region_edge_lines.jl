# A region's boundary (`spatialAnalysis.regionEdge`) as line segments — for the viewer route
# (`/api/viewer/region-edges`) and the movie overlay closure, so the two cannot draw different lines
# (docs/ARCHITECTURE.md → *Recording parity*). The lines ride the skeleton path (`SkeletonSegments`):
# static, each on its frame and plane.

const REGION_EDGE_COL_RE = r"^(.+)\.cell\.(edge_dist|inside|edge_piece)#(.+)$"

"""
    region_edge_col(pop_type, kind, name) -> String

A region-edge run's obs column: `kind` `"edge_dist"` (µm), `"inside"` (0/1) or `"edge_piece"` (the piece's
number) — `<pt>.cell.<kind>#<name>`.
The one naming rule, used by the task, the run listing and the run deletion.
"""
region_edge_col(pop_type::AbstractString, kind::AbstractString, name::AbstractString) =
    "$(pop_type).cell.$(kind)#$(name)"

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
    region_edge_segmentations(img, edge) -> Vector{String}

The segmentations whose cell table holds distances of regionEdge run `edge` (`region_edge_columns`). One
name can be run on several, each with its own outline.
"""
function region_edge_segmentations(img::CciaImage, edge::AbstractString)::Vector{String}
    holds(vn) = (p = img_label_props_path(img, vn);
                 isfile(p) && region_edge_columns(col_names(label_props(p); data_type = :obs), edge) !== nothing)
    String[vn for vn in img_value_names(img) if holds(vn)]
end

function _read_edge_shape(path::AbstractString)
    # HDF5.jl reads row-major arrays with their axes reversed: put the frame back first, as stored
    file_order(a) = permutedims(a, ndims(a):-1:1)
    _with_h5(path) do f
        (; t = Vector{Int}(read(f["t"])), step = Float64(read_attribute(f, "step")),
           axes = String.(read_attribute(f, "axes")), extent = Float64.(read_attribute(f, "extent")),
           extent_from_image = Bool(read_attribute(f, "extentFromImage")),
           # a file written before this was stored says nothing (`is_tissue_edge` then reads the columns)
           whole = haskey(attributes(f), "wholeTissue") ? Bool(read_attribute(f, "wholeTissue")) : nothing,
           inside = file_order(read(f["inside"])) .!= 0, signed = file_order(read(f["signed"])),
           piece = file_order(read(f["piece"])),
           box = haskey(f, "box") ? file_order(read(f["box"])) : nothing)
    end
end

# Whether a segmentation's distances for run `edge` were measured on `shape`: read off the shape at its
# cells, they are the same µm (a few may fall in the next grid cell by rounding). With no distance on any cell
# (the region fills every frame) the shape must have none there either.
function _edge_shape_fits(img::CciaImage, value_name::AbstractString, edge::AbstractString, shape)::Bool
    path = img_label_props_path(img, value_name)
    isfile(path) || return false
    cols = region_edge_columns(col_names(label_props(path); data_type = :obs), edge)
    cols === nothing && return false
    lp = label_props(path); view_centroid_cols(lp); select_cols(lp, [cols[1]])
    df = scale_centroids!(as_df(lp), img)
    all(a -> "centroid_$a" in names(df), shape.axes) || return false
    tcol = first(vcat(temporal_columns(label_props(path)), [""]))
    frame_of = Dict(t => k for (k, t) in enumerate(shape.t))
    grid = size(shape.signed)[2:end]
    xyz = hcat((Float64.(df[!, "centroid_$a"]) for a in shape.axes)...)
    t = shape.t == [-1] || !(tcol in names(df)) ? fill(first(shape.t), nrow(df)) : round.(Int, df[!, tcol])
    all(x -> haskey(frame_of, x), t) || return false
    compared = [0, 0]; same = [0, 0]                    # cells without and with a distance
    for (i, d) in enumerate(Float64.(coalesce.(df[!, cols[1]], NaN)))
        all(isfinite, view(xyz, i, :)) || continue
        at = (clamp(floor(Int, x / shape.step) + 1, 1, n) for (x, n) in zip(view(xyz, i, :), grid))
        here = abs(Float64(shape.signed[frame_of[t[i]], at...]))
        k = isnan(d) ? 1 : 2
        compared[k] += 1
        same[k] += isnan(d) ? isnan(here) : isapprox(here, d; atol = 0.01)
    end
    k = compared[2] > 0 ? 2 : 1
    compared[k] > 0 && same[k] >= 0.99 * compared[k]
end

# The boundary files run `name` is drawn from: one per segmentation holding its distances. While one holds them, a
# file of a segmentation without any (re-segmented since) is not drawn, nor an old file, saved under the name alone,
# whose shape gives none of theirs (without a shape file nothing says so, and it is). With none left, all are.
function _region_edge_line_files(img::CciaImage, name::AbstractString)::Vector{String}
    saved = [vn for vn in img_region_edge_folders(img) if isfile(img_region_edge_path(img, vn, name))]
    isempty(saved) && return String[]
    live = region_edge_segmentations(img, name)
    if !isempty(live)
        unowned = setdiff(live, saved)
        shape_path = img_region_edge_mask_path(img, "", name)
        old_is_theirs() = !isempty(unowned) && (!isfile(shape_path) ||
            (sh = _read_edge_shape(shape_path); any(vn -> _edge_shape_fits(img, vn, name, sh), unowned)))
        saved = [vn for vn in saved if vn in live || (isempty(vn) && old_is_theirs())]
    end
    String[img_region_edge_path(img, vn, name) for vn in saved]
end

"""
    region_edge_segments(img, name) -> SkeletonSegments | nothing

`name`'s boundary lines (`regionEdges/<segmentation>/<name>.json`, written by `region_edge_run.py`) as
segments, the outlines of every segmentation it was run on together, one
per consecutive pair of each polyline's points, in native voxel coordinates. Each line carries its frame
(`t`, -1 on a still image) and plane: a 3D run's lines are cut per image plane already, so each segment
lies on its own plane; a 2D run drawn on a stack is `flat` (plane -1, every plane). The image frame was
never part of the boundary, so there is nothing to drop here. `nothing` when no file is saved, or none
of a segmentation that holds the run's distances.
"""
function region_edge_segments(img::CciaImage, name::AbstractString)
    paths = _region_edge_line_files(img, name)
    isempty(paths) && return nothing
    parts = [region_edge_segments(p; is_stack = :Z in img_axes(img)) for p in paths]
    length(parts) == 1 && return only(parts)
    joined(f) = reduce(vcat, getfield.(parts, f))
    # one 2D outline beside a 3D one keeps its plane -1 (every plane)
    SkeletonSegments((joined(f) for f in fieldnames(SkeletonSegments) if f !== :flat)..., all(p -> p.flat, parts))
end

function region_edge_segments(path::AbstractString; is_stack::Bool = false)
    doc = JSON3.read(read(path, String))
    has_z = "z" in String.(get(doc, :axes, String[]))
    flat = is_stack && !has_z
    out = SkeletonSegments((Float32[] for _ in 1:6)..., Int[], Int[], Int[], flat)
    for line in get(doc, :lines, [])
        x = Float32.(line.x); y = Float32.(line.y)
        t = Int(get(line, :t, -1)); pl = Int(get(line, :plane, 0))
        z = has_z ? Float32(pl) : 0f0
        plane = flat ? -1 : has_z ? pl : 0
        for j in 1:(length(x) - 1)
            push!(out.x0, x[j]); push!(out.y0, y[j]); push!(out.z0, z)
            push!(out.x1, x[j + 1]); push!(out.y1, y[j + 1]); push!(out.z1, z)
            push!(out.t, t); push!(out.plane, plane); push!(out.type, -1)
        end
    end
    out
end
