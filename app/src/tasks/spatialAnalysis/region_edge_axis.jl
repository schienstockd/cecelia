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
