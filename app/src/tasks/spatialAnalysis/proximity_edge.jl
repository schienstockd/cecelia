# ── Proximity profile — the "Region edge" distance source ──────────────────────────────────────────
#
# Instead of the distance to the nearest structure cell, each counted cell takes its SIGNED distance to a
# `regionEdge` run's boundary (`signed_edge_distance`: negative inside, positive outside), read from that
# run's two columns on the cell's own segmentation. Nothing is recomputed here: regionEdge drew the
# shape per frame, so on a movie every cell-frame (one table row, one label) already carries its own
# distance, and the profile pools cell-frames exactly as the structure source does. The region's own
# cells are counted (the B cells of a follicle belong in its profile). docs/todo/SPATIAL_WAVES_PLAN.md
# → Decisions 1–2.

"""
    proximity_edge_lookup(img, value_name, edge_name) -> Dict{Int,Float64} | nothing

Label → signed edge distance (µm) for every cell of one segmentation, from regionEdge run `edge_name`
(`<pt>.cell.edge_dist#<name>` + `inside#<name>`; a tissue run has no `inside` column, so every cell is
inside). `nothing` when that segmentation carries no such run.
"""
function proximity_edge_lookup(img::CciaImage, value_name::AbstractString, edge_name::AbstractString)
    path = img_label_props_path(img, value_name)
    isfile(path) || return nothing
    obs = col_names(label_props(path); data_type = :obs)
    cols = region_edge_columns(obs, edge_name)
    cols === nothing && return nothing
    dcol, icol = cols
    has_inside = icol !== nothing
    df = label_props(path) |> select_cols(has_inside ? [dcol, icol] : [dcol]) |> as_df
    s = signed_edge_distance(df[!, dcol], has_inside ? df[!, icol] : nothing)
    Dict{Int,Float64}(Int(l) => v for (l, v) in zip(df.label, s))
end

"""
    proximity_edge_placer(img, p) -> pop -> Dict{(value_name, label) => band}

The members function for the edge source: one population's cells, each in its signed band (0 = no
distance: another segmentation, no edge in view that frame, or beyond a side's maximum). Each
segmentation's lookup is read once and shared by every population.
"""
function proximity_edge_placer(img::CciaImage, p)
    cache = Dict{String,Union{Nothing,Dict{Int,Float64}}}()
    function place(pop::AbstractString)
        df = pop_df_multi([img], [img.uid], [String(pop)]; granularity = :cell)
        out = Dict{Tuple{String,Int},Int}()
        nrow(df) == 0 && return out
        for g in groupby(df, :value_name)
            vn = string(first(g.value_name))
            lookup = get!(() -> proximity_edge_lookup(img, vn, p.edgeName), cache, vn)
            for l in Int.(g.label)
                s = lookup === nothing ? NaN : get(lookup, l, NaN)
                out[(vn, l)] = proximity_edge_band_index(s, p.bandWidth, p.nBands;
                                                         max_inside = p.maxInside, max_outside = p.maxOutside)
            end
        end
        out
    end
    place
end

# One segmentation's band areas, from the outline its own distances were measured on → `(; areas, nd, problem)`.
function _edge_band_areas(img::CciaImage, p, bands, value_name::AbstractString)
    none(problem) = (; areas = zeros(length(bands)), nd = 0, problem)
    region = region_edge_shape(img, value_name, p.edgeName)
    region === nothing && return none("noShape")
    tissue = nothing
    if p.densityArea == "tissue"
        tissue, missing_outline = region_edge_outline(img, p.tissueEdge; prefer = [value_name])
        tissue === nothing && return none(missing_outline)
        # an outline around a population would cut the band areas to it while the counts stay whole
        is_tissue_edge(img, p.tissueEdge; prefer = [value_name]) || return none("notTissue")
    elseif region.box === nothing && region.t != [-1]
        return none("oldOutline")          # a movie's: it doesn't say which part of the canvas is padding
    end
    band_of(s) = proximity_edge_band_index(s, p.bandWidth, p.nBands; max_inside = p.maxInside,
                                           max_outside = p.maxOutside)
    areas, problem = proximity_band_areas(region, tissue, length(bands), band_of)
    (; areas, nd = length(region.axes), problem)
end

# The edge run's band areas and every record's density (`proximity_band_areas`) → `(; unit, problem)`:
# the density unit, or `nothing` and why there is none — then the records carry no area and the waves
# stay on share. Each population is divided by the areas around ITS segmentation's outline, the one its
# distances are to; a population with no cell in a band whose segmentation has no outline gets no area.
# Problem `"noShape"` = a run (edge or tissue outline) saved before shapes were.
function _proximity_density!(records, img::CciaImage, p, bands, members)
    nb = length(bands)
    by_vn = Dict{String,Any}()
    per_pop = Vector{Float64}[]
    nds = Set{Int}(); why = "noShape"
    for pop in p.pops
        placed = unique(String[k[1] for (k, b) in members[pop] if b > 0])
        length(placed) > 1 && return (; unit = nothing, problem = "severalOutlines")
        vns = isempty(placed) ? String[last(s) for s in pop_segments([img], [pop])] : placed
        a = isempty(vns) ? (; areas = zeros(nb), nd = 0, problem = why) :
            get!(() -> _edge_band_areas(img, p, bands, first(vns)), by_vn, first(vns))
        if a.problem === nothing
            push!(nds, a.nd)
        else
            isempty(placed) || return (; unit = nothing, a.problem)
            why = a.problem
        end
        push!(per_pop, a.areas)
    end
    isempty(nds) && return (; unit = nothing, problem = why)
    length(nds) == 1 || return (; unit = nothing, problem = "axes")     # a 2D and a 3D outline: no one unit
    nd = only(nds)
    for (i, areas) in enumerate(per_pop)
        proximity_add_density!(view(records, ((i - 1) * nb + 1):(i * nb)), areas, nd)
    end
    (; unit = nd == 3 ? "cells/mm³" : "cells/mm²", problem = nothing)
end
