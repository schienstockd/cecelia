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
