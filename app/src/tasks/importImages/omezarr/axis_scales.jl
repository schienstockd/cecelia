# ── NGFF per-axis scale + unit ────────────────────────────────────────────────────────────────────
# The level-0 scale and units straight off a multiscales entry: `read_ome_metadata` (reader.jl) states
# them in the shared unit; `ngff_spatial_scales` keeps them as the store has them, for resync's repair
# of a value an older reader stored unconverted (`_repair_unconverted_axes!`).

# A multiscales entry's axes (lowercased names), their NGFF units (`nothing` = none) and the level-0
# `scale` aligned with them (`nothing` when absent or not one value per axis).
function _ngff_axes_scale(ms)
    ax_list  = get(ms, :axes, [])
    axes     = [lowercase(string(get(ax, :name, ""))) for ax in ax_list]
    ax_units = [haskey(ax, :unit) ? string(ax[:unit]) : nothing for ax in ax_list]
    datasets = get(ms, :datasets, [])
    scale = nothing
    if !isempty(datasets)
        for ct in get(first(datasets), :coordinateTransformations, [])
            string(get(ct, :type, "")) == "scale" && (scale = collect(Float64, get(ct, :scale, [])))
        end
    end
    (!isnothing(scale) && length(scale) != length(axes)) && (scale = nothing)
    (axes, ax_units, scale)
end

"""
    ngff_spatial_scales(zarr_path) -> Dict{String,Tuple{Float64,Union{String,Nothing}}}

The store's own level-0 scale and NGFF unit per spatial axis (`"X"`/`"Y"`/`"Z"`), unconverted — what
`read_ome_metadata` reads before stating every axis in the shared unit. Empty when unreadable.
"""
function ngff_spatial_scales(zarr_path::AbstractString)
    out = Dict{String,Tuple{Float64,Union{String,Nothing}}}()
    ms = ngff_multiscales(series_base(String(zarr_path)))
    isnothing(ms) && return out
    try
        axes, ax_units, scale = _ngff_axes_scale(first(ms))
        isnothing(scale) && return out
        for (name, A) in (("x", "X"), ("y", "Y"), ("z", "Z"))
            i = findfirst(==(name), axes)
            isnothing(i) || (out[A] = (scale[i], ax_units[i]))
        end
    catch e
        @warn "Could not read zarr axis scales" zarr_path exception = e
    end
    out
end
