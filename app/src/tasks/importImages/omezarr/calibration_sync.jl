# The ccid.json-meta side of calibration: the import's Z fix (`_set_corrected_z_um!`), a metadata
# edit's merge (`apply_calibration_edit!`), and `sync_zarr_calibration!`, which translates that meta
# shape into the two zarr writers in `calibration.jl`.

# Meta keys that carry calibration (the ccid.json / import / editor shape). `sync_zarr_calibration!`
# is the single translator from these to the zarr's own copies — used by BOTH the importer and the
# metadata editor so the field→axis/XML mapping never lives in two places.
const _CALIBRATION_META_KEYS = (
    "PhysicalSizeX", "PhysicalSizeY", "PhysicalSizeZ", "PhysicalSizeUnit",
    AXIS_UNIT_META_KEYS...,
    "TimeIncrement", "TimeIncrementUnit",
)

"""
    _set_corrected_z_um!(meta, z_um) -> meta

Store a Z spacing measured in µm (the import's ImageJ Z fix) in `meta`'s shared `PhysicalSizeUnit`,
and drop a per-axis `PhysicalSizeZUnit` the reader left for the raw value — else the µm number is
relabelled with Z's old unit. A shared unit with no known factor gets Z labelled µm explicitly.
"""
function _set_corrected_z_um!(meta::AbstractDict, z_um::Real)
    delete!(meta, "PhysicalSizeZUnit")
    f = length_unit_um(get(meta, "PhysicalSizeUnit", nothing))
    if isnothing(f)
        meta["PhysicalSizeZ"] = Float64(z_um)
        meta["PhysicalSizeZUnit"] = "micrometer"
    else
        meta["PhysicalSizeZ"] = z_um / f
    end
    meta
end

"""
    apply_calibration_edit!(meta, fields) -> sync_fields

Merge a metadata edit (`fields`, a JSON `null` deletes) into `meta`, and return what to hand
`sync_zarr_calibration!`. An edited `PhysicalSize{X,Y,Z}` with no unit of its own is in the shared
`PhysicalSizeUnit`, so that axis's per-axis unit is dropped — left in place it would relabel the new
value. An edit that changes the shared unit pins each axis it doesn't send to its old unit
(`_pin_untouched_axis_units!`), so that axis's number isn't relabelled.

The sync input is built from the MERGED `meta`, never the partial edit: `sync_zarr_calibration!` labels
every axis it gets a unit for, and an axis missing from the edit would fall back to the edit's shared
unit (a store z of 2000 nm relabelled 2000 µm by an X-only edit). An axis is synced when the edit
touches it — its number, its own unit, or the shared unit it inherits — and then always as its merged
number AND its resolved unit, so the store reads it as ccid does. An axis with no unit anywhere is µm to
ccid (`length_unit_um(nothing)`), so the store is told µm. An untouched axis is left out, so the store
keeps what it holds (a Δt edit writes no spatial axis).
"""
function apply_calibration_edit!(meta::AbstractDict, fields::AbstractDict)::Dict{String,Any}
    # a person entered the XY scale: it is no longer the unit-less one the import marked. The unit
    # alone does not count — the dialog sends it with a Z-only edit, which leaves XY as assumed.
    any(k -> haskey(fields, k), ("PhysicalSizeX", "PhysicalSizeY")) &&
        delete!(meta, PIXEL_UNIT_ASSUMED_KEY)
    # a person entered the frame interval: it is no longer declared, nominal or read off an irregular
    # series, so those markers go (unless the edit sets them itself)
    haskey(fields, "TimeIncrement") &&
        foreach(k -> haskey(fields, k) || delete!(meta, k),
                filter(∉(("TimeIncrement", "TimeIncrementUnit")), TIME_META_KEYS))
    for A in ("X", "Y", "Z")
        haskey(fields, "PhysicalSize$A") && !haskey(fields, "PhysicalSize$(A)Unit") &&
            delete!(meta, "PhysicalSize$(A)Unit")
    end
    _pin_untouched_axis_units!(meta, fields)
    for (k, v) in fields
        isnothing(v) ? delete!(meta, k) : (meta[k] = v)
    end
    sync_fields = Dict{String,Any}()
    shared_edited = haskey(fields, "PhysicalSizeUnit")
    for A in ("X", "Y", "Z")
        nk, uk = "PhysicalSize$A", "PhysicalSize$(A)Unit"
        (haskey(fields, nk) || haskey(fields, uk) || (shared_edited && !haskey(meta, uk))) || continue
        v = meta_float(meta, nk)            # a number stored as text (older ccid) is still the value
        isnothing(v) && continue
        sync_fields[nk] = v
        sync_fields[uk] = something(_meta_axis_length_unit(meta, A), "micrometer")
    end
    # no shared `PhysicalSizeUnit`: the sync would fall back to it for every axis left out above
    if haskey(fields, "TimeIncrement") || haskey(fields, "TimeIncrementUnit")
        t = meta_float(meta, "TimeIncrement")
        isnothing(t) || (sync_fields["TimeIncrement"] = t)
        haskey(meta, "TimeIncrementUnit") && (sync_fields["TimeIncrementUnit"] = meta["TimeIncrementUnit"])
    end
    sync_fields
end

# An edit that changes the shared `PhysicalSizeUnit` relabels every axis with no unit of its own: an axis
# it doesn't send (a Z-only copy from an nm reference onto µm targets) keeps its number, so it gets its old
# resolved unit as its own `PhysicalSize{A}Unit` — else it reads off by the unit factor. None reads as µm.
function _pin_untouched_axis_units!(meta::AbstractDict, fields::AbstractDict)
    haskey(fields, "PhysicalSizeUnit") || return meta
    old_unit = get(meta, "PhysicalSizeUnit", nothing)
    _same_length_unit(old_unit, fields["PhysicalSizeUnit"]) && return meta
    for A in ("X", "Y", "Z")
        nk, uk = "PhysicalSize$A", "PhysicalSize$(A)Unit"
        (haskey(fields, nk) || haskey(fields, uk) || haskey(meta, uk)) && continue
        isnothing(meta_float(meta, nk)) && continue
        meta[uk] = isnothing(_unit_key(old_unit)) ? "micrometer" : old_unit
    end
    meta
end

"""Whether `meta` carries any calibration value worth syncing into the zarr (a `nothing` — a JSON
`null` clear — doesn't count). Lets a caller skip the (non-trivial) object load when there's
nothing to do."""
has_calibration_meta(meta::AbstractDict) =
    any(k -> !isnothing(get(meta, k, nothing)), _CALIBRATION_META_KEYS)

"""
Copy the physical-size/timing values in a `meta`-shaped dict (keys in `_CALIBRATION_META_KEYS` — the
same names ccid.json, the importer, and the frontend editor all use) INTO the zarr's own calibration
copies: the NGFF `.zattrs` scale + axis units (`update_ome_scale!`) and the OME-XML `<Pixels>` attrs
(`update_ome_xml_pixels!`, which napari reads unconditionally for the time interval).

This is the one place both `ImportOmezarr` (materialising its ImageJ Z-spacing fix + DeltaT time
fallback) and `api_images_meta_set` (a user edit) funnel through, so napari always renders the SAME
calibration ccid.json / `img_physical_sizes` already compute with — otherwise the two diverge (the
viewer showing the raw spacing / "t = N" while analysis uses the corrected number). `zarr_path` is
the `"default"` zarr in EITHER layout — series or flat, resolved by `series_base`
(CLAUDE.md → OME-ZARR dual-format).
"""
function sync_zarr_calibration!(zarr_path::String, meta::AbstractDict)
    # numeric scale, per axis
    axis_updates = Dict{String,Float64}()
    for (key, axis) in (("PhysicalSizeX", "x"), ("PhysicalSizeY", "y"),
                        ("PhysicalSizeZ", "z"), ("TimeIncrement", "t"))
        v = get(meta, key, nothing)
        v isa Real && (axis_updates[axis] = Float64(v))
    end

    # NGFF axis units — a per-axis `PhysicalSize{X,Y,Z}Unit` when the meta has one (a z in nm beside
    # x/y in µm), else the shared PhysicalSizeUnit; TimeIncrementUnit is the t axis. Writing the
    # shared unit onto an axis whose value is in its own unit relabels it (off by the unit factor).
    unit_updates = Dict{String,String}()
    spatial_unit = get(meta, "PhysicalSizeUnit", nothing)
    for (axis, A) in (("x", "X"), ("y", "Y"), ("z", "Z"))
        u = _meta_axis_length_unit(meta, A)
        u isa AbstractString && (unit_updates[axis] = u)
    end
    time_unit = get(meta, "TimeIncrementUnit", nothing)
    time_unit isa AbstractString && (unit_updates["t"] = time_unit)

    # OME-XML <Pixels> attributes (napari reads the time interval only from here)
    # A unit with no OME symbol drops its values from the XML (the NGFF half above still lands).
    xml_attrs   = Dict{String,String}()
    spatial_ok  = true
    unmapped    = nothing        # the spatial unit with no OME symbol, for the warning
    for A in ("X", "Y", "Z")
        key, unit_key = "PhysicalSize$A", "PhysicalSize$(A)Unit"
        u       = _meta_axis_length_unit(meta, A)
        ome_u   = u isa AbstractString ? ome_xml_unit_name(u) : nothing
        unit_ok = !(u isa AbstractString) || !isnothing(ome_u)
        v = get(meta, key, nothing)
        v isa Real && !unit_ok && (spatial_ok = false; unmapped = u)
        if v isa Real && unit_ok
            xml_attrs[key] = string(Float64(v))
            isnothing(ome_u) || (xml_attrs[unit_key] = ome_u)
        end
    end
    tv       = get(meta, "TimeIncrement", nothing)
    ome_time = time_unit isa AbstractString ? ome_xml_unit_name(time_unit) : nothing
    if tv isa Real && (!(time_unit isa AbstractString) || !isnothing(ome_time))
        xml_attrs["TimeIncrement"] = string(Float64(tv))
        isnothing(ome_time) || (xml_attrs["TimeIncrementUnit"] = ome_time)
    end
    (spatial_ok && (!(time_unit isa AbstractString) || !isnothing(ome_time))) ||
        @warn "Left a calibration value out of the OME-XML: no OME symbol for its unit" spatial_unit = something(unmapped, spatial_unit, Some(nothing)) time_unit

    (isempty(axis_updates) && isempty(unit_updates)) ||
        update_ome_scale!(zarr_path, axis_updates; units = unit_updates)
    isempty(xml_attrs) || update_ome_xml_pixels!(zarr_path, xml_attrs)
end

"""
    _repair_unconverted_axes!(meta, zarr_meta, store_scales) -> Vector{String}

Replace an axis value an older reader stored unconverted. Before per-axis units, a z in nm beside x/y
in µm went into ccid.json as its raw number (2000) under the shared unit (µm), 1000× off. The fill-only
resync keeps any stored value, and its sync would then write that value onto the store too. An axis
counts as legacy-unconverted only when all of these hold: the store's own unit for it (`store_scales`,
from `ngff_spatial_scales`) differs from the shared unit, so `zarr_meta` holds a converted value; the
meta has no per-axis unit; its shared unit is the one `zarr_meta` converted into; and its value is
still the store's raw number. A human edit or the import's Z fix is synced into the store with the
shared unit, so neither matches. Returns the repaired axes.
"""
function _repair_unconverted_axes!(meta::AbstractDict, zarr_meta::AbstractDict, store_scales::AbstractDict)
    repaired = String[]
    shared = get(zarr_meta, "PhysicalSizeUnit", nothing)
    (shared isa AbstractString && get(meta, "PhysicalSizeUnit", nothing) == shared) || return repaired
    for (A, (raw, unit)) in store_scales
        key = "PhysicalSize$A"
        conv, cur = get(zarr_meta, key, nothing), get(meta, key, nothing)
        (conv isa Real && cur isa Real && unit isa AbstractString && unit != shared) || continue
        (haskey(zarr_meta, key * "Unit") || haskey(meta, key * "Unit")) && continue
        (isapprox(conv, raw; rtol = 1e-9) || !isapprox(cur, raw; rtol = 1e-9)) && continue
        meta[key] = conv
        push!(repaired, A)
    end
    sort!(repaired)
end
