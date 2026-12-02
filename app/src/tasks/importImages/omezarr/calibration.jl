"""
Propagate a physical-size/timing correction into the OME-ZARR's OWN `.zattrs` NGFF scale — the
actual value napari (and any other zarr-reading consumer) uses for spatial calibration and
rendering. The metadata editor (`api_images_meta_set`) only wrote `ccid.json`'s `meta` dict (the
API/display copy); that left the zarr itself uncorrected, so napari kept showing the old (wrong)
spacing even after the editor said it was fixed. `updates` maps axis name ("x"/"y"/"z"/"t") to its
new value AT LEVEL 0; every pyramid level's scale for that axis is rescaled by the same ratio
(new/old), so a level-dependent downsampling factor (x/y shrink per level; z/t normally don't) is
preserved rather than clobbered with one flat value.

`units` maps the same axis names to an NGFF unit name ("micrometer"/"second"/…) and rewrites each
axis's `unit` field. This matters for round-tripping: `read_ome_metadata` derives
`PhysicalSizeUnit`/`TimeIncrementUnit` from the axis `unit`, and — for the t axis — will only trust
the t scale AT ALL when a unit is present (a unit-less t scale is treated as a placeholder). So a
correction that changes only the unit, or that adds a real time interval to a file that had none,
must write the unit here too or a later `resync_ome_meta!` re-read wouldn't see it.
"""
function update_ome_scale!(zarr_path::String, updates::Dict{String,Float64};
                           units::Dict{String,String} = Dict{String,String}())
    (isempty(updates) && isempty(units)) && return
    # BOTH layouts (`series_base`) — crop and the corrections write a FLAT store, so hardcoding
    # the series `0/.zattrs` here silently no-opped for them: the OME-XML half of the sync landed and
    # the NGFF half didn't, leaving a store whose t axis said `unit: second, scale: 1.0` while its
    # OME-XML said `TimeIncrement="10.0"`. napari prefers the NGFF value → "0:00:01" per frame.
    zattrs_file = joinpath(series_base(zarr_path), ".zattrs")
    isfile(zattrs_file) || return
    try
        raw = Dict{String,Any}(String(k) => v for (k, v) in JSON3.read(read(zattrs_file, String)))
        multiscales = get(raw, "multiscales", nothing)
        (isnothing(multiscales) || isempty(multiscales)) && return
        ms = Dict{String,Any}(String(k) => v for (k, v) in first(multiscales))

        ax_list  = get(ms, "axes", [])
        axes     = [lowercase(string(get(ax, :name, ""))) for ax in ax_list]
        datasets = get(ms, "datasets", [])
        isempty(datasets) && return

        changed = false

        # numeric scale — rescale every level by the level-0 ratio (preserves per-level downsampling)
        level0 = Dict{String,Any}(String(k) => v for (k, v) in first(datasets))
        level0_scale = nothing
        for ct in get(level0, "coordinateTransformations", [])
            string(get(ct, :type, "")) == "scale" &&
                (level0_scale = collect(Float64, get(ct, :scale, [])))
        end
        ratios = Dict{Int,Float64}()
        if !isnothing(level0_scale)
            for (axis_name, new_val) in updates
                idx = findfirst(==(axis_name), axes)
                isnothing(idx) && continue
                old_val = level0_scale[idx]
                old_val == 0 && continue
                ratios[idx] = new_val / old_val
            end
        end
        if !isempty(ratios)
            new_datasets = map(datasets) do d
                dd = Dict{String,Any}(String(k) => v for (k, v) in d)
                cts = get(dd, "coordinateTransformations", [])
                new_cts = map(cts) do ct
                    ctd = Dict{String,Any}(String(k) => v for (k, v) in ct)
                    if string(get(ctd, "type", "")) == "scale"
                        scale = collect(Float64, get(ctd, "scale", []))
                        for (idx, r) in ratios
                            scale[idx] *= r
                        end
                        ctd["scale"] = scale
                    end
                    ctd
                end
                dd["coordinateTransformations"] = new_cts
                dd
            end
            ms["datasets"] = new_datasets
            changed = true
        end

        # axis units — see docstring: what read_ome_metadata reads back, and the t-axis trust gate
        if !isempty(units)
            new_axes = map(ax_list) do ax
                axd = Dict{String,Any}(String(k) => v for (k, v) in ax)
                nm  = lowercase(string(get(axd, "name", "")))
                haskey(units, nm) && (axd["unit"] = units[nm])
                axd
            end
            ms["axes"] = new_axes
            changed = true
        end

        changed || return
        multiscales_new    = [ms; multiscales[2:end]...]
        raw["multiscales"] = multiscales_new
        write_json_atomic(zattrs_file, raw)
    catch e
        @warn "Could not update OME-ZARR scale metadata" zarr_path exception = e
    end
end

# NGFF unit names (what the frontend/ccid.json use) → OME-XML's unit abbreviations
# (mirrored in `zarr_utils._OME_XML_UNIT`, kept equal by the cross-language golden test).
# The spellings beyond the NGFF names are the ones analysis already accepts (`_LENGTH_UNIT_UM` /
# `_TIME_UNIT_S`, model/image.jl): a unit analysis converts must also reach the OME-XML.
const _OME_XML_UNIT = Dict(
    "micrometer" => "µm", "micrometre" => "µm", "micron" => "µm", "microns" => "µm", "um" => "µm",
    "nanometer" => "nm", "nanometre" => "nm", "millimeter" => "mm", "millimetre" => "mm",
    "second" => "s", "sec" => "s", "millisecond" => "ms", "minute" => "min", "hour" => "h",
    "µm" => "µm", "nm" => "nm", "mm" => "mm", "s" => "s", "ms" => "ms", "min" => "min", "h" => "h",
)

# OME 2016-06 `UnitsLength` / `UnitsTime` symbols. A `<Pixels>` unit outside them makes the whole
# document schema-invalid: `ome_types` then parses nothing (the image loses every OME-XML value,
# not just the one) and Bio-Formats discards the OME block.
const _OME_UNIT_SYMBOLS = Set([
    "Ym", "Zm", "Em", "Pm", "Tm", "Gm", "Mm", "km", "hm", "dam", "m", "dm", "cm", "mm", "µm", "nm",
    "pm", "fm", "am", "zm", "ym", "Å", "thou", "li", "in", "ft", "yd", "mi", "ua", "ly", "pc", "pt",
    "pixel", "reference frame",
    "Ys", "Zs", "Es", "Ps", "Ts", "Gs", "Ms", "ks", "hs", "das", "s", "ds", "cs", "ms", "µs", "ns",
    "ps", "fs", "as", "zs", "ys", "min", "h", "d",
])

"""
    ome_xml_unit_name(unit) -> Union{String,Nothing}

The OME-XML symbol for a unit (`"micrometer"` → `"µm"`), or `nothing` when it has none — the ONE
converter every OME-XML unit writer goes through. A writer given `nothing` leaves the value out: a
unit outside OME's enumerations voids the whole document, and a bare value is read in OME's default
unit. Resolved the way analysis resolves it (`_unit_key`: lowercase + strip), so the XML states the
unit `img_physical_sizes` computes with — "NM", "MS" and "Ms" all read as nm / ms there. Only a unit
analysis doesn't convert falls through to an exact OME symbol ("µs", "d", "Å").
"""
function ome_xml_unit_name(unit::AbstractString)::Union{String,Nothing}
    u = strip(unit)
    sym = get(_OME_XML_UNIT, lowercase(u), nothing)
    isnothing(sym) || return sym
    u in _OME_UNIT_SYMBOLS ? String(u) : nothing
end

"""
Patch `OME/METADATA.ome.xml`'s `<Pixels>` attributes directly (regex text edit — no XML
dependency, see `image.jl` header note). This is a THIRD, separate metadata location from
`.zattrs`: the legacy viewer's `_read_time_increment` (`napari_bridge.py`) reads `TimeIncrement` from here
UNCONDITIONALLY, with no NGFF/`.zattrs` fallback the way spatial scale has — so correcting
`.zattrs` alone (`update_ome_scale!`) fixes the 3D view but leaves the timestamp overlay showing
the raw frame index ("t = N") because this file still has the old/absent value. `attrs` maps the
OME attribute name (e.g. `"TimeIncrement"`, `"PhysicalSizeZ"`) to its new string value; an
existing attribute is replaced, a missing one is inserted.
"""
function update_ome_xml_pixels!(zarr_path::String, attrs::Dict{String,String})
    isempty(attrs) && return
    xml_file = _ome_xml_file(zarr_path)      # store root, also when given the series subdir
    isnothing(xml_file) && return
    try
        xml = read(xml_file, String)
        m = match(r"<Pixels\b[^>]*>", xml)
        isnothing(m) && return
        tag = m.match
        for (k, v) in attrs
            attr_re = Regex(k * "=\"[^\"]*\"")
            # replace an existing attr in place; else insert right after the `<Pixels` token — anchor
            # on the token (not a literal `"<Pixels "`) so a bare `<Pixels>` gets it too. The
            # original separator (space or `>`) is preserved, keeping the tag well-formed.
            tag = occursin(attr_re, tag) ?
                replace(tag, attr_re => "$k=\"$v\"") :
                replace(tag, r"<Pixels\b" => "<Pixels $k=\"$v\""; count = 1)
        end
        new_xml = replace(xml, m.match => tag; count = 1)
        write_atomic(io -> write(io, new_xml), xml_file)
    catch e
        @warn "Could not update OME-XML Pixels attributes" zarr_path exception = e
    end
end
