# ── OME-ZARR metadata reader ──────────────────────────────────────────────────
# Store-layout probes (`bf2raw_series_subdir`, `zarr_group_meta_files`) and `read_ome_metadata`.
# The time-interval fallback it calls (`_delta_t_fallback`) lives in delta_t.jl.

"""
Which subdir of a bf2raw output actually carries the multiscales, when the caller can't assume it is
`0/`. `bioformats2raw --series N` PRESERVES the source index in the output group name (`<zarr>/N/`),
so a series-picked import writes to `<zarr>/3/`, not `<zarr>/0/` — `series_base` alone would miss it
because it only looks under `0/`. Returns `""` when multiscales lives at the flat root (crop and
correction outputs), `"N"` when a numbered subdir holds them; `nothing` when neither does. If
`prefer` is given (the series index the caller asked bf2raw for), that subdir is checked first so a
same-name collision on `0/` never masks the requested pick.

Read-only; the caller decides what to do with the result (typically: store it as the relative
filepath for the next `series_base` to resolve through the flat-store branch).
"""
function bf2raw_series_subdir(zarr_out::AbstractString; prefer::Union{Int,Nothing} = nothing)::Union{String,Nothing}
    isdir(zarr_out) || return nothing
    # flat root wins when it carries multiscales — that's how derived stores (crop/correction) look
    root_ms = ngff_multiscales(zarr_out)
    (isnothing(root_ms) || isempty(root_ms)) || return ""
    candidates = String[]
    if !isnothing(prefer)
        push!(candidates, string(prefer))
    end
    for entry in readdir(zarr_out)
        entry in candidates && continue
        all(isdigit, entry) && push!(candidates, entry)
    end
    for name in candidates
        d = joinpath(zarr_out, name)
        isdir(d) || continue
        ms = ngff_multiscales(d)
        (isnothing(ms) || isempty(ms)) && continue
        return name
    end
    nothing
end

"""
The metadata files that make `dir` a zarr GROUP, in either format: `.zgroup` (+ `.zattrs`) for v2,
`zarr.json` for v3. Empty when `dir` is not a group. Paths only, nothing is parsed — for a caller that
has to copy a group's own metadata alongside one of its children.
"""
function zarr_group_meta_files(dir::AbstractString)::Vector{String}
    isfile(joinpath(dir, ".zgroup")) || isfile(joinpath(dir, "zarr.json")) || return String[]
    filter(isfile, [joinpath(dir, f) for f in (".zgroup", ".zattrs", "zarr.json")])
end

"""
Read OME-ZARR metadata (axes, shape, channel names, physical pixel sizes). Handles BOTH layouts
via `series_base` — bioformats2raw's series wrapper (multiscales in `zarr/0/.zattrs`) and the flat
`create_multiscales` store that crop and the correction tasks write (multiscales at the root).
Returns a flat Dict with keys SizeC, SizeT, SizeZ, optionally channel_names, and the physical
scale per axis (PhysicalSizeX/Y/Z µm/px, TimeIncrement s/frame) from the level-0 NGFF
coordinate transform — read here so `img_physical_sizes` is a pure-Julia `meta` lookup.
"""
function read_ome_metadata(zarr_path::String)::Dict{String,Any}
    result = Dict{String,Any}()
    base  = series_base(zarr_path)
    zattrs = ngff_attrs(base)          # v2 `.zattrs` or v3 `zarr.json`→attributes[→ome]
    isnothing(zattrs) && return result

    try
        multiscales = get(zattrs, :multiscales, nothing)
        (isnothing(multiscales) || isempty(multiscales)) && return result
        ms = first(multiscales)

        ax_list    = get(ms, :axes, [])
        axes       = [lowercase(string(get(ax, :name, ""))) for ax in ax_list]
        ax_units   = [haskey(ax, :unit) ? string(ax[:unit]) : nothing for ax in ax_list]
        datasets   = get(ms, :datasets, [])
        level_path = isempty(datasets) ? "0" : string(get(first(datasets), :path, "0"))
        # `.zattrs` is the file's author's text: a dataset path must stay inside the store (audit F15)
        path_inside(base, joinpath(base, level_path)) || (level_path = "0")

        zarray = zarr_array_meta(joinpath(base, level_path))
        if !isnothing(zarray)
            shape = collect(Int, get(zarray, :shape, []))
            if length(shape) == length(axes)
                idx(name) = findfirst(==(name), axes)
                ci = idx("c"); ti = idx("t"); zi = idx("z")
                result["SizeC"] = isnothing(ci) ? 1 : shape[ci]
                result["SizeT"] = isnothing(ti) ? 1 : shape[ti]
                result["SizeZ"] = isnothing(zi) ? 1 : shape[zi]
                # NOT SizeX/SizeY. They were added here and reverted (2026-07-30): the X/Y extent is
                # NOT a per-image property. `filepath` is versioned, and drift correction expands the
                # canvas (see the `output.canvas_expansion` QC finding) while a crop shrinks it — so a
                # flat SizeX/SizeY describes the default import and silently misdescribes whichever
                # version is actually active. A consumer that needs the frame extent must ask for a
                # SPECIFIC version: `GET /api/images/geometry` reads it off that version's store.
            end
        end

        omero    = get(zattrs, :omero, nothing)
        channels = isnothing(omero) ? [] : get(omero, :channels, [])
        if !isempty(channels)
            # raw: a label can be present but blank (a .lif with unnamed channels). The import names
            # those from the acquisition settings (`_merge_channel_names!` → `unique_channel_names`).
            result["channel_names"] = [string(get(ch, :label, "")) for ch in channels]
        end

        # physical pixel sizes from the level-0 `scale` coordinate transform (OME-NGFF).
        # `scale[]` aligns with `axes`; map by axis name. Pure-Julia (no ome_types/Python).
        if !isempty(datasets) && !isempty(axes)
            aidx(name) = findfirst(==(name), axes)
            scale = nothing
            for ct in get(first(datasets), :coordinateTransformations, [])
                string(get(ct, :type, "")) == "scale" &&
                    (scale = collect(Float64, get(ct, :scale, [])))
            end
            if !isnothing(scale) && length(scale) == length(axes)
                xi = aidx("x"); yi = aidx("y"); zi = aidx("z"); ti = aidx("t")
                isnothing(xi) || (result["PhysicalSizeX"] = scale[xi])
                isnothing(yi) || (result["PhysicalSizeY"] = scale[yi])
                isnothing(zi) || (result["PhysicalSizeZ"] = scale[zi])

                # ONE shared `PhysicalSizeUnit` (the first spatial axis with a unit). An axis in a
                # different unit (z in nm, x/y in µm) is converted into it, so every PhysicalSize*
                # is in that unit — `sync_zarr_calibration!` writes the shared unit onto all three
                # axes, and a z left in its own unit would be relabelled (1000× off, no error). A
                # unit with no known factor can't be converted: it keeps its own value and says so
                # in `PhysicalSize{X,Y,Z}Unit` (`_meta_axis_length_unit` reads it).
                spatial_unit = nothing
                for i in (xi, yi, zi)
                    if !isnothing(i) && !isnothing(ax_units[i])
                        spatial_unit = ax_units[i]
                        break
                    end
                end
                if !isnothing(spatial_unit)
                    result["PhysicalSizeUnit"] = spatial_unit
                    shared_um = length_unit_um(spatial_unit)
                    for (i, axis) in ((xi, "X"), (yi, "Y"), (zi, "Z"))
                        (isnothing(i) || isnothing(ax_units[i]) || ax_units[i] == spatial_unit) && continue
                        axis_um = length_unit_um(ax_units[i])
                        if isnothing(axis_um) || isnothing(shared_um)
                            result["PhysicalSize$(axis)Unit"] = ax_units[i]
                        else
                            result["PhysicalSize$(axis)"] = scale[i] * axis_um / shared_um
                        end
                    end
                end

                # bioformats2raw always writes a t-axis scale (defaulting to 1.0) even when it has
                # no real timing for the file — but it only attaches a `unit` to the t axis when it
                # actually found one. A unit-less t scale is a placeholder, not a reading: trusting
                # it verbatim produced a bogus "TimeIncrement": 1.0 for files with no real interval
                # (and skipped the DeltaT fallback below, since 1.0 isn't the "missing" sentinel).
                if !isnothing(ti) && !isnothing(ax_units[ti])
                    result["TimeIncrement"]     = scale[ti]
                    result["TimeIncrementUnit"] = ax_units[ti]
                end
            end
        end

        # per-plane DeltaT fallback — only when there's genuinely a timelapse and the top-level
        # scale-t gave nothing usable (missing or zero)
        size_t = get(result, "SizeT", 1)
        if size_t > 1 && get(result, "TimeIncrement", 0.0) == 0.0
            irregular = Ref{Any}(nothing)
            fallback = _delta_t_fallback(zarr_path; irregular)
            if !isnothing(fallback)
                result["TimeIncrement"]     = fallback
                result["TimeIncrementUnit"] = "second"
                isnothing(irregular[]) || (result["TimeIncrementIrregular"] = irregular[])
            end
        end
    catch e
        @warn "Could not read zarr metadata" zarr_path exception = e
    end

    result
end
