"""
    _finalise_import(img, p, src_path, src_fingerprint, zarr_out, store_rel_root, as_new_version,
                     series_choice; on_log, on_progress, on_process) -> Dict

The `ImportOmezarr` run after bioformats2raw has written the store: point at the series subdir,
read its metadata, apply the import-time corrections and probes, sync calibration back into the
zarr, and merge the result into ccid.json. `_run_task` banks the metadata QC after it.
"""
function _finalise_import(img::CciaImage, p::ImportOmezarrParams, src_path::AbstractString,
                          src_fingerprint, zarr_out, store_rel_root, as_new_version::Bool,
                          series_choice; on_log::Function, on_progress::Function,
                          on_process::Function)
    value_name = p.valueName

    # With `--series N`, bioformats2raw writes `<zarr>/N/` and leaves `<zarr>/0/` absent, so both the
    # NGFF read below and every downstream `series_base` must be pointed at `<zarr>/N/` instead. With
    # no pick recorded the import converts series 0, so this returns "0" — the plain single-series
    # layout, unchanged. See `bf2raw_series_subdir` (reader.jl).
    series_subdir = bf2raw_series_subdir(zarr_out; prefer = series_choice)
    # zarr path pointed at whichever subdir carries the multiscales — flat root, "0/", or "N/" for a
    # series-picked import. `store_rel` lands verbatim in `filepath["default"]`, so downstream
    # `img_filepath(img)` → `series_base(...)` resolves to this same directory (flat-store branch).
    resolved_zarr = isnothing(series_subdir) || isempty(series_subdir) ? zarr_out :
                    joinpath(zarr_out, series_subdir)
    # `store_rel_root` comes from `plan_versioned_target` in `_run_task` (flat basename OR the versioned vN
    # subdir path); a --series import appends the series subdir the same way flat imports always
    # have.
    store_rel = isnothing(series_subdir) || isempty(series_subdir) ? store_rel_root :
                joinpath(store_rel_root, series_subdir)

    # Read calibration metadata from the bioformats2raw (nested) output — the only layout
    # read_ome_metadata understands (CLAUDE.md → OME-ZARR dual-format).
    zarr_meta = read_ome_metadata(resolved_zarr)
    # per-plane DeltaT read from an irregular series' steady part (`_delta_t_fallback`): say so
    haskey(zarr_meta, "TimeIncrementIrregular") && on_log(_irregular_interval_log(zarr_meta["TimeIncrementIrregular"]))

    on_progress(1, 1)

    # ImageJ-sourced TIFFs: bioformats2raw applies the source's calibration-unit conversion
    # correctly for X/Y but not for Z, so a non-micron unit (e.g. an ImageJ file saved with
    # unit=inch) leaves PhysicalSizeZ wildly wrong. Re-derive it ourselves from the original
    # file's ImageJ tags rather than trust bioformats2raw's raw value — only for TIFF sources,
    # cheap extension check first so every import doesn't pay for a Python subprocess.
    if endswith(lowercase(src_path), ".tif") || endswith(lowercase(src_path), ".tiff")
        run_dir     = task_run_dir(img._dir)
        result_file = joinpath(run_dir, "read_imagej_physical_size.$(string(rand(UInt32); base = 16)).result.json")
        ok_z = run_py("tasks/importImages/read_imagej_physical_size_run.py",
            (; imPath = src_path, resultPath = result_file), run_dir;
            on_log = on_log)
        if ok_z && isfile(result_file)
            try
                corrected = JSON3.read(read(result_file, String))
                if haskey(corrected, :PhysicalSizeZ)
                    raw_z = get(zarr_meta, "PhysicalSizeZ", nothing)
                    new_z = Float64(corrected[:PhysicalSizeZ])
                    on_log("[INFO] Corrected Z spacing from source ImageJ metadata (unit=$(get(corrected, :sourceUnit, "?"))): $raw_z -> $new_z um")
                    isnothing(raw_z) || (zarr_meta["PhysicalSizeZ_raw"] = raw_z)
                    _set_corrected_z_um!(zarr_meta, new_z)
                end
                # A scale with no unit: Bio-Formats called it µm anyway. Keep the number (the µm
                # assumption every unit-less size already gets) but mark it, so the QC says so.
                if get(corrected, :xyUnitless, false) === true && haskey(zarr_meta, "PhysicalSizeX")
                    zarr_meta[PIXEL_UNIT_ASSUMED_KEY] = true
                    on_log("[WARN] The file gives a pixel size with no unit; read as $(zarr_meta["PhysicalSizeX"]) µm — set it on the Metadata page")
                end
            catch e
                @warn "Could not read ImageJ physical-size result" exception = e
            finally
                rm(result_file; force = true)
            end
        end
    end

    # Imaris sources: Bio-Formats hands over no timing whatsoever, so a timelapse arrives with no
    # interval. Recover it from the source file, else a declared one (Immunemap) — only when the store
    # genuinely has none; a real value from bioformats2raw always wins (`source_timing.jl`).
    _fill_source_time_increment!(zarr_meta, img.meta, src_path, task_run_dir(img._dir); on_log = on_log)

    # Acquisition settings Bio-Formats drops (laser power and its depth ramp, scan timing, detector
    # settings). Read from the source file; advisory, a failure never fails the import.
    _recover_acquisition_settings!(zarr_meta, src_path, task_run_dir(img._dir);
                                  series = series_choice, on_log = on_log)

    # Clipping at ACQUISITION, checked on every import. A channel the detector clipped has lost
    # information nothing downstream recovers, and import is the only point where the useful answer is
    # still "re-acquire with less gain". One streamed pass over the store we just wrote (~3 s/GB), in
    # the io pool alongside the conversion. Advisory: a failure here never fails the import.
    let sat = _probe_saturation(resolved_zarr, task_run_dir(img._dir);
                                acquisition = get(zarr_meta, "acquisition", nothing),
                                on_log = on_log, on_progress = on_progress, on_process = on_process)
        # a failed probe records nothing; the overwrite merge clears a previous import's record
        _apply_partial_timepoint!(zarr_meta, isnothing(sat) ? nothing : pop!(sat, "partialTimepoint", nothing),
                                  resolved_zarr, zarr_out, task_run_dir(img._dir), p.keepPartialTimepoint;
                                  on_log = on_log, on_progress = on_progress, on_process = on_process)
        if !isnothing(sat)
            zarr_meta["saturation"] = sat
            n = count(ch -> get(ch, "saturated", false) === true, sat["channels"])
            n > 0 && on_log("[WARN] $n channel(s) clipped at acquisition — see QC")
        end
    end

    # Copy our import-time corrections back INTO the zarr's own calibration (`.zattrs` + OME-XML),
    # so napari renders the same numbers ccid.json / `img_physical_sizes` (analysis) will use —
    # otherwise the ImageJ Z-spacing fix and the per-plane DeltaT time interval live only in
    # ccid.json and the viewer keeps showing the raw spacing / "t = N". Only when something actually
    # diverges from what bioformats2raw wrote: a corrected Z, or a timelapse (the DeltaT fallback /
    # unit-less-t placeholder cases). The value stays flagged for human confirmation regardless —
    # this just keeps the viewer honest about the number we've already decided to compute with.
    if haskey(zarr_meta, "PhysicalSizeZ_raw") || get(zarr_meta, "SizeT", 1) > 1
        # NGFF sync targets the SUBDIR that actually holds multiscales (`resolved_zarr`); the OME-XML
        # half finds `<zarr_out>/OME/METADATA.ome.xml` from there (`_ome_xml_file` probes the parent).
        sync_zarr_calibration!(resolved_zarr, zarr_meta)
    end

    isempty(src_fingerprint) || (zarr_meta["oriFingerprint"] = src_fingerprint)
    _update_image_status!(img, IMAGE_DONE)
    _merge_zarr_meta_into_ccid!(img, zarr_meta;
                                zarr_filename  = store_rel,
                                value_name     = value_name,
                                as_new_version = as_new_version,
                                on_log         = on_log)

    merge(zarr_meta, Dict{String,Any}(
        "valueName" => value_name,
        "filename"  => store_rel,
    ))
end
