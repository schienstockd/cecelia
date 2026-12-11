struct ImportOmezarr <: CciaTask end
register_builtin_task!("importImages.omezarr", ImportOmezarr(); spec = joinpath(@__DIR__, "..", "omezarr.json"))

# Typed shape of what `_run_task(::ImportOmezarr, …)` reads from `params`. Every "auto" is a
# sentinel that resolves to either a Settings default (ngffVersion) or a reader-aware default at
# runtime (maxWorkers / jvmHeapGiB). Kept as raw strings so the sentinel survives to the resolver.
Base.@kwdef struct ImportOmezarrParams
    valueName::String    = VERSIONED_DEFAULT_VAL
    src_path::String     = ""
    pyramidLevels::Any   = nothing   # nothing → falls back to `pyramidScale` in the parser
    pyramidScale::Int    = 2
    stageLocal::Bool     = false
    chunkSize::Any       = "auto"
    ngffVersion::Any     = nothing   # nothing → Settings default (store_layout().ngffVersion)
    shardSize::Any       = "auto"
    shardDepth::Any      = "1"
    maxWorkers::String   = "auto"
    jvmHeapGiB::Any      = "auto"
    keepPartialTimepoint::Bool = false
end

function parse_import_omezarr_params(d::AbstractDict)::ImportOmezarrParams
    value_name = string(get(d, "valueName", VERSIONED_DEFAULT_VAL))
    # The import's image-level meta describes the `default` store: an overwrite merge replaces
    # `saturation` / `partialTimepoint` with the probe of the store written here, and
    # `ensure_saturation_meta!` reads that verdict as default's. Importing into another value_name
    # would hand default another store's clipping verdict (or clear it), so refuse it.
    value_name == VERSIONED_DEFAULT_VAL || throw(ArgumentError(
        "importImages.omezarr writes the \"$VERSIONED_DEFAULT_VAL\" store only; got valueName \"$value_name\""))
    ImportOmezarrParams(;
        valueName     = value_name,
        src_path      = string(get(d, "src_path", "")),
        pyramidLevels = get(d, "pyramidLevels", nothing),
        pyramidScale  = Int(get(d, "pyramidScale", 2)),
        stageLocal    = Bool(get(d, "stageLocal", false)),
        chunkSize     = get(d, "chunkSize", "auto"),
        ngffVersion   = get(d, "ngffVersion", nothing),
        shardSize     = get(d, "shardSize", "auto"),
        shardDepth    = get(d, "shardDepth", "1"),
        maxWorkers    = string(get(d, "maxWorkers", "auto")),
        jvmHeapGiB    = get(d, "jvmHeapGiB", "auto"),
        keepPartialTimepoint = Bool(get(d, "keepPartialTimepoint", false)))
end


function _run_task(task::ImportOmezarr, img::CciaImage, params::Dict{String,Any};
                   on_log::Function      = line -> println(line),
                   on_progress::Function = (n, t) -> nothing,
                   on_process::Function  = _ -> nothing)
    p = parse_import_omezarr_params(params)
    value_name = p.valueName

    # Source path: explicit param > stored ori_path in metadata
    src_path = isempty(p.src_path) ? string(get(img.meta, "ori_path", "")) : p.src_path

    if isempty(src_path) || !isfile(src_path)
        on_log("[ERROR] Source file not found: $(isempty(src_path) ? "(no src_path)" : src_path)")
        return nothing
    end
    src_fingerprint = import_source_fingerprint(src_path)   # before the read: what was imported

    # Two write modes — decided ONCE per run via the shared writer helper (see
    # `docs/audit/vn-versioning-p4-design.md`): flat legacy overwrite (default), or the next `vN`
    # subdir sibling when `keep_previous_version()` is on. `store_rel` lands in ccid.json;
    # `as_new_version` threads through to `_merge_zarr_meta_into_ccid!` for the guarded write.
    zarr_out, store_rel_root, as_new_version =
        plan_versioned_target(img, value_name, "ccidImage.ome.zarr")
    pyramid_levels = isnothing(p.pyramidLevels) ? p.pyramidScale : Int(p.pyramidLevels)

    # Multi-series source (LIF, CZI, qptiff, …): the register step (or the series picker) recorded
    # which series the user chose in `meta.ori_series` (none recorded → 0). We ask bioformats2raw to
    # convert ONLY that series (`--series N`) instead of every series in the file — a 4-series LIF
    # where only the last carries the timelapse used to convert all four (wasted disk + minutes of
    # wall clock) and then be pinned to series 0 downstream via `series_base`. `bf2raw` preserves the
    # source series index in the output subdir name (so `--series 3` writes `<zarr>/3/…`), which is
    # why `_resolve_series_subdir!` below rewrites `filepath` to point at that subdir — the flat-store
    # branch of `series_base` then picks it up transparently.
    series_choice = _source_series(img)   # 0 when none was picked: never bf2raw's "convert every series"
    series_flags  = `--series $series_choice`

    bf2raw = bioformats2raw_bin()
    if !isfile(bf2raw)
        on_log("[ERROR] bioformats2raw not found at $bf2raw")
        on_log("[ERROR] Set dirs.bioformats2raw in $(custom_toml_path())")
        return nothing
    end

    # A leftover stage dir is crashed-run debris. The previous store is NOT removed here: with
    # versioning off `zarr_out` is the image's current store, set aside only for the conversion below
    # (`with_prior_aside`). bioformats2raw creates its own leaf, not the `default/vN/` parent.
    stage_dir = joinpath(img_zero_dir(img), "_stage_src")
    discard!(stage_dir)
    as_new_version && mkpath(dirname(zarr_out))

    # Stage the source locally first when reading from a slow/network location (SMB): copies the whole
    # companion set to local scratch, then bioformats2raw reads at disk speed. Deleted right after the
    # conversion's source read finishes (independent of the 16-bit transient).
    stage_local = p.stageLocal
    eff_src     = src_path
    if stage_local
        try
            eff_src = _stage_source!(src_path, stage_dir; on_log = on_log, on_progress = on_progress)
        catch e
            on_log("[ERROR] Failed to stage source locally: $e")
            discard!(stage_dir)
            return nothing
        end
    end

    on_log("[INFO] Source:  $src_path")
    on_log("[INFO] Output:  $zarr_out")
    on_log("[INFO] Pyramid: $pyramid_levels levels")
    stage_local && on_log("[INFO] Staged source locally (network-source speedup).")

    # Tell bioformats2raw to use the configured compressor — it defaults to blosc/lz4-5, which would
    # leave the imported original encoded differently from every correction derived from it.
    compression = bf2raw_compression_flags()
    on_log("[INFO] Compression: $(image_compressor())")

    # Chunk (bioformats2raw calls it the TILE) size — the one place it is chosen; every derived store
    # inherits it (`bf2raw_chunk_flags`). Always passed, auto included.
    chunk_flags = bf2raw_chunk_flags(p.chunkSize)
    on_log("[INFO] Chunk size: $(chunk_flags[2]) (capped to the frame)")

    # Store FORMAT — chosen here and only here; every derived store inherits it (ZARR_V3_PLAN D9).
    # `z_planes` lets "all z" resolve to a real depth; the source is not converted yet, so it comes from
    # ccid meta when a previous import recorded it, else 0 (which drops the flag rather than guessing).
    # Unset params fall back to the Settings DEFAULTS, not to hardcoded literals — Settings is where the
    # store-layout default lives and the import form pre-fills from it (ZARR_V3_PLAN D10). A run
    # launched headlessly (REPL, chain) therefore gets the same layout as one launched from the form.
    ngff_version = isnothing(p.ngffVersion) ? store_layout().ngffVersion : p.ngffVersion
    fmt_flags = bf2raw_format_flags(ngff_version, p.shardSize;
        shard_depth = p.shardDepth,
        z_planes    = something(meta_int(img.meta, "SizeZ"), 0))
    on_log("[INFO] Format: $(isempty(fmt_flags) ? "NGFF 0.4 (zarr v2), nested keys" : join(fmt_flags, " "))")

    # Worker/heap controls — key defaults on the SOURCE extension so Imaris (`.ims`) gets the safe
    # floor without the user having to know why. Measured 2026-08-27 on `Human_Lymph_Node_Manual_IBEX.ims`:
    # bioformats2raw's `--max-workers=4` + JVM-default heap = 105 OOMs, 0-3 chunks written before the
    # task terminated (`H5tiledLayoutBB\$DataChunk.getByteBuffer` → `Deflate.decode`). At workers=2,
    # -Xmx16g: 2 OOMs and 3820 chunks / 1.5 GB written. At workers=1: OOMs go to 0. That's why the
    # auto-default for `.ims` is 1, not 2. See `bf2raw_worker_flags` / `bf2raw_default_workers`.
    worker_choice = p.maxWorkers
    if lowercase(strip(worker_choice)) == "auto"
        worker_choice = bf2raw_default_workers(eff_src)
    end
    worker_flags = bf2raw_worker_flags(worker_choice)

    heap_gib    = bf2raw_java_heap_gib(p.jvmHeapGiB)
    if heap_gib == 0 && lowercase(strip(string(p.jvmHeapGiB))) == "auto"
        heap_gib = bf2raw_default_heap_gib(eff_src)
    end
    java_env = bf2raw_java_env(heap_gib)

    on_log("[INFO] Workers: $(isempty(worker_flags) ? "auto (bioformats2raw default: 4)" : worker_flags[1])")
    on_log("[INFO] JVM heap: $(heap_gib > 0 ? "-Xmx$(heap_gib)g" : "auto (JVM default)")")

    bf2raw_cmd(src) = let c = `$bf2raw --resolutions $pyramid_levels $compression $chunk_flags $fmt_flags $worker_flags $series_flags $src $zarr_out`
        isempty(java_env) ? c : addenv(c, java_env)
    end
    # progress denominator: the full staged set when staged (the OIR main file alone understates the
    # data held in its `_000nn` companions), else the source file size
    src_size = stage_local ? _dir_bytes(stage_dir) : filesize(src_path)
    # The previous store waits in `.deleting/` while bioformats2raw writes the new one: a failed or
    # cancelled conversion puts it back, a good one deletes it in the background (not on this pool slot).
    ok = with_prior_aside(zarr_out) do
        good, out_lines = _run_bf2raw(bf2raw_cmd(eff_src), zarr_out, src_size;
                                    on_log = on_log, on_progress = on_progress, on_process = on_process)
        # An Imaris file whose attribute heap netcdf-java cannot walk: rebuild it in a local working
        # copy and convert once more (`bf2raw_run.jl`). The user's source is never written.
        if !good && _ims_heap_failure(src_path, out_lines)
            work = _ims_heap_workcopy(src_path, stage_local ? eff_src : nothing, stage_dir, task_run_dir(img._dir);
                                      on_log = on_log, on_progress = on_progress, on_process = on_process)
            stage_local = stage_local || isdir(stage_dir)   # the working copy is staging debris too
            if !isnothing(work)
                discard!(zarr_out)   # the failed attempt's partial output; bioformats2raw refuses an existing one
                good, _ = _run_bf2raw(bf2raw_cmd(work), zarr_out, filesize(work);
                                    on_log = on_log, on_progress = on_progress, on_process = on_process)
            end
        end
        good
    end

    # bioformats2raw is done reading the source — drop the local stage copy now (on success OR failure)
    stage_local && discard!(stage_dir)
    ok || return nothing

    on_log("[INFO] Conversion complete.")

    result = _finalise_import(img, p, src_path, src_fingerprint, zarr_out, store_rel_root, as_new_version,
                              series_choice; on_log = on_log, on_progress = on_progress, on_process = on_process)
    # bank calibration QC (missing/untrustworthy physical sizes) — the single source the image-table
    # indicator, whiteboard, lab log and MCP all read (replaces the frontend's own re-derivation).
    write_metadata_qc!(img)
    result
end
