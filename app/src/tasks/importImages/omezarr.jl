using JSON3
using Statistics: median

# OME-ZARR importer + metadata layer aggregator. The 1100-line file this replaces held five
# distinct responsibilities that grew together; splitting them mirrors what the codebase already
# does for chain.jl / task.jl. Nothing here `module`s the sub-files — the runtime is one namespace,
# and struct/const definitions load top-down, function bodies resolve at call time.
#
#   reader.jl      — pure metadata reads. `bf2raw_series_subdir`, `zarr_group_meta_files`, and
#                    `read_ome_metadata` — the single flat-Dict reader every consumer
#                    (api/image_geometry.jl, qc.jl, coastal, this task) shares. The structural
#                    readers underneath (`series_base`, `ngff_attrs`, `ngff_multiscales`,
#                    `ngff_version`, `zarr_array_meta`, `store_axis_sizes`) and the
#                    stat-only `store_rev` / `store_written_at` fingerprint live in the model tier,
#                    `app/src/model/zarr_store.jl`, because QC and the task framework ask them too.
#   delta_t.jl     — OME time-interval recovery: `_delta_t_fallback` (per-plane `DeltaT` from the
#                    OME-XML sidecar, found by `_ome_xml_file`) and its `_uniform_interval` rule.
#   gap_timing.jl  — the frame-interval rule for per-frame timestamps (`_gap_timing`: uniform, or an
#                    irregular series' steady part), the port of Python `ims_meta.gap_timing`, pinned to
#                    it by `app/test/golden/steady_interval.json`. Used by `_delta_t_fallback`.
#   source_timing.jl — `_fill_source_time_increment!`: the interval for a store with none — what the
#                    source file measured (`_recover_ims_time_increment!`), else what the publisher
#                    declared at registration (`_apply_declared_time_increment!`, Immunemap).
#   declared_timing.jl — that declared tier: whether a declaration was measured, whether it agrees
#                    with the file's nominal step within its stamps' rounding, and applying it.
#   calibration.jl — metadata WRITERS. `update_ome_scale!` (NGFF axis scale + unit) and
#                    `update_ome_xml_pixels!` (OME-XML `Pixels` attrs) — kept together because a
#                    calibration edit must land in BOTH halves or the store disagrees with itself —
#                    and `ome_xml_unit_name`, the one NGFF → OME-XML unit converter.
#   calibration_sync.jl — `sync_zarr_calibration!`, the single translator from ccid.json's meta shape
#                    to those two writers, used by the importer AND the metadata editor; plus the
#                    meta-side edits it is fed by (`apply_calibration_edit!`, `_set_corrected_z_um!`).
#   ccid_sync.jl   — ccid.json ⇄ zarr-metadata bridge. `_merge_channel_names!` / `_merge_zarr_meta_into_ccid!`
#                    reconcile a freshly-read `read_ome_metadata` result into an existing ccid.json;
#                    `resync_ome_meta!` is the entry point routes/importer call after a metadata edit.
#   saturation.jl  — the clipping + sparsity probe (`_probe_saturation`) import runs on every store,
#                    and `ensure_saturation_meta!`, its on-demand backfill for older images.
#   acquisition.jl — `_recover_acquisition_settings!`: the source file's acquisition settings
#                    (`meta["acquisition"]`) that Bio-Formats drops, read at import and on resync.
#   acquisition_derived.jl — `inherited_acquisition`: a copy's, crop's or bin's settings, taken from its
#                    source image (`_resync_derived_acquisition!` for Refresh on one).
#   partial_timepoint.jl — `_apply_partial_timepoint!`: drops a last timepoint the acquisition never
#                    finished (the probe reports it), unless the import keeps it.
#   staging.jl     — source copying — `_stage_source!` and the yielding chunked copy underneath, so
#                    a multi-GB import doesn't freeze the WS server. The COMPANION detector
#                    (`_companion_files`) and `import_source_fingerprint` live in `app/src/utils.jl`
#                    beside `source_fingerprint`, since QC re-takes the fingerprint too.
#   bf2raw_run.jl  — `_run_bf2raw` (the conversion with byte-count progress) and the `.ims`
#                    working-copy retry (`_ims_heap_failure`, `_ims_heap_workcopy`).
#   task.jl        — the `ImportOmezarr` task itself: struct, `ImportOmezarrParams`,
#                    `parse_import_omezarr_params`, and the `_run_task` conversion half.
#   finalise.jl    — `_finalise_import`, the half after conversion: read the store's metadata, apply
#                    the corrections and probes above, sync calibration, merge into ccid.json.
include(joinpath(@__DIR__, "omezarr", "axis_scales.jl"))   # before reader.jl, which uses it
include(joinpath(@__DIR__, "omezarr", "reader.jl"))
include(joinpath(@__DIR__, "omezarr", "delta_t.jl"))
include(joinpath(@__DIR__, "omezarr", "gap_timing.jl"))
include(joinpath(@__DIR__, "omezarr", "source_timing.jl"))
include(joinpath(@__DIR__, "omezarr", "declared_timing.jl"))
include(joinpath(@__DIR__, "omezarr", "calibration.jl"))
include(joinpath(@__DIR__, "omezarr", "calibration_sync.jl"))
include(joinpath(@__DIR__, "omezarr", "ccid_sync.jl"))
include(joinpath(@__DIR__, "omezarr", "saturation.jl"))
include(joinpath(@__DIR__, "omezarr", "acquisition.jl"))
include(joinpath(@__DIR__, "omezarr", "acquisition_derived.jl"))
include(joinpath(@__DIR__, "omezarr", "partial_timepoint.jl"))
include(joinpath(@__DIR__, "omezarr", "staging.jl"))
include(joinpath(@__DIR__, "omezarr", "bf2raw_run.jl"))
include(joinpath(@__DIR__, "omezarr", "task.jl"))
include(joinpath(@__DIR__, "omezarr", "finalise.jl"))
