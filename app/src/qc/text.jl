# ── QC copy catalog ───────────────────────────────────────────────────────────────────────────────
#
# Every user-facing QC string, in one table. This is the worst-placed copy in the app — prose buried
# inside analysis functions, where nobody reviews it and `pixi run ui-copy` was the first thing that
# could even see it. Keeping it in one dedicated file means the wording can be read and revised as a
# set, and the analysis code stays logic rather than logic-plus-writing. Rendering (`qc_text`) and
# the read-time helpers live in `../qc.jl`; this file is the catalog only.
#
# Text rules (`docs/ui/COPY.md`, `docs/MODULES.md` → *QC*): `short` = the problem, terse and
# with no trailing period; `long` = what to DO about it, one imperative sentence. Numbers belong in
# the finding's `detail`, not in the prose — a `{}` placeholder is only for the cases where the
# number IS the message (a percentage, a channel index). The set of allowed placeholder names is
# ASSERTED in runtests, so adding one is a deliberate act, not a typo.
#
# KEYED SEPARATELY FROM `code`. Usually the key is the code, but they are deliberately not the same
# field: `metadata.pixel_size_no_unit` is emitted for the x, y AND z axes with different wording for
# z, and `output.canvas_expansion` is emitted by the drift task under `drift.canvas_expansion`. Codes
# are a stored contract — they sit in every banked `qc/*.json` on disk and the frontend filters on
# them (`isMetadataCode`) — so the catalog bends around them rather than the other way round.
const QC_TEXT = Dict{String,@NamedTuple{short::String, long::String}}(
    # calibration (metadata_qc_findings)
    "metadata.z_spacing_unknown" => (
        short = "Z spacing unknown",
        long  = "No Z step found — set the voxel depth (acquisition software, or Fiji ▸ Image ▸ Properties)."),
    "metadata.z_spacing_corrected" => (
        short = "Z spacing auto-corrected",
        long  = "Auto-corrected from the source ImageJ tag — confirm it in Fiji ▸ Image ▸ Properties before trusting it."),
    "metadata.z_spacing_unusual" => (
        short = "Z spacing looks unusual",
        long  = "Z step is far from the XY pixel size — likely a wrong calibration unit; check the original in Fiji and correct it."),
    "metadata.z_spacing_maybe_unconverted" => (
        short = "Z spacing may be in the wrong unit",
        long  = "Z step is about 1000× off the XY pixel size, as an older import of a time-lapse left it — re-import the image, or re-enter the Z step from the original."),
    "metadata.frame_interval_unknown" => (
        short = "Frame interval unknown",
        long  = "No frame interval found — enter it from your acquisition settings."),
    "metadata.frame_interval_no_unit" => (
        short = "Frame interval has no unit",
        long  = "A frame interval is recorded without a unit — re-enter it with seconds/minutes."),
    "metadata.frame_interval_unit_unknown" => (
        short = "Frame interval unit not recognised",
        long  = "Speeds assume seconds, which may be wrong — re-enter the interval in seconds or minutes."),
    "metadata.frame_interval_irregular" => (
        short = "Frame interval irregular",
        long  = "Set from the steady frames ({interval}); timepoints {frames} ran at other gaps — check speeds there, or crop them out."),
    "metadata.frame_interval_irregular_throughout" => (  # emitted under code `metadata.frame_interval_irregular`
        short = "Frame interval irregular",
        long  = "The timepoints don't run at {interval} — speeds and rates assume they do, so check them before use."),
    "metadata.pixel_size_unit_unknown" => (
        short = "Pixel size unit not recognised",
        long  = "Distances assume µm, which may be wrong — re-enter the pixel size in µm."),
    "metadata.pixel_size_unknown" => (
        short = "Pixel size unknown",
        long  = "No XY pixel size found — nothing that measures in microns can run until it is set (enter it from your acquisition settings)."),
    "metadata.pixel_size_no_unit" => (
        short = "Pixel size has no unit",
        long  = "A pixel size is recorded without a unit — re-enter it with a unit."),
    "metadata.voxel_depth_unit_unknown" => (  # emitted under code `metadata.pixel_size_unit_unknown`
        short = "Voxel depth unit not recognised",
        long  = "Depths assume µm, which may be wrong — re-enter the Z step in µm."),
    "metadata.voxel_depth_no_unit" => (      # emitted under code `metadata.pixel_size_no_unit`
        short = "Voxel depth has no unit",
        long  = "A Z step is recorded without a unit — re-enter it with a unit."),

    # raw source (source_fingerprint_findings)
    "source.missing" => (
        short = "Raw file not found",
        long  = "Nothing at the import path — reconnect the drive, or note where the original now lives."),
    "source.changed" => (
        short = "Raw file changed since import",
        long  = "The file at the import path is not the one imported — check it before re-importing from it."),

    # a run that computed with an assumed scale (defaulted_scale_qc_findings, written by the scheduler)
    "calibration.xy_assumed" => (
        short = "Run used a placeholder pixel size ({value} {unit})",
        long  = "No usable pixel size was recorded, so distances are not in microns — set it in the metadata editor, then re-run."),
    "calibration.z_assumed" => (
        short = "Run used a placeholder Z step ({value} {unit})",
        long  = "No usable Z step was recorded, so depths and 3D distances may be wrong — set the voxel depth, then re-run."),
    "calibration.t_assumed" => (
        short = "Run used a placeholder frame interval ({value} {unit})",
        long  = "No usable frame interval was recorded, so speeds may be wrong — set the interval, then re-run."),
    "calibration.length_unit_assumed" => (
        short = "Run read pixel size as µm",
        long  = "The pixel size unit isn't recognised — re-enter the pixel size in µm, then re-run."),
    "calibration.time_unit_assumed" => (
        short = "Run read frame interval as seconds",
        long  = "The frame interval unit isn't recognised — re-enter it in seconds or minutes, then re-run."),

    # pyramid depth (pyramid_qc_findings). The user picks `pyramidLevels` in the import form BEFORE
    # anything reads the source, so a big image imported at the default (2 levels) has no zoomed-out
    # view — every viewport pull at low zoom stays a per-tile fetch. This finding measures the store
    # after the fact and says how many more levels would collapse it to one tile.
    "import.pyramid_too_shallow" => (
        short = "Pyramid too shallow — deepest level is still {tiles} tiles",
        long  = "Re-import with {suggest} pyramid levels — zoomed-out views can't fetch the whole image in one request until the deepest level fits one tile."),

    # clipping at acquisition (import.channel_saturated)
    "import.channel_saturated" => (
        short = "Channel {channel} clipped at the detector",
        long  = "Lower the gain or exposure when acquiring — clipped values cannot be recovered."),
    # the same code at `info` (below `_SATURATION_WARN_SIGNAL_FRAC` of signal): a trace pile-up that
    # is usually harmless, so it reads as an observation with a check, not an acquisition instruction
    "import.channel_saturated_trace" => (
        short = "Channel {channel}: a few voxels clipped at the detector",
        long  = "Usually harmless at this level — check the clipped voxels only if they sit on the cells you measure."),
    # the same pile-up at an 8-bit file's own ceiling (255) with no record of an 8-bit detector: an
    # export rescaled to 8 bits clips there whatever the detector did (emitted under the same code)
    "import.channel_saturated_export" => (
        short = "Channel {channel} clipped at the 8-bit file's ceiling",
        long  = "Judge detector clipping on the original acquisition file — this 8-bit file looks like a rescaled export, so its ceiling need not be the detector's."),

    # cells with voxels at the import probe's ceiling, counted at measure time (qc/clipped_cells.jl);
    # `{channel}` is the channel NAME here, `{count}` / `{n_all}` cells (cell-frames on a movie)
    "measure.cells_clipped" => (
        short = "{count} of {n_all} cells have clipped intensity in {channel}",
        long  = "Their {channel} reads lower than it is — keep them out of {channel} comparisons, and lower the gain or exposure in the next acquisition."),

    # depth / time trends from the import profile (qc/profile.jl): the measurement, not a cause —
    # bleaching, drift and cells leaving read the same here. One finding per kind, channels listed.
    "import.signal_fades" => (
        short = "Brightest signal falls up to {pct}% over the movie ({n} channel{s})",
        long  = "Check before comparing intensity across frames — bleaching, drift or cells leaving. Channels: {channels}."),
    "import.background_rises" => (
        short = "Background rises up to {pct}% over the movie ({n} channel{s})",
        long  = "Check before gating on intensity across frames. Channels: {channels}."),
    # The depth ones name the vendor's depth power ramp only when the settings say it was ON
    # (`_depth_ramp_key`); otherwise — settings not read, no ramp record, or the ramp off — they
    # can't assume one. "Bright Z" is Evident's name on both its two-photon systems (FV4000,
    # FVMPE-RS: their files in mcp/cecelia_mcp/acquisition_knowledge/scopes/).
    "import.brighter_with_depth" => (
        short = "Brightest signal rises up to {pct}% with depth ({n} channel{s})",
        long  = "Check whether laser power or gain was raised with depth — it may rise faster than signal is lost. Channels: {channels}."),
    "import.brighter_with_depth_bright_z" => (
        short = "Brightest signal rises up to {pct}% with depth ({n} channel{s})",
        long  = "Check the Bright Z ramp — power may rise faster than signal is lost. Channels: {channels}."),
    "import.brighter_with_depth@widefield" => (
        short = "Brightest signal rises up to {pct}% with depth ({n} channel{s})",
        long  = "Check whether exposure or gain was raised with depth — it may rise faster than signal is lost. Channels: {channels}."),
    "import.darker_with_depth@widefield" => (
        short = "Brightest signal falls up to {pct}% with depth ({n} channel{s})",
        long  = "Check whether there are fewer cells deeper, or haze from out-of-focus light. Channels: {channels}."),
    "import.darker_with_depth" => (
        short = "Brightest signal falls up to {pct}% with depth ({n} channel{s})",
        long  = "Check whether laser power was raised with depth, or whether there are fewer cells deeper. Channels: {channels}."),
    "import.darker_with_depth_bright_z" => (
        short = "Brightest signal falls up to {pct}% with depth ({n} channel{s})",
        long  = "Check the Bright Z ramp, or whether there are fewer cells deeper. Channels: {channels}."),
    "import.clipped_deep" => (
        short = "Clipping sits deep — up to {pct}% in the deeper half ({n} channel{s})",
        long  = "Lower the laser power at depth if it was raised there, or the HV. Channels: {channels}."),
    "import.clipped_deep@widefield" => (
        short = "Clipping sits deep — up to {pct}% in the deeper half ({n} channel{s})",
        long  = "Shorten the exposure or lower the camera gain. Channels: {channels}."),
    "import.clipped_deep_export" => (
        short = "Clipping sits deep — up to {pct}% in the deeper half ({n} channel{s})",
        long  = "Judge depth clipping on the original acquisition file — this 8-bit file looks like a rescaled export. Channels: {channels}."),
    "import.clipped_deep_bright_z" => (
        short = "Clipping sits deep — up to {pct}% in the deeper half ({n} channel{s})",
        long  = "Lower the deep end of the Bright Z ramp, or the HV. Channels: {channels}."),

    # Import from Immunemap (immunemap_fetch_qc_findings): the file and Immunemap disagree on voxel size
    "import.immunemap_spacing" => (
        short = "Voxel size differs from Immunemap",
        long  = "The file says {file} µm (x, y, z), Immunemap {published} µm. The import used the file's. If Immunemap's is right, correct it under Image metadata before measuring speeds."),

    # acquisition stopped mid-volume (partial_timepoint_qc_findings): dropped at import, or still there
    "import.partial_timepoint_dropped" => (
        short = "Dropped an incomplete last timepoint",
        long  = "The acquisition stopped mid-volume: {n} of {count} z-planes were never recorded. To keep it, re-import with \"Keep incomplete last timepoint\"."),
    "import.partial_timepoint" => (
        short = "Last timepoint is incomplete ({n} of {count} z-planes empty)",
        long  = "The acquisition stopped mid-volume, so cells vanish from those planes in the last frame. Re-import to drop it."),

    # mostly-zero channels (import.photon_limited) — ONE finding per image, not per channel: sparsity
    # is a scanning-mode property (laser/PMT settings shared across channels), so a per-channel
    # finding would be N copies of the same acquisition observation. States the measurement, not a
    # method: the cutoff behind it is a placeholder, and which cleanup fits is the reader's call
    # against each task's "Use when" (CLEANUP_FACTS_PLAN D6). The key keeps its old name so banked
    # sidecars re-render with this text.
    "import.photon_limited" => (
        short = "{n} mostly-zero channel{s} (up to {pct}% zero voxels)",
        long  = "Check each Cleanup task's \"Use when\" before you denoise or smooth. Channels: {channels}."),


    # HMM (hmm_states_qc_findings / hmm_transitions_qc_findings)
    "hmm.no_states_decoded" => (
        short = "No cells decoded into a state",
        long  = "Tracks may be too short or measurements incomplete — check segmentation/tracking and re-run."),
    "hmm.single_state" => (
        short = "All cells sat in one state",
        long  = "This image didn't switch states — check it's the same acquisition and measurements, or reduce the state count."),
    "hmm.dominant_state" => (
        short = "One state holds {pct}% of cells",
        long  = "Check the behaviour is really this uniform, or the model may have too many states."),
    "hmm.not_converged" => (
        short = "Model stopped before converging ({iterations} iterations)",
        long  = "A re-run gives the same states — try fewer states or measures, or check the measurements."),
    "hmm.no_transitions" => (
        short = "No state transitions found",
        long  = "Tracks may be too short or the model produced one state — check HMM states and track lengths."),

    # motif discovery (behaviour.motif_discovery) — advisory only in v1 (MOTIF_DISCOVERY_PLAN
    # Decision 8). One info-level receipt per run recording the Leiden resolution (fixed) + summary stats.
    "motif.resolution_choice" => (
        short = "Ran at resolution {resolution} → {numClasses} class(es)",
        long  = "Target classes and Lock resolution don't change this — compare motif classes only within one run."),

    # tracking (bayesian_tracking `_tracking_qc!`)
    "tracking.no_tracks" => (
        short = "No tracks formed",
        long  = "btrack linked no cells into tracks — check segmentation continuity and the tracking parameters, then re-run."),
    "tracking.no_tracks_pops" => (
        short = "No tracks formed for {pops}",
        long  = "btrack linked no cells of {pops} into tracks — check their gate, segmentation continuity and the tracking parameters, then re-run."),
    # tracking (track_measures_qc_findings)
    "tracking.motion_dims_uncertain" => (
        short = "Motion dimensionality uncertain ({dims}D)",
        long  = "z couldn't be classified as migration vs jitter — review whether tracking should be 2D or 3D and re-run with dims set."),

    "tracking.approach_old_scale" => (
        short = "Approach measures left out",
        long  = "The contact distances were measured at an earlier pixel size — re-run contacts, then track measures."),

    # celltrackR diagnostics battery (track_diagnostic_findings) — advisory, and every one of them
    # can be correct biology, which is why none is an error and each long names the check to make.
    "tracking.field_drift" => (
        short = "Whole field is drifting",
        long  = "Cells share a net direction (Hotelling p = {value}) — if that is stage drift rather than chemotaxis, run drift correction in Cleanup images and re-track."),
    "tracking.msd_confined" => (
        short = "Tracks barely displace",
        long  = "The log-log MSD slope is {value} where a random walk is 1.0 — check a few tracks in the viewer to rule out tracking something that is not moving."),
    "tracking.plane_artefact" => (
        short = "Steps flatten near the volume edge",
        long  = "Steps nearest the lower z boundary average {value}° to it against the 32.7° of unbiased 3D motion — crop the z range or exclude those tracks."),
    "tracking.duration_bias" => (
        short = "Speed depends on track length",
        long  = "Per-track speed correlates with track duration (ρ = {value}) — fast cells leave the volume sooner and their tracks break more often, so compare tracks of similar length rather than dropping short ones."),
    "tracking.duplicate_tracks" => (
        short = "{count} track pair(s) look like one cell",
        long  = "Two tracks stay closer than one cell is wide, often one cell in pieces. Check them in the viewer: Edit, Tracks, Next."),

    # manual track correction (track_correction_qc_findings)
    "correction.large_share_edited" => (
        short = "{pct}% of cells hand-corrected",
        long  = "This much correction points at the tracking parameters — revisit those and re-track instead."),
    "correction.short_tracks" => (
        short = "{count} track(s) below {min} timepoints",
        long  = "Splitting left tracks shorter than tracking's own minimum — join them or remove them."),

    # downstream staleness after a correction (correction_staleness.jl / P3 Decision 5). ONE finding
    # per report; the affected artefact list rides in `detail.artefacts` so the cockpit can render it
    # inline. The `long` names the classes rather than each file — a per-artefact wording would balloon
    # to N lines for a big cohort and the useful information is "which tasks to re-run", not a path list.
    "correction.stale_artefacts" => (
        short = "{n} downstream artefact(s) now predate this correction",
        long  = "A {scope} correction changed the row set — re-run the affected tasks (tracking, clustering, gating rebuild, spatial graph) to refresh; the report file lists each artefact."),

    # clustering (cluster_qc_findings)
    "clustering.single_cluster" => (
        short = "Only one cluster found",
        long  = "Resolution too low or features don't separate populations — raise resolution or add features and re-run."),
    "clustering.image_one_cluster" => (
        short = "All {unit} fell into one cluster",
        long  = "This image separated from the cohort — check it's the same acquisition and normalisation, then re-run."),
    "clustering.dominant_cluster" => (
        short = "One cluster holds {pct}% of {unit}",
        long  = "The image can be this uniform, or a rare group is hidden in it: compare a run that gives more clusters."),

    # segmentation shape (seg_object_qc_findings, qc/segment.jl) — TASK_DISCOVERY_PLAN P4. Info
    # level, and every one points BACK a step: the `long` names the Cleanup step to check before the
    # segmenter's own params get tuned, because tuning a segmenter on noisy input is the trap these
    # guard against. Grounded in the lab's record, never in one dataset: noise and uneven
    # signal split cells and a minimum size only prunes the fragments (SEG_QUALITY_PLAN Phase 1);
    # temporal smoothing is what captured the cells on intravital data (docs/PROVENANCE.md);
    # smoothing blurs edges, and a leak between channels adds shared signal (AF correction).
    "seg.diameter_mismatch" => (
        short = "Cells measure ~{median} µm, Diameter is {given} µm",
        long  = "Set the Diameter near the cells' size and re-run, unless the cells really are split or merged — then check Cleanup first."),
    "seg.fragmented" => (
        short = "Many objects far smaller than the rest",
        long  = "Check Cleanup (smoothing, AF correction) before changing the diameter — fragments usually come from noisy or uneven signal, and a minimum size only hides them."),
    "seg.merged" => (
        short = "{pct}% of objects far larger than the rest",
        long  = "Check Cleanup (AF correction, a lighter smoothing) before changing the diameter — merged cells usually mean shared background or blurred edges joining neighbours."),
    # 3D judges sizes against the given Diameter, not the population (qc/segment.jl) — same codes
    "seg.fragmented_3d" => (      # emitted under code `seg.fragmented`
        short = "Objects far smaller than the cell diameter",
        long  = "Check Cleanup (smoothing, AF correction) before changing the diameter — fragments usually come from noisy or uneven signal, and a minimum size only hides them. Also try a lower Z-stitch threshold: too high slices cells across planes."),
    "seg.merged_3d" => (          # emitted under code `seg.merged`
        short = "{pct}% of objects far larger than the cell diameter",
        long  = "Check Cleanup (AF correction, a lighter smoothing) before changing the diameter — merged cells usually mean shared background or blurred edges joining neighbours. Also try a higher Z-stitch threshold: too low chains cells across planes."),
    "seg.seam_cuts" => (
        short = "Cells look cut at tile seams",
        long  = "Set Tile overlap to Auto and Seam stitch threshold above 0, or a larger Tile size, then re-run."),
    "seg.nuclei_unmatched" => (
        short = "Only {pct}% of cells kept a nucleus",
        long  = "Check the nucleus channel and the match threshold, then re-run — unmatched nuclei are dropped, so nucleus measures are missing for the other cells."),
    "seg.nuclei_fill_cells" => (
        short = "Nuclei are as large as their cells ({pct}%)",
        long  = "Check the cell and nucleus channels aren't swapped, then re-run — the nucleus model looks to have segmented whole cells."),
    "seg.counts_unstable" => (
        short = "Cell count jumps between frames",
        long  = "Check Cleanup → Smoothing with a temporal window before tuning this step — counts that jump between frames usually mean noise that changes from frame to frame."),

    # label import (segment/import_labels.jl): nucleus ids kept as given that do not name their cells.
    "segment.import_ids_unpaired" => (
        short = "Nucleus ids don't match their cells",
        long  = "Re-run Import labels with Match nucleus ids on — as imported, nucleus measures land on the wrong cells."),

    # skeleton branching (segment/branching.jl). These predated the catalog and were inlined at the
    # call site with the four-argument form; moved here so the wording is reviewable with the rest.
    "branching.no_branches" => (
        short = "No branches found",
        long  = "Lower the pre-dilation or check the segmentation, then re-run."),
    "branching.aniso_grid_large" => (
        short = "Orientation grid is large",
        long  = "Raise the grid spacing — the stored field costs 1/box², so doubling it saves about 4x."),
    "branching.uncalibrated" => (
        short = "Image has no pixel size",
        long  = "Set the pixel size, or read the µm scale settings as pixels — 1 µm/px was assumed."),

    # AF correction (af_qc_findings). The only finding this task has: the correction itself has no free
    # parameter left to land behaviourally wrong, so the one objective signal is about the INPUT.
    "af.saturated_input@widefield" => (
        short = "Channel {channel} saturated",
        long  = "Input pixels are clipped at the top of the range, so their true value is already lost — shorten the exposure or lower the camera gain and reacquire."),
    "af.saturated_input" => (
        short = "Channel {channel} saturated",
        long  = "Input voxels are clipped at the top of the range, so their true value is already lost — lower the gain or laser power and reacquire."),
    # the same at an 8-bit export's ceiling (`export_ceiling_channels`): not necessarily the detector's
    "af.saturated_input_export" => (
        short = "Channel {channel} saturated",
        long  = "Input voxels sit at the ceiling of what looks like a rescaled 8-bit export, so their true value is lost — judge detector clipping on the original acquisition file."),
    "af.bleedthrough" => (
        short = "Channel {channel} carries {value} bleedthrough",
        long  = "The correction subtracted it, but a leak is a filter-set property — check the emission filters if it differs across a set acquired the same way."),

    # smoothing (_smooth_qc_findings). Both findings are about the STEP rather than
    # the input: it always "succeeds", it just may have overshot the dtype or bought nothing.
    "smooth.gain_clipped" => (
        short = "Dynamic-range gain clipped {value} voxels",
        long  = "Turn 'Restore dynamic range' off and re-run — the bright end of every smoothed channel is flat."),
    # smooth_gain_findings, at measure time
    "measure.smooth_gain_unknown" => (
        short = "Intensities may not compare between images",
        long  = "This image, or one it was made from, may have been smoothed before the brightness factor was recorded. Re-run Smoothing, the steps after it and this one, or measure the unsmoothed version."),
    "smooth.no_effect" => (
        short = "Smoothing filled few empty pixels",
        long  = "Either the input had few, so it was not photon-limited and smoothing mostly blurred it, or it is too sparse for these settings — compare it with the unsmoothed version."),

    # denoise (SUPPORT) — the input is what matters, since a shot-noise denoiser can't help what it
    # can't see. When ALL selected channels are saturated the task errors before writing anything;
    # when only some are, the run continues on the rest and this finding records the drop.
    "denoise.channel_saturated" => (
        short = "{value} channel(s) skipped — saturated at import",
        long  = "SUPPORT is a shot-noise denoiser; on channels whose noise floor is tiny relative to signal there is nothing to remove. Uncheck them, or re-acquire at lower gain."),
    # every skipped channel at an 8-bit export's ceiling (`export_ceiling_channels`): no gain advice
    "denoise.channel_saturated_export" => (
        short = "{value} channel(s) skipped — saturated at import",
        long  = "Uncheck them — they top out at the ceiling of what looks like a rescaled 8-bit export; judge detector clipping on the original acquisition file."),

    # denoise training (_support_train_qc_findings). One check — same as opticalFlow.train's
    # "loss did not decrease" — because until inference runs the loss is the only signal.
    "denoise.loss_flat" => (
        short = "Loss did not decrease",
        long  = "Check the channel is photon-limited (not saturated) and has real signal, then retrain."),

    # denoise collapse (_denoise_qc_findings, pooled runs only). Within-run cohort comparison: the
    # weakest channel's post-network dynamic range is <½ the median of the others. Signature seen
    # on x4E5HU CD169-Kat 2026-09-07 — a low-SNR channel treated as noise by the pooled prior.
    "denoise.channel_collapsed" => (
        short = "Channel {channel} range collapsed ({value}× vs cohort)",
        long  = "Retrain with Training mode = Per channel so this channel gets its own model."),

    # OME-TIFF export (_export_qc_findings). The write always "succeeds", so the only objective
    # signal is whether the CALIBRATION came out with it — which is the entire point of the task.
    "export.no_z_calibration" => (
        short = "Export has no Z pixel size",
        long  = "Set the Z spacing in the image metadata and export again — Imaris will otherwise ask for it or guess."),
    "export.no_xy_calibration" => (
        short = "Export has no XY pixel size",
        long  = "Set the pixel size in the image metadata and export again — the scale bar will be wrong without it."),

    # output geometry (qc_canvas_expansion)
    "output.canvas_expansion" => (
        short = "Output canvas grew +{pct}% in XY",
        long  = "Larger than a clean correction — check the output and re-run this step if it looks wrong."),

    # drift correction (_drift_qc_findings). `drift.unreliable` is the primary one: it is measured
    # from the registration disagreeing with ITSELF, so unlike the other two it does not depend on
    # what the drift happens to look like. See correction_utils.drift_residuals.
    "drift.unreliable" => (
        short = "Frames did not register ({value} px disagreement)",
        long  = "Pick a structural reference channel and re-run — nothing downstream of this store is aligned."),
    "drift.motion_smoothed" => (
        short = "Fast motion left in the movie ({value} px)",
        long  = "It was measured, then smoothed out of the shifts — lower Trajectory smoothing (0 = off) and re-run if the sample moves back and forth, such as with breathing."),
    "drift.jump" => (
        short = "Drift jumped sharply at T={value}",
        long  = "The reference channel likely lost tracking — re-run drift with a clearer/structural channel."),
    "drift.unregistered_frames" => (
        short = "{value} frame(s) could not be registered",
        long  = "Their position was predicted from neighbours — check those timepoints before measuring on them."),
    "drift.rotation.capped" => (
        short = "{value} frame(s) rotated past the cap",
        long  = "They turned further from the first frame than Max rotation allows, so their shift and rotation came from neighbours — check whether the stage really rotated that much, or a moving object dominates the reference channel."),

    # flow-based per-pixel registration (cleanupImages.flowRegister). Fires when the dense-flow
    # aligner is chronically saturating its per-pixel clamp — either the sample is deforming more
    # than dense flow can capture in the current configuration (raise the clamp or the pyramid
    # levels), or the reference channel isn't the structured one (pick a brighter one).
    "flow_register.high_shifts" => (
        short = "Flow saturated the clamp on {value} of frames",
        long  = "Many frames' flow field hit the maxShiftPx clamp — either raise the clamp or the pyramid levels, or pick a structured reference channel."),

    # staining-cycle registration (editImages.register `_register_qc_findings`): per cycle, against
    # the reference cycle, on its tissue. `{value}` = the cycle's position in the selection.
    "register.misaligned" => (
        short = "Cycle {value} misaligned",
        long  = "Its residual offset is over half a nucleus — check that cycle in the viewer against the reference's alignment channel."),
    "register.tissue_not_covered" => (
        short = "Cycle {value} misses tissue",
        long  = "Its scan does not reach part of the reference's tissue; those cells read 0 in its markers — exclude them or rescan."),
    "register.tissue_lost" => (
        short = "Tissue lost by cycle {value}",
        long  = "Part of the section is gone in that cycle (lifted or torn); those cells read 0 in its markers — exclude them."),

    # lens query (clustRegions.lensQuery `lens_query_qc_findings`)
    "lensQuery.average_mix" => (
        short = "Lens holds the tissue's average mix",
        long  = "Pin the lens on a more distinct spot; this score map is weak everywhere."),
    "lensQuery.mixed_lens" => (
        short = "Lens covers more than one kind of tissue",
        long  = "Make it smaller or move it onto one tissue; it now matches the boundary between them."),

    # split into tissues (editImages.splitTissues `split_tissues_qc_findings`)
    "editImages.split_no_tissue" => (
        short = "No tissue found",
        long  = "Lower the threshold, or pick the channels that mark tissue, and preview again."),
    "editImages.split_whole_slide" => (
        short = "One tissue covers most of the image",
        long  = "If the preview shows glass inside it, pick the channels that mark tissue or raise the threshold; a cropped section can fill the image."),

    # cell contacts (spatialAnalysis.cellContacts / contactsMeshes): one column set per target, so a
    # target that resolved no cells is skipped rather than failing the run. Its refs go in `detail`.
    # per-cell autofluorescence correction (segment.afCells `af_cells_qc_findings`)
    "afcells.nothing_to_correct" => (
        short = "No channels corrected",
        long  = "No dye carries 3 or more markers — check the channel grouping, or the panel has too few cycles."),
    "afcells.little_removed" => (
        short = "Markers on one dye still move together",
        long  = "The grouping may not match the dyes — check the acquisition record or set the channel order."),
    "update.other_cells_changed" => (
        short = "Cells you did not edit were measured differently",
        long  = "The image or the measure settings changed since the last measure — check them in the task log."),

    "contact.no_cells" => (
        short = "No A cells",
        long  = "Population A resolved no cells — check its gate, or pick another population."),
    "contact.no_target_cells" => (
        short = "A contact target has no cells",
        long  = "No contacts were measured for it, and an earlier run's are emptied — check that population's gate, or pick another target."),

    # region edge (spatialAnalysis.regionEdge `region_edge_qc_findings`)
    "regionEdge.no_boundary" => (
        short = "No region edge in view",
        long  = "The region fills the whole image, so no distance could be measured."),
    "regionEdge.scattered" => (
        short = "Region is scattered, not one area",
        long  = "Most of its cells, in some frame, sit in pieces of under 10 cells; raise the radius, or use Cell contacts instead."),

    # proximity profile from a region edge (spatialAnalysis.proximityProfile `proximity_edge_findings`)
    "proximity.no_edge_distance" => (
        short = "No counted cell is in a band",
        long  = "Raise the maximum distances, or run Distance to region edge on the counted populations' segmentation."),
    # proximityProfile density per band (`proximity_band_areas`): why a run reports share only
    "proximity.band_area_noShape" => (
        short = "No density: edge run has no saved shape",
        long  = "Re-run Distance to region edge (and the tissue outline) to save its shape."),
    "proximity.band_area_notTissue" => (
        short = "No density: outline is not the tissue",
        long  = "Pick a Distance to region edge run on all cells as the tissue outline."),
    "proximity.band_area_severalOutlines" => (
        short = "No density: more than one outline fits",
        long  = "Segmentations share this outline's name — run it under a name of its own on one of them."),
    "proximity.band_area_oldOutline" => (
        short = "No density: edge run is from an older version",
        long  = "It may count the padding of a drift-corrected movie as image — re-run Distance to region edge."),
    "proximity.band_area_extent" => (
        short = "No density: image size unknown",
        long  = "Re-run Distance to region edge with the image available."),
    "proximity.band_area_axes" => (
        short = "No density: tissue outline is 2D vs 3D",
        long  = "Pick a tissue outline from the same segmentation."),
    "proximity.band_area_frames" => (
        short = "No density: tissue outline misses frames",
        long  = "Run the tissue outline on this movie, or use Area in the image."),

    # neighbour graph (spatialAnalysis.cellNeighbours `_neighbours_qc_findings`): mean degree under
    # SPARSE_GRAPH_MEAN_DEGREE — composition vectors too coarse for region clustering, too few contacts
    # per cell for interaction stats. Re-judged on the graph's consumers (clustRegions, neighbourStats).
    "spatial.sparse_graph" => (
        short = "Very sparse neighbour graph",
        long  = "Cells average {value} neighbours — raise the radius above the cell spacing, or k on a kNN graph."),

    # the stratified null (stratified_null.jl `_stratified_null_findings`): many shuffled cells sit in
    # strata holding one label only, so the shuffle barely moves anything. Share in the detail.
    "spatial.thin_strata" => (
        short = "Strata too thin to shuffle",
        long  = "Widen the bin width so each band holds cells of several populations, or pick a coarser column."),

    # cohort comparison (qc_cohort.jl `_cohort_finding`)
    "cohort.outlier" => (
        short = "{metric} is a cohort outlier",
        long  = "This image's {metric} ({value}) is far {dir} the set median ({median}) — check this image before trusting the run."),
    # a categorical setting the set doesn't agree on (qc_cohort.jl `_cohort_minority`)
    "cohort.mixed" => (
        short = "{metric} differs from the set",
        long  = "This image has {metric} {value}, unlike most of the set — measures aren't comparable across it. Re-run with one setting for every image."),
    # measured by an older definition than the rest of the set (qc_cohort.jl `COHORT_METRIC_VERSIONS`)
    "cohort.stale" => (
        short = "Measured by an older version",
        long  = "This image has {metric} {value}, older than the rest of the set, so its numbers can't be compared with the rest and were left out. Re-run this step on it, after the steps it reads."),

    # gating across a set's images (qc_gating.jl `gating_qc_findings`)
    "gating.missing_column" => (
        short = "Gate reads {column}, which this image lacks",
        long  = "{n} population(s) are empty here because of it — re-measure this image, or redraw the gate on a column it has."),
    "gating.empty_pop" => (
        short = "{pop} is empty here, not on other images",
        long  = "Check its gate fits this image's data (a copied gate can miss a shifted population); ignore if the cells are truly absent."),
    "gating.pct_outlier" => (
        short = "{pop} is {value}% of its parent",
        long  = "Far {dir} the set median ({median}%) — check its gate fits this image's data; ignore if the difference is real."),

    # between-group stats on a summary plot (stats.jl `stats_qc_findings`) — ride the plot's
    # `comparisons`, never a sidecar
    "stats.cells_as_replicates" => (
        short = "Test counts each cell or track as a replicate",
        long  = "Set Datapoint to image — cells from one image aren't independent samples."),
    "stats.not_paired" => (
        short = "Unpaired — the dots don't pair",
        long  = "Paired needs one dot per image in each group: set Datapoint to image."),
    "stats.partly_paired" => (
        short = "Paired on {n} of {total} units",
        long  = "Images or replicates missing a compared group are left out of the paired test."),
    "stats.few_replicates" => (
        short = "n = {n} — a rank test can't go below p = {p}",
        long  = "Add images, or report the comparison as descriptive."),
    "stats.few_replicates_pairs" => (
        short = "n = {n} — no bracket on this group can go below p = {p}",
        long  = "Add images to the smallest groups — the overall test can still be significant, but these pairs can't after the Bonferroni correction."),

    # claim checks (claim_checks.jl). `short` is the fact, one line, naming the images ({imgs}: up to
    # three by name, else a count); `long` is what to do. The claim entry is a list of these.
    # S0: can the record say what was done?
    "claim.image_excluded" => (
        short = "Excluded from the set: {imgs}",
        long  = "Include them, or say in the claim why they are left out."),
    "claim.no_data" => (
        short = "No {pop} data on {imgs}",
        long  = "Run the missing step on them, or narrow the claim's scope."),
    "claim.unit_blank" => (
        short = "{attr} blank on {imgs}",
        long  = "Fill in {attr}, or those images can't be counted as replicates."),
    "claim.group_blank" => (
        short = "{attr} blank on {imgs}",
        long  = "Fill in {attr}, or those images are in no compared group."),
    "claim.params_not_recorded" => (
        short = "Processing params not on record: {what}",
        long  = "Re-run the step to record them, or note how it was done — otherwise whether all images were processed alike can't be checked."),
    "claim.params_last_run_only" => (
        short = "Params only in the last-requested settings: {what}",
        long  = "They may be from a run that failed, and a later run under another name overwrites them — re-run under this name to record them."),
    "claim.params_outcome_unrecorded" => (
        short = "Params last requested, outcome not recorded: {what}",
        long  = "The run log has no finished run for them, so they may be from a run that failed — re-run under this name to record them."),
    "claim.seg_qc" => (
        short = "Segmentation QC flagged {imgs}",
        long  = "Open those images and check the cells before reading the claim — a segmentation that is off the same way on every image still passes the sameness checks."),
    "claim.dims_not_recorded" => (
        short = "Track dimensions (2D/3D) not on record for {pop} on {imgs}",
        long  = "Re-run track measures with dims set, or 2D and 3D speeds can't be told apart."),
    # S1: was everything compared treated the same?
    "claim.differs_across_images" => (
        short = "{variable} differs across images for {pop}",
        long  = "Re-run the odd images with matching settings, or restrict the claim to the matching ones."),
    "claim.gate_differs" => (
        short = "{variable} differs across images for {pop}",
        long  = "Gates were drawn per image — check they select the same cells on each, or apply one gate to all."),
    "claim.within_tolerance" => (
        short = "{variable} differs slightly across images",
        long  = "Within tolerance — no action needed."),
    "claim.differs_between_groups" => (
        short = "{variable} differs between the groups on {imgs}",
        long  = "Match the setting for both groups, or restrict the claim to the images where they match."),
    "claim.dims_differ" => (
        short = "{variable} differs between the groups on {imgs}",
        long  = "Measure every compared population in 2D, or every one in 3D — otherwise their areas and speeds are in different units."),
    "claim.not_compared" => (
        short = "{n} settings recorded for one population only — not compared",
        long  = "Record them for both groups, or whether the groups match there is unknown."),
    # S2: is the claim built the way the field expects?
    "claim.no_unit" => (
        short = "No replicate named",
        long  = "Name the attribute(s) that identify one replicate (e.g. Mouse) — a pooled test counts every cell or track as independent."),
    "claim.few_units" => (
        short = "{attr}: n = {n} — a rank test can't go below p = {p}",
        long  = "Add replicates, or report the comparison as descriptive."),
    "claim.unit_count" => (
        short = "{attr}: n = {n}",
        long  = "Report n as the number of replicates, not cells or tracks."),
    "claim.partly_paired" => (
        short = "{n} of {n_all} replicates ({attr}) hold every group",
        long  = "A paired test uses only those {n}; image the rest in every group, or report them as descriptive."),
    "claim.images_per_unit" => (
        short = "{n_images} images from {n} replicates ({attr})",
        long  = "Summarise per replicate before testing — a test per image counts some replicates more than once."),
    "claim.uncalibrated" => (
        short = "{measure} not calibrated on {imgs}",
        long  = "Fix the image metadata, then re-measure — the measure is in pixels or frames there."),
    "claim.group_confounded" => (
        short = "{group} is confounded with {attr}",
        long  = "Each {attr} holds one {group} only, so a difference may come from {attr} — report it as descriptive, or add {attr}s that hold both."),
    "claim.design_exploratory" => (
        short = "The set is exploratory",
        long  = "Report this as a first look, or set up a design for the set (the Design check)."),
    "claim.design_unconfirmed" => (
        short = "The set's design is not confirmed",
        long  = "Confirm it (the Design check), so the groups and replicates the claim rests on are on record."),
    "claim.design_group_differs" => (
        short = "Compares {group}; the design compares {design}",
        long  = "Allowed, and noted: say why the claim groups otherwise than the design."),
    "claim.design_unit_differs" => (
        short = "Replicate {attr}; the design's is {design}",
        long  = "Allowed, and noted: say why the claim counts otherwise than the design."),
    "claim.lead_same_replicates" => (
        short = "Found and checked on {which}",
        long  = "Test it on new {unit}."),
    "claim.confounded" => (
        short = "{variable} splits the compared groups",
        long  = "Match it before comparing — every value of one group differs from every value of the other."),
    # test-acquisition check over a set (acq_check.jl): `short` the problem, `long` what to change at
    # the next acquisition; a `.data` entry's `long` is what it means for analysing these movies (the
    # action on final data). A finding with no `.data` entry has a `long` that holds at either stage.
    "acq.not_measured" => (
        short = "{n} {item}{s} not measured yet",
        long  = "Measure them so the check can read their photons and channels."),
    "acq.channels_unnamed" => (
        short = "Channels not named",
        long  = "Name them so designs can be told apart."),
    "acq.channel_missing" => (
        short = "{what}: no channel {variable}",
        long  = "Pick its channel again in the plan."),
    "acq.not_in_plan" => (
        short = "{n} {item}{s} not in any plan design",
        long  = "Add their channel names to the plan as a design."),
    "acq.settings_differ" => (
        short = "Different {variable} between {items}",
        long  = "Use one {variable} for every {item} you compare."),
    "acq.settings_differ.data" => (
        short = "Intensities differ by setting",
        long  = "Compare intensities only between {items} with the same {variable}; check detection in each group."),
    "acq.settings_within_design" => (
        short = "Different {variable} within one design ({what})",
        long  = "Use one {variable} for every {item} of a design — they are compared directly."),
    "acq.settings_within_design.data" => (
        short = "Intensities differ by setting",
        long  = "Compare intensities only between {items} with the same {variable}; check detection in each group."),
    "acq.settings_by_design" => (
        short = "Different {variable} between the label designs",
        long  = "Expected with different dyes — compare within each design."),
    "acq.settings_by_design.data" => (
        short = "Comparison stays within each design",
        long  = "Each design holds every compared object, so the difference doesn't enter the comparison."),
    "acq.settings_by_design_cross" => (
        short = "Different {variable} between the label designs",
        long  = "Put every compared object in each design, or compare within one."),
    "acq.settings_by_design_cross.data" => (
        short = "Designs differ in setting",
        long  = "Compare objects within each design; across designs compare behaviour, not intensity."),
    "acq.brightz_ramp_unused" => (
        short = "Bright Z off — the saved ramp wasn't applied ({n} {item}{s})",
        long  = "Turn Bright Z on, or check after segmentation whether cells dim with depth."),
    "acq.brightz_ramp_unused_image" => (
        short = "Bright Z off — the saved ramp ({what}) wasn't applied",
        long  = "Turn Bright Z on, or check after segmentation whether cells dim with depth."),
    "acq.brightz_ramp_unused.data" => (
        short = "Deep cells may be dimmer",
        long  = "Check after segmentation whether cells dim with depth — deep cells may be missed."),
    "acq.brightz_off" => (
        short = "Bright Z off, no ramp saved ({n} {item}{s})",
        long  = "Check after segmentation whether cells dim with depth."),
    "acq.gain_high" => (
        short = "Bright objects come within {value}× of the detector range (~{n} photons)",
        long  = "Lower the detector gain and collect more light — power, dwell or averaging."),
    "acq.gain_high.data" => (
        short = "Bright cells may be clipped",
        long  = "Check bright cells for clipping, and don't compare intensities of clipped cells."),
    "acq.few_photons" => (
        short = "{what} carries ~{value} photons per voxel (SNR {snr})",
        long  = "Collect more light: laser power, dwell or line averaging."),
    "acq.few_photons.data" => (
        short = "Noisy segmentation",
        long  = "Denoise before segmenting, and check detection by eye."),
    "acq.balance" => (
        short = "{what} has fewer photons than {variable} (SNR {value} vs {snr})",
        long  = "Brighter label for {what}, or more light overall."),
    "acq.balance.data" => (
        short = "Detection differs by object",
        long  = "Compare detection per object before comparing behaviour."),
    "acq.shares_object" => (
        short = "{what} share more structure than the {item}'s other channels in {n} {item}{s} (r up to {value}, others ~{base})",
        long  = "Separate the two channels: a narrower filter, or another dye for one of them."),
    "acq.shares_object_image" => (
        short = "{what} share more structure than the {item}'s other channels (r {value}, others ~{base})",
        long  = "Separate the two channels: a narrower filter, or another dye for one of them."),
    "acq.shares_object.data" => (
        short = "Identity at risk",
        long  = "Correct bleed-through before gating — cells of one object can read as the other."),
    "acq.shares_reference" => (
        short = "{what} share more structure than the {item}'s other channels in {n} {item}{s} (r up to {value}, others ~{base})",
        long  = "Keep recording the reference channel."),
    "acq.shares_reference_image" => (
        short = "{what} share more structure than the {item}'s other channels (r {value}, others ~{base})",
        long  = "Keep recording the reference channel."),
    "acq.shares_reference.data" => (
        short = "Label and reference share structure",
        long  = "Compare each object's label-to-reference ratio before excluding any — the label may spill into the reference."),
    "acq.shares_all" => (
        short = "Every channel shares structure in {n} {item}{s} (r ~{value})",
        long  = "A leak can't be told from shared tissue here — image a single-label or unlabelled control."),
    "acq.shares_no_baseline" => (
        short = "Too few channels to judge shared structure ({n} {item}{s})",
        long  = "Add an empty or autofluorescence channel as a reference — to the plan, or at the next acquisition."),
    "acq.dim_movie" => (
        short = "{what} dimmer than in the set's other {items} (~{value} vs ~{typical} photons)",
        long  = "Check focus, depth and laser power on this {item}."),
    "acq.dim_movie.data" => (
        short = "Detection may be lower here",
        long  = "Check detection in this {item} before pooling it with the others."),
    "acq.undersampled_xy" => (
        short = "Pixels coarser than the optics resolve ({n} {item}{s}, up to {value}×)",
        long  = "Fine for cells; zoom in if the plan needs small structures such as beads or dendrites."),
    "acq.undersampled_xy.data" => (
        short = "Small structures may be lost",
        long  = "Cells are sampled well enough; objects only a few pixels wide may be missed or merged."),
    "acq.oversampled_xy" => (
        short = "Pixels finer than the optics resolve ({n} {item}{s}, {value}× finer)",
        long  = "Zoom out: the same detail with less light per cell and faster frames."),
    "acq.oversampled_xy.data" => (
        short = "No effect on the analysis",
        long  = "The detail is fully sampled; nothing changes in the analysis."),
    "acq.undersampled_z" => (
        short = "Z-step coarser than the optical section ({n} {item}{s}, up to {value}×)",
        long  = "Objects thinner than the step can fall between planes — use a smaller step if the plan needs them."),
    "acq.undersampled_z.data" => (
        short = "Thin objects may fall between planes",
        long  = "Check by eye that small objects appear in the stack before counting them."),
    "acq.pinhole_differs" => (
        short = "Channels set to different pinholes ({what} AU)",
        long  = "Set every channel to the same Airy units, so each shows the same optical section."),
    "acq.pinhole_differs.data" => (
        short = "Channels show different sections",
        long  = "A channel with the wider pinhole collects more out-of-focus light — compare overlap between channels with care."),
    # widefield (camera) variants of the advice that names a laser or a detector HV — chosen by
    # `qc_technology_key` when the set's settings say widefield (docs/todo/MICROSCOPE_PROFILES_PLAN.md)
    "acq.gain_high@widefield" => (
        short = "Bright objects come within {value}× of the camera range (~{n} photons)",
        long  = "Shorten the exposure or lower the camera gain."),
    "acq.few_photons@widefield" => (
        short = "{what} carries ~{value} photons per pixel (SNR {snr})",
        long  = "Collect more light: longer exposure, a brighter lamp step, or binning."),
    "acq.dim_movie@widefield" => (
        short = "{what} dimmer than in the set's other {items} (~{value} vs ~{typical} photons)",
        long  = "Check focus, exposure and lamp intensity on this {item}."),
    # the acquisition check's verdict (`acq_verdict`): one step per warning code, `acq.step.<code>` at a test
    # acquisition and its `.data` entry on final data (none = no step at that stage). `short` is the step as
    # a clause the verdict joins with others ("denoise OT-I; check …"), `long` the same step alone. `{whats}`
    # lists every finding's `what` ("OT-I, P14 and gBT"). `acq.step.none` is the verdict with no step.
    "acq.step.none" => (short = "ready to acquire as planned", long = "Ready to acquire as planned."),
    "acq.step.none.data" => (short = "analyse as planned", long = "Analyse as planned."),
    "acq.step.not_measured" => (short = "measure the remaining {items}", long = "Measure the remaining {items}."),
    "acq.step.not_measured.data" => (short = "measure the remaining {items}", long = "Measure the remaining {items}."),
    "acq.step.channels_unnamed" => (short = "name the channels", long = "Name the channels."),
    "acq.step.channels_unnamed.data" => (short = "name the channels", long = "Name the channels."),
    "acq.step.few_photons" => (short = "collect more light for {whats}", long = "Collect more light for {whats}."),
    "acq.step.few_photons.data" => (short = "denoise {whats}", long = "Denoise {whats}."),
    "acq.step.gain_high" => (short = "lower the detector gain", long = "Lower the detector gain."),
    "acq.step.gain_high.data" => (short = "check bright cells for clipping", long = "Check bright cells for clipping."),
    "acq.step.shares_object" => (short = "separate the {whats} channels", long = "Separate the {whats} channels."),
    "acq.step.shares_object.data" => (short = "correct bleed-through between {whats}", long = "Correct bleed-through between {whats}."),
    "acq.step.balance" => (short = "brighten {whats}", long = "Brighten {whats}."),
    "acq.step.balance.data" => (short = "check detection per object", long = "Check detection per object."),
    "acq.step.settings_within_design" => (short = "use one {variable} per design", long = "Use one {variable} per design."),
    "acq.step.settings_differ" => (short = "use one {variable} for every compared {item}", long = "Use one {variable} for every compared {item}."),
    "acq.step.settings_by_design_cross" => (short = "put every compared object in each design", long = "Put every compared object in each design."),
    "acq.step.settings_by_design_cross.data" => (short = "compare within each design", long = "Compare within each design."),
    "acq.step.brightz_ramp_unused" => (short = "turn Bright Z on", long = "Turn Bright Z on."),
    "acq.step.brightz_ramp_unused.data" => (short = "check whether cells dim with depth", long = "Check whether cells dim with depth."),
    "acq.step.gain_high@widefield" => (short = "shorten the exposure or lower the camera gain", long = "Shorten the exposure or lower the camera gain."),
    "acq.step.few_photons@widefield" => (short = "collect more light for {whats}: longer exposure, a brighter lamp step, or binning",
                                         long = "Collect more light for {whats}: longer exposure, a brighter lamp step, or binning."),
    # what the acquisition check's findings (and its model review) are about: `short` the heading
    "acq.cat.movies" => (short = "Images and channels", long = "Which images the check could read, and which channel holds each object."),
    "acq.cat.settings" => (short = "Settings", long = "Whether images compared with each other were acquired the same way."),
    "acq.cat.sampling" => (short = "Sampling", long = "Whether the pixel size, z-step and pinhole match what the objective resolves."),
    "acq.cat.depth" => (short = "Depth", long = "Whether signal was compensated for depth."),
    "acq.cat.photons" => (short = "Photons", long = "How much light the objects carry, against the detector's range — noise and range in one."),
    "acq.cat.balance" => (short = "Balance", long = "Whether the plan's objects are similarly bright."),
    "acq.cat.shared" => (short = "Shared structure", long = "Whether one channel shows another's structure — bleed-through or autofluorescence."),
    "acq.cat.fading" => (short = "Fading", long = "Signal lost over time or over the session, per channel."),
    "acq.cat.other" => (short = "Other", long = "Anything else in these images that bears on the plan."),
    # what the claim checks (and the model review) are about: `short` the heading, `long` what it covers
    "claim.cat.images" => (
        short = "Images",
        long  = "Which images the claim runs on, and whether each can be counted."),
    "claim.cat.record" => (
        short = "Processing record",
        long  = "Whether the record says how each image was preprocessed, segmented and tracked."),
    "claim.cat.sameness" => (
        short = "Same processing",
        long  = "Whether everything compared was processed the same way."),
    "claim.cat.replicates" => (
        short = "Replicates",
        long  = "How many independent samples there are, and what a test on them can show."),
    "claim.cat.units" => (
        short = "Units",
        long  = "Whether the measure is in physical units on every image."),
    "claim.cat.data" => (
        short = "The data",
        long  = "The measured values themselves — read only through segmentation QC, which misses subtle faults."),
    "claim.cat.other" => (
        short = "Other",
        long  = "Anything else in the record that bears on the claim."),
    # claim checks that found nothing: the fact each confirms (`short`) and what it looked at (`long`)
    "claim.ok.S0.membership" => (
        short = "Every image in the set is included",
        long  = "Looks for images in the set that are excluded."),
    "claim.ok.S0.data" => (
        short = "Every image has data for each population",
        long  = "Looks for images with no measured data for a compared population."),
    "claim.ok.S0.segQc" => (
        short = "No segmentation QC flag — it misses subtle faults",
        long  = "Looks for segmentation QC findings (no cells, size off the Diameter, fragments, merges) on the images the claim runs on. Blur, debris counted as cells and wrong-but-plausible shapes raise none, so look at the cells too."),
    "claim.ok.S0.unit" => (
        short = "Replicate filled in on every image",
        long  = "Looks for images whose replicate attribute is blank."),
    "claim.ok.S0.params" => (
        short = "Processing params on record for every image",
        long  = "Looks for images whose preprocessing, segmentation or tracking settings weren't recorded."),
    "claim.ok.S0.dims" => (
        short = "Track dimensions (2D/3D) on record",
        long  = "Looks for tracks whose 2D/3D setting wasn't recorded."),
    "claim.ok.S1.acrossImages" => (
        short = "Same settings on every image",
        long  = "Compares interval, pixel size, preprocessing and processing params, and gates (parents included) across images."),
    "claim.ok.S1.betweenGroups" => (
        short = "Same settings for the compared groups",
        long  = "Compares the processing params of the compared groups, and whether an attribute such as the date splits them."),
    "claim.ok.S1.dims" => (
        short = "Compared populations measured alike (2D/3D)",
        long  = "Compares, image by image, whether the populations were measured in 2D or 3D."),
    "claim.ok.S2.unit" => (
        short = "Replicates counted",
        long  = "Counts the replicates and the lowest p a rank test can reach with them."),
    "claim.ok.S2.design" => (
        short = "Follows the set's design",
        long  = "Compares the claim's groups and replicate with the set's confirmed experiment design."),
    "claim.ok.S2.lead" => (
        short = "Not on the replicates of the lead it came from",
        long  = "Looks for replicates that the lead behind this claim was already found and checked on."),
    "claim.ok.S2.calibration" => (
        short = "Calibrated in physical units on every image",
        long  = "Looks for images whose pixel size or frame interval has no unit."),
)
