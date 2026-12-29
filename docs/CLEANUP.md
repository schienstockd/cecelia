# Cleanup steps — what each does beyond its Methods sentence

The **Cleanup** tasks (`app/src/tasks/cleanupImages/`) rewrite pixel values before segmentation. Each
task's `methodsText` says what a paper's Methods needs; this file holds the behaviour a methods audit
found that a reader of the numbers does not need but a user debugging a result might
(`docs/todo/METHODS_CODE_AUDIT_PLAN.md` → Decision 7). One section per audited step; the audit entries
under `docs/validation/runs/*-methods-audit-*.md` point here.

## AF correction (`cleanupImages.afCorrect`)

The method is the task's `methodsText` (`af_correct.json`). Below it:

- **Which channels.** Per corrected channel the form gives every other channel one role (competes / AF
  reference / unused). A saved chain in the older two-list shape that names a channel in both lists
  keeps it as the AF reference, and a corrected channel named among its own competitors is dropped
  from them (`af_combinations_for_python`). A channel the image does not have is left out by the form
  before the run, with the advisory "Channels not on every image left out" — or, when that would
  leave a picker empty (a corrected channel the image lacks), the form refuses the run; a run sent with it anyway
  (a saved chain, the REPL, an agent) stops and lists the channels the image has (`channel_index`).
  A channel the acquisition record marks as already autofluorescence-subtracted by the instrument
  (`afSubtracted`, e.g. PhenoCycler blank cycles) is not corrected; the run logs a `[WARN]` naming it (`drop_scanner_af_targets!`). The per-cell correction
  does not skip those channels ([`DATAMODEL.md`](DATAMODEL.md) → *Autofluorescence-corrected intensities*).
- **The global values are derived once per run**, over every channel that takes part in any
  combination, and shared by all combinations: one background per channel, one bleedthrough
  coefficient per ordered pair. A coefficient is applied only between a corrected channel and its own
  competitors. The coefficients and the reference levels are fitted on at most 2 million voxels,
  at the same positions in every channel and spread evenly over all timepoints
  and over the whole of each frame. The empty border around a drift-corrected frame is left out of the
  bleedthrough fit (rows and columns of a plane beyond the last non-zero voxel of both channels of a pair): counted
  in, it raised the fitted coefficient, on a synthetic scene from 0.053 to 0.071 at half the canvas.
  Zeros inside the image count, because a photon-counted background is mostly zeros.
- **"Different cell types" is read per receiving channel.** It picks the estimator for a leak INTO
  the corrected channel. A leak into a competitor that is not itself corrected in the run uses the
  default (total least squares).
- **When both directions of a pair fit**, the smaller coefficient is kept (a leak runs from the
  brighter channel into the dimmer).
- **AF reference fallbacks.** An image with no pixel size is smoothed as if it were 1 µm per pixel.
  The reference's level, noise and leak are read inside its image area, so without the border drift
  correction adds. Zeros inside that area count as its background: where few photons are counted, most of
  the background is 0. So a reference that is exactly 0 outside a tissue lying across the frame (a masked or
  clipped image) can still get a wrong threshold. If the MAD is zero, the standard deviation is used
  instead; a reference with no spread at all masks nothing.
- **Floating-point images** are corrected in their own units, with no upper limit and no rounding. The
  background histogram has one bin per count when the values are whole or reach 255, so the background is
  that of the same image as uint16; one bin per level when an integer image was rescaled (what the *Bit
  depth* step writes for float32); otherwise 256 bins over the channel's range, and four times finer until the
  darkest fifth of the voxels spans 16 of them, down to 65,536. If tissue fills over about three quarters of
  such an image, its background can read too high. Saturation is not reported for these images.
- **The result depends on detector gain**, which the `methodsText` states; the fix is #3220.

Pinned by `python/cecelia/tests/test_correction_utils.py` (the `Af*Test` classes) and
`app/test/suite/typed_params.jl` (the translator). Measured background and the alternatives tried:
[`docs/todo/AF_CORRECTION_AUDIT.md`](todo/AF_CORRECTION_AUDIT.md).

## Drift correction (`cleanupImages.driftCorrect`)

The method is the task's `methodsText` (`drift_correct.json`). Below it:

- **Fast back-and-forth motion mostly stays in the movie** at the default *Trajectory smoothing* (σ = 6): a
  sample that moves back and forth with a period under about 20 frames is measured and then smoothed out of the
  shifts. The consistency number is taken before this smoothing and stays low, so QC reports the motion
  smoothed away on its own (`smoothedAwayPx`, RMS) and warns above 2 px. For breathing at every frame or two,
  set smoothing to 0.
- **Multi-lag prefers a smooth trajectory, unless the measurements clearly say otherwise.** If its fit misses
  them by more than 0.25 px on average, it fits them again almost without that preference, and uses the second
  fit if it misses them by under half as much. That follows a sample that reverses every 2–3 frames; a movie
  whose measurements contradict each other keeps the smooth fit.
- **The smoothing σ is not a gaussian σ.** It sets a Savitzky–Golay window of 4σ + 1 frames, at least 5.
  At σ = 6 that suppresses noise about as much as a gaussian of σ = 3 frames. Each stretch between two
  jumps is smoothed on its own; one shorter than the window uses its own length (the largest odd number
  of frames), and one under 5 frames is not smoothed. A jump is a move above 3 pixels
  that also stands out from the movie's other moves (median + 6 robust SD). For the rigid estimator the
  shifts are smoothed and the angles are not. Runs from before the Savitzky–Golay smoother used a gaussian;
  the Methods report only lists their parameters.
- **No reference channel picked** → channel 0 is used, with a `[WARN]` in the run log. The Methods report
  then lists the step's parameters instead of the sentence.
- **Frames that could not be registered.** Multi-lag sets a pair aside when its correlation is under half
  the movie's median, and gives less weight to pairs that contradict the rest. A frame with no pair left is placed from its
  neighbours, or held at the nearest measured frame at either end. QC counts these frames. *Chain* has
  neither check: it believes every measurement, reports no such frames and has no consistency number.
- **Largest shift between two frames: half the image**, on each axis. The correlation is circular, so a
  larger one reads as a smaller one the other way. On a thin stack this includes Z: 4 planes allow 2.
- **Units are voxels.** Shifts are found to 1/100 voxel and placed at whole voxels. The jump and outlier
  thresholds count one Z step the same as one pixel.
- **Rigid** compares brightness directly (mean squares), so bleaching or a brightness change between the
  first frame and a later one affects the fit. A frame past the rotation limit is discarded: its shift and
  angle are interpolated between the nearest kept frames, or held at the end. The limit counts from the
  first frame, so a slow steady rotation reaches it and every later frame is held; raise *Max rotation* for
  such a movie. If every frame is past it, nothing is corrected. A stack needs at least 4 planes. All frames
  are resampled, the first one included.
- **Per Z-plane** corrects X and Y only. It stops on a 2D image and is ignored, with a `[WARN]`, for the
  rigid estimator. *Z-plane coupling* needs 3 planes or more, and below 0.5 it does almost nothing: at 0.3 a plane that is 10 pixels off
  moves by 0.08. The QC consistency number is taken after the coupling, so it includes what the coupling
  moved.
- **A last timepoint the microscope stopped mid-volume** (kept at import) is left out of the estimate and
  placed with the frame before it.

Pinned by `python/cecelia/tests/test_drift_*.py` and the *drift correction states what each setting ran*
testset in `app/test/suite/methods_report.jl`. Why the smoother is what it is:
[`docs/todo/DRIFT_JITTER_PLAN.md`](todo/DRIFT_JITTER_PLAN.md).

## Smoothing (`cleanupImages.smooth`)

The method is the task's `methodsText` (`smooth.json`). Below it:

- **Axes.** Space is X and Y only, in pixels, so the same σ covers a different distance at another pixel
  size. Nothing is ever averaged across Z. Spatial smoothing runs first, and the temporal statistic reads
  the smoothed frames.
- **Ends of the movie.** The first and last frame are repeated to fill the window. The median therefore
  returns them spatially smoothed only, noisier than the frames between. *Mean*, *Gated* and *Farneback*
  count the repeated frame again, so it weighs more there. An even window runs as one less (4 as 3, 2 as none).
- **Edges of the data.** At the image border the Gaussian mirrors the image. At the zero padding drift
  correction adds there is no such handling: the zeros are averaged in, so data within a few pixels of
  the padding is dimmed.
- **Restore dynamic range** multiplies by one factor for all smoothed channels: the mean 99.99th percentile
  of up to 24 sampled planes (inside the data area) before spatial smoothing over the same after it, never below 1. The temporal
  statistic isn't in the estimate. The factor differs per image. It is recorded on the store (`zarr_utils.write_intensity_gain`), passed on to
  every image made from it, and divided out when cells or branches are measured, so those intensities compare between
  images and with channels left out. The pixels themselves, and so the viewer and exports, keep it. *Bit depth* with a
  rescale to the full range drops it: those values are relative to each channel's own range. An image smoothed before
  0.2.16 has no record, and measuring it warns (`measure.smooth_gain_unknown`). So does measuring an image made
  from it later, by a second smoothing or a registration, or one whose making the run log no longer shows. Values are rounded,
  and clipped at the largest value the data type holds; QC counts the clipped voxels. Off, integer images
  are still rounded, which costs precision in dim channels: at σ = 0 a lone count averaged over 3 frames is stored as 0, so on sparse
  data every temporal statistic but *Gated* then loses signal. A floating-point image is never rescaled.
- **Bilateral (VST)** takes a pixel value as a photon count, transforms back with the unbiased inverse, and cuts its
  neighbourhood at about 1.5σ. An image already scaled (smoothed, corrected,
  or from a detector with a gain or offset) is transformed all the same, but its noise is then not uniform.
  The tolerance is in transformed units, where shot noise has an SD of about 1. At the default of 10 a step
  from 2 to 30 counts blurs over 4.3 px, against 2.7 px for the Gaussian at σ = 1; a step from 20 to 500 stays
  at 1.8 px. At 3 the dim step is 2.0 px. A floating-point image in 0–1 is distorted: #3266.
- **Gated.** The match and the weights come from the sum of the smoothed channels and are shared by all of
  them, so their ratios hold. A neighbour is matched within ±1 pixel and weighted by the mean squared difference over a 5 × 5 patch.
  The noise level is one per image, from up to 3 Z-planes and the first 8 timepoints. The Methods sentence's "local agreement" is relative to that level. Shot noise grows with
  brightness, so a bright cell exceeds that level even when it doesn't move and is hardly averaged. The level is
  taken only where both frames of a difference have data, by the valid box drift correction records. A version
  that lost the box (cropped or binned after drift correction) counts its zero padding, which lowers the level
  and smooths less; so do the zero corners a rotation or a per-plane shift leaves inside the box. With a noise level of zero the run stops.
- **Farneback (flow-warped).** OpenCV's flow is damped by a fixed term, so on raw dim counts it is close to
  zero. The summed channels are therefore scaled up for the flow estimate, by one factor per image that brings
  their contrast (99.99th percentile less the median, mean of up to 24 sampled planes, inside the data area) to 30, so
  a camera offset doesn't count as signal, unless a version that lost its box is more than half padding; images with more contrast are not scaled. The factor is in the run's log. 30 is a balance: on synthetic spots with shot noise, from about 100 the flow
  also follows the noise, and the background is denoised less. At a peak of about 3 counts, or in cells no brighter than the noise of
  the background, little motion can be followed at any factor. Dim cells in an image with much brighter ones get the bright ones' factor.
  *Flow-based registration* scales its reference channel the same way. A pixel whose
  shift exceeds the limit is averaged unwarped, not left out. The flow also comes from the summed channels.
- **The QC note "Smoothing filled few empty pixels"** looks only at how far the share of zero pixels fell (under
  5 points in every channel). That happens on dense input, and on input so sparse that the smoothed values round
  back to zero. It doesn't mean the image is unchanged.
- **The "does not look drift-corrected" log warning** goes by the version's name, so a drift-corrected image
  saved under another name triggers it too.

Pinned by `python/cecelia/tests/test_smooth_runner.py` and the *smoothing states what each setting ran* testset
in `app/test/suite/methods_report.jl`. Why each statistic exists and what was measured on real movies:
[`docs/todo/SMOOTHING_PLAN.md`](todo/SMOOTHING_PLAN.md).

## Denoising (`cleanupImages.denoise`)

The method is the task's `methodsText` (`denoise.json`). The algorithm is SUPPORT, run from the `coastal`
package (`coastal.support.denoise_stack`; version pinned in `pixi.toml`). Below the sentence:

- **There is no built-in model.** Every model in the picker was trained with *Train denoise model
  (SUPPORT)* or copied into this install's model folder. By default the trainer reads only the middle
  Z-plane of each movie, and the model is then applied to every plane. The Methods report's *Models*
  section says which images a model was trained on and whether the denoised image was one of them.
- **A pooled model runs on any channel you pick**, one it was not trained on included, with no warning; the
  picker label lists its channels. A per-channel model refuses a channel it doesn't cover.
- **What the network sees.** For one pixel: the same Z-plane in the frames of the model's time window (61
  frames unless trained otherwise), and in the pixel's own frame everything but a 3 × 3 patch around it. So
  noise has to be independent between pixels further apart than that: smooth after denoising, not before.
- **The first and last frames.** Half a window at either end is filled with mirrored frames, so
  frame 5 also stands in for frame −5, and the pixel's own value is part of what the network sees. On
  one trained model that was at most about 1% of the pixel's value; the first and the last frame are not affected.
- **Scale.** Each channel and Z-plane is scaled by its own mean and standard deviation over the (mirrored) movie before the
  network, and scaled back after. Empty canvas from drift correction counts towards both. The result is
  rounded and clipped to the image's integer type; a floating-point image is neither, so it can hold
  values below zero.
- **Weak signal is lost first.** On one photon-starved movie, cells kept 5% of their raw signal at 1–5 counts,
  42% at 5–10 and 97% above 20, and the scale changed with the frame the model was given (0.77× for the whole frame,
  1.62× for a bright crop): [`EXTERNAL_AUDITS.md`](ai-assist/EXTERNAL_AUDITS.md) → CAREamics row. The
  measure form therefore preselects the version the denoised one was made from
  ([`MODULES.md`](MODULES.md) → `intensityCalibrated`). QC compares the channels of one pooled run
  and flags one whose maximum fell to under half of what the others kept; it has no check for a single channel or
  a per-channel model.
- **Channels clipped at import** are dropped from the run with a `[WARN]` and a QC finding; if every
  picked channel is clipped, the run stops. A light pile-up at the ceiling does not count. The Methods
  sentence lists the channels you picked; the QC finding says which were dropped, image by image. In an
  8-bit export the clipping may come from the export, not the detector.
- **Refused:** a movie with fewer timepoints than the model's window, and one smaller in X or Y than the
  model's patch (128 pixels by default; the error is the package's own, "patch size is larger than data size").
- **A plane that never changes** (every pixel the same over the whole movie) is copied through with a
  `[WARN]`, and training leaves such planes out. A model with NaN weights is refused: one trained on such a
  plane before #3267 wrote a denoised channel of zeros with no error (#3256). Retrain it.

Pinned by `python/cecelia/tests/test_denoise_runner.py`, `test_denoise_float_constant_plane.py` and the *a clipped channel is dropped* testset in
`app/test/suite/models_training.jl`. Design: [`docs/todo/DENOISE_INTEGRATION_PLAN.md`](todo/DENOISE_INTEGRATION_PLAN.md).
