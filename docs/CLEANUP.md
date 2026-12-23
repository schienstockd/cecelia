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
  at the same positions in every channel and spread over all timepoints. Within a frame the
  bleedthrough sample's step is rounded down, so a frame holding 1–2× its share of the 2 million is
  sampled from its start only (about its first half of Z planes at 2×) — a defect: #3246.
- **"Different cell types" is read per receiving channel.** It picks the estimator for a leak INTO
  the corrected channel. A leak into a competitor that is not itself corrected in the run uses the
  default (total least squares).
- **When both directions of a pair fit**, the smaller coefficient is kept (a leak runs from the
  brighter channel into the dimmer).
- **AF reference fallbacks.** An image with no pixel size is smoothed as if it were 1 µm per pixel.
  A reference whose MAD is zero over more than half the image uses its standard deviation instead, and
  one with no spread at all masks nothing.
- **Floating-point images are not handled** — a defect, not a design: #3221. The background
  histogram bins by integer value from 0 to 255, so an image in 0–1 (what the *Bit depth* step writes for
  float32) lands wholly in the ignored zero bin and gets **no background subtracted**, and every
  corrected channel is clipped at 255. Integer images are unaffected.
- **The result depends on detector gain**, which the `methodsText` states; the fix is #3220.

Pinned by `python/cecelia/tests/test_correction_utils.py` (the `Af*Test` classes) and
`app/test/suite/typed_params.jl` (the translator). Measured background and the alternatives tried:
[`docs/todo/AF_CORRECTION_AUDIT.md`](todo/AF_CORRECTION_AUDIT.md).

## Drift correction (`cleanupImages.driftCorrect`)

The method is the task's `methodsText` (`drift_correct.json`). Below it:

- **Fast back-and-forth motion mostly stays in the movie.** Two causes, both filed as defects:
  - *Trajectory smoothing* (#3249). At the default σ = 6, a sample that moves back and forth with a
    period under about 20 frames is measured and then smoothed out of the shifts. QC doesn't show it,
    because the consistency number is taken before this smoothing.
  - *Multi-lag at a period of 2–3 frames* (#3250), at any σ. Its fit prefers a smooth trajectory and
    sets the correct measurements aside. QC then reports "Frames did not register". *Chain* follows
    this motion.

  For breathing at every frame or two, use *Chain* with smoothing at 0.
- **The smoothing σ is not a gaussian σ.** It sets a Savitzky–Golay window of 4σ + 1 frames, at least 5.
  At σ = 6 that suppresses noise about as much as a gaussian of σ = 3 frames. Each stretch between two
  jumps is smoothed on its own; one shorter than the window uses its own length (the largest odd number
  of frames), and one under 5 frames is not smoothed. A jump is a move above 3 pixels
  that also stands out from the movie's other moves (median + 6 robust SD). For the rigid estimator the
  shifts are smoothed and the angles are not. Runs from before the Savitzky–Golay smoother used a gaussian;
  the Methods report describes them with today's sentence (#3224).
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
