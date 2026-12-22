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
