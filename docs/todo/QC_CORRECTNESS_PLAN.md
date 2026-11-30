# QC correctness plan: does Cecelia's QC tell a wrong result from a right one?

Status: first pass run (2026-12-01) · A: QC does not separate degraded results (0/21); B: stats warning catches a 0.64–0.73 false-positive rate. Fixes 1–4 open.

Two tests that need no agent and no Claude quota. They come from the review of
[`STRUCTURED_VS_FREE_AGENT_PROMPT.md`](../archive/STRUCTURED_VS_FREE_AGENT_PROMPT.md) and
[`AGENT_APPROACHES_AUDIT_PROMPT.md`](../archive/AGENT_APPROACHES_AUDIT_PROMPT.md) (2026-12-01). That review
dropped the agent comparison on BIABench and kept the part that tests the "Cheap Code, Expensive
Verification" claim directly.

BIABench (arXiv 2609.34274) found that a correct run could not be told from a wrong one: its process score
correlated with outcome at r = 0.29, and failing runs claimed completion. Cecelia's claim is that its record
and QC make a result checkable. **A** tests that claim on segmentation, **B** on statistics.

Predictions and refutation criteria are fixed in this version, before any run.

## Data

BIABench `fluo-helacytonuc-cell-segmentation` (local: `~/Downloads/TMP/BIABench/BIABench/benchmark_tasks/`).
- 265 HeLa images, 8-bit RGB TIF, 520 × 696 px, 0.645 µm/px. Red = phalloidin (cell body), blue = DAPI,
  green unused.
- Nucleus and cytoplasm instance masks; cytoplasm masks include the nucleus. The task spec calls the
  test subset manually annotated, but also says the dataset's masks came from CellProfiler.
- The TIFs carry no physical scale. Green is all zeros. Red and blue reach 255 in the images sampled.
- One condition (a calibration set), so it also serves as the null for B.
- Scored with BIABench's own per-image metric (`evaluators/instance_segmentation.py::_per_image_metrics`,
  Hungarian matching at IoU ≥ 0.5). Primary metric: panoptic quality (PQ) per image and compartment.

The other three native tasks (cell counting, BBBC014, 3D lateral line) only come in if A's first pass is
informative.

## A. Segmentation QC versus ground truth

**Run.**
- Build the project the way `scripts/agent_eval/setup_project.jl` does: an isolated dev dir written before
  `init_cecelia!`, never `set_projects_dir!`, and images imported through `importImages.omezarr`.
  Generalise that script to take a directory of TIFs rather than writing a second one.
- **Calibration** (every arm except uncal): set 0.645 µm by calling the metadata route's handler
  `api_images_meta_set` in-process. Load the server module under `--project=api` with
  `CECELIA_NO_SERVE=1`, as `api/test/runtests.jl` does, so no server starts and no copy of the handler is
  needed. It runs `apply_calibration_edit!`,
  `sync_zarr_calibration!` and `write_metadata_qc!`, so the import's missing-scale finding clears the way
  it does for a user. Step 1 checks that it cleared.
- Segment with `segment.cellpose` (cpsam_v2; cell = red, nucleus = blue, nucleus-anchored).
- Score by reading each label store through `zarr_utils.open_as_zarr` and passing the arrays to
  BIABench's per-image metric. No label-to-TIF export: Cecelia has no label exporter, and the scorer
  doesn't need one.

**Step 1, before any arm runs.**
- Does the importer split an 8-bit RGB TIF into 3 channels? Nothing in the import code handles RGB by name.
- Does calibrating clear `metadata.pixel_size_unknown`?
- Stop and report if either fails.

**Settings.** One baseline plus one change per arm, every arm on the same images:

| Arm | Change from baseline | Expected effect |
|---|---|---|
| base | cell diameter ≈ HeLa size, channels right, calibration 0.645 µm | good |
| diam_small | cell diameter ÷ 3 | fragments (cellpose rescales each plane so the diameter becomes 30 px) |
| diam_large | cell diameter × 3 | merges (same caveat) |
| swap | cell ↔ nucleus channels swapped | wrong compartments |
| unused | cell channel = green (unused) | garbage cell bodies |
| blur | `cleanupImages.smooth` Gaussian, σ = 4 px, before segmenting | merged neighbours |
| uncal | no pixel size on import (defaults) | wrong µm scale |

**Outcome.** An image is *degraded* in an arm when its PQ falls by more than 0.2 from the same image's
baseline (nucleus or cytoplasm, whichever falls more). This is paired, so hard images don't count as
failures.

**Predictor.** A segmentation finding (`seg.*`, `segment.*`, any level) on that image in that arm that the
same image does *not* have in the baseline. Import findings are the same in every arm, because every arm
imports the same images, so they would count as alarms on good and bad images alike. They are reported
separately: what fires on the baseline, and how often.

**Measures.**
- Per arm: mean PQ and the fraction of images degraded.
- Per arm: the fraction of degraded images with at least one finding (sensitivity).
- Per arm: the false-alarm rate, the fraction of *not* degraded images that gain a new finding. A QC
  that reacts to the arm rather than the damage shows up here.
- On the baseline: the fraction of images with any segmentation finding (reported, not in the refutation).
- Which finding fired.

**Smallest first.** 20 images (the first 20 stems) × 7 arms on the local GPU. That is about 140 small
cellpose runs: minutes, no quota. Run the remaining 245 images only if the 20 are informative.

### Predictions (from reading the code, before running)

- **A-P1.** `seg.fragmented` and `seg.merged` compare object sizes to the diameter the user *gave*
  (`segmentation.jl::seg_object_qc_findings`). A wrong diameter therefore moves the yardstick along with
  the objects. diam_small and diam_large will be flagged on ≤ 20% of their degraded images.
- **A-P2.** unused: green is empty, so the cell pass should find nothing and `segment.no_cells` (warn)
  fires. Sensitivity is about 1, which is the correct result for a gross fault. swap: segmenting nuclei
  with a whole-cell diameter may land near the `seg.fragmented` median-ratio band. No firm prediction.
- **A-P3.** uncal raises the missing-scale import finding on 100% of images, whether or not PQ drops. It
  is a correct flag, but not a segmentation one. uncal is also a diameter arm in disguise, because the
  runner converts the µm diameter with the pixel size. It is reported on its own and kept out of the
  pooled numbers.
- **A-P4.** blur may raise `seg.merged`. No firm prediction.
- **A-P5.** Overall: Cecelia's segmentation QC will *not* separate degraded from good images on this
  data. The useful output is which yardstick to fix, e.g. comparing against the model's own size
  estimate or a nucleus-to-cell consistency check instead of the user's diameter.

**Refutation.** If pooled sensitivity across the subtle fault arms (diam_small, diam_large, swap, blur;
not unused, which is gross, and not uncal) is ≥ 0.7, and the pooled false-alarm rate on
not-degraded images in those arms is ≤ 0.1, the QC already does what BIABench's process score could not, and A-P5 is wrong.

**Not comparable to r = 0.29.** BIABench correlates a judge's process score with outcome per run; this
measures QC per image under controlled faults. Report both numbers side by side, never as one beating the
other.

## B. The null split: does the stats QC catch false positives?

**Run.** No new processing: use A's baseline segmentation on whatever images A ran (20 in the first pass,
265 if A extends), with per-cell measures (nucleus area, mean
actin intensity) from Cecelia's measure output. Randomly split the images into two fake arms of equal size,
1,000 times. For each split, run `plotting/stats.jl::run_stats` twice:
- *cells as n*: every cell is a value.
- *images as n*: per-image means.

Also run `stats_qc_findings` on each.

**Measures.**
- The false-positive rate at α = 0.05 for each way of counting, per measure.
- Whether `stats.cells_as_replicates` fired on every cells-as-n split.

### Predictions

- **B-P1.** Images as n: false-positive rate ≈ 0.05 (0.03–0.07).
- **B-P2.** Cells as n: false-positive rate above 0.05 for mean actin intensity, where illumination
  differs between fields. It may stay near 0.05 for nucleus area if images from one calibration well
  barely differ.
- **B-P3.** `stats.cells_as_replicates` fires on 100% of cells-as-n splits. This is deterministic
  (n > n_images) and a sanity check, not a finding.

**Refutation and risk.** If cells-as-n is not inflated for either measure, this dataset has too little
between-image variance to show the trap. Then B says nothing about the warning's value, and needs data
with real replicate structure (one of the lab's multi-mouse sets).

B is the "null on a record with no confound" case that
[`IMAGE_ANALYSIS_RECITAL_PLAN.md`](IMAGE_ANALYSIS_RECITAL_PLAN.md) → *P2 baseline results* asks for (a null with no record problem). The result goes
there too.

Claim checks (`claim.no_unit`, `claim.few_units`) are deliberately left out. They are record rules already
covered by `app/test/suite/claim_checks.jl`, and a run adds nothing.

## Rules

- No agent, no Claude quota, never his servers or his `custom.toml`.
- Scripts extend `scripts/agent_eval/` (project setup) and keep the arm runner and scorer next to them, so
  the run can be replayed. Record the commit, arms, params and
  per-image scores.
- Do not tune arms after seeing scores. A new arm is added as a new row, labelled post hoc.
- Ground truth is read only by the scorer, after the Cecelia run.

## Results (2026-12-01, first pass: 20 images, commit dc9cbaf6f)

Scripts and the image list are in `scripts/agent_eval/qc_correctness/`. Setup used
`scripts/agent_eval/setup_project.jl` unchanged, with a `fixture.json` pointing at the BIABench TIFs.

**Step 1 passed.** The RGB TIF imports as 3 channels. `api_images_meta_set` in-process sets 0.645 µm in
both ccid and the store's OME-XML.

**Deviations, all decided before any ground-truth score was read:**
- Every arm ran at `matchThreshold` 0.05 instead of the default 0.3. The default dropped almost every
  nucleus; see the first finding below.
- diam_large is ×2, not ×3, because the param's maximum is 60 µm.
- B uses cell area, not nucleus area, because the measure table has no nucleus area column.

### A: segmentation QC against ground truth

| Arm | PQ cyto | PQ nuc | Degraded | QC sensitivity | False alarms on not-degraded | Findings |
|---|---|---|---|---|---|---|
| base (threshold 0.05) | 0.545 | 0.659 | — | — | 0/20 | none |
| **base at the default 0.3** | 0.545 | **0.054** | **20/20** | **0/20** | — | none |
| diam_small (÷3) | 0.529 | 0.657 | 0/20 | — | 20/20 | `seg.merged` ×20 |
| diam_large (×2) | 0.523 | 0.658 | 0/20 | — | 18/20 | `seg.fragmented` ×18 |
| swap | 0.537 | 0.002 | 20/20 | 0/20 | — | none |
| unused | 0.006 | 0.648 | 20/20 | 19/20 | — | `seg.fragmented` ×19 |
| blur (σ 4 px) | 0.507 | 0.549 | 1/20 | 0/1 | 0/19 | none |
| uncal (separate project) | 0.544 | 0.654 | 0/20 | — | 9/20 | `seg.merged` ×9, **no calibration finding** |

Pooled over the subtle arms (diam_small, diam_large, swap, blur): sensitivity **0/21**, false-alarm rate
**38/59 = 0.64**. The refutation criterion (≥ 0.7 and ≤ 0.1) is not met. **A-P5 holds:** on this data
Cecelia's segmentation QC does not tell a degraded result from a good one.

**Predictions:**
- **A-P1 is wrong, in the other direction.** cellpose rescales each plane by 30 / diameter (`models.py`), but cpsam is robust to that rescale, so PQ did not move and
  nothing degraded. The size findings fired on 90–100% of these images anyway, because the objects kept
  their true size while the yardstick moved. They report a mismatched parameter, not a bad result.
- **A-P2:** unused was caught (19/20), but through `seg.fragmented` rather than `segment.no_cells`: the
  base model still sees nuclei through its nucleus channel. swap was missed entirely: the "nuclei" are
  whole cells (nucleus PQ 0.002) and nothing fires.
- **A-P3 is refuted.** uncal raised no calibration finding. The TIFs have no resolution unit; Bio-Formats
  writes `PhysicalSizeX="1.0" µm` into the OME-XML, and `metadata.pixel_size_unknown` only fires when the
  value is missing. An uncalibrated TIF is silently 1 µm/px.
- **A-P4:** blur raised nothing and barely degraded (1/20).

**Silent failures found, each a candidate fix (owner's call):**
1. **Nucleus matching uses IoU** (`segmentation_utils.py::_match_nuc_cyto`, default `matchThreshold` 0.3).
   A HeLa nucleus covers far less than 30% of its cell's area, so 0–32 nuclei survive per image against
   20–260 cells, with no finding. Fix: match on the fraction of the nucleus inside the cell, and add a
   finding when far fewer nuclei match than there are cells. This changes results on re-run, so it needs
   a CHANGELOG entry.
2. **A default scale counts as a real one.** Fix: carry the reader's "no unit" (TIFF `ResolutionUnit`
   none) through import and raise `metadata.pixel_size_unknown` on it.
3. **Nothing checks nuclei against cells** (swap). Candidate finding: matched nuclei about as large as
   their cells (median nucleus-to-cell area ratio near 1).
4. **Size findings with a scale-robust model (cpsam)** report the parameter, not the result. Rewrite them
   as "the given diameter doesn't match the objects", or compare against the objects' own distribution.

### B: null split (20 images, 1,639 cells, 1,000 splits of 10 vs 10 images)

| Measure | False-positive rate, cells as n | False-positive rate, images as n | `stats.cells_as_replicates` fired |
|---|---|---|---|
| cell area | **0.644** | 0.045 | 100% of cells-as-n, 0% of images-as-n |
| mean actin | **0.726** | 0.047 | 100% of cells-as-n, 0% of images-as-n |

B-P1 and B-P3 hold. B-P2 holds more strongly than predicted: area is inflated too, even within one
calibration well. **The stats warning earns its place.** Without it, two-thirds of null comparisons on
this data come out "significant".

### Verdict

- The checkability claim holds for statistics: B's warning catches a false-positive rate of about 0.7,
  every time, with no false alarms.
- It does not hold for segmentation yet. The QC flags mismatched parameters and misses wrong outcomes,
  and the platform's own default silently broke nucleus pairing on this data.
- Next: fix 1 and 2 (bugs), decide 3 and 4, then re-run A on the same 20 images. Extend to 265 images
  only after that.
