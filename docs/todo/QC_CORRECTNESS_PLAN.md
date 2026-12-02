# QC correctness plan: does Cecelia's QC tell a wrong result from a right one?

Status: second pass run (2026-12-02) · fixes in #2667, #2658, #2663 · four native BIABench tasks run against known results (see *Second pass*).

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

## Second pass (2026-12-02): fixes, then the other native BIABench tasks

The four silent failures became three PRs: #2667 (fixes 1 and 3: nucleus matching by coverage,
`seg.nuclei_unmatched`, `seg.nuclei_fill_cells`), #2658 (fix 2: unitless TIFF flagged) and #2663
(fix 4: `seg.diameter_mismatch`, tails judged in the population — a design call for the owner). Each
was checked on real data and by eye before its PR. Then the platform was run on the other three native
tasks against their known results. Overlays of every result were inspected; the numbers below were
only accepted where the pictures agreed.

| Task (BIABench outcome, published agents mean / best config) | Cecelia, untuned | QC on bad runs | Notes |
|---|---|---|---|
| HeLa nucleus + cytoplasm (PQ, 20 images) | nucleus 0.054 → **0.659** with #2667; cytoplasm 0.545 | swapped channels: 0/20 → **20/20** flagged | the default matching dropped nearly every nucleus |
| NPC cell counting (0.62 / 0.85) | **0.902** (Diameter 15 µm); ÷3 gives 0.950, ×4 0.913 | size findings fired on every arm, though no arm was worse (→ #2663) | empty images come back empty; image 6's debris (22 vs 1) not flagged |
| NF-κB translocation BBBC014 (0.86 / 0.98) | **0.967** (EC50 ≈ 10⁻⁹·⁵ in both lines) | channels as the task spec labels them: **93/96** wells flagged `seg.nuclei_fill_cells`, score 0.906 | **the spec has the channels backwards**: file Channel 1 is NF-κB, Channel 2 DAPI (checked by eye at both doses) |
| 3D lateral line (0.67 mean) | PQ **0–0.17**; Dice 0.6 | flagged on **every** run (merged / fragmented / seam cuts) | in-plane outlines match the GT (94 vs 97 cells at mid-z); z-stitching chains stacked cells (stitch 0.2) or slices them (0.5, 0.7): no true-3D mode |

**Code each run used** (none of the three fix PRs is merged yet):
- HeLa re-runs, BBBC014 and the 3D stacks: `fix/nuc-containment-matching`, with the home-cell rule as
  committed in 67a5ecee0 (#2667). The runs used the worktree before the commit and before its rebase
  onto main. Rebasing changed only where the QC code lives, not the rule.
- The 0.659 is the coverage rule at its default threshold of 0.5 (`base_fix4`). It equals the first
  pass's hand-lowered IoU 0.05 to three decimals; the two rules give the same pairs on these images.
- Counting: `docs/agent-eval-prompts-archive` at c54e518ff (main code; it has no nucleus model).
- Unitless TIFF check: `fix/tif-unitless-scale` at 401082635 (#2658).
- Size replay: `fix/seg-diameter-mismatch` at 2c459b594 (#2663, first version); the *Resolution* replay
  at 8e8c6906d (2D/3D split).

Agents' numbers are the paper's per-task means over 15 configurations; Cecelia's are one run each, with
parameters taken from the literature, not tuned on ground truth. Not the same protocol: Cecelia was
driven by hand here, so these say what the platform can produce, not what an agent would.

**Gaps found that are capabilities, not bugs:**
- No channel merge: BBBC014's one-file-per-channel plate had to be stacked outside Cecelia (glue,
  `bbbc014` fixture build). Common in plate screens.
- No cytoplasm-only measure: nucleus vs whole cell was used (monotone in the nucleus/cytoplasm ratio).
- No true-3D cellpose: packed 3D tissue cannot be segmented into instances by 2D + stitch at any
  threshold.

### Verdict

- **Statistics:** the claim holds. B's warning catches a ~0.7 false-positive rate every time.
- **Segmentation QC, after the fixes:** it now catches gross structural faults that degraded the result
  on real data: swapped channels (HeLa 20/20; BBBC014 93/96, where the task spec mislabelled the
  channels), and z-merged or z-fragmented 3D objects on 4 of the 5 3D runs (PQ 0–0.17). The fifth (a
  z-chained stack) was flagged only for tile-seam cuts, whose advice points at tiling, not z. It still misses subtle faults: blur, debris counted as cells, and wrong-but-plausible
  shapes.
- **#2663 was a trade-off, so it is now 2D only.** From a size distribution alone, a wrong Diameter on a
  scale-robust model looks the same as a whole population that really split or merged; both shift the
  median. Replayed on the banked 3D stats, the first version of #2663:
  - stayed silent on the z-chained stacks (stitch 0.2), which are real merges: it judged them against
    their own inflated median. The old `seg.merged` fired on 2 of 3, rightly.
  - named the Diameter as off on the z-sliced stack (stitch 0.7), which had the right Diameter and
    fragmented objects.
  - `seg.seam_cuts` fires on all three under either rule.
  In exchange, on 2D cpsam runs at a Diameter over 2× off, it names the parameter instead of sending the
  user to Cleanup. By A's measure those images are still false alarms. Only in the band within 2× does it
  remove alarms: counting at 15 µm goes from `seg.merged` on most images to a mismatch on 2.
  **Resolution:** `objectStats.is3D` picks the rule. 2D keeps the mismatch check; 3D keeps the
  given-diameter rule and never reports a mismatch. Replayed on the stats still on disk: 2D tallies
  unchanged; the two stitch-0.2 stacks give `seg.merged` and quiet, the stitch-0.7 stack
  `seg.fragmented` — the old rule's verdicts. A check that tells a wrong
  Diameter from z-chaining in 3D would need a second signal (per-object z-extent against xy size); not
  built.
- **A wrong Diameter is now named as a parameter flag, in 2D** (#2663). On these data it isn't a caught
  bad result, because cpsam's output was not worse at a wrong diameter; it says so instead of pointing
  at Cleanup. In 3D a wrong Diameter still shows as fragmented or merged and points at Cleanup and the
  Z-stitch threshold.
- **Results:** where Cecelia has the capability, one untuned run is above the published agents' mean.
  Counting (0.90) is also above their best configuration (0.85); BBBC014 (0.967) is just under the best
  (0.98). HeLa nuclei (PQ 0.66) has no agent number in the same metric. Where Cecelia lacks the
  capability (3D instances) it fails; the QC flagged every such run, 4 of 5 on the size rule (which #2663
  keeps for 3D) and the fifth on seam cuts.
- **The most useful single outcome** is the one the brief predicted: the platform's own silent failure
  (nucleus matching) was invisible to every number until ground truth and an overlay were put side by
  side. That is the "expensive verification" half of the argument, done once, and now a QC check.
