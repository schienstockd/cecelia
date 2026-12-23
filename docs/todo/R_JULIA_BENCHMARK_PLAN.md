# R vs Julia benchmark: does the new version give the old answers?

**Status:** **parked** (2026-12-23), nothing scored. The old tables are pulled and checked (*What we have*).
Needs the maintainer's calls in *Open decisions* before P1.

## Goal

A benchmark of Cecelia Feijoa (Julia + Vue) against the previous R/Shiny version on the same movies,
systematic enough to go in the protocols paper. It answers two separate questions, which need
different data and must not be mixed in one number:

| | Question | What answers it |
|---|---|---|
| **Q1 Continuity** | Given the same input, does a step give the same output? | Old input into one new step, compared with the stored old output |
| **Q2 Conclusion** | Run from the raw movie, does the same biological comparison come out? | Both versions end to end, compared per mouse |


**The R version is a reference, not the truth.** Q1 and Q2 can show that a result moved. They can't show
which version is right. There is no hand labelling (maintainer, 2026-12-23), so **the benchmark never claims the
new version is better**, only that it agrees or differs, and whether the biology changes.

Related: [`VALIDATION_RECORD_PLAN.md`](VALIDATION_RECORD_PLAN.md) (results are recorded there, mechanism
`reference`), [`QC_CORRECTNESS_PLAN.md`](QC_CORRECTNESS_PLAN.md) (public ground
truth for segmentation), [`SYNTHETIC_AUDIT_VERDICT.md`](SYNTHETIC_AUDIT_VERDICT.md) (planted answers
downstream of labels), and the archived
[`NATURE_PROTOCOLS_VALIDATION_PROMPT.md`](../archive/NATURE_PROTOCOLS_VALIDATION_PROMPT.md), which covers
structure and planted errors, not accuracy against the old version. None of them compares with R.

## What we have (checked 2026-12-23)

Old projects are on the maintainer's external drive. Tables, settings and populations are copied to
`~/cecelia-r-vs-julia` (1.4 GB): `MANIFEST_tracks.tsv` (one row per tracked table, with `usable`),
`old_settings.tsv`, `image_dims.tsv`, `groups.tsv`. Masks and images stay on the drive.

Stored speeds and angles were recomputed from the stored tracks with the old formula: 314 of 326 tables
match, 12 don't and are marked `usable=no`.

| Set | Movies | Frames × z (median) | Raw | Old masks | Comparison it holds |
|---|---|---|---|---|---|
| **XCR1-Venus** | 16 | 70 × 13 | 33 GB | gBT, gDT, DCs (one movie lacks DCs, one lacks gDT) | three cell types **within** each movie. Images are public (Zenodo 14759798, CC BY 4.0) |
| **U1** (unpublished) | 46 usable | – | – | T cells, DCs | two treatment groups on shared dates |
| **ubiTom** (3-photon) | 27 usable live | 91 × 13 | 83 GB with stacks | tdTomato lymphocytes, DCs, SHG | white pulp (10), red pulp (8), lymph node (9). Matches the published spleen paper (below) |
| **U3** (unpublished) | 14 usable | – | – | two T cell types | deep movies, no DCs |
| **U2** (unpublished) | 47 usable | – | – | T cells, DCs | few, widely spaced z planes; groups tied to date |
| **HSV time course** | 26 | not checked | 9.3 GB zipped | **none** | naive, day 1, day 2 after infection. Public (same Zenodo record). R's per-movie numbers are published (below) |
| **LCMV spleen** | 6 images | static | 58 GB zipped | **none** | clustered vs non-clustered T cells. Public (same record), R's per-image numbers published |
| **U4** (unpublished) | 52 images | static | – | one mask set each | contacts, clusters, neighbours, regions, Leiden populations |

U1–U4 are described in the maintainer's private copy of this plan (`~/cecelia-r-vs-julia`). Mice are counted as
date + mouse number from the file path. XCR1-Venus and ubiTom mice are not counted yet.

### HSV and LCMV: raw images plus R's published numbers

Neither set has old masks or tracks on the drive. The Source Data file of the first Cecelia paper
(10.1038/s41467-025-57193-y, copied to `~/cecelia-r-vs-julia`) has the old version's result per image, under
the same image ids as Zenodo:
- **HSV**: mean speed of gBT and gDT per movie (Fig 4b) and share of tracks in each of four behaviours
  (Fig 4g), with day, experiment and mouse.
- **LCMV**: share of clustered and non-clustered T cells next to DCs and infected cells (Fig 2d), 6 images.

LCMV steps and their match in the new version:

| Step in the paper | New version |
|---|---|
| `cyto2` for lymphocytes, custom model for DCs and infected cells, merged into one segmentation | several models in one `segment.cellpose` run; the custom model can't be loaded |
| Hand gates on marker intensity | gates must be redrawn: the old project (`Bi2995`) is not on the drive |
| Clustered T cells: DBSCAN, 20 µm, 4 cells | `detectAggregates`, same method and settings |
| Contact = closest Delaunay neighbour | closest by centre (`cellContacts`, points) among all non-P14 cell types. Which types R let compete isn't stated in the paper |

Published result (mean of 6 images): DCs are the closest neighbour of 87% of clustered T cells and 59% of
non-clustered; infected cells of 0.9% and 6.6%. Both go the same way in 6 of 6 images. Redrawn gates move
the percentages, so the direction per image is the score and the percentages are only reported. Gates are
drawn before the contact step is run.

So both can run from raw only (arm D) and be compared per image. A difference can't be traced to a step
here; XCR1-Venus does that.

### ubiTom has a published answer

The set matches Schienstock, Devi & Mueller 2026, *Cell Reports Methods* (10.1016/j.crmeth.2026.101609) on
frame interval (30 s), search radius (20 µm), 4 HMM states and Leiden resolution 0.3 for white pulp, and
tissues. The movie list is not confirmed against the paper's. Printed results the new version should reproduce:
- mean speed about 10 µm/min in lymph node, about 5 in white pulp, red pulp largely sessile;
- most white pulp cells meandering;
- directed migration rises with SHG anisotropy (Spearman, 5 mice).

The T vs B cell movies (Fig 3I–K: 6.81 vs 4.87 µm/min) are not in the pulled tables. The old version
struggled on this data, so agreement with its masks or tracks says little.
The printed results carry that part.

### Traps found in the old data

1. **Two layouts for speed.** Some tables store a step's speed on the cell at its start, others at its end
   (`speed_stored_at`). A naive join gives about 1% agreement on identical numbers.
2. **Saved settings are the last run's only.** They describe the stored HMM states for one result: the 10
   ubiTom white pulp movies (`wp_movement`: settings, movie list and 4 states agree). For the others the
   settings must be recovered or the old code rerun.
3. **Old clusterings outlived their tracks.** Only those whose tracks all still exist can be scored:
   XCR1-Venus `hmm_transitions`, `hmm_transitions_alt`, `tonly.hmm_transitions`; one
   movement clustering in each of U1, U2 and U3; ubiTom `movement`,
   `wp_movement`. In most others 25–44% of the tracks remain.
4. **Frame interval.** The old version used 1 min per frame for five `.tif` movies. Four of them (in U1)
   say 45 s in the filename. The interval must be set by hand in the new version, the same
   in every arm.
5. **The R packages are not installed** on the workstation (`celltrackR`, `depmixS4`).
6. **R tracked a filtered set of cells.** Nearly every tracked set had a filter on cell measures before tracking,
   and most U2 movies also dropped finished tracks under a minimum displacement. A saved run names the
   table for 148 of 314 usable ones, but it can be a later run than the stored tracks: XCR1-Venus gDT says
   `volume > 800`, yet 23–57% of its tracked cells are smaller. **Arm B scores a table only if its tracked cells
   satisfy the saved filter, and the cells that pass it but weren't tracked are explained by short tracks**, rebuilt as a gate, with the displacement cut applied to the new tracks. P0 makes that
   list. XCR1-Venus has no table that passes so far, so tracking is scored on the other sets.

## Design

### Four entry points

What enters the new version decides what a difference means. Each arm changes one more stage than the last,
so a difference is attributed by where it first appears.

| Arm | Enters | New version runs | Isolates |
|---|---|---|---|
| **A** | old tracks | measures, HMM, clustering, contacts, regions | quantification |
| **B** | old masks | tracking, then A | tracking |
| **C** | old corrected image | segmentation, then B | segmentation |
| **D** | raw image | everything | cleanup, and the whole workflow |

A and B use `importImages.migrateLegacy`, which brings images, masks and tracks across. C imports the old
corrected image store.

**New pipeline against old pipeline** (maintainer, 2026-12-23). In B, C and D each version runs the way its users
run it. The new one uses its own models (`cpsam_v2`, flow), cleanup and settings; nothing is set back to
imitate R, and the old models are not rerun. A changed model or default is part of what is compared, and the
arms show which stage a difference comes from. C takes the old corrected image R segmented, denoised where
R denoised it.

- **Arm A is the exception.** It asks whether the same calculation gives the same output, so it takes R's analysis
  settings: number of states, noise filter, contact distance, clustering resolution, `dims=3D`. Each step is also
  scored on R's stored input (HMM on R's speeds and angles, clustering on R's HMM columns, which migration
  drops and the benchmark script puts back), so one step's difference isn't counted in the next. Joint fits use
  all the movies R fitted, even where fewer are scored.
- **Defaults or tuned:** HSV, U1 and U3 run on defaults. XCR1-Venus and ubiTom also run on defaults, and
  again with settings tuned on their development mouse. Both are reported, so a gain from tuning isn't
  counted as a gain from the version.

### Which images go through what

| Set | A | B | C | D | Why |
|---|---|---|---|---|---|
| **XCR1-Venus**, 16 | ✔ | if a table passes trap 6 | ✔ | ✔ | Public, so a reader can repeat it. Three cell types. Main set for DC segmentation |
| **U1** | ✔ | ✔ | ✔ | ✔ | Two treatment groups on shared dates. Second treatment comparison for Q2 |
| **HSV time course**, 26 | – | – | – | ✔ | Public treatment comparison with R's number per movie. Main set for Q2 |
| **LCMV spleen**, 6 | – | – | – | ✔ | Public static set: mixed cell shapes, clusters, contacts. 58 GB download, so it runs on the lab GPU machine |
| **ubiTom white pulp**, 10 | ✔ | ✔ | ✔ | ✔ | Published answer. The only fully documented HMM and clustering. Second DC set. SHG for branching |
| **ubiTom lymph node**, 9 | ✔ | ✔ | ✔ | ✔ | The other side of the published tissue difference |
| **ubiTom red pulp**, 8 | ✔ | – | – | – | 4–14 tracks per movie: existing tracks only |
| **U3** | ✔ | ✔ | ✔ | – | Deepest movies, two T cell types, no DCs: T cell segmentation without the AF step |
| **U2**, part | ✔ | ✔ | – | – | Few z planes: stresses the 2D/3D rule. Groups tied to date |
| **U4** | ✔ | n/a | 6 images | – | Contacts, clusters, neighbours, regions, populations |

- **Left out:** movies in U1 and U2 that add nothing or mix treatment with file type (private copy).
- **Both versions see the same movies**, so a date-bound group still tests continuity (Q1). It can't carry
  the Q2 biology claim, which is why HSV and U1 do and U2 doesn't. HSV day is partly
  tied to experiment: naive is experiment 1 only, day 1 is 1 and 2, day 2 is 2 and 3.

### When each set can be shown

Every set is used. Publication decides when its results can appear, not whether it is run.

| Set | Can be shown |
|---|---|
| XCR1-Venus, HSV time course, LCMV | now (public) |
| ubiTom | results published; raw data is "on request", so a deposit needs the lead contact's agreement |
| U1–U4 | once published, or earlier if the senior author agrees |

So the benchmark must stand on XCR1-Venus and the HSV time course alone, which readers can repeat in full.
That core carries the full-workflow comparison. It has no tracking score, and no HMM or clustering score unless
P0 recovers the XCR1-Venus settings; ubiTom and U1–U3 carry those.
The core runs first, then ubiTom, and the others are added when they clear.

### Development and test movies

Settings are chosen on development movies, frozen, then run once on the rest. Tuning on the scored movies
would make the new version look good by construction.

- **Split by mouse**, because the mouse is the unit. P0 names the mice.
- **XCR1-Venus:** the mouse of `lMxxOE` (labelled `M1`), all its movies. `lMxxOE` already carries trial
  segmentations, but it is the one movie at 2 µm z-spacing, so tuning uses that mouse's 4 µm movies. File
  names don't separate the two experiments' `M1`; if the maintainer can't, all `M1` movies are development.
- **ubiTom:** one white pulp mouse with good movies. The four `Include=N` movies are not used: cells stop,
  tissue warps, and the interval differs, which would handicap flow.
- **HSV, U1, U3:** no tuning. Default settings; only channel and cell diameter are set, from the image and
  before any group is compared. Settings tuned on one group or day would bias the comparison, and
  XCR1-Venus is all from day 2.
- **LCMV:** one image.
- P0 writes the scored movies and mice per set after the hold-out; the counts in the table above are before it.
- **Prior exposure.** The 2D/3D rule was built on a set with few planes (`docs/TRACKING.md` → *Motion
  dimensionality*), which may be U2. If P0 confirms it, U2 can't count as independent evidence for
  that rule. P0 lists every movie used to develop a step being scored.

## Steps and what scores them

| Step in the new version | Old counterpart | Arm | Data | Score |
|---|---|---|---|---|
| Speed, angle, track measures | celltrackR | A | all tracked sets | per-cell difference, split by cause (below) |
| Shape and intensity measures | same idea, own code | A | XCR1-Venus, U3 | per-cell ratio on identical masks |
| HMM states, transitions | depmixS4 | A | ubiTom white pulp; others once settings are recovered | agreement after matching state labels (ARI), against the noise floor |
| Track clustering | Leiden | A | the clusterings in trap 3 | ARI against the noise floor |
| Contacts, aggregates (meshes) | same, 5 µm (U2: 2 µm) | A | U1, U4 | per-cell agreement (kappa); distance difference |
| Neighbours, regions, populations | Delaunay 50 µm, k-means, Leiden | A | U4 | shared edges; ARI |
| Branching (SHG) | skeleton | A | ubiTom | path count and length on identical masks |
| Tracking | btrack | B | tables with a saved filter (trap 6) | share of frame-to-frame links in common, both directions; track length; gaps |
| T cell segmentation | cellpose `cyto2` | C | XCR1-Venus, ubiTom, U3, U1 | objects matched at IoU ≥ 0.5; counts |
| **DC segmentation** | custom cellpose | C | XCR1-Venus, ubiTom | overlap, counts, side-by-side images, contacts (below) |
| Drift | consecutive-frame correlation | D | XCR1-Venus, ubiTom, U1 | residual shift between frames, measured by a method neither version uses |
| AF and background | channel division | D | XCR1-Venus, ubiTom, U1 | downstream only: segmentation score and group result |
| Smooth, denoise | Cellpose denoising (`cellposeCorrect`), sliding window | D | development movies | on or off, by effect on object counts and track gaps |
| Group comparison | per-mouse means | D | HSV (day), ubiTom (tissue), XCR1-Venus (gBT vs gDT within a movie), U1 (treatment) | effect size and direction per version; HSV against R's published number per movie; ubiTom against the printed result |
| Motifs, behaviour axes, flow registration | **none** | – | – | not comparable; stated as new |
| Calcium peaks | `findSignalPeaks` | – | U2 | **not in the new version**; stated as missing |

**Expected differences are listed before scoring**, so they aren't explained afterwards. For speed and angle:
z dropped by `dims=auto`; angles next to a time gap are NaN; tracks under 3 positions are NaN. With
`dims=3D`, gap-free tracks and the layout corrected, the difference should be numerical noise. Anything else
is a finding.

**Noise floor.** Leiden and depmixS4 give different answers from different seeds. Agreement between versions
only means something next to agreement of a version with itself: R vs R across 20 seeds, and the new
Leiden across 20 seeds through its Python layer (the task fixes the seed). The new HMM is deterministic, so only R's spread counts there. Needs the R packages (decision 2).

## DC segmentation: the flow question

DCs are where the method should matter most. They are branched, they touch, and they move slowly, so shape-based
models built for round cells fragment or merge them. Old DC masks came from a custom cellpose 3 model
(`ccia.fluo`) in many movies. The new version can't load it: cellpose 4 rejects it and the v3 environment
takes only `cyto2` and `cyto3`. So there is no like-for-like DC run inside Cecelia, and the comparison is
between methods.

| DC arm | |
|---|---|
| 1 | old R masks as stored |
| 2 | cellpose-SAM `cpsam_v2` |
| 3 | optical flow (`segment.coastal`), trained on that set |
| 4 | optical flow on SUPPORT-denoised or smoothed input, if the development movies favour it |

- **Every arm gets the same tuning effort**: the same development movies and the same number of settings
  tried, recorded.
- **Flow may lose.** It separates cells by movement. DCs that barely move give it little to work with, and
  at 45 s per frame a window of 8 frames either side reaches 6 min each way. Expect the arms to differ most there.
- **Flow training is random and per set.** Train three times on the development movies and report the spread.
- **No winner is declared.** Steadier masks over time and longer DC tracks look like quality, but flow reads
  neighbouring frames, so it wins those by construction. They are reported as differences.
- **Shown, not scored:** the same crops from every arm side by side, picked at random before looking.

**The consequence decides whether it matters:** DC–T contact time and DC motility from each DC arm, with T cell tracks held fixed.
If the arms differ on masks but not on contacts, the choice of method doesn't matter for this biology, and
that is worth reporting.

## Predictions (before any run)

- **P1.** `dims=3D`, gap-free tracks: speed agrees within 1e-6 relative, angle within 1e-4 degrees.
- **P2.** With defaults, U2 angles change most, because z is dropped. XCR1-Venus and U3 change little.
- **P3.** On old masks at 45 s per frame, the default search radius (60 µm from `maxSpeed` 80 µm/min) is three to
  six times the old 10–20 µm: more joins between different cells in dense movies. 
- **P4.** HMM on ubiTom: agreement with R within the spread R shows against itself.
- **P5.** T cell counts from `cpsam_v2` within 20% of old.
- **P6.** Flow and `cpsam_v2` give different DC masks but the same ranking of gBT and gDT by DC contact time.
- **P7.** The U1 treatment comparison, mean T cell speed per mouse, keeps R's direction in arms A, C and D (too few
  mice in B). P0 computes R's effect and
  interval from the stored tables; if the interval includes zero, direction is reported and not scored.
- **P8.** ubiTom keeps the printed order in every arm: lymph node faster than white pulp.
- **P9.** HSV, on mouse means: gDT are at least 20% slower than naive on day 1 and 2, gBT less than 10% slower on
  day 1 and at least 20% on day 2. Published (mean of movies, naive / day 1 / day 2:
  gDT 10.5 / 6.8 / 5.6, gBT 9.6 / 9.5 / 6.7 µm/min).
- **P10.** LCMV: the share of T cells whose closest neighbour is a DC is higher for clustered than non-clustered
  T cells in every scored image. "DC" is the XCR1+ DC, as published. Candidates are one
  list that both staining panels can gate (3 images lack CD11c and CD11b), without the P14 cells, fixed before gating.

A failed prediction is reported as it is. P3 failing the way it predicts is a reason to revisit a default,
decided on development movies only.

## Reporting rules

- **Unit = mouse**, movies nested in mice. Cells and tracks are never the n.
- Effect sizes with intervals. With 2–7 mice per group, "no significant difference" is not evidence of
  agreement and is not written as such.
- Every movie that fails is listed with its reason. None is dropped after scoring starts.
- Code version, settings and seeds frozen per phase. A fix made because of a result means rerunning that
  phase for all movies.
- Run time and peak memory recorded for every new-version step: the protocol needs a timing table. The old
  runs were on a cluster, so there is no speed comparison.

## Phases

Each stands alone and is reported whether or not the next runs.

- **P0 — Freeze.** Decisions below. Count XCR1-Venus and ubiTom mice. List prior exposure. Recover HMM
  settings where possible. Recover tracking settings from older
  run logs on the drive if any exist. Fix the movie lists and this plan's predictions in a commit.
- **P1 — Measures (arm A).** Short: the formulas are already pinned to celltrackR. Checks the task, table layout and
  calibration on every set, plus shape. Tables only; no images.
- **P2 — HMM and clustering (arm A).** ubiTom white pulp first, with noise floors.
- **P3 — Interactions and static (arm A).** Contacts, aggregates, neighbours, regions, branching. Reads masks
  from the drive.
- **P4 — Tracking (arm B).** Tables with a saved filter only (trap 6). One extra run changes only the
  search radius back to R's, to test P3.
- **P5 — Segmentation (arm C).** Development movies, DC arms, then T cells.
- **P6 — Whole workflow (arm D).** One development movie end to end first, for time and disk. Then
  XCR1-Venus, then HSV, ubiTom, U1.
- **P7 — Write-up.** One figure per question, the timing table, entries in `docs/validation/runs/`, maturity
  records updated by the maintainer.

**Stop rules**
- P1 shows an unexplained difference above P1's tolerances on the clean subset → stop and trace. Everything after it
  uses those measures.
- P6: if the test movie shows a set needs more disk or time than the lab GPU machine allows, run one movie per mouse.

## Running it

- Headless, in an isolated dev dir and projects folder, never the maintainer's live projects. Setup as in
  `scripts/agent_eval/setup_project.jl`. Scripts in `scripts/benchmark_r/`,
  scoring through `scripts/agent_eval/score.py` (`score_tracking`, `score_states`, `score_contacts`,
  `mask_overlaps`, `pq_3d`), extended where it assumes a planted key.
- The drive is **read only** for this work. `migrateLegacy` with `mode=symlink` for A and B avoids copying
  images, but skips the axis upgrade: try one linked image through a mesh step first, and copy if it fails. C and D write new stores, so they run set by set.
- **Storage and compute** (tested 2026-12-23). Archive on the staging share,
  path in the private copy (9.7 TB free): raw data, finished results. It is too slow to
  run on (about 30 MB/s for one large file, 12–16 MB/s for small image chunks) and refuses symlinks. Runs go on
  the lab GPU machine's own disk (811 GB free, RTX A4500), one set at a time, copied back when done. The
  share is not mounted there yet.

## Open decisions

1. **Can the ubiTom raw movies be deposited?** All sets are used (decided 2026-12-23). Without
   the deposit, readers can repeat XCR1-Venus, HSV and LCMV but not the 3-photon part. *Recommended: ask the lead contact, and in the
   same message ask about showing the unpublished sets early.*
2. **Install the old R packages** in a separate environment? Only to measure how much R's HMM and clustering vary
   between their own runs. *Recommended: yes.*

## Out of scope

- Comparison with other software (Imaris, TrackMate). A reviewer may ask; it is a separate benchmark.
- Porting calcium peaks, or making the new version load the old DC model.
- Any claim that the new segmentation is better. It would need hand labels.
- Any claim that the R version was wrong, beyond the frame interval in trap 4.
