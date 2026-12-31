# Methods audit · `behaviour.motif_discovery` · 2026-12-25

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P2.
**Code:** audited at `38ada7a9a` (origin/main); the hashes below are of the PR that adds this entry, re-read after main moved to `e81dfe45c`.
**Verdict:** the old sentence ("recurring movement motifs … were found in … tracks with STUMPY") was true and
left out everything a reader needs. The search finds a planted pattern at its place and length, on its own track
only. Three things matter to someone publishing: classes are grouped on turning angle almost alone, because the
distances use unscaled degrees (#3401); a run returns classes whether or not anything recurs; and a pattern each
track shows once isn't found (#3052, known), though `purpose` promised patterns "shared across tracks". The
per-track `motif.sequence` repeats a motif once per frame (#3402). None is fixed here (Decision 6) and no result
changes in this PR. *Target classes* and *Lock resolution* do nothing, and their tips now say so. Detail below
Methods resolution is in [`docs/DATAMODEL.md`](../../DATAMODEL.md) → *Motif discovery output*.

**Re-read 2027-01-01**, when #3401 was fixed: row 21 and H7 describe the code before that. Speed and turning angle
are now z-scored and each HMM state is its own 0/1 series before the DTW. The text says so for runs from 0.2.16 on, and
keeps the old sentence for earlier ones; the test is now `test_classes_follow_each_measure`.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

The search and the DTW run in pinned packages. Their `pixi.toml` pins are lower bounds, so a lockfile bump
within them doesn't make this audit stale; it read stumpy 1.14.1, dtaidistance 2.5.1, scanpy 1.12.6 and
leidenalg 0.12.0. The QC note (row 10) isn't hashed: `QC_TEXT` holds every task's notes.

```methods-audit
task: behaviour.motif_discovery
9f6500a3ac34  app/src/tasks/behaviour/motif_discovery.json#methodsText
ee79c42a2b32  app/src/tasks/behaviour/motif_discovery.json#purpose
43d6b35abcee  app/src/tasks/behaviour/motif_discovery.json#useWhen
efe83d11f3c1  app/src/tasks/behaviour/motif_discovery.json#notWhen
f56abb991d6b  app/src/tasks/behaviour/motif_discovery.json#citations
9b9635fcbdd0  app/src/tasks/behaviour/motif_discovery.json#requires
bf8fdccd229f  app/src/tasks/behaviour/motif_discovery.json#params.label
942bb677465b  app/src/tasks/behaviour/motif_discovery.json#params.unit
e8c3b7fd797b  app/src/tasks/behaviour/motif_discovery.json#params.timeAs
f75e80d274bd  app/src/tasks/behaviour/motif_discovery.json#params.minFrames
b67ddab86b7d  app/src/tasks/behaviour/motif_discovery.json#params.min
a552864702ec  app/src/tasks/behaviour/motif_discovery.json#params.default
e33ba1467121  app/src/tasks/behaviour/motif_discovery.json#params.framesDefault
b8c6ce9370e2  app/src/tasks/behaviour/motif_discovery.json#params.tip
34f89afa426c  app/src/tasks/behaviour/motif_discovery/translate.jl:_MOTIF_MOTION_COLS
7f9809e0abe8  app/src/tasks/behaviour/motif_discovery/translate.jl:_motif_hmm_col
c4fb951ef433  app/src/tasks/behaviour/motif_discovery/translate.jl:_motif_window
398e99ea4297  app/src/tasks/behaviour/motif_discovery/translate.jl:_motif_task_params
fcd98b49c4c8  app/src/tasks/behaviour/motif_discovery/translate.jl:_motif_temporal
31b4857130e8  app/src/tasks/behaviour/motif_discovery/run.jl:parse_motif_discovery_params
eef0d529b417  app/src/tasks/behaviour/motif_discovery/run.jl:_run_task
6f11bb31467b  app/src/tasks/task/time_params.jl:time_param_frames
ebafb7d0f4f2  app/src/ai/methods_text.jl:_mr_frame_bounds
95dece1e5e73  app/src/tracking/motility/steps.jl:step_speeds
e05077498550  app/src/tracking/motility/steps.jl:step_turning_angles
d713be1aaf45  app/src/tracking/motility/steps.jl:_turn_angle
513d03a0ef41  app/src/qc.jl:_CLUSTER_SEED
1b15920781df  app/src/tasks/behaviour/motif_discovery_run.py:_per_track_mp
325d7d871e30  app/src/tasks/behaviour/motif_discovery_run.py:_grouping_features
1d2909ab3704  app/src/tasks/behaviour/motif_discovery_run.py:_extract_window
d7addd7b053e  app/src/tasks/behaviour/motif_discovery_run.py:_pairwise_dtw
c730ea85000e  app/src/tasks/behaviour/motif_discovery_run.py:_leiden_cluster
4b2cc0ca2f01  app/src/tasks/behaviour/motif_discovery_run.py:_medoid_distances
7a283f9d655b  app/src/tasks/behaviour/motif_discovery_run.py:run
303830bf3285  pixi.toml#pypi-dependencies.stumpy
9484bfd6b6cf  pixi.toml#pypi-dependencies.dtaidistance
39562ba82407  pixi.toml#pypi-dependencies.leidenalg
```

## Claims

Status: **match**, **drift**, **unstated**, **stated elsewhere**, as in the
[`afCorrect` entry](2026-12-21-methods-audit-af-correct.md). `run.py` = `app/src/tasks/behaviour/motif_discovery_run.py`,
`tr` / `run.jl` = `motif_discovery/translate.jl` / `run.jl` beside it. New tests are in `test_motif_discovery_runner.py`.

### C1 — the spec as it stood

| # | Claim | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | Recurring motifs found with STUMPY | `run.py:_per_track_mp`, `stumpy.mstump`, all-dimension profile | match | `test_instances_land_on_their_own_track_only` (four planted copies, exactly their frames labelled) |
| 2 | `purpose`: "short movement patterns shared across tracks" | each track is matched against itself; tracks meet only in the grouping | **drift**, **known #3052** | reworded, and a `notWhen` line added; `harness_behaviour.jl` `@test_broken` |
| 3 | `windowMin` in minutes is the motif's length | `time_param_frames`, `points`: 1.75 min at 15 s = 8 timepoints spanning 1.75 min | match | `time_params.jl` → *motif window in minutes* |
| 4 | Never under 3 timepoints | `time_param_frames` (`minFrames`); the report prints the bound | match; added to the tip | same testset |
| 5 | Every image needs the same frame interval | `tr:_motif_window`, to 1%; a window saved in frames runs over any mix | match | same testset |
| 6 | Tracks shorter than the window are skipped | `run.py:_per_track_mp` skips under window + 1, but a match needs 13 frames for an 8-frame window | **drift** | corrected; **new:** `test_a_track_needs_13_frames_for_an_8_frame_window` |
| 7 | Top K: the best matrix-profile positions are clustered | `run.py:run` (`survivors`) | match; reworded without jargon | **new:** `test_noise_fills_the_count_and_target_classes_changes_nothing` |
| 8 | Target classes: "approximate number … to aim for (hint only)" | read into a log line, used nowhere | **drift** | tip corrected; row 7's test |
| 9 | Lock resolution: "freeze Leiden resolution" | writes a timestamp; the resolution is the constant 0.5 (`tr:_motif_task_params`) | **drift** | tip corrected; by design per `MOTIF_DISCOVERY_PLAN.md` Decision 8 |
| 10 | QC note: "median confidence", "boundary fraction", "lock the resolution before comparing" | the first is a distance (lower is better), the second the share of labelled cells, and locking changes nothing | **drift** | note corrected |
| 11 | One HMM state column, or the only one present | `tr:_motif_hmm_col` | match | `typed_params.jl` |
| 12 | One segmentation; output lands on it | `run.jl:_run_task` | match | `tracking_hmm.jl` → *refuses populations from two segmentations* |
| 13 | Defaults 1.75 min, 100, 3, off; old runs 8 frames | `motif_discovery.json`, `parse_motif_discovery_params` | match | `typed_params.jl` |
| 14 | Citation Law 2019 | STUMPY | match | DOI checked on Crossref; Yeh 2017 (the multi-dimensional profile) and Sakoe & Chiba 1978 (DTW), used but not cited, are added; #3383 added scanpy and Leiden meanwhile |
| 15 | `motif.sequence`: `A_B_A_C`, the ordered classes of the instances (`DATAMODEL.md`, task header) | one entry per labelled frame, `run.jl:_run_task` | **drift** | both texts state it; **filed #3402**, from a saved real run: median 17 entries on tracks with a median of 4 instances |

### C2 — behaviour no text stated, now in the `methodsText`

| # | Behaviour | Code | Status | Test (C3) |
|---|---|---|---|---|
| 16 | The series are speed, turning angle and HMM state | `tr:_MOTIF_MOTION_COLS` | unstated → text | row 17's test |
| 17 | Each window is z-normalised, so size doesn't count | `mstump`'s default | unstated → text | **new:** `test_shape_matches_at_any_size_and_any_constant_state` |
| 18 | Matching is within a track, pooling is over the images | `run.py:run` | unstated → text | row 1's test |
| 19 | The K windows are kept however weak the match | no threshold in `run.py:run` | unstated → text | row 7's test |
| 20 | Leiden at a fixed resolution 0.5, on DTW distances | `run.py:_leiden_cluster`, `_pairwise_dtw` | unstated → text | row 7's test |
| 21 | The distances use unscaled measures, so the angle in degrees outweighs the rest | `run.py:_extract_window` | unstated → text; **filed #3401** | **new:** `test_classes_follow_the_angle_and_miss_the_state` |
| 22 | No test against chance | nothing in the task | unstated → text | row 7's test: noise fills the count |

Row 21, measured: on the labelled windows of two real runs (42 and 75), the full distance correlates 1.00 and 0.99
with the distance on angle alone, against 0.16 and 0.08 for speed and 0.34 and 0.20 for state. On planted patterns
that differ only in state, both kinds share classes with the angle in degrees and separate with the same angles in
radians.

### Stated elsewhere (Decision 7) — all in `DATAMODEL.md` → *Motif discovery output*

| # | Behaviour | Code |
|---|---|---|
| 23 | Any two windows of constant state match on state, whichever states they are | `mstump`; row 17's test |
| 24 | A window's match may overlap it: it must start more than a quarter window away | STUMPY's exclusion zone; row 6's test |
| 25 | A window with a missing value is skipped, so none spans a missing frame or holds a cell that didn't move | `steps.jl:_turn_angle`, `mstump`; **new:** `test_a_window_with_a_missing_value_is_skipped` |
| 26 | Overlapping windows of one pattern each count towards the K; a cell takes the one nearest its class medoid | `run.py:run` |
| 27 | `Motif 1` is the run's largest class; numbers don't carry over between runs | scanpy's Leiden orders by size |
| 28 | Fixed seed, up to 15 neighbours; the same input, in any row order, gives the same classes | `run.py:_leiden_cluster`; checked, not a test |

**Counts.** C1, 15 claims: 9 match, 6 drift (rows 2, 6, 8, 9, 10, 15). Unstated → text: 7. Stated elsewhere: 6.
Filed: 3 (#3401, #3402, and #3427 from the review: a re-run that finds no
motif in an image leaves the old `motif.sequence` there); known before: #3052, #3311. New tests: 5, each watched failing on changed code.

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | Nothing is shared across tracks in the search | audit | **held** — row 2 |
| H2 | A track needs more than one window | audit | **held** — planted check + test; row 6 |
| H3 | Target classes has no effect | audit | **held** — test; row 8 |
| H4 | Lock resolution has no effect | audit | **held** — row 9 |
| H5 | The QC note's words don't fit its numbers | audit | **held** — row 10 |
| H6 | `motif.sequence` is per frame | audit | **held** — read off a saved real run; row 15, #3402 |
| H7 | Grouping follows the angle alone | audit | **held** — real windows and planted check; row 21, #3401 |
| H8 | The report hides the 3-timepoint floor | audit | **dropped** — `_mr_frame_bounds` prints it; the audit's own "(at least 3 frames)" was removed again |
| H9 | Windows span missing frames | audit | **dropped** — the turning angle is missing there; row 25 |
| H10 | Neighbouring windows match each other trivially and fill the top K | audit | **dropped** — 8–10% of the top 100 on noise and on smoothed noise had an overlapping match |
| H11 | A track's motif labels can land on another track | audit | **dropped** — row 1's test |
| H12 | A re-run clears every motif column of the earlier one | commit result review (`result-ac6be000`, read, not run) | **missed by the audit** — `motif.sequence` can stay, #3427 |
| H13 | A comment on the window said the images share one matrix profile (row 18) | commit fanout review (`fanout-27d7d2e9`) | **held; missed by the audit** — corrected |
