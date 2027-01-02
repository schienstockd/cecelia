# Methods audit · `tracking.track_measures` · 2026-12-24

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P2 (track measures).
**Code:** audited at `603884a97`, re-read on `abe4c072c` (origin/main, after #3255 put the time settings in minutes); hashes and line numbers below are of the PR that adds this entry.
**Verdict:** the formulas match their definitions, and no measure is in the wrong unit. The text around them
didn't say enough. The Methods sentence named four kinds of measure without defining one, left out the
turning angle, and didn't say that a run can be measured in 2D or in 3D. It is rewritten from the code, and
`tracking.bayesian_track_measures` says the same words. The most important defect is in the automatic choice
between 2D and 3D: for cells that move at random it can drop real Z motion and call it jitter, which makes
speeds about a fifth too low (#3340). Five smaller defects are filed too (#3257, #3258, #3259, #3262, #3342).
No measure changes in this PR. Behaviour below Methods resolution is in
[`docs/TRACKING.md`](../../TRACKING.md) → *Track measures*.

The btrack linking is out of scope. Two defects in its half of the shared sentence are filed: #3260, #3261.

**Since then (2026-12-27):** #3257 and #3259 are fixed, and the tips and the hashes below were re-read
against the new code. Force recompute off reuses only measures made with the same settings and calibration,
with every approach column present; the approach index divides by the 3D path, and is left out when the
contact distances were measured at an earlier pixel size.
Rows 10 and 25 describe the code as audited.

**Since then (2026-12-29):** #3340 is fixed: auto leaves Z out only when at least half of its step variance is
jitter, told from random motion by the autocorrelation two steps apart. The Methods sentence, the tip and the
form advisory say so, and runs up to 0.2.15 keep the old caveat. Rows 6, 17 and 23 describe the code as audited.

An audit runs nothing, so there is no command, data or numbers section: the planted checks it ran are
named in the tables, and the ones worth keeping are tests.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

Functions by span, callees included; spec fields by value.

```methods-audit
task: tracking.track_measures
29ed224cd038  app/src/tasks/tracking/track_measures.json#methodsText
e7d0f593728a  app/src/tasks/tracking/track_measures.json#purpose
a22b18f7aef4  app/src/tasks/tracking/track_measures.json#useWhen
d75fffb3ce25  app/src/tasks/tracking/track_measures.json#notWhen
3600e2f030a5  app/src/tasks/tracking/track_measures.json#citations
8ce1be3819fa  app/src/tasks/tracking/track_measures.json#requires
35a42fd6c473  app/src/tasks/tracking/track_measures.json#params.label
646a82c4f98b  app/src/tasks/tracking/track_measures.json#params.default
f53014c3e773  app/src/tasks/tracking/track_measures.json#params.unit
d6739c9d009c  app/src/tasks/tracking/track_measures.json#params.tip
ac5730964631  app/src/tasks/tracking/bayesian_track_measures.json#methodsText
eddab9eae2ab  app/src/tasks/tracking/bayesian_track_measures.json#purpose
f3d8028e3109  app/src/tasks/tracking/bayesian_track_measures.json#useWhen
19783c9030f9  app/src/tasks/tracking/bayesian_track_measures.json#notWhen
4f53cda18c2b  app/src/tasks/tracking/bayesian_track_measures.json#citations
86672b0e058c  app/src/tasks/tracking/track_measures.jl:parse_track_measures_params
ec9c315a0a8e  app/src/tasks/tracking/track_measures.jl:_load_tracks_with_labels
58ebec6c1d87  app/src/tasks/tracking/track_measures.jl:_TRACK_AGG_COLS
ce67f6ebe7c1  app/src/tasks/tracking/track_measures.jl:_track_measures_cached
f985d2e95d89  app/src/tasks/tracking/track_measures.jl:_collapse_to_2d
8a072a72b631  app/src/tasks/tracking/track_measures.jl:_lag1
3071f82e3296  app/src/tasks/tracking/track_measures.jl:_detect_motion_dims
a3a9e248ddf0  app/src/tasks/tracking/track_measures.jl:_z_jitter
7a5f0e1eb96a  app/src/tasks/tracking/track_measures.jl:detect_motion_dims
6a3bf983461a  app/src/tasks/tracking/track_measures.jl:_motion_dims_from_axes
ebd79255c25d  app/src/tasks/tracking/track_measures.jl:_run_task
59c4b7b7d8f0  app/src/tasks/tracking/track_measures.jl:measure_track_files
5fd1521e89b5  app/src/tracking/track_types.jl:Track
3b9d93b0cf31  app/src/tracking/track_types.jl:TRACK_AXES
149744f93df6  app/src/tracking/track_types.jl:_track_axis_cols
0114051c1627  app/src/tracking/motility/measures.jl:_disp_from_first
449f450e7721  app/src/tracking/motility/measures.jl:track_length
fda2804b2886  app/src/tracking/motility/measures.jl:track_duration
d9df1e0f13ee  app/src/tracking/motility/measures.jl:track_speed
ca0c42a9ee33  app/src/tracking/motility/measures.jl:track_displacement
a19feedffee1  app/src/tracking/motility/measures.jl:max_displacement
aee284e5123e  app/src/tracking/motility/measures.jl:track_straightness
8a31ac6888f8  app/src/tracking/motility/measures.jl:track_displacement_ratio
ba6ecafad713  app/src/tracking/motility/measures.jl:track_outreach_ratio
4cc81b2913f2  app/src/tracking/motility/measures.jl:track_overall_angle
2abb8be1f46b  app/src/tracking/motility/measures.jl:track_mean_turning_angle
42ed4003ef09  app/src/tracking/motility/measures.jl:track_asphericity
862a981011b7  app/src/tracking/motility/steps.jl:_is_gap_step
f1a6440ec5dd  app/src/tracking/motility/steps.jl:step_table
32cb88be14e6  app/src/tracking/motility/steps.jl:_step_angle
d713be1aaf45  app/src/tracking/motility/steps.jl:_turn_angle
95dece1e5e73  app/src/tracking/motility/steps.jl:step_speeds
e05077498550  app/src/tracking/motility/steps.jl:step_turning_angles
87855139cb25  app/src/tracking/motility/steps.jl:_FRAME_TOL
9704e57d0d36  app/src/tracking/track_windows.jl:window_measures
4f629851dd06  app/src/tracking/track_windows.jl:_finite_median
0514e7e8c063  app/src/tracking/track_windows.jl:window_span
62f7a56c4520  app/src/tracking/track_windows.jl:track_window_measures
eb12a400e0c5  app/src/tracking/track_approach.jl:step_approach
c331f076a5dd  app/src/tracking/track_approach.jl:approach_index
61f39644dce9  app/src/tracking/track_approach.jl:approach_measures
6eab25f08f1d  app/src/model/image.jl:img_physical_sizes
132aeabaf0f7  app/src/model/image.jl:frames_in
5190db024f04  app/src/model/image.jl:length_unit_um
251529d52f0b  app/src/model/image.jl:time_unit_seconds
93c3b95f1118  app/src/label_props.jl:scale_centroids!
779872e0b677  app/src/qc.jl:track_measures_qc_findings
07234cd61bd2  python/cecelia/utils/tracking_utils.py:write_track_props
4869aa23d224  app/src/model/image.jl:physical_size_for_axis
5add19a544c8  app/src/model/image.jl:_LENGTH_UNIT_UM
4dd05ff82d92  app/src/model/image.jl:_TIME_UNIT_S
80b3283fdac9  app/src/tracking/track_approach.jl:approach_columns
```

## Claims

Status: **match**, **drift**, **unstated**, **stated elsewhere**, as in the
[`afCorrect` entry](2026-12-21-methods-audit-af-correct.md). `tm` = `app/src/tasks/tracking/track_measures.jl`,
`ms` = `app/src/tracking/motility/measures.jl`, `st` = `app/src/tracking/motility/steps.jl`,
`tw` = `app/src/tracking/track_windows.jl`.

### C1 — the spec as it stood

| # | Claim | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | "Speed … computed for each track" | `ms:41`, path length over duration | match | `Track measures (celltrackR golden)`; `harness phase 1` (planted speeds in µm/min) |
| 2 | "displacement" | `ms:52`, first to last position | match | same goldens |
| 3 | "straightness" | `ms:78`, displacement over path length | match | same goldens |
| 4 | "shape measures" | `ms:153`: one measure, the asphericity of the track's positions. Nothing about the cell's shape | **drift** (reads as cell shape) | text names it; same goldens |
| 5 | `purpose`: speed, turning angle and **displacement per cell** | `tm` `_run_task`: per cell only speed and angle; displacement only with a window set | **drift** | purpose corrected |
| 6 | Motion dimensions tip: "auto detects and recommends" | `tm:297`: auto also applies its choice, per image | match, but says too little | tip now says what to do for cells moving at random |
| 7 | `useWhen`: "Re-measure in 2D when Z steps are only segmentation jitter" | `tm:306` drops Z before any measure | match | `motion dimensionality detection (2D vs 3D)` |
| 8 | Window tip: fixed span, 0 = off | `tw:37`, `tw:83` | match | `window_measures — trailing, fixed span in minutes, truncated windows are NaN` |
| 9 | Window label and unit: min | `app/src/model/image.jl:986` (min per frame), `:997` (`frames_in`, whole frames rounded down) | match | `window_span — whole frames only` |
| 10 | Force recompute tip: "Recalculate even where measures already exist" | `tm:106`: with it off, a changed setting is ignored | match, but hides a defect | tip says so; **filed #3257** |
| 11 | Defaults: auto, 0, on | same in the spec and `parse_track_measures_params` | match | `typed_params.jl` |
| 12 | Citation Wortel et al. 2021, doi:10.1016/j.immuno.2021.100003 | the measures are celltrackR's, except where `TRACKING.md` lists a deviation | match | DOI checked against Crossref 2026-12-22; goldens from celltrackR 1.2.2 |
| 13 | Composite: "speed, displacement, straightness and shape measures" and `useWhen` "speed, angle and displacement" | runs this task (`composite`) | drift as row 4; `useWhen` match | same sentence as row 4; **new:** `Methods report — track measures state what each setting ran` compares the two |
| 14 | Form advisory: "**Path straightness** is … in-plane vs … once z is included" | `tm` `_detect_motion_dims`: `persist2D` / `persist3D` are the mean cosine of the turning angle | **drift** | advisory corrected |
| 15 | Form advisory: "z carries **real migration**", also when 3D was kept because Z was unclear | `tm:217` is the only branch that found migration; `tm:215` and the last line didn't | **drift** | advisory corrected; assertion added to `carries a SEPARATE z-quality flag` |

### C2 — behaviour no text stated, now in the `methodsText`

| # | Behaviour | Code | Status | Test (C3) |
|---|---|---|---|---|
| 16 | All measures are in 3D or all in the XY plane; auto decides per image | `tm:297`, `tm:306` | unstated → text | **new:** `track measures: auto measures in the plane it detected, per image` |
| 17 | Auto drops Z where its check judges it to be jitter, and where no track has 4 positions (#3262); unclear images stay 3D; random motion in 3D can be misjudged | `tm:221` | unstated → text; **filed #3340** | `motion dimensionality detection (2D vs 3D)`; **new:** `motion dimensionality: unclear or too little data stays 3D at low confidence`, `RESULT-REVIEW result-28bc916e` (two files) |
| 18 | Mean turning angle between consecutive steps; steps across a missing frame or without movement left out | `st:90`, `ms:130` | unstated → text | `GAP with its frame interval`, `the gap rule's edges`, `Track measure edge cases (celltrackR golden)` |
| 19 | A missing frame is bridged by a straight line in path length and speed | `st:36`, `ms:21` | unstated → text | `GAP with its frame interval` |
| 20 | Speed and turning angle per step | `st:101`, `st:120` | unstated → text | `Track measures (celltrackR golden)` |
| 21 | With a window: speed, displacement and straightness over the window ending at each position, whole frames, no value without full cover | `tw:37`, `tw:71` | unstated → text | `window_measures — …` (three testsets), `track_window_measures — …` |

### Stated elsewhere (Decision 7) — all in `TRACKING.md` → *Track measures*

| # | Behaviour | Code |
|---|---|---|
| 22 | The other measures (duration, displacement and outreach ratio, overall angle), and when each can't be computed | `ms` |
| 23 | The auto cut-offs, and where they fail: random motion (#3340), no track of 4 positions (#3262) | `tm:207`–`tm:221` |
| 24 | 3D forced on a 2D segmentation records 3D (#3258) | `tm:297` |
| 25 | Approach measures use the contacts task's 3D distance even in 2D (#3259) | `app/src/tracking/track_approach.jl:133` |
| 26 | One frame interval for the whole movie; a Z-stack with no Z spacing runs at 1 µm per plane, with a warning | `tm:69`, `app/src/model/image.jl:986` |
| 27 | The track's windowed value is the median over its positions | `tw:83` |
| 28 | Applying track corrections re-measures with auto and no window (#3342) | `trackOpsRun.ts:51`, since removed |
| 29 | The diagnostics use every axis, whatever `dims` says | `app/src/tracking/track_diagnostics.jl` `track_diagnostics_for` |

### Drift in docs, comments and messages — fixed here (no output changes)

| # | Text | Said | Code does |
|---|---|---|---|
| 30 | *The `Track` struct* | time in seconds | minutes |
| 31 | *The `Track` struct* | without physical metadata the measures "stay correct, just unscaled" | no pixel size or frame interval: the run is refused; no Z spacing: 3D measures are distorted |
| 32 | *Units* | the frame interval is in seconds | converted from the recorded unit |
| 33 | `img_physical_sizes` and `img_is_calibrated` docstrings | without metadata the measures stay correct in pixel units | as row 31 |
| 34 | The auto log line and the form's advisory | Z "is" jitter, "≤ 0", 2D strongly advised | the check accepts up to 0.1, and random motion passes it (#3340) |

**Counts.** C1, 15 claims: 10 match, 5 drift (rows 4 and 13, the same sentence, 5, 14 and 15). Unstated → text: 6. Stated elsewhere: 8. Doc and
comment drift: 5. Filed: #3257, #3258, #3259, #3262, #3340, #3342, and for btrack #3260, #3261. New tests: 5 Julia testsets and one
frontend assertion.

**Can the tests fail?** Run against changed code: speed over positions instead of time, straightness from the
largest displacement, asphericity with d² for d(d−1), turns across a gap kept, the window not rounded, and the 2D/3D
choice fixed either way. Each change failed the tests named above.

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | "Shape measures" reads as cell shape | audit | **held** — row 4 |
| H2 | Displacement isn't a per-cell measure | audit | **held** — row 5 |
| H3 | The advisory calls mean cosine "straightness" | audit | **held** — row 14 |
| H4 | The advisory claims real migration when Z was unclear | audit | **held** — the fixture movie has a Z autocorrelation of −0.36 and is kept in 3D; row 15 |
| H5 | Force recompute off ignores a changed setting | audit | **held** — planted check (3D, then 2D: same speeds); #3257 |
| H6 | 3D on a 2D segmentation is recorded as 3D | audit | **held** — planted check; #3258 |
| H7 | The approach index mixes 3D and in-plane lengths | audit | **held** — planted check (0.97 → 1.0); #3259 |
| H8 | Tracks under 4 positions lose Z without an assessment | audit | **held** — planted check; #3262 |
| H9 | Auto drops Z for cells moving at random in 3D | the audit's own new test, which failed | **held** — 200 seeds per case: 2D in about half the runs without localisation noise, in all with it; #3340 |
| H10 | The audit's own draft sentence and tip: unclear cases stay 3D, and 2D means Z "looked like jitter" | audit, on H9 | **audit wrong** — sentence and tip rewritten before review; row 17 |
| H11 | A missing Z spacing is silently read as 1 µm | audit | **dropped** — by design (`docs/MODULES.md` → *`scale`*): logged, stamped on the run and in QC |
| H12 | The time axis is in the wrong unit, as the `Track` text says | audit | **dropped** — the code is in minutes; only the doc was wrong, row 30 |
| H13 | "Gaps of up to …" is untrue of the final tracks | audit | **held**, btrack's half — #3260 |
| H14 | A run on the whole segmentation gets no sentence | audit | **held**, btrack's half — planted check; #3261 |
| H15 | The audit's own new sentence: an image with no persistence in Z is measured in 2D | commit result review (`result-28bc916e`, reproduced) | **audit wrong** — the fixture movie's Z reverses and stays 3D; sentence corrected, row 17 |
| H16 | Track corrections re-measure under other settings | commit fanout review (`fanout-a20820e3`) | **held; missed by the audit** — read in the code; #3342 |
| H17 | The log line and advisory claim more than the check shows | commit fanout review (`fanout-aedd6c80`, `fanout-87ee65a4`) | **held; missed by the audit** — row 34 |
| H18 | The `img_physical_sizes` docstring repeats row 31 | commit fanout review (`fanout-97955001`) | **held; missed by the audit** — row 33 |
| H19 | The corrected sentence from H15: XY only without Z extent or where Z was judged to be jitter | commit result review, second round (`result-28bc916e`, reproduced) | **audit wrong** — H8 is a third case, and the sentence left it out; added, row 17 |
| H20 | A code comment and `MODULES.md` still say Z is dropped only when it is clearly jitter | commit fanout review, second round (`fanout-46f32dea`, `fanout-9ac968a1`) | **held; missed by the audit** — corrected with row 34 |
