# Methods audit · `cleanupImages.driftCorrect` · 2026-12-22

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P1 (second pilot, the kill test).
**Code:** audited at `cf9b456a1` (origin/main); hashes and line numbers below are of the PR that adds this entry.
**Verdict:** the text had drifted. The Methods sentence named the wrong correlation for the default
setting, gave a smoothing σ that isn't a gaussian σ, stated smoothing when it was off, and described the
rotation limit as per frame when it counts from the first frame. It left out the per-plane mode, the
interpolation, the whole-pixel placement and the zero padding. The sentence is rewritten from the code.
Two result-changing defects turned up while checking the tips and are filed, not fixed (Decision 6): at
the default smoothing, back-and-forth motion stays in the movie and QC doesn't show it (#3249), and
multi-lag doesn't follow motion that reverses every frame or two (#3250). No pixel changes in this PR.
Behaviour below Methods resolution is in [`docs/CLEANUP.md`](../../CLEANUP.md) → *Drift correction*.

**Fixed 2026-12-28:** #3249 (motion smoothed away is reported in QC; the default smoothing is unchanged).
Line numbers below are the original audit's.

**Fixed 2026-12-29:** #3250 (multi-lag refits almost without its prior where the prior overruled agreeing
pairs), and the Per Z-plane tip no longer sends people to Chain. The hashes are of that change.

An audit runs nothing, so there is no command, data or numbers section: the planted checks it ran are
named in the tables, and the ones worth keeping are tests.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

Functions by span, callees included; spec fields by value. `DriftCorrectParams` counts under
`DRIFT_RESIDUAL_WARN_PX`, the definition before it.

```methods-audit
task: cleanupImages.driftCorrect
f8d477bebb28  app/src/tasks/cleanupImages/drift_correct.json#methodsText
ce5d3860e02a  app/src/tasks/cleanupImages/drift_correct.json#purpose
0cb52cbac51a  app/src/tasks/cleanupImages/drift_correct.json#useWhen
750153933e6d  app/src/tasks/cleanupImages/drift_correct.json#notWhen
0911a8e38c00  app/src/tasks/cleanupImages/drift_correct.json#citations
6e3a828b008a  app/src/tasks/cleanupImages/drift_correct.json#params.label
1b637eb0f20d  app/src/tasks/cleanupImages/drift_correct.json#params.default
40bdc679b455  app/src/tasks/cleanupImages/drift_correct.json#params.options
6ddfda4e2bd8  app/src/tasks/cleanupImages/drift_correct.json#params.tip
aa4638508789  app/src/tasks/cleanupImages/drift_correct.json#params.showIf
b9cf9adcabc5  app/src/tasks/cleanupImages/drift_correct.jl:DRIFT_RESIDUAL_WARN_PX
3c7e3469c951  app/src/tasks/cleanupImages/drift_correct.jl:parse_drift_correct_params
fc6170dbd233  app/src/tasks/cleanupImages/drift_correct.jl:_drift_qc_findings
ef16e90c3a9e  app/src/tasks/cleanupImages/drift_correct.jl:_drift_qc_metrics
3c2df333cbd0  app/src/tasks/cleanupImages/drift_correct.jl:_run_task
dc63aee4a47a  app/src/model/image.jl:channel_indices
e3d4e312469d  app/src/tasks/importImages/omezarr/partial_timepoint.jl:kept_partial_timepoint
6febdb5a86d9  app/src/tasks/cleanupImages/drift_correct_run.py:run
06ad0cd4e49b  app/src/tasks/cleanupImages/drift_correct_run.py:_held_timepoint
5279374b8e6f  python/cecelia/utils/correction_utils.py:DRIFT_DEFAULT_MAX_LAG
9ec1e9569215  python/cecelia/utils/correction_utils.py:DRIFT_DEFAULT_SMOOTHNESS
2d1b0389cb3f  python/cecelia/utils/correction_utils.py:DRIFT_DEFAULT_MAX_ANGLE
a236675133d7  python/cecelia/utils/correction_utils.py:DRIFT_TASK_SMOOTH_SIGMA
a524c931a81e  python/cecelia/utils/correction_utils.py:DRIFT_QUALITY_GATE
2500319c309b  python/cecelia/utils/correction_utils.py:_drift_frame
8158a5c6b1c2  python/cecelia/utils/correction_utils.py:_pair_quality
5aaa4b9c3d53  python/cecelia/utils/correction_utils.py:_spectrum_energy
a7077441fa2a  python/cecelia/utils/correction_utils.py:_quality_gate
e88f834c12f8  python/cecelia/utils/correction_utils.py:_unbridged_frames
8bee3af3410c  python/cecelia/utils/correction_utils.py:_drift_pair_measurements
268c082e36d1  python/cecelia/utils/correction_utils.py:_drift_pair_measurements_per_plane
aa344a85208b  python/cecelia/utils/correction_utils.py:_solve_drift_trajectory_per_plane
64be25693298  python/cecelia/utils/correction_utils.py:_solve_drift_trajectory
8c14cb08de02  python/cecelia/utils/correction_utils.py:drift_residuals
dc290f204211  python/cecelia/utils/correction_utils.py:_smooth_positions
d37da016419c  python/cecelia/utils/correction_utils.py:_trajectory_steps
fae86571653f  python/cecelia/utils/correction_utils.py:_estimate_drift_per_plane
14f0545ba6b0  python/cecelia/utils/correction_utils.py:estimate_drift
73fa12a67fa6  python/cecelia/utils/correction_utils.py:_hold_unmeasured_ends
c742938e0782  python/cecelia/utils/correction_utils.py:_hold_last_position
8d60e8457cd0  python/cecelia/utils/correction_utils.py:_estimate_drift
c2cc1f079088  python/cecelia/utils/correction_utils.py:_rigid_pyramid
6b3ce65ae80e  python/cecelia/utils/correction_utils.py:_rigid_centre
c666ca8778cf  python/cecelia/utils/correction_utils.py:_interpolate_rigid_gaps
a2f4e0694535  python/cecelia/utils/correction_utils.py:_sitk_rigid_pair
e24a96a769e5  python/cecelia/utils/correction_utils.py:sitk_estimate_rigid
3284fac6c70f  python/cecelia/utils/correction_utils.py:shifts_summary
90ffd1f80dd5  python/cecelia/utils/correction_utils.py:correction_im_shape
c7b2fd89eea0  python/cecelia/utils/correction_utils.py:correction_first_im_pos
7f0753551c16  python/cecelia/utils/correction_utils.py:drift_correct_shape
1d48d0d9d4cb  python/cecelia/utils/correction_utils.py:drift_frame_slices
fa34c936f313  python/cecelia/utils/correction_utils.py:drift_correct_shape_per_plane
6b0511919d40  python/cecelia/utils/correction_utils.py:drift_frame_slices_per_plane
2d6109ba65ca  python/cecelia/utils/correction_utils.py:drift_correct_im_per_plane
865f8558ff03  python/cecelia/utils/correction_utils.py:drift_correct_im
66bf6ec290e4  python/cecelia/utils/correction_utils.py:_rigid_transform
acb57448026c  python/cecelia/utils/correction_utils.py:_rigid_frame_bbox
7852900f1a17  python/cecelia/utils/correction_utils.py:rigid_correct_geometry
d38e8ebf4c6a  python/cecelia/utils/correction_utils.py:rigid_correct_im
a963c00b6b0c  python/cecelia/utils/correction_utils.py:DRIFT_REFIT_PX
bd337f99fad6  python/cecelia/utils/correction_utils.py:DRIFT_REFIT_SMOOTHNESS
5c578262e46c  python/cecelia/utils/correction_utils.py:_pair_misfit
21bf121f4ee1  python/cecelia/utils/correction_utils.py:_fit_drift_trajectory
```

## Claims

Status: **match**, **drift**, **unstated**, **stated elsewhere**, as in the
[`afCorrect` entry](2026-12-21-methods-audit-af-correct.md). `cu` = `python/cecelia/utils/correction_utils.py`.

### C1 — the spec as it stood

| # | Claim | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | `purpose`: "Remove whole-frame drift between timepoints" | `cu:1628` (one shift per frame), `cu:1553` (per plane) | match | — |
| 2 | "corrected on {driftChannel}" | `drift_correct.jl:217` → `cu:357`; the shift goes to every channel | match | text now says *estimated on* |
| 3 | Multi-lag and chain: "by **phase** cross-correlation" | `cu:476`, `cu:547`: `normalization=None` unless *Phase* is picked, which is plain cross-correlation | **drift** at the default | text follows `driftNormalisation`; **new:** `test_default_is_cross_correlation_and_phase_is_whitened` (a bright blob moving over a still texture: cross-correlation follows the blob, phase correlation the texture) |
| 4 | "between frames up to {driftMaxLag} frames apart" | `cu:471` | match | **new:** `test_the_pairs_are_every_frame_gap_up_to_the_lag` |
| 5 | Chain: "between consecutive frames" | `cu:993` | match | same test |
| 6 | "by rigid registration in SimpleITK" | `cu:1141` | match | `test_recovers_a_known_rotation_and_translation` |
| 7 | "rotation **capped** at N° **per frame**" | `cu:1273` fits against frame 0, `cu:1278` compares that angle; past it the fit is discarded, not clamped | **drift** | text, label, figure row and QC text corrected; **new:** `test_the_cap_is_on_rotation_from_the_first_frame` (1° per frame, limit 2.5° → frames 3–5 dropped) |
| 8 | "smoothed (σ = N frames)" | `cu:733`, `cu:739`: Savitzky–Golay, order 2, window 4σ + 1, cut at jumps. At σ = 6 its −3 dB point is that of a gaussian of σ ≈ 3.1 frames | **drift** (unit matches, filter doesn't) | text names filter and window; **new:** `test_is_a_quadratic_fit_over_4_sigma_plus_1_frames`, and for the window's limits (H14) `test_the_sentence_states_the_window_that_ran` |
| 9 | "smoothed (σ = 0 frames)" when smoothing is off | `cu:705` returns the input at σ ≤ 0 | **drift** | fragment shown only above 0 (new `above` operator of `showIf`); **new:** `Methods report — drift correction states what each setting ran` |
| 10 | Defaults: multi-lag, None, 3, 5°, 6, off, 0 | same in `drift_correct.json`, `parse_drift_correct_params`, `run` | match | `typed_params.jl` |
| 11 | Channel tip: "used for phase cross-correlation" | rigid uses it too, without correlation (`cu:1187`) | **drift** | tip corrected |
| 12 | Estimator options and tip: multi-lag and chain translation only, rigid also in-plane rotation | `cu:1198` | match | `test_handles_a_3d_movie_with_in_plane_rotation` |
| 13 | Normalisation tip: Phase whitens the spectrum | `cu:476` | match | row 3's test |
| 14 | Max frame gap label and tip | `cu:471`, `cu:592` | match | `test_robust_fit_outvotes_a_corrupted_frame` |
| 15 | Max rotation tip: "its rotation is predicted from neighbours" | `cu:1107`: the shift too | **drift** | tip corrected |
| 16 | Smoothing tip: "keeps stage bumps and **real drift**" | bumps yes (`cu:743`); motion faster than the window no | **drift** | tip corrected, stated in the text; **new:** `test_fast_oscillation_is_smoothed_out_of_the_shifts`; **filed #3249** |
| 17 | Per Z-plane tip and `useWhen`: for breathing shear | the measurement is per plane, but breathing faster than the window is smoothed out (#3249), and at a period of 2–3 frames the solver's prior outvotes it (`cu:592`) | **drift** at the defaults | tip says Chain with smoothing 0; `CLEANUP.md`; **filed #3250** |
| 18 | Z-plane coupling tip: "try 0.3, then 0.5" | `cu:806`, gaussian with σ in planes: at 0.3 a plane 10 px off moves 0.08 px | **drift** | tip and figure note corrected; **new:** `test_z_coupling_is_a_gaussian_in_planes` |
| 19 | Citation van der Walt et al. 2014, doi:10.7717/peerj.453 (multi-lag, chain) | `phase_cross_correlation` is scikit-image's | match | DOI checked against Crossref 2026-12-22 |
| 20 | Citation Lowekamp et al. 2013, doi:10.3389/fninf.2013.00045 (rigid) | `cu:1141` | match | DOI checked against Crossref 2026-12-22 |

### C2 — behaviour no text stated, now in the `methodsText`

| # | Behaviour | Code | Status | Test (C3) |
|---|---|---|---|---|
| 21 | Multi-lag combines all pairs by robust least squares | `cu:592` | unstated → text | `test_robust_fit_outvotes_a_corrupted_frame`, `test_inconsistent_measurements_are_what_actually_accumulate` |
| 22 | Per Z-plane: a separate X/Y shift for each plane, nothing in Z | `cu:490`, `cu:1498` | unstated → text | `test_per_plane_recovers_the_depth_ramp`, `test_writer_puts_the_shear_back` |
| 23 | Z-plane coupling is a gaussian across planes, on stacks of 3 or more | `cu:806` | unstated → text | row 18's test; **new:** `test_the_sentence_states_the_stacks_it_applies_to` (H15) |
| 24 | Rigid fits every frame to the first | `cu:1273` | unstated → text | row 7's test |
| 25 | Shifts applied in whole pixels, values copied | `cu:1421`, `cu:1520` | unstated → text | `test_refactor_is_bit_identical_to_the_original_loop`, `test_slices_are_exactly_the_non_zero_box` |
| 26 | Rigid resamples every channel by linear interpolation, so its intensities change | `cu:1890` | unstated → text | **new:** `test_every_frame_is_linearly_interpolated` |
| 27 | Canvas enlarged to fit all frames, zero where a frame has no data | `cu:1372`, `cu:1651` | unstated → text | `test_slices_are_exactly_the_non_zero_box`, `test_geometry_expands_the_canvas_and_produces_per_frame_bboxes` |

### Stated elsewhere (Decision 7) — all in `CLEANUP.md` → *Drift correction*

| # | Behaviour | Code |
|---|---|---|
| 28 | No reference channel picked → channel 0, with a `[WARN]` | `drift_correct.jl:217` |
| 29 | Low-correlation pairs set aside; frames with no measurement placed from neighbours or held at the ends (also QC `drift.unregistered_frames`); chain has neither check | `cu:416`, `cu:419`, `cu:928` |
| 30 | A shift over half the image reads as a smaller one the other way | `cu:476` (circular) |
| 31 | 1/100-voxel measurement; thresholds in voxels, one Z step = one pixel | `cu:445`, `cu:754` |
| 32 | Smoothing window at least 5 frames, stretches under 5 not smoothed, jump rule, rigid angles not smoothed | `cu:733`, `cu:754`, `cu:977` |
| 33 | Rigid: mean-squares metric, at least 4 planes, discarded frames interpolated or held, first frame resampled too | `cu:1187`, `cu:1253`, `cu:1107` |
| 34 | Per Z-plane stops on a 2D image and is ignored for rigid | `cu:997`, `drift_correct_run.py:78` |
| 35 | A kept partial last timepoint is left out of the estimate | `drift_correct_run.py:277` |
| 36 | Per-plane consistency number is taken after the Z coupling | `cu:817` |

### Drift in comments and tests — fixed here (no output changes)

| # | Text | Said | Code does |
|---|---|---|---|
| 37 | Comment in `_estimate_drift_per_plane` | residuals are on the unsmoothed solution | they include the Z coupling (row 36) |
| 38 | `_smooth_positions` docstring, first line | gaussian smoothing | Savitzky–Golay, as the same docstring says further down |
| 39 | `test_z_smoothness_rescues_a_signal_poor_plane` | coupling pulls a bad plane in | passed with the coupling switched off (σ = 0.3 and a 0.5 px allowance). Now σ = 1 and no allowance; fails without it |
| 40 | Comments on `DRIFT_TASK_SMOOTH_SIGMA`, `_smooth_positions` and `_estimate_drift` | the smoothing is nearly transparent on real motion | on slow motion only (row 16) |

**Counts.** C1, 20 claims: 11 match, 9 drift (rows 3, 7, 8, 9 in the Methods sentence; 11, 15–18 in tips).
Unstated → text: 7. Stated elsewhere: 9. Comment or test drift: 4. Filed: #3249, #3250. New tests: 10 (9 Python,
1 Julia testset), each watched failing on changed code.

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | The default is not phase correlation | audit | **held** — brute-force check + test; row 3 |
| H2 | The σ is not a gaussian σ | audit | **held** — frequency response + test; row 8 |
| H3 | σ = 0 is reported as smoothing | audit | **held** — row 9 |
| H4 | The rotation limit counts from frame 0 and discards, in text and label | audit | **held** — planted check + test; row 7 |
| H5 | The Max rotation tip leaves out the shift | audit | **held** — same test; row 15 |
| H6 | The channel tip is wrong for rigid | audit | **held** — row 11 |
| H7 | Z coupling at 0.3 does nothing | audit | **held** — planted check + test; row 18 |
| H8 | Default smoothing leaves fast motion in | audit | **held** — planted check + test; row 16, #3249 |
| H9 | Per Z-plane at the defaults doesn't correct breathing at every frame or two | audit | **held** — planted check; row 17, #3250 |
| H10 | The per-plane residual comment is wrong | audit | **held** — row 37 |
| H11 | The audit's own first reason in #3250 (the existing tests pass because they use 8 frames) | audit, then the plan review (`plan-89e31750`) | **half right** — most switch the prior off; the one that doesn't has 8 frames. Issue corrected. A cause, not a drift call |
| H12 | The rotation limit counting from frame 0 is a code defect | audit | **dropped** — `DRIFT_RIGID_PLAN.md` Decision 6 designs it that way; only the text was wrong |
| H13 | The per-plane writer misplaces frame 0 once smoothing moves it off the origin | audit | **dropped** — `cu:1520` places every frame by its absolute position, frame 0 included |
| H14 | The audit's own new sentence: a 4σ + 1 frame window in every run | commit result review (`result-9bcee8a1`, reproduced) | **audit wrong** — at least 5 frames, less on a short stretch, none under 5; sentence corrected, row 8 |
| H15 | The audit's own new sentence: Z coupling smooths across planes whenever it is on | commit result review (`result-c5986830`, reproduced) | **audit wrong** — not on 2 planes; sentence corrected, row 23 |
| H16 | `_smooth_positions` docstring calls the smoother gaussian | audit | **held** — row 38 |
| H17 | The Z-coupling test can't fail | audit | **held** — passed with the coupling off; row 39 |
| H18 | The smoothing comments call it transparent to real motion | commit fanout review (`fanout-0a331c46`) | **held; missed by the audit** — row 40 |

Also raised at commit: a run from before the Savitzky–Golay smoother is described with the new sentence
(`result-8fa2971a`, inferred). That was #3224, since fixed (`from` on those fragments).
