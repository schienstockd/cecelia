# Methods audit · `cleanupImages.smooth` · 2026-12-22

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P2.
**Code:** audited at `603884a97` (origin/main), with `coastal` at `77ae4d410`; the hashes below are of the PR
that adds this entry.
**Verdict:** the step had no `methodsText`; one is now written from the code. The arithmetic does what the
labels say, with units, order and axes as stated, but the option help promised more than the code gives at
the defaults. Two behaviours matter most to someone publishing: the default setting multiplies each image by
its own factor, so smoothed intensities aren't comparable between images (#3265), and *Farneback* doesn't
follow motion in dim images, the data the step is for (#3263). Also filed: *Gated* smooths less the more a
movie drifted (#3264), and the bilateral filter distorts floating-point images in 0–1 (#3266). None is fixed
here (Decision 6), and no pixel changes in this PR. Behaviour below Methods resolution is in
[`docs/CLEANUP.md`](../../CLEANUP.md) → *Smoothing*.
**Re-read 2026-12-28**, when #3263 and #3264 were fixed: rows 14 and 30 describe the code before that. The
text and the option help now say that dim images are scaled up for the flow estimate; the gate's noise and the
factor for the brightness range come from the data area.
**Re-read 2026-12-30**, when #3265 was fixed: row 24 describes the code before that. The factor is now recorded on
the store and divided out when intensities are measured; the text says so for runs from 0.2.16 on, and keeps the
old sentence for earlier ones.

An audit runs nothing on real data, so there is no command, data or numbers section: the planted checks it ran
are named in the tables, and the ones worth keeping are tests.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

Functions by span, callees included; spec fields by value. The filters themselves are in `coastal.smooth`
(another repo), so the pinned `coastal` revision stands for `spatial_smooth`, `temporal_smooth`, `noise_sigma`,
`gated_frames`, `flow_warped_frames` and their callees; any bump makes this audit stale. `SmoothParams` counts
under `task_output_effect`, the definition before it.

```methods-audit
task: cleanupImages.smooth
e760a51f29be  app/src/tasks/cleanupImages/smooth.json#methodsText
c577272d9c1d  app/src/tasks/cleanupImages/smooth.json#purpose
8daa02d4f9ce  app/src/tasks/cleanupImages/smooth.json#useWhen
4b649ad63cc6  app/src/tasks/cleanupImages/smooth.json#notWhen
8ef01baa6cad  app/src/tasks/cleanupImages/smooth.json#citations
77beb5b18759  app/src/tasks/cleanupImages/smooth.json#params.label
421163030685  app/src/tasks/cleanupImages/smooth.json#params.default
5a45cfab5e7c  app/src/tasks/cleanupImages/smooth.json#params.options
b3e9b3a6d743  app/src/tasks/cleanupImages/smooth.json#params.tip
9e051f57a580  app/src/tasks/cleanupImages/smooth.json#params.tips
591eb4e9962b  app/src/tasks/cleanupImages/smooth.json#params.showIf
7c2eb0a44fd9  app/src/tasks/cleanupImages/smooth.json#params.requires
281216e30fc2  app/src/tasks/cleanupImages/smooth.jl:task_output_effect
ad34fd733ea4  app/src/tasks/cleanupImages/smooth.jl:parse_smooth_params
9f9be423fd78  app/src/tasks/cleanupImages/smooth.jl:_smooth_compute_params
383606d843d9  app/src/tasks/cleanupImages/smooth.jl:preview_params
6d1741cc106f  app/src/tasks/cleanupImages/smooth.jl:_smooth_qc_findings
ccb35a463140  app/src/tasks/cleanupImages/smooth.jl:_smooth_metrics
d59e3ae239de  app/src/tasks/cleanupImages/smooth.jl:_run_task
dc63aee4a47a  app/src/model/image.jl:channel_indices
b637809b1f88  app/src/tasks/task/sections.jl:_apply_param_requires_by_axes
d81d4024bb7b  app/src/tasks/cleanupImages/smooth_run.py:run
a0fbc233aa33  app/src/tasks/cleanupImages/smooth_run.py:_axis_len
46a087e60f97  app/src/tasks/cleanupImages/smooth_run.py:_plane_slice
a62916357ba5  python/cecelia/utils/smooth_utils.py:GAIN_SAMPLE_PLANES
7640b1e4064f  python/cecelia/utils/smooth_utils.py:_anscombe
ed399c2503ec  python/cecelia/utils/smooth_utils.py:_inv_anscombe
f633663bd9f7  python/cecelia/utils/smooth_utils.py:_bilateral_vst
d47fe7e4806c  python/cecelia/utils/smooth_utils.py:build_spatial_fn
8ece95fd2b4a  python/cecelia/utils/smooth_utils.py:estimate_gain
4b6818a20836  python/cecelia/utils/smooth_utils.py:_sample_planes
ac1bcfbcca34  python/cecelia/utils/smooth_utils.py:FLOW_GUIDE_LEVEL
d6bdd4457cd7  python/cecelia/utils/smooth_utils.py:_in_box
81c88ab5c830  python/cecelia/utils/smooth_utils.py:_shared_box
1447d99fbeda  python/cecelia/utils/smooth_utils.py:estimate_flow_scale
241635cf1430  python/cecelia/utils/smooth_utils.py:estimate_gate_sigma
406247d1bbc4  python/cecelia/utils/zarr_utils.py:read_valid_box
ba016b1b257b  python/cecelia/utils/smooth_utils.py:smooth_timepoint
90d5586f053f  python/cecelia/utils/smooth_utils.py:apply_gain
31468babbdda  pixi.toml#pypi-dependencies.coastal
```

## Claims

Status: **match**, **drift**, **unstated**, **stated elsewhere**, as in the
[`afCorrect` entry](2026-12-21-methods-audit-af-correct.md). `su` = `python/cecelia/utils/smooth_utils.py`,
`run` = `app/src/tasks/cleanupImages/smooth_run.py`, `cs` = the `coastal.smooth` module at the pin. New tests are in
`test_smooth_runner.py` unless said otherwise.

### C1 — the spec as it stood

| # | Claim | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | `purpose`: averages neighbouring pixels in space and time, no trained model | `cs:spatial_smooth` (Y, X only), `cs:temporal_smooth` | match; Z is never averaged, stated in the text | **new:** `test_gaussian_then_centred_median_is_the_definition` |
| 2 | `notWhen`, picker advisory, QC note: on input that isn't photon-limited "smoothing changes little" | the filters run the same on any input; QC looks only at the zero fraction (`smooth.jl` `_smooth_qc_findings`) | **drift** | three texts corrected; the QC note says what it measures. **new:** `result_review_smooth_sparse_note.jl` (H14) |
| 3 | Channels tip: "Unselected channels are copied through unchanged" | copied, `run` (`others`); but an empty picker smooths **all** channels | **drift** for the default (none selected) | tip corrected; **new:** `test_one_factor_for_all_smoothed_channels_and_the_rest_copied` |
| 4 | "Spatial sigma (px)", xy Gaussian, 0 disables | `cs:spatial_smooth`, scipy `gaussian_filter` | match | row 1's test |
| 5 | Sigma tip: "0 keeps less signal than no smoothing" | true on sparse data (a median of mostly-zero samples is zero, an average rounds to it); not on dense data | **drift** (scope) | tip corrected; **new:** `smoothSigmaZeroMean.test.ts` (H16) |
| 6 | Bilateral: Poisson variance-stabilised (Anscombe), unbiased inverse | `su:_anscombe`, `su:_inv_anscombe` equal the published formulas | match | **new:** `test_bilateral_keeps_the_mean_of_photon_counts` |
| 7 | Bilateral "keeps cell edges. Best for photon-limited fluorescence" | at the default tolerance (10) a 2 → 30 count step rises over 4.3 px, against 2.7 px for the Gaussian; 20 → 500 over 1.8 px | **drift** for dim edges | help and two tips corrected; **new:** `test_bilateral_spares_bright_edges_only_at_the_default_tolerance` |
| 8 | "Spatial reach (px)", "Polish (px)", 0 disables the polish | `su:_bilateral_vst`: both are Gaussian σ | match | `test_bilateral_polish_zero_matches_no_polish_call`, `test_bilateral_polish_smooths_speckle_that_bare_bilateral_leaves` |
| 9 | Temporal window: "full centred width, forced odd" | `run` (`half`): an even width is rounded **down**, 4 → 3 and 2 → none | match; direction added to the tip, `smooth_run.py` header corrected | **new:** `test_an_even_window_runs_as_one_less` |
| 10 | Median "blurs cells that moved", "mean more so" | the median **removes** what is at a pixel in under half the window; the mean keeps 1/N at each position | **drift** | tips corrected; **new:** `test_a_cell_in_one_frame_of_three_is_removed_by_the_median_and_smeared_by_the_mean` |
| 11 | Mean "inflates masks ~34%" | the record behind it gives 19% (area 139 → 165) and, in an earlier pass, 45% at the default window; 34% was window 5 (`SMOOTHING_PLAN.md`) | **drift** | number dropped |
| 12 | Gated: "averages only where frames agree, so moving cells stay sharp" | `cs:_match` | match | `test_gated_keeps_the_moving_feature_the_median_flattens` |
| 13 | Gated: "Minutes per channel", and the figure's cost row | the match is computed once for all channels (`su:smooth_timepoint`); timed 81 ms for 1 channel, 88 ms for 4 | **drift** | help and cost row corrected; `smoothVis.test.ts` |
| 14 | Farneback: warps neighbours onto the centre, then averages | `cs:flow_warped_frames`; on dim data the flow is ≈ 0 and nothing is warped | match on bright data, **drift** on dim | help corrected, stated in the text; **new:** `test_farneback_follows_bright_and_dim_cells`; **filed #3263**, fixed 2026-12-28 |
| 15 | Max shift: a "per-pixel flow clamp" | past it the pixel is averaged **unwarped**, not clamped (`cs:_warp_by_flow`) | **drift** | tip corrected; **new:** `test_a_shift_over_the_limit_is_averaged_unwarped` |
| 16 | Restore dynamic range: "one gain for all smoothed channels, so cross-channel ratios hold" | `su:estimate_gain`, `su:apply_gain` | match among smoothed channels | row 3's test |
| 17 | Defaults: gaussian, 1.0, 10, 3, 0.6, 3 frames, median, 8, on | same in `smooth.json`, `parse_smooth_params`, `run`; the Julia fallback of 1 frame is the still-image case | match | `typed_params.jl`, `meta_and_branching.jl` |
| 18 | Still image: the temporal settings don't apply | `sections.jl` `_apply_param_requires_by_axes` drops them | match; the text says "Time-lapse images", because the report fills a dropped setting with its default | `test_static_image_runs_the_spatial_engine_alone` |
| 19 | Citations Tomasi & Manduchi 1998 (bilateral), Farnebäck 2003 (flow) | OpenCV `bilateralFilter`, `calcOpticalFlowFarneback` | match | DOIs checked against Crossref; Anscombe 1948 and Mäkitalo & Foi 2011, used but not cited, are added. Re-read 2026-12-27: each is now cited only when its setting ran (#3383) |

### C2 — behaviour no text stated, now in the `methodsText`

| # | Behaviour | Code | Status | Test (C3) |
|---|---|---|---|---|
| 20 | Each Z-plane separately; spatial first, then temporal | `run` (`_process_z`), `su:smooth_timepoint` | unstated → text | row 1's test |
| 21 | The bilateral method takes pixel values as photon counts | `su:_anscombe` | unstated → text; floating-point images **filed #3266** | row 6's test |
| 22 | Fast-moving cells are dimmed or removed by the median | `cs:temporal_smooth` | unstated → text | row 10's test |
| 23 | Gated averages bright structures less than background, moving or not: there is one noise level, and shot noise grows with brightness | `cs:_scale_from`, `su:estimate_gate_sigma` | unstated → text | **new:** `test_gated_averages_a_static_bright_cell_less_than_background` |
| 24 | One factor per image on integer images, so smoothed intensities aren't comparable between images or with unsmoothed channels | `su:estimate_gain`; nothing downstream reads it | unstated → text; **filed #3265** | row 3's test |

Which sentence each setting prints is pinned by *Methods report — smoothing states what each setting ran* in
`app/test/suite/methods_report.jl`.

### Stated elsewhere (Decision 7) — all in `CLEANUP.md` → *Smoothing*

| # | Behaviour | Code |
|---|---|---|
| 25 | The end frames are repeated: the median leaves the first and last timepoint without temporal smoothing | `run` (`spatial_at`); row 1's test |
| 26 | Data next to drift-correction padding is dimmed by the zeros | `cs:spatial_smooth` runs over the whole plane |
| 27 | How the factor is estimated; rounding and clipping at the data type's maximum | `su:estimate_gain`, `su:apply_gain` |
| 28 | Bilateral neighbourhood cut at about 1.5σ; tolerance in shot-noise SDs | OpenCV, `d = -1` |
| 29 | Gate: ±1 px match, 5 × 5 patch, noise from up to 3 planes and the first 8 timepoints, shared by all channels | `cs:_match`, `su:estimate_gate_sigma`; `test_gated_applies_ONE_gate_to_every_channel` |
| 30 | Gate noise counts drift-correction padding, so more drift means less smoothing: **filed #3264**, fixed 2026-12-28 | `su:estimate_gate_sigma`; `test_padding_does_not_lower_the_gate_noise` |
| 31 | The drift-correction warning goes by the version's name | `smooth.jl` `_run_task` |

**Counts.** C1, 19 claims: 10 match, 9 drift (rows 2, 3, 5, 7, 10, 11, 13, 14, 15), all in tips, help and QC text.
Unstated → text: 5. Stated elsewhere: 7. Filed: 4 (#3263–#3266). New tests: 9 in Python and 1 Julia testset; the
Python ones were each watched failing on changed code.

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | "Smoothing changes little" is untrue on dense input | audit | **held** — row 2 |
| H2 | None selected smooths every channel | audit | **held** — row 3 |
| H3 | The σ = 0 tip holds only on sparse data | audit | **held** — row 5 |
| H4 | Bilateral doesn't keep dim edges at the default | audit | **held** — planted check + test; row 7 |
| H5 | The median removes rather than blurs | audit | **held** — test; row 10 |
| H6 | 34% isn't the default window's number | audit | **held** — row 11 |
| H7 | Gated's cost isn't per channel | audit | **held** — timed; row 13 |
| H8 | Farneback depends on absolute brightness | audit | **held** — planted check + test; row 14, #3263 |
| H9 | The shift limit doesn't clamp | audit | **held** — test; row 15 |
| H10 | "Forced odd" rounds up, as `coastal`'s docstring says | audit | **dropped** — the runner rounds down before `coastal` sees the window, and the result is still odd; row 9 |
| H11 | A still image's report claims a temporal median | audit | **held** for a plain sentence — avoided by wording it for time-lapse images; row 18. About the new text, not a drift call |
| H12 | The inverse transform biases counts | audit | **dropped** — it is unbiased on Poisson counts; the +0.25 on a constant image is what makes it so. It is wrong only for 0–1 images, #3266 |
| H13 | Padding lowers the gate's noise level | audit | **held** — planted check; row 30, #3264. Unstated behaviour, not a drift call |
| H14 | The audit's own new QC note: few zeros filled means the input had few | commit result review (`result-d08cbb43`, reproduced) | **audit wrong** — a very sparse input fires it too, its smoothed values rounding back to zero; note corrected, row 2 |
| H15 | Copies of corrected claims: the σ = 0 form and log warnings (rows 5, 13, the form's also on still images), the figure's cost, verdict and a 3 × 3 patch where the code uses 5 × 5 | commit fanout review (`fanout-40374b24` to `fanout-c4fbac23`, `fanout-2236f85b`) | **held; missed by the audit** — corrected |
| H16 | The audit's own row 5: σ = 0 is harmless to *Mean*, which keeps the total | commit result review (`result-a35b0f84`, reproduced) | **audit wrong** — the stored integers round lone counts to zero; tip, warnings and row 5 corrected |
