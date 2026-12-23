# Methods audit · `cleanupImages.denoise` · 2026-12-22

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P2 (backfill).
**Code:** audited at `603884a97` (origin/main) and re-read at `abe4c072c` after #3267; hashes and line numbers below are of the PR that adds this entry.
The algorithm runs in **`coastal` 0.1.0 at `77ae4d4103d361de73aeb1a98101afb12888b2c5`** (`pixi.toml`), read as installed.
**Verdict:** the step had no `methodsText`; one is now written from the code. The rest of the spec matches the
code except one line: *Static structure channels: nothing for a temporal denoiser to use* is untrue. The
new sentence says what the output is (each pixel predicted from its surroundings in space and time) and that its intensities
are not calibrated. One result-changing defect turned up and was filed, not fixed here (Decision 6): a training plane that never
changed made a model that wrote zeros, with no error (#3256, since fixed on main in #3267). One broken error message is fixed. No pixel changes in this PR.
Behaviour below Methods resolution is in [`docs/CLEANUP.md`](../../CLEANUP.md) → *Denoising*.

An audit runs nothing, so there is no command, data or numbers section: the planted checks it ran are
named in the tables (CPU only, no GPU training), and the ones worth keeping are tests.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

Functions by span, callees included; spec fields by value. `DenoiseParams` counts under
`_COLLAPSE_RATIO_FACTOR`, the definition before it. **The stale script can't hash an installed package**, so a new `coastal` pin
doesn't mark this audit stale: re-read its `support` subpackage (`_support`, `_dataset`, `_model`, `_convhole`) when the pin moves.
The tests of rows 13, 14 and 16 run against the installed version and fail if it stops doing what the text says.

```methods-audit
task: cleanupImages.denoise
a3624d7ffcb3  app/src/tasks/cleanupImages/denoise.json#methodsText
bb9c2a0691e8  app/src/tasks/cleanupImages/denoise.json#purpose
8a8a77c1a4f1  app/src/tasks/cleanupImages/denoise.json#useWhen
fd11f452c972  app/src/tasks/cleanupImages/denoise.json#notWhen
c0e1be64eb82  app/src/tasks/cleanupImages/denoise.json#citations
fcbcf165908d  app/src/tasks/cleanupImages/denoise.json#intensityCalibrated
f544099e635c  app/src/tasks/cleanupImages/denoise.json#params.label
3ee8241e8dad  app/src/tasks/cleanupImages/denoise.json#params.default
62f58282d2f5  app/src/tasks/cleanupImages/denoise.json#params.options
7dbdd0b47b75  app/src/tasks/cleanupImages/denoise.json#params.tip
5399c9983a05  app/src/tasks/cleanupImages/denoise.jl:_COLLAPSE_RATIO_FACTOR
13aaf683465d  app/src/tasks/cleanupImages/denoise.jl:parse_denoise_params
49d763446aa5  app/src/tasks/cleanupImages/denoise.jl:_denoise_qc_findings
bd70009f72f4  app/src/tasks/cleanupImages/denoise.jl:_denoise_saturated_channels
3b03b0855f9b  app/src/tasks/cleanupImages/denoise.jl:_run_task
26cda729f811  app/src/tasks/cleanupImages/denoise_advisory.jl:denoise_input_frames
7b4b0d719dfa  app/src/tasks/cleanupImages/denoise_advisory.jl:denoise_short_movie
2b49670618f6  app/src/tasks/cleanupImages/denoise_advisory.jl:_denoise_model_advisory
c7d4617ea194  app/src/config/models.jl:denoise_model_resolve
d05e2bc3eb70  app/src/model/image.jl:channel_index
dc63aee4a47a  app/src/model/image.jl:channel_indices
3313d4e14b6c  app/src/qc.jl:channel_signal_flags
6b5652e760fe  app/src/qc.jl:channel_clipped_heavily
690ce15c7a80  app/src/qc.jl:_SATURATION_WARN_SIGNAL_FRAC
661975aed452  app/src/tasks/importImages/omezarr/saturation.jl:ensure_saturation_meta!
3119376b636f  app/src/tasks/cleanupImages/denoise_run.py:run
bc7184ecab48  app/src/tasks/cleanupImages/denoise_run.py:_volume_slice
34622638f443  app/src/tasks/cleanupImages/denoise_run.py:_plane_slice
e7113c6d8a39  app/src/tasks/cleanupImages/denoise_run.py:_load_state_dict
06a3b1170b22  app/src/tasks/cleanupImages/denoise_run.py:_resolve_channel_model
6f8733a6b244  app/src/tasks/opticalFlow/train_support_denoise_run.py:_load_training_volumes
```

## Claims

Status: **match**, **drift**, **unstated**, **stated elsewhere**, as in the
[`afCorrect` entry](2026-12-21-methods-audit-af-correct.md). `run` = `denoise_run.py`, `jl` = `denoise.jl`;
`sup`, `data`, `model` = the modules `_support`, `_dataset`, `_model` of the installed `coastal.support`.

### C1 — the spec as it stood

| # | Claim | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | `purpose`: "Remove shot noise from photon-limited movies with a trained model" | `run:201` → `sup:249` | match | row 13's test; the network can't reproduce noise that is independent between pixels |
| 2 | `useWhen`: needs a model from *Train denoise model* | `jl` `_run_task` stops without one; the vault has no built-in model (`denoise_model_path`) | match | `denoise model advisory — no model, missing model, temporal window` |
| 3 | `useWhen` and image tip: after drift correction, "compares the same pixel across frames" | `model:317` (neighbouring frames are input channels at the same X/Y) | match | row 13's test |
| 4 | `notWhen`: "Saturated or bright channels: no shot noise left to remove" | advice; the saturated half is enforced (`jl:149`) | match | `channel_signal_flags — a trace clip is not saturated for the gate` |
| 5 | `notWhen`: "Static structure channels: nothing for a temporal denoiser to use" | `model:317`: in a still scene the other frames are repeats of the same signal | **drift** | planted check: a small model trained on CPU on a still texture with Poisson noise cut the squared error from 5.07 to 0.26 (a 2D gaussian: 4.17). Now "usually bright, and not tested". `DENOISE_INTEGRATION_PLAN.md` gave the same untrue reason and is corrected too |
| 6 | `notWhen`: movies shorter than the window | `jl:204`, `run:156`: refused | match | `denoise model advisory …` (`denoise_short_movie`) |
| 7 | Model tip: "Trained on the Model training page" | `denoise_model_resolve` reads the vault only | match | — |
| 8 | Channels tip: "Unselected channels are copied through unchanged" | `run:225` | match | `test_the_runner_completes_and_denoises_all_frames` |
| 9 | Inference batch: "Patches per forward pass", default 2 | `sup:227`; no batch normalisation in the network, so it doesn't change the result; 2 in spec, parser and runner | match | — |
| 10 | Citation Eom et al. 2023, doi:10.1038/s41592-023-02005-8 | `coastal.support` vendors the authors' network and patch code | match | DOI checked against Crossref 2026-12-22 |
| 11 | `intensityCalibrated: false` | rows 16 and 17 | match | `Methods report — denoising names the model …` |

### C2 + C3 — the new `methodsText`, sentence by sentence

| # | Claim | Code | Status | Test (C3) |
|---|---|---|---|---|
| 12 | Self-supervised, trained on noisy movies without clean references | `sup:161`: the target is the noisy centre frame itself | match | `test_trainer_writes_pt_and_manifest_and_qc` trains from noisy input only |
| 13 | A pixel is predicted from its surroundings and the frames before and after, without its own value | `model:317` (centre frame split off), `_convhole.py` (centre weight zero), `model:157`, `model:182` (last dilation widened: 3 × 3 left out) | match | **new:** `test_a_pixel_is_predicted_without_its_own_value` |
| 14 | Except near the start and end, where mirrored frames complete the window | `sup:205`: frame −t is a copy of frame t | match | **new:** `test_near_the_ends_the_mirrored_frames_bring_the_pixels_own_value_back` |
| 15 | Each Z-plane of a channel on its own over time | `run:186` | match | **new:** `test_each_z_plane_is_denoised_over_time_on_its_own` |
| 16 | The amount depends on the rest of that plane's movie | `data:43`, `data:306` (mean and SD of the plane's whole movie), `sup:245` (undone after) | match | **new:** `test_a_pixel_depends_on_the_brightness_of_the_rest_of_the_movie`, `test_the_scaling_is_by_the_movies_mean_and_sd_and_is_undone` |
| 17 | Weak signal is dimmed more than bright signal | a property of trained models, not of a line | match — **known, measured 2026-12-18** on one movie: 0.05× at 1–5 counts, 0.42× at 5–10, 0.97× above 20 (`EXTERNAL_AUDITS.md`, CAREamics row) | no CI test: it needs a trained model and a real movie |
| 18 | A selected channel flagged at import as heavily clipped was not denoised, and is copied unchanged; the sentence lists the picked channels, QC the dropped ones | `jl:149`, `run:225` | match | **new:** `cleanupImages.denoise — a clipped channel is dropped, an uncovered one refused by name` |

### Stated elsewhere (Decision 7) — in `CLEANUP.md` → *Denoising*, unless named

| # | Behaviour | Code |
|---|---|---|
| 19 | Rounded and clipped to the integer type; a float image is neither | `run:209`; **new:** `test_predictions_are_rounded_and_clipped_to_the_input_type` |
| 20 | Which images trained the model, and whether the denoised one was among them | Methods report → *Models* (`_mr_models_lines`) |
| 21 | Trained on the middle Z-plane by default, applied to every plane | `train_support_denoise_run.py:118` |
| 22 | A pooled model runs on channels it was not trained on; a per-channel one refuses | `jl:183`, `_resolve_channel_model` |
| 23 | Collapse QC: pooled runs with two or more channels only | `_denoise_qc_findings` |
| 24 | An image smaller than the model's patch stops with the package's error | `data:310` |
| 25 | A plane that never changes is copied through, and left out of training; a model with NaN weights is refused. At the audited commit such a plane came out as 0 (NaN in a float image) and one in the training set ruined the model (`data:43`, division by an SD of 0) — **filed #3256, fixed in #3267** | `run:195`, `_load_state_dict`, `train_support_denoise_run.py:124`; `test_a_constant_channel_keeps_its_value`; **new:** `test_a_constant_plane_of_a_float_image_is_not_nan` |

### A defect fixed here (no output changes)

| # | What | Fix |
|---|---|---|
| 26 | The refusal for a channel the per-channel model doesn't cover threw `UndefVarError: model_field` instead of naming the channels it covers (`jl:185`) | uses the picked model's name; row 18's test failed with that error before the fix |

**Counts.** C1, 11 claims: 10 match, 1 drift (row 5, in *not when*). New text: 7 claims, all match. Stated elsewhere: 7.
Filed: #3256 (fixed in #3267). Fixed here: row 26. New tests: 9 (7 Python, 2 Julia testsets). The Python tests were watched failing on
changed copies of `coastal` or a changed runner (row 25's on the code before #3267), the refusal testset on the code before the fix.

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | "Static structure: nothing to use" is untrue | audit | **held** — planted check; row 5 |
| H2 | Near the ends the network sees the pixel's own value | audit | **held** — trained model: up to 0.011 of the value at frame 1, 0 at the first, last and middle frames; row 14 |
| H3 | A constant plane becomes NaN, and poisons a model trained with one | audit | **held** — planted checks; row 25, #3256, fixed in #3267 |
| H4 | The uncovered-channel refusal crashes | audit | **held** — test; row 26 |
| H5 | The mirrored frames shift the mean and SD, so the output is biased | audit | **dropped** — the same mean and SD are undone after (`sup:245`), row 16's test |
| H6 | The network is not blind with a 3 × 3 spot, because the pixel is added back between layers | audit | **dropped** — the last dilation steps past it; row 13's test gives exactly 0 |
| H7 | A pooled model on an untrained channel is a defect | audit | **dropped** — the picker label lists the model's channels; stated in `CLEANUP.md` |
| H8 | The audit's own new sentence listed a skipped channel as denoised | commit result review (`result-6e4ca732`, inferred) | **audit wrong** — `{channels}` is the pick; now "selected channels", row 18 |
| H9 | The audit's own new sentence said clipped "at the detector"; an 8-bit export may have clipped it | commit result review (`result-6e6c2a24`, inferred) | **audit wrong** — now "flagged at import", row 18 |
| H10 | The audit's own `CLEANUP.md` line "comes out as 0" | commit result review (`result-94375060`, reproduced) | **audit wrong** for a float image: NaN; row 25 |
| H11 | The plan repeats row 5's untrue reason | commit fanout review (`fanout-61b82cb3`) | **held; missed by the audit** — row 5 |
