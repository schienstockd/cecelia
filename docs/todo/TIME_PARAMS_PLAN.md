# Time params in minutes — plan

**Status:** **PARKED** (2026-12-16). Not started. Written after the maintainer asked whether time
settings should get a scale like µm settings do. Un-park when a project mixes frame intervals, or a
frame-count setting gives a different result than expected on a faster or slower movie.

## Problem

µm settings are stored in µm and their slider span scales with the image's pixel size
(`unit: "um"`, docs/MODULES.md → *Length params (`unit`)*). Time settings have no such role. Most are
raw frame counts, and one (`windowMinutes`) is in minutes but has a fixed span.

A frame count means a different duration depending on the frame interval. "Allowed gaps 3" is 30 s at
10 s/frame and 6 min at 2 min/frame. When a chain runs over images with different intervals, one
value means a different duration on each image. The methods text then reports frames, which a reader
can't compare across studies.

## Scope

**Become durations** (they describe cell behaviour over time):

| Task | Key | Now | Default |
|---|---|---|---|
| Bayesian tracking | `maxLost` (Allowed gaps) | frames | 3 |
| Bayesian tracking | `timeThresh` (Time threshold, advanced) | frames | 5 |
| Bayesian tracking | `minTimepoints` (Minimum timepoints) | detections | 5 |
| Detect aggregates | `linkFrames` (Max gap) | frames | 3 |
| Detect aggregates | `precededFrames` (Look back) | frames | 12 |
| Motif discovery | `windowSize` (Window) | frames | 8 — converted **once**, see Design 4 |
| Track measures | `windowMinutes` (Window) | minutes, fixed 0–600 span | 0 = off |

**Stay frames** (they describe the filter or the training data, not biology): `smooth.temporalFrames`,
`drift_correct.driftMaxLag`, `opticalFlow/train.maxFrames` + `cumulativeWindow`,
`train_support_denoise.inputFrames`.

**Earlier decision this extends:** `MOTILITY_METRICS_PLAN.md` Decision 2 (track measure windows
in minutes, not frames). This plan applies the same rule to the other time settings.

## Design

1. **New unit role `"min"`** beside `"um"` / `"um2"`: a `float` (never `int`: minutes rarely land on whole numbers, see *Migration*) whose label says `(min)`.
   The spec's `min`/`max`/`step` are the slider span at a reference interval, as for µm.
2. **Slider**: a `timeRange.ts` twin of `frontend/src/tasks/umRange.ts`. The factor comes from the
   selected images' frame interval (`img_physical_sizes` → `time_step`, min/frame), or the user picks
   one. The reference interval is the one the defaults were tuned at (to be measured on zolIMa).
3. **Server**: `_is_length_param` stays **µm-only**. It is the gate `um_scale.jl` uses to scale
   defaults (`_scaled_default`, `_scales_with_image`, the entry fill, `scale_spec_defaults!`, the
   legacy-chain filter, and `_history_without_um_defaults` in `tasks/chain/from_history.jl:81`), so widening it would multiply `"min"` defaults by the µm factor without
   any error. Add a separate `_is_unit_param` (µm or min) for the sign-only bounds in
   `_validate_range` / `_clamp_to_range` only. A `"min"` **default is a fixed duration and is not
   scaled**, because a duration already means the same thing at any interval. Only the slider
   span scales, in the frontend. The frontend has the same double job: `isUmParam`
   (`frontend/src/tasks/umRange.ts:26`) gates both the bounds (`clampToSpec`, `paramSweep.ts`) and
   default scaling (`paramValues.ts`). Split it the same way. An `isUnitParam` covers the bounds and
   reuses `clampLength` / `badLength` as they are (they don't depend on the unit), and default
   scaling stays µm-only, so the form and the server accept the same values. Every `isUmParam`
   site gets checked, including `ParamRenderer.vue` (`umParam`: the input's open `:min`/`:max`,
   the `badLength` refusal, and the "Type a value outside the slider range" tip at `:154`). REPL, MCP and chain runs get the spec default as is. That needs
   no golden table like `app/test/golden/um_scaled_defaults.json`, just one test that a `"min"`
   default comes through `_apply_spec_defaults` unscaled.
4. **Run-time conversion shares `window_span`'s rule** (`app/src/tracking/track_windows.jl:65`),
   which already snaps `windowMinutes` to whole frames, rounding down. Its callers need minutes
   (`track_window_measures`, `track_measures.jl:377`, pinned at `app/test/suite/tracking.jl:1398`),
   so it keeps its minutes return. Split it into `frames_in(minutes, time_step)`, the frame count,
   which moves beside `img_physical_sizes`, and keep `window_span = frames_in(…) * time_step` as a
   one-line wrapper. One rounding rule, and no caller changes.
   **What each setting counts:** settings don't all count the same thing, so each declares
   `timeAs` in its spec (a closed set, typed like `unit`: a literal union in
   `frontend/src/tasks/types.ts`, a constant tuple in Julia) and the conversion follows from it:
   - `"interval"`: a frame difference, `frames_in(…)`. Used for aggregates' `linkFrames`
     (`0 < t − last_t ≤ max_gap`, `aggregate_runs.jl:104`), look back, btrack `timeThresh`, and
     the tracklet window.
   - `"missed"`: frames a track may go unobserved, `frames_in(…) − 1`. Used for btrack `maxLost`.
     Check btrack's own definition when building.
   - `"points"`: a count of detections, `frames_in(…) + 1`, because N points span only (N−1)
     intervals. Used for minimum timepoints (rows per track) and the motif window (`(window, 3)`).
     Without the +1, a 10 min minimum at 2 min/frame becomes 5 detections and keeps 8 min tracks.

   **Order:** convert first, then clamp to `minFrames`, which is in the setting's own unit
   (detections for `"points"`). Minimum timepoints at 10 min and 5 min/frame: 2 intervals + 1 =
   3 detections, then the floor of 3 leaves it at 3.
   **Floor per param:** rounding down can give 0 frames on a movie slower than the setting.
   The converted value is clamped to a per-param floor in the setting's own unit (see *Order* above), declared in the spec as
   `minFrames` (gaps 1, time threshold 1, minimum timepoints 3, aggregates gap 1, look back 1,
   motif window 3). A clamp is logged (`Allowed gaps 0.5 min → 1 frame (floor)`). Per-image tasks
   (tracking, aggregates, track measures) convert in their param parse, per image, so a chain
   over mixed intervals gets the right frame count on each image. Log the converted value.
   **Motif discovery is the exception.** It pools every selected image into one `mstump` run
   with a single window (`motif_discovery_run.py`), so it converts once. It refuses a selection
   with mixed frame intervals, and keeps its own `windowSize ≥ 3` check as the floor.
5. **`minTimepoints` gets a floor of 3 frames** (a decision, below).
6. **Images without a frame interval**: Bayesian tracking and track measures already require
   `scale: ["xy", "t"]`. Motif discovery and detect aggregates don't, so add `"t"` to their
   `requires`.

## Migration

Stored values are frame counts. They live in saved chains, run history (`ccid.json` funParams),
drafts and the methods text.

- Rename the keys (`maxLost` → `maxGapMin`, etc.) so a stored frame count is never read as minutes.
  Old keys are read once and converted with the image's own `time_step`.
- **`formerKeys` can't be used as it stands.** The spec's existing rename mechanism
  (`docs/MODULES.md` → `formerKeys`; read by `savedValueFor` and `_apply_spec_defaults`) copies the
  value across unchanged, so a frame count would become minutes. It needs a converting variant
  (`formerKeys` with `fromUnit: "frames"`) that **inverts the param's `timeAs`**, so the old value
  converts back to the same frame count: `"interval"` v·Δt, `"missed"` (v+1)·Δt, `"points"`
  (v−1)·Δt. Example: an old `maxLost` of 3 at 2 min/frame → 8 min → `frames_in(8, 2) − 1` = 3.
  A round-trip test per kind pins it. Two conditions make the round trip hold. First, every
  renamed key is a **`float`** (all six are `int` today), because 0.667 min at 10 s/frame is not an
  integer. Second, the converted value must be at or above its floor: an old `minTimepoints`
  below 3 (the spec allows 1) migrates to the floor and logs it. That changes results for those
  runs, so it gets a `CHANGELOG.md` line under *Read this first*. Every reader of old
  keys goes through it: the form's saved values, `_apply_spec_defaults`, `run_params_as_ran`,
  and chain-from-history. The `analysis_runs.jl` rebuild carries only `dims` and `windowMinutes`,
  neither of which is renamed, so it is unaffected.
- `methodsText` reports minutes. A run made before the change keeps its stored text.
- `MIN_USEFUL_TRACK_LENGTH` (`tracking/track_correction.jl:415`) mirrors `minTimepoints`'s
  default. It either stays a frame count or follows the converted value. Decide when un-parking.

## Decisions

1. **`minTimepoints` → minimum track duration in minutes, floor 3 frames.** Today 5 timepoints is
   50 s at 10 s/frame and 10 min at 2 min/frame. As a duration, the same minimum applies to both,
   but never fewer than 3 detections, because speed and straightness need enough points. The
   btrack filter (`python/cecelia/utils/tracking_utils.py:149`) counts **detections** (rows per
   track) and stays that way: the duration is converted to a detection count. So a track that
   spans the duration only because of gaps (`maxLost`) has fewer detections and is dropped,
   which is the conservative side. A span filter would keep it and is not proposed.
2. **Rename keys rather than reinterpret them.** A silent unit change on a stored value is the one
   failure this plan must not cause.
3. **Frame-only settings stay frames.** No role for them; their labels already say `(frames)`.

## Cost

About 7 settings in 4 tasks, one new unit role (validate.jl, a frontend range module, a ratchet that
`(min)` labels declare the unit — extend the existing
`"a length param declares its unit"` testset in `app/test/suite/task_spec_ratchets.jl`, not a second one), a key migration on 3 task specs plus the run-history reader, and
methods text for 3 tasks. Tests: conversion at two intervals, an old-key round trip, and a mixed-
interval chain.

## Open

- **`maxSearchRadius` is µm per frame** (its tip says so). On a mixed-interval chain it is wrong in
  the same way. Make it a speed (µm/min, converted per image by distance = speed × interval), or
  keep it per frame and say why. It is left out of scope only because it is a µm param, so the
  change touches the µm role as well. Decide this before building.

- Reference frame interval for the span (measure the tuned-at interval on zolIMa).
- Whether `timeThresh` stays advanced once it reads in minutes.
