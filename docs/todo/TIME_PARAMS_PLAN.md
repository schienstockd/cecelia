# Time params in minutes — plan

**Status:** **BUILT** (2026-12-22): P1 #3075, P2 #3222, P3 + P4 together. Reference:
`docs/MODULES.md` → *Time params*. Left open: the 5 µm minimum radius (*Open*). Written after the maintainer asked whether time settings should get a scale
like µm settings do.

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
| Bayesian tracking | `maxSearchRadius` (Max search radius) | µm **per frame** | 20 — becomes a speed, Decision 4 |

`distThresh` (join distance) stays µm: Decision 5.

**Stay frames** (they describe the filter or the training data, not biology): `smooth.temporalFrames`,
`drift_correct.driftMaxLag`, `opticalFlow/train.maxFrames` + `cumulativeWindow`,
`train_support_denoise.inputFrames`.

**Earlier decision this extends:** `MOTILITY_METRICS_PLAN.md` Decision 2 (track measure windows
in minutes, not frames). This plan applies the same rule to the other time settings.

## Design

1. **New unit role `"min"`** beside `"um"` / `"um2"`: a `float` (never `int`: minutes rarely land on whole numbers, see *Migration*) whose label says `(min)`.
   The spec's `min`/`max`/`step` are the slider span at a reference interval, as for µm.
   **Reference interval: 15 s/frame** (0.25 min), zolIMa/`UMq4v3`'s interval
   (`ROI_TRIAGE_PLAN.md`), the intravital data the frame defaults were tuned on.
2. **Slider**: the span math is `umSliderRange` (`frontend/src/tasks/umRange.ts:81`), which already
   multiplies a spec span by a factor with 1-2-5 steps and the `hardMin`/`hardMax` clamp; it is
   generalised from its `isUmParam` gate rather than copied. Only the factor source is new: the
   selected images' frame interval (`runFrameSeconds`, `frontend/src/utils/frameDuration.ts`) over
   the reference interval (automatic only: no picker, unlike µm). Beside the field, a param advisor (`paramAdvisors.ts`, the search-radius note's
   pattern) reads the value back as frames at each selected interval (`1 min ≈ 4 frames at
   15 s/frame`), so the conversion is never hidden.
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
     Checked in btrack's source: `Tracklet::append` counts consecutive dummy (unobserved) frames
     and the track is meant to end when that count exceeds `max_lost` (`src/tracklet.cc:49-60`; in
     0.7.0 it ends at 5 whatever the setting, `docs/TRACKING.md` → *btrack runs TWO phases*), so a gap of
     g intervals between two detections is g−1 missed frames. btrack refuses `max_lost > 10`
     (`src/tracker.cc:97`, `ERROR_max_lost_out_of_range`), so the converted value is also capped
     at 10 (`maxFrames: 10`), and the cap is logged. Today's spec allows 20, which btrack refuses.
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
5. **`minTimepoints` gets a floor of 3 frames** (a decision, below) — for a minutes value; an old
   frame value runs as stored (*Migration*).
6. **Images without a frame interval**: Bayesian tracking and track measures already require
   `scale: ["xy", "t"]`. Motif discovery now requires `"t"` too, for a window saved in frames
   as well: its speeds come from track measures, which need the interval already. Detect aggregates refuses only a run
   that links across frames in minutes: detection itself needs no interval, so a movie without one
   still gets its aggregates.

## Migration

Stored values are frame counts. They live in saved chains, run history (`ccid.json` funParams),
drafts and the methods text.

**Revised at build time (2026-12-16): old keys keep running as frames — no conversion.** The
earlier draft converted an old value to minutes through a `formerKeys` variant and back to frames
at run time. That round trip needs the image's interval at load time (a chain node has none: it
spans images), float keys, and a floor that changes old results. Not converting is exact instead:

- The new keys are new names (`maxLost` → `maxGapMin`, …). **No `formerKeys`** on them: that
  mechanism copies the value across unchanged (`_stored_key`, `validate.jl:387`), which would read
  a frame count as minutes, the failure Decision 2 forbids.
- Each new param names its old key in the spec, `framesKey: "maxLost"`. At run time, the shared
  converter takes a stored **old key as frames, unchanged**, when the params hold it; otherwise it
  converts the minutes value. A run, chain node or history re-run saved before the change gives
  the frame count it gave before, on every image — rounded to nearest (ties to even), never floored,
  and held to `maxFrames` (the one bound it shares with the minutes path), so an old `maxLost` above
  10, which btrack refused, now runs at 10. A saved old `minTimepoints` of 1 stays 1.
- A chain leaves settings out (Advanced ones, µm defaults), and those ran at the old defaults
  (`framesDefault`). A chain file without the `timeInMinutes` stamp (like `umScaled`) is from before:
  every omitted old key is written down as `"old-default"` when it is read. A save does the same for the
  nodes already in the stored file, matched by id; a node added since is in minutes. A
  record, stamped or not, that names old keys and no new one (an old script) is completed the same way. From then on each setting carries its own
  unit, and an edit or an override moves only the setting it names (`_settle_frames`). One stamp
  covers all tasks, so P3 and P4 land together: a chain saved between them would be stamped with its
  aggregate and motif frames still unwritten. A setting converted later needs a stamp of its own.
- The form never writes an old key, and never converts one. Opening a saved node that holds one
  keeps it as stored, sends it to the run as is, and warns beside the minutes field that it runs as
  N frames (rounded and capped, as the run does); an edit of that field drops it, so a node edited and saved is minutes from then on. A
  sweep over the field drops it too. (A form-side conversion was built and removed: every round of
  result review found another input — rounding ties, a zero or unitless interval, a floor — where
  the shown minutes ran as different frames than the stored value.)
- `methodsText` reports minutes (and the frames each image got, in the run log). A run made before
  the change keeps its stored text.
- `MIN_USEFUL_TRACK_LENGTH` (`tracking/track_correction.jl:415`) stays a frame count (5). It is a
  correction-time QC rule about how many points a track needs, not the tracking setting; its comment
  stops saying it mirrors `minTimepoints`.
- New defaults reproduce the old frame defaults at the reference interval (15 s/frame):

  | New key | Default | = old at 15 s/frame |
  |---|---|---|
  | `maxGapMin` | 1 min | `maxLost` 3 (4 intervals − 1) |
  | `timeThreshMin` | 1.25 min | `timeThresh` 5 |
  | `minDurationMin` | 1 min | `minTimepoints` 5 (4 intervals + 1) |
  | `linkGapMin` | 0.75 min | `linkFrames` 3 |
  | `lookBackMin` | 3 min | `precededFrames` 12 |
  | `windowMin` (motif) | 1.75 min | `windowSize` 8 (7 intervals + 1) |
  | `maxSpeed` | 80 µm/min | `maxSearchRadius` 20 µm/frame |

  On any other interval a default run gives a different result than before, so each changed default
  gets a `CHANGELOG.md` line under *Read this first*.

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
4. **`maxSearchRadius` → `maxSpeed` in µm/min, with a minimum radius.** The radius really encodes
   how fast cells move, which is what a user knows, and the form already reads it back as a speed
   (P3 turned that note round: `speedRadiusAdvisory` reads the speed back as µm per frame). Per image, radius = max(`maxSpeed` × interval, `minSearchRadius`).
   The minimum is a µm param (`unit: "um"`, advanced, default 5 µm, so it scales with pixel size
   like every other length): centroid jitter from segmentation doesn't shrink with the interval,
   and at 10 s/frame 15 µm/min alone would be 2.5 µm. `"um/min"` is a unit role of its own:
   sign-only bounds, **no** slider scaling (a speed is a property of the cells, not of the pixel
   size or the interval), no default scaling. Old key `maxSearchRadius` runs as µm per frame
   (`framesKey`, as Migration). Consequence: the old radius default shrank with pixel size (2 µm on
   0.04 µm/px data), the speed does not, so super-resolution data gets the same radius as 2P at the
   same interval — cells do not move slower under a finer pixel — down to the minimum radius, which
   does scale (5 µm on 2P, 0.5 µm there; the 2P one applies below 3.75 s/frame). Said in the CHANGELOG.
5. **`distThresh` stays µm.** It gates track-end joins at every gap from 1 to `timeThresh` frames
   with one distance, so there is no single interval to multiply a speed by, and btrack truncates
   it to whole coordinate units (`MIN_DIST_THRESH`, `tracking_utils.py`), so a converted fraction
   would silently lose joins.
6. **`timeThresh` stays under Advanced.**

## Phases

Each phase is one PR, merged before the next starts — except P3 and P4, one PR (*Migration*, the stamp).

- **P1 — the roles, backend.** `"min"` and `"um/min"` units; `timeAs` / `minFrames` / `maxFrames`
  / `framesKey` spec fields, checked by the spec tests; `_is_unit_param` for sign-only bounds
  (`_is_length_param` untouched); `frames_in` beside `img_physical_sizes` with `window_span` as its
  wrapper; one converter `time_param_frames(spec, params, key, time_step)` (old key as frames, else
  convert, then floor and cap, returning the frames and a log line); the label ratchet extended.
  No task uses it yet; tests use the converter on spec dicts at two intervals.
- **P2 — the roles, frontend.** Types, `isUnitParam` bounds, `umSliderRange` generalised to a time factor, the
  frames read-back advisor, `ParamRenderer` sites, a saved old key kept as stored and warned about.
- **P3 — Bayesian tracking.** `maxGapMin`, `timeThreshMin`, `minDurationMin`, `maxSpeed` +
  `minSearchRadius`; the composite and methods text; `MIN_USEFUL_TRACK_LENGTH` comment; CHANGELOG;
  the form's warning for a saved old `maxSearchRadius` (µm/frame) beside `maxSpeed`. An old radius
  runs raw: `minSearchRadius` applies only to `maxSpeed × interval`, so a saved 2 µm stays 2 µm.
- **P4 — the rest** (each with its `framesDefault`). Detect aggregates (`linkGapMin`, `lookBackMin`; Design 6), motif
  discovery (`windowMin`, converted once, mixed intervals refused, `requires` `"t"`), track
  measures' `windowMinutes` span; CHANGELOG; docs (MODULES, TRACKING) and this plan → BUILT.

## Cost

About 7 settings in 4 tasks, one new unit role (validate.jl, a frontend range module, a ratchet that
`(min)` labels declare the unit — extend the existing
`"a length param declares its unit"` testset in `app/test/suite/task_spec_ratchets.jl`, not a second one), a key migration on 3 task specs plus the run-history reader, and
methods text for 3 tasks. Tests: conversion at two intervals, an old-key round trip, and a mixed-
interval chain.

## Open

- The 5 µm minimum search radius is reasoned (half a ~10 µm cell, the µm defaults' reference
  scale), not measured; check it on real tracks.
