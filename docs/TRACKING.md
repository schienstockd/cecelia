# Tracking

Cell tracking links per-cell detections across time into tracks. This ports the old
R/Shiny **Bayesian tracking** (btrack) module to the new stack: it tracks either a whole
segmentation or a gated flow population, and writes track lineage into the segmentation's
label-props H5AD (below). A separate **`tracking.track_measures`** task then computes
celltrackR-style motility measures (speed, angle, displacement, …): **per-cell** measures go to
the cell H5AD `obs`, **per-track** measures go to a companion per-track table
`labelProps/{value_name}__tracks.h5ad` (one row per track, measures in `X`/`var` so they are
gateable). See "Track measures". The per-track view is read via `pop_df(…; granularity=:track)`;
gating on track properties is done end-to-end — see "Track-property gating" below.

## Pipeline at a glance

```
ParamRenderer (popSelection) → TaskRunner (task:run)
        → Julia tracking.bayesian_tracking  _run_task
            → (gated?) cells_in_pop(...)        # Julia is the sole gate evaluator
            → subprocess: bayesian_tracking_run.py
                → btrack  → lineage columns
                → write back into labelProps/{value_name}.h5ad  obs
```

## What it does

- **Input choice (the only two modes):** track the **whole segmentation**, or track a
  **gated flow population**. The old "filter" stage (`filterMeasure`/`filterFun`/
  `filterValues`) and the post-track `minDisplacement`/`maxMeanTurningAngle` filters are
  **dropped** — they only existed because the old stack couldn't track gated cells.
- **Gated membership is resolved in Julia, in-process.** The handler calls
  `cells_in_pop(load_pop_tree(img; value_name, pop_type="flow") |> recompute!, pop)` and
  passes the **label-ID list** to Python. Julia is the sole gate evaluator (see
  `docs/POPULATION.md`); Python never evaluates gates, and there is **no CSV handoff** and
  **no HTTP callback**.
- **btrack** runs in the Python subprocess and writes lineage into the **same**
  `labelProps/{value_name}.h5ad` `obs`.

## Files

| Layer | Path |
|---|---|
| Julia handler | `app/src/tasks/tracking/bayesian_tracking.jl` (`struct BayesianTracking`) |
| Param spec | `app/src/tasks/tracking/bayesian_tracking.json` |
| Python runner | `app/src/tasks/tracking/bayesian_tracking_run.py` |
| Python utils | `python/cecelia/utils/tracking_utils.py` (`BayesianTrackingUtils`) |
| Vendored config | `app/src/tasks/tracking/cell_config.json` |
| Frontend page | `frontend/src/modules/TrackingModule.vue` (route `/track`, sidebar after Gate) |
| popSelection widget | `frontend/src/tasks/ParamRenderer.vue` |

Registered as `tracking.bayesian_tracking` by `register_builtin_task!` beside its struct, and included
in `app/src/Cecelia.jl`.

## Output — track lineage in H5AD `obs`

Written to the segmentation's `labelProps/{value_name}.h5ad` `obs`, aligned on the integer
cell label, following our AnnData convention (`docs/DATAMODEL.md`). `X`/`var`/`obsm`/`uns`
are preserved untouched.

| obs column | meaning |
|---|---|
| `track_id` | btrack track number (NOT the cell label). Cells of one track share it. |
| `track_parent` | parent track id (cell division / branching) |
| `track_root` | root track id (lineage) |
| `track_state` | btrack object label; Cecelia gives it none, so always 5 (btrack's *null*) |
| `track_generation` | generation index in a division tree |
| `cell_id` | 1-based index of the cell within its track, ordered by time |
| `track_source` | categorical: the population UID that authored this row, or `"whole_seg"` for an un-gated run. Missing on rows written before the P1 provenance ship. |

Cells not assigned to a track get **`NaN`** in all of these. A "tracked" population is then
just cells with `track_id` present (the old `live` filter `track_id > 0`).

**A root track's parent is ITSELF.** For a track with no division history btrack writes
`track_parent == track_root == track_id` and `track_generation == 0` — *not* `NaN`. Anything that
creates a track by hand (see correction, below) must follow that convention; writing `NaN` for
"no parent" produces a track that reads as untracked lineage. Verified on real data
(`zolIMa/1/fXgbTl`, 374 tracks, all roots). Every one of these six columns is stored **float64** —
`add_obs` writes Float64 only (`app/src/label_props.jl`), so round the values on read.

## Non-obvious things (carry into the next phases)

- **`track_id` is the btrack track number, not the cell label.** `label_id` is btrack's
  name for our cell label and is the merge key back onto `obs`. Don't conflate them.
- **Lineage in `obs`, track *measures* in the track table's `X`/`var`.** Lineage is identity, so
  it goes in the cell `obs`; the gating "channels" endpoint exposes only `X`/`var` as gateable
  (`col_names(lp; data_type=:vars)`), so `track_id`/lineage are deliberately **not** gateable in
  the cell table. Per-track *measures* that must be gateable live in `X`/`var` of the companion
  `{value_name}__tracks.h5ad` (one row per track) — see "Track measures".
- **Timecourse required.** Tracking needs `obsm['temporal']` + `uns['temporal_cols']`
  containing `t`. The runner raises a clear error on a single-timepoint segmentation. The
  `B.h5ad` fixture has 20 timepoints and can be used for end-to-end btrack verification.
- **µm-space tracking (2026-08-07).** Centroids are scaled to **µm** before btrack sees them
  — `physicalSizes` from `img_physical_sizes`, skimage order `[sz, sy, sx]`, the same
  accessor `track_measures`, `cellNeighbours` and the mesh tasks already use. Every distance
  param is therefore µm: `maxSearchRadius` (per frame), `distThresh`, `thetaDist`. btrack's own
  times stay in **frames** (`maxLost`, `timeThresh`, `minTimepoints`) because its `t` is a frame index.
- **The settings are minutes and µm/min; each image runs them at its own interval** (`_at_interval`,
  `bayesian_tracking_steps.jl`; `docs/MODULES.md` → *Time params*). The names btrack reads, used
  below, come from them:

  | Setting | Default | btrack gets | at 15 s/frame |
  |---|---|---|---|
  | `maxSpeed` | 80 µm/min | `maxSearchRadius` = speed × interval, at least `minSearchRadius` (5 µm) | 20 µm |
  | `maxGapMin` | 1 min | `maxLost` = intervals − 1, 1–10 (btrack refuses more) | 3 |
  | `minDurationMin` | 1 min | `minTimepoints` = intervals + 1, at least 3 | 5 |
  | `timeThreshMin` | 1.25 min | `timeThresh` = intervals, at least 1 | 5 |

  The log states each conversion. A run or chain node saved with the old keys runs them as stored,
  and its Methods sentence says frames.
- **Tracking was in pixels until 2026-08-07**, the ONLY spatial task not calling
  `img_physical_sizes` — so the linking ran in pixels while `track_measures` reported µm/min
  on its own output. One pipeline, two coordinate systems.

  **Scaling the coordinates, not each param**, for a reason no per-param conversion could
  reach: at 0.33 µm XY and 2 µm Z, pixel space scored a one-plane hop as 0.33 µm of motion
  when it is 2 µm — a **6× under-count**, in exactly the direction that links cells at
  different depths. In µm the axes are commensurate by construction.

  **This reinterprets saved values.** `maxSearchRadius = 20` used to mean 20 px (6.6 µm at
  0.33 µm/px) and now means 20 µm — ~3× looser in XY, stricter in Z. The DEFAULTS did not
  change numerically (20/10/5), which preserves their tuned ratios but makes the change
  invisible on the form. Same class as the `minCellSize`/`labelExpansion` µm migration.
  3D results will not reproduce; re-run to regenerate.

  An image with no calibration falls back to unscaled — old pixel behaviour — rather than
  pretending 1 px = 1 µm.
- **btrack runs TWO phases, and different params bound each.** `tracker.track()` links
  frame to frame under `maxSearchRadius` (per STEP). Then
  `tracker.optimize()` runs the global hypothesis optimiser, which **joins finished track
  ends** under `distThresh` / `timeThresh` / `thetaDist` / `lambdaDist`. `maxSearchRadius`
  is not consulted there, and `maxLost` only as the cap on `timeThresh` (below). The optimiser runs
  with **no time limit**, on purpose: a GLPK timeout returns the tracks unmerged, so a limit would make results depend
  on machine speed.

  **What bounds it instead is a COUNT (`_check_join_load`).** btrack offers each track end
  every track start within `distThresh` and `1..timeThresh` frames as a link, and with
  branching every PAIR of those as a division — a MIP, not an assignment. `join_candidates`
  reproduces that count exactly (pinned against `tracker.hypotheses()`) and the run logs it
  (`>> Optimiser: N tracklets, M join candidates (k per tracklet …)`). Above
  `MAX_JOINS_PER_TRACKLET` (10; real 2P runs sit at 0.9–1.8) the run stops before the
  optimiser and names the largest 1-2-5 `distThresh` that brings it to ≤ 2 (else 1 µm, if
  that passes). **`distThresh` below 1 µm is refused**: btrack bins track ends with
  `HypercubeBin(unsigned int …)` built from `dist_thresh`, so it truncates to whole µm — below
  1 the bin is 0 wide and which joins it proposes is undefined (Linux x86 proposed none; macOS
  arm64 proposed all on the test fixture), and a fractional value drops some joins past its
  whole part.
  Rescaling coordinates can't dodge it: `accuracy` is a length btrack caps at 10. Measured on a 2D
  SIM movie (0.041 µm/px, objects 0.85 µm apart, 490/frame, 7187 tracklets): `distThresh = 10`
  gave 86 links per tracklet, and 5207 with branching (37 M hypotheses) — hypothesis
  generation took 70 s and GLPK never returned. `distThresh` is a physical length: on dense
  sub-µm data it belongs near the object spacing, not at the 2P default.

  Two consequences that read as bugs and are not:

  * **A drawn track is longer than the search radius, by design.** The radius bounds one
    step; the viewer draws the accumulated trail. Measured on `zolIMa/fXgbTl`
    (`maxSearchRadius = 8`, 0.33 µm/px): worst single step 8.2 px/frame — the limit is
    honoured — while a 31-frame track covers ~25 µm at the median step and ~70 µm at p95.
    So check whether the long thing is one STEP or a whole trail before suspecting the
    tracker. (Open: on that run a single-frame jump was still reported by eye across two
    consecutive frames, which the cell table does not contain — check the viewer's track
    geometry rather than the params.)
  * **btrack does not hold to `maxLost`; Cecelia does.** btrack 0.7.0 passes `max_lost` to each
    track's constructor, which never stores it (`btrack/src/tracklet.cc`, `Tracklet::Tracklet`), so every
    track lives through up to 5 missed frames, the `MAX_LOST` in `btrack/include/defs.h`. On macOS it
    bridges further: after 4 missed frames, a cell 12 µm away stays one track there and becomes two on
    Linux and Windows (#3462). In btrack the setting only shapes the match score, which halves after
    `max_lost` missed frames (`PROB_ASSIGN_EXP_DECAY`). So `_track` cuts every track, steady or not, where
    more than `maxLost` frames are missed (`cut_long_steps`, `max_gap`), and lowers `timeThresh` to
    `maxLost` + 1 so joining can't put the gap back ✓ (#3393). Over 5 missed frames only joining
    reaches, within `timeThresh` and `distThresh`. Runs before 0.2.16 kept the longer gaps, and their
    Methods sentence still says so. `test_tracking_max_lost.py` fails when btrack fixes it, which is when
    the cut may go.

  **Steps over missed frames.** btrack moves a track with no detection along at its last speed, for up to 5
  frames, and measures `maxSearchRadius` from that predicted position. A new cell near it was taken
  even when it lay several radii from where the track was last seen: the long straight segments in
  a track plot. `cut_long_steps` (`tracking_utils.py`) runs after the optimiser and splits a track at
  every step over `max(maxSearchRadius, distThresh)`, before `minTimepoints` is applied; the log counts the
  cuts. A step is kept when the cell is found within a quarter of that limit of where its mean velocity over
  its last 5 detections puts it, so a steady cell missed for a frame or two stays one track.
  The piece before a cut keeps the id and mother, each later piece is a new root, and daughters follow the
  last one, or become roots when that piece is under `minTimepoints`.

  Measured on three LTDB movies (six populations, stock settings): the longest step fell from 81 to 20 µm,
  and identity against the expert tracks changed by 0.003 at most. Experts could judge 7 of the 289 long
  steps in the stored tracks, and all 7 were wrong. The cost: real cells seldom move steadily enough to be recognised. In the two fastest
  expert-tracked populations 15% of positions are more than 20 µm from the cell's position 5 frames
  before, and a track that misses the frames between now usually splits. A wrong link shorter than the
  limit is not caught.

  To diagnose "why is this linked", measure per-step displacement from the tracked
  `labelProps` (`LabelPropsView(...).view_centroid_cols()`, group by `track_id`, diff the
  centroids) rather than judging trail length by eye.

- **What decides a link, a join and a division** (methods audit, 2026-12-25; btrack 0.7.0, numbers at the
  form's defaults, checked where marked ✓ in `python/cecelia/tests/`: `test_tracking_methods_claims.py`,
  `test_tracking_dist_thresh_tip.py`, `test_tracking_turning_cells_tip.py`, `test_tracking_2d_gap_advice.py`, `test_tracking_join_near_z_face.py`):
  * **Only positions count.** Centroids, no intensity or shape. The model is a constant-velocity Kalman
    filter; a new track starts with no velocity.
  * **A link has to win against "lost" ✓.** Its score is the chance that the detection lies within
    ±`accuracy` × 10 µm of the predicted position. So a cell moving steadily at 18 µm per frame or more
    gets no track, whatever `maxSpeed` allows: 68 µm/min at 15 s per frame, 17 at 60 s (#3405).
    A cell that turns breaks earlier: of 120 random walks, all stayed whole at 9 µm per frame, 88% at 10,
    about half at 11 and none at 12 ✓. Both limits move with `accuracy` and `probToAssign`: a
    steady cell links up to about 5 µm per frame at accuracy 0.3 and 25 at accuracy 1 with `probToAssign` 0.99.
  * **The search radius** is measured from the track's last position, or the predicted one during a gap.
    A detection beyond it whose best track is still open gets neither that track nor a new one in that
    frame. This needs a radius under about 17 µm, so intervals under about 13 s.
  * **2D images link over missed frames as 3D ones do ✓.** btrack drops an unseen track whose predicted
    position is outside the volume, and cells all at one z leave it no depth, so `_track` sets the volume
    from x and y only and btrack uses its own depth for 2D. Before 0.2.16 a missed frame ended a moving
    cell's 2D track, and only joining could reconnect it (#3403).
  * **Every frame is linked ✓.** btrack stops one frame early when a step ends just before the last frame;
    `_link_every_frame` takes one step over the whole movie and one more.
  * **A join** is made when d / `lambdaLink` is under (e₁ + e₂) / `lambdaDist`, with d the distance and
    e₁, e₂ how far the end and the start are from the edge, each at most `thetaDist` ✓. At the defaults
    that is under 10 µm, and less near the edge, so raising `distThresh` alone adds no joins: raise
    `thetaDist` with it. It does add them with a larger `lambdaLink`, and adds divisions with branching on ✓. The gap's length doesn't change the score. Track ends
    near the movie's first or last frames are also joined less (`lambdaTime`, `thetaTime`).
  * **The edge** is the outermost detections of the run in X, Y and Z, not the image border. In a thin
    stack every cell is near it in Z: at 10 µm deep, pieces 12 µm apart stay two tracks at any `distThresh`
    and `thetaDist` ✓. Each end counts its
    distance to the nearest Z face, so in deeper stacks raising both joins them near mid-depth, not near a face ✓.
  * **Track branching** scores a division at 0.95 (`lambdaBranch` 50), whatever the distance or angle, since
    Cecelia passes btrack no cell-cycle labels. Any two starts within reach of an end tend to become its
    daughters instead of one of them being joined ✓.
  * **No track is dropped as a false positive.** `segmentationMissRate` to the power of the track's length
    in frames is the chance that it is spurious; a high rate can leave a short piece unjoined, and only
    `minTimepoints` removes it. `minTimepoints` counts detections, not the frames between them. A daughter whose
    parent was too short keeps no parent.
  * **`probToAssign` sets btrack's probability of *not* assigning**, (1 − p) × 0.0999, never under 0.0001 ✓:
    btrack refuses 0 and the process then aborts, so 1 runs at that floor.
  * **Same input, same tracks.** Nothing is random.
- **Centroid axis order.** `obsm['spatial']`/`uns['spatial_cols']` are skimage order:
  2D = `(y, x)`, 3D = `(z, y, x)`. The runner maps these to btrack `x/y/z` by dimensionality.
- **Vendored btrack config.** `btrack.datasets.cell_config()` **downloads from the
  internet** (pooch) — unusable headless. We vendor the proven old-cecelia config
  (`old-R-shiny-version/inst/models/btrackModels/cell_config.json`) at
  `app/src/tasks/tracking/cell_config.json` and load it from disk. UI params override the
  motion/hypothesis fields on top of it (e.g. `accuracy*10`, `P*noiseInital`,
  reversed `prob_to_assign`, `+P_branch` when branching is on).
- **`minTimepoints` (from `minDurationMin`) is kept** as a basic tracking cutoff (drop tracks shorter than N) — it
  bounds what btrack emits and is distinct from the dropped displacement/angle *filters*.
- **Tracking is a one-shot task subprocess** streaming `[PROGRESS] n/total`; nothing is
  hot-reloaded specially.

## Multi-pop tracking — provenance, orphans, attribution

A segmentation's h5ad holds ONE `track_id` column shared by every tracking run against it, per
`docs/todo/MULTI_POP_TRACKING_PLAN.md`. That contract is safe because every tracked row carries a
`track_source` marker (added in P1) naming who authored it — the pop's UID, or `"whole_seg"` for an
un-gated run. Four rules turn that marker into the guarantees the viewer + batch movie depend on
(details in `docs/todo/MULTI_POP_TRACKING_ORPHANS_PLAN.md`):

1. **Attribution guard (P0).** A pop's `has_tracks` (the flag ribbons key off) fires only if one of
   its labels was authored by ITSELF, by whole-seg tracking, or by a legacy row with no marker.
   Before this guard, `has_tracks = track_id > 0 ∩ pop.labels` — so an orphan row whose label
   happened to fall inside a different live pop's gate bled into that pop's ribbon with the wrong
   colour. Pure predicate lives in `_pop_has_authored_tracks` (`app/src/gating/population_manager.jl`);
   `resolve_pops` fills a `label → track_source` dict once per cache miss.

2. **Conflict detector (P1).** `_write_back` (Python) checks between DELETE and COMPACT: any label
   this run wants to write whose `track_source` is still `{something other than None, whole_seg,
   self.track_source}` is a live-pop conflict. Raises with the label count + first 5 `(label,
   source)` pairs + the override switch. Bypass: `whole_seg` sentinel, own-source re-track (DELETE
   cleared them), or `trackSourceForce=true` (plumbed through the Julia handler, not exposed as a
   widget — for the intentional pop→pop refinement idiom).

3. **Retired UID set (P2).** `PopulationTree` carries `retired_uids::Set{String}`, appended by
   `_del_paths!` and consulted by `_fresh_pop_uid`. A UID freed by pop deletion can never be
   reissued; a `track_source` value in the h5ad outlives the pop that stamped it, so reuse would
   silently inherit the deleted pop's lineage. Persisted in the gating JSON; only emitted when
   non-empty, so a project that has never had a pop deleted keeps its sidecar byte-identical.

4. **Orphan sweep (P3).** `bayesian_tracking.jl` passes `liveTrackSources = [pop_uid(m, p) for p in
   pop_paths(m)]` down. `_write_back` NaNs any row whose `track_source` is a string not in that set
   (nor the whole-seg sentinel) before COMPACT. Runs on every tracking task, so an orphaned row
   lingers only between pop-deletion and the next tracking run on that segmentation — the P0 guard
   keeps it invisible meanwhile. `liveTrackSources=None` (legacy handler that never emits the param)
   disables the sweep — behaviour matches the shipped code path.

5. **The viewer names them.** Until that next run, no population's ribbon draws an orphan's tracks
   (only the segmentation's own tracks button under On the image, which draws every track it has),
   so with Cell-track ribbons on the Tracks section read just "turn tracks on" and gave no reason.
   `orphan_track_sources(img, vn)` (`allow_list.jl`) lists each `track_source` that is a UID no
   longer in the flow map, with the path that pop last had (`removed_pop_path`, from the gate
   history) and its cell count; `/api/viewer/pop-types` carries it as `orphanTracks`, and the section
   says "Bcells tracks came from /qc/Kat-/cells- — deleted since", its tooltip pointing at that
   button or a re-track.
   Deleting a gate that a tracking run used, then copying the strategy across the set, orphans those
   tracks on every image the copy reaches.
   The population manager warns on the way in: the pop-tree payload carries `trackSources`
   (`pop_track_sources`, the pop UIDs that authored tracks), and the armed delete of one — or of a
   branch holding one — reads "Click again — its tracks stop drawing as ribbons". A warning, not a
   block (the delete is undoable and the tracks still draw under the segmentation's own button), unlike
   a combination's term, which refuses the delete.

The `WHOLE_SEG_TRACK_SOURCE = "whole_seg"` sentinel is a single named constant in both languages
(`app/src/gating/population_manager.jl` and `python/cecelia/utils/tracking_utils.py`) so the writer,
the guard, and the sweep can't drift apart.

**Deleting one track set.** Manage images → Delete → *Runs* lists every `(segmentation,
track_source)` pair as its own run — `P14/qc`, `P14 (all cells)` for `whole_seg`, `(deleted
population)` for an orphan, `(unattributed)` for legacy rows — so a mistaken whole-segmentation run
can go without re-tracking anything. The delete is `merge_track_lineage` (the `_write_back` merge,
module-level) with an EMPTY run: DELETE + orphan-free COMPACT + the `live.*` invalidation, i.e. the
state a re-run of that source leaves; then track measures are rebuilt for the survivors (or the
`__tracks` table removed when none survive). The rebuild is logged as its own `tracking.track_measures`
run, so the record dates the track table correctly. So HMM states, live contacts and track clusters on that
segmentation go too, and the dialog names them before the confirm. Registry:
`app/src/analysis_runs.jl` (`tracks` kind).

**A re-track renumbers every source's tracks.** COMPACT gives the surviving sources' tracks new ids
too, so the `{vn}__tracks.h5ad` from before would join its motility measures and track clusters onto
the wrong tracks (`track_props` joins on `track_id`). The standalone `tracking.bayesian_tracking`
therefore removes that table and its `.clustfeatures.json` sidecar after the write-back (as a delete
with no survivors does); track measures rebuild it — the `bayesian_track_measures` composite does so
in the same chain. Its QC *No tracks formed* finding, and the counts under `run` (with its
`trackSources`), count only the rows the run stamped with its own `track_source`. The cohort `metrics`
(`nTracks`, `meanTrackLength`, `nTrackedCells`) count every track on the table, whichever run
wrote it, so they describe what each image holds rather than which source happened to run last; a
track-set delete recounts them (`_tracks_qc_after_delete!`). An image only ever tracked on a pop still
holds fewer tracks than one tracked on the whole segmentation, and the cohort sees that difference.

**Corrections keep the marker.** A cell that joins a track by hand (`points.add` to
an existing track, `track.join`) adopts that track's `track_source` along with its lineage
(`_copy_lineage_from!`, written back through `write_categorical_obs`), so a later re-track of that
pop deletes it with the rest of the track rather than leaving an unowned 1-cell track. A cell put on
a NEW track keeps whatever marker it had.

**Legacy data.** A row written before the P1 ship has no `track_source` marker. The P0 guard treats
it as everyone's (has_tracks fires on every pop that touches its label), preserving pre-P1
visibility for projects that haven't been re-tracked. Re-tracking the pop rewrites the marker and
the guard tightens.

## Track measures (`tracking.track_measures`)

A separate task computes celltrackR-style motility measures from the `track_id` lineage above.
**Per-cell** measures (`live.cell.*`) are written to the cell `labelProps/{value_name}.h5ad`
`obs` (one value per cell, keyed by label like any per-cell measure); **per-track** measures
(`live.track.*`) are written to a companion per-track table
`labelProps/{value_name}__tracks.h5ad` (one row per `track_id`, measures in `X`/`var`). It is a
standalone task so any future tracker (beyond btrack) shares the same downstream measures step;
the composite
**`tracking.bayesian_track_measures`** chains `tracking.bayesian_tracking` → `tracking.track_measures`
(the old `calcTrackingStats` tickbox is replaced by this composite).

| Layer | Path |
|---|---|
| Julia handler | `app/src/tasks/tracking/track_measures.jl` (`struct TrackMeasures`); `struct Track` in `app/src/tracking/track_types.jl`; the measures in `app/src/tracking/motility/` (`steps.jl`, `measures.jl`, `ensemble.jl`; *Track measure definitions*) |
| Param spec | `app/src/tasks/tracking/track_measures.json` (`valueName`, `dims`, `windowMinutes`, `forceRecompute`) |
| Composite spec | `app/src/tasks/tracking/bayesian_track_measures.json` |

Registered as `tracking.track_measures` beside its struct (the composite in `task_registry.jl`) and
included in `Cecelia.jl`.

### Units

Coordinates are scaled to **µm** (`pixel_res` from `PhysicalSizeX/Y/Z`) and time to **minutes**
(`time_step`: `TimeIncrement` in its recorded unit, seconds when none is recorded) — both via
`img_physical_sizes` (`app/src/model/image.jl`), matching the old R `omeXMLTimelapseInfo` (which also
reports minutes). So **`speed` is in µm/min** (T cells ~10; KDIeEm mean 14.5), `trackLength`/
`displacement` in µm, `duration` in minutes. (Earlier the time step was left in seconds, giving
speeds on a 0–1 µm/s scale — fixed.) Changing this convention requires **re-running
`tracking.track_measures`** to regenerate the persisted `{vn}__tracks.h5ad` (the measures are not
recomputed on read).

### Motion dimensionality — 2D in-plane vs full 3D (`dims` param)

All per-cell and `live.track.*` measures derive from the **same step vectors**, so 2D-vs-3D is **one
decision** governing every measure. It matters because a coarse/anisotropic z (thin stacks, few
slices) often carries only **segmentation jitter**, not real migration — feeding it into the 3D
turning angle + speed corrupts them (a fast cell appears to reverse). This was a real bug: on a
z=5 µm / xy=0.5 µm, 8-slice set, 3D states came out `(slow/low-angle, …, fast/high-angle)` instead of
the expected scanning(slow/high-angle) / directed(fast/low-angle). The measures match
celltrackR 1.2.2 run on the same tracks (identical to 1e-16), so the fix is the input
dimensionality, not the math.

`dims` param: **`auto` | `2D` | `3D`** (default `auto`). `detect_motion_dims(props_path, pixel_res,
time_step)` (`track_measures.jl`, **cached by the h5ad mtime**) decides by testing whether z carries
**directional motion**, using corroborating signals so it's robust:
- **per-axis lag-1 velocity autocorrelation** — a migratory axis is persistent (`> 0`); a jitter axis
  is anti-persistent (`≤ 0`). Primary signal (works for float *or* quantized centroids — note z is a
  float regionprops centroid, ~⅓ integer on thin stacks, so an "is-integer" test would be unreliable).
- **directional persistence** (mean `cos` turning angle) in 3D vs in-plane — z keeps 3D at high
  confidence only if 3D stays close to in-plane.
- **how much of z's steps is jitter** (`_z_jitter`), from z's autocorrelation at lag 1 and 2. Jitter makes
  consecutive steps reverse but leaves steps two apart unrelated; irregular real motion does neither, so it
  isn't taken for jitter.
- z keeps 3D at high confidence only if clearly migratory; collapses to 2D if it reads as jitter;
  **ambiguous / too few steps → keeps 3D at low confidence**. The exception is an image with no track of
  4 positions, which is measured in 2D without z being assessed (cut-offs below).
- **before tracking** (the run form asks before `track_id` exists) the segmentation's axes answer:
  no `centroid_z` → **2D**; a z axis but no tracks → 3D at low confidence, "not judged yet"
  (`_motion_dims_from_axes`).

The decision + metrics are **logged** (a `[WARN]` when it collapses to 2D or is low-confidence) and
surfaced **before running** via the run-form `motionDimsSelection` widget (which calls
`GET /api/tracking/motion-dims` for the selected image — same cached result) showing the recommendation
+ warning; the user can override (e.g. force 3D). When resolved to 2D the tracks are collapsed to the
in-plane (xy) axes before any measure is computed. The result dict carries `dims`/`dimsAuto`/`dimsReason`.

The `auto` cut-offs (`_detect_motion_dims`), on pairs of consecutive steps pooled over the image's
tracks of 4 positions or more:
- **2D** when Z never varies. Also when no track has 4 positions, although nothing was assessed (#3262).
- **3D**, with a QC finding (`tracking.motion_dims_uncertain`), under 50 pairs.
- **3D** when the Z autocorrelation is above 0.1 and at least half the mean of X and Y, and the 3D
  persistence is at least 0.6 of the in-plane one.
- **2D** when at least half of the Z step variance is jitter and that jitter adds a fifth or more to the
  squared 3D step. With `a1`, `a2` the autocorrelations at lag 1 and 2, the share is
  `2 (a1_xy * a2_z / a2_xy - a1_z)`, or `-2 a1_z` if larger, each lowered by 2 standard errors. It is a
  lower bound: with few steps, or jitter close to a half, the image stays 3D. Z error that lasts several
  frames looks like motion here and isn't counted.
- **3D**, with the same QC finding, for anything else.

`auto` decides per image, so one set can mix 2D and 3D numbers. The dimensions used are in QC as
`motionDims`, which the cohort check compares across images. Three limits:
- `3D` on a segmentation without Z measures in 2D but records `motionDims` 3 (#3258).
- Applying track corrections measures the tracks as they were last measured. On `auto` it picks 2D or 3D again
  from the tracks left (#3553), and after a run without *Force recompute* it keeps the dimensions picked then,
  also when the Z spacing was corrected since (#3552).
- The diagnostics (*Track diagnostics*) always use every axis the segmentation has, whatever `dims` says.

The approach measures (`track_approach.jl`) don't follow `dims`: the contacts task's distance is 3D on a
Z-stack, so the approach index divides by the 3D path length, and the approach speed per cell is 3D too,
also when speed and the other measures are in the XY plane. If the pixel size changed since the contacts run
(its run-log `env.scale`; `old_scale_distances`), the approach columns are left out with a QC finding
(`tracking.approach_old_scale`) until contacts are run again. A contacts run the log has no scale for is used as is.

### Bouts — how often and how long a cell stays in contact, or in a state (`track_bouts.jl`)

A **bout** is one uninterrupted stretch of a track inside a contact flag or an HMM state. Per track:
`{m}.nBouts`, `.boutMean`, `.boutMax` and `.nCensored` for a flag, `{m}.{level}.nBouts` … for a state.
Computed on read, never stored, and only when a caller names one (`track_props(…; bouts = […])`; `pop_df` passes
the bout columns it was asked for).

- **Length** is the number of frames from the first to the last × the frame interval, in minutes, bridged frames
  included. A contact seen in one frame lasts one frame.
- **Seen start and end.** The bout holding the track's first measured frame has no seen start, the one holding its
  last no seen end. Such a bout is censored: it lasted at least that long. `nBouts`, `boutMean` and `boutMax` count
  it at the length seen; `nCensored` says how many there are.
- **The tracked cell was missed** (no cell, or no value in that frame): bridged, however long. The tracker already
  decided how long a gap a track may have.
- **No distance in the frame.** `contact#<target>` is stored as 0 there, although nothing was measured, so a flag's
  bouts also read `min_distance#<target>` and `contact_id#<target>`. Contacts up to 1 min apart are one bout
  (`BOUT_GAP_MIN`, converted to frames as the tracker's *Allowed gap* is: 3 such frames at 15 s a frame, 1 at 30 s,
  never fewer than 1). What a longer stretch means depends on why there is no distance:
  - *No target in the frame* (`BOUT_NO_TARGET`): no cell of the table has a distance there, or only to this very cell.
    Nobody knows whether the contact went on, so the bout's end is unseen, and a bout right after it has its start unseen.
  - *A target, but no distance to it* (`BOUT_FAR`): other cells have one there. *Cell contacts (meshes)* looks 50 µm
    around a cell, so this one was further away, or got no surface. A longer stretch of it was outside: the bout's end is seen.
  - Where every cell is further away than 50 µm, the frame reads as one without a target.
- **A stretch with both kinds** (cell missed, and no distance): only the frames without a distance count towards that minute.
- **States.** A frame without an HMM state is not measured, so it is bridged.
- **Motifs have no bouts.** Motif discovery marks the best-matching windows of one length, which can overlap. A run of
  one motif is one window, several merged or a piece of one, so its length follows *Window* and *Top K motifs*.
- **A track never inside** has 0 bouts and no length (NaN). A track the flag was never measured on has NaN bouts.

**Cluster tracks** takes them as `bouts:<measure>` (`bout_features.jl`): number, mean and longest. Two differences there:
a track never inside gets 0 min, since clustering leaves out a track with a missing value (the cluster heatmap and the UMAP
colours read it the same way), and `nCensored` is not
offered, as it says where the movie ended rather than what the cell did.

**The bout-duration plot** (`plotting/bout_duration.jl`, [`PLOTS.md`](PLOTS.md)) draws Kaplan-Meier curves (Kaplan & Meier
1958, doi:10.1080/01621459.1958.10501452; `km_curve`): the share of bouts still running after each time. A bout whose end
was not seen counts as running until then. One whose start was not seen has no known length to enter at, so it is left out
and counted. The median is the first time at most half are still running; if the curve never gets there it is **not
reached**, and the plot gives the longest time followed instead. Two limits:
- It cannot see past the longest time followed, so contacts that last as long as the movie give "not reached".
- It assumes a cell that is lost would have stayed as long as the others. Cells near the border of the field are lost
  sooner, so where long contacts sit at the border the curve reads short.

Beltman et al. 2009 (doi:10.1016/j.jim.2009.05.013) treat the same problem by fitting a duration distribution to all
contacts, those already running included. That needs a distribution to be chosen, and is not done here.

Pinned by `app/test/suite/track_bouts.jl`, `bout_duration.jl` and, on planted encounters, `harness_bouts.jl`.

### Contacts per partner (`contact_partners.jl`)

`contact#<target>` asks whether a cell touches *any* target, and `contact_id#<target>` names only the nearest. A cell that
slides from one target to the next therefore has one bout. Per partner it has two. A **partner** is a target track: its
segmentation and `track_id`.

- **The list.** Both contact tasks record every target in range of every cell, with its track and frame as they were when the
  task ran, in `{vn}.contactpartners.json` beside the cell table (one entry per `contact#` column; replaced, emptied and
  deleted with it). Tracking or segmenting the target again changes nothing until contacts are run again. Contacts run
  before there was a list have none, and have to be run again.
- **Bouts** follow the rules above with one change: what counts is whether *this* partner is in range. Found out of range, its
  bout ends, whoever else is touched. Not found in a frame, that is a frame without a target: up to 1 min is bridged, after
  that the end is unseen. So a partner missed for one frame gives one partner bout, and two contacts when another
  target was seen in that frame.
- **Per track**, for a contact: `{m}.nPartners`, and `{m}.timePerPartner` (min), the mean over partners of each one's own time
  in contact. That is not the time in contact ÷ partners: two targets held together for 10 min give 10 min each. Like
  `boutMean`, it counts a contact the track's ends cut short at the length seen, so it is at least that long, and a longer
  track can meet more partners. A track that touched nobody has 0 partners and no time. Cluster tracks takes both as `partners:<contact>`, reading no time as 0.
- **A target without a track** cannot be followed. It is left out, and the plot shows its share of the targets in range. A
  track that touched only such targets has no value, not 0 partners. Where the whole target is untracked, none of this is offered.
- **A partner whose track breaks counts twice**: the two pieces are two tracks. More breaks give more partners and less time
  with each, so compare groups only where the target is tracked equally well.
- A cell is not its own partner, also not through a second outline on its own track.

The bout-duration plot does either (*each contact* / *each partner*). Two partner bouts of one cell can overlap in time.

Pinned by `app/test/suite/contact_partners.jl` and, on planted encounters, `harness_partners.jl`.

### Around a contact — a measure before, during and after it (`track_events.jl`)

An **event** is one bout of a 0/1 flag on a track (*Bouts* above). Around it the track is cut into three **phases**:

- *During* is the bout's first to last frame. *Before* is the **Around** minutes that end at the last frame outside ahead
  of it, *after* those that start at the first frame outside behind it. Around is taken as whole frames of each image
  (`window_span`). Shorter than two frames is refused, since a turn needs three positions.
- **Only what lies wholly inside a phase counts.** Speed, turning angle and straightness are computed again on the phase's
  positions; the stored columns belong to the step or turn that ends at a cell, so they would bring in the phase before.
  The step into and the step out of a contact are in no phase. A missing frame adds no turn.
- Movement is read in the plane or in 3D as the image's stored `live.cell.speed` was, so Speed here and in every other plot
  agree. Where images differ, the plot says so: a speed in the plane is the lower one.
- Shape and intensity are the mean over the phase's frames.
- Straightness has no *during*: it falls with length, and contacts differ in length. It is shown with the speeds.

**What is left out**, counted with the reason on the plot: *start not seen* and *end not seen* (*Bouts*), *another contact
nearby* (one within Around), *window not fully measured* (the track does not reach its far end, a stretch of it is longer
than a minute without a target, or it holds no value), *too short* (too few frames in contact for the measure).

**The reference** is the mean over the tracks of the same population and image that have no such contact, each on the same
frames; a track counts when it has a cell at both ends of them. *Difference* is the event minus its reference. That takes
out what the whole movie does over time (drift, bleaching, slowing down). It does not make cells with and without contact
alike: a cell that meets targets may be a faster one.

**Two views.** *Before*, *during* or *after* alone compares groups, on every event that has the phase. *All phases* takes only
the events that have all of them, or each phase would be read on other events; the title says so. Its test is between phases, paired, within each
population; grouped by an image attribute it is between the groups, within each population and phase.

**The unit.** Events average to their track, tracks to their image, then to the replicate. An event is never the n. On one
image each dot is a track.

A cell that wanders at random also heads for a target just before it touches it, because only the ones that did are looked
at. So none of this shows that a cell was attracted. The columns of a contacts run, HMM states, motifs and
`live.cell.window.*` are not offered: they change around a contact by definition, or look beyond their own frame.

Pinned by `app/test/suite/track_events.jl`, `contact_events.jl` and, on planted contacts, `harness_contact_events.jl`.

### Track measure definitions

This is the specification the motility functions are written against: formula, units, the value when a
measure can't be computed, and which cell a per-step value belongs to. The methods are celltrackR's
(Wortel et al. 2021, doi:10.1016/j.immuno.2021.100003) and the literature it cites; the values are
pinned by **golden values from celltrackR 1.2.2** (`app/test/golden/celltrackr_golden.R` →
`Track measures (celltrackR golden)`, `Track measure edge cases (celltrackR golden)` and the
`diagnostics golden — …` testsets), by a **snapshot** of every output on two planted track tables
(`app/test/golden/motility_snapshot.{jl,json}` → `motility snapshot — …`), and by a snapshot of the
whole task on a real two-photon movie (`motility_task_snapshot.json`, the committed KDIeEm fixture). Where a convention below
exists in no paper, the golden value is its source. The implementation (`app/src/tracking/motility/`) is a clean-room rewrite
from this specification, the cited papers and the tests, not a port of celltrackR's code (GPL-2 only,
not compatible with Cecelia's GPL-3): [`todo/MOTILITY_REWRITE_PLAN.md`](todo/MOTILITY_REWRITE_PLAN.md).
celltrackR is not a runtime dependency.

Tolerance in all three: `isapprox(rtol = 1e-9, atol = 1e-6)`, with NaN equal to NaN; any angle gets
`atol = 1e-4` degrees, because a truly zero angle through `acos` near 1 comes out at ~1e-6° under a
different but correct order of operations.

**Notation.** A track (`Track`, below) has `n` positions `p₁ … pₙ` (rows of `coords`, µm, `d` columns)
at times `t₁ … tₙ` (sorted, in the task's time unit). Step `i` is `sᵢ = pᵢ₊₁ − pᵢ`, `i = 1 … n−1`.
`|v|` is the Euclidean norm. The angle between two vectors `a`, `b` is
`acos(clamp(â · b̂, −1, 1))` with `â = a/|a|`, and is **NaN when either has zero length**; measures
report it in degrees. A track also carries its **frame interval** (the task passes the image's
time step); step `i` is **not one frame long** when `tᵢ₊₁ − tᵢ` differs from it by more than `1e-6`
relative — it bridges a missing frame, or joins two positions at one frame. A track built without
one (`Track(id, t, coords)`) has no such steps.

**"Can't compute" is NaN.** A value is a number only where it is defined: one position has length,
duration, displacement and max displacement 0 (true zeros), but no straightness, shape or angle.
Two distinct positions lie on a line: their asphericity is 1, by the formula.

#### Per-track measures (`live.track.*`)

| Measure | Function | Definition | n = 0 | n = 1 | n = 2 | Other "can't compute" |
|---|---|---|---|---|---|---|
| `trackLength` | `track_length` | Σ\|sᵢ\| | NaN | 0 | | |
| `duration` | `track_duration` | tₙ − t₁ | NaN | 0 | | |
| `speed` | `track_speed` | trackLength / duration | NaN | NaN | | NaN when duration = 0 (repeated timestamps) |
| `displacement` | `track_displacement` | \|pₙ − p₁\| | NaN | 0 | | |
| — | `max_displacement` | maxᵢ \|pᵢ − p₁\| | NaN | 0 | | |
| `straightness` | `track_straightness` | displacement / trackLength (Beltman 2009's meandering index) | NaN | NaN | | NaN when trackLength = 0 (a cell that never moved) |
| `displacementRatio` | `track_displacement_ratio` | displacement / maxDisplacement | NaN | NaN | | NaN when maxDisplacement = 0 |
| `outreachRatio` | `track_outreach_ratio` | maxDisplacement / trackLength | NaN | NaN | | NaN when trackLength = 0 |
| `overallAngle` | `track_overall_angle` | angle(s₁, sₙ₋₁), degrees | NaN | NaN | **NaN** | NaN when s₁ or sₙ₋₁ has zero length |
| `meanTurningAngle` | `track_mean_turning_angle` | mean of angle(sᵢ, sᵢ₊₁) over i = 1 … n−2, taken in radians and then converted to degrees | NaN | NaN | NaN | a turn at a zero-length step or next to a step that is not one frame long is NaN and left out of the mean; NaN only when every turn is NaN |
| `asphericity` | `track_asphericity` | Σⱼ(λⱼ − λ̄)² / (d(d−1)λ̄²) over the eigenvalues λ of the sample covariance (n−1 denominator) of the positions, λ̄ their mean (Rudnick & Gaspari 1986) | NaN | NaN | 1 | NaN for one position (no covariance), for d = 1 and when λ̄ = 0 (no spread) |

`overallAngle` compares the first and last step as directions, so a gap step counts there.
`vec_angle(a, b)` is the angle above in **radians**, with the same NaN rule; it is not exported
(`Cecelia.vec_angle`).
`n = 0` does not reach a task (a track has at least one cell) but is defined, so a direct caller gets
the value in the table.

#### Per-step values (`live.cell.*`), one per cell of the track

Each value belongs to the cell **where the step ends**, so the vector has `n` entries:

- **`step_speeds(tr)`** → `live.cell.speed`: entry 1 is NaN; entry `i ≥ 2` is `|sᵢ₋₁| / (tᵢ − tᵢ₋₁)`,
  NaN when `tᵢ = tᵢ₋₁`. A missing frame lengthens `tᵢ − tᵢ₋₁`, so speed across a gap is still
  distance over real time.
- **`step_turning_angles(tr)`** → `live.cell.angle`: entries 1 and 2 are NaN; entry `i ≥ 3` is
  `angle(sᵢ₋₂, sᵢ₋₁)` in degrees — the turn made at cell `i−1`, given to cell `i` so it lines up with
  the step ending there. NaN when either step has zero length or is not one frame long (it bridges a
  missing frame, or joins two positions at one frame): a turn across a gap is measured over another
  time than one frame interval, so it is not the same quantity.

#### Ensemble diagnostics

These read a cell table (`track_id`, `centroid_t` in **frames**, centroids in µm — `scale_centroids!`),
grouped into time-sorted paths by `_track_paths` (`track_correction.jl`; untracked rows are dropped).
Two positions are **consecutive** when their frame numbers differ by 1 (to `1e-6`). A **contiguous
span** of `k` steps is `k + 1` positions in a row, each consecutive with the one before it — every
frame in between is present once (two positions at one frame break the span).

- **`track_msd(df, spatial; max_lag = 10)` → `(lag, msd, sem, n)`.** `max_lag` is raised to at least 1.
  For each lag `L = 1 … max_lag`, every pair of positions `(pₖ, pₖ₊L)` of one track that is a
  contiguous span of `L` steps contributes `|pₖ₊L − pₖ|²`: all overlapping pairs, every track pooled.
  `msd` is their mean, `n` their count, `sem` = `_sem_from_moments(Σx, Σx², n)` (`track_diagnostics.jl`;
  NaN under 2 samples). Lags with no pair are left out, so `lag` (Float64, in frames) can skip values;
  no tracks → four empty vectors. MSD as the displacement measure: Beltman 2009.
- **`track_autocorrelation(df, spatial; max_lag = 10)` → `(lag, acor, sem, n)`.** `max_lag` is raised
  to at least 0. Per track, take the steps between consecutive positions, drop any of zero length, and
  normalise the rest to unit vectors `ûₖ`. For lag `L = 0 … max_lag`, every pair `(ûₖ, ûₖ₊L)` in one
  contiguous run whose start frames differ by exactly `L` — `L` steps apart in that list and in time, so a missing frame or
  a zero-length step in between breaks the span — contributes `clamp(ûₖ · ûₖ₊L, −1, 1)`. `acor` is the
  mean (so lag 0 is 1), `sem` and `n` as for the MSD, lags with no pair left out.
- **`plane_angle_profile(df, spatial; plane_z = nothing)` → `DataFrame(distance, angle)`.** 3D only:
  with fewer than 3 spatial columns, or no tracks, an empty frame with those two columns. The plane is
  horizontal at `z₀ = plane_z`, or the lowest z of any position when `nothing`. One row per step
  between consecutive positions with non-zero length, tracks in ascending `track_id` and steps in time
  order: `distance = |z_start − z₀|` (the step's START position), `angle = asin(|v_z| / |v|)` in degrees
  (0–90, the argument clamped to [0, 1]). Unbiased 3D motion averages 32.7° (Beltman 2009).
- **`drift_test(df, spatial; step_spacing = DRIFT_STEP_SPACING)` →
  `(p, statistic, n, mean_step, drifting, step_spacing)`.** Per track, walk the steps between
  consecutive positions in time order and keep one when its start frame is at least `step_spacing + 1`
  frames after the start frame of the last kept step of that track (the first always qualifies); so
  `step_spacing` counts frames **skipped**, and 0 keeps every step. `n` is the number kept and
  `mean_step` their per-axis mean (NaN-filled when `n = 0`). With `n ≤ d + 1` (d = number of `spatial`
  columns): `p` and `statistic` NaN, `drifting = false`. Otherwise Hotelling's one-sample T² of the `n × d`
  step matrix against a zero mean (Hotelling 1931), via HypothesisTests' `OneSampleHotellingT2Test`:
  `p = pvalue(test)`, `statistic = test.T²`, `drifting = p < DRIFT_ALPHA`. If the test throws (a singular
  covariance — identical steps, or an axis that never moves) the result is the same as too few samples.
  The roll-up passes x and y only.
- **`analyze_cell_pairs(df, spatial)` → `DataFrame(track1, track2, angle, distance, n_shared)`.** One row
  per pair of tracks, `track1 < track2`, rows in ascending (`track1`, `track2`) order. `angle` is the
  angle in degrees between the two tracks' displacement vectors (last position − first), NaN when either
  is zero. Shared timepoints are the frame numbers, rounded to integers, at which both tracks have a
  position (a track with two positions at one rounded frame keeps the later one in time); `n_shared` is
  their count, and `distance` is the minimum separation over them (`_dist`), NaN when there are none.
  The analysis is Textor et al. 2011's.
- **`track_pair_drift(pairs; far_quantile = 0.75, angle_thresh = 80.0)` →
  `(mean_angle_far, n_far, drifting)`.** Over the pairs where neither angle nor distance is NaN:
  `cut = quantile(distances, clamp(far_quantile, 0, 1))` (Statistics' default definition); the far pairs
  are those with `distance ≥ cut`; `mean_angle_far` is their mean angle, `n_far` their count, and
  `drifting = mean_angle_far < angle_thresh`. No usable pair → `(NaN, 0, false)`. Far-apart cells
  moving independently average 90° (Textor 2011).

#### Where the definitions deviate from celltrackR on purpose

- **"Can't compute" is NaN** (celltrackR reports a number): `overallAngle` under 3 positions
  (celltrackR: 0; one step has nothing to turn from), `straightness` at zero path length and
  `asphericity` of one position (celltrackR: 1). The edge-case golden records celltrackR's values
  and asserts NaN. Measured on three real movies (2026-12-20): no track was affected, since every track
  had at least 3 positions and moved.
- **A turn next to a step that is not one frame long is NaN** (celltrackR treats the positions as
  consecutive):
  `live.cell.angle` and `meanTurningAngle`. On two 3D T-cell movies, 58–59% of tracks have a gap,
  11–12% of the per-cell angles are dropped, and a track's mean turning angle moves by 3–4° at the
  median (up to 69°); the population median moves by ≤ 1.2°.
- **A time gap is not a lag.** The MSD, the autocorrelation, the plane profile and the drift test use
  only contiguous spans; celltrackR takes a track's positions as consecutive whatever their frames.
  The two agree on gap-free tracks; the snapshot pins the gap behaviour.
- **The drift test strides by frame number**, not by position in the track. Same agreement on
  gap-free tracks; over a gap, a position stride samples steps further apart in time than asked.

Not covered here, because they are Cecelia's own: the trailing-window measures (`track_windows.jl`),
approach speed (`track_approach.jl`), and the diagnostics roll-up, its findings and fits
(`track_diagnostics.jl`, `track_headings.jl`).

**Sources.** Beltman, Marée & de Boer 2009, *Nat Rev Immunol* 9:789, doi:10.1038/nri2638 ·
Rudnick & Gaspari 1986, *J Phys A* 19:L191, doi:10.1088/0305-4470/19/4/004 · Textor et al. 2011,
*PNAS* 108:12401, doi:10.1073/pnas.1102288108 · Hotelling 1931, *Ann Math Stat* 2:360,
doi:10.1214/aoms/1177732979 · Wortel et al. 2021, *ImmunoInformatics* 1–2:100003,
doi:10.1016/j.immuno.2021.100003.

### The `Track` struct and physical units

```julia
struct Track
    id::Int
    t::Vector{Float64}       # physical time (frame index × time_step, minutes)
    coords::Matrix{Float64}  # n_steps × n_dims, physical space (px × pixel_res µm), columns x, y[, z]
end
```

Column order is `TRACK_AXES` = `(:x, :y, :z)` (present axes only) — the loader reads centroids in that
order and code that needs one axis (the motion-dims detector, the 2D collapse) looks it up by name via
`_track_axis_cols`, never by position.

Coordinates are read **in pixels** from `obsm/spatial` and time **as frame index** from
`obsm/temporal` (via the `LabelProps` chain — no raw HDF5), then converted to physical units at
compute time using `img_physical_sizes(img)` (µm/px per axis + min/frame, read from `img.meta`,
persisted at import from the OME-NGFF scale transform). An image with no pixel size or no frame
interval is refused (`requires.scale`). A Z-stack with no Z spacing runs with 1 µm per plane, which
distorts every 3D measure, and is flagged in the task log and QC (`docs/MODULES.md` → *`scale`*).
Time is frame index × one interval for the whole movie, so uneven frame times aren't accounted for.

### Output — per-cell in cell `obs`, per-track in a companion table

Measures are split by their natural grain (no redundant broadcast):

**Per-cell → cell `labelProps/{value_name}.h5ad` `obs`** (one value per cell, `add_obs |> save!`):

| obs column | scope | meaning |
|---|---|---|
| `live.cell.speed` | per-cell | speed of the step ending at this cell (`step_speeds`; cell 1 = `NaN`) |
| `live.cell.angle` | per-cell | turn between the two steps before this cell, degrees (`step_turning_angles`; cells 1–2 = `NaN`) |
| `live.cell.window.{speed,displacement,straightness}` | per-cell | only with **Window (min)** > 0: over the window ENDING at this cell (`tracking/track_windows.jl`). Same duration for every value, so free of the track-length dependence of the whole-track measures; in minutes, so comparable across frame rates. `NaN` where the track does not cover the full window (its first minutes, or a window opening on a bridged gap) |
| `<pt>.cell.approach#<target>` | per-cell | approach speed toward the target population, µm/min: −Δ`min_distance#<target>` / Δt, positive = closing in (cell 1 = `NaN`). Only for targets whose `min_distance#` column exists when the task runs — run contacts first, then re-run track measures |

A per-step value belongs to the cell where its step ends (*Track measure definitions*). Untracked
cells get `NaN`.

**Per-track → `labelProps/{value_name}__tracks.h5ad`** — ONE row per `track_id`:

- `X`/`var` = the 10 track measures: `live.track.speed`, `.duration`, `.trackLength`,
  `.displacement`, `.straightness`, `.displacementRatio`, `.outreachRatio`, `.meanTurningAngle`,
  `.overallAngle`, `.asphericity` — plus, with a window set, `live.track.window.{speed,straightness}`:
  the median of the track's windowed values (`NaN` for a track shorter than the window).

**Why trailing windows, snapped to whole frames.** A centred window is symmetric only for an even
number of frames — 5 min on 1-min frames reaches ±2 frames (a 4-min span) while 0.5-min frames give the
full 5 — which would break the cross-frame-rate comparison the window exists for. A window ending at its
cell (like `live.cell.speed`) is exact for any whole number of frames.
The task snaps the asked window to whole frames (`window_span`), logs a `[WARN]` when that shortens it
("5 min" on 2-min frames measures 4), and banks both in QC (`windowMinutes`, `windowSpanMinutes`), with the share of cells that got a value
(`windowCellCoverage`) — low coverage means the window outlasts most tracks and the windowed measures
describe only the long-lived cells.
Re-running with the window off drops the windowed columns. One window per run (a second time scale is
a second segmentation run).
- `obs` = lineage carried over per track (`track_root`, `track_parent`, `track_state`,
  `track_generation`); `obs._index` = `track_id`. Plus `<pt>.track.approachIndex#<target>` per contacts
  target present at measure time: (first − last distance to the target) ÷ path length, the McCutcheon
  index toward the nearest target cell (surface, or centre after *Cell contacts (points)*), in [−1, 1]. The nearest target can change between frames, so
  this is approach to the population, not to one partner. It is in obs, not X/var, so deleting the
  contacts run (`_contacts_delete!`) can drop it with its per-cell sibling.
- Created via Python `anndata` (`tracking_utils.write_track_props`, called by the
  `track_props_run.py` subprocess) — new-file creation is Python's job (`docs/DATAMODEL.md`).
  Julia computes the measures (`tracking/motility/`) and hands the table over as JSON.

**Why a separate table, measures in `X`/`var`.** A track is the natural row, so per-track values
live once per track — not broadcast across every cell (the old, redundant design). Putting them
in `X`/`var` makes them **gateable**: track-property gating is just flow-gating pointed at
`{value_name}__tracks.h5ad`. The double-underscore suffix is reserved
(`is_reserved_value_name`) so it can't collide with a segmentation named `{x}_tracks`.

The per-track view is read with **`pop_df(img, "live", pops; granularity=:track)`** (one row per
track; the member cells' `track_id`s select rows from the track table — see `docs/POPULATION.md`).

### Cache & invalidation

`track_measures` is a deterministic function of the track coordinates, so it caches: the sentinel
is `live.cell.speed` present in the cell `obs` **and** the `{value_name}__tracks.h5ad` file
existing, **and** the run's QC (`motionDims`, `windowMinutes`, `scale`) matching the resolved `dims`,
the window asked for and the image's pixel size and frame interval, **and** the approach columns of every
contacts target present. A cached run is skipped; `forceRecompute=true` (the default) overrides. Anything
else recomputes, including measures from a version that banked no `scale`; a run removes the old record before it writes. **The tracking task owns
invalidation** — when btrack writes new `track_id`s it drops any stale `live.cell.*` /
`live.track.*` obs columns (`tracking_utils.py._write_back` via the `drop_obs` chain verb, see
`docs/DATAMODEL.md`); `track_measures` likewise drops any leftover broadcast
`live.track.*` from the cell obs when it runs. Re-running the composite recomputes against the
fresh tracking and rewrites the track table.

## HMM states and transitions (`behaviour.hmm_states`, `behaviour.hmm_transitions`)

The method is the tasks' `methodsText`; the code is `app/src/behaviour/hmm.jl`. Below it, from the
methods audit (`docs/validation/runs/*-methods-audit-hmm*.md`):

- **Order.** Cells missing a measure are dropped, then per track the noise filter, then *Normalise* and
  *Scale* over all pooled cells, then the fit, the decoding and the post-filter.
- **Normalise and Scale seldom change the states.** Each divides a measure by one number for all pooled
  cells, and a normal distribution per state absorbs that; only the log-likelihood, AIC and BIC move.
  They don't correct differences between images. Two exceptions: dividing by a negative statistic reverses
  the measure, so state numbers can swap, and a standard deviation is never fitted below 0.001 in the
  measure's own unit, after normalising. So states merge in a measure that varies less than that, or that
  *Normalise to* max shrinks that far because of one very bright cell (#3398); *Scale* keeps them apart. A
  statistic of 0, and a pick that isn't among the *Properties*, is skipped without a message.
- **Cells that don't move.** A step of exactly zero length has no direction, so with turning angle in the
  model the cell has no state there, nor at the step after. State shares then leave out cells at a full
  stop. A centroid rarely repeats exactly: none of 5,717 tracked cells in two real datasets did.
- **Weights.** Every cell with a state counts once, so long tracks and images with many cells weigh more.
  Tracks have no minimum length. One set of transition probabilities, per step and not per minute, serves
  all images, whatever their frame intervals.
- **Start.** One per measure: equal groups of cells by its rank, 0.9 probability of staying in a state,
  equal initial probabilities. The fit with the highest log-likelihood is kept. A repeated run gives
  identical states, and so does picking the measures in another order. Numbers rise with mean
  speed when speed is modelled, otherwise with the mean of the measure first in the alphabet, as normalised.
  Runs from before 0.2.16 can have other numbers, and with 2 states too another fit.
- **Stopping.** An iteration that adds less than 1e-5 to the log-likelihood, or 200 iterations; a fit that
  used all 200 is kept, with the QC warning `hmm.not_converged`.
- **Windows** (noise filter, post-filter) count the cells that have every measure, not frames, so they reach
  across gaps, and they shorten at the ends of a track. A post-filter tie goes to the lowest state number,
  also when the cell's own state is among the tied ones.
- **Include start** writes `NA_<state>` on every cell with a state and none before it, so also after a gap in
  the states, and does nothing with *Self transitions* off.
- **Combined states** join the numbers with a dot (`1.2_1.3`); a cell missing any of them has none.

## Manual track correction (`tracking.correct`)

Fixing a wrong track by hand happens in the viewer: Edit → *Tracks* ([`docs/UI.md`](UI.md) → *Edit*; plan
[`TRACK_DIRECT_PLAN.md`](todo/TRACK_DIRECT_PLAN.md)). The ops engine, the journal and its QC come from
[`CORRECTION_PLAN.md`](todo/CORRECTION_PLAN.md), with the old-R ground truth they port. The timeline below shows which
tracks look wrong and edits nothing.

`tracking.correct` and `tracking.correct_measures` run the same ops from a list. No panel builds that list any more, but
both can still be started from the Track page's form, a chain or the REPL, and old runs stay readable.

### The track timeline (`trackScheme`)

An overview of every track, on the Track canvas via **+ Track… → Track timeline**. Design and phases:
[`docs/todo/TRACK_SCHEME_PLAN.md`](todo/TRACK_SCHEME_PLAN.md). Its edit queue is gone: **Correct** opens the image in
the viewer, on the *Tracks* strip. It carries no `analysisBoard` flag, as it is about one image.

**Every track is a lane over frames, drawn as one rect per contiguous run.** A gap is therefore the
absence of a rect, which is what makes the picture answer the question the XY worklist could not:
"are they both from the same timepoints?" Select two lanes and any frames they SHARE are drawn in
red: the engine refuses `track.join` for exactly those tracks.

**A lane gap and a `gap` candidate are different things, and the panel prints both counts.** A
candidate is two track ids the detector believes are one cell; a lane gap is a frame inside one track
where the cell was never detected. On the reference image (`zolIMa/fXgbTl`, `memTom`, 396 tracks over
31 frames) that is **23 candidates** against **306 tracks carrying 735 holes** — 382 of one frame, 189
of two, 90 of three, 74 of four. So most of what a user might want to repair is invisible to the
detector.

**A proposed join is drawn, not described.** Sort by **Broken pairs** and the two halves of each
candidate sit on neighbouring rows, worst first; a line runs from the end of one to the start of the
other — amber where the join is possible, red and dashed where the two tracks share frames and the
engine would refuse it. Every other sort scatters a pair across the panel, which is why the one
comparison the surface exists for used to need scrolling to make.

**One user-facing word: FLAGGED.** The scan flags tracks; a flag proposes an op. "Candidate" and
"detector" were internal nouns that had reached the UI — *"what is the fix detector … i didn't know what
this was"* — so the controls name the observation instead: the filter is **Flagged** (not
*Candidates*), the sort is **Broken pairs** (not *Join candidates*), the threshold section is **Flagging**
(not *Sensitivity*, which never said what it was sensitive to), and each knob's tip says what it
flags. The header count reads `23 flagged`, and
hovering it says what that is and what it is not — the terse/long split `QC_TEXT` uses, because
"flagged" and "with gaps" measure different things and a reader will assume they do not.

**The timeline takes ONE population; its two siblings take any number.** A cohort plot's answer to
several populations is several facets — that is what the comparison IS — but the timeline shows one
image's tracks, and a `track_id` is only unique within one (image, segmentation), so a second ticked
population is not a second facet, it is a second set of ids that can't be told apart. It resolved
`groups.find(mine) ?? groups[0]` and drew one, so the extra ticks were input it discarded in silence.
The plot declares the policy (`singlePop` on its registry entry), the rail reads it (`singlePopFor`, in
all three hosts, so it cannot mean different things on different canvases) and the arithmetic is one
shared function (`utils/selection.ts` — `toggleSelected` with a `single` flag, plus `narrowToSingle` for
a selection made while the policy did not apply). Five copies of that three-line toggle existed before,
one per host plus `chipSelect`; single-select would have been a sixth that disagreed.

**Panels cross-reference through the canvas, not through each other.** The track selection lives in the
gating canvas's `shared` bag (`useViewState`, the same mechanism as the highlighted populations), so
selecting lanes in the timeline is the same act as choosing what the **Tracks** x/y panel draws — it
re-requests with `ids=`, which bypasses the endpoint's cap, so a selected track outside the top-N is
still drawn. Draw, Read and Show act on the viewer from *Viewer picks* (`CorrectionCockpit.vue`), which the timeline's
pencil opens. The link is offered through the
view context (`selTracks` + `setSelTracks`) rather than an event on `InteractivePanel`, which is
generic infrastructure and must not learn what a track is; a host that provides neither still gets a
working panel that simply talks to nobody.

Arithmetic lives in `frontend/src/plots/trackScheme.ts` (runs, ordering, windowing, overlap, join
pairs, hit-testing) and is unit-tested; the view renders SVG directly rather than through Observable Plot,
as every pixel has to map back to a (track, frame).

**From the viewer, not from a table.** **Draw** a region around the cells in the viewer, then
**Read** → `GET /api/tracking/selection` resolves the enclosed labels to their tracks, selects those
lanes and scrolls to them. **Show** puts the selection on its own layer — and only that layer:
sending the segmentation too drew every track in the image beside it, which puts the picked tracks
back in the haystack they were picked out of.

**Show opens this panel's image first.** The viewer resolves overlays against the image it holds,
not the one the request names, so pressing *Show* while the viewer was on another movie asked for
a segmentation that image does not have. The panel now points the viewer at its own image through the
one canonical open path, and declines with a line when no viewer is open rather than force-launching one.
The route refuses the mismatch as a backstop.

**Show flies to a track's LAST frame, not its first.** The tracks layer draws each track as a trail
up to the current timepoint, so at the first frame there is one point and no track — the layer is
on, the viewer is in the right place, and there is nothing to see.

**The selection carries its SCOPE.** A `track_id` is only unique within one (image, segmentation)
pair, so the canvas shares `{imageUid, valueName, ids}` rather than a bare id list
(`lib/trackSelection.ts`). A panel on a different segmentation of the same image **adopts** the
selection's segmentation instead of ignoring it; a panel on a different IMAGE does not, because that
is a comparison the user set up deliberately. Sharing ids alone was shipped first and was wrong: with
the timeline on `importTest2` (314 tracks) and the Tracks plot on `memTom` (396), selecting lane 277
asked `memTom` for a track it does not have and drew an empty box reading "0 selected tracks of 396".

**Edits made in the viewer are not on the timeline until *Update measures*.** It draws the stored tracks and says so
while such edits wait (`composables/useWaitingEdits.ts`).

**The timeline takes EVERY track, and pays for it by asking for less.** `GET /api/tracking/paths`
gained `occupancy=1`: timepoints only, with `x`/`y`/`label` returned as empty arrays so the wire shape
is unchanged (exactly as `y` already is for a 1-D segmentation). Measured on a real image the full
shape costs ~641 B per track, so 5000 tracks would be ~3.2 MB of coordinates for a panel that reads
none of them. A path plot caps at a top-N because 5000 polylines are a hairball; a lane list capped is
just a lie — "pick track 2001" has no answer if 2001 was never sent, and the panel cannot even say it
exists. So occupancy mode defaults to a 20000 cap, and the fly-to-viewer button fetches that one
track's geometry on demand with `ids=`.

**A TRACK POPULATION PICKER picks what the track panels show.** All three track views sit on the
population rail (`rail: 'pops'` + `TRACK_FAMILIES`) and take the same `series` the Analysis board hands
its cohort plots — so a picker already on the Track canvas is the picker, rather than each panel growing
a private segmentation `<select>`. A track population is what a user chooses; the segmentation is the
storage detail underneath it. `compareMode: 'image'` on this canvas, because it is one image by
construction — the cohort comparison is the board's job.

**Which picker, and why not the gating tree.** The Track canvas's rail follows the ACTIVE panel
(`railFor`, as the board's does): a gating plot gets the mutating `PopulationManager`, a track view gets
the read-only `SeriesPicker` — populations grouped by segmentation, each row carrying its family. Wiring
the track views to the gating tree was tried first and could not work: the tree has no `popType`, so the
canvas had to invent one (its own `props.popType`, i.e. `track`) while a track panel resolves its family
from the registry (`live`, the first declared). `filterSeriesToPopType` then correctly dropped every
ticked population and the panels silently fell back to the whole segmentation — the picker was on screen,
was clicked, and reached nothing. `interactiveViews.test.ts` now pins the round trip for every declared
family, and the timeline gained the family `<select>` its siblings already had (`PopFamilySelect` +
`usePopFamily`, one resolution for the control and the request).

This makes the Track canvas the SECOND polymorphic rail host. `docs/todo/CANVAS_MANAGER_RAIL_PLAN.md`
Decision 5 says module pages stay static, and its stated reason is "indirection with no second case" —
this is that case: one canvas hosting both a tree that is edited and three views that slice by population.

**The candidate list is scoped like the lanes.** `GET /api/tracking/issues` takes `pops` and resolves its
cells through the same `track_plot_groups` the paths route uses (`track_group_frame`). Without it, ticking
a population narrowed the picture and not the ranking: candidates could name tracks that were not on
screen, and the two counts the panel prints beside each other were tallied over two different track sets.
A POOLED group yields no ranking rather than a wrong one — a `track_id` is unique only within one (image,
segmentation), so an op built from pooled cells would name two different cells.

**There is no "which set of tracks" picker.** All three track panels had one, and it was the wrong
control twice over: it listed every `value_name`, so on the reference image `default` and `three` were
offered as sets of tracks and answered "Not tracked" — and once the rail lists populations GROUPED BY
SEGMENTATION, it is redundant, because a row already names both. Measured on `zolIMa/fXgbTl`, the rail
offers `importTest2 → /_tracked`, `importTest → /_tracked` and `memTom → /_tracked, /hbk, /hbk/_tracked`,
and nothing at all under the four untracked sets — so every tracked label set is reachable and no
untracked one is offered. `/_tracked` is injected per tracked segmentation by `/api/plots/populations`
(root-level only when tracking was UNGATED, else `/<gate>/_tracked`), which is what makes deleting the
select lossless rather than merely tidier. With nothing ticked a panel still needs a segmentation, and
`resolveTrackValueName` picks a tracked one.

**The scan's thresholds are exposed** (a collapsed *Flagging* section). They matter more than a
default can: on the reference image the same 374 tracks yield **10 candidates** at `jumpQuantile 0.999`
and **309** at `minLen 15`. The panel seeds the knobs from what the server actually used
(`thresholds` in the response) and sends only what the user moved, so the measured defaults live on the
Julia constants and are never copied into TypeScript to drift.

**The app finds what looks wrong, the user judges it.** `find_track_issues` ranks the flags and names the op that would
mend each (`GET /api/tracking/issues`). Selecting a flagged lane says why it is flagged; the viewer's Next opens the same
flags one by one, with the right tool.

**Tracking again replaces hand edits, so the app asks first.** `applied_track_edits`
(`app/src/applied_track_edits.jl`) counts the edits still in the table. The correction journal is
append-only, so it is read against the run log and the table: an edit stops counting once the populations
tracked before it were tracked again, the labels were segmented or measured again, or its track set was
deleted. An edit that can't be placed counts. The module page, Rerun, Queue after and a chain's Replay, Resume or Continue ask through `confirmTrackEdits`
(`frontend/src/lib/trackEditsGuard.ts`); a chain's Run lists it in its pre-flight.

**Touching cells are flagged, never repaired automatically** (kind `touch`). Two cells segmented as one
for a few frames leave track A ending as neighbour K's object takes on its volume, and a new track C
starting as that object shrinks again. The flag proposes joining A and C; hovering it says which frames
the shared object covers, where K's size and shape are wrong. **Which cell is which afterwards is a
guess:** on 14 T cell movies, where colour could tell, the cells had changed places in about half the
cases (39 of 76). If they did not, link A to C's first cell. If they did, link A to K's cell at that frame, then K
to C's: the same tracks as a swap and a join (the ids can differ). Some flags are one cell
cut into pieces, so look before applying. Limits: `TRACK_TOUCH_*` in `track_correction.jl`; *touch frames* in *Flagging*, 0 turns it off.
Numbers: `docs/validation/runs/2026-12-24-cut-and-touching-cells.md`.

**Two cells in one outline are flagged too** (kind `merged`, `app/src/tracking/merged_cells.jl`): a tracked cell at least 2.5 × its
usual size (the median of 4 frames before and after; *size ×*, 0 = off), with a neighbour of about the gained size that is there in
the frame before or after the ones it is that big in, and gone in this one (no cell of half its size or more at its place either, whatever its track). Each frame is a flag of its own; the frames of a touch have that one. The
viewer offers *Split outline* on it, the timeline only taking the cell out of its track. Of 46 judged by eye, 28 were two cells in one and 9 were not;
milder ones are missed. A cell **cut** in pieces can't be found this way: a cell that shrinks as another appears is mostly two
coming apart again. Numbers: `docs/validation/runs/2027-01-02-two-cells-in-one.md`.

**One cell tracked twice is flagged too** (kind `duplicate`). btrack sees positions only, so each piece of a cell that
stays in pieces gets its own track; an extra track under *Minimum duration* is dropped, a longer one stays. The flag asks about two
tracks closer than 0.8 mean cell diameters in at least 5 frames (*twice frames*) and 80% of the frames they share, and
proposes to remove the shorter one. When each track has a stretch the other lacks (more than 3 frames: the cell went on as the other piece), removing one would lose it, so it proposes to
break the later track where the earlier one ends; linking the earlier one to the rest is left to the user. **It is a question, not a finding:** two cells that stick together look the same. Removing the track mends the count and
the track, not the outline: size and shape stay those of a piece until the pieces are merged in *Cells*, frame by frame. *Track diagnostics* and the QC of
*Track measures* count the same pairs. Limits: `TRACK_TWICE_*`. Numbers: `docs/validation/runs/2026-12-31-one-cell-tracked-twice.md`.

**While edits wait in the viewer's log, the flags are looked for in the cells as shown** (`pending=1`,
`app/src/tracking/waiting_scan.jl`): the tracks of the replay, and centre and size counted from the pixels for every cell
whose outline a waiting edit changed. *Update measures* will write the same numbers, so a flag fixed or called fine stays
away after it. A cell drawn or split off that is in no track gets a flag of its own (kind `new`); which track it belongs to
is for the user to say (*Start a track*, or *Add to track* with one selected). Splitting two touching cells does not mend the track, so that flag stays while a track that went into the
touch still ends before one that came out of it starts; it is marked `outlineFixed` once the shared object is put right in every frame, and `joint` names the cells still to split. Both flags last
until *Update measures*: afterwards the sizes are right and the cell is in the table, and the break is found again only if
it is within the limits of a gap. All this is for two touching cells: in a cluster of three, the second flag can go
once the first two tracks are joined, and is then not counted before the update. Joining before splitting avoids it. The viewer's
Tracks strip steps through these flags and says how many are left before *Update measures* starts (`docs/UI.md` → *Edit*),
always with the default limits; those under *Flagging* are the timeline panel's own. The timeline scans the stored tracks, since those are the ones it draws.

**A flag with nothing to fix can be called fine** (`app/src/tracking/fine_flags.jl`). Selecting a flagged lane lists its
flags; *Fine* takes one off the list, and *Flagging* lists those taken off. Track ids change with every edit, so a
flag is known by the edit it proposes and the cells that is about, with frame and position (`flag_key`). It stays away when
tracks are edited, renumbered or tracked again, and is asked again when those cells changed: a new segmentation, a
redrawn outline, a new pixel size. Record: `corrections/fine_{vn}.jsonl`, who and when, last line per flag counts.

**A track correction is an `obs` rewrite and nothing else.** It moves cells between `track_id`s and
maintains the lineage columns; it never touches `X`/`var`, so the cell table needs no re-measure.
That is why it is cheap, and why it is a separate task from segmentation correction (which rewrites
the label store and *does* force a re-measure).

| Op | Effect |
|---|---|
| `points.remove` | untrack the given cells (`track_id := NaN`) |
| `points.add` | attach cells to a track, or to a new one when no `trackId` is given |
| `track.remove` | untrack every cell of a track |
| `track.join` | fold track B into track A; **B ceases to exist** |
| `track.split` | cells at/after a timepoint become a new track |
| `track.swap` | two tracks trade their cells at/after a timepoint; both ids stay |

Ops are pure functions over a label-keyed frame (`app/src/tracking/track_correction.jl`) and are
applied **in order**, each seeing the previous result — so the op list is a replay script, which is
what makes a correction reproducible from the producing task's output plus the journal.

Three rules that are not obvious:

- **The write is never population-scoped.** `add_obs` aligns by label and writes `NaN` for every
  label *absent* from the staged frame, so staging a population subset would untrack every cell
  outside it. A population may scope what the user can select; it must never scope the write.
- **A join refuses a temporal overlap.** Two tracks that both have a cell at one timepoint are not
  one cell. Old R silently re-assigned only the non-overlapping part, leaving B alive as a shorter
  remnant; consuming the overlap instead would give the joined track two cells at one time and make
  every `dt` — and so every speed — degenerate. Both are wrong, so the op fails and names the
  timepoints.
- **`cell_id` is renumbered and lineage is reconciled** after every batch. A joined track keeps A's
  parent/root/generation; a split fragment becomes a root. Daughters follow the cells that divided: to A after a
  join, to the new fragment after a split, to the other track after a swap. Those of a removed track become roots. `track_state` is per-cell and is left
  alone. Old R maintained none of this — it only ever wrote `track_id`.

**Invalidation.** The task drops stale `live.cell.*` / `live.track.*` obs columns itself (the same
thing btrack does when it rewrites tracks), so a standalone correction can never leave measures
describing the previous assignment. The composite **`tracking.correct_measures`** chains
`tracking.correct` → `tracking.track_measures` to recompute them; `track_measures` rebuilds tracks
from `obs.track_id` alone, so it recomputes correctly after any correction.

**Edits made in the viewer wait in the edit log** (`corrections/edits_{vn}.jsonl`) with the outlines, in one undo
order (`track_edits.jl`). The tracks shown are the stored ones with the log replayed over them. Each edit is
stamped with the tracks it was made on (`track_stamp`), so on other tracks it is not applied, only counted as stale.
While edits wait, tracking, `tracking.correct` and deleting a track set are refused, and so is *Measure labels* when
one of them changes the present tracks (`waiting_edits.jl`). They are made in Edit's *Tracks* strip (`docs/UI.md` → *Edit*).

**Writing the edits** (*Update measures*). `tracking.update_tracks` (`update_tracks.jl`, hidden) when only tracks were
edited; with an outline edit too, `segment.update_measures` writes both. See `docs/SEGMENTATION.md` → *Track edits in
the update*.

**Journal.** `tracking.correct` appends every applied op to `{task_dir}/corrections/{value_name}.json` — the same
per-segmentation sidecar shape as `gating/{value_name}.json`, written with `write_json_atomic`. This
is the durable, per-image edit history; old R's died with the Shiny session. *Update measures* appends one entry per
**edit** instead: `op` is the action (`track_link`, `track_give_back`, `track_break`, `track_points_remove`,
`track_remove`, `track_start`, `track_add`, or `draw` for a cell drawn into a track), `ops` the ops it took. `applied_track_edits` counts
entries by their `runId`.

## Tracks as a plot (`trackPaths`)

Tracks were viewable only in the viewer, which is fine for judging one cell and useless for a
figure: a viewer screenshot cannot be recoloured by a measure, put beside another condition, or
exported as vectors. `TrackPathsView` is the plot half — an interactive-view registry entry, so it lands on the
Track canvas **and** the Analysis board with panel chrome, zoom and PNG/SVG/CSV export attached.

Three modes, because "the tracks" is three questions:

| Mode | Shows | Why |
|---|---|---|
| Paths | the polylines where the cells were | the spatial picture, the one the viewer draws |
| Star | every track translated to a common origin | position discarded, SHAPE preserved — the celltrackR rose family (Wortel et al. 2021, doi:10.1016/j.immuno.2021.100003); directed migration fans, a random walk fills a disc |
| Rose | one arrow per track, start → end | net displacement, when hundreds of paths have become a scribble |

- **Axes are always square** (`pathDomain` in `frontend/src/plots/trackPaths.ts`). A track plot
  stretched to its panel turns a straight run into a diagonal, destroying the one thing these modes
  exist to show.
- **Start and end markers are a toggle** (*ends*, on by default). A hollow circle where a track starts
  and an X where it ends carry the direction a bare polyline cannot — but they are two extra marks per
  track, and on a 500-track cohort they are most of the ink. "Which way did they go" and "how much ground
  did they cover" want opposite answers, so it is a per-panel setting rather than one decision for every
  image. Absent in *rose*, which has arrowheads instead.
- **Geometry comes from `GET /api/tracking/paths`**, in the same wire shape the correction surface
  reads — one Julia helper (`track_path_dicts`) builds it for both routes, so they cannot drift.
- **The colour-by list is not a second vocabulary.** It comes from
  `/api/gating/channels?popType=track`, the same call the track-gating axes read, so anything you can
  gate on you can colour by (motility measures + the per-track cell aggregates).
- **The colour is a whole-track value, even under a cell-level population.** A track only partly
  inside the population is drawn from its member cells, but `area.mean` is averaged over every cell
  of the track — the motility columns can only be whole-track (`{vn}__tracks.h5ad`), so the
  aggregates match them. The picker's tooltip says so. One colour kind per group: a named numeric
  aggregate (`{base}.sum`) is numeric in every source by construction, and any other column is
  categorical only when every source in a pooled group reads it so (`_track_group_values`).
- **The cap is stated, not silent.** Longest-first, capped PER GROUP, and the plot reports
  `shown of total` — a hairball of 500 tracks looks exactly like a hairball of 5000.

### Both track plots compare like every other plot on the board

They shipped showing ONE image and no populations, on a board whose entire purpose is comparison —
every summary plot there can already put treatments side by side and populations side by side. So both
now take the **same selectors the summary aggregator takes**, and a two-condition figure is one plot
instead of two screenshots.

A **group** is one (images × population) cell of the comparison, and it is what the plot facets or
colours by:

| The board's control | What it means here |
|---|---|
| `compare` = *this image* | one group, the first selected image (the mode that exists to focus on one) |
| `compare` = *per image* | one group per selected image |
| `compare` = *pooled* | one group over every selected image |
| `compare` = *by attribute* | one group per attribute value; images sharing it pool into it |
| the population rail | one group per selected population (the plot declares its FAMILY — `live` / `track` / `trackclust` — on its registry entry, and the rail lists that family) |
| *pool to groups* | the selected populations collapse into one group |
| `Facet by` | small multiples versus one box |

- **One resolver, in the package.** `track_plot_groups` (`app/src/tracking/track_cohort.jl`) turns those
  selectors into `TrackPlotGroup`s — the frames each group draws from — and both routes are then thin
  JSON shapers. The attribute join is `image_attr_groups` (`model/set.jl`), the SAME one
  `POST /api/plot_data` uses, so "Treatment.Mouse" means one thing on every plot of a board; the
  population refs are `pop_df`'s own prefix grammar, read by `pop_df` itself.
- **The two plots pool a group differently, on purpose.** Paths keep a group's images and segmentations
  APART (a track's key is prefixed with what varies, so two movies' track 17, or two segmentations', are
  not one polyline); diagnostics POOL them (a condition is judged on all its replicates).
- **A cohort SPLITS; it never overlays, and there is no per-group colour.** Both plots draw one cell per
  group named by its facet TITLE (`splitsByGroup`, `frontend/src/plots/trackGroups.ts`). `Facet by`
  therefore means nothing here, so the plot-settings rail doesn't offer it on a track plot (the
  views' `visControls` in `interactiveViews.ts`). Two reasons, and the second is the load-bearing one:
  overlaying two conditions is unreadable in every mode (paths have unrelated coordinate frames; a
  star/rose fan turns to scribble — the SHAPE is the readout), and telling groups apart by colour needs a
  swatch legend, which costs the colour channel `colorBy` exists for **and** breaks the house rule that
  we never use Plot's inline legend (it wraps the svg in a `<figure>` whose swatch div eats height and
  clips the bottom axis in a fixed-height panel — `plots/plot.ts`). So the diagnostics keep their two
  meaningful colours (blue = the measurement, amber = the expectation) at any group count.
  *(the maintainer, 2026-08-19: star and rose split too — the first cut overlaid them with an image colour per
  track and a two-swatch legend, and it read as one scribble.)*
- **Facets share ONE domain, and their cells stay square** (`facetGrid`/`facetBox`,
  `frontend/src/plots/facetGrid.ts` — also what the UMAP's small multiples measure with). Two conditions
  on two scales are not a comparison, and a stretched track plot is a wrong track plot. The title is a
  `Plot.text` mark inside each cell, not a facet header: a header is per COLUMN and cannot name a cell of
  a grid, and the grid is what keeps four conditions readable instead of four slivers.
- **The group cap is a stated omission.** `maxGroups` (12) bounds the work — a 5-image cohort crossed
  with four populations is 20 diagnostics batteries on one click — and `dropped` comes back so the plot
  says how many it left off. Silent truncation reads as "covered everything".

### A track view never defaults to `default` — or to the active segmentation

Both are routinely untracked. On the reference image (`zolIMa/1/fXgbTl`) `default` and the active
`three` carry no tracks while `memTom` holds 374 — so a panel defaulting to either reported "nothing to
review" for an image with 31 correction candidates. `GET /api/gating/channels?popType=track` therefore
returns **`trackedValueNames`** (via `is_tracked`, which reads only the obs column list), and every track
surface resolves through one helper, `resolveTrackValueName`: a persisted choice that is still tracked →
the active segmentation if it is tracked → the first tracked one. The picker disables the untracked
entries rather than hiding them, so "why is this one not offered" has a visible answer.

## Track diagnostics — the QC battery (`track_diagnostics.jl`)

"Can this tracking result be trusted, and what kind of motion is in it." The first five checks are
celltrackR's QC battery (Wortel et al. 2021), defined in *Track measure definitions* → *Ensemble
diagnostics* and **validated against celltrackR 1.2.2** — the `diagnostics golden — …` testsets match its
output, which pins the conventions as well as the arithmetic (see below).

| Check | Statistic | Read it as |
|---|---|---|
| Displacement | MSD vs lag over every overlapping pair of positions (`track_msd`), log-log slope | 1 = random walk, 2 = directed, <1 = confined |
| Persistence | mean cosine between two steps `lag` apart (`track_autocorrelation`), and the lag where it hits 1/e | slow decay = directional migration; flat at 0 = none; negative = jitter |
| Volume edge | step angle vs distance to the lower z plane (`plane_angle_profile`), 3D only | unbiased 3D motion averages **32.7°** (Beltman 2009) at every distance; a sag ONLY near the edge is a tracking artefact |
| Drift | Hotelling's T² on step displacement vectors (`drift_test`) | a net field direction — stage drift *or* chemotaxis, the user decides |
| Track pairs | angle vs distance between every pair of paths (`analyze_cell_pairs`) | far-apart pairs average 90°; lower = the field moves together. Red = the viewer's *Next* calls them one cell tracked twice |
| Step size | each step (µm) against the same step ÷ its track's median step (`track_step_sizes`), with the two limits of the jump check drawn in | red = past both, so *Next* flags it: the track probably jumps to another cell |
| Fürth fit | `MSD = 2N·M·(τ − P(1 − e^(−τ/P))) + 2N·σ²` on the MSD curve (`msd_furth_fit`; Fürth 1920 + Michalet 2010 noise offset) | M (µm²/frame) and P (frames) don't depend on track length; σ (µm) is the detection-noise floor under every speed and angle. Field drift adds a ballistic term and inflates P — read P only when the drift finding is absent. P well above the 1/e lag usually means noise is scrambling step directions, which σ quantifies. P is only measured inside the fitted lags: below one frame it reads `<1 f` (unresolved; M and σ still fit), past the longest lag `ok = false` and M is dropped too (the two trade off) — neither reaches the cohort |
| Track length | Spearman ρ of per-track speed vs duration (`track_duration_bias`) | fast cells leave the volume sooner and their tracks break more often; \|ρ\| ≥ 0.3 over ≥ 30 tracks = speed partly measures track length (`tracking.duration_bias`) |
| Alignment | order index φ = \|Σv\|/Σ\|v\| per frame (`track_order_index`; Vicsek & Zafeiris 2012) | 1 = all cells one way; a step up over time = a field-wide event. Read against the dashed chance line (`order_chance`, from each frame's own step lengths), not 0: with three steps a frame reaches ≈ 0.5 by chance |
| Heading | per-track net XY bearing, PER MOVIE (`track_headings.jl`): Rayleigh on the angles (one-way) and on doubled angles (two-way), and radiatR's uniform / one-way / two-way von Mises models by AICc weight (Fitak & Johnsen 2017) | the arrow (one-way) or the axis (two-way) past the dashed ring = a preferred direction at p < 0.05. The two-way axis is what Alignment and Drift cannot see — their vector means cancel when cells run both ways along a fibre or vessel |

**The dots of *Track pairs* and *Step size* open the viewer.** A click opens Edit → Tracks on that track, at the frame
it is about: where the step arrives; for a pair *Next* flags, the frame *Next* goes to; for any other pair, the first
frame both are in. A lasso selects its tracks and the viewer highlights them (`useDotSelection`,
`plots/dotGestures.ts`), their jumps in red (`trackJumps`), also a jump across missed frames, which no track line draws
otherwise. A step is red while it has the length it was flagged with (`jumpTest`), so a mended one is not. What is red
is what *Next* asks (`next_flags`): the viewer's own checks on the whole segmentation, whatever population is drawn,
without the flags called fine. It reads the stored table, so edits count after *Update measures*. The red ones are
always among the dots drawn; the rest is an even sample, on the plot and in its CSV. Pairs are not compared above
`PAIR_SCAN_MAX_TRACKS` (800) tracks; *Next* still finds the doubles there.

**Three things that are easy to get wrong, and are pinned by the goldens:**

- **`step_spacing` is not optional.** Consecutive steps of a persistent cell are correlated, so
  Hotelling's T² on every step is significant for essentially any real dataset. On the golden fixture:
  every step → p = 5.2e-4, steps 3 frames apart → p = 0.11. Same data, opposite verdict. The parameter
  counts frames SKIPPED, so the stride is `step_spacing + 1` and `0` means every step. Drift is tested
  in **xy only**: stage drift is an xy phenomenon, and z would fold focus drift into the same verdict.
- **A time gap is not a lag.** A btrack table's tracks are not contiguous — a dropped detection leaves
  non-consecutive frames, and indexing by position would average a 4-frame displacement into the lag-1
  MSD. Only contiguous spans count (*Track measure definitions* → *Where the definitions deviate from
  celltrackR on purpose*).
- **The autocorrelation lag counts steps between the two steps compared.** Lag 0 is a step with
  itself, the trivial 1.0; celltrackR numbers the same curve by the number of steps the span covers, so
  its point `L` is lag `L − 1` here.

**Not assessed is not zero.** A drift p with too few decorrelated samples, an sem at n=1, a plane angle
for 2D data — all `NaN` in the package, all `null` on the wire, all absent from the plot. A verdict
invented from a matrix that cannot be inverted is worse than no verdict; `drift_test` on a *noiseless*
drift returns no p-value at all, and says so.

**Routine, not available.** The earlier pair diagnostics (`analyze_cell_pairs`, `track_pair_drift`) shipped exported and reachable from nothing — no task, no route, no view. A
diagnostic nobody can open is a diagnostic nobody has. So one roll-up (`track_diagnostics`) is now read
two ways:

- **`tracking.track_measures` banks the findings as QC on every run**, whether or not anyone looks —
  drift, confined motion, edge artefact, duplicate pairs. `msdSlope` and `persistenceLag` join
  `COHORT_METRICS`, so a movie whose motion reads as confined while its peers are random walks shows up
  as a cohort outlier. `driftP` deliberately does NOT: a p-value is not a quantity to take a median of.
- **The `trackDiagnostics` plot** (Track page → **+ Checks**, and the Analysis board) draws the curves
  and shows the SAME findings, rendered from the same objects. The panel cannot disagree with the QC
  line, because neither computes a threshold of its own. On the board it draws one curve per group (see
  *Both track plots compare like every other plot on the board*), each group's arms named in the header
  line and in its findings.

**Pooling a group's images is a concatenation — except for the pair scan.** Every diagnostic here is
per-track or per-step arithmetic: MSD at a lag IS the mean over every subtrack of that lag, from
whichever movie it came, so pooling the FRAMES is exact and combining per-image curves afterwards would
mean re-deriving that weighted mean (and its SEM) a second, quietly different way. Two things then have
to be true, and neither announces itself when broken:

- **Track ids are per image.** `pooled_track_frame` offsets each frame's ids by a round decimal stride
  (so `1_000_017` is readably image 1's track 17) — a plain `vcat` merges two different cells into one
  track and invents the step between them, which is a curve measured over a path that never happened.
- **A pair of tracks from different movies is not a quantity.** The two cells were never in the same
  field, so `track_diagnostics(…; group_col = :__pool_grp)` runs the O(n²) scan within each group; the
  far-pair angle would otherwise be dragged to a meaningless average. Pinned by the *a pooled frame never
  pairs two movies* testset, which asserts the pair count is exactly twice a single movie's. The
  `PAIR_SCAN_MAX_TRACKS` guard follows: it is measured on the LARGEST group (`_pair_scan_size`), because
  the cost of a pooled condition is Σ nᵢ² and not (Σ nᵢ)² — guarding on the total would report "not
  checked" for every pooled arm, three ordinary movies being enough to pass 800.
- **A bearing from one movie is not comparable with another's.** The tissue sits at a different angle
  in every movie, so the headings are the second exception: `track_headings` runs once per `group_col`
  value, and `pooled_track_frame`'s group value is the frame's index in the INPUT list so
  `track_group_headings` can name each entry by its source. The *Heading* mode therefore draws one cell
  per movie, never per group.

### Headings — one way or two (`track_headings.jl`)

Ported from **radiatR** (J. D. Kirwan, CRAN 0.1.3, GPL ≥ 3, https://github.com/JohnKirwan/radiatR,
audited at `8bf7191`): the three closed-form models of its `circ_model_select` (uniform, one von Mises
mode, two equal antipodal modes; Fitak & Johnsen 2017, doi:10.1242/jeb.167056) with κ from
`circular::A1inv` as radiatR fits it, and the critical ring of its `add_critical_r`. The Rayleigh tests
are HypothesisTests' `RayleighTest`. Golden values come from radiatR's own code + circular 0.5.

- **Why at all.** Alignment (φ) and Drift (Hotelling) test a VECTOR mean. Cells that run both ways
  along one axis cancel it, so both read "no direction". The Rayleigh test on doubled angles (θ and θ+π
  coincide) is the test that sees it. On RFtn9f's T cells, 2 of 17 movies preferred the two-way model
  with Akaike weight ≥ 0.97; φ and drift did not flag them. The effects are small (R̄ ≈ 0.1 over ~600
  tracks), which is why the ring and arrows are drawn on their own zoomed scale.
- **One heading per track: the net XY displacement**, first → last position, `HEADING_MIN_STEPS` (3) steps
  or more. 0 = right, 90° = up ON SCREEN (image y is negated). Not the per-step directions: consecutive
  steps of one cell are not independent, and the Rayleigh test assumes independent angles. The tracks of
  one movie still share the field, so a p-value is a statement about that movie, not about the mouse.
- **The ring is solved from the printed p**, not radiatR's asymptotic `sqrt(-log(α)/n)`
  (`rayleigh_critical_R`), so an arrow past the ring and p < α cannot disagree. One ring serves both
  tests: same n, same α.
- **The rose is area-true** (radius ∝ √count). radiatR scales the radius with the count, which draws a
  bin with twice the tracks four times as big.
- **Not ported:** radiatR's two mixture models (numerical fits), its loaders and arena heading rules,
  circular regression, the circular boxplot, and `path_sinuosity` — whose step-length term sits outside
  the `p·(…)` product that Benhamou (2004) and trajr's `TrajSinuosity2` both use (not reported upstream
  yet).

## Track-property gating — done, end-to-end

Gating on track properties (one point per track) is a first-class **`track` pop_type**, wired all
the way from the per-track store through the API to a dedicated Tracking-module canvas and to
ribbon rendering in the browser viewer. Ports R `tracksInfo`. Source plan (kept as a record of the
design, not a spec of what is): [`docs/todo/PLOTTING_CANVAS_AND_TRACK_DF_PLAN.md`](todo/PLOTTING_CANVAS_AND_TRACK_DF_PLAN.md),
Phase 3 shipped 2026-08-20.

- **`track_props` (`app/src/tracking/track_props.jl`).** Compute-on-read per-track table keyed by
  `track_id` (== `label`, so the gate engine's by-`label` membership works unchanged): `num_cells`
  + motility from `{value_name}__tracks.h5ad` + on-read aggregates of any requested **cell** column
  (numeric → `.mean/.median/.sum/.qUp/.qLow/.sd`; categorical → per-category frequency `{m}.{cat}`).
  Nothing persisted — never stale, no re-run when new cell measures appear (same "derive don't
  duplicate" choice as the track table).
  - **Numeric vs categorical is auto-detected** from the decoded type + values — no config map
    (replaces the old R `config.yml` `labelStats`). `_is_categorical_col`: a non-`Real` column
    (anndata `string-array`/`categorical` decode to `String`) → categorical (e.g.
    `hmm.transitions = "1.3"`); a `Real` column with any fractional value → numeric (continuous, e.g.
    `speed = 10.12`); a `Real` all-integer column with few distinct levels → categorical (integer
    code set, e.g. `hmm.state ∈ {1,2,3}`; threshold `_MAX_CATEGORICAL_LEVELS`). The integer rule is a
    heuristic (a wide-spread integer count stays numeric); `categorical`/`numeric` kwargs force a
    column either way. The string/categorical-encoding path is exact, so a producing task can
    guarantee correct detection by writing a true categorical as an anndata `categorical`.
- **`pop_df(img, "track", pops; …)`.** Gates evaluated DIRECTLY over the `track_props` table;
  gate map in `gating/{value_name}__tracks.json`. `granularity=:track` → gated track rows;
  `granularity=:cell` → expand to member cells. Distinct from `pop_type="live"` +
  `granularity=:track`, which gates *cells* then aggregates to tracks. See `docs/POPULATION.md`.
  Verified on KDIeEm B (gate on `live.track.speed`; track rows ↔ expanded cells).
- **Gate-map storage.** `gating_path(task_dir, vn; pop_type="track")` →
  `gating/{vn}__tracks.json`; `save_pop_tree!`/`load_pop_tree` route by `pop_type`.
- **Gating API is track-aware.** `is_track_grained(pop_type)` (package, `popmanager/types.jl`) routes
  `popType ∈ ("track","trackclust")` at every gating endpoint: channels list motility + cell-
  aggregate columns, pop CRUD persists to `{vn}__tracks.json`, plots read from the per-track
  table.
- **Tracking-module canvas.** `frontend/src/modules/TrackingModule.vue` mounts the extracted
  `GatingPlots` component with `pop-type="track"` — one canvas shell, two family bindings (Gate
  page = `flow`, Tracking page = `track`).
- **Viewer ribbons.** `is_track_pop = get(p, :is_track, false) || get(p, :has_tracks, false)` in
  `api/src/overlay_author.jl` — a track-poptype pop (`is_track = true`) draws as a ribbon layer in
  the browser viewer, kept in sync with the gating selection. The source plan's "napari Tracks
  layer" bullet is defunct — napari is being dropped in favour of the browser viewer + the offline
  renderer.
- **Untracked dots (dim / hide / show).** With a segmentation's tracks drawn (its Tracks eye, or the
  pops' cell-track ribbons), a gated cell the tracker never followed keeps its dot at `UNTRACKED_DIM`
  (0.35) of its colour — dimmed, not hidden, so the mismatch stays visible. A per-set select in the
  Tracks section, *dim* by default; *hide* drops those dots, *show* draws them as usual. The draw
  spec's `dimUntracked` lists the segmentations dimming applies to, `hideUntracked` the subset whose
  untracked dots are dropped; a recording does the same (`_overlay_parts`, `api/src/overlay_author.jl`). Each ribbon row reads
  `tracked / gated` cells (`trackedLabelCount`). `docs/todo/TRACK_SUBPOP_GATING_PLAN.md` Decision 9.
- **Ribbons by sub-population.** Two Tracks colour modes for a flow population with sub-populations:
  *sub-population* paints each hop in its arriving cell's sub-population colour (the raw flicker; a
  cell in two takes the first, in none the `trackMixed` grey), *dominant sub-population* paints a
  whole track in its class colour (`track_classes`, docs/POPULATION.md → *Track class*; grey =
  mixed). The viewer reads `GET /api/gating/track-classes` per drawn ribbon and maps it onto rows
  (`stepRgbFor`, `utils/viewer/trackClass.ts`); a recording reads the same server functions
  (`_step_colours`, `api/src/overlay_author.jl`). Under each ribbon row the mode shows the level picker
  (only when deeper sub-populations exist) and, for the dominant mode, the threshold and `% mixed`;
  both are stored on the population (`trackClass`), so a movie and the plots follow them.
- **Tail fade.** A ribbon fades by age, as napari and Imaris draw tracks: the hop arriving at the
  frame on screen is solid, older hops fade to a floor (`TAIL_ALPHA_FLOOR`) over the tail length,
  so a tail shows which way the cell went. One rule for the viewer and every movie:
  `tailAlpha` in `shaders/overlay_quads.wgsl` (mip, brick and tile segment passes), fed by each
  segment's end timepoint (`SEG_STRIDE` lane 10) and the fade head/length (`trail` uniform; `ovx.zw`
  on the tile view) — `setOverlayWindow` → `setTailFade` in the viewer, `trail_lanes` in
  `render_animation_run.py` for movies.
