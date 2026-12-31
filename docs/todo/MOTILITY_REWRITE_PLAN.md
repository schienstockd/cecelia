# Motility measures — clean-room rewrite of the celltrackR port

**Status:** **built** (2026-12-20). P0 (#3165), P1 (#3166) and P2 (#3187) merged in order; P3 is
branch `feat/motility-p3`. The definitions live in `docs/TRACKING.md` → *Track measure definitions*.

## Goal

Replace Cecelia's Julia port of celltrackR with an implementation written from the published
definitions. This does two things:

1. **Removes a licence conflict.** celltrackR 1.2.2's `DESCRIPTION` says `License: GPL-2`, which in
   R's licence field means version 2 only (or-later is written `GPL (>= 2)`). The repository has no
   `LICENSE` file. Cecelia is GPL-3-or-later, and GPL-2-only code can't be combined with GPL-3 code.
   The port is a function-by-function translation. Its own headers say "Julia port… not
   one-to-one", while [`THIRD_PARTY.md`](../../THIRD_PARTY.md) calls it a "from-scratch
   reimplementation", which it is not. [`docs/RELEASING.md`](../RELEASING.md) marks the licence blocker "Satisfied", but that
   covers attribution, not compatibility. (Not legal advice. The fix is cheap enough to make anyway.)
2. **Fixes the structure the port inherited.** See *Code issues* below.

Every output stays the same (Decision 2). Changing behaviour is a separate step, after the rewrite
(P3).

## What is ported, and where it runs

Every ported function has a production caller (checked 2026-12-18). Dropping dead code won't make the
problem go away.

| Ours | celltrackR original | File | Used by |
|---|---|---|---|
| `track_length`, `track_duration`, `track_speed`, `track_displacement`, `max_displacement`, `track_straightness`, `track_displacement_ratio`, `track_outreach_ratio`, `track_overall_angle`, `track_mean_turning_angle`, `track_asphericity`, `vec_angle` | `trackLength`, `duration`, `speed`, `displacement`, `maxDisplacement`, `straightness`, `displacementRatio`, `outreachRatio`, `overallAngle`, `meanTurningAngle`, `asphericity`, `vecAngle` | `app/src/tracking/track_metrics.jl` | the `live.track.*` measures (`tracking.track_measures`); `track_windows.jl`, `track_approach.jl` |
| `step_speeds`, `step_turning_angles` | `subtracks(i=1/2)` with `increment.cell.id=TRUE` | `app/src/tasks/tracking/track_measures.jl` | the `live.cell.*` measures (only caller: the task, `track_measures.jl` ~365) |
| `track_msd`, `track_autocorrelation`, `drift_test`, `plane_angle_profile` | `aggregate(…, squareDisplacement)`, `aggregate(…, overallNormDot)`, `hotellingsTest`, `angleToPlane` / `distanceToPlane` | `app/src/tracking/track_diagnostics.jl` | the diagnostic checks, run on every measures run, and the Diagnostics plot |
| `analyze_cell_pairs`, `find_duplicate_tracks` (removed since), `track_pair_drift`, `_vec_angle_deg` | `analyzeCellPairs`; QC vignette §2.3 and §3.1 | `app/src/tracking/track_correction.jl` (~807–925) | the diagnostic checks; track correction |

P1 moved every row into `app/src/tracking/port/` (`measures.jl`, `ensemble.jl`, `pairs.jl`); the File column says where each was before.

**Not ported, and out of scope:** celltrackR's simulation, bootstrap and clustering functions.

**Our own code, which stays as it is:**

- in `track_diagnostics.jl`: `msd_log_slope`, `msd_motion_kind`, `persistence_lag`, `msd_furth_fit`,
  `track_duration_bias`, `track_order_index`, `plane_artefact` and the roll-up
- `track_headings.jl`: a radiatR port. radiatR is GPL (>= 3), which is compatible, but
  `THIRD_PARTY.md` has no row for it (P0).

These consume the ported functions' outputs. Their interfaces don't change.

## Code issues to fix in the rewrite

1. **Steps are computed many times over.** `track_speed`, `track_straightness` and
   `track_outreach_ratio` each call `track_length`, which builds the step distances again. Windows and
   diagnostics build them again too. The rewrite builds **one step table per track** (step vectors,
   time between frames, lengths, gap flag), and every measure, window and diagnostic reads that table.
2. **The step functions sit in the wrong tier.** `step_speeds` and `step_turning_angles` are pure
   geometry, but they live in the task file, `tasks/tracking/track_measures.jl`. They belong under
   `tracking/`, beside the per-track measures, built on the same step table. (The windows,
   `track_windows.jl`, build a sub-`Track` and call the per-track measures; approach,
   `track_approach.jl`, differences target distances, not positions. Both keep their own logic.)
   The task keeps only: load the data, run the measures, write the results, run QC.
3. **Ported code and our own code share files.** `track_diagnostics.jl` and `track_correction.jl`
   each mix the two. After the rewrite the clean-room code sits in files of its own, so the
   `THIRD_PARTY.md` row and a reviewer can point at exact paths.

## Behaviour the rewrite does NOT change (P3, the maintainer's call)

- **Gap handling is inconsistent.** The diagnostics never treat a time gap as one step
  (`track_diagnostics.jl`: "a time gap is not a lag"). `step_turning_angles` and
  `track_mean_turning_angle` measure the angle across a bridged gap as if the frames were
  consecutive. `step_speeds` divides by the real interval, so speed is fine.
- **The value for "can't compute" varies:**
  - NaN: `track_length` with 0 points; `outreach` at zero path length; `displacementRatio` at zero
    max displacement; `overallAngle` and `meanTurningAngle` under 3 points; `asphericity` for 1-D
    tracks and at zero variance
  - 0: `duration` and `displacement` under 2 points
  - 1: `straightness` at zero path length; `asphericity` under 3 points
  - NaN also: `speed` at zero duration (under 2 points, or repeated timestamps); the angle at a
    zero-length step (`step_turning_angles`, and `overallAngle` when the first or last step has zero
    length); `meanTurningAngle` when every angle is NaN (otherwise it averages the angles that
    aren't); `step_speeds` for the first cell and where Δt = 0; `step_turning_angles` for the first
    two cells
  - 0 also: `maxDisplacement` under 2 points

  The P1 spec pins every one of these, and P1 re-checks the list against the code before writing
  it, since this list was written by hand. These are celltrackR's conventions. Changing them moves stored
  results and breaks parity with celltrackR.

## Decisions (2026-12-18; Decision 1 is the maintainer's, 8 and 9 were taken by Claude on a parked session)

1. **Don't use celltrackR's code: rewrite it clean-room.** No permission is sought from the
   authors. Cecelia stops containing code derived from celltrackR, and P2 always runs under
   Decision 3. celltrackR stays cited as a method and as the reference the goldens come from.
2. **Outputs stay identical.** The rewrite has to pass the existing celltrackR goldens
   (`labelprops.jl` "Track measures (celltrackR golden)", `tracking.jl` "diagnostics golden — …",
   1e-6), the extended edge-case goldens from P1, and the P1 snapshots, compared with
   `isapprox(a, b; rtol = 1e-9, atol = 1e-6)` (NaN equals NaN), except angle columns, which use
   `atol = 1e-4` degrees. Angles need the larger floor: a truly 0 angle, such as between collinear
   steps, comes out of `acos` near 1 as 0.85e-6° to 1.7e-6° when the dot product is 1–4 ulps off,
   which a different but correct order of operations produces. The same floor applies to the
   existing goldens: P1 step 6 moves every angle assertion in `tracking.jl` and `labelprops.jl` to
   `atol = 1e-4` degrees. A difference is a bug in the new code unless the celltrackR golden for that case shows
   the old port was wrong. In that case the PR lists it and keeps celltrackR's value.
   **Except where the port deviates from celltrackR on purpose.** The MSD and autocorrelation never
   count a time gap as a lag, `drift_test` strides by frame number, not row index, and
   `overallAngle` is NaN under 3 positions where celltrackR gives 0. The complete list is the spec's
   (`docs/TRACKING.md` → *Where the definitions deviate from celltrackR on purpose*). For those cases the
   expected value is the port's documented behaviour (from the snapshot, or worked by hand from the
   spec), not celltrackR's, and the rule above doesn't apply.
3. **Clean-room protocol.**
   - **Dirty side.** Any session that has read celltrackR's source or the current port (including the
     one that wrote this plan) writes only:
     - the spec, in prose
     - the test oracle: goldens generated by running celltrackR, and snapshots generated by running
       the current port as a black box
     - the file split (P1)

     It writes no implementation.
   - **Clean side.** A fresh session implements P2 from:
     - the P1 spec
     - the papers in *Sources*
     - the test files
     - the function signatures that callers use

     It must not open celltrackR's source, its R docs or vignettes, the port-only files P1 creates
     (below), any git history of `app/src/tracking/` or `app/src/tasks/tracking/` up to **and
     including** P1's merge commit (`git log -p`, `--follow` and `git show` included), any later
     diff that touches `app/src/tracking/port/`, or
     `app/test/golden/celltrackr_golden.R`'s comments on conventions. Its brief lists these paths,
     and its PR states that it followed the rule.
   - **P1 makes the split this needs.** It moves every ported function (the per-track measures, the
     step functions, the ported diagnostics and the pair functions) into files under
     `app/src/tracking/port/` that hold nothing else. The non-ported pieces of `track_metrics.jl`
     (`Track`, `TRACK_AXES`, `_track_axis_cols`, `n_steps`) go to a neutral new file,
     `app/src/tracking/track_types.jl`, outside both `port/` and `motility/`, because our own code
     uses them (`_collapse_to_2d`, `_detect_motion_dims` in the task file). After P1,
     `track_metrics.jl` is gone. `track_diagnostics.jl`, `track_correction.jl` and the task file
     hold no ported code: only our own code (the task file keeps its motion-dims and 2D-collapse
     helpers) plus calls into `port/`. The clean side may read and edit those files and
     `track_types.jl`. It writes everything under `motility/` new and points the callers at it. In
     the same commit that adds `motility/`'s `include` lines to `app/src/Cecelia.jl`, it removes
     `port/`'s, because one module can't define the same method twice and still precompile. The
     `port/` files stay on disk, not loaded, and the clean side doesn't touch them.
   - **The dirty side deletes `port/`.** Once the clean commits pass the goldens and the snapshot, a
     dirty-side session adds the last commit, deleting the files in `app/src/tracking/port/`.
     That way the port never appears in a diff the clean side has to read to check or commit its
     own work. The clean side's work ends before that commit.
   - **New code goes in new files** (`app/src/tracking/motility/`), and the PR deletes the old ones
     rather than editing them, so a reviewer sees no line carried over.
4. **The spec is written from the literature and pinned by reference outputs.** Definitions go into
   [`docs/TRACKING.md`](../TRACKING.md) → *Track measure definitions*: formula, units, the value when
   it can't be computed, and which step each per-cell value belongs to, each cited to a paper below.
   Where a convention is celltrackR's choice and not in any paper (for example asphericity = 1 under
   3 points), the spec states the behaviour and cites the golden value, not celltrackR's code.
   Matching behaviour that has been observed copies no code. The same page then serves users and the
   validation record ([`VALIDATION_RECORD_PLAN.md`](VALIDATION_RECORD_PLAN.md)).
5. **Structure.** `app/src/tracking/motility/`:
   - `steps.jl`: the step table and the per-cell step values
   - `measures.jl`: per-track measures over the step table
   - `ensemble.jl`: MSD, autocorrelation, the drift test, plane angle and distance, and cell pairs

   Our own diagnostics stay in `track_diagnostics.jl`, and track correction stays in
   `track_correction.jl`, both calling the new functions. The drift test keeps HypothesisTests'
   `OneSampleHotellingT2Test`, not a hand-rolled T². Exported names and signatures stay as they
   are, so callers, the MCP tools and the frontend don't change.
6. **Gap handling and "can't compute" values are separate decisions (P3).** They are measured first
   and are the maintainer's call. They're not part of the rewrite.
7. **Past releases are fixed going forward.** Every release since v0.1.0-rc1 (2026-06-30) ships the
   port: 24 public GitHub releases as of 2026-12-18. The release notes for the first release after
   P2 say the port was replaced, and why.

8. **Releases continue until P2 merges.** Each release before then ships the port again, and its
   notes say the port is being replaced. Holding releases would stop fixes reaching users, and the
   port has already been in 24 releases. The maintainer can reverse this at the plan's PR.
9. **P2 is gate G8 of 0.3.0** ([`RELEASE_0_3_0_PLAN.md`](RELEASE_0_3_0_PLAN.md)), with the fallback
   "at 2027-02-28, cut 0.3.0 without it and carry the open blocker", like G4.
10. **The clean side's work is reviewed for clean-room compliance before the port is deleted.** A
    separate review agent, which may read everything, compares `motility/` with the port and with
    celltrackR's source, looking for carried-over structure, names, comments or quirks that only
    reading the code explains. It checks each convention traces to the spec or a paper, and reads
    the clean agent's tool log to confirm it opened nothing on the forbidden list. Anything it flags
    is rewritten by another fresh clean agent before the deletion commit. Its verdict goes in the PR.
11. **R with celltrackR 1.2.2** comes from the old R version's renv on the dev machine, or, if that's
    gone, an isolated environment installed for the purpose. The generator records the version it ran.

## Sources (checked against Crossref, 2026-12-18)

- Beltman, Marée & de Boer (2009). Analysing immune cell migration. *Nat Rev Immunol* 9:789–798.
  doi:10.1038/nri2638. Track length, displacement, speed, straightness, turning angle, MSD,
  autocorrelation.
- Rudnick & Gaspari (1986). The aspherity of random walks. *J Phys A* 19:L191–L193.
  doi:10.1088/0305-4470/19/4/004. Asphericity.
- Textor et al. (2011). Defining the quantitative limits of intravital two-photon lymphocyte
  tracking. *PNAS* 108:12401–12406. doi:10.1073/pnas.1102288108. Angle to the imaging plane, and
  cell-pair analysis for double-tracked cells.
- Hotelling (1931). The generalization of Student's ratio. *Ann Math Stat* 2:360–378.
  doi:10.1214/aoms/1177732979. Drift test on step vectors.
- Wortel et al. (2021). CelltrackR. *ImmunoInformatics* 1–2:100003.
  doi:10.1016/j.immuno.2021.100003. The paper's methods text, not the package's code, is open to the
  clean side. It's also cited as the reference the goldens come from.

## Phases

- **P0: correct the record (small, one PR, any time).**
  - `THIRD_PARTY.md`:
    - The celltrackR row says "port", names the files, and says "GPL-2 (version 2 only per
      `DESCRIPTION`); being replaced by a clean-room rewrite (`docs/todo/MOTILITY_REWRITE_PLAN.md`)".
    - Add a radiatR row: `track_headings.jl`, GPL (>= 3), compatible.
  - `docs/RELEASING.md:136`: the licence blocker reads **open** until P2 merges. Every `v*` tag
    publishes an installable GitHub Release, so a release before P2 ships the port again. Per
    Decision 8, `RELEASING.md` says releases continue while the blocker is open, and the cutting
    checklist gains a step for the release-note sentence.
- **P1: spec and oracle (dirty side).**
  1. Give `app/test/golden/celltrackr_golden.R` a per-track and per-step block. Today it generates
     only the diagnostics goldens. The per-track goldens in `labelprops.jl` ("Track measures
     (celltrackR golden)") have no committed generator, and its edge cases (~671–700) are values the
     port asserts, not values celltrackR produced. Re-derive those from celltrackR, then add
     edge-case tracks:
     - 1, 2 and 3 points
     - stationary (zero length)
     - collinear
     - 2D
     - a 1-D degenerate track
     - a track with a missing frame

     Run it against celltrackR 1.2.2 (old R version's renv on the dev machine) and add the values as
     testsets. For the missing-frame track, a celltrackR value is the expected value only where the
     port intends parity. Where it deviates on purpose (Decision 2), the testset says so and asserts
     the documented value.
  2. Snapshot tests, run through the current port as a black box:
     - **The synthetic movie in `pipeline_golden.jl`** (2D, 10 frames, straight lanes, no gaps): its
       track-measures output (`live.track.*`, `live.cell.*`) and diagnostics summary.
     - **A planted 3D track table** built in the test (seeded random walks and persistent walks, with
       missing frames and turns, plus a pair of near-duplicate tracks): every ported function's
       output, the diagnostics roll-up included. This is the one that covers 3D, the plane angle, the
       gap rule and the frame-number stride, which the synthetic movie can't.

     Also run once on one real tracked movie and keep the result locally (no lab data in the repo),
     for the P2 check.

     *As built:* the function snapshot uses a planted 2D lane table of the synthetic movie's shape
     (`lanes2d`) beside the 3D table (`walks3d`), both with the roll-up summary and its findings
     (`app/test/golden/motility_snapshot.{jl,json}`). The task itself is snapshotted end to end on the
     committed real movie instead of the synthetic one: `tracking.track_measures` on KDIeEm (two-photon,
     62 tracks, 21 with a missing frame), once in 3D and once collapsed to 2D with a 3-minute window,
     every `live.track.*` and `live.cell.*` value (`motility_task_snapshot.json`). Its cells are already
     in the repo, so the snapshot is committed rather than kept locally. The larger real check
     (2026-12-20) used two 3D T-cell movies from the RFtn9f project, J3ujwy (813 tracks) and Qpzc4V
     (978 tracks). Both runs of the task and every function in `motility_snapshot_outputs` ran on
     temp copies, once with main and once with P1, and all 4,716,055 values were identical. The
     outputs stay local (lab data).
  3. Write *Track measure definitions* in `docs/TRACKING.md`, as a subsection of *Track measures*
     (Decision 4). This includes the deliberate deviations from celltrackR.
  4. Split the files (Decision 3): move every ported function into `app/src/tracking/port/`, so
     that the files the clean side edits hold no ported code and P2 can drop `port/` whole.
  5. Scrub notes taken from celltrackR's code out of every file the clean side may open: source
     comments, docstrings and test comments that name celltrackR's R files, its internal arguments
     (`subtracks`, `overlap`, `increment.cell.id`, `step.spacing`) or how its functions are built.
     Each becomes a behaviour statement that points to the spec. Grep the allowed files for
     `celltrackr|subtracks|overlap|increment.cell|step.spacing|hotellingsTest|R/` (case-insensitive),
     and read a few lines either side of each hit. A citation of the paper or of golden values may
     stay.
  6. Loosen every angle assertion in `app/test/suite/tracking.jl` and `labelprops.jl` to
     `atol = 1e-4` degrees (Decision 2). Grep for `angle` in both files and take every hit, not only
     the exact 0°, 90° and 180° checks. Comparisons that round and then use `==` (the plane-angle
     set, the pair-angle `Dict`) become element-by-element `isapprox`, with each distance paired to
     its angle and given its own tolerance. The values don't change, only how strictly they're
     compared.

  P1 changes no behaviour.
- **P2: the rewrite (clean side, fresh session, one PR).** Build `app/src/tracking/motility/` from the
  P1 spec (Decision 5) and point the callers at the new functions. A dirty-side session then deletes
  `app/src/tracking/port/` as the PR's last commit (Decision 3). Pass the goldens
  and the snapshot (Decision 2). Match the P1 outputs on J3ujwy and Qpzc4V (values only; regenerate them
  from P2's merge base if a change to the measures has landed since), and time `tracking.track_measures`
  on them before and after:
  the step table should make it no slower, and the PR reports the number. Update `THIRD_PARTY.md`:
  celltrackR moves from "Derived from / ported" to "method (no code reused)", like the CODEX row.

  *As built (2026-12-20):* `app/src/tracking/motility/{steps,measures,ensemble}.jl`, written by
  clean-side agents from the spec, the papers and the tests. Goldens, snapshots and the full suite
  pass (32,070 passed, the same as the base). On J3ujwy and Qpzc4V, all 4,716,055 values match
  main within the tolerance: the per-track and task outputs are bit-identical, and the rest
  differ by float rounding (largest: 6e-9 relative, in the Fürth fit). The KDIeEm task took 2.10 s
  against 2.03 s before (median of 3, with other jobs running). `port/` was deleted in the last
  commit, and the frontend star plot's comment no longer calls it a port.
- **P3: behaviour (the maintainer's call, after P2).** First count how many tracks have bridged gaps,
  and how much the angle measures change if steps across a gap are dropped, on the real movie. Then
  decide on the gap rule and the "can't compute" values. Each change is its own PR, and its own
  golden values come from the new definitions, no longer from celltrackR.

  *As built (2026-12-20, the maintainer's decisions):* both changes in one PR, since they move the same
  measures and need one re-run. A turn next to a step that is not one frame long is NaN (`Track`
  carries its frame interval; the task passes the time step). "Can't compute" is NaN everywhere
  except the true zeros of one position (length, duration, displacement, max displacement). Also: a
  contiguous span breaks at two positions on one frame (MSD and autocorrelation), `track_order_index` uses
  `_frames_apart` (#3186), and the spec no longer says `vec_angle` is exported. The celltrackR
  goldens keep celltrackR's values and assert the deviations. Measured on KDIeEm, J3ujwy and Qpzc4V:
  34–59% of tracks have a gap, 8–12% of per-cell angles are dropped, a track's mean turning angle
  moves 3–11° at the median, population medians by ≤ 1.2°; the NaN rules touched no track.

## Kill / scope criteria

- If an output can't match the snapshot without reading the old code, stop and hand it to a
  dirty-side session to write that case into the spec. The clean side never reads the old code to
  fix a mismatch.
- No behaviour change in P2. Anything that looks like a bug fix is noted for P3.

## Overlap

- [`MOTILITY_METRICS_PLAN.md`](MOTILITY_METRICS_PLAN.md) (P3 dwell unbuilt): new measures land on the
  step table after P2. Before that, they land in their current place, and P1's file split moves them.
- [`TIME_PARAMS_PLAN.md`](TIME_PARAMS_PLAN.md) (in progress): the windows' time units. P2 keeps the
  signatures in `track_windows.jl`, so the two don't collide. Rebase P2 after it.
- [`BEHAVIOUR_READOUT_PLAN.md`](BEHAVIOUR_READOUT_PLAN.md) P2 (parked) adds descriptors as "one
  celltrackR call at the existing site". After P2 here, that site is `motility/measures.jl`, and a
  new descriptor is written from a paper, like the rest. Before P2 is done, adding to `port/` from
  celltrackR's code would grow the code that has to be replaced, so wait or write it from the
  literature.

## Open for the maintainer

- Decisions 8 and 9 (releases continue; G8 with a fallback) were Claude's call on a parked session.
  Reverse either at the PR.
