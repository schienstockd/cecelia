# "I've checked this": a user's tick on a result

**Status:** built: P0 (#3283), P1 + P2 (#3287), P3 (#3288). The Track page waits for
[`RUN_RECORD_PLAN.md`](RUN_RECORD_PLAN.md) P4. The maintainer
picked the layout from mock-ups (*Layout*); the smaller choices marked *(proposed)* are the author's.

## Goal

A user who has looked at a result says so with one small tick, per image and per function, and can see
later what they still have to look at. The sidebar's flow then tells "ran" from "checked".

Today a green dot in the sidebar means the page's step ran on every image, and the Status column says
"Done". Neither says whether anyone looked. On Cleanup the Status badge is one per page, so a drift
correction someone checked is indistinguishable from the AF correction run after it.

## What exists

| Piece | What it does | Use here |
|---|---|---|
| `handChecked` / `set_hand_check!` (`run_log.jl`), `POST /api/images/handcheck` | `{by, at}` on one `done` run, picked by `taskId` | Same write, second field (Decision 2) |
| `HandCheckButton.vue`, behind `recordHandChecks` | The maintainer's "Looks right", evidence for a feature's tier | Unchanged |
| `handCheckRuns` (`utils/runLog.ts`) | Newest `done` run per output of ONE function, keyed on `outputValueName ?? valueName`; the backend sends that name for new image versions only, so two segmentations of one version collapse to one line | Not reused: the backend builds the list (Decision 6) |
| `stale_outputs_for` (`correction_staleness.jl`) | `stale`, `unknown`, `out_of_step` (task ids: stale, or a current maker whose output is gone) | Says which ticks no longer stand |
| `GET /api/analysis/lineage` → `stores/staleOutputs.ts` | Per image `stale` / `staleUnknown`, refetched when a run starts or ends (not on a gate edit) | Carries the new list |
| `imageModuleStatus` (`ImageTable.vue`) | The Status badge, from the task store, rolled up to one per page | Keeps saying Active / Queued / Failed |
| `taskPageScope`, `taskLanding` (`utils/kiwiTurn.ts`) | Which page a function belongs to | Which runs a page's cell lists |
| `pageCoverage` / `flowRows` (`setRecipe.ts`, `flowRail.ts`) | n of N images a page is done on, and the dot | The menu tick |

## Decisions (2026-12-23)

1. **What is ticked: one output of one function on one image.** It is stored on the run that made it.
   **First version: the Cleanup and Segment pages only** *(proposed)*, so an output is an image version
   or a segmentation. For those two the run log says whose result is on the image now. For the rest it
   doesn't, and a tick that outlives its result is worse than none:
   - tracks: one label set can hold several track sets, one per tracked population, under one identity;
   - a clustering's identity is its suffix alone, without the table or the label sets it covered;
   - a population reader (clustering, HMM states, spatial) is not followed through the cells it read;
   - bin, crop, resample and the projections write a NEW image's `default`, one identity for all.

   Those pages keep today's Status badge and dot. Track is the next one wanted; each joins once its
   runs record what they lack.
2. **A separate field, `userChecked: {by, at, outOfStep?, stoppedRun?}`.** *(proposed)* `maturity_sweep.mjs` counts every
   `handChecked`, whoever made it, so sharing the field would turn users' ticks into maturity evidence.
   A user's tick never changes a tier.
3. **Everyone has it, with no preference to switch on.** *(proposed)* It never blocks a run, a page or
   "next". Not ticking anything leaves the app as it is, apart from the Status cell's text on
   the two pages.
4. **Status cell: names what's left** (the maintainer's pick, *Layout*). Two lines at most.
5. **The sidebar's dot becomes a tick** when the row is done on every image and every listed run on
   that page is checked, with at least one listed run on each image. An image whose page is done from its state
   alone (migrated, hand-gated) has none, so its set keeps the dot. Otherwise the dot keeps today's meaning. "Next" keeps its arrow.
6. **One line per output: the newest `done` run that wrote its pixels** *(proposed)*. The backend works
   this out; the browser only draws it, and nothing is deleted from the log.
   - An image version: the newest run whose output it is (`_run_output_identity`, which also resolves
     the fixed names of drift and AF correction).
   - A segmentation: the newest run that wrote the label set, or rewrote its pixels in place (a label
     correction, alone or with measures: `rewritesInPlace` on the task or one of its steps).
   - Not listed: a run logged `unchanged`; an output no longer on the image; the source image's
     `default`; `segment.branching`, whose identity says `labels` though it is registered under
     `branch_labels`; a run that only adds measures (re-measure, AF cells). Measuring again leaves the
     masks alone, so it leaves the tick too.

   | What happened | The line |
   |---|---|
   | Re-run, corrected, or overwritten by another function | Now the later run's, unticked |
   | Something it was made from was replaced (its run is in `out_of_step`) | "Input changed", unticked. Can be ticked again |
   | A later segment + measure (or correct + measure) of that name failed, was cancelled or interrupted | "Later run stopped", unticked: the masks may already be the stopped run's. Can be ticked again |
   | Output deleted | Gone. Made again under the same name: the new run's, unticked |
   | The record can't tell (`staleUnknown`) | Keeps its tick: the person did look, and nothing says it changed |

   In doubt the tick goes, and that is accepted:
   - Replacing only the image a segment + measure run measured on also shows "Input changed", though the
     masks are the same: `stale_outputs_for` doesn't say which input it was.
   - A stopped composite counts even if it never reached the masks (a refused overwrite, say).
     Single-step runs don't count: they swap their result in at the end.
   - Both lines can be ticked again, since the person looked at what is there; nobody has to re-run
     over good masks to get the tick back. The stamp stays on the newest `done` run and says what it was
     made in spite of: `outOfStep: true`, or `stoppedRun: <taskId>`. It stands until the output is written
     again or a newer run of that kind stops. The QC dot keeps saying a stale result is stale.

   A label correction takes the state of the segmentation it corrected, looked up past any
   `segment.branching` run of that name. While a run that writes the output is active, its line can't be
   clicked; the backend says so, from the log's `running` entries.

   **One test, "does this run write these pixels", serves the finished, stopped and running cases.** Yes
   for a plain writer of the name (`_run_output_identity`), and for a run with a `rewritesInPlace` step,
   named by that step's own param (`valueName`). It uses the lookup P0
   shares, since a bare `segment.correct` has no output identity by design. No for write-intos (re-measure,
   tracking) and branching.

   A later function that writes a NEW output changes nothing: AF correction after drift leaves the
   drift tick.
7. **It must not read as Cecelia vouching for a result.** The list always says who and when, and the
   words are the user's act: "Mark checked", "Checked by". The tick is a plain tick; the circled one
   already means "task finished" and "clean QC".
8. **One click per output.** *(proposed)* No "check everything" button: it would tick images nobody
   opened. Ticking the selected images at once waits for someone to ask.
9. **Only runs can be ticked.** A result migrated without a run log has no run, so it can't be, and
   neither can hand gating or Metadata.

## Layout

Status column, Cleanup page:

```
all checked, several      ✓ All 4 checked
one left                  ○ AF correction
                          ✓ 3 checked
two left                  ○ AF correction  +1 more
                          ✓ 2 checked
none checked              ○ AF correction  +3 more
one function, checked     ✓ Drift correction
nothing run here          —
ran, nothing to tick      a Done badge (only a re-measure, branching, an archived run)
```

The name shown is the newest unchecked run. Clicking the cell opens the list: one line per output, newest
first, each with its tick or empty circle, the function, the output's name when two lines share a
function, and "<profile>, <date>" or "Mark checked". Clicking a line ticks or unticks it. The list is
the existing `TeleportPopover` + `cc-actions-menu`.

Active, Queued, Waiting, Failed and Cancelled keep today's badge, on the first line, with one line under
it. Where there is a run to tick, "Done" is no longer a badge: the function's name with an empty circle says it.

## Build

**As built** (P0 to P2, where it differs from the text around it; what follows is the plan as written, so P0
describes the bug before #3283):
- P0: `measureLabels`' picker is hidden from a composite's second step on (`hideInComposite`), and any run
  that made the set counts as replaced by its correction. Corrections already logged are read the same way.
- A restarted task keeps its id, so a tick is matched by id and start time (`runAt`), and staleness also
  answers `out_of_step_runs`, by both.
- Renaming a set to a deleted set's name marks the deleted set's runs `outputGone` (`run_log.jl`), so they
  no longer pass for the maker. Readers still to follow (the
  chain run record, banked params, track-measure params, claim times, the RO-Crate, methods text): #3286.
- The store refetches when a run starts, fails or is cancelled too: those states are on the lines.
- `checkable_runs` walks the log itself with `run_writes_pixels`; it does not call `_run_maker`.

**P0. A cockpit correction names the segmentation it corrected** (its own PR, first: a bug on `main`,
reproduced in this plan's review on a copy of the `testpr` fixture). For `{valueName: B, labelOps}`,
`_run_output_identity` answers image version `default` for `segment.correct_measures`, so
`stale_outputs_for` takes the correction as the maker of the source image. Smooth, segment + measure
`B`, correct `B`, smooth again: the new smooth run is reported stale, and re-running can't clear it.
It hides real staleness too: the correction records no `replaces`, so tracks made on `B` before it are
never flagged, though `docs/SCHEDULER.md` says they are.
- What must hold for a correction of `B`, whatever `outputValueName` says (absent from the cockpit,
  `default` from a chain form; the run corrects and measures `B` either way). How is the builder's call: `task_params_name` and
  `run_entry_output_name` answer `B`; `task_output_name` answers `""`, a new exception in the composite fold
  (`measureLabels` alone answers its `outputValueName`); `_run_output_identity` therefore answers `("B", "labels", true)`, still a write-into, so
  it doesn't supersede the segmentation in the walk. A bare `segment.correct` keeps no identity, which
  the walk's `in_place` test needs.
- The browser's twin (`taskOutput.ts`, pinned to the Julia rule) follows, with the paired test on both
  sides; the definitions route folds only `writesInto` through composites today. An edge
  from a correction in a chain should prefill the corrected set in the next node (`nodeOutputValueName`).
- `AGENT_GUI_RUNS_PLAN.md` records this as a known gap: update it.
- A blank name on a logged run stays unresolved: today's active set may not be the one it ran on.
  `task_rewrites_in_place_key` returns `""` for composites on purpose (tested), so the step's name
  needs its own lookup.
- Corrections already logged have no `replaces`; derive it on read, or say in the PR why not.
- Tests, with the cockpit's params and a chain form's: the names above; the smoothing sequence; segment + measure,
  track, correct, where the tracks must be stale; and corrections on `B` and `T` not colliding in the
  scheduler's duplicate-run guard.

**P1. The record and the Status cell** (one PR).
- Julia: `set_hand_check!` takes which check it writes as an `@enum` (maintainer / user), never a raw
  field name; the route parses `kind: "user"` to it, and without `kind` behaves as today. The header of
  `run_log.jl` documents `userChecked`.
- Julia: `checkable_runs(img)` beside `stale_outputs_for`, implementing Decision 6. It extends
  what exists: `_run_maker` for the newest writer (plus the in-place and composite corrections, which
  it doesn't cover) and `stale_outputs_for` for replaced inputs, never a second detector. Lineage sends it per image only when asked
  (`?checks=1`, which the browser's store passes): the observer returns that response to Claude
  unfiltered, and who checked what is not its business here. The tick route returns the image's
  fresh list, so a click needs no refetch. A line's state is an `@enum` (checked, unchecked, input
  changed, later run stopped), a union type in the browser. Stopped runs are
  matched by Decision 6's one test, not by `replaces`, which a run that re-makes a deleted segmentation
  doesn't have. For the "ran, nothing to tick" row the backend also
  sends which functions have a `done` run, archive included (today's badge knows this session's runs
  only); `checkedRuns.ts` maps functions to pages with `taskPageScope`.
- `scripts/agent_eval/app_project.py`: `_RUN_WHO` strips `userChecked` too, since it holds a profile name.
- Frontend: a pure `utils/checkedRuns.ts`: (an image's list, page scope) → the cell's lines, and
  whether the page is fully checked. The cell and the menu both read it.
- `staleOutputs` store: holds the list.
- `ImageTable.vue`: the cell as its own component.

**P2. The sidebar tick** (same PR if small): `flowRows` gains `checked`; the tooltip says "checked on
9 of 16" while part-way.

**P3. A stale result stops counting as done** (its own PR, left open for the maintainer). A stale
output counts as not done in `pageCoverage`, so its row turns amber. Separate because `recipeProgress`
reads the same coverage: "next", Welcome and the Guides dialog all move back to the stale page, for
people who never tick anything.

**Docs with P1:** `docs/API.md`, `docs/inventory/`, `docs/todo/FLOW_RAIL_PLAN.md`'s dot description, and
the user-docs page that describes the image table, if there is one.

## Tests

- Julia: a tick writes `userChecked` and not `handChecked`, and the reverse; one test per row of
  Decision 6 and per kind it leaves out, plus drift ticked then AF run (the drift tick stands), two
  segmentations of one image version (two lines), a segmentation re-measured (its tick stands),
  segment, branching, correct under one name, an "Input changed" line ticked again (stands, then goes
  on a re-run), and a segment + measure interrupted after a ticked one (goes, can be
  ticked again), also when it was re-making a deleted segmentation, and
  corrections with the cockpit's exact params, finished, stopped and running.
- Lineage without `checks=1` carries no list.
- `maturity_sweep.mjs` ignores `userChecked`.
- `checkedRuns.ts`: every row of *Layout*, two outputs of one function, an empty list.
- `flowRows`: the tick needs every image; one unticked image brings back the dot, and so does one
  image with no listed run (a migrated set, a mixed set).
- GUI (Chromium): tick from the list, reload, still ticked.

## Known limits

- If the first segment + measure of a name stops while measuring and only the measuring is run again,
  no `done` run wrote the masks, so there is nothing to tick on that image.
- After an "Input changed" line is ticked, a second change to its inputs doesn't clear it.
- `set_hand_check!` writes the live log only, so a run already archived (past the newest 200 on an
  image, `RUN_LOG_CAP`) can't be ticked and is not listed.

## Left out

The pages Decision 1 leaves out, bulk ticking, a "looks wrong" state, a tick for Gate or Metadata, a "checked" line in the methods report
or Claude's briefing, and required checks. Each waits for someone to ask.
