# Run record: every result says which run made it

**Status:** planning (2026-12-24), nothing built. The maintainer asked for the plan; the decisions marked
*(proposed)* are the author's.

## Goal

Ask "which run made this result?" and read the answer off the result, not work it out from its name.

Today a result is a name (`B`, `driftCorrected`). To find its maker, the app walks the run log backwards
and re-derives, for each run, the name it would have written. Rename, delete, reuse of a name and
corrections in place each need their own exception in that walk.

## What exists (read 2026-12-24, `main` at `015f48694`)

| Piece | What it does |
|---|---|
| `_run_maker`, `_run_output_identity` (`run_provenance.jl`) | The walk: newest `done` run whose derived `(name, ns, into)` matches |
| `stale_outputs_for` (`correction_staleness.jl`) | Replays the log to say whose input was replaced since |
| `outputGone`, `run_entry_can_be_maker` (`run_log.jl`) | Mark set at rename, so a deleted set's run doesn't pass for the maker (#3287) |
| `checkable_runs` (`run_checks.jl`) | Its own walk, for the user's tick |
| `taskId` on an entry | Not unique: a restarted task keeps it. Readers pair it with the start time |
| `RUN_KINDS` (`analysis_runs.jl`) | Every kind of run with its results' own key; a track set's is its `track_source` |

**What it costs.** Three things the last weeks ran into:
- a label correction passed for the maker of the source image (#3283);
- a set given a deleted set's name inherits its history. Patched for four readers; #3286 lists seven more;
- the user's tick covers Cleanup and Segment only, because a track set or a clustering can't be told
  apart by name (`CHECKED_TICK_PLAN.md`, Decision 1).

**Measured on the maintainer's projects** (66 images with a run log, 1503 entries; a copy of the metadata,
read-only):

| | |
|---|---|
| Image versions with no maker found | 17 of 56 |
| Label sets with no maker found | 19 of 83 |
| Outputs `stale_outputs_for` can't judge (`unknown`) | 129, against 32 it calls stale |
| Finished runs with no `taskId` | 386 of 1211 |

Some of these were imported or predate the log, so no design recovers them. The record stops the number growing.

## Decisions

1. **Each start of a run gets its own `startId`** *(proposed)*, minted in `open_run_log!` and never reused. Not called
   `runId`: that is a chain run on HTTP and WebSocket. A composite already mints an id per run
   (`COMPOSITE_RUN_ID_KEY`, stamped on its carry-over files); a logged one takes its `startId` for that instead.
   `taskId` stays as the scheduler's handle and still joins a set-scope run's entries across images.
2. **One small record per image, `{1/uid}/outputs.json`** *(proposed)*: result → the run that made it.
   Not in the result files: that would touch every Python writer, and a label set's table is rewritten by
   runs that didn't make its masks. Not in `ccid.json`: tasks patch that file while they run.
   **Written inside `with_transaction(f, img)`**, the per-image lock that already holds across processes. The run
   log's own lock is within one process, and gets away with it because a lost write there is redone. Here a delete
   in the backend can meet a finishing run in the detached runner, and a lost write leaves the wrong maker for good.
   P1 first closes a gap in that lock: it claims its lock file by "is it there? then create it", so two processes
   can both claim it. `Pidfile` (Julia's standard library) claims in one step and goes inside `with_transaction`.
3. **A result is `(ns, name, version, part)`.** An image version has one part. A label set has `pixels`, `table`,
   `af` (the corrected-intensity columns `segment.afCells` adds) and one per track set, keyed by `track_source`
   as in `RUN_KINDS`. So a re-measure replaces the table and leaves the masks' maker alone, and tracking replaces
   neither. Columns named per run suffix (HMM, contacts, clustering) get a part when P4 reaches them. The part and the line's state are typed,
   the state as an enum with a string map like `RunCheckState`.
4. **What a run wrote is decided once, when it runs,** from the task spec it ran with. Later readers never
   re-derive it. A run that knows its results only at the end (tracking: which populations) reports them
   in its result, the way `run_unchanged` does. A task that
   writes a new image (`bin`) wrote nothing on the image it ran on, whatever its spec's output name says: the
   exclusion `run_replaces` makes today.
5. **The record is updated where the run log is:**

   | Event | Record |
   |---|---|
   | Run starts | Its results are marked `writing: <startId>`, with each result's stamp; the old maker stays |
   | Finishes `done` | `made: <startId>`, mark cleared |
   | Finishes `done` but `unchanged`, or `skipped` | Mark cleared, old maker stays |
   | Fails, is cancelled or is reaped; the stamp is the same | Mark cleared, old maker stays |
   | Fails, is cancelled or is reaped; the stamp changed | `stopped: <startId>`: maker unknown, no tick |
   | Result renamed | Its lines move to the new name |
   | Result, version or track set deleted | Its lines go |
   | *Delete all analysis* | Label-set lines go, image-version lines stay (the file joins `ANALYSIS_KEEP`) |

   A close or a reap acts only on a mark carrying its own `startId`. A start that finds another run's mark checks
   whether that run is live (`live_task_ids`, as `reap_run_log!` does). Dead: it is settled first by the two stamp
   rows. Live (two different tasks can write one label set at once): the result ends `stopped`, since nobody can
   say whose it is.

   The stamp builds on `spec_output_stamp`, which covers one store or file. A label set can have sibling stores
   (`_nuc`, `_cyto`, `_halo`), swapped in one after another, so the stamp of `pixels` covers every registered file.
   Corrections need no exception: they too
   write a copy and swap it in. The run's log entry keeps the stamps from its start and its end, for P1's check.
   The stamp is what makes a stopped run safe to judge. Tracking writes back once per population and keeps the
   ones it finished; a segmentation can be cancelled or killed just after it swapped its result in. The status
   alone can't tell these from a run that never wrote. Tables hold every track set in one file, so a stopped
   tracking run marks all the track sets it was going to write.
6. **A run also notes the maker of each thing it read**: `inputs[].makers`, by part, copied from the record at
   start. Stale is then one comparison: the maker noted is no longer the maker now, or that maker is
   itself stale. Gates keep their content hash. Two rules:
   - **For a part the run both read and rewrote, only the second half counts.** A correction reads `B`'s pixels and
     becomes their maker, so "is the maker still the same?" would put every correction out of date for good. It is
     still out of date if the run it corrected is, judged from that run's own log entry: correcting an out-of-date
     segmentation doesn't make it current (`checkable_runs` keeps this rule today). Only corrections carry old
     content forward. A part rebuilt from scratch (the table in a re-measure, `af` in `afCells`) isn't read at all.
   - **A run started inside another notes the outer run** for any part that one is writing. A re-measure redoes
     `afCells` before its own close, on the table it has just written.
7. **A task says which part it reads** where it matters. A re-measure reads the pixels and rebuilds the table, so
   an old table doesn't count against it. Tracking a whole segmentation reads the masks'
   centroids, branching reads the pixels, tracking a gated population reads the table. These rules exist
   as code inside `stale_outputs_for`; they become one line in the task spec. Undeclared = every part.
8. **Old results keep today's walk, with no backfill** *(proposed)*. Backfilling would store the walk's guesses as
   facts. One accessor, `output_maker(img, ns, name; part)`, answers from the record, else from the
   walk, and says which. A result is judged by the record only if it and everything it read are in it.
9. **No record is "unknown", never "current".** A missing or unreadable `outputs.json` falls back to the walk; a line
   whose result is no longer on the image is ignored.
10. **Not versioning, and no graph store.** Results are still overwritten. Keeping old ones is
    [`VN_VERSIONING_PLAN.md`](VN_VERSIONING_PLAN.md).

## Phases

Each is its own PR.

- **P1. Write it, read it nowhere.** `startId`, `outputs.json`, `inputs[].makers`. The write points: `open_run_log!`,
  `close_run_log!` and `reap_run_log!` (which cover the scheduler and `run_task_logged!`),
  `rename_value_name!`, `api_images_delete_labels`, `remove_image_version!`, `prune_inner_versions!`,
  `delete_analysis_run!` (tracks) and `reset_image_analysis!`. A test compares the record with
  `_run_maker` over every sequence in the existing staleness, rename and tick tests.
  **Checkpoint:** two weeks of the maintainer's normal use, then a read-only script makes two lists:
  - results where the record and the walk disagree;
  - runs whose stamps and record disagree: recorded as a maker, but its start and end stamps are the same; or a
    result's stamp differs from the last end stamp of any run that wrote that file.

  For this, every run that writes a label set's table keeps stamps for it, HMM, contacts, aggregates and clustering
  included. They add columns and are not the table's maker, so they get stamps on their log entry but no line in
  the record. Things that aren't runs move stamps too (a calibration edit, a track-set delete, a rename), so those
  write points note the new stamp.

  The second list matters because the record and the walk read the same task specs: a wrong spec output fools
  both, and they agree (#3283 was that kind of mistake).
- **P2. "Who made this" reads the record.** `output_maker` replaces the direct `_run_maker` calls and #3286's seven
  readers, and `checkable_runs` drops its own walk for recorded results. #3286 is then fixed for results
  made after P1; for older ones it stays as it is, and is closed or kept on the maintainer's word.
- **P3. "Out of date" reads the record.** Decisions 6 and 7 in `stale_outputs_for`, same return shape, so chain
  reuse, lineage and the menu don't change.
- **P4. The tick on Track.** One line per track set. Clustering, HMM and spatial follow only if asked: they
  write per run suffix across several images, so they need a set-level answer first.
- **P5. Captures.** [`EVIDENCE_PROVENANCE_PLAN.md`](EVIDENCE_PROVENANCE_PLAN.md) P1 stores the `startId` instead of
  working out the run from the name. That plan stays parked on its own trigger.

## Stop if

- At P1's checkpoint an entry on either list is the record's mistake and isn't fixed by adding a write point or
  correcting a task spec. A record that can be wrong is worse than a walk that says "unknown". Keep `startId`, drop the rest.
- P2 can't remove a reader's own exceptions for recorded results. Then this is a second system
  beside the first, not a replacement.

## The cost

Two ways of answering stay in the code for as long as old results do. The walk (most of
`run_provenance.jl` and `correction_staleness.jl`, about 900 lines) can't be deleted, only frozen: after P3 a new task needs a spec line, not a new exception. That is
the gain to weigh it against.

## Tests

- One per row of Decision 5's table, plus: restart under the same `taskId`; delete `B`, rename `T` to
  `B`, and ask who made `B`; re-measure and re-track of one set; two track sets in one label set, one
  re-tracked; a set-scope run that skips an image.
- A run killed or cancelled after its result was swapped in leaves `stopped`; one killed before it leaves the old
  maker. For a single step and for a composite. Tracking that fails on its second population leaves `stopped`.
- On a current segmentation, a correction, a re-measure and a re-measure that redoes `afCells` are each current
  straight after they finish. A correction of an out-of-date segmentation stays out of date.
- A correction that fails before writing keeps the old maker and the tick.
- A run dies after swapping in its result, and a second run starts without the project being reopened, then fails
  before writing: `stopped`, not the old maker.
- `afCells` alone doesn't make gated tracking out of date. `bin` is not the maker of the image it read.
- Two tasks writing one label set at the same time leave `stopped`. A late reap of a dead run doesn't touch the line
  of the run after it. A run killed between two sibling stores leaves `stopped`.
- Two processes writing one image's record at once lose neither write.
- A project written before P1 gives the same answers as today, and so does a mixed one for its old results.
- `app/test/suite/pipeline_golden.jl`'s chain ends with a record for every label set and track set. Its image is
  registered by hand, with no run, so its `default` version stays "unknown".

## Left out

The out-of-date warning on the analysis board and in the methods report: it needs none of this and can
ship first, on `stale_outputs_for` as it is.

## Export and copy

Nothing to add: project export copies an image's files whatever they are called, so `runlog.json` and `outputs.json`
travel together, and an image copy starts with neither. `scripts/agent_eval/app_project.py` handles `runlog.json`
by name and needs the new file added in P1. A copied project's files get new inodes and times; the app only
compares stamps between a run's start and its end, so this doesn't matter, but P1's script must run on the original.
