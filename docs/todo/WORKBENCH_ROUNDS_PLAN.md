# Workbench rounds: the agent's iteration loop as a timeline, threaded through the Blackboard

**Status:** **built** (2026-12-22): P1 Rounds view #3227, P2 threads #3233, P3 keep figures #3234, P4 backfill
#3236. MERTK session `823e5068` backfilled on the lab box (22 sections, 42 units linked, the 3 refused figures
added in s07 and s08; a second run: nothing new), and session `b1fbea10` too. Accordion and fold lines #3238. Open: live checks, and Decision 10's
4-in-5 check, which waits for sessions started after P2 (on `NcLzEi` every add so far came from a
session started before it and was linked by the backfill). Mocks: `~/Downloads/TMP/workbench_timeline_mocks.html`
(local to the maintainer's machine; sections A and D are the design, B and C were weighed and set aside).
**Builds on:** [`WORKBENCH_PLAN.md`](WORKBENCH_PLAN.md) (units, `add_to_canvas`, stickies),
[`SCRATCH_VIEWS_PLAN.md`](SCRATCH_VIEWS_PLAN.md) (scratch units, the 30-day sweep),
[`PROJECT_MEMORY_PLAN.md`](PROJECT_MEMORY_PLAN.md) (Blackboard as the one narrative store).

## Goal

When an agent iterates with the user (ask, a few figures, a verdict, the next ask), the Workbench shows
those rounds in order, newest first, each with the question it answered and the verdict it led to. A
round belongs to a thread, and the thread is a Blackboard entry, so what was decided outlives the session and
the next session's briefing starts from it. The figures a resolved thread cites are kept; the rest go with
the scratch sweep.

## Evidence (MERTK, project `KiTRYL`, set `NcLzEi`, read 2026-12-21)

One session (`823e5068`, 16–21 Dec) tuned the B-cell segmentation with the maintainer through the Workbench.

- `workbenchUnits.json` holds 27 units from 12 add calls (12 distinct `at` values; one call stamps one `at`,
  `app/src/workbench_units.jl` L276). 26 are the agent's, almost all `scratch` stills (23 files, 15.6 MB).
- Each add answered one question the maintainer typed in the terminal, and the verdict came back in the
  terminal. Neither is on the canvas: a unit carries a title only.
- New units cascade on top of the canvas. The maintainer's routine was: Auto arrange (tiles every panel in add
  order), scroll to the bottom, and minimise the older ones by hand (`moduleCanvases.json`: panels 1–10+
  `minimised: true`).
- The maintainer refers back by position ("look at the bottom right image", "the 4 or 3 cells on the middle
  left") and compares across rounds (current vs trimmed reference vs a new setting).
- Three adds (18 Dec 04:32, 05:31; 19 Dec 04:53; 5 figures, 3 distinct files) were refused with
  `404 /api/workbench/add`: the session's MCP server predated #3077 (merged 2026-12-16 22:22 UTC, 17 Dec in Sydney), which renamed the route to
  `/api/canvas/add`. The session blamed a closed GUI and never retried, and the maintainer never saw those figures.
  The server never heard of them, so no view built on the units file alone can show the gap. The three
  files are still in `scratch/20261216-1412-8aen/`, each last written before the add that named it.
- The project's Blackboard holds only its `profile` entry. Five days of decisions (foreground threshold
  0.05 → 0.40; the merge step mostly joins cells that should stay separate; watershed + merge off) live only
  in that terminal transcript and in run names in `lab-log.md`.

## Decisions

1. **Rounds is a second view of the Workbench page, not a new page.** A `Canvas | Rounds` switch on the
   Workbench only; module pages keep their canvas (WORKBENCH Decision 13). The two views read the same units.
   The last view used is remembered per set in the canvas entry's `shared` (browser-written layout, as
   `tileCols` is). The Workbench Decision 2 (free layout) holds for the Canvas view.
2. **A round is one add call** (one `at`). Newest round on top. **One row is open at a time, and one thread**
   (an accordion; the maintainer, 2026-12-22, after the build opened the newest two and kept every round he
   opened): the newest until he opens another, and a newer add opens itself again. By default that is the
   newest shown round of an open thread or a loose one: a parked or resolved thread never opens by itself
   (Decision 5), and an add to one or a hide does not cancel his pick. It lapses when a newer round of an
   open thread or a loose one arrives (reopening a thread that holds one counts as that add), or when
   the open thread he picked in is parked or resolved: it folds to its conclusion. A pick made inside a
   thread already parked or resolved holds. A row is a thread's
   section with the rounds that answer it, a loose round, or a thread's stray round (it names a section
   the entry no longer has). The others fold to one line (mini thumbnails, the question, the figure count,
   the outcome) and open on click. Open, a section reads as the mock does: the question and the ask quoted
   under it, the figures, then the verdict and its mark. A row is open only while its thread is.
   Folding a row unmounts only its figures, and the verdict control drops its draft only when the
   outcome itself changes, not on a reload, so a half-typed verdict survives a fold. The pick lives in the canvas `shared` bag, per set, with the newest
   round it was made against; `CollapsibleSection`'s own `accordion` is not used, because it stores the
   pick per profile and cannot let a newer add outrank it. P1 needs no server change.
3. **A thread is a Blackboard entry; a round is one `### sNN · ` section of it.** `add_to_canvas` takes an
   optional `entry` (entryId) and `section` (`sNN`). The server checks the entry exists in this project and
   the section is in its live text (`_bb_section_ids`, `api/src/blackboard_run_review.jl`), so the section is
   written (the question) before the figures are added. Units store the pair; nothing else changes on the unit.
4. **The text lives only in the Blackboard.** The question, the verdict and the outcome are written with the
   existing tools: `create_blackboard_entry` / `revise_blackboard_entry` for the section text,
   `set_blackboard_section_outcome` (`good` / `bad` / `unsure`) for the outcome. No note field on units, no
   second text store (PROJECT_MEMORY Decision 1). The view reads the entry and splits its sections the
   way the frontend already does (`splitEntrySections`).
   **The agent's outcome is a proposal, the user's is the verdict.** The section-outcome route already stamps a
   Claude call as a proposal (`by.via == "claude"`) that never replaces a person's verdict
   (`api/src/blackboard_run_review.jl`). The view keeps them apart: a proposal carries ✦ ("✦ good",
   tip "Proposed by Claude, not yet marked"), the user's verdict does not; a fold line shows the user's
   verdict when there is one, else the proposal, marked as such. Marking a round is one click on the proposal (accept) or the other two.
5. **Grouping.** Rounds view groups by entry: open entries first (newest activity on top), then parked, then
   resolved. A resolved or parked entry folds to its title, status and the text of its last section (its
   conclusion). Rounds with no entry go in a "Loose" group by time. A section with no unit naming it shows
   "no figures reached the Workbench". With Decision 3 that covers a refused add: the section exists and the
   figures don't.
6. **Status is the Blackboard's.** Open / parked / resolved are the entry's `status`
   (`set_blackboard_status`), set by the agent or the user. The Workbench shows it and offers the same
   three buttons on the thread header; it adds no state of its own.
7. **Pin and Compare.** *Pin* places a unit on the Canvas view through the existing placement
   (`placeAgentUnits`), and it stays in its round. *Compare* is a transient overlay: tick two or more figures
   from any rounds, see them side by side at one size, with stills zoomed and panned together. It writes no
   layout. Each still is the existing `ZoomableImage.vue` (`utils/imagePanZoom.ts`, already the Scratch
   unit's body), with its view state lifted to a prop so one zoom drives all of them; no second pan/zoom.
   One zoom across stills of different sizes is held in normalised coordinates (fractions of each image):
   `PanZoom` is in box pixels today, so two pure functions in `utils/imagePanZoom.ts` convert to and from it.
   Each image clamps its own view (`clampView` and `maxScale` depend on the image's size). Only the image being
   dragged or zoomed writes the shared state, after its own clamp; the others apply it and clamp locally
   without writing back, so an image held at its edge or its `maxScale` doesn't stop the rest.
8. **Removing.** The agent never removes (WORKBENCH Decision 6). The user's hide on a round is layout state,
   like ✕ on a panel today, and deletes nothing.
9. **Keeping figures: as the entry's attachments, the way a co-drive record keeps its pictures.** When an
   entry goes to `resolved` or `parked`, the server turns the file of every `scratch` unit that names that entry
   into an `agent_run` capture (`<proj>/captures/<captureId>/frame.png`, kept out of the user's shared-captures
   list; CODRIVE_RECORD Decision 7 does the same for tool PNGs) and adds it to the entry's `attachments`. The file
   is checked against the unit's `sha256` first. A file that fails the check (redrawn under the same name since)
   or is already gone (swept from a long-open entry) is not kept, and the round says which and why.
   **The units file is where kept figures are looked up, not the attachments.** The server appends one record
   per kept figure (`{unitId, captureId, entryId}`) to a separate top-level `kept` list in `workbenchUnits.json`,
   not to `units` (every `units` element is read as a board slot, and the frontend parser drops other kinds);
   both lists stay add-only. Today's writer (`append_workbench_units!`) rewrites the file with `units` alone, so
   both the add and the keep step go through one read-modify-write helper in `workbench_units.jl`, under
   `_WORKBENCH_UNITS_LOCK`, that writes both keys; otherwise the next add after a resolve would erase `kept`. A unit whose scratch file is gone reads its capture through that record. The
   entry's `attachments` are a copy for the Blackboard page. A restore, or a revise that passes `attachments`,
   replaces that list (`api/src/blackboard_api.jl`), so restore and revise merge the entry's kept captures back
   in. The status change itself writes no snapshot record: a status flip consumes no version (PROJECT_MEMORY
   Decision 3, as shipped). Captures
   are exported with the project, so a bundle carries the thread with its figures. Reopening keeps them. Units of other kinds (`figure`, `analysis`) are already durable and are not
   copied. Everything not cited by a parked or resolved entry goes with the 30-day scratch sweep, as now
   (SCRATCH_VIEWS decision 5). A file over the capture cap (8 MiB, `api/src/captures_api.jl`) is not kept and
   the section says so.
10. **Guidance, not enforcement.** `guidance.py` gets one rule for iterating on the Workbench: open an entry
    when a new question starts, one section per round (question first), add the figures naming it, then write
    the verdict and the outcome. Nothing refuses an add without an entry; it lands in Loose.

11. **Backfill a session that ran before P2, from its transcript.** A script, not Claude, as the co-drive
    record is (CODRIVE_RECORD Decisions 1–2), and it reuses that script's transcript reader
    (`events()` in `scripts/agent_eval/codrive_record.py`). It writes **one entry per session**, one
    section per add call (`add_to_workbench` or `add_to_canvas`, refused ones included) that has no thread
    of its own. A section quotes what the transcript holds and nothing else: the user's message that led to
    the add, the figure titles, and the session's text up to the user's next message. It sets no outcome
    and no status: the script judges nothing, and the user marks the rounds afterwards. Splitting a session
    into threads by question is interpretation and is not done here (Not doing).
    **All state is derived, nothing is kept on the side**, so a re-run, a lost run or a run from another
    machine all come out the same:
    - *The entry* is found by `sourceKey` `backfill:<sessionId>`: `POST /api/blackboard/create` returns the
      existing entry for a known key (its pattern takes only `kiwi:` keys today, so it gains this form). A re-run
      **only appends** sections for calls not yet in the entry (by `sNN`) and never rewrites text already
      there, so the user's edits to it stay.
    - *A section's id* is the call's position among all add calls in the transcript (`s07` = the 7th add),
      with gaps for calls that have a thread of their own. A section never moves or disappears when the
      session grows, so links and the user's verdicts stay on their round.
    - *What the backfill already added* is read from the units: each unit it adds carries
      `backfill: {session, call}` (a route field, like `at` below).
    *The backfill entry is the script's and the user's, not the agent's*, as a co-drive record is: the entry
    carries `backfill: <sessionId>` in its meta (a passthrough key, `_BB_PASSTHROUGH_KEYS`, so a revise keeps
    it), and an agent's `add_to_canvas` naming it or revise of it (`author_stamp()` `via == "claude"`, as
    `api_blackboard_status` tells them apart) is refused with the reason ("a backfill record: open a new
    entry"). The script posts with `auth_headers()` only, as `run_record.py` does, never through the MCP
    client. The user edits and marks it as any entry.
    *Only finished exchanges*: a call whose exchange has no later user message yet (the skill runs inside
    the session) is left for the next run, so an append-only section is never written half-quoted.
    *The recovered units keep their author*: a unit added with the `backfill` stamp gets `createdBy`
    `via: "claude"` and the original session id from the route, not the script's caller stamp, so its ✦
    shows as for any agent unit.
    **Which calls get a section.** A call that succeeded naming an entry that exists, other than this
    session's backfill entry, is in that thread and is skipped. Every other call gets its section: loose
    adds and refused adds, whatever they named. With none, the script says "nothing to backfill".
    **Linking units that already exist.** A successful add's result names its unit ids (`added`), so the
    link is exact. Units are add-only and carry `entry` / `section` only from the add (Decision 3), so a
    link is a third top-level list in `workbenchUnits.json`, `links` (`{unitId, entryId, section}`), written
    by the same locked helper as `units` and `kept` (Decision 9). A unit's thread is its own `entry` /
    `section` if that entry exists, else its newest `links` record whose entry exists (a deleted entry is no
    thread). A unit already resolving to this section is not linked again. Decision 9 keeps a linked unit's
    figure on resolve or park like any other.
    **Adding what was refused.** A refused call's files are added through `POST /api/canvas/add`, naming
    the entry and the call's section, with `at` taken from the transcript's call time and the `backfill`
    stamp. `at` and `backfill` are route fields only, not in `tools.json`, so an agent cannot date its own
    adds. The script first decides where every file goes, then
    writes each section from that placement. A file is added once per session: not if a later successful
    add carried it (the session retried it; the section names that round: "retried in sNN", or the other
    entry and its section when the retry named one), not if it was written after the call or is gone (the
    section says which), and not if a backfill unit of this session already holds it (that unit stays in the
    section of its `backfill.call`; if its entry is gone, it is linked to that call's section in this one).
    Otherwise it goes to the section the entry already states for it, else to the latest refused call that
    carried it when the script runs. A section names
    another section only for a file placed elsewhere ("added in sNN"), never its own.
    **Started by a skill, not a button.** "Backfill the workbench" in a session runs the script on that
    session (`.claude/skills/workbench-backfill/SKILL.md`, as `codrive-record` is started). Only sessions from
    before P2 need it, so a button would be dead weight once P2 ships.

## Phases

### P1: Rounds view from timestamps (frontend only)

The switch, rounds grouped by `at`, newest open, fold, Pin, Compare, hide. Units only; no question or
verdict text yet (the round header shows time and titles).
Touchpoints: `WorkbenchModule.vue` (switch), a new `WorkbenchRounds.vue`, a compare overlay over
`ZoomableImage.vue` (view state lifted to a prop), `SummaryCanvas` placement reused for Pin. Primitives:
`ChipSelect` for the switch, `CollapsibleSection` for the folds. A browser test for Compare with two stills of
different aspect ratios (one zoom, each clamped, the dragged one leads); unit tests for the two conversions.
- Done when MERTK `NcLzEi` shows its 12 rounds newest first, a figure pinned from the 18 Dec round appears on
  the Canvas view, and two figures from different rounds open side by side.

### P2: threads through the Blackboard

Decisions 3–6 and 10. Touchpoints: `mcp/cecelia_mcp/tools.json`, `server.py`, `client.py`, `mcp/README.md`,
`guidance.py`; the check in the route handler `api_canvas_add` (`api/src/routes/project.jl`, where
`_bb_section_ids` from `api/src/blackboard_run_review.jl` is reachable; the `app/` package cannot call it);
`app/src/workbench_units.jl` stores the pair; `GET /api/canvas/units` returns them; `WorkbenchUnit` in
`frontend/src/utils/workbenchUnits.ts` gains `entry` / `section`; the section-outcome
proposal/verdict split shown as Decision 4 says; the view reads entries through the existing Blackboard routes and re-reads on `blackboard:changed`.
- Done when a session opens an entry, adds two rounds to it and resolves it, and the Workbench shows one
  thread with two sections, their outcomes, and the thread folded to its last section after resolve, live,
  without a reload. A loose add shows under Loose.

### P3: keeping a thread's figures

Decision 9. First pull the capture write (`_new_capture_id`, the folder, `frame.png`, `meta.json`) out of the
`api_viewer_capture` handler into one writer that the handler and the status route both call; nothing writes an
`agent_run` capture server-side today. Then: the status route (`api_blackboard_status`) keeps the figures on
`resolved` / `parked` (no snapshot record); restore and revise merge kept captures back; the one locked
read-modify-write helper in `workbench_units.jl` (Decision 9) for both the add and the keep step;
`GET /api/canvas/units` (`api/src/routes/project.jl`) returns `kept` beside `units` (all of them on the
Workbench page, none on a module page, since only Workbench rounds keep figures); `parseWorkbenchUnits`
(`frontend/src/utils/workbenchUnits.ts`) reads it; the scratch unit
reader falls back to it; tests that a restore keeps the figures and that the captures ride in an
export.
- Done when a resolved entry's figures still show after their scratch session folder is deleted, after a
  restore to an earlier version, after a later `add_to_canvas` on the same set, and in a project export.

### P4: backfill a session from its transcript

Decision 11. Needs P2 (entry and section on units) and the locked helper from P3. Touchpoints: a new
`scripts/agent_eval/workbench_backfill.py` on `codrive_record.events()`; a `workbench-backfill` task in
`pixi.toml` and its skill; `links` in `app/src/workbench_units.jl` (written under the helper, returned by
`GET /api/canvas/units` on the Workbench page), read by `parseWorkbenchUnits`; the `backfill:` form of
`sourceKey` in `api/src/blackboard_api.jl`; `at` and `backfill` accepted by `api_canvas_add` as route
fields; the refusal of an agent's add or revise naming a `backfill:` entry (`api_canvas_add`,
`api_blackboard_revise`); `--dry-run DIR` writes the entry and the planned adds and links and posts nothing. Tests on a
fixture transcript: a successful add links its units; a refused add lands in its round with the
transcript's time; a redrawn file is skipped with the reason; a successful add that named an entry is
skipped, a refused one is kept; a refused file retried later is not added; a file refused twice is added
once; a unit whose entry was deleted resolves through its link; a re-run after the session grew keeps every
`sNN` and adds no file twice (with both a successful and a refused retry in between); a re-run after the
backfill entry was deleted re-links its units to their own calls' sections rather than adding them again
(with a file refused twice); an agent's add naming the backfill entry and an agent's revise of it are refused, the script's
append passes; a re-run after the user edited the entry keeps the edit; a re-run with nothing new
changes nothing.
Open points from the plan review, settled in the build, each with a test: a call counts as written if
its `sNN` is in the live text or any snapshot (a user who deleted a round's section doesn't get it back); a
re-run keeps the placement the entry already states ("added in sNN") rather than placing again; create
sets the `backfill` meta key from a `backfill:` `sourceKey` through `_set_bb_meta_field!` (as `agentRun`),
and the key joins `_BB_PASSTHROUGH_KEYS` (`api/src/blackboard_run_review.jl`).
- Done when MERTK session `823e5068` is backfilled: one entry with one section per add call, its existing
  units linked to their sections, `trim_compare.png`, `snug_best_compare.png` and `multisnug_check.png`
  showing in the 18 and 19 Dec rounds, and a second run adding nothing.

## Not doing

- **Rounds on module pages.** Their canvases are for the user's own plots; the agent's adds there are few.
- **A compare grid as its own view** (mock C: rows by subject, columns by round). It needs the agent to name
  a subject on every add and pays off only on sweeps. Compare (Decision 7) covers the need for now.
- **A latest-only lane above the canvas** (mock B). It fixes where figures land but still hides older rounds.
- **Chat on the page** (WORKBENCH Decision 8). The conversation stays in the terminal; the Blackboard is
  what's kept of it.
- **Replacing the co-drive record** ([`CODRIVE_RECORD_PLAN.md`](CODRIVE_RECORD_PLAN.md)). That is an
  after-the-fact review of how Claude drove: the script writes it from the transcript, one section per
  exchange, and Claude never writes it (its Decision 2). A thread is the working account of a question,
  written by the session while it works, so the next session can start from its conclusion. A session can
  have both: the record says how well Claude worked, the thread says what was found and decided.
- **Merging stickies into threads.** A sticky is a 140-character note on one panel that only the user resolves
  (WORKBENCH step 3); a thread is the agent's account of a question across rounds. Both are Blackboard entries
  and keep their own rules.

- **Splitting a backfilled session into threads.** One entry per session is all a script can write
  without judging. Grouping rounds by question would need a Claude call, whose result could only be a
  proposal; revisit if one entry per session proves too coarse.

## Risks and open points

- **Decision 10 depends on agent discipline.** If sessions skip the entry, Rounds degrades to P1 (time only).
  Check after P2 on the next two iterating sessions (from `workbenchUnits.json`): pass if at least 4 in 5 of
  the agent's Workbench adds name an entry. If not, make `entry` required for an agent's `scratch` add to the
  Workbench (refused with the reason, as other bad adds are), and revise Decision 10.
- **The stale-route refusal** (Evidence) is its own fix: a renamed route left a running session calling a
  removed one. Not this plan: built for #3212, an MCP tool call on an unknown route is told to restart the session
  (`_no_route_text`, `api/src/server.jl`; an older app: `http_json`, `mcp/cecelia_mcp/client.py`), and so are
  scratch's calls (`_open_url`, `python/cecelia/cecelia_client.py`).
- **The sweep deadline for backfill.** The sweep deletes a whole session folder `KEEP_DAYS` (30) after the
  newest write anywhere in it (`mcp/cecelia_mcp/scratch.py`), not file by file. MERTK's folder
  `20261216-1412-8aen` was last written 2026-12-21 10:42 and the session still writes to it, so the earliest
  sweep is about 20 Jan. A backfill keeps its figures only if it runs and the entry is resolved or parked
  (Decision 9) before the folder goes; after that, a section says the file is gone.
- **Copy size.** 23 figures were 15.6 MB on MERTK (all under the 8 MiB capture cap); a resolved thread copies
  only what it cites.
