# Workbench stickies audit: notes on a Workbench plot

**Status:** audit, 2026-12-09, code read on `origin/main` b800dc3f7 (Workbench P1 #2820, P2 part 1
#2851, gone picks #2855, stills #2856, presets plan #2857). Nothing was run. The Populations and Kept
analysis units (branch `feat/workbench-units`) were not on main and were not read. Brief:
[`../archive/WORKBENCH_STICKIES_AUDIT_PROMPT.md`](../archive/WORKBENCH_STICKIES_AUDIT_PROMPT.md). Plan:
[`WORKBENCH_PLAN.md`](WORKBENCH_PLAN.md).

## 1. Verdict

**Split. Stickies: don't build yet, and measure the gap with what already exists. #2420 card strip:
drop it.**

- **Stickies.** The anchor and the storage already exist: a Kiwi `plot` ref whose `plotId` is the
  panel's persist key, `summary:workbench:<setUid>:<panelId>`, saved on a blackboard entry through
  `create_blackboard_entry(kiwi_refs=…)`. Workbench panel ids do not change. So the P2 matched sessions
  can count plot notes **with no new code**: the agent writes one blackboard entry per remark, with the
  plot ref. Build the badge only if those sessions show the need (trigger in §3).
- **#2420 strip: drop it, even if stickies ship.** A claim is keyed to a scope (set, populations,
  measure, replicate and group attributes), not to a panel. Matching a plot to a claim is a heuristic,
  and the current findings come from re-running the checks (`api_claim_open`), which is new computation
  for every card. Decision 9 already shows a gone measure or split on the panel itself.
- **The smallest build, if the trigger fires:** about 6 touchpoints, roughly 235 lines.
  1. A `plotNote` passthrough key on the entry (like `claim`) with a write-time check that the panel
     exists, a forced `open` status, the stamp, ≤ 140 characters, and no exact duplicate per panel.
  2. Only the user resolves it: the existing `_from_claude` guard, on `/api/blackboard/status`.
  3. One read: a `plotId` prefix filter on the existing `POST /api/blackboard/search`, which already
     reads each entry's meta and filters by status. No new route.
  4. A badge and popover in `CanvasPanel`, on the Workbench only.
  5. One advisory line in the Send to board toast.
  6. `unitId` carried into the panel state, so the agent can attach a note to a unit it just added.

  Leave out the list_open_plots/Share context, the Blackboard back-link, the drift detection and the
  #2420 strip.

## 2. Answers

Each answer is marked **measured** (read in the code at the cited lines) or **reasoned**.

### Q1 Anchor and agent-added plots

- **The anchor exists.** It is `plotId` = the panel's `persistKey` = `${ckey}:${p.id}`
  (`SummaryCanvas.vue:639-654`; `CanvasPanel.vue:93-97`: "its persistKey is then the plotId"). On the
  Workbench, `ckey` = `workbenchCanvasKey(setUid)` = `summary:workbench:<setUid>` (`utils/workbench.ts:14-15`,
  `WorkbenchModule.vue:37`). So a plotId already carries the set, the Workbench canvas key and the panel id.
  It does not collide with a module page's `summary:<module>:<set>`, or with P4 presets as the
  units agent flagged. **Measured.**
- **A Kiwi `plot` ref already exists**: `{kind: 'plot', plotId}` (`utils/kiwiRef.ts:26`). The brief
  said `kiwiRef.ts` / `kiwi_refs.jl` resolve only viewer, cells and tile; that premise is wrong. It
  resolves as `live` only: when the panel is closed, `_kiwi_resolve_plot` answers "that plot isn't
  open any more" (`kiwi_refs.jl:238-248`). **Measured.**
- **Workbench panel ids are stable.** `add()` takes `++e.nextId` (`useCanvasPanels.ts:55-61`).
  `nextId` is part of the persisted entry (`stores/canvasPanels.ts:14`, serialised whole at 79-85).
  `remove` and `removeAll` never lower it (`useCanvasPanels.ts:88-105`). The Workbench reshow uses
  `mergePanelsFromCapture`, which "never removes or renumbers a panel" (`restorePanels.ts:72-124`).
  Only the module pages' `restorePanelsFromCapture` renumbers from 1 (`restorePanels.ts:35-70`).
  **Measured.**
- **What the add returns: a stable unit id, not a panel id.** `POST /api/workbench/add` returns
  `added: [unit ids]` (`routes/project.jl:263-281`), and each id is a `gen_uid()`
  (`workbench_units.jl:101-116`). A panel id exists only once an open Workbench places the unit
  (`placeAgentUnits`, `SummaryCanvas.vue:381-392`). **The unit id is not kept on the panel:**
  `unitPanelState` copies the state and `createdBy` but not `id` (`utils/workbenchUnits.ts:48-54`), and
  the id goes only into the shared `agentPlaced` list. So today the agent can attach a note to its own
  unit in the same turn only if the canvas is open, by calling `list_open_plots` after the add.
  **Measured.** The fix is one field, `unitId` on the panel state, with notes resolved by `plotId` or
  `unitId`. **Reasoned.**

### Q2 Blackboard fit, sanitisation and context

- **Entries are project-wide:** stored per project with no `setUid` (`blackboard_api.jl:337-411`).
  The `plotId` carries the set, so no new field is needed. **Measured.**
- **Holding a plot ref:** yes, `kiwiRefs` is a free dict on the entry meta (`blackboard_api.jl:395-401`,
  MCP `create_blackboard_entry(kiwi_refs=…)`, `server.py:2091-2112`). **Listing by ref:** no.
  `list_blackboard_entries` returns `{entryId, title, current, updatedAt, attachmentsCount, status}`
  (`server.py:2058-2070`). `POST /api/blackboard/search` already reads every entry's meta and takes a `status` filter
  (`blackboard_api.jl:695-728`), so a `plotId` filter there covers the badge. **Measured.**
- **Status:** `open | resolved | parked` (`blackboard_api.jl:98`). Done = `resolved`, with no new
  value. **Measured.**
- **The precedent for a typed entry is a passthrough meta key:** `_BB_PASSTHROUGH_KEYS = ("agentRun",
  "sectionOutcomes", "knowledge", "claim", "acqCheck")` (`blackboard_run_review.jl:37`). A claim is
  exactly "a blackboard entry with a typed payload". `plotNote = {unitId?}` follows it as the type
  marker. The `plotId` stays in `kiwiRefs`, so it is not stored twice. The `sourceKey` idempotence on
  create keys on a Kiwi turn, not panel + text, so the duplicate check is new.
  **Measured.**
- **Sanitisation today:** the board and Workbench add routes validate the spec (`expand_workbench_units`
  → `expand_board`, `workbench_units.jl:51-93`). Kiwi refs are deliberately not checked at write time
  ("a stale reference doesn't fail the write", `server.py:2103`). Each of the brief's three checks is
  cheap on a `plotNote` write, and none of it exists today. **Reasoned:**
  1. The panel exists: the panel id is in the `summary:workbench:<set>` entry of
     `1/<set>/moduleCanvases.json`, or the `unitId` is in `workbenchUnits.json`.
  2. Status forced to `open`, plus the `createdBy` stamp. Both already happen on create.
  3. ≤ 140 characters and no exact duplicate per `plotId`.
- **The agent can resolve any entry today.** `api_blackboard_status` (`blackboard_api.jl:794-830`) has
  no caller check. The guard it needs exists: `_from_claude(req)` (`server.jl:258`), already used to
  make Claude's section verdicts proposals (`blackboard_run_review.jl:141`) and for ROI reviews
  (`rois_api.jl:35`). A 409 on `resolved` from Claude for a `plotNote` entry is a few lines.
  Listed in `WORKBENCH_PLAN.md` as a P2 follow-up, since it holds for any entry, not only notes.
  **Measured** (gap) / **reasoned** (fix).
- **Outbound context:** `list_open_plots` reads the session-only plot registry (`server.py:2503-2528`,
  `stores/plotRegistry.ts`). Adding open notes there means a blackboard read per plot on every call.
  It is cheap, but nothing shows the agent re-asking for notes yet. **Leave it out of v1.** The agent
  can call the note read itself. **Reasoned.**
- **Blackboard back to the plot:** the ref chip already resolves a `plot` ref when the panel is live.
  When it is closed, it says so (`kiwi_refs.jl:243`). That is enough for v1: no new KiwiRef kind,
  and no route via `consumeFor('workbench')`. **Measured** (behaviour) / **reasoned** (sufficient).

### Q3 Claim and QC reuse (the strip)

- **Claims:** a claim is a blackboard entry with a `claim` meta key, `{setUid, populations, measure,
  unitAttrs, groupAttrs, text, round, rounds, findingIds, lastCheck}` (`routes/claim.jl:36-46`). It is
  keyed to a scope, not a panel. A panel holds `sel` + `measure` + `groupBy` + `chartType`. It can match
  several claims, or one claim in part (the claim names replicate attributes that the panel does not
  show). **1-to-1 matching fails.** **Measured** (schema) / **reasoned** (mismatch).
- **Zero computation:** `lastCheck.open` is stored, so reading it costs nothing, but it is the check at
  write time. The current findings come from `api_claim_open`, which calls `_claim_run` per claim
  (`routes/claim.jl:268-299`). That is re-computation, which the brief rules out. **Measured.**
- **QC:** the panel-scoped QC that exists is Decision 9's gone measure and gone split, already on the
  panel (`SummaryPanel.vue:438-443`, `utils/gonePicks.ts`). Cohort QC (for example a blank group) is
  scoped to the set, not the plot. **Verdict: drop the strip from v1.** **Measured** (gone picks) /
  **not verified** (no per-plot cohort QC mapping was found, and the search was not exhaustive).

### Q4 In-place drift

- **The brief's citation has moved.** `SummaryCanvas.vue:396-407` is now `boardSnapshot`. The
  comparison is `samePanelState` in `restorePanels.ts:81-91`, used only by the reshow merge.
  **Measured.**
- **Reusing it for notes would need the panel state at write time on the note.** That means a state
  snapshot field, which is the fingerprint the brief forbids. The cheap alternative: the registry
  already publishes `content` (measure, chartType, popType; `plotRegistry.ts`, `PlotMeta.content`),
  and a Kiwi plot ref already snapshots the plot's `summary` (`kiwiTurnSave.ts:81-82`). A note could
  show its own text beside what the plot shows now, and the user judges. **v1: no drift detection.** A
  note stays on its panel when the measure changes, and that panel is what it was written about. The
  trigger in §3 says when to add more. **Reasoned.**

### Q5 Send to board

- `sendToBoard` copies each panel's state into the slots of a new board and leaves the Workbench
  panels in place. Unsupported views are named in the toast: "N stay here" (`WorkbenchModule.vue:80-100`,
  `boardFromCanvas`, `workbenchUnits.ts:89-116`). So notes stay on the Workbench plotId and nothing
  copies to the board. The advisory is one more clause in the same toast, "2 open notes stay on
  the Workbench", from the same note read. It does not block. **Measured** (behaviour) /
  **reasoned** (advisory).

### Q6 Smallest build, by piece

Counts are reasoned estimates, not measured.

| Piece | Touchpoints | ~Lines | v1? |
|---|---|---|---|
| `plotNote` passthrough key + write checks (panel/unit exists, open, ≤140, no duplicate) | `blackboard_run_review.jl` (key), `blackboard_api.jl` (create), test | 80 | yes |
| User-only resolve (`_from_claude` → 409 on a plotNote) | `blackboard_api.jl`, `server.jl` route arg, test | 20 | yes |
| Read: `plotId` filter on `POST /api/blackboard/search` | `blackboard_api.jl`, `docs/API.md`, client | 25 | yes |
| MCP: `plot_id` / `unit_id` on `create_blackboard_entry` | `tools.json`, `server.py`, `client.py` | 20 | yes |
| `unitId` on the panel state | `utils/workbenchUnits.ts` + test | 5 | yes |
| Badge + popover (`TeleportPopover`, a checkbox per note, one text field) | `CanvasPanel.vue` or a small `PlotNotes.vue`, util + test | 100 | yes |
| Send to board advisory clause | `WorkbenchModule.vue` | 5 | yes |
| Notes in `list_open_plots` / `get_capture` | `plots_registry_api.jl`, `captures_api.jl` | 30 | no |
| Blackboard chip → Workbench panel focus | `kiwiRef.ts`, `WorkbenchModule.vue` | 40 | no |
| #2420 read-only strip | `SummaryPanel.vue`, a matcher | 80+ | no |

**Run the P2 sessions without any of it first.** The plumbing is not hard, but the sessions can count
the need with what exists (§4).

### Q7 Value test

Fold it into the planned P2 sessions (`WORKBENCH_PLAN.md` → *How we know it is worth it*): one baseline
on the module pages, two on the Workbench. No sticky UI is built. When either side wants a remark on a
plot to outlast the pass, the agent writes it with `create_blackboard_entry`: the title is the
remark, and `kiwi_refs` holds the plot ref with that panel's `plotId`. Count, per session:

- **describing turns per checked result** (as planned);
- **plot notes created**, by the user (they asked the agent to note it) and by the agent (unprompted);
- **notes re-raised**: a later turn re-types or re-asks a remark an earlier pass already made, either
  because no note was made or because the note was not looked at;
- **notes resolved** by the user.

## 3. Triggers for later additions

- **Build the badge (the v1 above)** if, across the two Workbench sessions, ≥ 3 remarks are
  re-raised that a visible note would have carried, or the user asks to see notes on the plot.
- **Kill stickies, keep the Workbench,** if there are no re-raised remarks and fewer than 3 plot
  notes are created across both sessions. Or if the notes made are never read again before the
  session ends: a badge nobody reads. Notes created is never a success count on its own.
- **A per-panel cap on the agent's open notes:** if the agent posts > 3 redundant notes on one plot
  in a session.
- **Drift ("plot changed")**: if a user acts on a note whose panel had changed measure or populations
  since the note, once. Then store the registry `content` at write time and compare it.
- **Notes in `list_open_plots` / Share context:** if the user re-types an open note in the terminal
  to give the agent context.
- **Blackboard back to the panel:** if the user opens a note from the Blackboard page and cannot find
  its plot.
- **A blocking gate at Send to board, a Recheck step, run links, a custom fingerprint:** not
  triggered by anything here. Claims (#2420) already recheck statistics.
- **#2420 strip:** only if claims gain a panel key at statement time (a claim stated *from* a panel),
  which would make the match exact.

## 4. Session protocol and stop rule

As §2 Q7. Before the sessions:

- Tell the agent the convention: one entry per remark, and a plot ref with the Workbench `plotId`
  from `list_open_plots`.
- On the baseline module pages, the same convention uses the module plotId.
- Afterwards, read the entries with plot refs and the transcript.

The stop rule is the kill line in §3.

## 5. Reservations

- **Not run.** Every count in §1 and §2 Q6 is a reasoned estimate.
- **The Populations and Kept analysis units (#2861) were not read in the code.** Their session
confirmed they are panels on the same `summary:workbench:<set>` canvas, so the plotId anchor holds
for them, and their state has no unit id, so the `unitId` gap applies too.
- **Agent-written notes during the test rely on the agent's discipline,** not on server checks: an
  invalid `plotId` will not fail the write. Acceptable for a measurement, not for the feature.
- **The "re-raised" count is a judgement** made when reading the transcript. Fix its definition with the
  maintainer before the sessions, as the plan does for describing turns.
- **No exhaustive search for per-plot QC** beyond Decision 9.
