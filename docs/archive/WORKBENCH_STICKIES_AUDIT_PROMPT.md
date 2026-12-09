> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. Current
> design lives in [`docs/todo/WORKBENCH_PLAN.md`](../todo/WORKBENCH_PLAN.md).
>
> **Outcome:** run 2026-12-09 on `origin/main` b800dc3f7. The result is in
> [`docs/todo/WORKBENCH_STICKIES_AUDIT.md`](../todo/WORKBENCH_STICKIES_AUDIT.md). The verdict is split:
> stickies are not built yet, and the P2 sessions measure the gap with existing blackboard entries; the
> #2420 strip is dropped. Three premises were wrong when read against main:
>
> 1. `feat/workbench-p2` has merged (#2851, and `keepMissingPicks` in #2855), so read main, not the
>    branch.
> 2. A Kiwi `plot` ref already exists (`{kind: 'plot', plotId}`, where `plotId` is the panel's persist
>    key). It resolves only while the plot is live.
> 3. `SummaryCanvas.vue:396-407` is now `boardSnapshot`. The `plotRef.ui` comparison is `samePanelState`
>    in `utils/restorePanels.ts`.

# Workbench Stickies Audit Prompt

Audit a design, do not build it. Decide the smallest version of persistent notes on Workbench plots that is worth building, and keep the design from growing past it. **"Don't build this yet"** is a valid verdict, and you may split the verdict between the **stickies** and the **read-only `#2420` card strip** (e.g., *"build stickies, skip the card strip"* or vice versa). Do not argue for more structure than a real session would need.

* **Target branch to inspect:** `feat/workbench-p2` (do not audit against `main` alone, as `workbenchUnits.json`, `keepMissingPicks`, and `Send to board` live on `feat/workbench-p2`).
* **Output:** `docs/todo/WORKBENCH_STICKIES_AUDIT.md`, verdict first (`build the small version` / `smaller` / `split` / `don't build yet`), then evidence. Add its row to `docs/todo/README.md`.

## Context

`docs/todo/WORKBENCH_PLAN.md` (P1 merged `#2820`, P2 in part on `feat/workbench-p2`). The Workbench is a free canvas for one set where the user and an agent put plots, stills, runs, and images, discuss them, and send the plots to an Analysis board (Decision 12). It shows recorded things only (Decision 3), the agent only adds (Decision 6), and the conversation stays in the terminal (Decision 8).

What is missing is discussion that persists across passes before promotion: a note on a plot that stays until someone deals with it, which the agent can also raise. The blackboard holds text discussion today.

## Prior Art & Mechanical Patterns Worth Borrowing (Only Where Cheap)

External visual-agent systems solve adjacent pieces of this problem and highlight two lightweight mechanical habits worth checking against Cecelia's code (without importing their bloat):

* **`tldraw/agent-template` (`sanitizeAction` & canvas `lints`):**
  * **Inbound Action Sanitization (`sanitizeAction` / `ensureShapeIdExists`):** Models hallucinate IDs or act on stale state after the user changes the canvas mid-turn. Every agent write runs through a deterministic validator that normalizes fields or rejects invalid targets before saving. For plot stickies, check what deterministic write-time sanitization belongs on the server (panel existence check across `moduleCanvases.json` + `workbenchUnits.json`, forced `status = open` + `createdBy`, duplicate/per-plot spam cap, single-line character limit).
  * **Outbound Canvas Lints:** Rather than asking vision to spot structural flaws, `tldraw` computes deterministic "shape lints" and includes them in the agent's prompt context. Cecelia already computes scientific plot lints (`#2420` claim/QC warnings + Decision 9 missing columns / stale figures)—the question is simply whether `list_open_plots` and `get_capture` already expose them (plus open stickies) to the agent.
* **`Count` (`count.co`) — Sticky Context Rides With Shared Plots:** When a user selects a chart frame to ask the AI a question, attached sticky notes travel with the chart context automatically so the user never re-types open to-dos in chat. Check whether `useCanvasShare` (`get_capture`) can include a shared plot's open stickies for free.
* **`microsoft/data-formulator` & `yctimlin/mcp_excalidraw`:** Validate keeping conversation/code reasoning out of the canvas itself (terminal MCP + live browser surface in `mcp_excalidraw`; plot-spec grounding rather than freehand chat in `data-formulator`), while highlighting what is unique to Cecelia: zero-copy views over pipeline records (Decision 3) and create-only agent authoring (Decision 6).

## Updated Lo-Fi UX Reference Mockup

```
+---------------------------------------------------------------------------------------------------+
|  Cecelia   |  Set: [ Cohort A v ]                        [ + Add Unit ]  [ Share ]  [Send to board v]
+------------+------------------------------------------------------------------------+-------------+
|            |                                                                        | Advisory    |
| > Workbench|  +----------------------------------------------+                      | (no block): |
|   Blackbrd |  | CD8+ Density by Group          [✦ 1 open (2)]|---+                  | • 1 sticky  |
|   Analysis |  +----------------------------------------------+   |                  | • 1 QC warn |
|            |  |      ^                                       |   v                  |             |
|   Sets     |  |    D |            +-----+     (plot changed?)| +------------------+ | [Create ->] |
|   Tasks    |  |    e |  +-----+   |  *  |      via plotRef.ui| | Stickies (2)     | +-------------+
|   Settings |  |    n |  |  *  |   +-----+                    | | [ ] ✦ Check gate |
|            |  |      +------------------------->             | |       on img 3   |
|            |  |         Control   Treated                    | | [ ] Verify outlr |
|            |  +----------------------------------------------+ |     [plot chgd]  |
|            |  | [Optional/Separable] Claim (#2420): CD8+ up  | | [x] Cluster off  |
|            |  | QC: 1 blank group (read-only)                | | [+ Add note... ] |
|            |  +----------------------------------------------+ +------------------+
|            |                                                       ^ User-only Done toggle
|            |  +---------------------------+    +----------------------------------+
|            |  | Images & Runs (stays here)|    | ✦ Still: Image 3 Outlines        |
|            |  | • Img_001_A               |    | [   cell outlines w/ saved       |
|            |  | • Img_002_A               |    |     viewer contrast_limits   ]   |
|            |  | • Run 42: Segment (OK)    |    | [ Open in viewer (z=4) ↗ ]       |
|            |  +---------------------------+    +----------------------------------+
|            |
|            |  (No chat on canvas — live conversation stays in terminal)
+------------+--------------------------------------------------------------------------------------+
|  Blackboard View (Reverse Link Check — Question 2):                                               |
|  • [Open] ✦ "Check gate on img 3"  -->  [ Cohort A · Panel 1 ↗ ] (canvasKey + setUid + panelId)   |
+---------------------------------------------------------------------------------------------------+
```

### The Design to Hold To (from Mockup, 2026-12-09)

* A plot card shows a small badge (`1 open (2)` or `2 stickies`). Clicking it opens a sticky popover: a short list of notes, each a line of text with a checkbox. Notes the agent added carry the agent mark (`✦`).
* Adding a note is one text field. Only the user ticks **Done**.
* *(Evaluated separately for reuse cost)* The same plot card shows, read-only, what Cecelia already says about it: the claim (`#2420`) and the QC findings for that plot's scope (`1 blank group`). Nothing new is computed.
* `Send to board` shows an advisory list of open stickies and existing warnings. It does not block.
* Images, Runs, and stills stay as they are. Chat stays in the terminal.

## Why Simple

An earlier draft added a custom state fingerprint schema, a `Recheck` step, *"resolved by run X"* links, a blocking promotion gate, and three new flag metrics. That is rigid, and most of it repeats what exists. Claim checks (`#2420`) already keep a scope per plot (populations, compare attributes, the design), recheck it, and do not count an unchanged restatement as a new round. QC warnings already exist. Claims cover statistics, not free-form visual remarks (*"this cluster looks off"*, *"check the gate on image 3"*). Those remarks are the only real gap.

## Decided

* A sticky is a blackboard entry with text and a plot reference. No new store.
* Clearing the canvas loses layout only. Notes stay in the blackboard.
* The canvas stores no pointer back to a note. It asks *"which entries point at this plot"*.
* The agent may add a note with a short reason. Only the user marks it done.
* Existing claim and QC findings (if shown on the card) are shown as they are, not re-derived or re-checked.
* No new custom fingerprint schema—rely only on Decision 9 (`keepMissingPicks`) and, if already free, P1's existing `plotRef.ui` comparison (`SummaryCanvas.vue:396-407`).
* `Send to board` is advisory.

## Questions to Answer (Each with Evidence from Code on `feat/workbench-p2`)

1. **Anchor & Agent-Added Plots.**
   * What does a note need to point at a plot durably: `setUid`, `canvasKey` (e.g., `summary:workbench:<setUid>` so P4 presets on `summary:segment:<setUid>` do not collide on `panelId: 1`), `panelId`, and/or the plot's spec?
   * A plot ref resolves today only as `"live"` (`list_open_plots`, open on screen). User plots live in `moduleCanvases.json`, while agent-added plots live in `1/{setUid}/workbenchUnits.json`. Does `POST /api/workbench/add` (`add_to_workbench`) return a stable unit/panel ID so the agent can add a plot and attach a sticky in the same turn even when the canvas is not mounted?
   * Are Workbench panel IDs stable across reloads and across P1's merge-mode `reshow`, unlike the module pages' `restorePanelsFromCapture`, which renumbers from 1?

2. **Blackboard Fit, Mechanical Sanitization & Context Bundling.**
   * Do blackboard entries carry a `setUid`, or are they project-wide?
   * Can an entry hold a plot reference, and can entries be listed/filtered by that reference?
   * Does the agent's existing blackboard write tool accept a plot reference, or does it need one optional parameter? What status does an entry already have that `"done"` can reuse?
   * **Mechanical Sanitization (`sanitizeAction` check):** How does `/api/boards/add` or `/api/workbench/add` validate agent writes today, and can the sticky write path mechanically enforce:
     1. target `setUid` + `panelId` existence across `moduleCanvases.json` and `workbenchUnits.json` (rejecting hallucinated/deleted panel IDs),
     2. forced `status = open` and `createdBy` stamp (preventing agent self-resolution),
     3. single-line length cap (e.g., $\le 140$ chars) and exact-duplicate rejection on the same panel?
   * **Outbound Context (`Share` / `list_open_plots`):** When a user shares a plot (`useCanvasShare` → `get_capture`) or the agent calls `list_open_plots`, how cheap is it to include open stickies (and existing `#2420` / Decision 9 lints) in that payload so the user does not have to re-type open notes in the terminal?
   * **Blackboard UI → Plot:** `utils/kiwiRef.ts` and `api/src/kiwi_refs.jl` resolve `viewer`, `cells`, and `tile` today—not plots. When a user views these entries on the Blackboard page, can a ref chip route back via P1's `consumeFor('workbench')` set-switch + panel focus without adding a full new `KiwiRef` kind, or should v1 render plain text on the Blackboard page?

3. **Claim and QC Reuse ("Plot Lints" — Separable Verdict).**
   * How are `#2420` claim entries stored and keyed to a plot's scope?
   * Can `SummaryPanel.vue` read the findings for that plot's scope with zero new computation, and without intrusive layout changes to shared module panels?
   * Which QC warnings can be read the same way? State clearly where 1-to-1 scope matching fails, and whether the `#2420` card footer should be dropped from v1 even if stickies ship.

4. **In-Place Drift vs. Decision 9.**
   * Decision 9 (`keepMissingPicks`) catches a saved column disappearing from the dataset, **not** a user changing Panel 2's dropdown in place from `CD8+ Density` to `Cell Area` (including mid-turn while the agent is writing a note).
   * P1 already normalizes and compares `plotRef.ui` (`SummaryCanvas.vue:396-407`) during merge-mode `reshow`. Can an anchor reuse that existing `plotRef.ui` comparison to show `"plot changed"` (or detach cleanly) with zero new schema, or what happens when `measure`, `groupBy`, or `pops` changes in place? Do not add anything the code check does not justify.

5. **`Send to board`.**
   * Inspect `Send to board` on `feat/workbench-p2`. What can an advisory list read directly from existing code when promoting plots? Confirm whether it can list open stickies plus existing claim/QC warnings without blocking board creation, and confirm open stickies stay anchored to the Workbench rather than copying unfinished todos onto Analysis board slots.

6. **Smallest Build (Split by Piece).**
   * List each piece (`storage/anchor + server sanitization`, `agent add_to_workbench ID return / blackboard param`, `badge + sticky popover`, `Share/list_open_plots sticky context`, `Blackboard reverse link`, `optional #2420 read-only strip`, `Send to board advisory list`) with an estimated code size/touchpoint count.
   * State explicitly what to leave out of v1 (including whether to run one P2 session without stickies first if durable plot refs require non-trivial plumbing) and what a real session would have to show before adding each cut piece.

7. **Value Test.**
   * Fold this into the planned matched sessions (one baseline on module pages first, two on the Workbench).
   * Count only: **describing turns per checked result** (as planned), **notes created** (by user vs. agent), and **notes ticked done**.
   * State clearly what session outcome kills the sticky feature while keeping the rest of the Workbench.

## Rules for the Audit

* **Add structure only when a real session shows the need.** State every deferred idea as a concrete trigger: *"if open notes pile up unread at promotion, add X"* or *"if the agent posts >3 redundant notes on one plot in a session, add a per-panel open cap"*.
* **Prefer reuse over new code.** Every new schema field, route, or component prop needs a named reason.
* **Mark measured vs. reasoned.** Every finding needs a PR number, file path + line range on `feat/workbench-p2`, or command output.
* **State what you could not verify.**

## Output Format

1. **Verdict** (with stickies and `#2420` footer judged independently if needed) and the **smallest build**, in a short bulleted list.
2. **Answers to the 7 questions**, each backed by file/line evidence from `feat/workbench-p2`.
3. **Triggers for later additions** (`Recheck`, custom fingerprint, blocking gate, run links, `KiwiRef` plot kind, anti-nag per-panel cap).
4. **Matched session protocol & stop rule** for stickies.
5. **Reservations.**

## Wary Of

Rebuilding `#2420` claim checks inside notes. Accepting unvalidated agent panel IDs that create orphan notes (`ensurePanelExists`). Silently leaving old notes on a panel whose measure was switched in place without checking `plotRef.ui`. A note system that needs more explaining than a paper sticky note. Blocking the user from promoting a figure. A badge nobody reads. Counting notes created as success.