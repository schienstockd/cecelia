# Workbench: one canvas system, the agent and stickies on every page

**Status:** rewritten 2026-12-12 (the maintainer: "all i wanted is a unified workbench system that all
module pages are built on, and stickies"). P1, P2 and steps 1–3 are built (2026-12-16/17). P4 (pages as presets) and
its open questions are dropped. Nothing is next on this plan; the open checks are under *Still open*. The full earlier plan, with the detail behind each built decision:
[`../archive/WORKBENCH_PLAN_V1.md`](../archive/WORKBENCH_PLAN_V1.md).

## Goal

The user and an agent work on a set's data in one canvas system. Every module page's plot area is
already that system: one host (`FloatingCanvasHost`) and one panel (`CanvasPanel`) on the summary, gating,
cluster and model-training pages. The Workbench page is that same canvas with no module attached.
So nothing is converted. The agent tools and stickies go on the shared canvas, and every page
gets them at once.

## Decisions

Numbers are kept from the first plan; code comments cite them.

1. **The Workbench page** is one set's summary canvas with no module (`summary:workbench:<setUid>`).
   It stays as the page with no module attached.
2. **Free layout** on `FloatingCanvasHost`, as on every module page.
3. **The canvas stores layout and references only**, never a copy of results.
4. **No live viewer on the canvas.** Images appear as stills (figures). A still opens the pop-out viewer
   at its own view. A still the agent renders takes the image's saved viewer contrast.
5. **Units are the existing components.** No second implementation of a plot or a form.
6. **The agent adds and lays out, never removes.** It adds with a create-only tool. The one exception
   (2026-12-16, step 1): a redraw of a unit it added (`replaces`, the same plot: same view or spec, checked
   on add) swaps that panel's settings in place. The panel keeps its place, size and, when the redraw
   names no `pops` and its popType is still the panel's, the populations it draws (the user's pick
   included); any other setting the user changed on that panel is the redraw's. It arranges with
   `arrange_plots` and sets a plot's populations with `set_plot_view`. It never closes, removes or deletes.
   Its units carry ✦ and `createdBy`. The add names the set explicitly and never reads the active set.
7. **Runs follow today's rules** (`run_task`, new names only).
8. **No chat on the page.** The conversation stays in the terminal.
9. **A unit whose source is gone says so.** It never swaps in another source or writes over the pick
   (`keepMissingPicks`, `FigureView`, `SetPopulationsView`, `KeptAnalysisView`).
10. **Not a screen for outliers.** The canvas flags nothing.
11. **Only what the pages offer.** Share, `mark_plot`, `select_on_plot`, `mark_cells` and `list_open_plots`
    already work on every canvas. The agent's add is the one new path. Its units appear live through a
    broadcast.
12. **The canvas is for working it out; the Analysis board is what is kept.** **Send to board** makes a
    new board from a canvas's plots, in the rows they sit in. The canvas is left as it was.
13. **(2026-12-12) No presets.** A module page keeps its canvas key and its own defaults. The agent's add
    and stickies reach every summary canvas. The gating, cluster and model-training canvases are editors
    (gating and model training are stored per image, the cluster canvases per set): the agent's add skips
    them, as `arrange_plots` already does.

## Built

### P1 (#2820) and P2 (#2851, #2855, #2856, #2861, #2867, #2870, #2873)

- The Workbench page: set picker, free canvas, plots and the `workbench`-flagged interactive views,
  Share, and reshowing a capture taken from it.
- The agent's add: `add_to_workbench` → `POST /api/workbench/add` → `1/{setUid}/workbenchUnits.json`.
  The browser never writes that list. The canvas places each unit once (`placeAgentUnits`, placed ids in
  `shared`) and is told about new units by `workbench:changed`. Step 1 renamed all three (below).
- Stills open the viewer at their view; the agent's still takes the saved viewer contrast.
- Populations and Kept analysis units. The Images unit is dropped (the page's image table lists the set).
- A gone measure, split, figure, image or run is named, not replaced (Decision 9).
- **Send to board** (Decision 12). **Send to Workbench**, a footer button on module-page plots (#2873).

### Units

| Unit | Source |
|---|---|
| Plot (summary plot, or an interactive view flagged `workbench`) | plot registry, `interactiveViews.ts` |
| Runs (this set) | `taskHistoryEntries`, read locally (never through `tasks.setHistory`) |
| Still | the `figure` view |
| Populations | `SetPopulationsView` |
| Kept analysis run | `KeptAnalysisView`, `GET /api/analyses/file` |

### Still open (P2, steps 1–3)

- The done-when check on real data: an agent's still beside the viewer, matching by eye. The still uses
  its spec's colours, not the viewer's (#2856).
- Step 1's done-when was checked by tests (page routing, refusals, placement and redraw planning), not
  on a running app: the plot landing on set B's Phenotype page while set A's is open, live.
- A plugin's plot spec filed under a module category that is not installed makes a page no canvas shows:
  the add succeeds and nothing appears. `canvas_pages` reads the plot registry, not the installed modules.
- Steps 2 and 3 were checked by tests, not live: a Phenotype canvas with rows of 3 and 2 becoming a
  board with those rows; the agent noting a Phenotype plot and a gating plot, both badges without a reload.
- Step 3's two known gaps: a just-added panel refused until its layout autosave lands (422), and the gate
  scatter the agent cannot note (not in the plot registry). Detail under Step 3 → *As built*.

## Steps

### Step 1: the agent adds to any summary canvas (built 2026-12-16)

As built: `add_to_canvas(project_uid, set_uid, plots, page = "workbench")` → `POST /api/canvas/add` →
the same `workbenchUnits.json`, each unit stamped with its `page` (none = the Workbench, so earlier
files read unchanged); `GET /api/canvas/units?page=`; `canvas:changed {projectUid, setUid, page}`.
The pages are the Workbench plus every module the plot registry files a spec under (`canvas_pages`); a
module page also refuses a popType its picker does not offer for a shared spec. `SummaryCanvas` reads its
page's units only while on screen, so a `<KeepAlive>`-hidden page sharing the key (Chain shows Segment's
canvas) cannot place them twice; it reads them when shown again.
Also built here: a plot's `replaces` (SCRATCH_VIEWS_PLAN open decision 8, taken). It names an earlier
unit of the same plot (same `kind` and `ref`) on the same page that nothing replaces yet; the open canvas swaps the plot of the panel showing it
(the panel carries `unitId` in its state; `planPlacement` follows a chain of redraws back to the one on
screen), and a replaced unit not yet placed is never placed. A redraw of a closed unit comes back as a
new panel. A summary redraw naming no `pops` is given the replaced unit's popType (unless it names one)
and, under the same popType, its populations (`inheritedPops`); those skip the expander's existence check,
so a population deleted since shows as gone (Decision 9), not a 422.

The plan as written:

The placing already lives in `SummaryCanvas`. Only the fetching is tied to the Workbench page.

- **Server** (`app/src/workbench_units.jl`, `api/src/routes/project.jl`): an add names its page (`module`:
  `workbench`, `segment`, `phenotype`, `spatial`, `behaviourAnalysis`, `custom`, …). Units are stored per
  set as now, each with its page; units without a page are the Workbench's. A module page accepts its own
  summary specs only, by the `module` filter `/api/plots/definitions` already applies. Those are the plots its
  own picker offers. Interactive views stay Workbench-only for now: a page's view list
  (`moduleViewKeys`) lives only in `interactiveViews.ts`, and the server would need a second copy of it. Routes become `POST /api/canvas/add` and `GET /api/canvas/units` (`module` query); the
  broadcast becomes `canvas:changed` with the page.
- **MCP**: `add_to_workbench` becomes `add_to_canvas(project_uid, set_uid, page, plots)`, changed in
  `tools.json`, `server.py`, `client.py` and `mcp/README.md`. The guidance text that names it is updated too.
- **Frontend**: the unit fetch and the `workbench:changed` listener move from `WorkbenchModule.vue` into
  `SummaryCanvas` and are keyed by its own canvas key and module. The Chains page shows Segment's
  canvas, so it shows Segment's units.
- Done when the agent adds a plot to the Phenotype page of set B while the user is on set A's Phenotype
  page, and the plot appears on set B's Phenotype page (not set A's, not the Workbench). It also appears
  live on a page that is open, and a page that cannot show it refuses the add and says why.

### Step 2: Send to board from every summary canvas

- `boardSnapshot` already lives in `SummaryCanvas`. The page half (`sendToBoard` in `WorkbenchModule.vue`,
  reached by `emit('send-to-board')`) moves into a composable that `SummaryCanvas` calls itself. The
  toolbar button loses its `v-if="workbench"` gate. The board is named `<set> · <page>`.
- Done when a Phenotype canvas with rows of 3 and 2 plots becomes a board with the same rows, and the
  Workbench behaves as before.

**As built (2026-12-17).** `composables/useSendToBoard.ts` makes the board; `SummaryCanvas` calls it from
its own toolbar button, now on every summary canvas. The page name is the page's menu label
(`navLabelFor` over `moduleRouteFor(module)`), "Workbench" on the Workbench, the export title for a canvas
with no menu page. The log and toast text is `utils/workbenchUnits.ts::sendToBoardText`, tested; the rows
are `boardFromCanvas`, tested since P2. The done-when was not run on a live Phenotype canvas.

### Step 3: stickies on every canvas

The design is the stickies audit's smallest build ([`WORKBENCH_STICKIES_AUDIT.md`](WORKBENCH_STICKIES_AUDIT.md)
§1), with its Workbench-only limit removed and its "measure first" trigger dropped: the maintainer asked
for stickies directly.

1. A note is a blackboard entry with a `plotNote` key and a Kiwi `plot` ref (`plotId` = the panel's
   persist key, `<canvasKey>:<panelId>`). On write, the server checks that the panel exists in that canvas
   entry. It finds the file from the key's object segment, as `objectOf` does (`stores/canvasPanels.ts`):
   `1/{setUid}/moduleCanvases.json` for summary and cluster keys, `1/{imgUid}/…` for gating and model keys.
   The server then forces `open`, stamps who wrote it, caps it at 140 characters
   and refuses an exact duplicate on the same panel.
2. Only the user resolves a note: the `_from_claude` guard on `/api/blackboard/status`.
3. One read: a `plotId` prefix filter on `POST /api/blackboard/search`.
4. A badge and popover on `CanvasPanel` (open notes, the user writes one, the user resolves one). Because
   it sits on `CanvasPanel`, every canvas gets it: summary, gating, cluster, model training.
5. One line in the Send to board toast when plots that go to the board have open notes.
6. A note may also anchor to an agent unit's id (`unitId`, as `GET /api/canvas/units` lists it), so the agent can note a unit
   it just added before any open page has placed it as a panel. Placing carries the id into the panel state,
   and the badge matches on either. A redraw (`replaces`, step 1) hands the panel the new unit's id, so the
   badge matches a unit or any unit it replaced (the chain the units list records).

Left out, as in the audit: notes riding along with Share, a back-link from the Blackboard, drift
detection, and the #2420 claim/QC strip.

- Done when the agent notes a Phenotype plot and a gating plot, the user sees both badges without a
  reload, replies to one and resolves the other, the agent cannot resolve either, and both notes survive a reload.

**As built (2026-12-17).** Items 4, 5 and 6 as written; items 1, 2 and 3 differ:

- Item 1 checks the panel against the canvas **as last saved** (`moduleCanvases.json`, written by the
  layout's debounced autosave): a panel added a moment ago is refused (422, "not saved yet") until the
  save lands. Known gap; a retry a second later works.
- Item 2 guards notes on plots only (an entry with `plotNote`). Every other Blackboard entry stays open to
  Claude's status changes, by PROJECT_MEMORY_PLAN Decision 3 (a session can retire a thread). Claude can
  still revise a note's body through `revise_blackboard_entry`; the badge shows the title, which that
  leaves alone.

- The read is its own route, `GET /api/blackboard/plot-notes?projectUid&prefix` (a plotId prefix or a
  set uid), not a filter on search: search returns snippets, the badge needs the anchor, status and
  author of every note in one call. MCP: `add_plot_note` (an `add` tool) and `get_plot_notes`.
- Writer and reader: `api/src/blackboard_plot_notes.jl`; the 140-character cap, the panel check and the
  duplicate refusal live there. The status guard is in `api_blackboard_status` (409 for a Claude caller on
  an entry with `plotNote`).
- Badge: `components/canvas/PlotNotesButton.vue` on every `CanvasPanel` whose persist key is a saved
  module canvas (`summary:`, `gate:`, `clust:`, `flow:`); list from `stores/plotNotes.ts`, re-read on
  `blackboard:changed`; matching and the unit chain in `utils/plotNotes.ts`. "Replies to one" is a new
  note on the same plot: a note has no thread.
- Toast: Send to board adds "N have open notes, kept here." The notes do not travel to the board.
- Not checked on a running app: the done-when above was run as tests (route, guard, matching), not live.
- Known gap: the agent finds a plotId through `list_open_plots`, which lists only panels in the plot
  registry. On a gating page that is the pairs matrix (`GatePairsPanel`) and the strategy view; the gate
  scatter (`GatePlotPanel`) does not register, so the agent cannot note it (the user can). Registering it
  would close the done-when's "a gating plot" for the main plot.

## Not doing

- **P4, pages as presets**: dropped 2026-12-12. Each page keeps its canvas and defaults (Decision 13).
- **P3, task forms on the Workbench**: parked. Module pages already have their form; the Workbench
  page would need `TaskRunner` to take the set and selection as inputs.
- **The describing-vs-pointing value test**: dropped. It compared the Workbench with the module pages,
  and after steps 1–3 they have the same tools.
- **The agent adding to editor canvases** (gating, cluster, model training): not now (Decision 13).

## Risks

- **Clutter on daily pages.** The agent's units land on pages the user uses every day. They carry ✦ and
  the user can close them; a closed unit stays closed.
- **Send to Workbench makes a copy** that drifts from its source plot. It is kept on purpose.
