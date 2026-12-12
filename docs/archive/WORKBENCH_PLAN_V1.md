> **ARCHIVED — not authoritative, do not act on this.** The Workbench plan as it stood on 2026-12-10,
> before the maintainer simplified it on 2026-12-12 ("all i wanted is a unified workbench system that all
> module pages are built on, and stickies"). P1 and P2 were built from it; P4 (pages as presets) and its
> open questions were dropped. Kept for the detail behind the built decisions. Current plan:
> [`../todo/WORKBENCH_PLAN.md`](../todo/WORKBENCH_PLAN.md).

# Workbench: one set, a blank canvas, you and an agent

**Status:** P1 merged (#2820). P2 built (2026-12-09; #2851, #2855, #2856, then branch `feat/workbench-units`): the agent adds plots and views (`add_to_workbench`, `POST /api/workbench/add`, units in `1/{setUid}/workbenchUnits.json`, live via `workbench:changed`, marked ✦). The agent also arranges a canvas (`arrange_plots`) and sets a plot's populations (`set_plot_view` `pops`), Decision 6 as amended. **Send to board** turns the canvas into a new Analysis board (Decision 12). A Workbench plot whose saved measure or "Split by" column is gone says so and keeps the pick (`keepMissingPicks`, Decision 9); a still, a Populations unit and a Kept analysis unit name a gone source the same way (`FigureView`, `SetPopulationsView`, `KeptAnalysisView`). A still opens the viewer at its view, and the agent's still takes the saved viewer contrast (Decision 4 as amended). The Populations and Kept analysis units are built. The Images unit is dropped (2026-12-10; the page's own image table lists and selects the set). Before P3: P2's done-when check on real data (a still beside the viewer at its place; #2856 notes the agent's still takes its spec's colours, not the viewer's). Stickies: audit 2026-12-09 ([`WORKBENCH_STICKIES_AUDIT.md`](WORKBENCH_STICKIES_AUDIT.md)): not built; the P2 sessions count plot notes as blackboard entries with a plot ref; the #2420 strip is dropped. P2 follow-up: `/api/blackboard/status` has no `_from_claude` guard, so the agent can resolve any entry.
Depends on: branch `docs/agent-canvas-audit-archive` (PR #2816) for the archived brief linked below,
and branch `docs/agent-scratch-close` (PR #2819) for the *After an import* steps cited in the units table.
P4 builds on the flow rail (merged, [`FLOW_RAIL_PLAN.md`](FLOW_RAIL_PLAN.md)): its decision F and the icon row.
No brief: it came out of the
conversation that archived [`../archive/AGENT_CANVAS_AUDIT_PROMPT.md`](../archive/AGENT_CANVAS_AUDIT_PROMPT.md),
which asked a narrower question (screening a batch for outliers). The mockups are local, not in the repo.

## Goal

Many users will want to work on their data together with an AI agent (Claude Code or any other MCP
client). Today the discussion runs through words and page changes: the user describes what they see
on one page, the agent's evidence sits on another. The Workbench offers what the other pages already
offer, in one place, for that discussion. Nothing on it is new:

- pick a set, start from a blank canvas;
- either side puts the existing pieces on it: plots, shots of an image, the set's runs,
  populations, kept analyses, later task forms; the user drags them in, the agent adds them from its
  terminal, as it adds to an Analysis board today;
- either side points with the tools that exist: the user shares plots into the agent's session, the
  agent marks a spot on a plot or lights up cells in the plots (and in the pop-out viewer when it is
  open; stills are pictures and do not light up);
- the conversation itself stays in the terminal (no chat on the canvas).

It is a **view**. Every unit shows something Cecelia already records (a run, a gate, a population, a
figure, a kept analysis, an image). Clearing the canvas loses the layout and nothing else.

## Decisions (2026-12-08, the maintainer)

1. **A new sidebar page, *Workbench*, one set at a time.** (Not "Workspace": `docs/UI.md` uses that word for
   the zoom layer inside every plot canvas.) A set picker in the page header; each set keeps its own
   canvas. Switching the picker switches the canvas. Builder's default, to confirm: the picker sets the
   app's active set, as the image table does, because `SummaryCanvas` reads `project.activeSetUid`
   (`SummaryCanvas.vue:71`); a `setUid` prop only if that proves wrong. Taken as the builder's
   default (2026-12-08, the maintainer handed the arc over to build).
2. **Free layout, like a module page's plot canvas.** The Analysis board's plate grid is too stiff. The
   host is `FloatingCanvasHost` (drag, resize, zoom, Tile, grows with its content).
3. **The canvas stores layout and references only.** No unit holds a copy of results.
4. **No live viewer on the canvas.** Images appear as stills: figures rendered from the raw image, as the
   Analysis board shows them today (not image strips: a strip captures new frames that only its
   panel records, against Decision 3; not cell crops: no page shows `gate_examples` crops today,
   only the model sees them). A still opens the pop-out viewer at the figure's own view (camera, frame, z window, channels and
   contrast; `useOpenMovieSource`, the Movies page's locate button) — amended from Kiwi refs, whose
   `viewer` ref carries only t, z and lens. A still the agent renders takes the viewer's saved contrast. Interactive viewing stays in the pop-out viewer.
5. **Units are the existing components.** A plot unit is the module canvases' plot panel; a task unit is
   `TaskRunner`; runs are the Task Manager's history rows (`taskHistoryEntries`). No second implementation of a plot or a form.
6. **The agent only adds.** One create-only MCP tool adds a unit from a declared catalogue. No move,
   change or remove, not even of its own units: the board rule ("add yes. modify no. delete no.",
   `MCP_BOARD_AUTHORING_PLAN.md`). The user can move, hide or remove anything. Units carry who added
   them; the agent's show the AI colour and ✦. The tool takes the set uid explicitly and never reads the
   active set, so a unit cannot land on a set the user has just switched away from.
   **Amended 2026-12-09** (the maintainer, after a live session: "it can't organise plots", and it
   could not add populations to a plot): the agent may also LAY OUT the open canvas
   (`arrange_plots`: rows of plot ids on a summary canvas, written as the user's Tile, positions and
   sizes), and set the populations a plot draws through the existing `set_plot_view` (`pops`; on a
   canvas in global scope, the user's own scope switch runs first, so every other plot keeps what it
   shows; the canvas stays per-plot after, so the user's ticks change only the active plot, and the
   agent says so). Both go through the page on screen, never a KeepAlive-hidden copy. It still closes,
   removes and deletes nothing.
7. **Runs follow today's rules.** A task unit's Run is the module's run. An agent's runs go through
   `run_task` (new names only, never the image's defaults, `AGENT_GUI_RUNS_PLAN.md`).
8. **No chat on the page.** The agent's conversation stays in its terminal; the session page idea stays
   dropped (2026-12-03).
9. **A unit whose source is gone or changed says so.** The agent cannot clean up after itself
   (Decision 6), so each unit kind checks its own source and shows the unit as gone (with what it
   pointed at) or stale, never as a broken picture. Nothing is removed for the user. The check per kind:
   a still on a figure uses the figure listing's stale reason (`_figure_stale`, `api/src/figures_api.jl`)
   plus whether the file exists (the agent may `delete_figure` its own) — when the image had a saved viewer contrast, the ranges drawn are in its registered spec, so a later viewer change doesn't alter it (a still of a never-opened image keeps the renderer's percentile default and is redrawn with whatever the viewer holds then);
   a plot is the module canvases' panel, which today never says so: depending on the spec and on
   whether the columns have loaded, a missing saved measure or grouping is drawn as another one, or
   requested and fails, and in some paths the replacement is written over the saved pick (the
   `measure` / `groupBy` getters and watchers in `SummaryPanel.vue`; P2 maps each path before changing
   it). On the Workbench the panel shows the pick as gone and never writes over it;
   P2 adds that to the shared panel behind an option the Workbench sets. Figures are not a Kiwi ref kind, so the
   Kiwi resolver alone does not cover stills; a still whose figure is no longer listed names it as gone
   and is never swapped for another figure (`FigureView`). A Populations unit whose saved image has left the set
   names that image as gone and shows no other image's tree (`SetPopulationsView`); a Kept analysis
   unit whose run is no longer listed as finished names `name/run` as gone (`KeptAnalysisView`).
10. **Not a screen for outliers.** The Workbench shows what was run; it flags nothing. Screening a batch
   against the cohort needs a detector first (`QC_CORRECTNESS_PLAN.md`: 0 of 21 subtle segmentation
   errors caught), and is out of scope here.
11. **Only what the pages offer.** The Workbench adds no way to collaborate that the module pages lack.
   User to agent: Share (pick panels, annotate, push into the paired session, `useCanvasShare`,
   `BIDIR_PUSH_PLAN.md`) works because its plots are the module canvases' plots. Agent to user:
   `mark_plot`, `select_on_plot`, `mark_cells`; the agent finds the user's plots with
   `list_open_plots` as on any page. The one new path is the agent's add (Decision 6), which mirrors
   the Analysis board's. An agent's unit appears without a reload, by a broadcast like the boards'
   `boards:changed` (`api/src/routes/project.jl`).
12. **The Workbench is for working it out; the Analysis board is what is kept** (2026-12-09, the
   maintainer, once the Workbench's plots had become a free-layout board: "go with 1, add send to
   board"). **Send to board** (the canvas toolbar) makes a NEW Analysis board from the plots on the
   set's canvas: each plot a slot as the board holds it (its state, its heading as the slot title), the
   rows they sit in as the board's rows, the canvas's population scope and comparison with them. Views
   the board does not offer (the Workbench's own: runs, populations, kept analyses) stay, and the message says so. The canvas is
   left as it was. The board shows the Analysis page's image selection, as every board does.

## What exists (read on `origin/main` 9c57fe5c9)

| Need | Exists | Gap |
|---|---|---|
| Free canvas | `FloatingCanvasHost` on the summary, gating, cluster and model pages; `SummaryCanvas` takes `imageUids`, `module`, `canvasKey` as props, but reads the set from `project.activeSetUid` | see Decision 1 |
| Per-set layout file | `canvasPanels` persists keys `{prefix}:{module}:{objUid}` with prefix `summary:` / `gate:` / `clust:` / `flow:` (`MODULE_PREFIXES`, `objectOf` takes the 3rd segment, `stores/canvasPanels.ts:61-75`) to `1/{objUid}/moduleCanvases.json`; `SummaryCanvas` already builds the set-scoped `summary:{module}:{setUid}` (`SummaryCanvas.vue:85`) | none, with the key `summary:workbench:<setUid>` (a bare `workbench:<setUid>` would not be saved) |
| Plot units | the summary-plot registry and the 13 interactive views (`components/canvas/interactiveViews.ts`) | a host with `module` null offers no interactive view (`moduleViewKeys(null)`): a `workbench` flag, on 8 of the 13; no Images or Runs view exists |
| Stills | figures from a spec (`POST /api/figures/render`, MCP `add_figure`, `createdBy` stamped); image-strip frames as board-asset sidecars (`/api/board-assets`); `FigureView` on the board | open in viewer at the figure's view (P2, built); the unit itself is the `figure` view; strip frames stay on the board (a strip captures new frames that only its panel records) |
| Open in viewer | a still: `useOpenMovieSource` (the figure's view, as the Movies page's locate button); evidence: `KiwiRef` kinds `viewer` / `cells` / `tile` (`utils/kiwiRef.ts`) through `KiwiRefChip` → `useKiwiPoint` | none |
| Task form | `TaskRunner` props `defs`, `module`, `selectedUids`, `selectedNames` | reads `projectStore.activeSet()` and the route directly (6 route uses) |
| Runs list | `taskHistoryEntries` (`utils/taskHistoryRows.ts`) builds the Task Manager's durable rows from each image's `runLog` in the project store (`TasksModule.vue`); `TaskList` shows only this session's work for one module | call it with the set's images and keep the rows local: the Task Manager pushes its rows through `tasks.setHistory`, which replaces every history row in the shared store, so going through the store would erase the Task Manager's project-wide list |
| User → agent | Share on every canvas host (`useCanvasShare`: panel selection, `FrameAnnotator`, `POST /api/viewer/capture`, pushed into the paired session by `api/src/push_writer.jl`); the agent reads it with `get_capture` | none |
| Agent → user | `mark_plot`, `select_on_plot`, `mark_cells`; `list_open_plots` lists mounted panels with their route | none for plots; stills are pictures, so the agent's highlights show only in plots and the pop-out viewer |
| Agent add path | `/api/boards/add` (create-only, spec validated server-side) behind `add_analysis_board` | an add route + MCP tool for units |

`get_viewer_screenshot` needs the user's viewer open, so the agent's stills come from the figure
renderer, which reads the raw image and needs no viewer.

## Units (first catalogue)

| Unit | Source | Phase |
|---|---|---|
| Plot (any summary plot or interactive view) | plot registry | P1 |
| ~~Images~~ (the set's images as a panel) | built in P1, dropped 2026-12-10 (the maintainer): the Workbench page has the image table on its left, where the images are already listed and selected, so a second one on the canvas was a duplicate. A saved Images panel is dropped on load; `add_to_workbench` refuses `images` and says why | — |
| Runs (this set) | a new interactive view over `taskHistoryEntries` for the set's images, flagged `workbench` with `rail: 'none'` (no other surface in P1) | P1 |
| Still (a figure) | the `figure` view, flagged `workbench` | P1 (placed by the user) |
| Open in viewer from a still, the agent's rendered still in the saved viewer contrast | `useOpenMovieSource`, `POST /api/figures/render` | P2 (built) |
| Populations | `PopulationManager`, read-only, in `SetPopulationsView` (its own gating store; `add_to_workbench` `populations` with `image`, `popType`) | P2 (built) |
| Kept analysis run (its CSV tables and PNG / SVG figures, code hash, link to the methods report; rerun only through its module page) | `keptAnalyses` from `GET /api/notebooks` (`kept_analysis_runs`, `app/src/tasks/kept_analysis.jl`: name, run, outDir, finished, images, files, at), outputs in `<project>/analyses/<name>/<run>/` (`AGENT_SCRATCH_PLAN.md`). After an import the module is not installed (bundles are untrusted; `docs/CUSTOM_MODULES.md` → *Kept analyses* → "After an import"): the unit still shows the tables and figures, and shows rerun as unavailable until the module is installed. The code hash is in that listing as `sha256`: `kept_analysis_runs` reads it from the run log's `source` stamp (`task_source_stamp`) on the run's newest done entry (`kept_run_code_hash`) | P2 (built: `KeptAnalysisView`, `GET /api/analyses/file`, the hash as `keptAnalyses[].sha256`; `add_to_workbench` `analysis` with `name`, `run`) |
| Task form | `TaskRunner` | P3 |

## Phases

- **P1, the page.** Sidebar entry, set picker, `FloatingCanvasHost` keyed `summary:workbench:<setUid>` (saved
  to the set's `moduleCanvases.json` with no store change), passed as an explicit `canvasKey` with
  `module` null, so the plot picker serves the full registry as the Analysis board gets it (`module="workbench"`
  would match no plot spec, `api/src/plotting_api.jl`), a unit palette, Plot / Images / Runs. Manual adds only. Share
  and the agent's plot marks work on it as on a module canvas. With `module` null, `SummaryCanvas`
  tags a capture `universal` (`SummaryCanvas.vue:288`), which `moduleRouteFor` cannot route
  (`utils/moduleRoute.ts`) and the canvas's own reshow never matches (`SummaryCanvas.vue:355`): no
  page has a working precedent (the Analysis board writes no tag and calls its zoom-to-source
  deferred, `LayoutCanvas.vue:733`). The Workbench needs one fixed tag, `workbench`, separate from the
  plot filter, in three places: written into the capture's `params.module`, a `moduleRouteFor` case,
  and the `consumeFor` argument (exact matches all three, so no set uid in the tag); the set uid is
  written beside the tag in the capture's `plotSpec.params` (the data slice has no set for a
  single-image panel, `SummaryCanvas.vue:323`), and the page itself consumes the pending reshow (`consumeFor('workbench')`),
  switches the picker, and hands the capture to that set's canvas (the canvas does not consume the
  `workbench` tag itself, or an open canvas of another set would take it). The reopen shows the module pages' reshow surface
  unchanged (`CaptureViewSurface`: the frozen frame with both sides' marks). Only its
  zoom-to-source step differs, because the module pages' one `restorePanelsFromCapture` replaces the whole
  layout entry and renumbers panels from 1 (`utils/restorePanels.ts:30-58`), which would wipe the
  Images and Runs units and, in P2, collide with the agent's units. On the Workbench, for each panel
  in the capture: focus it if a panel with the same id and the same plot state is still there (the
  capture's `plotRef.ui` normalised as zoom-to-source does: `selUids` dropped, populations
  re-resolved, view defaults merged, `SummaryCanvas.vue:396-407`), else add a new panel built from that state beside the others.
  With `module` null, `moduleViewKeys(null)` offers no interactive view, and the existing `views`
  prop keeps only `pluginPage` views (`SummaryCanvas.vue:180`). The registry gets a `workbench` flag
  beside `analysisBoard` / `pluginPage`, set on every view whose rail this canvas renders (`none` or
  `pops`) and that does not mutate: `gatingStrategy`, `figure`, `flowMetrics`,
  `trackPaths`, `trackDiagnostics`, `motifCards`, `hmmStateCards`, `popPositions` (8 of 13;
  `clusterMap`, `flowTraining`, `flowProbability` need rails it lacks, `trackScheme` mutates,
  `filmstrip` captures new frames, which only the canvas would record, against Decision 3), and on
  two new views: **Images** (the set's images as the image table lists them; dropped 2026-12-10, see Units) and **Runs**. The
  `figure` view is the Still unit's renderer, so from P1 the user can place an existing figure; P2 adds open-in-viewer and the agent's rendered still. The
  registry tests that hold `pluginPage` to its rails and keep mutating views out
  (`interactiveViews.test.ts:124-152`) are extended to `workbench`. So P1
  changes `SummaryCanvas` in four ways, all off by default for the module pages: it offers the
  `workbench`-flagged views when told it is the Workbench; a capture-tag prop that `buildPlotSpec` writes (its own
  `consumeFor` ignores it); an exposed `reshow(envelope)` method rather than a prop, so the same
  capture can be reopened twice and nothing stale is left behind when the canvas closes it; and the
  merge mode for zoom-to-source, which also covers a capture just
  shared from the Workbench itself (`onSaveSuccess`). Done when a user can lay out plots, a figure, the Images and the Runs views for a set, reload, and get the same canvas; another set
  has its own; a shared Workbench plot reaches the paired session, and reopening that capture lands
  back on the Workbench, from any page or another set, also the second time, with the plot and every other unit still in
  place.
- **P2, the agent adds.** The work:
  - a create-only add route + MCP tool over the catalogue (the `/api/boards/add` pattern), taking the
    set uid explicitly (Decision 6);
  - the agent's units in a separate server-side list per set that autosave never writes, each
    stamped `createdBy`, announced by a broadcast like `boards:changed` so an open Workbench shows
    them without a reload. `canvasPanels` cannot hold them: its debounced autosave rewrites a set's
    whole entry from client memory (`stores/canvasPanels.ts:90-100`), so a unit the server wrote
    could be erased by a stale client's next save. Their positions, and the user's hide or remove,
    live in the layout as for any unit;
  - built: open in viewer from a still (`useOpenMovieSource`), and the agent's rendered still
    (`POST /api/figures/render`) in the image's saved viewer contrast — a spec with no contrast gets
    the browser autosave's per-channel lo/hi (`resolved_display_specs`, `api/src/image_render.jl`) as
    `display.ranges` by channel name, and is registered with them (`figure_spec_with_viewer_contrast`);
  - built: the Populations unit (`SetPopulationsView`) and the Kept analysis unit (`KeptAnalysisView`);
  - **Send to board** (Decision 12): the canvas's plots as a new Analysis board, done when a canvas of
    rows of 4, 2 and 2 plots arrives as a board of the same plots in the same rows, each with its
    populations and heading, with the Workbench's own views (runs, populations, kept analyses) left on the canvas.

  Scratch (`run_scratch`) never appears: it is not a record (`AGENT_SCRATCH_PLAN.md` Decision 5), and
  the agent promotes what it keeps. Done when the agent can add a still of image 3 with its outlines,
  it appears on the open Workbench without a reload (and survives the user dragging a panel while
  the agent adds), the user's click opens the pop-out viewer there, and that still, put beside the
  viewer at the linked place, matches it by eye in contrast and outlines, with the channels and colours the agent's spec names
  (the saved viewer colour is not carried over).
- **P3, task forms.** `TaskRunner` takes the set and image selection as inputs instead of reading the
  active set and the route; the Workbench hosts it as a unit. Done when a segment run started from the
  Workbench is the same run as one started on the Segment page (same params record, same task list).
- **P4, pages as presets** (the maintainer's decision, 2026-12-09; after the flow rail). A module page
  becomes the Workbench canvas with a preset:
  - **The frame stays fixed.** `ModuleLayout` has two columns: the image table with the plot canvas
    section under it on the left, `TaskRunner` on the right. Only the canvas section becomes the
    Workbench canvas; the table and the form stay where they are, because a table and a form that
    move on a page used every day would drift.
  - **A preset is a function plus its starting units.** The function is picked as the flow rail picks a
    step's (its decision F: a rail row opens the page with that function chosen, through `taskHome` /
    `rememberTaskFn`); the preset adds the units the canvas starts with. Today a summary canvas starts
    from the `defaultOn` specs (`utils/defaultPlots.ts`, seeded once by `SummaryCanvas`); Gating and
    Tracking add two starter plots whenever an image's canvas is empty; the cluster panels fill their
    own defaults. A preset takes over from these and adds **Reset**, which puts the preset back.
  - **Send to Workbench** (built 2026-12-10, before P4): a footer button on a module page's plot puts a
    copy on its set's Workbench, drawing the populations it draws there
    (`utils/workbench.ts::sendPanelToWorkbench`; a view only if `workbench`-flagged). Summary
    canvases only (the Chains page's QC canvas is the Segment page's, so it has the button too); the
    gating, cluster and model-training canvases are editors (below).
  - **The Workbench is the page with no preset**, not a page of its own (the flow rail's icon row
    reaches it as a place, as it does now).
  - **Editors stay their own unit kinds**, each with its own canvas scope, and appear only in their
    page's preset: the gating tree and track correction (saved per image and value name,
    `gate:{pt}:{img}:{vn}`), the cluster canvases (`clust:{pt}:{set}`), model training
    (`flow:model:{img}`). Folding a per-image canvas into the per-set one would either give every image
    one gating layout or make the Workbench per image, so those keys stay. The read-only rule (P1, the
    `workbench` flag) still holds for every other unit.
  - Why: `add_to_workbench` then reaches every page (`arrange_plots` already does, and still refuses
    the editor canvases). If the canvas is one per set (Open questions), a plot has one home instead of
    two.
  - What it costs: 19 module files mount `ModuleLayout`, the Workbench among them. 12 have a plot
    canvas, under four key shapes: `summary:{module}:{set}` (Segment, Phenotype, Spatial, Behaviour,
    Custom, the Analysis page), `clust:{pt}:{set}` (the three Cluster pages), `gate:{pt}:{img}:{vn}`
    (Gating, and Tracking, which mounts `GatingPlots`) and `flow:model:{img}` (Model training). The
    rest, Cleanup and Metadata among them, have no canvas section. Done for a page when its preset
    reproduces what the page shows today, and Reset after the user's changes returns to it.

## How we know it is worth it

The question is whether the two of them settle things by pointing instead of by describing. After
P2, two real sessions on the maintainer's data with an agent in the terminal and the Workbench open,
and one baseline session with the same agent on the module pages, run first and on a matched but
different task (so familiarity does not favour either). The baseline already has Share and the
agent's marks, so the comparison is the Workbench, not the collaboration tools. Before any session,
fix the list of results to check, the same number and kind (plots, stills, runs, populations) for
the matched tasks, so neither task is easier to point at; a result is checked when the user has looked at it in the app and
said whether it holds.

Count, per checked result, the **describing turns**: the user puts into words what is on their screen
or pastes a screenshot, or either side asks or explains which plot, image or cells are meant. Count
the **pointing turns** too: a share, a mark, a unit added or pointed at, that the other side answers.
Stop before P3 if the Workbench sessions do not need fewer describing turns per checked result than
the baseline, or if fewer than half of the pointing turns happen on the Workbench: then the page is a
second place to look rather than the place the two of them work. The thresholds are the maintainer's
to change before the sessions run, not after.

## Risks

- **Timing.** A new page while the 0.3.0 hardening phase is open.
- **Two homes for one control.** Every plot and form exists on its module page and on the Workbench.
  Decision 5 (same components) is what keeps that from becoming a class of divergence bugs; P4 removes
  the second home only if the canvas is one per set (Open questions). Send to Workbench (P4) makes a third on purpose:
  a copy of the plot's state, which then drifts from its source on the module page.
- **The agent's units pile up on a preset** (P4). One way out: they sit in a layer the user can clear
  without touching the preset — see Open questions.
- **Clutter.** A canvas the agent keeps adding to. Units can be hidden; the agent's are marked.
- **One set at a time.** A comparison across sets is out of reach. Groups inside a set (treatment vs
  control as image attributes) are not: plots already split by attribute.
- **A second record.** If a unit ever holds results of its own, Decision 3 is broken and the canvas
  becomes the session page that was dropped.

## Open questions

- **P4: where do the agent's units live?** `workbenchUnits.json` is per set; presets are per page.
  Per page and set, or one per set shown on every page, and is the agent's layer clearable on its own?
  Undecided.
- **P4: one preset per page or per function?** Segment has several functions. Does changing the
  function swap the canvas, and which preset does Reset restore? Undecided; settle before the first
  page is rebuilt.
- **P4: what does "How we know it is worth it" ask now?** The test compares the Workbench with the module
  pages; with presets it would ask whether presets plus adding help. Undecided; run whichever test is
  chosen before rebuilding any page.
- Should module pages also show a gone measure or grouping instead of falling back silently (the
  option Decision 9 adds to the shared panel)?
