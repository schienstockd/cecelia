# Workbench: one set, a blank canvas, you and an agent

**Status:** planning (2026-12-08), branch `docs/workspace-canvas-plan`.
Depends on: branch `docs/agent-canvas-audit-archive` (PR #2816) for the archived brief linked below. No brief: it came out of the
conversation that archived [`../archive/AGENT_CANVAS_AUDIT_PROMPT.md`](../archive/AGENT_CANVAS_AUDIT_PROMPT.md),
which asked a narrower question (screening a batch for outliers). The mockups are local, not in the repo.

## Goal

Many users will want an AI agent (Claude Code or any other MCP client) to work on their data. A
terminal session alone has nothing to look at: the user has to trust a transcript. The Workbench page is
the place both of them put things to look at and run, without navigating between module pages:

- pick a set, start from a blank canvas;
- drop units onto it: plots, a shot of an image, cell tiles, a task form, the set's runs, populations, a note;
- the agent adds units too, from its terminal; the conversation stays there (no chat on the canvas).

It is a **view**. Every unit shows something Cecelia already records (a run, a gate, a population, a
figure, a kept analysis, an image). Clearing the canvas loses the layout and nothing else.

## Decisions (2026-12-08, the maintainer)

1. **A new sidebar page, *Workbench*, one set at a time.** (Not "Workspace": `docs/UI.md` uses that word for
   the zoom layer inside every plot canvas.) A set picker in the page header; each set keeps its own
   canvas. Switching the picker switches the canvas. Builder's default, to confirm: the picker sets the
   app's active set, as the image table does, because `SummaryCanvas` reads `project.activeSetUid`
   (`SummaryCanvas.vue:71`); a `setUid` prop only if that proves wrong.
2. **Free layout, like a module page's plot canvas.** The Analysis board's plate grid is too stiff. The
   host is `FloatingCanvasHost` (drag, resize, zoom, Tile, grows with its content).
3. **The canvas stores layout and references only.** No unit holds a copy of results.
4. **No live viewer on the canvas.** Images appear as stills: figures rendered from the raw image, image
   strips, cell tiles, as the Analysis board shows them today. A still carries Kiwi refs (`viewer` with
   t, z and lens, `cells`, `tile`) that open the pop-out viewer at that place, as Kiwi evidence does
   today. Interactive viewing stays in the pop-out viewer.
5. **Units are the existing components.** A plot unit is the module canvases' plot panel; a task unit is
   `TaskRunner`; runs are the Task Manager's history rows (`taskHistoryEntries`). No second implementation of a plot or a form.
6. **The agent only adds.** One create-only MCP tool adds a unit from a declared catalogue. No move,
   change or remove, not even of its own units: the board rule ("add yes. modify no. delete no.",
   `MCP_BOARD_AUTHORING_PLAN.md`). The user can move, hide or remove anything. Units carry who added
   them; the agent's show the AI colour and ✦. The tool takes the set uid explicitly and never reads the
   active set, so a unit cannot land on a set the user has just switched away from.
7. **Runs follow today's rules.** A task unit's Run is the module's run. An agent's runs go through
   `run_task` (new names only, never the image's defaults, `AGENT_GUI_RUNS_PLAN.md`).
8. **No chat on the page.** The agent's conversation stays in its terminal; the session page idea stays
   dropped (2026-12-03).
9. **A unit whose source is gone or changed says so.** The agent cannot clean up after itself
   (Decision 6), so each unit kind checks its own source and shows the unit as gone (with what it
   pointed at) or stale, never as a broken picture. Nothing is removed for the user. The check per kind:
   a still on a figure uses the figure listing's stale reason (`_figure_stale`, `api/src/figures_api.jl`)
   plus whether the file exists (the agent may `delete_figure` its own); a strip frame, whether its
   board asset exists; a ref chip (`viewer`, `cells`, `tile`), the Kiwi resolver (`api/src/kiwi_refs.jl`);
   a plot is the module canvases' panel, which today never says so: depending on the spec and on
   whether the columns have loaded, a missing saved measure or grouping is drawn as another one, or
   requested and fails, and in some paths the replacement is written over the saved pick (the
   `measure` / `groupBy` getters and watchers in `SummaryPanel.vue`; P2 maps each path before changing
   it). On the Workbench the panel shows the pick as gone and never writes over it;
   P2 adds that to the shared panel behind an option the Workbench sets. Figures and board assets are not Kiwi ref kinds, so the
   Kiwi resolver alone does not cover stills.
10. **Not a screen for outliers.** The Workbench shows what was run; it flags nothing. Screening a batch
   against the cohort needs a detector first (`QC_CORRECTNESS_PLAN.md`: 0 of 21 subtle segmentation
   errors caught), and is out of scope here.

## What exists (read on `origin/main` 9c57fe5c9)

| Need | Exists | Gap |
|---|---|---|
| Free canvas | `FloatingCanvasHost` on the summary, gating, cluster and model pages; `SummaryCanvas` takes `imageUids`, `module`, `canvasKey` as props, but reads the set from `project.activeSetUid` | see Decision 1 |
| Per-set layout file | `canvasPanels` persists keys `{prefix}:{module}:{objUid}` with prefix `summary:` / `gate:` / `clust:` / `flow:` (`MODULE_PREFIXES`, `objectOf` takes the 3rd segment, `stores/canvasPanels.ts:61-75`) to `1/{objUid}/moduleCanvases.json`; `SummaryCanvas` already builds the set-scoped `summary:{module}:{setUid}` (`SummaryCanvas.vue:85`) | none, with the key `summary:workbench:<setUid>` (a bare `workbench:<setUid>` would not be saved) |
| Plot units | the summary-plot registry and the 16 interactive views (`components/canvas/interactiveViews.ts`) | none |
| Stills | figures from a spec (`POST /api/figures/render`, MCP `add_figure`, `createdBy` stamped); image-strip frames as board-asset sidecars (`/api/board-assets`); `FigureView` on the board | a still unit with ref chips |
| Open in viewer | `KiwiRef` kinds `viewer` / `cells` / `tile` (`utils/kiwiRef.ts`), clicked through `KiwiRefChip` → `useKiwiPoint` | none |
| Task form | `TaskRunner` props `defs`, `module`, `selectedUids`, `selectedNames` | reads `projectStore.activeSet()` and the route directly (6 route uses) |
| Runs list | `taskHistoryEntries` (`utils/taskHistoryRows.ts`) builds the Task Manager's durable rows from each image's `runLog` in the project store (`TasksModule.vue`); `TaskList` shows only this session's work for one module | call it with the set's images and keep the rows local: the Task Manager pushes its rows through `tasks.setHistory`, which replaces every history row in the shared store, so going through the store would erase the Task Manager's project-wide list |
| Agent add path | `/api/boards/add` (create-only, spec validated server-side) behind `add_analysis_board` | an add route + MCP tool for units |

`get_viewer_screenshot` needs the user's viewer open, so the agent's stills come from the figure
renderer, which reads the raw image and needs no viewer.

## Units (first catalogue)

| Unit | Source | Phase |
|---|---|---|
| Plot (any summary plot or interactive view) | plot registry | P1 |
| Images (the set's strip; a selection other units can follow) | image table data | P1 |
| Runs (this set) | `taskHistoryEntries` over the set's images | P1 |
| Note | new, text only | P1 |
| Still (figure / strip frame) + ref chips | figures, board assets, `KiwiRef` | P2 |
| Cell tiles | the tile endpoint behind `gate_cells_view` | P2 |
| Populations | `PopulationManager` | P2 |
| Kept analysis run (its CSV tables and PNG / SVG figures, code hash, link to the methods report; rerun only through its module page) | `keptAnalyses` from `GET /api/notebooks` (`kept_analysis_runs`, `app/src/tasks/kept_analysis.jl`: name, run, outDir, finished, images, files, at), outputs in `<project>/analyses/<name>/<run>/` (`AGENT_SCRATCH_PLAN.md`). The code hash is not in that listing: it is in the run's task record (`task_source_stamp`, `docs/CUSTOM_MODULES.md` → *Kept analyses*), which the unit reads beside it | P2 |
| Task form | `TaskRunner` | P3 |

## Phases

- **P1, the page.** Sidebar entry, set picker, `FloatingCanvasHost` keyed `summary:workbench:<setUid>` (saved
  to the set's `moduleCanvases.json` with no store change), passed as an explicit `canvasKey` with
  `module` null, so the plot picker serves the full registry as the Analysis board gets it (`module="workbench"`
  would match no plot spec, `api/src/plotting_api.jl`), a unit palette, Plot / Images / Runs / Note. Manual adds only. Done
  when a user can lay out plots for a set, reload, and get the same canvas; another set has its own.
- **P2, the agent adds.** A create-only add route + MCP tool over the catalogue (the `/api/boards/add` pattern), the `createdBy` mark,
  the Still, Cell tiles, Populations and Kept analysis units. Scratch (`run_scratch`) never appears: it is
  not a record (`AGENT_SCRATCH_PLAN.md` Decision 5), and the agent promotes what it keeps. Done when the agent can add a still of image 3 with its
  outlines and the user's click opens the pop-out viewer there, and that still, put beside the viewer at
  the linked place, matches it by eye in channels, contrast and outlines. For that, the add tool renders
  an agent's still in the image's saved viewer contrast (`contrast_limits`, read by
  `api/src/image_render.jl` and already used by `gate_cells_view`), passed as the spec's
  `display.ranges`, not `add_figure`'s default percentiles.
- **P3, task forms.** `TaskRunner` takes the set and image selection as inputs instead of reading the
  active set and the route; the Workbench hosts it as a unit. Done when a segment run started from the
  Workbench is the same run as one started on the Segment page (same params record, same task list).

## How we know it is worth it

After P2, two real sessions on the maintainer's data with an agent in the terminal, and one baseline
session with plain Claude Code and screenshots, run first and on a matched but different task (so
familiarity does not favour either). Before any session, fix the list of results to check; a result is
checked when the user has looked at it in the app, not when a screenshot passed through the transcript. Before P3 the page cannot run tasks,
so count only the steps it was meant to cover: looking at results (plots, stills, runs, populations).
A trip to the pop-out viewer that starts from a still on the canvas is the design, not a miss. Stop
before P3 if fewer than half of those look-steps stay on the Workbench, or if the baseline session
needs no more steps per checked result: then the page is a second place to look rather than the place
to work. The threshold is the maintainer's to change before the sessions run, not after.

## Risks

- **Timing.** A new page while the 0.3.0 hardening phase is open.
- **Two homes for one control.** Every plot and form exists on its module page and on the Workbench.
  Decision 5 (same components) is what keeps that from becoming a class of divergence bugs.
- **Clutter.** A canvas the agent keeps adding to. Units can be hidden; the agent's are marked.
- **One set at a time.** A comparison across sets is out of reach. Groups inside a set (treatment vs
  control as image attributes) are not: plots already split by attribute.
- **A second record.** If a unit ever holds results of its own, Decision 3 is broken and the canvas
  becomes the session page that was dropped.

## Open questions

- Does "follow the strip" (a unit's image choice tracks the Images unit) belong in P1, or are units
  pinned to their images at first?
- Does a note carry refs (chips) like a Kiwi claim, or plain text only?
- Should module pages also show a gone measure or grouping instead of falling back silently (the
  option Decision 9 adds to the shared panel)?
