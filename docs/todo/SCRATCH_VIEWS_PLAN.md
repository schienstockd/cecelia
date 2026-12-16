# Scratch views: the agent's own plots and layers, shown in the GUI

**Status:** S1–S4 built (2026-12-15, below, *Built (S1)* to *Built (S4)*); S5 on hold (decision 1). All eight decisions taken (2026-12-17). Code read on `origin/main` 68bd407f8.
Brief: `docs/archive/AGENT_SANDBOX_AUDIT_PROMPT.md` (on branch `docs/agent-sandbox-audit-archive`, not yet on main).
Named "scratch views", not "agent sandbox": that name is the eval sandbox
(`docs/audit/agent-sandbox-value-name.md`, `AGENT_OVERNIGHT_PLAN.md`).

## Goal

An agent exploring a project with its own methods can show the user what it found, in the GUI,
without building a module: its own plot on a canvas, and its own image or labels layer in the viewer.
The maintainer's ask (2026-12-14): "agents cannot show custom plots on the gui and they cannot create
custom adhoc analysis layers … for actual co-driving we need to be a bit more light and loose and give
more freedom."

The agent already computes freely in scratch (`run_scratch`). What is missing is the last step: putting
the result in front of the user. So this plan adds display paths for scratch output, nothing else. What
counts as a result does not change: boards, figures, claims, the methods report and chains still read
only registered steps, notebooks and kept analyses.

## Findings

### 1. What already covers part of this

| Piece | Where | What it gives | Gap |
|---|---|---|---|
| Scratch kernel | `mcp/cecelia_mcp/autonomous_server.py` L195 `run_scratch`, `mcp/cecelia_mcp/scratch.py`, `python/cecelia/scratch/kernel.py` | Python against the project, per session, timeout + interrupt + kill, writes to `<project>/scratch/<session>/` | Its PNGs are seen only by the agent (file tools) |
| Project view | `python/cecelia/cecelia_client.py` L98–212 (`ImageView`, `ProjectView`, `scratch_env`) | Cell tables, populations, channel names, `task_dir` | No pixel reader on `ImageView`; `meta()` carries `filepath(s)` (`_image_payload`, `api/src/routes/helpers.jl` L224) |
| Kept analysis | `promote_scratch` (L230), `mcp/cecelia_mcp/promote.py`, `app/src/tasks/kept_analysis.jl` L94 | A clean rerun into `analyses/<name>/<run>/` | Needs a rerun through `run_task` before anything shows |
| Kept analysis unit | `frontend/src/components/plots/KeptAnalysisView.vue`, `utils/keptAnalysis.ts` (PNG/SVG/JPG/GIF/WEBP, CSV/TSV), `GET /api/analyses/file` (`api/src/server.jl` L768) | Shows a run's figures (`<img>`) and tables on the Workbench | Reads `analyses/` only |
| The agent's add | `add_to_workbench` (`mcp/cecelia_mcp/server.py` L740) → `POST /api/workbench/add` (`api/src/routes/project.jl` L242) → `app/src/workbench_units.jl` | Create-only units, ✦ + `createdBy` (`author_stamp()`), live via `workbench:changed` | Only registered plots and the views in `WORKBENCH_BOARD_VIEWS` / `_SET_VIEWS` / `_OWN_VIEWS` |
| Send to board | `SummaryCanvas.vue` L404 `boardSnapshot` → `boardFromCanvas` | Keeps only views flagged `analysisBoard` | A view without the flag is already left off a board |
| Plot registry | `app/src/plotDefinitions/*.json`, `docs/PLOTS.md` → *Hosting* | Server-aggregated summaries through `POST /api/plot_data` | A spec names a measure, not agent rows |
| Renderer | `@observablehq/plot` ^0.6.19 (`frontend/package.json`), `plots/plot.ts` `buildPlotOptions` (L607), `PlotChart.vue` (SVG/PNG export L329) | One themed renderer with export | `buildPlotOptions` builds from `PlotDataResponse`, not from a mark list |
| Viewer marks | `api/src/marks_api.jl` (`/api/viewer/marks/*`, WS `viewer:mark`), MCP `mark_cells`, `mark_tracks`, `mark_freeform`, `select_on_plot` | Agent → viewer push, ephemeral, in memory | Ids and shapes only, no pixels |
| Viewer view | MCP `get_viewer_screenshot` / `set_viewer_view` | Camera, dims, channels | No level-0 visible region in the reply (the viewer store has `visibleRegion`, `stores/viewer.ts`) |
| Task preview | `preview/preview_worker.py`, `api/src/preview_api.jl`, `app/src/preview.jl`, `stores/taskPreview.ts`, `utils/taskPreview.ts` | Region crop, full-geometry sparse zarr (`_write_region_levels` L787, `zarr_utils.staged_store`), `/api/viewer/slab?labels=<vn>&preview=1` (`api/src/viewer_api.jl` L518), mask store `'preview'` that wins over the ticked mask (`composables/useVwOverlayLook.ts` L315), AF channel swap with a badge (`preview_af`) | Runs only `_BACKENDS` (L1640, 12 registered fun names); stores live under the image's `task_dir`; no per-request timeout seen in `send` (`app/src/preview.jl` L137) |
| Notebooks | `docs/NOTEBOOKS.md`, `create_notebook` | Pluto (Julia); the user runs the cells | The agent never sees output; Julia only |
| Figures | `docs/todo/FIGURES_PLAN.md` | Paper stills from the raw data with the viewer's overlays | A spec reads registered layers only |

### 2. Smallest extension for free-form plots

Two levels, both inside the existing renderer:

- **A file.** The agent already saves PNG/SVG to `SCRATCH` (matplotlib, seaborn, anything in the pixi
  env). A Workbench view that shows a scratch file is `KeptAnalysisView`'s job pointed at another folder.
  This is the whole of "show my own plot" for most cases, and needs no grammar.
- **A Plot spec.** A JSON file `*.plot.json`: `{marks: [{mark, data, options}], x, y, color, …}` where
  `data` names a CSV/JSON beside it, channels are column names, and transforms are named
  (`{"transform": "binX", "outputs": {"y": "count"}}`). This is Observable Plot with the function-valued
  parts taken out (accessors, custom transforms, function marks; see *Prior art*). It is validated against
  a JSON schema written for this subset, then interpreted into `Plot.plot` calls by a whitelist.
  It gets what a PNG cannot: the house look, theme, resize, SVG/PNG export from `PlotChart`'s helpers,
  and later linked brushing (rows carrying `imageUid` + `valueName` + `label`).

Vega-Lite is **not** worth adding next to Plot. `docs/PLOTS.md` L340 records why it was removed (jitter,
resize, the look) and those still hold; the one thing it has that Plot lacks, a published JSON schema,
we write for our subset in one file. ECharts the same: a second look to keep in step.

### 3. How a processing draft runs and reaches the viewer

- **Execution:** in the scratch kernel, as now. It already has the timeout (default 300 s), SIGINT then
  kill (`INTERRUPT_GRACE_S`), one call at a time, a per-session process, and the tripwire.
- **Data access:** a pixel accessor on the image, `cc.image(uid).pixels(value_name=None)` → the
  multiscale levels (`zarr_utils.open_as_zarr`), plus `labels(value_name)`. No new reader. `None` means
  the active version (`meta()["filepath"]`); a named version comes from `meta()["filepaths"]`. The
  layer's level geometry is taken from the version that was read: `show_layer` takes `source` (a
  value name), which a `pixels()`/`labels()` handle supplies itself. A bare ndarray with no `source`
  uses the active version, and the reply says which version it used, so a layer computed from a
  non-active version is not silently written with the active one's levels.
- **Region:** the agent passes level-0 bounds, or takes the user's view: `get_viewer_screenshot` gains a
  `region` field (the viewer store's `visibleRegion`, the same object the task preview posts). A few
  frames of `t` and one plane or a z range, as the agent chooses.
- **Transport:** `show_layer(image, array, bounds, kind="labels"|"image", name, source=None, channel=None)` in the
  kernel writes `SCRATCH/layers/<imageUid>/<kind>/<name>.ome.zarr` with the preview's writer (full-image geometry, only the
  region's chunks written, levels as the source; `_write_region_levels` moves from `preview_worker.py` into
  `zarr_utils` so both import it), then posts `POST /api/viewer/scratch-layer`. The backend broadcasts
  `viewer:scratchLayer`; the viewer keeps a bag keyed by image and kind (`imageUid → {labels?, image?}`, each `{name, updateId}`),
  not one ref like `previewLabels`, which a push on image B would overwrite for image A; same
  localStorage bridge. It fetches through the slab's existing store-flag pattern,
  `/api/viewer/slab?labels=<name>&scratch=<session>&imageUid=…` (the session id checked with `valid_uid`, the
  id check used for every uid joined onto a directory), with a `scratch_labels_store_path`
  resolver beside `preview_labels_store_path` and `live_labels_store_path` (labels), or the `preview_af`-style
  channel swap (image), both resolved to the scratch path on the server.
- **Errors:** a kernel exception comes back in the `run_scratch` reply, as now. A store the slab cannot
  read answers 409 like a swept preview, so the viewer draws nothing there instead of an error frame
  (built: the layer stays until the user closes it; *Built (S3)*).
- **Timeouts and cancel:** the kernel's own. The viewer side only reads finished stores
  (`staged_store` promotes on completion).
- **Memory:** the kernel is a separate process, so a blow-up costs the kernel (Linux OOM killer may still
  pick another process: unverified on these machines). `show_layer` refuses a block over a size cap
  before writing (decision 3).

### 4. Isolation on a local single-user install

Threat model: the agent is not hostile, but it is careless and fast. Agent code runs with the user's
OS rights, and the sessions that have `run_scratch` also have Bash (`AGENT_SCRATCH_PLAN.md` Decision 6),
so no process boundary stops intent.

- **A separate process protects:** the backend and the GUI from crashes, runaway loops and leaks in agent
  code; the user's session from a wedged kernel (kill and restart).
- **It does not protect:** files (the tripwire reports writes outside `scratch/`, it does not refuse),
  the network, reading anything the user can read, GPU memory.
- **New with this plan, the display side is a fence:** the server serves only files under
  `<project>/scratch/` (any session's, decision 2; real path checked, symlinks resolved, extension whitelist), and the
  browser never runs agent content: PNG/SVG go in `<img>` (an SVG there runs no script), a Plot spec is
  data interpreted by a whitelist (no `eval`, no function strings), and no agent HTML is rendered.
- **Not proposed:** containers, seccomp, a WASM Python. They cost the pixi env and GPU access and still
  leave Bash beside them.

### 5. Where drafts live, versions, cleanup

- `<project>/scratch/<session>/` as now; plots anywhere in it, layers under `layers/`.
- A plot unit is pinned to the file's content when it was added (`sha256`; not mtime, which a drive
  storing whole seconds would miss). A redraw under the
  same name is shown by adding it again, so no unit shows a figure it was not added for; with `replaces`
  (decision 8) the new unit takes the earlier one's panel, otherwise the earlier unit says it was
  redrawn. A layer is replaced in place (it refetches by `updateId`): the viewer has
  one scratch slot per image and kind, and nothing else points at it. No version history: the kernel's
  `_calls.jsonl` already records each call and its code.
- The existing sweep (30 days unwritten, `KEEP_DAYS`) deletes them. An export skips `scratch/`. A unit
  whose file is gone says so (Workbench Decision 9). A layer whose store is gone draws nothing until the user closes its chip (built, *Built (S3)*).
- Draft layers are not persisted beyond the viewer's localStorage bag, like previews.

### 6. Promotion

- **A plot** → `promote_scratch` to a kept analysis (built). Its figure, or its `*.plot.json` with its
  data, shows in `KeptAnalysisView` on a canvas, and goes to a board: the `analysis` view carries
  `analysisBoard` (decision 7, taken 2026-12-17), the board renders it through the same `InteractivePanel`
  host, and the board spec takes it (`BOARD_VIEWS["analysis"]`, a finished run by `name` + `run`). A
  registered plot definition stays a developer change.
- **A layer** → `promote_scratch(to = "module")`, designed in `AGENT_SCRATCH_PLAN.md` Decision 7, not
  built, parked in `docs/FUTURE.md` → *Promoting agent scratch to a notebook or a module* until "a user
  asks an agent for a step that writes into the project". A layer worth keeping is that trigger.
- Checks: the existing ones. The kept analysis passes GUI mode's write check and a clean rerun; a module
  must declare its output (`namespace` / `outputValueName` / `producesColumns`).

### 7. Out of scope, and what in the brief is overengineered

- **A second plot grammar** (Vega-Lite, ECharts): Finding 2.
- **A node-graph canvas** for processing chains (Vue Flow): chains already exist; a draft is one function.
- **Sandboxing agent code** beyond a process: Finding 4.
- **"Recorded inputs and parameters" as a separate record**: `_calls.jsonl` has the code; promotion
  records the rest.
- **A code editor in the GUI** for drafts.
- **Several scratch layers at once**: the viewer has one mask slot (`MULTI_MASK_PLAN.md`, parked).
  A scratch labels layer takes it, as a preview does.
- **Scratch views in figures, movies, boards, the methods report.**

### 8. Value without an agent

Little. A user writing their own Python today has custom modules (`docs/CUSTOM_MODULES.md`) and
notebooks (Julia). The plot and layer paths are reached from the kernel, which is an MCP tool. The one
piece with direct user value is S5 (sliders on a draft function), if built: the user moves the slider.

## Decisions (proposed 2026-12-14)

1. **Scratch output is shown, not kept.** A scratch plot or layer is visible in the GUI, marked ✦ and
   "scratch, not kept", and never counts as a result. Keeping is `promote_scratch`.
2. **Display only; execution stays in the scratch kernel.** No new runner for agent code in S1–S4.
3. **Plots: files first, then a Plot spec.** No second grammar. The spec is an Observable Plot subset
   checked against one JSON whitelist of marks, transforms and option keys, then interpreted (built as a
   whitelist file rather than a JSON Schema; *Built (S2)*).
4. **Layers: the preview's store shape and slab route.** Full-image-geometry sparse OME-Zarr in scratch,
   one writer shared with the preview worker, read by the existing slab reader through a third store
   flag (`scratch=`) beside `preview=1` and `live=1`.
5. **One scratch labels layer per image at a time**, in the mask slot. Rank: task preview, then a live run,
   then scratch, then the ticked mask (`maskName` in `useVwOverlayLook.ts` gains one term): a preview
   and a watched live run are the user's own actions, so an agent push never hides them. The scratch store is chosen by its own field, not by matching a
   value name (`maskStoreFor` matches names today), so a layer named `cells` cannot be confused with the
   `cells` segmentation. Stores are keyed by image and kind (`layers/<imageUid>/<kind>/<name>`), and so is the viewer's
   bag, so the same name on two images is two layers. A scratch image layer swaps one channel with a ✦ badge, like the AF preview.
6. **The server fences what it serves** (Finding 4); the kernel keeps the tripwire.
7. **Create-only, as every agent add:** the agent shows its own, and replaces only its own: its layers,
   and (since decision 8 was taken) a plot unit it added, through `replaces`; only the user closes.

### Existing decisions this revises

| Decision | Now | Revised to | Why |
|---|---|---|---|
| `AGENT_SCRATCH_PLAN.md` 5 | "Nothing in Cecelia reads `scratch/`" | Nothing that counts as a result reads `scratch/` (boards, figures, claims, methods report, chains). Canvas units and viewer layers may, marked ✦ and "not kept". | The risk it guarded was a number quoted from scratch as a result. A draft the user looks at and judges is the point of co-driving, and the label says it is not kept. |
| `WORKBENCH_PLAN.md` 5 | "Units are the existing components. No second implementation of a plot." | Units are existing components, plus one scratch view that shows an agent's file or Plot spec through the same renderer. | Without it the agent can show only what Cecelia has, which is the complaint. The renderer stays one (Plot); what is added is an authoring path. |
| `WORKBENCH_PLAN.md` 11 | "The agent's add is the one new path." | The agent's add and the scratch layer push. | A layer is not a canvas unit. |
| `AGENT_SCRATCH_PLAN.md` 6 | Tripwire, not a fence | Kept for the kernel. A fence is added on the serving side only. | Looseness for code; strictness for what the browser loads. |

**Checked and kept:** `WORKBENCH_PLAN.md` 4 (no live viewer on the canvas) does not block this. Layers
go to the pop-out viewer, which sits beside the canvas. Revisit only if a docked viewer is wanted
(decision 4). `WORKBENCH_PLAN.md` 3 (references only) holds: a scratch unit references a file.
Decision 12 (board = kept) holds: `boardFromCanvas` already leaves off views without `analysisBoard`.

## Rejected alternatives

- **Vega-Lite beside Plot.** Schema for free, but ~300 KB gz, the three walls in `docs/PLOTS.md` L340,
  and two looks to keep in step.
- **Agent code in the preview worker for every draft.** It is the backend's shared process (previews and
  stills); agent code there has no per-call timeout and no tripwire, and a loop blocks every preview until
  Stop kills the worker. Kept only for S5, behind a decision.
- **Pushing pixels over the WS** (the napari-era block path). The preview moved off it for one reader and
  one texture path (`preview_worker.py` header).
- **Running code inside the GUI process** (napari-mcp's `execute_code`): the opposite of Decision 2.
- **A new layer stack in the viewer.** `MULTI_MASK_PLAN.md` is parked on cost; one slot is enough for a draft.
- **A GUI code editor / Python notebooks**: the agent writes the code; Pluto is the notebook.

## Phases

Plots first: they need no viewer change and reuse a built view.

### S1. A scratch plot on a canvas (file)

- `add_to_workbench` gains view `"scratch"`: `{file}` (path under `scratch/`, from a `run_scratch` reply),
  optional `title`. PNG, SVG, JPG, CSV/TSV.
- Server: `"scratch"` in `WORKBENCH_OWN_VIEWS` with its validator; the fence is `path_inside`
  (`app/src/utils.jl`), which `kept_analysis_file` already uses, with an opt-in
  `resolve=true` (realpath on root and path, only when the path exists) used by the scratch routes
  only; its other callers stay lexical, since several check paths that may not exist yet; `GET /api/scratch/file` served like `/api/analyses/file`.
- Frontend: `ScratchFileView.vue` built from `KeptAnalysisView`'s pieces (`keptFileKind`, `previewTable`,
  `SelectionTable`), with a "scratch, not kept" line; registered in `interactiveViews.ts` with `workbench`,
  without `analysisBoard`.
- MCP: `add_to_workbench`'s docstring, `run_scratch`'s reply hint ("show it with add_to_workbench
  scratch"), `mcp/README.md`.
- Touchpoints: 9 files (`workbench_units.jl`, `kept_analysis.jl`, `server.jl`, `interactiveViews.ts`,
  `ScratchFileView.vue`, `server.py`, `autonomous_server.py`, `mcp/README.md`, `docs/CUSTOM_MODULES.md`
  or `docs/ANALYSIS.md` for the unit) + 2 tests (fence: `..`, symlink out, other session's file allowed or
  not per decision 2; validator).
- **Done when** an agent's matplotlib PNG and a CSV from `run_scratch` appear on set B's Workbench live,
  marked ✦ and "not kept"; Send to board leaves them off and the toast says so; a path outside `scratch/`
  or through a symlink is refused; after the sweep deletes the file the unit says it is gone.
  Built since: an earlier unit of a file redrawn under its name fails to load (a 404), and says
  "Redrawn or removed since it was added", for a figure and a table alike. Any other failed load shows
  the same line.

**Built (S1), and where it differs from the above:**

- Open decision 2 taken as the looser answer: a unit may show any session's scratch in the project.
  The fence is unchanged.
- The view is `workbench: true` plus a new `agentOnly` flag (`interactiveViews.ts`). That flag keeps it
  out of every + Plot picker, because the user has no file to pick. The plot guide still files it under
  the Workbench.
- The view's figure and table body is `ResultFileBody.vue`, shared with `KeptAnalysisView`. It was
  extracted from that view rather than copied.
- `GET /api/scratch/file` is sent with `Content-Security-Policy: sandbox`, `nosniff` and `no-store`.
  The agent's code wrote the file, and an SVG opened on its own must not run script in the app's origin.
- A unit is pinned to the file's content (`sha256`), and `GET /api/scratch/file` serves only that
  version. After a redraw the agent adds the file again, and the earlier unit says it was redrawn or
  removed. (Later: the add can name the earlier unit in `replaces`, which swaps it in place; open
  decision 8.)
- The hint is in the `run_scratch` reply (`show_it`, when the call wrote a figure or table), not only
  in its docstring.
- The kept-analysis route got the same fixes: the symlink fence (`kept_analysis_file`) and the sandbox
  headers.
- About 20 files, not 9: the shared body, the fence in `utils.jl`, a sketch, the plot guide and its
  snapshot, two inventories and the route list. Read the S2 and S3 counts with that in mind.

### S2. A Plot spec

- `*.plot.json` + its data file; a schema (`frontend/src/plots/scratchPlotSpec.schema.json`) and an
  interpreter (`plots/scratchPlot.ts`) with a mark and transform whitelist, rendered by a thin host on
  `PlotChart`'s export helpers. Row cap (decision 5); over it, the reply tells the agent to bin
  (`hexbin`, `density`, `binX`) or send a PNG.
- The kernel gains `show_plot(spec_or_figure, set, title)`, which saves into `SCRATCH` and calls the same
  route as S1, so one call shows a plot.
- `ScratchFileView` renders `.plot.json`; so does `KeptAnalysisView`, so a promoted plot keeps its look
  on a canvas.
- Touchpoints: ~8 files (schema, interpreter, the view, `KeptAnalysisView.vue`, `keptAnalysis.ts`,
  `cecelia_client.py` `scratch_env`, `run_scratch` docstring, `docs/PLOTS.md` section) + tests (schema
  rejects a function string; golden render of each whitelisted mark).
- **Done when** an agent's spec (a dot mark over a cell table, a binned histogram) renders in the house
  look, follows theme and resize, exports SVG/PNG, and a spec with a function or an unknown mark is
  refused with the reason before it is written.

**Built (S2), and where it differs from the above:**

- **Data inline, no sibling data file.** The spec carries `data: [rows]`, so S1's sha256 pin covers the
  numbers as well as the marks; a sibling file could change under a pinned spec.
- **`save_plot`, not `show_plot`.** The kernel gets `save_plot(spec, df, name)`, which checks the spec
  and writes `SCRATCH/<name>.plot.json`; the agent still shows it with `add_to_workbench`. A
  `show_plot` that posted units would be a write path from the agent's code around the MCP tool's
  approval.
- **A JSON whitelist, not a JSON Schema.** `plots/scratchPlotSpec.json` names the marks, transforms,
  reducers and option keys; `validateScratchPlot` (TS) and `plot_spec.validate` (Python) both read it
  and run the shared `scratchPlotSpec.cases.json`. A schema could not say "this transform needs
  outputs, that one takes none" as plainly, and nothing else would read it.
- **Open decision 5 taken: cap 20,000 rows, measured.** 20,000 dots drew in ~120 ms in the browser test
  (`scratchPlot.browser.test.ts`, which logs `ROW_CAP_TIMINGS` and fails over 2 s): one run, headless
  Chromium on the maintainer's Linux workstation, on synthetic rows rather than a real cell table (a
  dot's cost does not depend on its value). `tip: true` adds per-pointer work that was not measured.
  The over-cap reason tells the agent to bin (`binX`, `hexbin`, `density`) or save a PNG. Plus an 8 MB
  spec cap in `save_plot`.
- The whitelist ships in the release bundle (`release.yml` tar list, pinned in
  `scripts/bundle_required_paths.txt`): `save_plot` reads it from `frontend/src/plots/` on an install.
- A colour column gets the house palette only when its values are text or true/false; a numeric
  column keeps Plot's sequential ramp. `save_plot` refuses a list cell and an integer past 2^53 (the
  browser would round it) instead of writing them changed.
- The body is `ScratchPlotBody.vue` inside the shared `ResultFileBody`, so a kept analysis that writes
  a `.plot.json` draws it too (it ranks first among a run's files). Export PNG/SVG/CSV through the
  panel's export menu; a figure or table unit offers none, as before.
- The fence (`SCRATCH_SHOWN_EXT`) gains `.plot.json` by suffix; a bare `.json` is still refused.

### S3. A scratch labels layer in the viewer

- `ImageView.pixels()` / `.labels()`; `get_viewer_screenshot` adds `region`.
- `_write_region_levels` moves to `zarr_utils` (the preview worker imports it).
- Kernel `show_layer(..., kind="labels")`; `POST /api/viewer/scratch-layer` + `viewer:scratchLayer`
  broadcast (beside the marks routes); slab `scratch=` store flag and `scratch_labels_store_path` with the fence;
  `stores/viewer.ts` bag keyed by image and kind; mask store `'scratch'` ranked as Decision 5 in `useVwOverlayLook.ts` and
  `maskStoreFor`; query param in
  `volumeViewer.ts`; a ✦ chip with a close in "On the image".
- Touchpoints: ~11 files (`cecelia_client.py`, `zarr_utils.py`, `preview_worker.py`, `marks_api.jl` or a
  sibling, `server.jl`, `viewer_api.jl`, `stores/viewer.ts`, `stores/ws.ts`, `useVwOverlayLook.ts`,
  `volumeViewer.ts`, the On-the-image chip, the screenshot view in `server.py`) + tests (slab fence, including a session id `valid_uid` refuses; the
  moved writer's geometry test stays green; a browser test that the chip closes the layer).
- **Done when** the agent thresholds a channel with scikit-image over the user's visible region, the
  labels appear in the open viewer within a few seconds, outlined like a mask, marked ✦; a second
  `show_layer` under the same name replaces it; closing the chip restores the ticked mask; no file outside
  `scratch/` changed (tripwire reply empty); the same name shown on a second image leaves the first
  image's layer as it was; a running task preview or a watched live run on that image still wins.

**Built (S3), and where it differs from the above:**

- **Store paths come from the backend.** `GET /api/images/meta?taskDir=1` also answers `imagePaths`
  (value name → image store) and `labelPaths` (segmentation → mask store), resolved by `img_filepath` /
  `img_labels_path`, so `ImageView.pixels(value_name=None)` / `.labels(value_name)` never build a path.
  Both return `Levels`: the `open_as_zarr` level list plus `.axes`, `.path`, `.value_name`, `.kind`.
- **`show_layer` lives in `cecelia/scratch/layers.py`** (preset in `scratch_env`, like `save_plot`).
  `bounds` is `{axis: (lo, hi)}` in level-0 px or the screenshot's `region` as is (one plane, one
  timepoint; axes the image lacks dropped). A YX array for a one-plane region is accepted (length-1
  axes may be left out); ids are cast to uint32, and a float, a negative or an id past 2^32 is refused
  rather than changed. `source` is a value name or a `.pixels()` handle; the reply names the version
  used. Labels only: `kind="image"` is refused until S4.
- **The fence is in the package**: `Cecelia.scratch_layer_store` (`kept_analysis.jl`, beside
  `scratch_file`) checks the session and image uid (`valid_uid`), the kind and the name
  (`value_name_problem`) and that the store resolves inside `scratch/`; the slab's
  `scratch_labels_store_path` and the POST route both call it, so the route never announces a store
  the slab's fence would refuse. The slab can still answer 409 for one zoom level the store lacks
  (`label_level`), which the route does not check. The POST route is in `marks_api.jl` and keeps nothing.
- **A layer is drawn only over the version it was written on.** `show_layer` posts the value name whose
  geometry it used (`valueName`, checked by `value_name_problem`), the bag keeps it, and
  `scratchLayerForVersion` hides the layer while another version is on screen (its ids would land
  shifted on a padded version, and a deeper pyramid has levels the layer lacks). Its chip stays, with a
  warning naming the version to open.
- **Rank without name matching**: `maskSlotVn(preview, live, scratch, ticked)` picks the slot, and
  `maskStoreFor(…, scratchVn)` answers `'scratch'` only while nothing ranks above the layer, so a layer
  named `cells` never stands for the `cells` store or under a preview. The session reaches the slab as
  `scratch=<session>` through `maskStoreQuery`, on the flat, tile and brick paths. While a scratch
  layer is drawn the viewer treats it like a preview: no pick, no readout ids, no landscape `segCount`,
  no derived files, no population colours, and the header reads "· scratch".
- **A 409 does not drop the layer**: on the scratch path it can be one
  zoom level the store lacks or a store swap in flight, and only the user closes a layer (Decision 7).
  That fetch draws nothing; a swept store's chip stays until closed.
- **A fresh layer unhides a hidden mask**, as a fresh preview does: it is what the agent was asked to show.
  Only one drawn over the version on screen, and only when it arrives on its own timepoints and planes:
  a layer made on another version, or pushed while the view is off its span, leaves the hide alone, and
  scrubbing back onto the span does not undo a hide (the key moves on a push or on opening the layer's
  version, never on a t / z move). So a hide made off the span also hides the layer when the user
  scrubs onto it, until the next push: the user's last action on the slot wins.
- **A capture records no mask name for a scratch layer** (`maskIsScratch`), so a layer named like a
  segmentation is never logged as that segmentation.
- **Recording parity, deliberately not**: the layer is not a `ViewerDrawSpec` field, so movies and
  stills never draw it (a draft, not a result; *Out of scope*).
- **The chip is its own component**, `VwScratchLayerChip.vue` (✦, the name, a close), so a browser
  test can mount it without the overlay's network reads.
- **`get_viewer_screenshot` gains `region`**: the viewer store's `visibleRegion` when it is this
  image's (capped at `PREVIEW_REGION_MAX_SIDE` per side, as the task preview reads it).
- **Run end to end** on 2026-12-15 (with S4): a kernel `show_layer` on RFtn9f 7b1jqm, in a live
  backend and viewer, took the mask slot inside the written box, said "· scratch" in the header, and
  gave the slot back to the ticked mask on close and off its timepoints.

### S4. A scratch image layer

- `show_layer(..., kind="image", channel=N)` swaps channel N, as `preview_af` does, badge "✦ scratch".
- Touchpoints: ~4 files (slab branch, viewer bag, channel swap watch, kernel helper).
- **Done when** a denoised channel computed in scratch shows in place of its source with the badge, and
  clearing it brings the source back; a scratch labels layer on the same image, under the same name, stays shown throughout.

**Built (S4), and where it differs from the above:**

- **The store is the AF preview's shape.** `show_layer(..., kind="image", channel=…)` writes one
  channel-less store (the image's axes without C, its levels) at
  `SCRATCH/layers/<imageUid>/image/<name>.ome.zarr` with `write_region_levels(..., 'image')`, in the
  **source image's dtype**, as `_stage_af_image_store` does: the viewer's texture and shape guard read
  the source's bytes per voxel, so float32 is not written. Values are cast only when none changes; a
  fraction, a negative into an unsigned type, a value past the range or a NaN is refused with the
  `np.clip(np.rint(a), lo, hi).astype(…)` line to fit it. `channel` is an index or a channel name
  (`im.channel_names`, any case; a name on two channels is refused, the CHANNEL_NAMES_PLAN rule),
  required for an image, refused for labels.
- **Drawn only on the timepoints and planes written.** The POST carries `t` / `z` (`[lo, hi)`, level 0)
  and the frame keeps them. The image layer's channel is read from the layer only for a fetched
  timepoint inside `t` (`scratchImageFor(c, tp)`), so a prefetched frame comes from the store that holds
  it and a scrub or a looping movie across the span does not reallocate (from the code; not timed); the planes shown must meet `z`
  (`scratchLayerOnZ`), and moving them across it reallocates. The labels layer takes the mask slot while
  the timepoint shown is inside `t` and the planes shown meet `z` (`scratchLayerOnView`); the renderer
  holds one mask source, so crossing the span refetches the mask (not the channels). Elsewhere the
  source channel and the ticked mask are drawn, and the row's tooltip says where the layer is ("drawn at
  t 0, z 6 only"). Seen live: a layer written on one frame of a 180-frame movie had blacked the channel
  on the other 179. **Unwritten voxels still read 0** where the layer is drawn (the store is sparse at
  full-image geometry, as the AF preview's): outside the written XY box, and on the unwritten planes of
  a z window, MIP or 3D view that meets `z`. Drawing the source there would need the swap per voxel in
  the shader, not per channel request.
- **Slab flag `scratch=<session>&scratchImage=<name>`** (no `labels`), not `scratchLayer=…&sourceChannel=N`:
  the store is per layer, not per channel, so the server needs no channel; `c` stays the source channel
  and is a no-op on the channel-less store, as with `preview_af`. The slab resolver is now one
  `scratch_layer_store_path(project, image, session, kind, name)` (was `scratch_labels_store_path`);
  a missing store is 409 (the AF preview's is 404).
- **The POST takes `channel` as an Int ≥ 0** (the kernel resolves a name first) and broadcasts it; a
  labels layer with a channel is refused. The frame parser drops an image frame naming no channel.
- **Rank:** `scratchImageChannel(layer, version, previewedChannels)` — drawn only over the version it was
  written on, and not on a channel an AF / smoothing preview covers (a preview is the user's own
  action), whether or not that preview is suspended for an A/B.
- **Viewer:** the flat and tile paths swap that channel's request (a run of its own in `channelRuns`,
  like an AF channel); the brick path does not, as it does not for the AF preview. While the Brick
  renderer draws, the channel card drops the badge and the layer's row in "On the image" carries a ⚠
  ("Not drawn with the Brick renderer: select Flat in Advanced to see it"), so the card never claims a
  swap the canvas does not show. The swap state is
  part of `tileSourceId`, so tiles decoded before a push, a close or a move of the planes shown across
  `z` are dropped, and a change of it reallocates (a move of t does not: each tile is fetched for its t). The badge is a non-clickable "✦ scratch" on the channel card (no A/B toggle: closing the
  layer is the compare); "On the image" lists one ✦ row per kind, the image row naming its channel,
  each with its own close.
- **Recording parity, deliberately not**, as for labels: not a `ViewerDrawSpec` field.
- **Run end to end** on 2026-12-15, beside a labels layer: the swap drew inside the box, the card
  carried "✦ scratch", Brick dropped the badge and warned on the row, Flat brought it back, each close
  restored its source. That run found the blacking above; re-run on the per-timepoint build, the source
  channel and the ticked mask came back at t 5 and the layer at t 0 again.

### S5 (decision first). Sliders on a draft function

- The agent writes `SCRATCH/fns/<name>.py` with `def run(crop, **params)` and a parameter header (Fiji
  `#@`-style comments or `Annotated` hints, magicgui's idea); the header maps to the task param schema (`ParamDef`, `frontend/src/tasks/types.ts`) and the GUI
  shows it with `ParamRenderer.vue`, the renderer task params already use, not a second one; a change runs
  it over the visible region through a `scratch` backend in the preview worker, into S3's store.
- On hold (decision 1, taken: stop at S4). The cost is agent code in the backend's shared worker with no
  per-request timeout (needs one, or a child process per request).
- **Done when** (if taken) the user drags a threshold slider and the layer updates without the agent, and
  a `while True` in the function is stopped by Stop without losing stills.

## Prior art

Checked 2026-12-14 (GitHub API for licences and dates, bundlephobia for sizes). All are permissive
(MIT, BSD-3, ISC, Apache-2.0), so GPL-3+ compatible; none is non-commercial.

### Viewers

| Item | What it does | Verdict |
|---|---|---|
| napari `add_image` / `add_labels`, `layer.data =`, `Layer.refresh()` (BSD-3, [source](https://github.com/napari/napari/blob/main/src/napari/layers/base/base.py)) | Code adds a layer, reassigns to update | **adapt**: `show_layer` replaces by name |
| [napari-mcp](https://github.com/royerlab/napari-mcp) (BSD-3, [API](https://royerlab.github.io/napari-mcp/api/reference)) | `execute_code` in the viewer's interpreter, namespace kept; `add_layer(data_var=…)` turns a variable into a layer; no sandbox, unauthenticated loopback bridge | **adapt** the run-then-promote-a-variable handoff; **skip** running code in the GUI process |
| [magicgui](https://pyapp-kit.github.io/magicgui/) (MIT) | Widgets from type hints, `Annotated` options, `auto_call` | **adapt** for S5: the header maps to `ParamDef`, rendered by `ParamRenderer.vue` |
| [napari `thread_worker`](https://napari.org/stable/guides/threading.html) | Generator worker; quit honoured only at a `yield` | **skip**: the kernel's interrupt-then-kill already stops code that never yields |
| [npe2](https://napari.org/stable/plugins/building_a_plugin/first_plugin.html) (BSD-3) | Manifest maps a command to `module:function`; widgets autogenerated | **adapt**: the same shape as `promote_scratch` writing a module triple |
| napari lazy dask / multiscale | Computes the slice on screen | **skip**: our slab reader already reads by level and region (napari detail unverified) |
| [Fiji script parameters](https://imagej.net/scripting/parameters), [scripts folder](https://imagej.net/scripting/) | `#@` headers make a dialog and run headless; a file in `scripts/` becomes a menu command | **copy** the header idea for S5; folder-as-plugin is what custom modules already are |
| [vizarr](https://github.com/hms-dbmi/vizarr), [Viv](https://github.com/hms-dbmi/viv) (MIT) | `viewer.add_image(store)`; the client fetches chunks | **adapt**: push a store reference, not pixels (S3) |
| [Neuroglancer](https://github.com/google/neuroglancer) (Apache-2.0, [LocalVolume](https://github.com/google/neuroglancer/blob/master/python/neuroglancer/local_volume.py)) | An array-like computed per chunk on request; loopback server with a secret key; `viewer.txn()` | **adapt** later: a lazy per-chunk source would let a layer cover the whole image without computing it all; not in S3, where the agent computes a region |

How each part is handled: layers are added by name and replaced (napari, vizarr); large images are read
by level and region (all four); parameters come from a signature (magicgui, Fiji); slow steps run in a
worker that is cancellable at a yield (napari) or killed (ours); code runs in the GUI process in napari
and napari-mcp, in a separate kernel in ours; a snippet becomes a plugin by a manifest (npe2) or a folder
(Fiji), as `promote_scratch` writes a module.

### Plotting

| Item | Schema-checked data? | Large tables | Linked selection, export | Vue fit, size, upkeep, licence | Verdict |
|---|---|---|---|---|---|
| Current: Observable Plot ([repo](https://github.com/observablehq/plot), ISC, 0.6.19, 2026-11) | No official schema; options are mostly JSON, functions needed for accessors, custom transforms, function marks ([marks](https://github.com/observablehq/plot/blob/main/docs/features/marks.md)) | SVG; summaries only (`docs/PLOTS.md`); dot clouds use our 2D canvas | Our point brushing (`plots/plot.ts`, `pointIds`); SVG/PNG export built | Already shipped; ~127 KB gz | **reuse directly** with our own subset schema (S2) |
| [Vega-Lite](https://github.com/vega/vega-lite) (BSD-3, 6.5.0, 2026-10) | Yes, [JSON schema](https://vega.github.io/schema/vega-lite/v6.json) | Altair caps inline data at 5k rows; VegaFusion pre-aggregates ([large data](https://altair-viz.github.io/user_guide/large_datasets.html)) | Selection params; vega-embed export | ~300 KB gz; removed once (`docs/PLOTS.md` L340) | **skip** the runtime; **copy** the idea of a schema |
| [ECharts](https://github.com/apache/echarts) + vue-echarts (Apache-2.0 / MIT, active) | Option object mostly JSON | `large`, progressive, LTTB sampling; echarts-gl | Brush component; export | ~368 KB gz full, tree-shakable | **skip**: a second look |
| [Mosaic / vgplot](https://github.com/uwdata/mosaic) (BSD-3, 0.35, 2026-11) | Yes: JSON/YAML spec with a [schema](https://idl.uw.edu/mosaic/spec/), rendered by Observable Plot | Pushes aggregation to DuckDB | Linked params `$name` across views | Needs DuckDB-WASM or a server connector | **copy** the spec shape for S2 (marks + named data + `$param`); **skip** the runtime |
| [marimo](https://github.com/marimo-team/marimo) (Apache-2.0) | — | — | UI element changes rerun dependent cells; `mo.ui.form` holds until submit ([docs](https://docs.marimo.io/guides/interactivity/)) | — | **copy** for S5: declared params, a submit gate for costly reruns |
| Vue Flow: [`@vue-flow/core` archived 2026-11-17](https://github.com/bcakmakoglu/vue-flow), successor [`@xyflow/vue`](https://github.com/xyflow/xyflow) (MIT) | — | — | — | ~74 KB gz | **skip**: no node graph in scope; if one is ever wanted, `@xyflow/vue`, not the archived package |

## Decisions for the maintainer (all taken 2026-12-17)

1. **Sliders (S5).** Build it, accepting agent code in the backend's preview worker (with a new
   per-request timeout or a child process per request), or stop at S4, where the agent re-runs on your ask?
   *Taken 2026-12-17 (parked session, Claude's recommendation): stop at S4, S5 on hold. Its cost is agent
   code in the shared preview worker; build it only when a real co-driving session shows the re-run-on-ask
   loop is the friction.*
2. **Which session's scratch a unit may show.** Only the session that adds it, or any session's scratch in
   the project (a later session can show an earlier one's figure)? The fence is the same either way.
   *Taken for S1: any session, the looser answer. Revisit if a unit should show only its own session's files.*
3. **Layer size cap.** Refuse a scratch layer block over a size (a proposed 1 GiB, not measured), or
   no cap and rely on the kernel being separate?
   *Taken for S3: the proposed 1 GiB cap on the block, not measured (`layers.MAX_LAYER_BYTES`).*
4. **Workbench Decision 4.** Keep layers in the pop-out viewer (this plan), or do you want a viewer docked
   on the canvas?
   *Taken 2026-12-17 (parked session, Claude's recommendation): the pop-out viewer, no docked viewer. A
   second viewer on the canvas duplicates the one the layers already reach; revisit only if the pop-out is
   shown to be the friction.*
5. **Plot spec row cap.** Where Plot's SVG gets slow with dots was not measured here; S2 measures it on a
   real cell table and sets the cap from that.
   *Taken for S2: 20,000 rows (20,000 dots draw in ~120 ms; *Built (S2)*).*
6. **Module promotion.** Does a scratch layer you want kept count as the `docs/FUTURE.md` trigger for
   `promote_scratch(to = "module")`, so it is built after S3?
   *Taken 2026-12-17 (parked session, Claude's recommendation): no, not yet. The trigger stays in
   `docs/FUTURE.md`: it fires on a real ask to keep a scratch layer, not on S3 being built.*
7. **Kept analyses on boards.** Flag the `analysis` view `analysisBoard` so a promoted plot can go to a
   board (the board then needs to render it), or keep boards to registered plots?
   *Taken and built 2026-12-17 (parked session, Claude's recommendation): flagged. The board renders it
   through `InteractivePanel` like `figure`; `add_analysis_board` and the Workbench's `analysis` unit take
   `{name, run, file?}` through one check (`kept_run_slot_state`): a finished run, and a figure, table or
   plot spec it wrote (the files the view opens; a record without a file list skips the second part). A kept run is a result, so
   Decision 12 (board = kept) holds; scratch units stay off.*
8. **The agent replacing its own unit.** As built, a redraw is a new unit and the earlier one says it
   was redrawn, so an agent that redraws five times leaves four stale units for you to close. Let
   `add_to_workbench` take `replaces: <unit id>` for a unit the agent added, with the browser swapping
   that panel's state in place if it is still open (the server cannot see the layout, so "still open"
   is the browser's check), as an exception to Workbench create-only? Or keep create-only? Building
   it needs each placed panel to carry its unit id: today `unitPanelState` drops it and the placed ids
   are a flat list (`PLACED_KEY`), with no link to a panel.
   *Taken 2026-12-16 (parked session, Claude's recommendation; the maintainer's ask for co-driving to be
   loose): `replaces`, built with WORKBENCH_PLAN step 1 (`add_to_canvas`). A redraw left beside its
   predecessor is clutter on every iteration.*

## Not verified

- No per-request timeout in the preview worker path: read `send` (`app/src/preview.jl` L137) only.
- napari's lazy multiscale details, Viv props and vizarr labels support (from the prior-art pass, marked
  unverified there).
- The OOM behaviour of a large kernel on the maintainer's and the lab box.
