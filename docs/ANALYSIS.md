# Analysis board

The **Analysis board** (`/analysis`, `modules/AnalysisModule.vue`) is a free-form, multi-tab surface
for composing plots from **every** module page onto one page — across images, segmentations and
populations — for figure assembly and export. It is **read-only for the data model**: it visualises
existing populations, gates, clusters and measures; it never mutates gate/population definitions
(`memory: analysis_canvas_readonly`). Gate *drawing* stays on the gating page.

Parked design + phase history: `docs/todo/ANALYSIS_CANVAS_PLAN.md`. Plot conventions: `docs/PLOTS.md`.
The generic plot-integration contract (how a plot appears on this board without per-plot wiring):
`docs/UI.md` → *Generic plot-integration interface*.

## Model — tabs, layout, slots

A board is one **tab**; a project has many. Three stores, each keyed per project/tab, keep the concerns
separate:

| Store | Owns | Key |
|---|---|---|
| `stores/analysisTabs.ts` | the tab **list** + names + active tab | group `analysis:${projectUid}` |
| `stores/analysisLayout.ts` | each tab's **grid layout** (plate template, slot spans, per-slot content + `shared` bag) | in memory `analysis:${projectUid}:tab:${id}`; **on disk PROJECT-RELATIVE** `tab:${id}` |
| `stores/canvasPanels.ts` | reused only for the summary/interactive **panel machinery** under the same tab canvas key | `${groupKey}:tab:${id}` |

All three are **in-memory** (survive navigation, not a full reload) and cleared on project open/close
(`stores/project.ts`). Durable persistence is with the project: the whole board set (tabs + layouts) is
**autosaved** (debounced, dirty-tracked) to `{proj}/…/settings/analysisBoards.json` — `stores/analysisLayout.ts`
watches the layouts + tab list and POSTs `/api/projects/boards` (`api_projects_boards`), mirroring the
module-canvas autosave. There is **no manual save button** (removed): everything else already persists
on edit via its own routes, and `lastOpenedAt` is stamped on open. Restored on open from the payload's
`boards`. **Backend restart** is needed the first time these routes are active (`api/` is not
Revise-tracked; see `CLAUDE.md`).

**Claude can ADD a board.** The MCP observer's `add_analysis_board` posts a semantic spec
— which plots, which populations, in what order — to `POST /api/boards/add`, and the server expands it
into a `LayoutEntry` and validates it against the project (`app/src/analysis_board_spec.jl`). Add-only:
it cannot modify, rename, reorder or delete a board, so an authored board lands beside the user's own
and is one click to remove. The in-app *"What can Claude do here?"* dialog
(`frontend/src/lib/claudeOverview.ts`) states both halves — the capability and the add-only limit —
and is where a user checks before letting Claude near their Analysis page. See
`docs/ai-assist/OBSERVER.md` and `docs/todo/MCP_BOARD_AUTHORING_PLAN.md`.

A `plot` is a summary spec id **or a board VIEW key** — the interactive views and cluster panels the
board hosts (`BOARD_VIEWS` in the expander: `gatingStrategy`, `trackPaths`, `trackDiagnostics`, `popPositions`,
`hmmStateCards`, `motifCards`, `figure` (a rendered figure by file `name`), `analysis` (a finished kept analysis run by `name` + `run`, optional `file` it wrote; `kept_run_slot_state`), and the clustering plots `clusterMap` (was `umap`), `heatmap`, `hmmStates`,
`hmmTransitions`, `cellCards`), each with its own few fields, stored as `{kind: "interactive", ref,
state}`. Clustering views name their run (`suffix` + `popType` clust/trackclust), which becomes the
board's `shared.clustPopType`/`clustSuffix` — one run per board, so a second suffix is refused rather
than silently drawing the first. The views a spec cannot fill (viewer screenshots, flow-model views)
are refused with the reason. `interactiveViews.test.ts` pins that the expander's two tables name every
board-flagged key of both registries, so a new board view cannot be silently unauthorable. A summary
spec on the legacy single `dataSource.popType` (`segmentation_qc`) offers that one family, as
`popTypeOptions` reads it — the expander used to refuse every population for it.

Two rules the expander enforces, both from one authored board that rendered completely blank:

- **`popType` is DERIVED, and an explicit one must REACH the populations named.** The popType is half
  of every `tkey`. The panel fetches its list from `/api/plots/populations` with that popType, which the
  route expands via `plot_pop_types(popType, granularity)` — a track plot unions `[popType, "track"]`,
  a cell plot is just `[popType]` — and tags each population with the family it was found under; the
  frontend builds every tkey from that tag. A tkey outside the expansion is one the picker never
  offers: it matches nothing, the panel renders empty, and nothing errors.

  `popType: "track"` on `T/qc/_tracked` did exactly that. `plot_pop_types("track","track") == ["track"]`,
  track-family pops are gates drawn on per-track measures (`{vn}__tracks.json`), and that project has
  none — zero populations, four blank plots. A membership check would NOT have caught it: `track` is in
  `track_measures`' offered popTypes. So the expander checks reachability against
  `board_spec_populations` (the same enumeration the picker uses), derives the popType when it is
  omitted — walking past the spec's default when needed, so a `trackclust` cluster board still
  authors — and refuses one that cannot reach the named pops. A population can be listed under more
  than one family: a gate is `flow` everywhere and also `live` on a **tracked** segmentation (live
  reads the flow map per track, so it has no data without tracks). Each slot tags it with the first
  family its own popType reaches — `flow::` on a cell plot, `live::` on a track plot — and `live` on an
  untracked segmentation is refused (#2945: it was written, and failed with `column "pop" not found`).
- **Board names are stored as they will render** (`board_display_name`): stripped, HTML entities
  decoded. Vue escapes text, so a stored `&amp;` displays as `&amp;` on a tab the authoring tool
  cannot rename. Repaired rather than rejected — the intent is unambiguous.

**`compareBy` is what makes an authored board a FIGURE.** It sets `shared.compareMode` (+
`compareAttr`/`compareAttr2`) — board-level, because `useSummaryData` destructures those out of the
shared bag, so one comparison governs every panel. `"per_image"`, `"summarised"`, or an image
**attribute name** (`"Mouse"`, or `"Treatment,Mouse"` to combine two) which groups images sharing that
value into one series. Attribute names are validated against the project's own images, because one
nothing carries silently falls back to per-image — the wrong figure, drawn without complaint.

Omitting it leaves the app's single-image default, which is how the first board authored for a
4-mouse experiment came out comparing images and could not answer the question it was built for.

> `scopeModes` in a plot spec does **not** gate this, and should not be read as if it did. It is
> declarative: nothing in the frontend or the API consumes it (its only reference is the optional field
> in `plots/types.ts`, typed `('per_image'|'summarised')[]` — it does not even admit `by_attr`).
> Grouping is applied generically by `api_plot_data`, which builds `attr_map` from `im.attr` for
> whatever plot asked. Reading `scopeModes` as a capability list is what produced the claim that only
> `population_summary`/`spatial_cell_properties` could group by attribute; `track_measures` groups by
> Mouse perfectly well.

**The document has ONE reader/writer** — `app/src/analysis_boards.jl` (`read_boards_doc` /
`normalise_boards` / `write_boards_doc`), used by the autosave route, the project-open payload and
`board_summaries` alike. The last time this file had two parsers they disagreed about its shape and
`get_analysis_lineage` reported no boards on every project that had them. Its shape:

```
{version, tabs: [{id, name}], activeId, nextId, layouts: {"tab:<id>": …}}   ← written
{tabs: {tabs: […], activeId, nextId}, layouts: {…}}                        ← legacy, still read
```

Both are read; only the flat one is written, so a document converts the next time it is saved (no
migration step — real projects have boards on disk and `.ccbundle` exports carry the file).

**`version` is optimistic concurrency**, not artefact history. The autosave is a debounced overwrite of
the whole document, so two browser tabs open on one project used to clobber each other with no error.
Each write echoes the version it last read; a stale write is rejected 409, and the client reloads via
`GET /api/projects/boards` rather than retrying — the file is one blob, so re-sending our copy would
just move the clobber one step later and lose the *other* tab's boards instead. The debounced edit that
lost the race is dropped, with a warning in the log. A successful write broadcasts `boards:changed`
(`projectUid`, `version`, `clientId`) so other clients converge; the writer ignores its own echo by
**`clientId`, not version** (`frontend/src/utils/boardDoc.ts`) — the route broadcasts before it returns,
so a writer still holds the pre-write version when its own frame arrives, and a version test made every
autosave reload and re-render the board it had just saved. A frame with no `clientId` is a non-browser
writer (the MCP add route) and IS honoured. The reload goes through the existing `_restoring` suppression.

**Layout keys are stored project-RELATIVE** (`tab:<id>`, no uid) via `frontend/src/utils/boardKeys.ts`
— `serialize` strips the `analysis:<uid>:` prefix on save, `load(groupKey, …)` re-applies the *current*
uid (tolerating a legacy baked-in old-uid key). So a project's boards survive a uid change (import-as-
copy / rename) instead of orphaning — the project-identity invariant in `docs/OBJECTMODEL.md`.

**Image-strip frames are sidecar files, not inline.** A captured napari screenshot is written to
`{proj}/…/settings/board-assets/<id>.png` and the cell keeps only `{assetId, snapshot, imageUid}` — so
`analysisBoards.json` stays small (essential now that it autosaves). The `<img>` loads via
`GET /api/board-assets?projectUid&assetId` (served `image/png`); legacy boards with inline base64 are
migrated to sidecars on load. See `docs/todo/ANIMATION_PLAN.md`.

Each tab renders through `components/canvas/LayoutCanvas.vue`: a **comic-plate** grid (templates in
`plots/layoutTemplates.ts` — header banners, splits, hero+N) whose slots each hold one plot. A slot's
content is `{ kind, ref, state }`; the `⚙` popover tunes cols/rows/row-height. `TabbedCanvas.vue` wraps
it with the tab bar + the single Export menu (download icon). Each tab has a **duplicate** action (`pi-copy`):
`analysisTabs.addTab('… copy')` + `analysisLayout.duplicateEntry` deep-clones the source board's whole
layout (plots + their state + shared view-state); sidecar assets (filmstrip/image PNGs) are re-copied
to fresh ids via `/api/board-assets/copy` so the two boards are independent (deleting a frame in one
can't orphan the other). Autosave persists the new board — no backend board change.

**Undo** (Layout row buttons, Ctrl+Z / Ctrl+Shift+Z) covers the ARRANGEMENT: template, cols/rows, adding,
removing and swapping plots. Not a plot's settings: a step holds references to the slot contents, so a
plot that comes back has whatever was set in it since. The store records, not the callers, so every way
to rearrange is covered. A cols/rows drag is one step, computed from the board as it was at the start, so
passing through one column empties nothing. History is per board and per session; closing the tab,
reloading the boards or changing project drops it. A change that walks a board's plots for a renamed
population walks `contentsAndHistory`, or the undone plot returns naming the old one.

**Clear selection · N** in the tab bar (`LinkedSelectionClear.vue`) drops the dots picked on the plots; so
does Esc. A tab switch keeps them, leaving the page doesn't.

### A4 sheet lock + plates

The board box is **locked to an A4 sheet** by default so it is WYSIWYG with the exported page — no more
"the board fills the width, so the plates are too wide". Per-tab `sheet` (`analysisLayout` entry):
`a4-portrait` (default; **undefined reads as portrait** so old boards get the fix) · `a4-landscape` · `free`.
In an A4 mode the grid's on-screen **width is derived from its height × the page aspect**
(`A4_PORTRAIT_ASPECT`/`A4_LANDSCAPE_ASPECT` in `layoutTemplates.ts`) and it centres in the free space
(`.lc-canvas-wrap`); `free` keeps the old flex-fill. Because the on-screen aspect is now exact,
`capturePage`'s measured aspect drives the correct PDF orientation.

Plates carry an `orient` tag (`portrait`/`landscape`/`any`); the **Plates** picker shows only those
matching the current sheet. A **custom plate builder** (`components/canvas/PlateBuilder.vue`, "Custom…"
button) lets you set N×M then **drag cells to merge** into varied-size panels (click a merge to split);
its span math is the pure, unit-tested `utils/plateBuilder.ts` and it emits a `LayoutTemplate` that
`applyTemplate` adopts (preserving slot contents by index).

## Plot families — one registry-driven mechanism

Slots are filled from the **same registries the module pages use** — there is one way to host a plot,
not one per surface (`docs/UI.md`). The `+ Plot` picker groups them:

- **Summary** (server-aggregated, Observable Plot): the plot-spec registry (`GET /api/plots/definitions`),
  rendered by one `SummaryPanel` → `PlotChart`. Identical to `SummaryCanvas` (behaviour/summary pages).
- **Interactive** (WebGL/self-contained): `components/canvas/interactiveViews.ts` (`INTERACTIVE_VIEWS`),
  hosted by the generic `InteractivePanel`. Members: **cluster map** (`ClusterMapView`: the UMAP, or for a track run its two named diffusion axes, picked in the panel's options as *Layout*; diffusion axes show asinh-*Spread* by default, *Axis scale* → *Linear* for the raw scale), **gating strategy**
  (`GatingStrategyView`), **image/strip** (`ImageStripView`), **flow metrics** (`FlowMetricsView`),
  **training convergence** (`FlowTrainingView`), **model probability** (`FlowProbabilityView`),
  **tracks** (`TrackPathsView` — paths / star / rose) and **track diagnostics** (`TrackDiagnosticsView`
  — the celltrackR QC battery; both in [`docs/TRACKING.md`](TRACKING.md)). Surface
  flags `clusterPage` / `opticalFlowPage` / `analysisBoard`, plus `category` + `sketch` (where the
  `+ Plot…` picker files it and what it draws — `docs/PLOTS.md` → *The `+ Plot…` picker*) and `rail` (see below).
- **Cluster panels** (summary-family, wrap `CanvasPanel`): `modules/cluster/clusterPanels.ts`
  (`CLUSTER_PANELS`) — **heatmap**, **HMM states**, **HMM transitions**. Flags `analysisBoard` /
  `trackOnly` / `needsCols` / `rail` / `category` / `sketch`, plus a `props(ctx)` mapper. Rendered generically via `<component :is v-bind>`.

Adding a plot to the board = write the component to the contract + one registry line + tick the flag.
No `LayoutCanvas` change.

**An unflagged entry is legitimate — a flagged one that no host reads is not.** `trackCorrection` is
registered with no surface flag at all: it is hosted only by the Track canvas's own "+ Correct" button,
because it MUTATES and this board is read-only. That is different from the `flowMetrics` failure below,
where a flag was set and silently went nowhere. The registry entry still earns its place — it is what
`InteractivePanel` resolves to give any view the panel chrome.

**A host must not name a view key.** The board's picker comes from `boardViews()` (and a module page's
picker from `pageViews(flag)`); `LayoutCanvas` mentions no view id at all, and
`interactiveViews.test.ts` fails if one reappears. This is not tidiness: the board used to filter a
hardcoded key list, so `flowMetrics` could set `analysisBoard: true`, pass review, and simply never
appear — a flag wired to nothing fails silently, which is the worst kind.

### The rail — the plot says which manager it needs

The right-hand rail follows the **active slot**, and *which* manager it shows comes from that plot's
registry `rail` (`canvasManager.ts` → `RailKind`), never a branch in `LayoutCanvas`:

| `rail` | rail shows | who declares it |
|---|---|---|
| `'pops'` (default) | `SeriesPicker` — the summary population/series list | every summary spec; the two track plots; any view that doesn't say otherwise |
| `'clusterPops'` | `PopulationManager`, read-only, on the board's one clustering run | `clusterMap` + every `CLUSTER_PANELS` entry |
| `'flowModels'` | `FlowModelVault`, docked | `flowTraining`, `flowProbability` |
| `'none'` | `SeriesPicker` with the list suppressed — the styling block + scope footer only | `gatingStrategy`, `filmstrip`, `flowMetrics` |

**An INTERACTIVE plot on the `'pops'` rail declares its population FAMILIES.** The rail lists the
*active* plot's family, resolved from a summary slot's spec — so an interactive slot with nothing to
resolve from would have listed whichever family `specs[0]` happens to carry, i.e. populations the plot
cannot draw. Such a view therefore carries `popTypes` on its registry entry (the same shape a spec's
`dataSource.popTypes` has, read by the same `plots/popTypes.ts` functions), the host passes it through
`popTypeSpecFor` as `useSummaryData`'s `activeFamily`, and the plot renders the family picker itself —
one control, on the plot, exactly as a multi-family summary spec does. Today: the two track plots
(`live` / `track` / `trackclust`).

**And it receives the board's COMPARISON, not just its images.** `ctxFor` hands a `'pops'` slot the same
four things a `SummaryPanel` gets: `series` (the rail's selection), `compareMode`, `groupAttr` and
`poolGroups`. A view is free to ignore them; what it must not do is invent a second compare control of its
own. It does NOT get `popColors` — the two track plots name a group with a facet title rather than a
colour, so passing the map would be a prop wired to nothing (the same failure mode as a dead surface
flag). What the track plots do with the four: `docs/TRACKING.md` → *Both track plots compare like every
other plot on the board*.

**A slot with no `vis` falls back to `DEFAULT_VIS`, never `defaultVis()`.** The factory mints a new bag
per call, so a template-side `?? defaultVis()` gives every panel a "new" vis on every board render — the
chart rebuilds, reports its auto-overrides back up, the board stores the readout and renders again
("Maximum recursive updates exceeded"). Slots lack a `vis` exactly when something other than the GUI
wrote them (`add_analysis_board` omits the bag on purpose — `app/src/analysis_board_spec.jl`), so the
loop hit Claude-authored boards only. Use the shared frozen `DEFAULT_VIS` wherever the fallback is READ;
keep `defaultVis()` where a panel needs its own bag to write into.

The general rule: **anything a canvas derives for a panel DURING RENDER must keep its identity while its
inputs are unchanged.** The panel's series list is the other instance — `seriesMemo` (`plots/series.ts`)
holds one entry per panel, keyed by the selection it parsed.

`'none'` keeps the panel rather than hiding it because the rail carries two independent things: the
selection list *and* the shared `PlotOptions` styling + scope footer, which a self-contained plot may
still use (`GatingStrategyView` reads `vis.fontSize`).

The host holds the pick in the board's `shared` bag (`flowModel`, beside `clustHl`/`clustSuffix`) under
the same global/local scope as everything else, and merges it into the slot context — so a flow plot
gets its model through the standard bag on the board exactly as it does on the flow module page, with
no board-specific branch of its own.

This is the same rule as the picker, and for the same reason. The board previously hardcoded
`activeIsCluster ? PopulationManager : SeriesPicker`, so a plot that needed the vault had no way to ask
for one: `flowProbability` was **dead on the board** (it rendered "Select a model in the vault" against
a board that had no vault) and `flowTraining` carried a second, bespoke model picker to work around it.
`interactiveViews.test.ts` now pins that every board-flagged plot declares a rail the board can render.
Full history: `docs/todo/CANVAS_MANAGER_RAIL_PLAN.md`.

### `docked` — the chrome switch
Every hosted plot reads `docked` (true in a board slot). Docked plots drop the chrome that only makes
sense free-floating — the **reload** button and the per-plot **Export** dropdown — because the board
re-fetches on context change and exports via PDF/CSV. (`SummaryPanel` + cluster panels take `docked`; a
future interactive view that grows free-floating-only chrome would take it via `InteractivePanel` too.)

### Clustering — one run per board
Cluster plots (UMAP + `CLUSTER_PANELS`) share **one clustering run per board**: board-level
`clustPopType` + `clustSuffix` live in the tab's `shared` bag and drive the board's own gating store
(`provideGatingStore` in `LayoutCanvas`, `docs/UI.md` → *One gating store per canvas*) via
`composables/useClusterContext.ts` (only when a cluster slot exists). The right rail swaps to a
**read-only** `PopulationManager` (highlight/tick to colour, no add/delete/rename/recolour/reassign)
that follows the active cluster slot with per-family global/local scope.

The **cluster heatmap**'s rows default to the run's recorded features (the clustfeatures sidecar). For
a track run those include per-track AGGREGATES of cell measures — HMM-state / transition frequencies
`live.cell.hmm.state.{suffix}.{k}` — which `pop_df` derives from the requested names
(`track_aggregate_measures`; `docs/PLOTS.md` §9). The same matrix, rounded, is what the observer's
`get_cluster_summary` returns as each run's `profiles` entry (`app/src/ai/behaviour_clusters.jl`), so
an agent reads the numbers the user sees.

The board can switch the run under a mounted heatmap (cells ↔ tracks, or the suffix), and a cell
run's columns don't exist in a track table. So the context offers no features until the new
popType's metadata has loaded, the panel requests only the columns the run has, and a pick that shares
nothing with the new run is reseeded to that run's features (`utils/clusterHeatmapFeatures.ts`).
A re-run under the same name can rename columns (a region run on another basis): the panel keeps
the options its pick last stood against (`featuresSeen`) and adds the ones new since, so the new
columns show while a column the user unticked stays off.

### Behaviour cards — one family per registry entry
Three snapshot-card families on the analysis board, sharing a spine. `motifCards` and
`hmmStateCards` are also in the Behaviour page's **+ Plot…** (`modules: { behaviourAnalysis: [] }`);
`cellCards` lives on the Cluster tracks page:

- **`cellCards`** — `CLUSTER_PANELS`, `rail: 'clusterPops'`. One card per track-cluster pop the
  user ticks; medoid = the track closest to the cluster centroid.
- **`motifCards`** — `INTERACTIVE_VIEWS`, `category: 'look'`, `rail: 'none'`. One card per
  discovered motif class on the picked segmentation; medoid = the motif instance (8-frame subtrack
  of one track) with the lowest mean `motif.distance`. See [`docs/DATAMODEL.md`](DATAMODEL.md) →
  *Motif discovery output* for the h5ad contract.
- **`hmmStateCards`** — `INTERACTIVE_VIEWS`, `category: 'look'`, `rail: 'none'`. One card
  per HMM state value on the picked `live.cell.hmm.state.<measure>` column; medoid = the state-run
  whose owning track spends the largest fraction of its cells in this state (Fig 4c pattern), ties
  broken by longer run. Cell-fraction is the right denominator (a track spending 88-97% of its
  cells in one state is a clean exemplar; a run-count fraction would pick mere-transition tracks).

Adding a fourth family = one entry in `frontend/src/components/plots/cardFamilies.ts` plus a
~20-line wrapper view. The shared half lives in `components/plots/CardsPanelInner.vue` (fetch →
grid → statScales → PDF export) + `api/src/behaviour_cards.jl` (`render_medoid_filmstrip`) —
neither knows anything family-specific. Every card renders as a filmstrip of frames with a coloured
trace overlay + stat footer, backed by the board-assets sidecar.

Motif/HMM cards discover their content server-side and expose per-panel pickers (segmentation +,
for HMM, measure column) in the canonical auto-hide `cc-panel-controls` toolbar. Picker priority
goes through the shared `frontend/src/utils/valueName.ts` `resolveValueName` helper (also used by
TrackDiagnostics / TrackScheme / FlowMetrics — one rule for `wanted → active → first-eligible`).
Crop is centred on the medoid's INSTANCE bbox (not the track's lifetime) with a `max_px ÷ 3`
floor, so a short-lived motif or state-run reads as more than a smudge inside a mostly-empty frame.

**Another example + freshness (all three families).** Each card has a hover `pi-step-forward`
button ("Show another example"); a bottom auto-hide strip in `CardsPanelInner` has the same for
every card, `pi-undo` back to the medoids, and a `pi-refresh` Reload. The panel keeps a per-card
`seeds` map in its state (persisted with the board). Every family ranks its candidates best-first
(cell: distance to the cluster centre; motif: mean `motif.distance`; HMM: in-state fraction, then
longest run) and `pick_card_example` (`app/src/cell_cards.jl`) turns seed *n* > 0 into the *n*-th
pick from the top quartile (at least 3), medoid excluded, in a fixed shuffled order — repeated
clicks walk distinct representative examples. A **recolour/rename** refetches automatically
(colour is baked into the trace); a **viewer contrast/LUT** change is picked up by Reload (the
panel's own, or the rail's **Reload plots** on cluster boards) — the panel can't see the viewer's
saved display file change, and re-rendering on every contrast drag would be wasted work. The server
makes both cheap (`api/src/behaviour_cards.jl`): a sidecar is served only while its `stamp` (source
h5ad/cluster mtime, `cards_specs_mtime`, names/colours, seeds, render size) matches exactly, and on
a miss `CardMemo` lets unchanged cards reuse their frames — a recolour or one reshuffle re-renders
that card only.

Sidecar cache per family: `analysis/{cell,motif,hmm_state}_cards/…json`, keyed on the `stamp` above.
Full plan (now archived / DONE):
[`docs/todo/BEHAVIOUR_CARDS_PLAN.md`](todo/BEHAVIOUR_CARDS_PLAN.md).

### Gating strategy (read-only)
`GatingStrategyView` renders the defining gate for a population (single plot) or the full hierarchy
montage (⚙ toggle) from `pop tree` + gate stats — the read-only counterpart of the gating page's
`GatePlotPanel`. Ports the old R `plot_gating` lineage. **The gating page itself is intentionally NOT
registry-hosted** (it is a write-capable gate-drawing workspace, the opposite of this contract).

It owns ONLY the selectors and the tree→tiles logic (`PanelDef[]`); the fetch + render + export of
those tiles is the shared **`components/plots/GateMontage.vue`** (a grid of read-only `GateScatterCell`
tiles, `mode="off"`). The channel-pairs matrix on the gating page (`GatePairsPanel`, see
[`docs/POPULATION.md`](POPULATION.md)) feeds the SAME `GateMontage` with channel-product tiles — one
montage renderer, two tile producers (`feedback_use_existing_framework`). `GateMontage` also carries
the transpose reuse (mirror tiles share one fetch), the optional coloured population overlays, and
**colour-by** (a third measure painted onto every tile's dots — picked in this view's ⚙ and persisted in
the panel state, so a saved board reopens with the same figure). The montage draws **ONE** colour bar for
the grid (`ColourBarLegend`), never a bar per tile — a bar inside a 200px tile would cost more of it than
it explains. The exception is a SINGLE-tile montage (a board slot showing one plot), which keeps the bar
inside the plot like the gating page does. Both export paths carry the legend. Model + decisions:
[`docs/POPULATION.md`](POPULATION.md) → *Colour by a third measure*.

**Dot size** on these tiles comes from the panel's existing **Point size** (`vis.pointSize`) via
`plots/density.ts` `dotRadiusFor` — no new control, and byte-identical output at the slider's default. It
is applied as a RATIO of that default rather than as a radius, because the same slider also drives plots
whose natural dot is much larger (the UMAP's, beeswarm points): a gating scatter's default speckle is
0.7px, so taking the slider literally would have quadrupled every existing board figure's dots.

### Image / napari-screenshot slot
`ImageStripView` shows an image filmstrip with a caption overlay (size slider in its ⚙). Viewer-screenshot
slots capture the live viewer via `/api/napari/screenshot` (backend restart to activate). The per-frame
caption (bottom-centre) and actions (recapture / remove, bottom-right) sit **above** the auto-hide
toolbar (`.cc-panel-controls`, z-index 6) — they used to live at the top and were masked when the
hover toolbar appeared.

## Stating a claim from a plot

A set-wide summary plot can carry a **claim** (`docs/todo/IMAGE_ANALYSIS_RECITAL_PLAN.md`): the footer
button (`components/canvas/ClaimStrip.vue`) counts open problems and opens a popover with the sentence and
the **replicate** (image attributes counted as one sample, e.g. Mouse × Location). Scope = the plot's set,
drawn populations and measure; the sentence itself is read only by the model review.
- **Checks · no model** (`POST /api/claim/state`): facts grouped by category (`claim_categories`) — ✓ or
  "what is wrong, where → what to do".
- **Model review** (on request): one Kiwi turn without the analyst's notes, told what the checks found,
  filing only what they missed under the same categories.

The Blackboard entry holds the same list; only the model's points are sections to mark Good / Bad /
Unsure. The panel's `ui` keeps the entry id (restate = new round); opening the board re-checks.

## Export — one dropdown: figure (PDF / SVG) and/or CSV

`TabbedCanvas` drives export; `LayoutCanvas.capturePage(vector?)` measures the on-screen grid so the
output reproduces the layout exactly (spans, plates, gaps). `plots/pdf.ts` `layoutPages(pages)` computes
the **exact A4** per-board page geometry (orientation from aspect, board aspect-fit + centred, per-slot
title strip) — **one geometry, two backends**: the PDF builder (`exportTabsToPdf`, `pdf-lib`) and the
board SVG builder (`plots/boardSvg.ts` `buildBoardSvgs`) both consume it, so the two exports land
identically.

**One Export menu — figure, data, or both in a single pass.** Every export in the app — the board, a
plot canvas, a single floating plot — is the same control, `components/ExportMenu.vue`: a download icon
that lists the formats (`utils/exportOptions.ts`) and turns into a spinning wheel, disabled, while the
export runs. The PDF itself is built in a Web Worker (`plots/pdf.worker.ts` → `pdfBuild.ts`
`buildPdfBytes`): pdf-lib embeds the PNGs and deflates each CSV attachment synchronously (~0.1 s per MB
of CSV), which froze the whole GUI for up to a minute on a canvas with lots of data when it ran on the
page. The plots' captures (PNG, CSV) still happen on the page, one plot at a time with a yield between.
The board's single export control
offers: **PDF (raster)**, **SVG (vector)**, **PDF + CSV**, **SVG + CSV**, **CSV only**, **Parameters
(CSV)**. Figure and CSV
share the exact same visit-each-tab-and-capture walk, so the combined items do BOTH in **one pass** —
`runExport(figure, csv)` walks the tabs once, capturing a figure page (raster for PDF, vector for SVG)
and/or the per-plot CSVs, then emits whichever outputs were requested. One control, **one spinner**; the
two exports can't interleave over the shared active-tab slot (only the active board is mounted).
- **PDF (raster)** — one A4 page per board, each slot a hi-res PNG.
- **SVG (vector)** — one `.svg` per board (zipped when >1), **editable in Illustrator**. Each slot is a
  **nested `<svg>`** when the panel can emit vector (summary + cluster heatmap via
  `PlotChart.toImageURL('svg')`; UMAP + gating via their `exportSvg`, dots grouped by colour for
  recolouring — see `docs/PLOTS.md`), stitched via `export.ts` `nestSvg`. **Deliberate raster
  exception:** image/filmstrip slots (already screenshots) and the **HMM-transition** panels (HTML
  overlay legends, no clean vector form) embed as a raster `<image>`.
- **CSV** — one CSV per summary plot across all boards, zipped (`analysis_csvs.zip`), ready to re-plot
  in Prism. Available alone or bundled with a figure.
  The **Attributes** toggle beside the dropdown (also on a floating plot's own Export) adds each row's
  image name + attributes after `uID` — on by default; one setting (`settings.csvIncludeAttrs`) for
  every summary-plot CSV (the zip, the PDF attachment, a floating plot's Export). The per-view CSVs
  (gating, UMAP, track plots, HMM panels) carry no image uID and are unaffected.
- **Plot canvases (no board)** — the module pages' floating canvases (`SummaryCanvas`, `ClusterPlots`,
  `GatingPlots`) carry the same Export menu (PDF / SVG / CSV / both) via `CanvasExportMenu` →
  `composables/useCanvasFigureExport.ts`. No grid to measure: each plot's workspace rect comes from the
  `canvasPanels` store and its PNG / SVG / CSV from `canvasPanelExports` (what Share already reads), fed
  to the same page writers. A canvas taller than a sheet is **split between rows**, never through a plot
  (`plots/pdf.ts` `paginateCanvas`): width-fit scale, one orientation for the whole export (wide canvas →
  landscape), a plot taller than a page on a page of its own. Text size on paper therefore follows the
  canvas WIDTH — fewer Tile columns = larger. No provenance record yet (the board's is built from slots).
- **Parameters (CSV)** — the steps behind the ACTIVE board, for "what did you use for this plot?":
  `<board>_parameters.csv`, the same table as the From-history dialog's Export CSV (one row per step,
  only what differs from the defaults, the images' spread where they disagree) cut to what the board
  shows. `LayoutCanvas.paramsScope()` → `boardParamsScope` (`utils/chainFromHistory.ts`) collects each
  slot's resolved selection, a self-contained view's label set, and the board's cluster run;
  `history_params_table(…; pops, cluster_runs)` keeps the steps that wrote those label sets and runs
  (a cluster/region population's run is read from its gating sidecar's `filter_measure`), the steps run
  on a shown population (tracking `/qc/cells` for a `/qc/cells/_tracked` plot, not `/qc/frags`), and
  everything upstream. A `labels::` plot (segmentation QC) draws the objects, so only their producers.
  A `relation` column says which: **made** (wrote what is shown, or fed a step that did) or **ran on**
  (ran on the shown cells — tracking, behaviour, contacts). No task declares the measures it writes, so
  which "ran on" step one plot reads is not knowable; the column says the weaker thing, never guesses.
  "Used" = the latest done run on disk, as everywhere in the history table; a step with no recorded run
  (e.g. tracking from before the run log) is simply absent.
  **Frozen with the plot.** The table is rebuilt from the run log, so on its own it says what made the
  board's populations *now*. Each board therefore keeps a snapshot of it (`paramsSnapshot` on its layout
  entry, persisted in `analysisBoards.json`), re-taken by `LayoutCanvas` whenever a plot is added,
  replaced or re-scoped (`utils/boardProvenance.ts` `snapshotDue`: key = images + populations + cluster
  run + each slot's `kind:ref`; checked once the plots are idle, debounced). The export uses the snapshot
  (`resolveParamsExport`) and leads every row with a `recorded` column: `frozen <time>` — and when a
  rebuild today differs (a step re-ran since), the rebuild's differing rows follow as `now (differs)` and
  the log warns; nothing is silently swapped. A snapshot taken for other images or populations than the
board shows now (the shared image selection moved before it was re-taken) is not used — the rebuild
is exported, marked `rebuilt`. Rows are compared with their run-log task ids, so two images that ran
one step identically in one chain run are still told apart. A board without a snapshot — from before this, or added by
  Claude (`append_board`) — exports the rebuild marked `rebuilt`, and only gets a snapshot once a plot on
  it is added, replaced or removed: opening an old board (or having it replaced by another client's
  write) never stamps today's table as what it was made with. Changing a plot's measure or chart type does not re-take it (the table depends only on what is
  shown, not how). Plots themselves stay live, so a `now (differs)` row means the figure may already be
  drawn from the newer run.
- **Provenance in the figure.** Every exported PDF / SVG carries one machine-readable JSON record
  (`cecelia.board-provenance/1`): `exportedAt`, `ceceliaVersion`, `author` (the exporter's
  `author_stamp()`), `project`, `images`, and per board its `populations` (key + `gateFiles`, the
  project-relative gating sidecars that define each one), its `runs` (step, task, output, relation,
  lastRun, run-log `taskIds`, `recorded`) — the same rows the Parameters CSV exports, so the frozen
  snapshot's plus, after a re-run, today's differing rows (plots are live: the newer run may be the one
  that drew the figure) — and `parameters`
  (`{source: frozen|rebuilt, takenAt, differs}`). Per board the backend answers
  `GET /api/analysis/board-provenance` (`board_export_provenance`, `app/src/analysis_export_provenance.jl`
  — the same board-scoped `history_params_table` cut as the Parameters CSV, so the two never name
  different runs); `buildProvenanceRecord` adds the time and folds the boards. **PDF:** a custom
  document-info entry `CeceliaProvenance` (pypdf: `PdfReader(f).metadata["/CeceliaProvenance"]`), plus
  Creator `Cecelia <version>`, Author = profile, a one-line Subject (`applyPdfProvenance`; pdf-lib has no
  XMP writer). **SVG:** `<metadata id="cecelia-provenance">` as CDATA, first child of each board's
  `<svg>` — each file carries only its own board. If any board's record can't be read the figure exports
  without one and the log says so. Gates are named by file path, not content: a gate edited after the
  export is not detectable from the record. **Designs:** the record also names the experiment design of
  each set the images belong to (`designs`: `board_designs` — set, history version, content hash, mode,
  status, group, parents). The record dialog lists them and, reading a figure file, flags one whose hash
  differs today ("design changed · now v3") or that is gone (`designFlag`, `utils/boardProvenance.ts`).

An **info icon** by the dropdown says which slot types stay raster and that a huge point cloud warns —
no silent surprise.

The vector contract each panel exposes: `exportSvg(): string | Promise<string>` (a full light-theme
`<svg>`), collected by `capturePage(true)` (falls back to the panel's `exportImage()` PNG when absent).

> **Per-plot export (floating, not docked) also offers SVG.** The Export menu on a
> *floating* plot (`InteractivePanel`/`SummaryPanel`/gating panels — hidden when docked) offers
> CSV / PNG / **SVG**; the dot-plot SVG is true vector. That's the path for a single editable figure;
> the board SVG is the path for the whole assembled page.

- **Wait for plots before capturing** (`utils/plotReady`): the export visits each tab and must capture
  only once that board's plots have finished fetching + rendering — a fixed sleep captured slow plots
  blank. Every plot host feeds a board-wide load counter through `useDelayedLoading` (the one spinner
  composable they all use — no per-plot wiring), and `waitForPlotsIdle()` blocks until the counter has
  been 0 for a continuous settle window (+2 RAF frames for the final WebGL/canvas paint), capped by a
  timeout. The single export pass awaits it after switching to each tab.

- **Per-slot title (figure caption)**: each filled slot has an editable title line (`.lc-slot-cap`,
  persisted in the slot's `state.title`), shown above the plot on-screen and drawn above the slot image
  in the PDF (`pdf.ts` reserves `SLOT_TITLE_H` only when a title is set). Empty by default.
- **Panel letters**: A, B, C… on each filled slot, top-left, on screen and in the PDF / SVG (`pdf.ts`
  `letterBox` — one box for both backends, bold on a white box so it reads over a dark image tile). One
  numbering, `panelLetters(contents)` (`utils/panelLegend.ts`): filled slots in slot order, so the letter
  on a panel is the one its legend starts with (*Legends* in the export menu). The **A B C** button in the
  Layout row switches them per board (`panelLetters` on the layout entry; undefined = on). The on-screen
  letter is hidden while capturing, so a DOM-snapshot slot doesn't carry a second one.
- **Light theme**: every export is light; on screen a plot follows the app scheme. Each plot exposes
  `exportImage()` → a plot-only **light-theme** PNG (summary via `PlotChart.toImageURL`; interactive/cluster via a
  `forceLight`/`.cc-light` re-render). Chrome is excluded (the plot host is captured, not the slot).
  `ClusterMapView` also drops its plot bounding-box border under `forceLight` so the exported figure is
  frameless. The summary charts' HTML legend + title overlays are drawn INTO the export from their on-screen
  layout (`PlotChart.toImageURL` → `plots/export.ts` `svgWithOverlays`; `docs/PLOTS.md` → *Legend &
  sizing*) — they used to be dropped, so a board PDF lost every series legend and heatmap colour bar.
  A view whose key is its own HTML beside the plot host (the training-curve Detail captions) wraps key +
  host in one figure element and exports THAT (`figureToSvg(fig, ink, bg, chart)` / `elementToImageURL`);
  a swatch there is an `<svg>`, since the snapshot keeps text and `<svg>`, not CSS backgrounds.
- **Hi-res raster**: WebGL scatters (UMAP, gating cell) would export soft at screen backing size. The
  **shared** helpers `rasterExportScale` + `rasterPlotToImageURL` (`plots/export.ts`) target a fixed
  ~2200px long side (scale 4–14×) and re-render the point cloud at that scale via each view's `hiRes`
  resolver (`ScatterGL.exportCanvas`). One path for both the gating scatter and the cluster UMAP — do
  not reinvent the scale math per plot.
  - **GPU-limit clamp (dots-clipped bug)**: `exportCanvas` clamps the export scale to the GPU's
    `MAX_TEXTURE_SIZE`/`MAX_VIEWPORT_DIMS`, **accounting for `devicePixelRatio`** — regl-scatterplot
    multiplies the backing store by DPR, so the real buffer is `size·s·dpr`. Without the DPR factor a
    hi-DPI screen at a high scale (small board plots hit ~14×) overflows the cap and the render is
    silently clipped to a sub-rectangle → dots cut off (was visible in the board PDF *and* the
    module-page PNG export, since both share `exportCanvas`).
- **CSV**: each summary/cluster panel exposes `getCsv()` — which, for a summary plot, fires a fresh
  `POST /api/plot_data` with `raw:true` to fetch the **per-datapoint rows behind the plot** (not the
  on-screen box stats), so the export can be re-plotted externally (Prism etc.). Each row carries the
  identity needed to reproduce the plot: `uID` (source image), `label` (cell id) / `track_id`,
  `value_name`, `pop`, the `groupBy` level (when split), and the measure value; a measure-less
  count/proportion plot exports per-image counts, or with the replicate as the unit the mean of its
  images' counts or shares (a share is never summed). With the replicate as the unit, a row is one
  replicate's mean: `uID` is empty and the row carries `replicate` (the design's value, e.g.
  `date × mouse`), `n_images` and the pooled images (`imageUids`, which feed the `image` and
  attribute columns, values joined with `; ` where the images differ). **Only useful columns are emitted** — `label` is
  cell-table only (it duplicates `track_id` on the track table), `group` only when the groupBy was
  actually applied, and any column left empty for every row (single-image `uID`, a summary's `label`)
  is dropped — so the CSV never carries dead/empty columns. With `settings.csvIncludeAttrs` on, the
  panel passes a `CsvImageMeta` (`projectStore.imageByUid`; the panel's image stands in for a
  single-image plot's empty `uID`) and `plotDataToCsv` inserts `image` + one column per attribute
  (union across the rows' images, headed by `attrCsvHeaders` — the rule every CSV export shares: the
  bare name, `attr_<name>` only on a case-insensitive clash with the CSV's own columns) —
  joined client-side, so the backend payload is unchanged. `getCsv()` is therefore **async** (`collectCsvs()`
  and `capturePage()` await it); non-finite values are dropped to mirror the plotted distribution;
  heatmaps have no per-datapoint form and export their grid. The standalone CSV
  button collects them across ALL boards into ONE `analysis_csvs.zip` (one CSV per plot, → Prism) via
  the dependency-free `utils/zip.ts` (STORE method) — a single download instead of dozens of
  individual "allow multiple downloads" prompts. Each CSV is named `{board}_{plotLabel}_{axis}.csv`
  where the axis suffix is the summary panel's `csvName()` (its measure, plus `by_{groupBy}` when a
  sub-axis is set) — so two same-type plots (e.g. two "Track measures" boxplots on different measures)
  are distinguishable by filename, not just `Board_1_Track_measures`. `zip.ts` still disambiguates any
  genuine remaining collision with a ` (2)` suffix.

## What made this board — reading the record

The tab bar's history button (`BoardRecordModal`, opened from `TabbedCanvas`) shows the record an export
would embed for the active board, readable: images, each population with its gates, and the steps
behind the plots with their non-default parameters (`params` in the record's runs). The dialog's
**Read a figure file…** parses an exported PDF (`pdfProvenanceText`, pdf-lib) or board SVG
(`svgProvenanceText`) in the browser (nothing is uploaded) and shows that record the same way.

What changed since the record's time — the frozen-parameters time for the board on screen, the export
time for a file — is flagged in words with a tooltip (`InlineNote`). A step's row opens to its parameters as a tree
(`rowParamTree`: the non-default settings, then those the images ran with different values, with their
spread — the record's `differs`, from the table's `conflicts`), and the steps download as CSV with one
header, a `board` column and one row per setting (`recordRowsCsv`: `imageTiling.blockSize` → `4096`; a
step with none keeps one row), unlike the one-row-per-step Parameters export. A gate whose change can't
be determined (no history from then, or the check failed) is flagged **gate ?**, never shown as unchanged:
- **Steps** — `recordRows`. A record holds the frozen rows plus `now (differs)` rows for steps that ran
  again before it was made; plots are live, so the `now` row is what was drawn and the frozen row it
  replaced is left out. On screen, a `now` row is **changed** since the freeze. For a file, each step is
  compared with today's board-scoped table (`/api/analysis/board-provenance` with the record's images
  and population keys): **re-ran** (other run-log task ids) or **not found**. Cluster runs aren't in the
  record, so a step only a cluster run reaches comes back *not found*, never wrongly unchanged; a step
  recorded without task ids is never flagged.
- **Gates** — `POST /api/analysis/gate-edits` (`gate_file_edits`): **gate changed** when a gate file's
  history has an entry after the time, or when today the population has a gate file the record didn't
  (`popGateStatus` with today's `gateFiles`: a gate added to another image); **gate gone** when the file
  is missing. Cosmetic writes leave no history entry, so they don't count.

A file from another project is shown but not compared. A board that was never frozen has nothing to
compare against, so nothing is flagged.

## Methods report — a draft Methods section

Export → **Methods (draft)** opens `MethodsReportModal` on the Methods for the board's images — the
dataset's, which the server names as their set when they are exactly one set's. Not cut to the board's
panels: a Methods section is per dataset, and a panel's own description (what it plots, n, the test)
belongs in its legend. The modal renders the text (`renderMarkdown`, sanitised: population and image
names in it are the user's) with **Copy** (the Markdown), a `.md` download and the parameter table as
CSV. The chain page's Live view has the same modal for the run it shows (**Methods** beside the run id,
with **RO-Crate** next to it — *RO-Crate export* below). Claude reads the same text through the MCP tool
`get_methods_report` (Kiwi too). One generator behind all of them — `methods_report`
(`app/src/ai/methods_report.jl`), served by `GET /api/analysis/methods`. Read-only: nothing is written,
the lab log included.

**Scopes.** One text, two scopes, picked by the query:

- **set** — `setUid`, or an `imageUids` list (named as its set when it is one): the analysis on the
  images. A set's history holds the analysis and the tries on the way to it, so each table row carries
  `usage` (`_history_usage`, `app/src/tasks/chain/history_scope.jl`): `redone` — a later run of the same
  task re-made everything it made on every image it ran on; `trial` — nothing in the analysis reads it,
  and it ran on part of the set or is a sweep version whose sibling was read (an HMM sweep where the
  clustering read `movement_3`). A run that made a population still defined on the images (the cluster
  run a region population filters on, or the segmentation that wrote the label set gates were drawn on)
  is the analysis however few images it covered, and so is every step it read. The left-out runs
  are one sentence (*Also run, not part of this analysis*) and stay in the CSV (`in_methods`);
- **chain run** — `runId`: the run's images, the runs its nodes made (`history_params_table(…; task_ids)`,
  so later runs on the same images stay out), a table with one row per node — its parameters as the
  run recorded them (`node_params`, only those that differ from the spec default — a µm param against
  its default at each of the run's image scales, so a pinned 10 µm on SIM images is a change), status across images
  (with skip reasons), start, finish and duration — and the set's latest stored cohort check for each of its steps, marked as
  not necessarily this run's (a check is per set, and the record keeps no check time per sidecar). Persisted
  runs keep no timing; it is joined from the run log (`at` / `finishedAt`) by each node's `task_id`, so a
  node whose entries were never logged shows blank times.

**What the text says, and from where.** Deterministic (no clock, sorted lists), so the same record gives
the same text. It opens with a draft banner and a line naming the scope, the image count and the Cecelia
version (`ceceliaVersion`, plus `ceceliaCommit` when entries carry it). Then prose, one paragraph per
section — *Image processing and segmentation*, *Populations*, *Tracking and behaviour*, *Clustering*,
*Spatial analysis*, *Other analysis* (by task category, `_MR_SECTIONS`):

- **A step** is its task's `methodsText` (`docs/MODULES.md`), filled from what it ran with
  (`app/src/ai/methods_text.jl`): units from the param label, select option labels, channel and
  population names, measure columns in words (`methods_measure_phrase`; a channel keeps its own name). Where the images disagree on a
  slot the spread is stated ("gBT-uGFP (9 images) or OTI-uGFP (7 images)"; a list per image points to
  the table), never one image's value as the method. A task with no template, or a slot the record
  cannot fill, gets a plain sentence from its changed parameters; so does a run from before a setting or
  method the template states (`methodsTextFrom`, `docs/MODULES.md`). In brackets: how many images when not
  all, **started by Claude (model)** from the run-log `author` stamp, and the engine version, device
  and seed from the run-log `env` ("Cellpose 4.2.1.1 on a CUDA GPU", `methods_env_phrase`). A hand
  correction (`segment.correct`, `tracking.correct`) states its edits, counted from the op lists its
  runs recorded ("3 merges and 1 removal", `_mr_correction_text`). Corrections a later segmentation or
  tracking run wrote over are not counted (`overwritten_corrections`). Whether one that stopped had written its
  masks or tracks by then can't be told, so corrections from before it are counted and *Check before use* says so, unless the
  files are older than that run. Those of a deleted label set are not counted; with none left on any image the row is `redone`. A step that read populations
  no longer defined on the images (renamed or removed since) says so — the basis is not reproducible.
- **Images** (`app/src/ai/methods_sections.jl`, before the steps): each distinct set of dimensions with
  its image count — pixel size, z-planes and step, frames and interval, channels. A size the metadata
  lacks reads "not recorded", never 1.
- **Models** (after the steps): each model a step of the analysis trained or applied — the training
  step, its image count and duration; each step that applied it, to how many images and how many of
  those were among its training images; a model not trained in the record as "built-in, or from the
  vault", with the weights fingerprint when the run recorded one (`modelWeights`).
- **Populations** (`app/src/ai/methods_populations.jl`): the gating tree from the stored sidecars — each
  population, its parent and the measures it was gated or filtered on, named through each image's own channels
  (a gate or filter stores the raw column, and channel order can differ between images); combinations as what
  they combine; cluster and region populations as the clusters of which run they group. One that reads cluster ids picked
  before their run was re-run, itself or through a population it is built on, says so and in how many
  images (`cluster_pop_stale_in`).
- **Citations** are `[n]` into one numbered *References* list, in the order the text cites them. A DOI's
  line comes from `app/src/ai/references.toml` (generated from Crossref; every DOI a task spec cites must
  have an entry — a testset fails otherwise).
- **AI assistance** lists what Claude drew or started: populations (`created_by`, plus "then edited by
  hand" when a person's `updated_by` follows), steps, chain templates, by recorded model — a stamp
  without one reads **model not recorded**, never a guess. Runs from before author stamps are counted
  as such.

A step Claude suggested and a person then ran is stamped as that person's, so the text says the AI list
can miss suggestions. That limit is accepted for now; attaching a session summary would be opt-in later.

The parameter CSV is the server's (`history_params_csv`, the `csv` field of the response), so the CSV
the modal downloads and the one in a chain run's RO-Crate are the same bytes. Its columns match the
frontend's `historyParamsCsv`, which the history dialog and the board export still use, plus
`in_methods` on a set (yes / no (redone later) / no (trial)).

### Board legends — one per panel

Export → **Legends** opens `BoardLegendsModal` on the active board's figure legends, one paragraph per
filled panel, lettered in slot order (A, B, …), with **Copy** (Markdown) and a `.md` download. A legend
says what its panel shows now; how the data were made is the Methods report's. Built in the browser
from each panel's own state (`utils/panelLegend.ts`, collected by `LayoutCanvas.collectLegends`):

- a **summary panel** (`SummaryPanel.legendFacts()`): the caption typed above it (else its own title, else the plot type), the measure in words
  (`measureWords`, the twin of the report's `methods_measure_phrase`), the populations
  (`seriesPopLabels`, the names on its axis), how many images it pools, what the chart draws (stacked bars: what they are split by, without the run name), what a
  point is ("value" on a chart that draws none; stacked bars state no n) with n per
  population (tracks or cells; at the image or replicate level the image mean and the count), and the
  test it drew — or "No statistical test";
- **any other view**: its label, label set and populations, plus what its registry entry adds
  (`legendNote`): an **image strip** states each shown channel's display range (linear) and whether every
  frame used the same one (`stripDisplayLine`, from the frames' captured snapshots).

A strip frame coloured by a continuous measure draws a colour bar in its on-image legend: the overlay
legend's `colourBy.range` (`rampSection`, the house ramp the viewer shades with).

The short form of the same facts is the caption line under an exported plot (`plotCaption`).

### RO-Crate export — a chain run for Zenodo and WorkflowHub

**RO-Crate** beside **Methods** in the chain Live view (and in the Methods modal of a chain run) saves
`run_<id>_ro-crate.zip`: the run as an [RO-Crate](https://www.researchobject.org/ro-crate/1.1/) that
conforms to the [Workflow Run Crate](https://w3id.org/ro/wfrun/workflow/0.5) profile, which repositories
such as Zenodo and WorkflowHub read. `chain_run_ro_crate(proj, run_id, dest)` (`app/src/ai/ro_crate.jl`)
writes it as a `.zip` or a directory; `GET /api/chains/runs/ro-crate` serves the zip. Read-only.

**Four files, no image data.**

| File | What |
|---|---|
| `ro-crate-metadata.json` | the JSON-LD description (RO-Crate 1.1) |
| `methods.md`, `parameters.csv` | `methods_report(proj; run_id)`: the same text and table as the modal |
| `chain_template.json` | the frozen template the run executed (the content cache; its SHA-256 is the run's `template_hash`) |

Images, label sets and cell tables are not copied. Each is described by its path inside the project
folder, under a local `#…` identifier with the path in `alternateName`. RO-Crate does not require a
local identifier to be in the payload, and the crate's description says the data is not included.

**Profiles and version.** The root conforms to Process Run Crate 0.5, Workflow Run Crate 0.5 and
Workflow RO-Crate 1.0, as Galaxy's invocation export does. 0.5 is the newest Workflow Run Crate on
RO-Crate 1.1; 0.6 also resolves but moves to RO-Crate 1.3, which consumers have yet to catch up with.

**Entities.**

- the template as the `mainEntity` (`File` + `SoftwareSourceCode` + `ComputationalWorkflow`, its version
  the content hash), written in the `ComputerLanguage` "Cecelia chain template";
- one `CreateAction` for the whole run, with the template as `instrument` (the profile's MUST), the
  images in as `object`, every step's results as `result`, and the methods report as `subjectOf`;
- one `CreateAction` per node × image run-log entry, with the task as a `SoftwareApplication`
  `instrument`, its inputs (the run log's `inputs`) and output by path, `startTime` / `endTime`, and
  `actionStatus` (done → Completed; failed, cancelled, interrupted → Failed with `error`; still running →
  Active). A node that never ran on an image has no action; the methods report says why. A node chain
  reuse kept (`reused`, docs/SCHEDULER.md → *Reuse unchanged steps*) gets an action named "… (reused)"
  that points at the earlier task it kept, with that output as its `result` but no times or agent — and
  the run's own action does not claim that output as a result (a step that reads it names it as an input);
- Cecelia as a `SoftwareApplication` per recorded `ceceliaVersion`, identified by its release tag or by
  `ceceliaCommit` when the entries carry one, citing the Cecelia paper;
- each task's `cite` DOIs, when the parameter table carries them, as `ScholarlyArticle`s with
  `@id` `https://doi.org/<doi>`;
- the profile from the author stamp as a `Person` `agent`, plus Claude as an agent (a
  `SoftwareApplication` with the recorded model as its version) when the stamp says `via: claude` or
  `kiwi`.

Times are UTC with a `+00:00` offset. The run log writes local wall-clock time with no zone, so it is
read in the exporting machine's zone at that instant. The licence is a placeholder ("No licence
chosen"): Cecelia doesn't pick one for the user's data, and Zenodo asks for one at upload.

**Validation.** `app/test/suite/ro_crate.jl` exports a real chain run and checks it against the
profiles' MUST lists. The official validator ([`rocrate-validator`](https://github.com/crs4/rocrate-validator),
CRS4) is not in the pixi env. Run by hand on that crate, it passes every REQUIRED check of
`workflow-run-crate-0.5` (57 of 57, over RO-Crate 1.1, Workflow RO-Crate 1.0 and Process Run Crate 0.5):

```bash
uv venv /tmp/rocv && VIRTUAL_ENV=/tmp/rocv uv pip install roc-validator
/tmp/rocv/bin/rocrate-validator validate -p workflow-run-crate-0.5 run_<id>_ro-crate.zip
```

At `-l recommended` it still lists these SHOULDs: no `README.md`, the workflow does not claim the
Bioschemas ComputationalWorkflow profile, the template has no `url`, local (not absolute) ids for the
task applications, no `publisher` or author affiliation, and a Claude agent that is not a `Person` or
`Organization`.

## Rendering a board headless

The agent-run record (`scripts/agent_eval/run_record.py` → `stage_boards.py`) puts each pipeline
stage's RESULTS into the record by adding a board to the run's copy project and rendering it with
the app's own frontend — no chart is re-implemented. `scripts/agent_eval/board_render.py` starts a
throwaway headless Chromium (fresh profile: never the user's browser, localStorage or open project),
serves `frontend/dist` from disk through the DevTools Fetch domain (nothing is started; built on
demand when older than `frontend/src`) and opens the bare route `/board-render`
(`modules/BoardRenderView.vue`). That page opens the project **view-only** (`projectMeta.peekProject`:
the read routes only — `/api/projects/load` would stamp `lastOpenedAt` and move the copy to the top of
the recent list, i.e. what `list_projects` calls the user's current project), turns the board autosave
off, and per board waits for `waitForPlotsIdle` and returns `LayoutCanvas.capturePage()`'s per-slot
PNGs — the PDF export's own light-theme `exportImage()` path. Two render-only choices, in memory
(autosave is off): each board is shown `free` at a 720px row height, because the stored A4 lock leaves
a 2×2 board's plots ~200px wide; and the board is captured until two captures agree, because a plot's
loads can come in sequence with a quiet gap between (the UMAP fetches its run's features, then the
embedding). The idle counter only sees hosts that feed it through `useDelayedLoading` — the UMAP, the
gate montage, the cluster heatmap/HMM panels, the track plots and the cards did not, so a board PDF
could capture them mid-load as well; they do now.

The session must not write: every non-GET API call is refused (403) unless it is a read that happens
to be a POST (`/api/plot_data`, `/api/labels/by_category`) or a card route (which only fills the
copy's own render cache), and refused calls are reported in the record. The live socket (`/ws`) is
blocked, so the page never pairs, registers plots with the observer, or receives pushes. Today the
boot itself tries one refused write — the settings store's `/api/profile/settings/patch`.

## Cross-references
`docs/UI.md` (generic plot-integration contract, `docked`, canvas shell), `docs/PLOTS.md` (summary-plot
spec), `docs/POPULATION.md` (pop_df, gate↔track, cluster pops),
`docs/API.md` (`/api/plots/*`, project save/open), `docs/todo/ANALYSIS_CANVAS_PLAN.md` (design history).
