<!--
  Summary-plot canvas (the analysis-plot surface). Same shell as the gating workspace
  (useCanvasPanels + CanvasPanel), but the panels are Vega-Lite SummaryPanels chosen from the
  plot-spec registry (GET /api/plots/definitions, filtered by `module`) and the population picker
  is the read-only, cross-segmentation SeriesPicker (not the gating PopulationManager).

  The user selects one or more images above the canvas; this canvas shows ALL populations available
  across those images, GROUPED BY SEGMENTATION (GET /api/plots/populations). Eye-selecting a
  population makes it a plot series — so populations from different images AND different
  segmentations can be overlaid on one plot. The "compare" control pools across the selected images
  (per image / pooled); chart type is a per-panel choice, independent of the data source.

  This is the per-module canvas; the universal canvas (Phase 4) is the same component with the
  module filter off.
-->
<script setup lang="ts">
import { scopeCopy, scopeSetter } from '../../utils/scopeSwitch'
import { isTrackFamily } from '../../plots/popTypeRegistry'
import { defaultSpecIds, shouldSeedDefaults } from '../../utils/defaultPlots'
import { toggleSelected, narrowToSingle } from '../../utils/selection'
import { computed, onActivated, onDeactivated, onScopeDispose, provide, ref, watch } from 'vue'
import CanvasArrangeButtons from './CanvasArrangeButtons.vue'
import CanvasExportMenu from './CanvasExportMenu.vue'
import { useProjectStore } from '../../stores/project'
import { useProjectMetaStore } from '../../stores/projectMeta'
import { useWsStore } from '../../stores/ws'
import { getJson } from '../../utils/api'
import { arrangeRequestFor } from '../../utils/plotRequest'
import { replyToRequest } from '../../utils/viewer/viewerRequest'
import { useFloatingCanvas } from '../../composables/useFloatingCanvas'
import FloatingCanvasHost from './FloatingCanvasHost.vue'
import CanvasTray from './CanvasTray.vue'
import WorkbenchRounds from './WorkbenchRounds.vue'
import ChipSelect from '../ChipSelect.vue'
import { showCanvasView, workbenchView, VIEW_KEY } from '../../utils/workbenchRounds'
import { useSummaryData } from '../../composables/useSummaryData'
import SeriesPicker from './SeriesPicker.vue'
import SummaryPanel from './SummaryPanel.vue'
import LinkedSelectionClear from './LinkedSelectionClear.vue'
import InteractivePanel from './InteractivePanel.vue'
import { INTERACTIVE_VIEWS, familiesElsewhere, isPluginView, railFor, viewControls, popTypesFor, popTypeSpecFor, singlePopFor, viewOption, moduleViewKeys, pageViews as surfaceViews } from './interactiveViews'
import PlotPicker from './PlotPicker.vue'
import { specOption, type PlotOption } from '../../plots/plotPicker'
import CanvasZoomControl from './CanvasZoomControl.vue'
import { tkey, seriesMemo } from '../../plots/series'
import { defaultVis, DEFAULT_VIS, type VisProps } from '../../plots/plot'
import type { SeriesTarget, ChartType, MatrixMode, MatrixNormalize } from '../../plots/types'
import { migrateSpecId, isPrecomputedSpec, popTypeLabel } from '../../plots/popTypes'
import { emptyReadout, declaredReadout, type PlotReadout } from '../../plots/plotReadout'
import CcToggle from '../CcToggle.vue'
import DotsSelect from './DotsSelect.vue'
import PlotNotice from './PlotNotice.vue'
import CanvasSelectionOverlay from './CanvasSelectionOverlay.vue'
import FrameAnnotator from '../FrameAnnotator.vue'
import CaptureViewSurface from '../CaptureViewSurface.vue'
import { useCanvasPanelsStore } from '../../stores/canvasPanels'
import { useCaptureReshowStore } from '../../stores/captureReshow'
import { resolveStoredAddress, type OverlayMark } from '../../utils/captureAddress'
import type { CaptureEnvelope } from '../../utils/kiwiCaptures'
import { restorePanelsFromCapture, mergePanelsFromCapture, type CapturedPanel } from '../../utils/restorePanels'
import { sendPanelToWorkbench, workbenchCanvasKey } from '../../utils/workbench'
import { usePlotNotesStore } from '../../stores/plotNotes'
import { useSendToBoard } from '../../composables/useSendToBoard'
import { NAV_GROUPS, navLabelFor } from '../../lib/navGroups'
import { moduleRouteFor } from '../../utils/moduleRoute'
import { panelUnitIds, replacesOf } from '../../utils/plotNotes'
import { useToast } from '../../composables/useToast'
import { boardFromCanvas, parseWorkbenchUnits, keptCaptures, KEPT_CAPTURES_KEY, panelsByUnit, planPlacement, redrawState, unitPanelState, userCopy, unitsNeedLocalScope, PLACED_KEY, RETIRED_WORKBENCH_VIEWS, type WorkbenchUnit, type UnitPlacement } from '../../utils/workbenchUnits'
import { reresolvePops } from '../../plots/reresolvePops'
import { useCanvasShare, type SharePanelExported } from '../../composables/useCanvasShare'

// `canvasKey` OPTIONALLY overrides the persistence namespace (default `summary:{module|universal}`).
// The tabbed Analysis board passes `analysis:{projectUid}:tab:{id}` per tab so each board persists
// independently; parents that switch the key MUST also `:key` this component by it so setup re-runs.
// `views` = interactive plots this page ALSO offers, named by their stable registry id. A plugin
// declares them in `plugin.json` → `contributions.views` (PLUGINS_PLAN Decision 11) and the custom
// module page passes them through; every other host passes none and is unchanged. What this makes
// public is view IDS, not components — renaming `trackPaths` breaks installed plugins, rewriting
// `TrackPathsView.vue` does not.
// `workbench` = this canvas is the Workbench page's (docs/todo/WORKBENCH_PLAN.md → P1). Off for every
// other host. It changes four things and nothing else: the picker offers the `workbench`-flagged views
// (with `module` null no page views would show); a Share is tagged `workbench` with its set, so a
// reopen routes back to that page (the module tag cannot: it is null, and `universal` routes nowhere);
// the page, not this canvas, consumes that reshow and hands it in through `reshow()`, so an open canvas
// of another set cannot take it; and Zoom to source merges into the layout rather than replacing it.
export interface DeclaredView { view: string; label?: string; plugin?: string }
const props = defineProps<{ imageUids: string[]; module?: string | null; canvasKey?: string
                            views?: DeclaredView[]; workbench?: boolean }>()
const project = useProjectStore()
const meta = useProjectMetaStore()

const projectUid = computed(() => meta.current?.uid ?? '')
const imageUid = computed(() => props.imageUids[0] ?? null)   // drives "this image" plots
const setUid = computed(() => project.activeSetUid)

// Persistence key: an explicit override (the Analysis board) wins; otherwise per-module + PER SET.
//
// It used to be per IMAGE, which coupled two unrelated things to whichever image happened to be first
// in the selection: not just what was plotted, but WHICH SAVED CANVAS you were looking at. Ticking a
// different set of images silently swapped your whole plot layout, and ticking five images showed the
// layout of the first. Summary plots are set-aware by design — per-image vs pooled vs by-attribute is
// exactly what the `compare` control decides — so the layout has no business being image-scoped on top
// of that. `ClusterPlots` was already `clust:{popType}:{setUid}`, and `objectOf` persists a set-keyed
// canvas to the SET's own moduleCanvases.json, so this is an existing path, not a new one.
//
// Canvases saved under the old per-image keys are deliberately NOT ported (agreed 2026-08-15): there is
// no honest merge from N per-image layouts into one, so they are simply no longer read.
const ckey = computed(() => props.canvasKey ?? `summary:${props.module ?? 'universal'}:${setUid.value ?? 'none'}`)
// export file/page title: the page the plots are on — `behaviourAnalysis` → "Behaviour plots"
const exportTitle = computed(() => {
  if (props.workbench) return 'Workbench'
  const m = (props.module ?? '').replace(/Analysis$/, '')
  return m ? `${m[0].toUpperCase()}${m.slice(1)} plots` : 'Plots'
})

// per-plot state (edited inside SummaryPanel; persists in the panel objects). Canvas-level view state
// + all shared data (specs/pops/attrs, compare/scope/global sel+vis) come from useSummaryData below.
interface PanelState {
  // Index signature so a panel's state is assignable to the generic InteractivePanel's
  // `Record<string, unknown>` — the same shape GatingPlots' panel state carries, for the same reason.
  [key: string]: unknown
  specId: string; sel: string[]; vis: VisProps
  // set → this panel is an INTERACTIVE view (interactiveViews.ts) rather than a summary spec. Every
  // panel keeps `sel`/`vis` regardless, so the selection/prune/duplicate helpers below need no
  // interactive-only branches; the picker simply says the eye toggles do nothing on such a panel.
  kind?: string
  popType?: string        // which population family this plot shows (specs that offer a choice)
  chartType?: ChartType; measure?: string; bins?: number; normalize?: boolean; errorMetric?: 'sd' | 'sem' | 'ci95'
  groupBy?: string; smooth?: number; interval?: boolean
  matrixMode?: MatrixMode; zscore?: boolean; heatmapValues?: boolean; matrixNormalize?: MatrixNormalize
}
// Workspace shell + zoomable panels + zoom provided to plot components inside. See
// useFloatingCanvas — the wiring that used to be four hand-rolled statements here (and identically
// in GatingPlots + ClusterPlots). The workspace GROWS when zoomed out so the whole page stays
// usable; plot renders/exports stay at 100% (Vega, PNG, PDF, and the frame-annotator composite all
// sample from the logical canvas via CANVAS_ZOOM_KEY-injected 1/zoom).
const {
  bindCanvas, bindZoom, workspaceStyle, hostStyle,
  panels, activeId, activePanel, shared, snap,
  add, duplicate, remove, removeAll, arrangeGrid, arrangeCascade, arrangeRows, setMinimised,
  zoom, fitWidth, fitHeight, setZoom, resetZoom,
} = useFloatingCanvas<PanelState>(
  ckey,
  () => ({ specId: specs.value[0]?.id ?? '', sel: [], vis: defaultVis() }),
)
// show/hide the floating population picker — persisted per canvas in the `shared` bag (default shown)
const showManager = computed<boolean>({ get: () => (shared.value.showManager as boolean) ?? true, set: v => (shared.value.showManager = v) })
// Tile Columns knob (0 = Auto). Persisted per canvas so the last pick survives navigation. See
// CanvasArrangeButtons — the escape hatch for a narrow/unmeasured workspace falling back to 1 col.
const tileCols = computed<number>({ get: () => (shared.value.tileCols as number) ?? 0, set: v => (shared.value.tileCols = v) })
// shared summary-plot data + canvas-level view-state (identical whether plots float or sit in a grid)
const {
  specs, specById, segPops, seriesColor, popType: listedPopType, granularity: listedGranularity, panelReloadToken, anyPopChange, localSelRemap, reload,
  compareMode, compareAttr, compareAttr2, scope, gSel, gVis, poolGroups,
  manualApply, stagedSel, hasStaged, stagedChangeCount, applyStaged, discardStaged,
  canCompare, panelSetUid, panelImageUids, panelScope, panelGroupAttr, attrOptions2, setAttrs, designReplicate, designMarkState, useDesignCompare, designUnit, designUidReplicate, dotsLevels, canvasDots,
  attrGroups, setAttrOrder,
} = useSummaryData({ projectUid, imageUids: computed(() => props.imageUids), setUid, module: props.module, shared,
  // The population picker follows the ACTIVE plot's spec, exactly as on the Analysis board. This used
  // to be board-only, on the assumption that a module page's specs all share one popType — which stopped
  // being true once the per-poptype population summaries moved onto the Explore pages (Phenotype hosts
  // flow + clust, Behaviour live + trackclust, Spatial region). Without it the picker falls back to
  // `specs[0]`, and since /api/plots/definitions just walks readdir, "first" is filename order — so the
  // page would silently offer the wrong population family for the selected plot.
  activeSpecId: computed(() => activePanel.value?.state.specId ?? null),
  // the active plot's chosen population family — the manager lists THAT family (one control, on the plot)
  activePopType: computed(() => activePanel.value?.state.popType ?? null),
  // An INTERACTIVE panel that slices by population declares its families on its registry entry, so the
  // rail lists THAT plot's family rather than whichever one `specs[0]` happens to carry. Same
  // resolution the board uses — a second path here could disagree about what the plot is showing.
  activeFamily: computed(() => {
    const k = activePanel.value?.state.kind
    return k ? popTypeSpecFor(String(k), props.module) : null
  }) })

// A page's default plots (utils/defaultPlots.ts): placed once, when this canvas is first seen empty
// after the specs arrive; `shared.defaultsSeeded` records it so removed defaults stay removed. Only a
// module page has defaults — the board passes no module.
const stopSeed = watch(specs, list => {
  if (!list.length) return
  const ids = defaultSpecIds(list, props.module ?? undefined)
  if (shouldSeedDefaults({ panelCount: panels.value.length, seeded: !!shared.value.defaultsSeeded, defaults: ids.length })) {
    for (const id of ids) addPanel(id)
    arrangeGrid(tileCols.value)
  }
  shared.value.defaultsSeeded = true
  stopSeed()
})

// Migrate canvases persisted before the four per-popType population summaries collapsed into one spec
// with a family picker. Without this a saved panel's specId no longer resolves and the panel silently
// renders nothing (`v-if="specById[...]"` below). Mirrors ClusterPlots' KIND_ALIASES.
for (const p of panels.value) if (!p.state.kind) migrateSpecId(p.state)
// A Workbench panel of a view it no longer has (the Images panel), from a saved layout or a Share
// reopened later, is dropped rather than shown as "Unknown interactive plot".
function dropRetiredPanels() {
  if (props.workbench) for (const p of [...panels.value]) if (RETIRED_WORKBENCH_VIEWS.has(String(p.state.kind ?? ''))) remove(p.id)
}
dropRetiredPanels()

// ── interactive views (PLUGINS_PLAN Decision 11) ──────────────────────────────────────────────────
// A declared id is resolved against the registry HERE, because the registry is a frontend module and
// the manifest that names it is read in Julia. Two ways it can fail to resolve, deliberately reported
// as one line: the id does not exist in this Cecelia, or it exists but is not offered to plugins
// (`pluginPage` — e.g. `trackCorrection`, which mutates, or a view needing a rail this canvas does not
// render). Either way it must be SAID: a view silently missing from the picker is exactly the
// blank-panel failure this codebase keeps producing. (A panel already holding an unusable kind is
// covered too — InteractivePanel renders "Unknown interactive plot".)
const VIEW_OPT_PREFIX = 'view:'   // option values are namespaced so a view id cannot collide with a spec id
const declaredViews = computed(() => (props.views ?? []).filter(v => isPluginView(v.view)))
const unusableViews = computed(() => (props.views ?? []).filter(v => !isPluginView(v.view)))
const viewLabel = (v: DeclaredView) => v.label || INTERACTIVE_VIEWS[v.view]?.label || v.view
// the built-in views THIS page offers (the registry's `modules`), beside any a plugin declares
const pageViews = computed(() => (props.workbench ? surfaceViews('workbench').map(v => v.key) : moduleViewKeys(props.module))
  .filter(k => !declaredViews.value.some(v => v.view === k)))
// the "+ Plot…" picker's rows: this page's specs, then the plugin-declared views, each filed under its
// own category (plots/plotPicker.ts) — a view is no longer set apart as "Interactive", the picker
// groups by what a plot answers, not by how it is drawn
const pickerOptions = computed<PlotOption[]>(() => [
  ...specs.value.map(s => specOption(s)),
  ...declaredViews.value.map(v => ({
    ...viewOption(v.view, INTERACTIVE_VIEWS[v.view]!), label: viewLabel(v), value: `${VIEW_OPT_PREFIX}${v.view}`,
  })),
  ...pageViews.value.map(k => ({ ...viewOption(k, INTERACTIVE_VIEWS[k]!), value: `${VIEW_OPT_PREFIX}${k}` })),
])
const unusableViewText = computed(() =>
  `Plot not available here: ` +
  unusableViews.value.map(v => v.plugin ? `${v.view} (${v.plugin})` : v.view).join(', '))
// The bag an interactive view receives (docs/UI.md → generic plot-integration interface). Views pick
// their own image out of `imageUids` and keep the rest in their panel state.
//
// A view on the POPULATION rail is part of THIS canvas's comparison and gets the same four things a
// SummaryPanel gets — selection, compare mode + its attributes, pool toggle — exactly as the board
// builds it (`LayoutCanvas.ctxFor`). A self-contained view declares `rail: 'none'` and never sees them.
// Both branches exist because #593 moved the two track plots onto the pops rail: before it, every
// plugin-nameable view was self-contained and this was one object.
const viewContext = (id: number, st: PanelState) => {
  const base = { projectUid: projectUid.value, imageUids: props.imageUids, setUid: setUid.value,
                 vis: panelVis(st) }
  return railFor(String(st.kind)) === 'pops'
    ? { ...base, series: panelSeries(id, st), popTypes: popTypesFor(String(st.kind), props.module),
        compareMode: compareMode.value, groupAttr: panelGroupAttr.value, groupOrder: attrGroups.value, poolGroups: poolGroups.value }
    : base
}

// global/local scope governs BOTH the eye-selection AND the visual properties (like the gating
// PopulationManager): global = one value shared by every plot, local = the active plot's own.
const panelSel = (s: PanelState) => scope.value === 'global' ? gSel.value : s.sel
// The picker shows STAGED selection in manual-apply mode (so ticking an eye updates the row
// immediately even though the plots don't refetch until Apply). Local scope isn't staged.
const pickerSel = computed(() => scope.value === 'global'
  ? (manualApply.value ? stagedSel.value : gSel.value)
  : (activePanel.value?.state.sel ?? []))
// the SAME registry policy the other two hosts read (`singlePopFor`). No plugin-nameable view declares
// it today, but a policy honoured by two hosts out of three is how the three drift apart.
const activeSinglePop = computed(() => {
  const k = activePanel.value?.state.kind
  return !!k && singlePopFor(String(k))
})
const panelVis = (s: PanelState) => scope.value === 'global' ? gVis.value : s.vis
// global → local keeps what's drawn: every plot's own copy starts from the committed global values
const setScope = scopeSetter(scope, () => {
  for (const p of panels.value) { p.state.sel = scopeCopy(gSel.value); p.state.vis = scopeCopy(gVis.value) }
})
const activeVis = computed(() => scope.value === 'global' ? gVis.value : (activePanel.value?.state.vis ?? DEFAULT_VIS))
// the stats test each panel's last result actually ran (`auto` resolves it server-side from the group
// count) — the picker shows the ACTIVE plot's, so the user can see what `auto` chose. Not persisted:
// it's a readout of the current result, not a setting.
const readouts = ref<Record<number, PlotReadout>>({})
// …and an interactive view reports nothing, so its rail reads the settings its registry entry declares
const activeReadout = computed<PlotReadout>(() => {
  const kind = activePanel.value?.state.kind
  return kind ? declaredReadout(viewControls(String(kind))) : (readouts.value[activeId.value] ?? emptyReadout())
})
// the active plot is PRECOMPUTED — its populations come from an analysis run, so the picker says so
// instead of offering eye toggles that do nothing (see isPrecomputedSpec)
const activeIsPrecomputed = computed(() => {
  // An interactive view on the POPS rail consumes the eye-selection (the two track plots do). One on
  // any other rail brings its own data and controls, so the picker says the selection is unused
  // rather than offering toggles that do nothing.
  const kind = activePanel.value?.state.kind
  if (kind) return railFor(String(kind)) !== 'pops' 
  const id = activePanel.value?.state.specId
  const spec = id ? specById.value[id] : null
  return !!spec && isPrecomputedSpec(spec)
})
// WHICH FAMILY the rail is listing, and where the active plot's other families live: a page curates its
// families, so a list of only regions otherwise reads as "this plot can't do gates".
const familyNote = computed(() => {
  const k = activePanel.value?.state.kind
  const elsewhere = k ? familiesElsewhere(String(k), props.module) : []
  const byPage = new Map<string, string[]>()
  for (const f of elsewhere) for (const pg of f.pages) byPage.set(pg, [...(byPage.get(pg) ?? []), f.label])
  return { listed: popTypeLabel({ popType: listedPopType.value, granularity: listedGranularity.value }),
           elsewhere: [...byPage].map(([pg, fams]) => `${fams.join(', ')}: ${pg}`) }
})
function removePanel(id: number) { remove(id); delete readouts.value[id] }

// ── Canvas Share (Kiwi's canvas Share button) ──────────────────────────────
// The two-phase Share flow (selection → annotate → POST) is extracted to `useCanvasShare` so
// every canvas host uses the same machinery. Per-canvas concerns stay here:
// - `buildEnvelope` — how each selected panel is described on the wire (SummaryCanvas puts the
//   FULL panel state on `plotRef.ui` + a `dataSlice` for Claude's read; other canvases carry
//   their own state).
// - `buildPlotSpec` — the address's plotSpec (`multi-panel` with the module tag).
// - `onSaveSuccess` — seed the reshown ref so CaptureViewSurface stays up over the canvas.
// Reshow itself stays inline (below) — zoom-to-source restore is SummaryCanvas-specific
// (`restorePanelsFromCapture` with the reresolvePops policy).
const geomStore = useCanvasPanelsStore()
// Alias so the buildEnvelope serialiser can read the current panels without shadowing the
// `panels` local it builds (mirrors the pre-extraction `panelsSnapshot` trick).
const panelsSnapshot = panels
// the capture's page tag — `workbench` on the Workbench (the reopen routes by it, utils/moduleRoute.ts)
const captureTag = computed(() => props.workbench ? 'workbench' : (props.module ?? 'universal'))
const share = useCanvasShare({
  projectUid: () => projectUid.value,
  canvasKey: () => ckey.value,
  panels: () => panels.value,
  label: () => `${captureTag.value} · plot canvas`,
  // the Workbench adds its set: a single-image panel's data slice carries none, and the reopen needs it
  buildPlotSpec: ({ panelCount }) => ({ specId: 'multi-panel',
    params: { module: captureTag.value, panelCount, ...(props.workbench ? { setUid: setUid.value } : {}) } }),
  buildEnvelope: ({ selected, workspaceOrigin }) => {
    // panels[] — per-panel structure Claude reads to say "the top-left panel is speed for pops B/T."
    // plotRef.ui carries the FULL panel state (measure, groupBy, chartType, sel, vis, …) so a later
    // zoom-to-source restores the panel exactly as it was. `dataSlice.series` is a parallel
    // Claude-facing view of sel (tkey → SeriesTarget); keeping sel on plotRef.ui too is
    // duplication of a small array, cheap next to the composite PNG.
    // uid map from CURRENT segPops, keyed by tkey. Empty uid populations (`/labels`, `/_tracked`,
    // synthetic root) contribute nothing here — those pops have no gating-map identity and restore
    // via path fallback in `reresolvePops`.
    const uidByTkey = new Map<string, string>()
    for (const g of segPops.value) {
      for (const pop of g.populations) {
        if (pop.uid) uidByTkey.set(tkey(pop.popType, g.valueName, pop.path), pop.uid)
      }
    }
    const { x: x0, y: y0 } = workspaceOrigin
    return selected.map((e: SharePanelExported) => {
      const panel = panelsSnapshot.value.find(pp => pp.id === e.id)
      const st = panel?.state as (PanelState | undefined)
      const specId = st?.kind ? String(st.kind) : (st?.specId ?? '')
      const plotRef: Record<string, unknown> = { specId }
      if (st) {
        // `selUids` is a parallel array to `sel`: uid of each picked pop, empty when this pop has
        // no gating-map identity. Consumed on zoom-to-source by `reresolvePops` to survive a pop
        // rename / reparent since capture time.
        const selUids = (st.sel ?? []).map(t => uidByTkey.get(t) ?? '')
        plotRef.ui = { ...st, selUids }
      }
      return {
        panelId: String(e.id),
        position: { x: e.geom.x - x0, y: e.geom.y - y0, w: e.geom.w, h: e.geom.h },
        plotRef,
        dataSlice: {
          imageUids: panelImageUids.value,
          setUid: panelSetUid.value ?? null,
          scope: panelScope.value,
          series: st ? panelSeries(e.id, st) : [],
        },
      }
    })
  },
  onSaveSuccess: (env) => { reshown.value = env },
})
// Composable-owned state exposed to the template (keeps template renames minimal).
const { shareSel, sharePanelHits, pendingShare, shareBusy, shareToast,
        onShareCancel, onShareConfirm, onAnnotateCancel, onAnnotateSave, dismissShareToast } = share

// `beginShare` on the composable clears its own pendingShare; also clear reshown here so a
// live-shared / re-shown frame doesn't sit on top of the selection overlay eating clicks.
// The composable's Kiwi registration wraps this: we watch shareSel.active for the leading edge
// and clear reshown at that instant. Cheap and keeps beginShare's contract single-purpose.
watch(() => shareSel.active.value, on => { if (on) reshown.value = null })

// ── Reshow (Kiwi / Blackboard clicked refocus on a plot capture) ──────────────
// The reshow store carries the envelope in. We mount CaptureViewSurface — the same surface the
// viewer's re-annotate uses — over the plot canvas so the user sees the frozen composite + their
// original marks + any Claude freeform paint targeted at this captureId, all in one place. On
// zoom-to-source we rebuild `panels[]` into the canvas persistence store; on close we drop back
// to the live layout.
const reshowStore = useCaptureReshowStore()
const reshown = ref<CaptureEnvelope | null>(null)
// Consume the bag on mount AND whenever a fresh bag lands. Watching `pending` (not `props.module`)
// is what makes a Kiwi refocus work when the user is ALREADY on this module page — same-route
// `router.push` doesn't remount, so a module-only watch would never fire. `consumeFor` still
// checks the module match, so a bag targeted at another page sits until that page mounts.
watch(() => reshowStore.pending, () => {
  if (props.workbench) return          // the Workbench page consumes its own tag and calls `reshow`
  const env = reshowStore.consumeFor(String(props.module ?? ''))
  if (env) reshown.value = env
}, { immediate: true })
// Show a capture over this canvas — the Workbench page's handoff. A method, not a prop: reopening the
// same capture twice must show it twice, and nothing stale is left behind once the canvas closes it.
function reshow(env: CaptureEnvelope) {
  showCanvas()                         // a capture shows over the canvas
  reshown.value = { ...env }
}
// The agent's units on this canvas's page (utils/workbenchUnits.ts; docs/todo/WORKBENCH_PLAN.md →
// Step 1): each placed once, as a panel built from its board-slot state; the placed ids persist in
// `shared`, so a closed unit stays closed. A redraw (`replaces`) swaps the plot of the panel showing the
// unit it replaces, keeping its place and size and, when the redraw names none, its populations.
// (`redrawState`; the server gives such a redraw the replaced unit's populations for a new panel.) A unit naming its own populations needs local scope,
// flipped through the user's own scope switch, which first gives every open panel a copy of the global
// selection so nothing already drawn changes.
// In the Workbench's Rounds view (docs/todo/WORKBENCH_ROUNDS_PLAN.md → P1) the units show as rounds and
// none lands on the canvas: they are recorded as placed, so going back to the canvas does not cascade
// them; the user pins the ones they want there (`pinUnit`).
function placeAgentUnits(units: readonly WorkbenchUnit[]) {
  if (wbView.value === 'rounds') {
    const placed = Array.isArray(shared.value[PLACED_KEY]) ? shared.value[PLACED_KEY] as string[] : []
    const have = new Set(placed)
    const add = units.map(u => u.id).filter(id => !have.has(id))
    if (add.length) shared.value[PLACED_KEY] = [...placed, ...add]
    return
  }
  const plan = planPlacement(units, shared.value[PLACED_KEY],
                             panelsByUnit(panels.value as unknown as { id: number; state: Record<string, unknown> }[]))
  if (!plan.placed.length) return
  applySteps(plan.steps)
  shared.value[PLACED_KEY] = [...(Array.isArray(shared.value[PLACED_KEY]) ? shared.value[PLACED_KEY] as string[] : []),
                              ...plan.placed]
}
// Each step: a redraw swaps the open panel's plot, anything else is a new panel.
function applySteps(steps: readonly UnitPlacement[]) {
  // only a NEW panel needs local scope for its own populations; a redraw keeps its panel's scope
  if (scope.value === 'global' && unitsNeedLocalScope(steps.filter(s => s.panelId === null).map(s => s.unit))) setScope('local')
  for (const { unit: u, panelId } of steps) {
    const view = u.kind === 'interactive' ? INTERACTIVE_VIEWS[u.ref]?.initialState?.() : undefined
    if (panelId !== null) {
      const p = panels.value.find(q => q.id === panelId)
      // a redraw is new content the user asked for — out of the tray, like a new panel would show
      if (p) { p.state = redrawState(p.state, unitPanelState(u, view), { specId: '', sel: [], vis: defaultVis() }, u.inheritedPops === true) as PanelState; setMinimised(p.id, false); continue }
    }
    add()
    const p = panels.value.at(-1)
    if (p) p.state = { ...p.state, ...unitPanelState(u, view) } as PanelState
  }
}
// Pin from the Rounds view: the unit's panel on the canvas, out of the tray if it is there; a redraw swaps
// the plot of the panel showing the unit it replaces, as on the canvas; anything else is a new panel (an
// older version pinned beside its redraw included: the timeline keeps both).
function pinUnit(u: WorkbenchUnit) {
  const byUnit = panelsByUnit(panels.value as unknown as { id: number; state: Record<string, unknown> }[])
  const open = byUnit.get(u.id)
  const have = open !== undefined ? panels.value.find(q => q.id === open) : undefined
  if (have) { setMinimised(have.id, false); activeId.value = have.id; return }
  const step = planPlacement(agentUnits.value, agentUnits.value.filter(x => x.id !== u.id).map(x => x.id), byUnit)
    .steps.find(s => s.unit.id === u.id)
  applySteps([step ?? { unit: u, panelId: null }])
}
const agentUnits = ref<WorkbenchUnit[]>([])
// a scratch panel shows its kept capture once its thread is parked or resolved (WORKBENCH_ROUNDS Decision 9)
provide(KEPT_CAPTURES_KEY, computed(() => keptCaptures(agentUnits.value)))
const wbView = computed(() => (props.workbench ? workbenchView(shared.value) : 'canvas'))
function showCanvas() { showCanvasView(shared.value) }
const viewOptions = [{ value: 'canvas', label: 'Canvas' }, { value: 'rounds', label: 'Rounds' }]
const pinnedUnits = computed(() => new Set(panelsByUnit(panels.value as unknown as { id: number; state: Record<string, unknown> }[]).keys()))
const patchShared = (patch: Record<string, unknown>) => { Object.assign(shared.value, patch) }
// a Share (Kiwi's included) selects on the canvas: show it as it starts
watch(() => shareSel.active.value, on => { if (on) showCanvas() })
// The page these units belong to: the Workbench, or this module page (none for a canvas with no module).
const unitPage = computed(() => (props.workbench ? 'workbench' : props.module) || null)
// Read on mount, on a set switch, on coming back on screen and on `canvas:changed` for this set and
// page. Only while on screen: a <KeepAlive>-hidden page sharing this key (the Chain page shows
// Segment's canvas) must not place the same units a second time; it reads them when shown. A reply for
// a set the user has since left is dropped.
async function fetchAgentUnits() {
  const pu = projectUid.value, sid = setUid.value, page = unitPage.value
  if (!pu || !sid || !page || !onScreen.value) return
  const raw = await getJson('/api/canvas/units', { query: { projectUid: pu, setUid: sid, page } })
    .catch(() => null)                    // logged by the client; the canvas stays as the user left it
  if (sid !== setUid.value || pu !== projectUid.value || !onScreen.value) return
  const units = parseWorkbenchUnits(raw)
  agentUnits.value = units
  plotNotes.setUnitReplaces(replacesOf(units))
  placeAgentUnits(units)
}
// A note on an agent unit shows on the panel that draws it (stores/plotNotes.ts): tell the store which
// unit each panel here shows, whenever the panels change.
const plotNotes = usePlotNotesStore()
watch(() => panelUnitIds(ckey.value, panels.value as unknown as { id: number; state: Record<string, unknown> }[]),
      map => plotNotes.setPanelUnits(`${ckey.value}:`, map), { immediate: true })
// "Send to board" (utils/workbenchUnits.ts → boardFromCanvas): this canvas's plots, in the rows they sit
// in, as the Analysis board would hold them; `sendToBoard` below makes the board.
// `noted`: how many of the plots it sends carry open notes (the notes stay on this canvas).
function boardSnapshot() {
  const ids: string[] = []
  const boxes = panels.value.flatMap(p => {
    const id = `${ckey.value}:${p.id}`
    const geom = geomStore.getGeom(id)
    if (!geom) return []
    ids.push(id)
    return [{ state: p.state as unknown as Record<string, unknown>, geom }]
  })
  const board = boardFromCanvas(boxes, v => !!INTERACTIVE_VIEWS[v]?.analysisBoard, shared.value)
  const noted = board.sent.filter(i => plotNotes.forPanel(ids[i]).some(n => n.status === 'open')).length
  return { ...board, noted }
}
// The board is named `<set> · <page>`: the page's menu label, or the export title for a page with none.
const pageLabel = computed(() => {
  if (props.workbench) return 'Workbench'
  const route = props.module ? moduleRouteFor(props.module) : null
  return route ? navLabelFor(NAV_GROUPS, route) : exportTitle.value
})
const { sendToBoard: makeBoard } = useSendToBoard()
function sendToBoard() {
  const setName = project.sets.find(s => s.uid === setUid.value)?.name ?? 'Plots'
  makeBoard(boardSnapshot(), setName, pageLabel.value)
}

// "Send to Workbench" (a module page's plot, utils/workbench.ts → sendPanelToWorkbench): a copy on the
// set's Workbench canvas, drawing the populations it draws here. Module pages only: not the Workbench
// itself, not a board; a view only if the Workbench offers it.
const canSendToWorkbench = computed(() => !props.workbench && ckey.value.startsWith('summary:') && !!setUid.value)
const sendable = (st: PanelState) => canSendToWorkbench.value && (!st.kind || !!INTERACTIVE_VIEWS[String(st.kind)]?.workbench)
function sendToWorkbench(p: { id: number; state: PanelState }) {
  const key = workbenchCanvasKey(setUid.value)
  const target = geomStore.ensure(key) as unknown as Parameters<typeof sendPanelToWorkbench>[0]
  const boxes = target.panels.flatMap(q => { const g = geomStore.getGeom(`${key}:${q.id}`); return g ? [g] : [] })
  const { id, box } = sendPanelToWorkbench(target, p.state, { sel: panelSel(p.state), vis: panelVis(p.state) },
                                           geomStore.getGeom(`${ckey.value}:${p.id}`) ?? null, boxes)
  if (box) geomStore.setGeom(`${key}:${id}`, box)
  showCanvasView(geomStore.ensure(key).shared)   // it landed on the canvas, so that is what opens
  useToast().add({ severity: 'success', summary: 'Sent to the Workbench', life: 3000 })
}
defineExpose({ reshow, placeAgentUnits })

// MCP `set_plot_view` `pops`: one plot's own populations. On a global-scope canvas the user's own scope
// switch runs first, giving every plot a copy of the global selection, so nothing else drawn changes.
function setPanelPops(p: { state: PanelState }, sel: string[]) {
  if (scope.value === 'global') setScope('local')
  p.state.sel = sel
}

// MCP `arrange_plots`: rows of this canvas's panels, laid out as Tile lays them (api/src/viewer_request.jl).
// Only while this page is on screen: a <KeepAlive>-hidden page keeps its canvas mounted, may share the
// key (the Whiteboard QC canvas and the Segment page), and measures a 0×0 box — the same gating the
// panels' own `plot:request` answers have (stores/canvasPanelExports.ts).
const ws = useWsStore()
const onScreen = ref(true)
onActivated(() => { onScreen.value = true })
onDeactivated(() => { onScreen.value = false })
function onArrange(data: Record<string, unknown>) {
  // over Rounds there is no canvas to lay out; another tab showing it answers
  if (!onScreen.value || wbView.value === 'rounds') return
  const req = arrangeRequestFor(data, ckey.value, meta.current?.uid ?? '')
  if (!req) return
  replyToRequest(req.requestId, arrangeRows(req.rows))
}
ws.on('plot:request', onArrange)
onScopeDispose(() => ws.off('plot:request', onArrange))
const onCanvasChanged = (frame: unknown) => {
  const f = frame as { projectUid?: string; setUid?: string; page?: string }
  if (f.projectUid === projectUid.value && f.setUid === setUid.value && f.page === unitPage.value) void fetchAgentUnits()
}
ws.on('canvas:changed', onCanvasChanged)
onScopeDispose(() => ws.off('canvas:changed', onCanvasChanged))
watch(ckey, () => { void fetchAgentUnits() }, { immediate: true })
onActivated(() => { void fetchAgentUnits() })
// Address bag CaptureViewSurface expects.
const reshownAddress = computed(() => resolveStoredAddress(reshown.value?.address, projectUid.value))
const reshownAddressLine = computed(() => {
  const panelsN = (reshown.value?.panels?.length) ?? 0
  const mod = captureTag.value
  return panelsN > 0 ? `${mod} · ${panelsN} panels` : `${mod} · plot canvas`
})
function onReshowClose() { reshown.value = null }
function onReshowReannotate(payload: { captureId: string; frameDataUrl: string; overlay: OverlayMark[]; notes: string }) {
  // The refined capture replaces the reshow — the user is now looking at the newer version.
  if (!reshown.value) return
  reshown.value = { ...reshown.value,
    captureId: payload.captureId, frame: payload.frameDataUrl,
    overlay: payload.overlay, notes: payload.notes }
}
function onReshowZoomToSource() {
  // Restore the panels underneath. Uses the envelope's `panels[]` — pure translation, no fresh
  // fetches. Drops the reshow surface after so the user is looking at the live restored layout.
  const env = reshown.value
  if (!env) return
  const captured = Array.isArray(env.panels) ? env.panels as unknown[] : []
  const cps: CapturedPanel[] = []
  for (const raw of captured) {
    if (!raw || typeof raw !== 'object') continue
    const p = raw as Record<string, unknown>
    const pos = p.position as { x?: number; y?: number; w?: number; h?: number } | undefined
    if (!pos || typeof pos.x !== 'number' || typeof pos.y !== 'number'
             || typeof pos.w !== 'number' || typeof pos.h !== 'number') continue
    cps.push({
      panelId: String(p.panelId ?? ''),
      position: { x: pos.x, y: pos.y, w: pos.w, h: pos.h },
      plotRef: p.plotRef as CapturedPanel['plotRef'],
      dataSlice: p.dataSlice as CapturedPanel['dataSlice'],
    })
  }
  const buildState = (cp: CapturedPanel): PanelState => {
    // Rebuild a `PanelState` from the captured `plotRef.ui` — which now carries the FULL
    // configuration (sel + vis included). A zoom-to-source lands the panels with populations
    // already picked and vis (log axes, bin widths, …) preserved. Fallbacks cover legacy
    // captures written before `sel`/`vis` were preserved.
    //
    // `reresolvePops` rebinds captured `sel` tkeys against the CURRENT segPops. Two-pass: pop uids
    // first (survives a rename / reparent since capture time), path fallback second (needed when
    // uid isn't in the current image or the capture predates uid capture). See
    // `plots/reresolvePops.ts` for the full matching policy.
    const specId = String(cp.plotRef?.specId ?? '')
    const ui = (cp.plotRef?.ui as Partial<PanelState> & { selUids?: unknown }) ?? {}
    const capSel = Array.isArray(ui.sel) ? ui.sel : []
    const capUids = Array.isArray(ui.selUids) ? (ui.selUids as unknown[]).map(u => String(u ?? '')) : []
    return {
      ...ui,
      // an interactive panel's plotRef names its KIND; the panel's own specId rides in `ui`
      specId: typeof ui.specId === 'string' ? ui.specId : specId,
      sel: reresolvePops(capSel, capUids, segPops.value),
      vis: ui.vis ? { ...defaultVis(), ...ui.vis } : defaultVis(),
    } as PanelState
  }
  if (props.workbench) mergePanelsFromCapture<PanelState>(geomStore, ckey.value, cps, buildState, env.workspaceOrigin,
    st => ({ ...st, vis: { ...defaultVis(), ...(st.vis ?? {}) } }))
  else restorePanelsFromCapture<PanelState>(geomStore, ckey.value, cps, buildState, env.workspaceOrigin)
  dropRetiredPanels()
  reshown.value = null
}

// Close all must drop the readouts too — they are keyed by panel id, and a stale entry would be
// re-adopted by the next panel that reuses a freed id (`activeReadout` reads this map by id).
function removeAllPanels() { removeAll(); readouts.value = {} }
function toggleTarget(valueName: string, pop: string, pt: string) {
  const k = tkey(pt, valueName, pop)
  const next = (cur: string[]) => toggleSelected(cur, k, { single: activeSinglePop.value })
  if (scope.value === 'global') {
    // manual-apply mode: stage the toggle; plots stay on the committed gSel until Apply is pressed.
    // See useSummaryData `manualApply` — the opt-in trickle escape hatch for users with many pops.
    if (manualApply.value) stagedSel.value = next(stagedSel.value)
    else gSel.value = next(gSel.value)
  } else if (activePanel.value) activePanel.value.state.sel = next(activePanel.value.state.sel)
}
// the picker's plot-order strip: the same selection, re-ordered (or with a chip clicked off)
function reorderTargets(keys: string[]) {
  if (scope.value === 'global') {
    if (manualApply.value) stagedSel.value = [...keys]
    else gSel.value = [...keys]
  } else if (activePanel.value) activePanel.value.state.sel = [...keys]
}
// the policy can change under an existing selection when the ACTIVE panel changes — narrow rather than
// let a single-population plot draw one of several and say nothing
watch(activeSinglePop, single => {
  if (!single) return
  if (scope.value === 'global') {
    gSel.value = narrowToSingle(gSel.value)
    // narrow the staged set too, or Apply puts the dropped pops back on a single-pop plot
    if (manualApply.value) stagedSel.value = narrowToSingle(stagedSel.value)
  } else if (activePanel.value) activePanel.value.state.sel = narrowToSingle(activePanel.value.state.sel)
})
function setVis(patch: Partial<VisProps>) {
  if (scope.value === 'global') gVis.value = { ...gVis.value, ...patch }
  else if (activePanel.value) activePanel.value.state.vis = { ...activePanel.value.state.vis, ...patch }
}
// a panel's series = its selected target keys parsed back into {valueName, pop}
// keyed by PANEL ID (panels are free-floating, not slot-indexed) — see seriesMemo
const memoSeries = seriesMemo<number>()
const panelSeries = (id: number, s: PanelState): SeriesTarget[] => memoSeries(id, panelSel(s))

function addPanel(value: string) {
  if (!value) return
  add()
  const p = panels.value.at(-1)
  if (!p) return
  if (value.startsWith(VIEW_OPT_PREFIX)) {
    const kind = value.slice(VIEW_OPT_PREFIX.length)
    p.state = { ...p.state, ...(INTERACTIVE_VIEWS[kind]?.initialState?.() ?? {}), kind }
  } else p.state.specId = value
}

// Duplicate a panel: new panel with a deep copy of the source's state (spec, series selection,
// chart type/measure/groupBy/vis) — so the user can change one thing (e.g. measure speed → angle).
// `duplicate` also copies the source's size, offset so both stay visible.
function duplicatePanel(src: { id: number; state: PanelState }) {
  duplicate(src.id)
  const p = panels.value.at(-1)
  if (p) p.state = { ...userCopy(src.state), sel: [...src.state.sel], vis: { ...src.state.vis } }
}

// "Show series": explode this panel by measurement — one duplicate per selected measure, so all the
// track measurements (speed, displacement, straightness, …) are visible side by side instead of
// flipping the single measure dropdown. Same deep-clone as duplicatePanel, overriding `measure`;
// `duplicate(id, n)` gives every copy the source's size and lays the set out beside it — no Tile,
// which would resize every plot (source included) to the grid cell.
function explodePanel(src: { id: number; state: PanelState }, measures: string[]) {
  if (!measures.length) return
  const ids = duplicate(src.id, measures.length)
  ids.forEach((id, i) => {
    const p = panels.value.find(x => x.id === id)
    if (p) p.state = { ...userCopy(src.state), sel: [...src.state.sel], vis: { ...src.state.vis }, measure: measures[i] }
  })
}

// useSummaryData prunes the GLOBAL selection when pops vanish; prune each panel's LOCAL selection here.
// Uses the SAME uid-aware remap (`localSelRemap`) as the global prune, so a rename carries a local
// highlight over to the pop's new tkey instead of silently dropping it.
watch(segPops, () => {
  const remap = localSelRemap.value
  for (const p of panels.value) p.state.sel = remap(p.state.sel)
})
</script>

<template>
  <div class="summary-canvas">
    <div v-if="!imageUid" class="cc-empty-inline cc-empty-pane">Select images above to plot</div>
    <template v-else>
      <div class="sc-bar cc-row cc-row-loose">
        <ChipSelect v-if="workbench" variant="segmented" :options="viewOptions" :model-value="wbView"
                    :disabled="shareSel.active.value || !!pendingShare"
                    aria-label="Workbench view" v-tooltip.bottom="'The canvas, or the agent\'s figures by round'" @update:model-value="v => patchShared({ [VIEW_KEY]: v })" />
        <!-- everything below acts on the canvas: not while the Rounds view stands in for it -->
        <template v-if="wbView !== 'rounds'">
          <PlotPicker :options="pickerOptions" @pick="addPanel" />
          <!-- compare cluster: mode + (by attribute) its attribute selects, kept tight in one group -->
          <!-- the row's tip belongs on the mode select (the control it describes, and the only one here
               without its own); on the container it fired over the attribute selects too -->
          <div v-if="canCompare" class="sc-compare">
            <span class="sc-lbl">compare</span>
            <select v-model="compareMode" class="sc-cmp"
                    v-tooltip.bottom="'How to compare across the selected images'">
              <option value="image">this image</option>
              <option value="per_image">per image</option>
              <option value="summarised">pooled</option>
              <option value="by_attr" :disabled="!setAttrs.length">by attribute</option>
            </select>
            <template v-if="compareMode === 'by_attr'">
              <select v-model="compareAttr" class="sc-attr" v-tooltip.bottom="'Attribute to group by'">
                <option v-for="a in setAttrs" :key="a.name" :value="a.name">{{ a.name }}</option>
              </select>
              <template v-if="attrOptions2.length">
                <span class="sc-x">×</span>
                <select v-model="compareAttr2" class="sc-attr" v-tooltip.bottom="'Optional second attribute to combine (e.g. Treatment × Mouse)'">
                  <option value="">none</option>
                  <option v-for="a in attrOptions2" :key="a.name" :value="a.name">{{ a.name }}</option>
                </select>
              </template>
            </template>
            <button v-if="designMarkState" class="cc-btn cc-btn-bare cc-btn-icon cc-btn-dense design-mark"
                    :class="`design-mark-${designMarkState.state}`" aria-label="Experiment design"
   v-tooltip.bottom="designMarkState.tip" @click="useDesignCompare">
              <i class="pi pi-bullseye" />
            </button>
            <DotsSelect v-model="canvasDots" :levels="dotsLevels" :design-n="dotsLevels.find(l => l.value === 'replicate')?.label" />
          </div>
          <CcToggle class="sc-pool" v-model="poolGroups" label="pool to groups"
            v-tooltip.bottom="'Pool populations and images — one series per Split-by group'" />
          <CanvasArrangeButtons :count="panels.length" :cols="tileCols" :snap="snap"
                                @update:cols="tileCols = $event" @update:snap="snap = $event"
                                @tile="arrangeGrid(tileCols)" @cascade="arrangeCascade"
                                @close-all="removeAllPanels" />
          <CanvasExportMenu :canvas-key="ckey" :panels="panels" :title="exportTitle" :source="module ?? 'analysis'" />
          <div class="cc-btn-group">
            <button class="cc-btn cc-btn-bare cc-btn-icon" :disabled="!panels.length"
                    @click="sendToBoard" v-tooltip.bottom="'Send these plots to a new Analysis board'">
              <i class="pi pi-clone" />
            </button>
          </div>
          <div class="cc-btn-group">
            <button class="cc-btn cc-btn-bare cc-btn-icon" :class="{ 'cc-btn-on cc-btn-on-tint': showManager }"
                    @click="showManager = !showManager"
                    v-tooltip.bottom="showManager ? 'Hide the population picker' : 'Show the population picker'">
              <i class="pi pi-sitemap" />
            </button>
          </div>
          <CanvasZoomControl :zoom="zoom" @update:zoom="setZoom" @fit-width="fitWidth" @fit-height="fitHeight" @reset="resetZoom" />
          <CanvasTray />
          <!-- A declared view that resolves to nothing: say which id, and which plugin asked for it.
               Silently dropping it from the picker is the failure Decision 11 exists to avoid. -->
          <PlotNotice v-if="unusableViews.length" :text="unusableViewText"
                      tip="The plugin names a plot this Cecelia does not offer — update the plugin, or ask its author." />
          <span v-if="!specs.length && !declaredViews.length && !pageViews.length" class="sc-hint cc-muted cc-fs-xs">No plot types available for this module yet.</span>
          <span v-else-if="specs.length" class="sc-hint cc-muted cc-fs-xs">eye-select populations to plot · drag plots by their title</span>
        </template>
        <LinkedSelectionClear />
      </div>
      <WorkbenchRounds v-if="wbView === 'rounds'" :units="agentUnits" :project-uid="projectUid" :shared="shared"
                       :pinned="pinnedUnits" @patch="patchShared" @pin="pinUnit" />
      <FloatingCanvasHost v-else :bind-canvas="bindCanvas" :bind-zoom="bindZoom" :workspace-style="workspaceStyle" :host-style="hostStyle">
        <template v-for="(p, i) in panels" :key="`${ckey}:${p.id}`">
          <InteractivePanel v-if="p.state.kind" :index="i" :arrange="p.arrange"
                            :active="p.id === activeId" :view="p.state.kind"
                            :context="viewContext(p.id, p.state)" :state="p.state" :duplicable="true"
                            :persist-key="`${ckey}:${p.id}`" :sendable="sendable(p.state)"
                            @activate="activeId = p.id" @remove="removePanel(p.id)"
                            @duplicate="duplicatePanel(p)" @to-workbench="sendToWorkbench(p)" />
          <SummaryPanel v-else-if="specById[p.state.specId]" :index="i" :arrange="p.arrange"
                        :active="p.id === activeId" :spec="specById[p.state.specId]"
                        :project-uid="projectUid" :image-uid="imageUid"
                        :set-uid="panelSetUid" :image-uids="panelImageUids" :scope="panelScope"
                        :group-attr="panelGroupAttr" :group-order="attrGroups" :replicate-attrs="designReplicate" :unit-attrs="designUnit" :canvas-stat-unit="canvasDots" :uid-replicate="designUidReplicate"
                        :series="panelSeries(p.id, p.state)" :series-color="seriesColor" :vis="panelVis(p.state)"
                        :ui="p.state" :collapse-series="poolGroups"
                        :reload-token="panelReloadToken(panelSeries(p.id, p.state))" :persist-key="`${ckey}:${p.id}`" :any-pop-change="anyPopChange"
                        @activate="activeId = p.id" @remove="removePanel(p.id)"
                        @duplicate="duplicatePanel(p)" @explode="explodePanel(p, $event)"
                        :sendable="sendable(p.state)" @to-workbench="sendToWorkbench(p)"
                        :own-pops="true" @set-pops="setPanelPops(p, $event)" :keep-missing-picks="workbench"
                        @readout="readouts[p.id] = $event" />
        </template>
        <!-- Share mode: dim veil + drag/click selection + toolbar. Inside the zoom workspace so
             its SVG coords are in the same workspace-CSS-px frame the panels' geoms are in. -->
        <CanvasSelectionOverlay v-if="shareSel.active.value"
                                :panels="sharePanelHits"
                                :selection="shareSel"
                                :address-line="`${captureTag} · plot canvas`"
                                @cancel="onShareCancel" @share="onShareConfirm" />
        <!-- Annotate mode (Phase 2): frozen composite + DrawSurface tools + palette + labels,
             using the SAME FrameAnnotator the viewer's re-annotate flow does. Save fires the
             POST; Cancel drops the composite and leaves the canvas as it was. Gated on `!reshown`
             so an old shared frame can't sit on top of the annotator (both at z:40; later DOM
             would win and eat clicks). `beginShare` also clears `reshown` up front. -->
        <FrameAnnotator v-if="pendingShare &amp;&amp; !reshown"
                        :frame-data-url="pendingShare.composite"
                        :address-line="`${captureTag} · ${pendingShare.panels.length} panels`"
                        :busy="shareBusy"
                        v-model:attach-to-kiwi="share.captureDest.attachToKiwi.value"
                        v-model:send-to-paired="share.captureDest.sendToPaired.value"
                        @save="onAnnotateSave" @cancel="onAnnotateCancel" />
        <!-- Reshow mode: same CaptureViewSurface the viewer uses. Mounts over the plot canvas,
             shows the frozen composite + user marks + any Claude freeform paint targeted at this
             captureId. Pencil = re-annotate (chained capture, panels[] inherited via
             extraPostFields). Zoom-to-source = restore the panel layout underneath. Gated on
             `!pendingShare` for symmetry with FrameAnnotator's `!reshown` guard. -->
        <CaptureViewSurface v-if="reshown &amp;&amp; !pendingShare"
                            :project-uid="projectUid"
                            :capture-id="reshown.captureId"
                            :frame-data-url="reshown.frame"
                            :overlay="reshown.overlay"
                            :notes="reshown.notes"
                            :address="reshownAddress"
                            :address-line="reshownAddressLine"
                            surface="plot"
                            :extra-post-fields="reshown.panels ? { panels: reshown.panels } : {}"
                            :show-zoom-to-source="!!(reshown.panels && reshown.panels.length)"
                            @close="onReshowClose"
                            @reannotate="onReshowReannotate"
                            @zoom-to-source="onReshowZoomToSource" />
        <!-- Post-Save toast: FrameAnnotator dismisses on Save, taking the "paste to Claude" hint
             with it, so surface the outcome inside the plot canvas for a few seconds — same role
             ViewerWindow's `.vw-share-chip` plays for viewer captures. In the host's `overlay`
             slot (inside `.floating-canvas`, outside the zoom transform) so the workspace CSS
             transform can't scale the chip along with the panels. -->
        <template #overlay>
          <div v-if="shareToast" class="cc-hud-chip cc-hud-chip-corner"
               :class="{ 'cc-hud-chip-error': shareToast.kind === 'fail' }">
            <i :class="['pi', shareToast.kind === 'ok' ? 'pi-clipboard' : 'pi-exclamation-triangle']" />
            <span>{{ shareToast.message }}</span>
            <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro cc-hud-chip-dismiss"
                    @click="dismissShareToast" v-tooltip.top="'Dismiss'"
                    aria-label="Dismiss share notice"><i class="pi pi-times" /></button>
          </div>
          <!-- Floating population picker: `position: absolute` on the undocked CanvasSidePanel
               anchors it to the nearest positioned ancestor, so it stays in the overlay slot
               (inside `.floating-canvas`) alongside the share chip — not below the host. -->
          <SeriesPicker v-if="showManager" :family-note="familyNote" :tracks="isTrackFamily(listedPopType)" :groups="segPops" :selected="pickerSel" :scope="scope" :vis="activeVis"
                        :readout="activeReadout" :selection-unused="activeIsPrecomputed"
                        :manual-apply="manualApply" :staged-change-count="stagedChangeCount"
                        :has-staged="hasStaged" :reloadable="true"
                        @toggle="toggleTarget" @reorder="reorderTargets"
                        :attr-groups="attrGroups" @reorder:attrs="setAttrOrder" @update:scope="setScope" @update:vis="setVis"
                        @update:manualApply="manualApply = $event"
                        @apply:staged="applyStaged" @discard:staged="discardStaged"
                        @reload="reload" />
        </template>
      </FloatingCanvasHost>
    </template>
  </div>
</template>

<style scoped>
.summary-canvas { display: flex; flex-direction: column; height: 100%; min-height: 80vh; }
.sc-bar { padding: 8px 4px; font-size: var(--cc-fs-sm); flex-shrink: 0; }
.sc-bar label { display: flex; align-items: center; gap: 6px; color: var(--cc-text-dim); }
/* compare cluster: one tight group so the mode + attribute selects read as a unit */
.sc-compare { display: inline-flex; align-items: center; gap: 6px; color: var(--cc-text-dim);
  padding: 2px 8px; border: 1px solid var(--cc-border); border-radius: var(--cc-radius-md); }
.sc-lbl { font-size: var(--cc-fs-xs); opacity: 0.8; }
.sc-cmp { min-width: 8rem; }
.sc-attr { min-width: 5.5rem; max-width: 8rem; }   /* short attribute names — no need for 9rem */
.sc-x { opacity: 0.6; }
.sc-hint { opacity: 0.7; margin-left: auto; }

.design-mark-follows { cursor: default; }
.design-mark-differs { color: var(--cc-sev-warn); }
</style>
