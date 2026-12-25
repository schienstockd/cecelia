<!--
  Gating workspace below the image table — the ONE gating canvas, reused for both flow gating (Gate
  page, popType="flow") and track-property gating (Tracking page, popType="track"). Page-level
  controls: segmentation (value_name) select + a "+ Plot" button (no fixed count). Plots are
  free-floating, draggable, resizable boxes (GatePlotPanel → CanvasPanel) added/removed dynamically;
  each has a "−" to remove itself. The floating PopulationManager sits on top. Per-plot state
  (displayed parent, local highlight) is owned here keyed by a stable id (via useCanvasPanels), so
  the manager can drive the ACTIVE plot.

  popType only changes (a) the data source the store/API reads (flow cells vs the per-track table —
  handled server-side) and (b) the viewer overlay: flow offers cell-selection linked brushing
  (transient pops) + Points layers; track offers a "Show tracks" push (viewer Tracks layers). The
  panel/manager components and the workspace logic (useCanvasPanels: add/remove, Tile/Cascade,
  active panel) are shared as-is — no track-specific clone.
-->
<script setup lang="ts">
import { scopeCopy, scopeSetter } from '../../utils/scopeSwitch'
import { isTrackFamily } from '../../plots/popTypeRegistry'
import { DOT_R } from '../../plots/density'
import type { RenderMode } from '../../components/plots/RenderModeToggle.vue'
import { toggleSelected, narrowToSingle, addSelected } from '../../utils/selection'
import { addBypassingStaging } from '../../utils/manualApplyStaging'
import { remapPopKeys, watchPopRenames } from '../../utils/popRenameRemap'
import { remapOverlays, type GateOverlay } from '../../plots/gateOverlays'
import type { HistScale } from '../../plots/histGeometry'
import { watchAppearingTransientPops } from '../../utils/transientPopHighlight'
import { usePopSelectionMode } from '../../composables/usePopSelectionMode'
import { ref, computed, watch, onMounted, onBeforeUnmount } from 'vue'
import { useCanvasPanelsStore } from '../../stores/canvasPanels'
import { gateGroups, groupsToward, definingPlotState, narrowingPops, tickSignature } from '../../utils/gateHierarchy'
import { useViewerStore, type TrackHighlight, type PickHighlight } from '../../stores/viewer'
import { assistantMarkOn } from '../../utils/viewer/markLifetime'
import { escapeClearsSelection } from '../../utils/typingTarget'
import { useWindowListener } from '../../composables/useKeepAlive'
import CanvasArrangeButtons from '../../components/canvas/CanvasArrangeButtons.vue'
import CanvasExportMenu from '../../components/canvas/CanvasExportMenu.vue'
import CellSelectionTools from '../../components/CellSelectionTools.vue'
import { provideGatingStore } from '../../stores/gating'
import { useProjectStore } from '../../stores/project'
import { useProjectMetaStore } from '../../stores/projectMeta'
import { openViewerWindow } from '../../utils/viewerWindow'
import { useFloatingCanvas } from '../../composables/useFloatingCanvas'
import FloatingCanvasHost from '../../components/canvas/FloatingCanvasHost.vue'
import CanvasTray from '../../components/canvas/CanvasTray.vue'
import { useViewState } from '../../composables/useViewState'
import GatePlotPanel from './GatePlotPanel.vue'
import InteractivePanel from '../../components/canvas/InteractivePanel.vue'
import { isInteractiveView, pageViews, migrateViewKey, railFor, popTypesFor, singlePopFor }
  from '../../components/canvas/interactiveViews'
import PlotPicker from '../../components/canvas/PlotPicker.vue'
import SeriesPicker from '../../components/canvas/SeriesPicker.vue'
import { fetchSegmentationPops, type PopsQuery } from '../../plots/populations'
import { latestRun } from '../../utils/debouncedLatest'
import { granularityFor } from '../../plots/popTypes'
import { usePopFamily } from '../../composables/usePopFamily'
import { tkey, seriesMemo } from '../../plots/series'
import { useDataRefresh } from '../../composables/useDataRefresh'
import type { SegmentationPops } from '../../plots/types'
import { readCanvasTrackSelection, EMPTY_TRACK_SELECTION, type CanvasTrackSelection }
  from '../../lib/trackSelection'
import GatePairsPanel from './GatePairsPanel.vue'
import PopulationManager from '../../components/canvas/PopulationManager.vue'
import CanvasZoomControl from '../../components/canvas/CanvasZoomControl.vue'
import GatingCopyDialog from './GatingCopyDialog.vue'
import type { FlatPop } from '../../stores/gating'
import CanvasSelectionOverlay from '../../components/canvas/CanvasSelectionOverlay.vue'
import FrameAnnotator from '../../components/FrameAnnotator.vue'
import CaptureViewSurface from '../../components/CaptureViewSurface.vue'
import { useCaptureReshowStore } from '../../stores/captureReshow'
import { resolveStoredAddress } from '../../utils/captureAddress'
import type { CaptureEnvelope } from '../../utils/kiwiCaptures'
import { useCanvasShare, type SharePanelExported } from '../../composables/useCanvasShare'

const props = withDefaults(defineProps<{
  imageUid: string | null
  popType?: string
  orderedUids?: string[]                        // visible images in table order (for prev/next)
  selectUids?: (uids: string[]) => void          // drive the table selection (ModuleLayout)
}>(), { popType: 'flow', orderedUids: () => [] })
const isTrack = computed(() => props.popType === 'track')
// this page's own gating store (Gate: flow, Track: track) — see provideGatingStore
const g = provideGatingStore(props.popType)

// Claude's rings on these plots (`mark_cells` / `mark_tracks` / `select_on_plot`, drawn by
// GateScatterCell) lapse at their TTL; this is the "not now" — a button + Escape, the same gesture
// as BehaviourModule's selection clear. Only the assistant's mark: a user's pick is not ours to drop.
const viewer = useViewerStore()
const assistantMark = computed(() =>
  assistantMarkOn<TrackHighlight | PickHighlight>(isTrack.value ? viewer.trackHighlight : viewer.pickHighlight, props.imageUid))
const assistantMarkCount = computed(() => {
  const m = assistantMark.value
  return !m ? 0 : 'trackIds' in m ? m.trackIds.length : m.labels.length
})
function clearAssistantMark() {
  if (!assistantMark.value) return
  if (isTrack.value) viewer.setTrackHighlight(null)
  else viewer.setPickHighlight(null)
}
useWindowListener('keydown', e => {
  if (!escapeClearsSelection(e, !!assistantMark.value)) return
  clearAssistantMark()
  e.preventDefault()   // used — the maximised-layout Esc (usePlotFullscreen) yields to it
})
const project = useProjectStore()

// ── Scope ─────────────────────────────────────────────────────────────────────
// EVERY manager option (highlighted pops, gate labels, line width, axis) obeys this:
// GLOBAL → one shared value applied to all plots; LOCAL → the active plot's own value.
// per-plot copies of every scoped option (used when scope = 'local')
// per-plot copies also carry the axis config (channels/transforms/render mode) so those persist per
// plot across navigation — like the summary panels' `ui` bag. Bare refs in the panel reset on remount.
type GateKind = 'linear' | 'log' | 'asinh' | 'logicle'
// A panel is either a single gate scatter (default, drawable) or a read-only channel-pairs matrix.
// `channels` is the pairs plot's selected list; the single plot ignores it (and vice-versa for x/y).
// index signature so a panel's state is assignable to the generic InteractivePanel's
// `Record<string, unknown>` state (the correction view reads its own keys) — as in ClusterPlots.
interface PlotState { [key: string]: unknown; kind: string; parent: string; hl: string[]; lineWidth: number; labels: boolean; fromZero: boolean; dotSize: number
  x: string; y: string; xt?: GateKind; yt?: GateKind; renderMode: RenderMode; channels: string[]
  // an asinh cofactor the user set, or the one the opened gate was drawn with (unset = auto)
  xcof?: number; ycof?: number; zcof?: number
  // colour-by (single plot): the third measure painted as the dot colour, and its ramp scale.
  // Unset like xt/yt so the panel's per-measure transform default fires (see the comment on ckey).
  z?: string; zt?: GateKind
  // "All gates" mode: the gate group (utils/gateHierarchy) this plot was laid out for. Unset = a plot
  // the user added, which the mode never removes.
  gateGroup?: string
  // populations of other images / segmentations drawn on this plot (plots/gateOverlays.ts) — local to
  // the plot, never scoped like `hl` — and a histogram's y scale and stagger
  overlays?: GateOverlay[]; histScale?: HistScale; histOffset?: number }
// Per-image + segmentation: gating populations are per-value_name, so each (image, segmentation) keeps
// its own plots/parents/highlights and the canvas rebinds when either the image or the segmentation
// (g.valueName) changes.
// Page-local vn — the segmentation this page ASKS for: the source of truth for its ckey, toolbar and
// load(). Seeded from the per-(popType, image) memory below, so a (re)mount opens the canvas you left
// straight away, before the server has answered. `pageVn` only changes on:
//   1) user pick from the toolbar
//   2) the server-resolved fallback from `load()` (an unknown vn falls back to the active one)
const pageVn = ref<string>(
  (props.imageUid && typeof localStorage !== 'undefined')
    ? (localStorage.getItem(`cc.gate.lastVn.${props.popType}.${props.imageUid}`) || g.valueName)
    : g.valueName
)
const ckey = computed(() => `gate:${props.popType}:${props.imageUid ?? 'none'}:${pageVn.value}`)
const exportTitle = computed(() => `Gating plots (${props.popType})`)
// The page's own settings (scope, ticks, line width, rail shown, …) live in the (image, segmentation)
// canvas's bag whichever set of plots is on screen, so "All gates" swaps the PLOTS and nothing else.
const panelsStore = useCanvasPanelsStore()
watch(ckey, k => panelsStore.ensure(k), { immediate: true })
const pageShared = computed<Record<string, unknown>>({
  get: () => panelsStore.ensure(ckey.value).shared,
  set: v => { panelsStore.ensure(ckey.value).shared = v },
})
// "All gates": one plot per gate group, on a canvas of its own (`…:tree`), so turning it off brings
// back the plots the user built, untouched
const allGates = computed<boolean>({ get: () => pageShared.value.allGates === true, set: v => { pageShared.value.allGates = v } })
const panelKey = computed(() => allGates.value ? `${ckey.value}:tree` : ckey.value)
// BOTH canvases' plots — for what follows the page rather than the plots on screen (a pop rename, a
// scope switch), so the canvas that is off screen does not keep a stale parent or miss its copy
// — and the "All gates" plots stashed while narrowed away, which come back with these settings
const pagePanels = () => {
  const tree = panelsStore.entries[`${ckey.value}:tree`]
  const stashed = Object.values((tree?.shared.gateGroupStash ?? {}) as Record<string, PlotState>)
  return [...(panelsStore.entries[ckey.value]?.panels ?? []), ...(tree?.panels ?? [])]
    .map(p => p as { state: PlotState }).concat(stashed.map(state => ({ state })))
}
// Axis transforms (xt/yt) are intentionally LEFT UNSET here so the panels' own per-axis default
// fires: GatePlotPanel/GatePairsPanel resolve `ui.xt ?? axisDefaultTransform(col)` (linear for
// spatial/centroid axes via the store's defaultTransformFor, logicle for flow intensities). That fallback
// only runs while ui.xt is undefined — pre-seeding a concrete transform here would pin logicle and
// silently defeat it. Channels (x/y) start empty; the panel picks index-based defaults once columns
// load (see ensureChannels).
// Workspace shell + zoomable panels + zoom provided to plot components inside. See
// useFloatingCanvas — the wiring that used to be four hand-rolled statements here (and identically
// in SummaryCanvas + ClusterPlots). `squareCells: true` because every plot here is `:square`
// (GatePlotPanel / GatePairsPanel), so Tile hands out square cells.
const {
  bindCanvas, bindZoom, workspaceStyle, hostStyle,
  panels, activeId, activePanel, shared, snap,
  add, duplicate, remove, removeAll, arrangeGrid, arrangeCascade,
  zoom, fitWidth, fitHeight, setZoom, resetZoom,
} = useFloatingCanvas<PlotState>(
  panelKey,
  () => ({ kind: 'single', parent: 'root', hl: [], lineWidth: 1.5, labels: true, fromZero: true, dotSize: DOT_R,
           x: '', y: '', renderMode: 'points', channels: [] }),
  { squareCells: true },
)
// show/hide the floating population manager — persisted per canvas in the `shared` bag (default shown)
const showManager = computed<boolean>({ get: () => (pageShared.value.showManager as boolean) ?? true, set: v => (pageShared.value.showManager = v) })
// Tile Columns knob (0 = Auto). Persisted per canvas so the last pick survives navigation.
const tileCols = computed<number>({ get: () => (pageShared.value.tileCols as number) ?? 0, set: v => (pageShared.value.tileCols = v) })
// add a read-only channel-pairs matrix panel (same canvas, same shared options as a single plot)
function addPairs() { const id = add(); const p = panels.value.find(x => x.id === id); if (p) p.state.kind = 'pairs' }
// A canvas persisted before a view was renamed still holds the old key; without this its panel falls
// through the template's `v-if` chain and renders as a GATING PLOT carrying someone else's state.
for (const p of pagePanels()) migrateViewKey(p.state as { kind: string })

// TRACK ONLY. The correction workspace is a panel on this canvas rather than a page of its own: it is
// read beside the track gating it will change, and a canvas panel already collapses, persists, zooms
// and exports. It is the one panel here that MUTATES — see TrackSchemeView's header.
// the correction worklist needs the project it is correcting; the gating canvas otherwise never has
// to name it (every gating call is keyed by image + value name).
const projectMeta = useProjectMetaStore()
const projectUid = computed(() => projectMeta.current?.uid ?? '')
function addView(key: string) {
  if (!key) return
  const id = add(); const p = panels.value.find(x => x.id === id); if (p) p.state.kind = key
}
// what the "+ Track…" picker offers — the registry's `trackPage` flag, never a key list here
const trackOptions = computed(() => pageViews('trackPage').map(v => ({ ...v, value: v.key })))
// what a registry view needs from the page (the panel's own state carries the rest) — the same
// {projectUid, imageUids, setUid} contract the cluster and optical-flow canvases pass
/**
 * What a registry view gets from this page.
 *
 * A view on the POPULATION rail is driven by the rail's SERIES PICKER (below), in the same vocabulary
 * the Analysis board uses: a series is `{popType, valueName, pop}` and the picker's rows carry all
 * three. Without it the track views fell back to a private segmentation `<select>`, which is a second
 * picker for a job this page already has a canonical one for, and the wrong noun besides: you pick
 * TRACKS, not the label set they were measured on.
 *
 * **It was wired to the gating tree first, and that could not work.** The tree has no popType — the
 * canvas had to invent one (`props.popType`, so `track`) while a track panel resolves its family from
 * its registry entry (so `live`, the first one declared). `filterSeriesToPopType` then correctly
 * dropped every population the user had ticked, and the panels silently fell back to the whole
 * segmentation: the picker was on screen, was clicked, and reached nothing. Two managers is not
 * chrome, it is the difference between "which tree am I editing" (one, mutated) and "which
 * populations am I plotting" (any number, across segmentations).
 *
 * `compareMode: 'image'` because this canvas is one image by construction — the cohort comparison is
 * the board's job, and pretending otherwise here would silently widen what a gating plot shows.
 */
function ctxForView(key: string, id: number) {
  const base = { projectUid: projectUid.value, imageUids: props.imageUid ? [props.imageUid] : [],
                 setUid: null }
  const pops = railFor(key) === 'pops'
    ? { series: memoSeries(id, panelPopSel(id)),
        popTypes: popTypesFor(key), compareMode: 'image' as const, poolGroups: false }
    : {}
  return { ...base, ...pops, ...trackLink.value }
}

const trackLink = computed(() => ({
  // the shared selection, plus the one way to change it. A setter in the context rather than an event
  // on InteractivePanel: the panel is generic infrastructure and must not learn what a track is.
  trackSel: readCanvasTrackSelection(selTracks.value),
  setTrackSel: (v: CanvasTrackSelection) => { selTracks.value = v },
}))

// global-scope values live in the canvas `shared` bag via useViewState, so they PERSIST across
// navigation with no per-field wiring (the highlighted pops were resetting on remount). Add an
// option to the defaults below and it persists automatically — see useViewState.ts.
const { scope, hl: gHL, lineWidth: gLineWidth, labels: gLabels, fromZero: gFromZero, dotSize: gDotSize,
        selTracks, trackPops, hiddenGates } = useViewState(pageShared, {
  scope: 'global' as 'global' | 'local',     // global = one value for every plot; local = active plot only
  hl: [] as string[],                         // global-scope highlighted pop paths
  // pops whose gate OUTLINE no plot on this page draws (Populations ⋯ → Hide gate). Not scoped: a
  // hidden gate is hidden on every gate plot. Independent of `hl` (colour); never written to gating/*.json.
  hiddenGates: [] as string[],
  lineWidth: 1.5, labels: true, fromZero: true,
  // dot radius on the scatters (plots/density DOT_R = the FlowJo speckle). Scoped like every other
  // plot option, so one slider can grow the dots on all plots or just the active one.
  dotSize: DOT_R,
  // WHICH POPULATIONS the registry views plot (`popType::valueName/pop` keys, the board's own
  // vocabulary). Separate from `hl` above: that one is "overlay this population on the gating
  // scatter", which is a different question with a different answer, and reusing it is what left the
  // track panels unable to say which family their populations belonged to.
  trackPops: [] as string[],
  // WHICH TRACKS THE CANVAS IS TALKING ABOUT — the cross-panel link. Selecting lanes in the timeline
  // is the same act as choosing what the x/y track plot draws and what viewer flies to, so the
  // selection lives on the CANVAS rather than in one panel's state. Same mechanism the highlighted
  // populations already use, so it persists across navigation with no extra wiring.
  //
  // It carries its SCOPE (image + segmentation), not just ids: a track id means nothing on its own —
  // see lib/trackSelection.ts for the empty plot that taught us so.
  selTracks: { ...EMPTY_TRACK_SELECTION },
})

// effective value for a given plot (what the panel renders with)
const panelHL = (s: PlotState) => scope.value === 'global' ? gHL.value : s.hl
const panelLineWidth = (s: PlotState) => scope.value === 'global' ? gLineWidth.value : s.lineWidth
const panelLabels = (s: PlotState) => scope.value === 'global' ? gLabels.value : s.labels
const panelFromZero = (s: PlotState) => scope.value === 'global' ? gFromZero.value : s.fromZero
const panelDotSize = (s: PlotState) => scope.value === 'global' ? gDotSize.value : (s.dotSize ?? DOT_R)

// Manual-apply staging — same "wait for population selection to update plots" toggle the summary
// and cluster hosts offer, from the shared composable. Only affects GLOBAL scope; local scope
// commits per-click as before (docs/todo/POP_SYNC_PLAN.md).
const { manualApply, stagedSel, hasStaged, stagedChangeCount, applyStaged, discardStaged,
        remapStaged, deferUntilApply, dropHeld } = usePopSelectionMode({ shared: pageShared, live: gHL })
// Manual apply also holds the viewer reload each gate write triggers — the plots here stay live.
g.holdViewerPings({ defer: run => deferUntilApply('viewer', run), drop: () => dropHeld('viewer') })

// Manual reload — bumped by the manager's reload button; threaded into GatePlotPanel /
// GatePairsPanel so their fetch watches re-fire. Ungated by autoRefreshOnTask.
const reloadTokenLocal = ref(0)
const reload = () => { reloadTokenLocal.value++ }

// what the manager shows/edits = the active scope's value; global uses stagedSel when staging is on
// so the row updates immediately even though the plots stay on `gHL` until Apply.
const activeHL = computed(() => scope.value === 'global'
  ? (manualApply.value ? stagedSel.value : gHL.value)
  : (activePanel.value?.state.hl ?? []))
const activeLineWidth = computed(() => scope.value === 'global' ? gLineWidth.value : (activePanel.value?.state.lineWidth ?? 1.5))
const activeLabels = computed(() => scope.value === 'global' ? gLabels.value : (activePanel.value?.state.labels ?? true))
const activeFromZero = computed(() => scope.value === 'global' ? gFromZero.value : (activePanel.value?.state.fromZero ?? true))
const activeDotSize = computed(() => scope.value === 'global' ? gDotSize.value : (activePanel.value?.state.dotSize ?? DOT_R))

// edits route to the global value or the active plot depending on scope
// ⋯ → Hide gate / Show gate: the outline only (utils/hiddenGates.ts), page-wide, never the colour
const setGatesHidden = (paths: string[], hidden: boolean) => {
  hiddenGates.value = hidden ? [...addSelected(hiddenGates.value, paths)] : hiddenGates.value.filter(p => !paths.includes(p))
}
// the ONE selection toggle (utils/selection.ts) — four hosts had a copy of it each
const toggle = (arr: string[], v: string) => toggleSelected(arr, v)

// ── The rail's SECOND manager: which track populations the track panels plot ──────────────────
//
// `CANVAS_MANAGER_RAIL_PLAN.md` Decision 5 says module pages render ONE manager statically, and its
// stated reason is "indirection with no second case". This canvas is the second case: it hosts three
// registry views that slice by population and one gating tree that is edited, and those are two
// different questions asked of two different components (see `ctxForView`). So the rail follows the
// ACTIVE panel, exactly as the board's does — via `railFor`, never a key list here.
const activeIsPopsView = computed(() =>
  !!activePanel.value && isInteractiveView(activePanel.value.state.kind)
  && railFor(activePanel.value.state.kind) === 'pops')

// The active panel's FAMILY, through the same `usePopFamily` the panel itself uses — so the rail lists
// the populations that panel can actually draw, and the two cannot name different families.
const { popType: activeFamily } = usePopFamily(
  () => (activePanel.value && isInteractiveView(activePanel.value.state.kind)
    ? popTypesFor(activePanel.value.state.kind) : undefined),
  () => activePanel.value?.state.popType as string | undefined,
  v => { if (activePanel.value) activePanel.value.state.popType = v })
const activeGranularity = computed<'cell' | 'track'>(() => {
  const pt = activePanel.value && isInteractiveView(activePanel.value.state.kind)
    ? popTypesFor(activePanel.value.state.kind) : []
  return pt.length ? granularityFor({ dataSource: { popTypes: pt } }, activeFamily.value) : 'track'
})

// the populations available, grouped by segmentation — the picker's rows. ONE reader
// (`plots/populations.ts`), shared with every summary canvas.
//
// Asked for the SEGMENTATION THIS CANVAS IS ON (`g.valueName`, the toolbar select). Without it the
// reader answers for the whole image — right for the summary canvas, which overlays segmentations on
// purpose, wrong here: the tree, the plots and the copy dialog are all scoped to the one selected
// value_name, so an unscoped rail contradicted the toolbar (working on flowTom listed memTom's tracks
// and the mask-less imported track sets). Those still live in the segmentation select, which lists
// every labelProps registry entry — one place, reachable, not in front of every canvas. Sent as a
// query param rather than filtered here, because the server evaluates each tracked segmentation's
// gates to build the list and there is no reason to buy eight answers to throw away.
const segPops = ref<SegmentationPops[]>([])
// latest-wins: an image / segmentation / family switch whose earlier reply lands last must not list
// the previous selection's populations
const segPopsLoader = latestRun<PopsQuery>(async (q, isCurrent, signal) => {
  const groups = await fetchSegmentationPops(q, signal)
  if (isCurrent()) segPops.value = groups
})
onBeforeUnmount(() => segPopsLoader.cancel())
function loadSegPops() {
  if (!activeIsPopsView.value) { segPopsLoader.cancel(); segPops.value = []; return }
  void segPopsLoader.run({
    projectUid: projectUid.value, imageUids: props.imageUid ? [props.imageUid] : [],
    setUid: null, valueName: g.valueName || null,
    popType: activeFamily.value, granularity: activeGranularity.value })
}
watch([() => props.imageUid, projectUid, activeIsPopsView, activeFamily, activeGranularity,
       () => g.valueName], loadSegPops, { immediate: true })
// gating, tracking and correction all change which populations EXIST — the one refresh chokepoint, so
// the global autoRefreshOnTask setting governs this list like every plot on the page.
useDataRefresh(() => (props.imageUid ? [props.imageUid] : []), loadSegPops)
// a population the user gates by hand appears on the pop tree broadcast, not on a task completion
watch(() => g.flat.length, () => { if (activeIsPopsView.value) loadSegPops() })

// The ticked series, obeying the canvas's existing global/local scope: one set for every panel, or the
// active panel's own. Same shape as the board's `gSel` / per-slot `sel`.
//
// The per-panel key is `popSel`, NOT `sel` — `TrackSchemeView` already owns `state.sel` for the LANES
// it has selected, and two different selections under one key is a silent collision.
function panelPopSel(id: number): string[] {
  if (scope.value === 'global') return trackPops.value
  return (panels.value.find(p => p.id === id)?.state.popSel as string[] | undefined) ?? []
}
const activePopSel = computed(() => activePanel.value ? panelPopSel(activePanel.value.id) : [])
// ONE population at a time when the active view says so (`singlePop`) — picking replaces instead of
// adding, and picking the one already lit clears it. The timeline is the case: several populations
// resolve to several groups and it can only draw one, so the extra ticks were input it silently threw
// away. Its two siblings facet, so they keep the multi-select they need.
const activeSinglePop = computed(() =>
  !!activePanel.value && isInteractiveView(activePanel.value.state.kind)
  && singlePopFor(activePanel.value.state.kind))
function togglePop(valueName: string, pop: string, pt: string) {
  const k = tkey(pt, valueName, pop)
  const next = (cur: string[]) => toggleSelected(cur, k, { single: activeSinglePop.value })
  if (scope.value === 'global') trackPops.value = next(trackPops.value)
  else if (activePanel.value) activePanel.value.state.popSel = next(panelPopSel(activePanel.value.id))
}
// the picker's plot-order strip: the same selection, re-ordered (or with a chip clicked off)
function reorderPops(keys: string[]) {
  if (scope.value === 'global') trackPops.value = [...keys]
  else if (activePanel.value) activePanel.value.state.popSel = [...keys]
}
// The policy can change UNDER a selection: this rail follows the active panel, so ticking three
// populations for a facetting plot and then clicking the timeline leaves three ticked. Narrow instead
// of drawing one of them and saying nothing — which is the bug `singlePop` exists to prevent.
watch(activeSinglePop, single => {
  if (!single) return
  if (scope.value === 'global') trackPops.value = narrowToSingle(trackPops.value)
  else if (activePanel.value) activePanel.value.state.popSel = narrowToSingle(activePopSel.value)
})
// keyed by PANEL ID so each panel keeps one series array while its ticks are unchanged — a
// template-built `.map(parseTkey)` would hand every panel a "new" list on every canvas render.
const memoSeries = seriesMemo<number>()

function toggleHighlight(path: string) {
  if (scope.value === 'global') {
    // manual-apply mode: stage the toggle; plots stay on `gHL` until Apply. Mirrors SummaryCanvas.
    if (manualApply.value) stagedSel.value = toggle(stagedSel.value, path)
    else gHL.value = toggle(gHL.value, path)
  } else if (activePanel.value) activePanel.value.state.hl = toggle(activePanel.value.state.hl, path)
}
// global → local keeps what's drawn: every plot's own copy starts from the committed global values
const setScope = scopeSetter(scope, () => {
  for (const p of pagePanels()) Object.assign(p.state, {
    hl: scopeCopy(gHL.value), popSel: scopeCopy(trackPops.value), lineWidth: gLineWidth.value,
    labels: gLabels.value, fromZero: gFromZero.value, dotSize: gDotSize.value })
})
function setLineWidth(v: number) { if (scope.value === 'global') gLineWidth.value = v; else if (activePanel.value) activePanel.value.state.lineWidth = v }
function setDotSize(v: number) { if (scope.value === 'global') gDotSize.value = v; else if (activePanel.value) activePanel.value.state.dotSize = v }
function setLabels(v: boolean)   { if (scope.value === 'global') gLabels.value = v;    else if (activePanel.value) activePanel.value.state.labels = v }
function setFromZero(v: boolean) { if (scope.value === 'global') gFromZero.value = v;  else if (activePanel.value) activePanel.value.state.fromZero = v }

// manager highlights the ACTIVE plot's population; clicking it again resets to root
const selected = computed(() => activePanel.value?.state.parent ?? 'root')
// Duplicate: a copy with the same settings, beside the source. A copy is the user's own plot, so
// "All gates" never removes it.
function duplicatePanel(srcId: number) {
  const src = panels.value.find(x => x.id === srcId)
  if (!src) return
  const copy = JSON.parse(JSON.stringify(src.state)) as PlotState
  delete copy.gateGroup
  const id = duplicate(srcId)
  const p = panels.value.find(x => x.id === id)
  if (p) p.state = copy
}

// ── "All gates": one plot per gate group, depth-first; narrowed to the gating paths of the ticked pops ──
// Ticks narrow only in global scope (per-plot ticks would make the set of plots follow the active
// plot), only from two up (one tick is the everyday "colour this one"), and never on a viewer
// selection. "Show all" keeps the ticks and shows every gate until the ticks change.
const narrowPops = computed(() => scope.value === 'global' ? narrowingPops(gHL.value, g.transientPaths) : [])
const allGroups = computed(() => gateGroups(g.tree.populations ?? []))
const narrowedGroups = computed(() => {
  if (!narrowPops.value.length || pageShared.value.allGatesShowAll === tickSignature(narrowPops.value)) return null
  const n = groupsToward(allGroups.value, g.tree.populations ?? [], narrowPops.value)
  return n.length ? n : null
})
function showAllGates() { pageShared.value.allGatesShowAll = tickSignature(narrowPops.value) }
// the tree is this page's (image, segmentation) — not the previous one's while a switch loads
const treeReady = computed(() => g.imageUid === props.imageUid && g.tree.value_name === pageVn.value)
watch([allGates, treeReady, () => narrowedGroups.value ?? allGroups.value], ([on, ready, want]) => {
  if (!on || !ready) return
  const wantKeys = new Set(want.map(gr => gr.key))
  // a plot that leaves (narrowed away, gate deleted) keeps its settings for when it comes back
  const stash = (shared.value.gateGroupStash ??= {}) as Record<string, PlotState>
  let changed = false
  for (const p of [...panels.value]) {
    const k = p.state.gateGroup
    if (k && !wantKeys.has(k)) { stash[k] = JSON.parse(JSON.stringify(p.state)); remove(p.id); changed = true }
  }
  const have = new Set(panels.value.map(p => p.state.gateGroup))
  for (const gr of want) if (!have.has(gr.key)) {
    const id = add()
    const p = panels.value.find(x => x.id === id)
    if (p) Object.assign(p.state, stash[gr.key] ?? definingPlotState(gr.parentPath, gr.gate), { gateGroup: gr.key })
    changed = true
  }
  if (!changed) return
  // tree order, the user's own plots after; then Tile
  const rank = new Map(want.map((gr, i) => [gr.key, i]))
  const at = (p: { state: PlotState }) => rank.get(p.state.gateGroup ?? '') ?? want.length
  panels.value = [...panels.value].sort((a, b) => at(a) - at(b))
  arrangeGrid(tileCols.value)
}, { immediate: true })

function setParent(id: number, v: string) { const p = panels.value.find(x => x.id === id); if (p) p.state.parent = v }
function onPickPop(path: string) {
  const s = activePanel.value?.state
  if (s) s.parent = s.parent === path ? 'root' : path
}

// Prev/next image navigation: step the table selection through the visible image list, so gating a
// batch is just << / >>, not a manual re-pick each time. Stops at the ends (no wrap) — the buttons
// disable there. Changing the selection re-drives imageUid via ModuleLayout (see `load`).
const navIndex = computed(() => props.imageUid ? props.orderedUids.indexOf(props.imageUid) : -1)
const hasPrev  = computed(() => navIndex.value > 0)
const hasNext  = computed(() => navIndex.value >= 0 && navIndex.value < props.orderedUids.length - 1)
function navTo(delta: number) {
  const i = navIndex.value + delta
  if (i < 0 || i >= props.orderedUids.length) return
  const uid = props.orderedUids[i]
  // Stepping keeps the CURRENT segmentation: seed the target's last-vn memory with ours so the
  // imageUid watch below opens it on the same vn — gating one value_name across a batch. Picking
  // an image any other way still restores that image's own last vn. A target without this vn
  // falls back server-side in load().
  _writeLastVn(pageVn.value, uid)
  props.selectUids?.([uid])                    // switch the gating plots to the next image
  // Follow along in the viewer IF a browser viewer is currently open — so gating a batch keeps the
  // image in sync too, not just the plot. Don't force-launch a popup when it isn't open.
  if (project.openImageUid) {
    openViewerWindow({ projectUid: projectMeta.current?.uid ?? '', imageUid: uid })
  }
}

// "Copy gating strategy to other images" dialog (per current pop type; see GatingCopyDialog).
const showCopy = ref(false)
const setUid = computed(() => g.viewerSetUid())   // the set the gated image belongs to

// Defining-plot: retune a single-scatter plot to the pop's PARENT (the cloud the gate was drawn on)
// on the gate's own channels + transforms. The gate outline appears automatically (it's a child of
// that parent, server-projected). Works for flow or track. Retunes the ACTIVE single plot when
// there is one, else adds a new one — pop-manager clicks route to the currently-picked scatter
// rather than piling up new panels every time.
function showDefiningPlot(pop: FlatPop) {
  if (!pop.gate) return
  const active = activePanel.value
  const p = active && active.state.kind === 'single'
    ? active
    : (() => { const id = add(); return panels.value.find(x => x.id === id) })()
  if (!p) return
  Object.assign(p.state, definingPlotState(pop.parent, pop.gate))
}

// Remember the segmentation this page was last on, per (popType, image). The canvas key includes
// value_name (gates are per-segmentation), so opening on any other vn would land on a different
// (empty) canvas entry and silently seed two fresh plots. Restoring the page's own last pick before
// selectImage keeps the panels the user left.
const _lastVnKey = (uid: string) => `cc.gate.lastVn.${props.popType}.${uid}`
const _readLastVn = (): string | null =>
  props.imageUid ? localStorage.getItem(_lastVnKey(props.imageUid)) : null
const _writeLastVn = (vn: string, uid: string | null | undefined = props.imageUid) => {
  if (uid && vn) localStorage.setItem(_lastVnKey(uid), vn)
}
async function load() {
  if (!props.imageUid) return
  // On a fresh mount `pageVn` initialised from localStorage OR `g.valueName`; either way we
  // request our own vn and let the server resolve it (a stale save is self-correcting).
  if (!pageVn.value) pageVn.value = _readLastVn() || g.valueName
  await g.selectImage(props.imageUid, pageVn.value, props.popType)
  // Adopt the server-resolved vn back into `pageVn` (fetchChannels may reassign valueName when
  // the client requested an unknown one and the server fell back).
  if (g.valueName && g.valueName !== pageVn.value) pageVn.value = g.valueName
}
// Persist on pageVn change (user pick, or server-resolved adoption above).
watch(pageVn, vn => _writeLastVn(vn))

// imageUid change → re-read pageVn from the new image's _lastVn (each image has its own
// preferred segmentation), then load. Without this reset the pageVn stays pinned to the
// previous image's vn and the new image loads with the wrong bag.
watch(() => props.imageUid, () => {
  pageVn.value = _readLastVn() || g.valueName
  load()
})
// a transient pop (viewer cell selection) appears → auto-highlight it on every plot so the
// spatially-selected cells light up in channel space immediately (linked brushing). Only when it
// appears — a later pick leaves the user's eye alone (`transientPopHighlight.ts`). Bypasses
// manual-apply on purpose, so the staged set gets it too — else it reads as a pending removal.
watchAppearingTransientPops(() => g.transientPaths, (paths) => {
  const next = addBypassingStaging(gHL.value, stagedSel.value, paths, manualApply.value)
  if (next.live !== gHL.value) gHL.value = [...next.live]
  if (next.staged !== stagedSel.value) stagedSel.value = [...next.staged]
})
// a pop disappeared or was renamed → remap highlights (and each panel's parent gate) to the new
// path, or drop them on delete. `makePopPathRemap` follows uid → new path so a rename doesn't wipe
// a highlight; a delete drops it, and a fresh mount falls back to path-presence. Without this a
// stale highlight keeps showPops true, so the base plot stays dimmed/flat with no overlay to load
// (grey) instead of reverting to pseudocolour/contour.
watchPopRenames(() => g.flat, remap => {
  gHL.value = remapPopKeys(gHL.value, remap)
  hiddenGates.value = remapPopKeys(hiddenGates.value, remap)
  // an "All gates" plot's group key embeds its parent path: a rename re-keys it (and the stash), so
  // the plot keeps its id and settings instead of being rebuilt; a delete leaves it to drop out
  const regroup = (k: string) => {
    const i = k.lastIndexOf('::'), parent = k.slice(0, i)
    const mapped = parent === 'root' ? 'root' : remap(parent)
    return mapped ? mapped + k.slice(i) : k
  }
  for (const p of pagePanels()) {
    p.state.hl = remapPopKeys(p.state.hl, remap)
    if (p.state.parent !== 'root') {
      const mapped = remap(p.state.parent)
      p.state.parent = mapped ?? 'root'
    }
    if (p.state.gateGroup) p.state.gateGroup = regroup(p.state.gateGroup)
    // only a layer of THIS tree follows it; another tree's rename shows as its "not found" reason
    if (p.state.overlays?.length) p.state.overlays = remapOverlays(p.state.overlays,
      { imageUid: g.imageUid ?? '', valueName: g.valueName ?? '', popType: g.popType ?? '', pop: p.state.parent }, remap)
  }
  // "Show all" remembers a tick set by path: carry it through too, or a rename would re-narrow
  const shown = pageShared.value.allGatesShowAll
  if (typeof shown === 'string') pageShared.value.allGatesShowAll = tickSignature(remapPopKeys(shown.split('\n'), remap))
  const treeShared = panelsStore.entries[`${ckey.value}:tree`]?.shared
  if (treeShared?.gateGroupStash) treeShared.gateGroupStash = Object.fromEntries(
    Object.entries(treeShared.gateGroupStash as Record<string, PlotState>).map(([k, v]) => [regroup(k), v]))
  // Carry a rename through the staged bag too — a pending pop must not vanish because of a rename
  // mid-edit.
  remapStaged(remap)
})
// Live pushes (`gating:pop-tree`) and the WS-reconnect resync — which drops a transient viewer
// selection a backend restart wiped, so the prune watch above clears its dangling highlight — are
// the store's own (stores/gating.ts), like every other owner's.
onMounted(load)
// Seed two starter plots for any (image, segmentation) that has none yet — on first bind AND after an
// image/segmentation switch (the reactive key rebinds to a fresh entry; the component doesn't remount).
// Gated on valueNames being loaded so we don't seed a transient placeholder key, and skipped for
// restored canvases (they come back non-empty). Persisted per (image, value_name), so no 2→4→6 stacking.
watch([panelKey, () => g.valueNames.length], () => {
  // `pageVn`, not `g.valueName`: the canvas key follows pageVn, and seeding must target that entry.
  // Not in "All gates": that canvas is laid out from the tree.
  if (!allGates.value && props.imageUid && pageVn.value && g.valueNames.includes(pageVn.value) && panels.value.length === 0) {
    add(); add()
  }
}, { immediate: true })

// ── Canvas Share (Kiwi's canvas Share button) ──────────────────────────────
// Same shape as SummaryCanvas + ClusterPlots. Composable owns the flow; this host provides the
// gating-panel envelope (kind + parent + x/y + channels + full ui state) + reshow. The address's
// `module` field lets Kiwi refocus route back to the right gating page (flow vs track).
const panelsSnapshot = panels
const reshown = ref<CaptureEnvelope | null>(null)
const reshowStore = useCaptureReshowStore()
const moduleTag = computed(() => `gate:${props.popType}`)
watch(() => reshowStore.pending, () => {
  const env = reshowStore.consumeFor(moduleTag.value)
  if (env) reshown.value = env
}, { immediate: true })
const share = useCanvasShare({
  projectUid: () => projectUid.value,
  canvasKey: () => panelKey.value,
  panels: () => panels.value,
  label: () => `gate · ${props.popType} · plot canvas`,
  buildPlotSpec: ({ panelCount }) => ({ specId: 'gate-multi-panel',
    params: { popType: props.popType, valueName: pageVn.value, panelCount } }),
  buildEnvelope: ({ selected, workspaceOrigin }) => {
    // Gating panels carry (kind, parent, x/y channels, transforms, hl, styling). Ship the full
    // ui state on plotRef.ui so a zoom-to-source can rehydrate. `dataSlice` names the image + vn
    // + popType the panel was gating on.
    const { x: x0, y: y0 } = workspaceOrigin
    return selected.map((e: SharePanelExported) => {
      const panel = panelsSnapshot.value.find(pp => pp.id === e.id)
      const st = panel?.state
      const specId = st?.kind ? String(st.kind) : ''
      const plotRef: Record<string, unknown> = { specId }
      if (st) plotRef.ui = { ...st }
      return {
        panelId: String(e.id),
        position: { x: e.geom.x - x0, y: e.geom.y - y0, w: e.geom.w, h: e.geom.h },
        plotRef,
        dataSlice: {
          imageUid: props.imageUid ?? null,
          valueName: pageVn.value,
          popType: props.popType,
        },
      }
    })
  },
  onSaveSuccess: (env) => { reshown.value = env },
})
const { shareSel, sharePanelHits, pendingShare, shareBusy, shareToast,
        onShareCancel, onShareConfirm, onAnnotateCancel, onAnnotateSave, dismissShareToast } = share
watch(() => shareSel.active.value, on => { if (on) reshown.value = null })

// Reshow surface — Kiwi refocus / Blackboard click mounts CaptureViewSurface over the canvas.
// Zoom-to-source is deferred: gating panels are tied to the current (image, vn) so restoring a
// capture from a different image would need routing + segmentation switch; the frame + marks
// still show, and the user can click into the image from Kiwi's Recent-captures list to switch.
const reshownAddress = computed(() => resolveStoredAddress(reshown.value?.address, projectUid.value))
const reshownAddressLine = computed(() => {
  const panelsN = (reshown.value?.panels?.length) ?? 0
  return panelsN > 0 ? `gate · ${props.popType} · ${panelsN} panels`
                     : `gate · ${props.popType} · plot canvas`
})
function onReshowClose() { reshown.value = null }
function onReshowReannotate(payload: { captureId: string; frameDataUrl: string; overlay: unknown; notes: string }) {
  if (!reshown.value) return
  reshown.value = { ...reshown.value,
    captureId: payload.captureId, frame: payload.frameDataUrl,
    overlay: payload.overlay as CaptureEnvelope['overlay'], notes: payload.notes }
}
</script>

<template>
  <div class="gating-plots">
    <div v-if="!props.imageUid" class="cc-empty-inline cc-empty-pane">Select one image above to gate</div>
    <template v-else>
      <div class="cc-row cc-row-loose gp-bar">
        <label class="cc-row-group">segmentation
          <select data-guide="gate.segmentation" v-model="pageVn" v-tooltip.bottom="'Which segmentation to gate on'"
                  @change="load()">
            <option v-for="v in g.valueNames" :key="v" :value="v">{{ v }}</option>
          </select>
        </label>
        <button class="cc-btn cc-btn-primary" data-guide="gate.addPlot" v-tooltip.bottom="'Add a plot'" @click="add">
          <i class="pi pi-plus" /> Plot
        </button>
        <button class="cc-btn cc-btn-primary" v-tooltip.bottom="'Add a read-only channel-pairs matrix'"
                @click="addPairs">
          <i class="pi pi-plus" /> Pairs
        </button>
        <button class="cc-btn" :class="{ 'cc-btn-on cc-btn-on-tint': allGates }" @click="allGates = !allGates"
                v-tooltip.bottom="allGates ? 'Back to your own plots' : 'A plot for every gate in the tree'">
          <i class="pi pi-th-large" /> All gates
        </button>
        <span v-if="allGates && narrowedGroups" class="cc-row-group gp-narrow">
          paths to {{ narrowPops.length }} populations
          <button class="cc-btn cc-btn-dense" @click="showAllGates"
                  v-tooltip.bottom="'Show every gate, keep the ticks'">Show all</button>
        </span>
        <!-- TRACK: the paths themselves, and what looks wrong in them. ONE picker, not one button
             each — four `+ Xxx` buttons made this bar wider than the window. Built from the registry's
             `trackPage` flag (`pageViews`), so a new track view appears here with no edit to this file;
             a hardcoded key list here is the same silently-dead-checkbox bug the registry warns about. -->
        <PlotPicker v-if="isTrack && trackOptions.length" :options="trackOptions" label="+ Track…"
                    tip="Add a track plot" @pick="addView" />
        <!-- Spatial cell-selection tools — pointer (mode), clear, z-scope. Shared across every
             gating-capable module page via `CellSelectionTools`. Track pops have no spatial
             selection, so hide the whole cluster. . -->
        <CellSelectionTools :show="!isTrack" />
        <button v-if="assistantMark" type="button" class="cc-btn cc-btn-dense cc-btn-on cc-btn-on-tint"
                @click="clearAssistantMark"
                v-tooltip.bottom="`Clear Claude's highlighted ${isTrack ? 'tracks' : 'cells'} (Esc)`">
          Clear marks · {{ assistantMarkCount }}
        </button>
        <CanvasArrangeButtons :count="panels.length" :cols="tileCols" :snap="snap"
                              @update:cols="tileCols = $event" @update:snap="snap = $event"
                              @tile="arrangeGrid(tileCols)" @cascade="arrangeCascade"
                              @close-all="removeAll" />
        <CanvasExportMenu :canvas-key="panelKey" :panels="panels" :title="exportTitle" source="gating" />
        <div class="cc-btn-group">
          <button class="cc-btn cc-btn-bare cc-btn-icon" data-guide="gate.popManager"
                  :class="{ 'cc-btn-on cc-btn-on-tint': showManager }"
                  @click="showManager = !showManager"
                  v-tooltip.bottom="showManager ? 'Hide the populations rail' : 'Show the populations rail'">
            <i class="pi pi-sitemap" />
          </button>
        </div>
        <div class="cc-btn-group" v-tooltip.bottom="'Step to the previous / next image in the list'">
          <button class="cc-btn cc-btn-bare cc-btn-icon" :disabled="!hasPrev"
                  @click="navTo(-1)" aria-label="Previous image">&laquo;</button>
          <button class="cc-btn cc-btn-bare cc-btn-icon" :disabled="!hasNext"
                  @click="navTo(1)" aria-label="Next image">&raquo;</button>
        </div>
        <button class="cc-btn" v-tooltip.bottom="'Copy this gating to other images in the set'"
                @click="showCopy = true"><i class="pi pi-copy" /> Copy to set…</button>
        <CanvasZoomControl :zoom="zoom" @update:zoom="setZoom" @fit-width="fitWidth" @fit-height="fitHeight" @reset="resetZoom" />
        <CanvasTray />
        <!-- Shown only on an EMPTY canvas: orientation a user needs exactly once (docs/UI.md → UI
             copy). `white-space: nowrap`, so on a full bar it wraps to its own line as one piece. -->
        <span v-if="!panels.length" class="gp-hint cc-gesture-line">drag plots by their title · resize from the corner</span>
        <!-- P3b labels-version pin badge (docs/todo/VN_VERSIONING_PLAN.md → P3b) — only when the
             user has picked "Use pinned vN" on the drift banner below. Sits in the bar so the mode
             is visible at all times, not only when the banner is shown. -->
        <span v-if="g.labelsVersionPin" class="gp-pin"
              v-tooltip.bottom="`Gating reads pinned to labels ${g.labelsVersionPin} — plot dots + membership evaluate at that vN`">
          <i class="pi pi-lock" /> labels {{ g.labelsVersionPin }}
        </span>
      </div>
      <!-- P3b drift banner: authored labels vN ≠ the image's current _latest. Two actions —
           evaluate at the authored vN (pin), or update to _latest (implicit save-time re-stamp
           on the next mutation). Autonomous safety: a Claude that bumped labels via
           keep_previous_version leaves this banner behind for the human to resolve. -->
      <div v-if="g.driftDetected" class="gp-drift">
        <i class="pi pi-info-circle" />
        <span>labels are now <strong>{{ g.currentLatestLabelsVersion }}</strong> — gates were authored on <strong>{{ g.authoredLabelsVersion }}</strong></span>
        <button class="cc-btn cc-btn-sm" @click="g.pinToAuthored()"
                v-tooltip.bottom="`Evaluate gates against labels ${g.authoredLabelsVersion}`">
          <i class="pi pi-lock" /> Use {{ g.authoredLabelsVersion }}
        </button>
        <button class="cc-btn cc-btn-sm" @click="g.clearLabelsVersionPin()"
                v-tooltip.bottom="`Evaluate gates against the current _latest labels (${g.currentLatestLabelsVersion})`">
          Re-eval on _latest
        </button>
      </div>
      <FloatingCanvasHost :bind-canvas="bindCanvas" :bind-zoom="bindZoom" :workspace-style="workspaceStyle" :host-style="hostStyle">
        <template v-for="(p, i) in panels" :key="`${panelKey}:${p.id}`">
          <!-- registry views (track paths, the correction worklist) → generic InteractivePanel, the
               same host the cluster and optical-flow canvases use -->
          <InteractivePanel v-if="isInteractiveView(p.state.kind)" :index="i" :arrange="p.arrange"
                            :active="p.id === activeId" :view="p.state.kind"
                            :context="ctxForView(p.state.kind, p.id)" :state="p.state" :persist-key="`${panelKey}:${p.id}`"
                            :duplicable="true"
                            @activate="activeId = p.id" @remove="remove(p.id)" @duplicate="duplicatePanel(p.id)" />
          <GatePairsPanel v-else-if="p.state.kind === 'pairs'" :index="i" :arrange="p.arrange"
                          :active="p.id === activeId" :parent="p.state.parent" :highlight="panelHL(p.state)"
                          :gate-line-width="panelLineWidth(p.state)" :gate-labels="panelLabels(p.state)" :axis-from-zero="panelFromZero(p.state)"
                          :dot-size="panelDotSize(p.state)" :hidden-gates="hiddenGates"
                          :ui="p.state" :persist-key="`${panelKey}:${p.id}`"
                          :reload-token="reloadTokenLocal"
                          @activate="activeId = p.id" @update:parent="setParent(p.id, $event)" @remove="remove(p.id)"
                          @duplicate="duplicatePanel(p.id)" />
          <GatePlotPanel v-else :index="i" :arrange="p.arrange"
                         :active="p.id === activeId" :parent="p.state.parent" :highlight="panelHL(p.state)"
                         :gate-line-width="panelLineWidth(p.state)" :gate-labels="panelLabels(p.state)" :axis-from-zero="panelFromZero(p.state)"
                         :dot-size="panelDotSize(p.state)" :hidden-gates="hiddenGates"
                         :ui="p.state" :persist-key="`${panelKey}:${p.id}`"
                         :reload-token="reloadTokenLocal"
                         @activate="activeId = p.id" @update:parent="setParent(p.id, $event)" @remove="remove(p.id)"
                          @duplicate="duplicatePanel(p.id)" />
        </template>
        <!-- Share Phase 1 — panel selection overlay. Same shape as SummaryCanvas + ClusterPlots. -->
        <CanvasSelectionOverlay v-if="shareSel.active.value"
                                :panels="sharePanelHits"
                                :selection="shareSel"
                                :address-line="`gate · ${popType} · plot canvas`"
                                @cancel="onShareCancel" @share="onShareConfirm" />
        <!-- Share Phase 2 — annotate + Save. -->
        <FrameAnnotator v-if="pendingShare && !reshown"
                        :frame-data-url="pendingShare.composite"
                        :address-line="`gate · ${popType} · ${pendingShare.panels.length} panels`"
                        :busy="shareBusy"
                        @save="onAnnotateSave" @cancel="onAnnotateCancel" />
        <!-- Reshow — zoom-to-source disabled (see the onReshow* comment in the script; gating is
             (image, vn)-scoped and restore across images would need routing). -->
        <CaptureViewSurface v-if="reshown && !pendingShare"
                            :project-uid="projectUid"
                            :capture-id="reshown.captureId"
                            :frame-data-url="reshown.frame"
                            :overlay="reshown.overlay"
                            :notes="reshown.notes"
                            :address="reshownAddress"
                            :address-line="reshownAddressLine"
                            surface="plot"
                            :extra-post-fields="reshown.panels ? { panels: reshown.panels } : {}"
                            :show-zoom-to-source="false"
                            @close="onReshowClose"
                            @reannotate="onReshowReannotate" />
        <!-- THE RAIL, following the ACTIVE panel (railFor, never a key list here). Absolute-positioned
             CanvasSidePanel needs a positioned ancestor, so the picker/manager go in the host's
             `overlay` slot (inside `.floating-canvas`, outside the zoom transform) — same as the
             SummaryCanvas Share toast. A track view slices by population, so it gets the SERIES
             PICKER — populations grouped by segmentation, each row carrying its family; a gating
             plot is a tree being edited, so it gets the tree. The gating tree could not serve both:
             it has no popType to give, so every series it built was filtered out again (see
             ctxForView). No `vis`: the track panels read none of the styling block. -->
        <template #overlay>
          <div v-if="shareToast" class="cc-hud-chip cc-hud-chip-corner"
               :class="{ 'cc-hud-chip-error': shareToast.kind === 'fail' }">
            <i :class="['pi', shareToast.kind === 'ok' ? 'pi-clipboard' : 'pi-exclamation-triangle']" />
            <span>{{ shareToast.message }}</span>
            <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro cc-hud-chip-dismiss"
                    @click="dismissShareToast" v-tooltip.top="'Dismiss'"
                    aria-label="Dismiss share notice"><i class="pi pi-times" /></button>
          </div>
          <SeriesPicker v-if="showManager && activeIsPopsView" title="Tracks" icon="pi-share-alt"
                        :tracks="isTrackFamily(activeFamily)" :groups="segPops" :selected="activePopSel" :scope="scope"
                        :single="activeSinglePop"
                        @toggle="togglePop" @reorder="reorderPops" @update:scope="setScope" />
          <PopulationManager v-else-if="showManager" :selected="selected" :highlighted="activeHL" :scope="scope" :pop-type="props.popType"
                             :line-width="activeLineWidth" :gate-labels="activeLabels" :axis-from-zero="activeFromZero"
                             :dot-size="activeDotSize" :hidden-gates="hiddenGates"
                             :manual-apply="manualApply" :has-staged="hasStaged"
                             :staged-change-count="stagedChangeCount" :reloadable="true"
                             @update:selected="onPickPop" @update:scope="setScope" @toggle-highlight="toggleHighlight"
                             @set-gates-hidden="setGatesHidden"
                             @update:line-width="setLineWidth" @update:dot-size="setDotSize" @update:gate-labels="setLabels"
                             @update:axis-from-zero="setFromZero" @show-defining-plot="showDefiningPlot"
                             @update:manualApply="manualApply = $event"
                             @apply:staged="applyStaged" @discard:staged="discardStaged"
                             @reload="reload" />
        </template>
      </FloatingCanvasHost>
    </template>
    <GatingCopyDialog v-if="showCopy" :set-uid="setUid" :source-uid="props.imageUid!"
                      :value-name="g.valueName" :pop-type="props.popType" @close="showCopy = false" />
  </div>
</template>

<style scoped>
/* fill all available height so the plot workspace isn't capped */
.gating-plots { display: flex; flex-direction: column; height: 100%; min-height: 80vh; }
/* a `.cc-row`, so it wraps: on a narrow window (half a laptop screen) the tools ran off the right edge */
.gp-bar { padding: 8px 4px; font-size: var(--cc-fs-sm); flex-shrink: 0; }
.gp-bar label { display: flex; align-items: center; gap: 6px; color: var(--cc-text-dim); }
.gp-bar select { min-width: 9rem; }   /* visual styling from the global form base */
.gp-hint { white-space: nowrap; }
.gp-narrow { white-space: nowrap; }
/* P3b — see the drift banner block in the template */
.gp-pin { display: inline-flex; align-items: center; gap: 4px; padding: 2px 8px;
          border-radius: var(--cc-radius-pill); background: var(--cc-surface-2); color: var(--cc-accent);
          font-family: var(--cc-mono); font-size: var(--cc-fs-2xs); }
.gp-drift { display: flex; align-items: center; gap: 10px; padding: 6px 10px; margin: 4px 0;
            border: 1px solid var(--cc-warn); border-radius: var(--cc-radius-md);
            background: var(--cc-surface-1); font-size: var(--cc-fs-xs); color: var(--cc-text); }
.gp-drift .pi-info-circle { color: var(--cc-warn); }
/* the picker sits with the + buttons, so it must not take the 9rem the segmentation select does */
/* z-slice window stepper (shown only in slice mode) */
.zwin { display: flex; align-items: center; gap: 2px; color: var(--cc-text-dim); }
.zwin input { width: 3.2rem; padding: 3px 4px; }

</style>
