<!--
  Grid LAYOUT canvas for one Analysis tab (docs/todo/ANALYSIS_CANVAS_PLAN.md, Phase A2). A template
  (uniform N×M or a rectangular "comic plate") defines SLOTS; each slot holds one plot. This is the
  READ-ONLY analysis surface (project_analysis_canvas_readonly): plots are chosen from the full spec
  catalog and what they show is picked in the DOCKED right rail — no gate/pop mutation.

  WHICH manager that rail holds comes from the active slot's registry `rail` (canvasManager.ts), not
  from a branch here: SeriesPicker for population series, the read-only PopulationManager for a cluster
  run, the ModelVault for a plot that needs a trained model. See docs/ANALYSIS.md → The rail.

  Reuse: the plot data + view-state come from useSummaryData (shared with the free-floating
  SummaryCanvas); each filled slot renders a DOCKED SummaryPanel (fills the slot, no float/drag). Only
  the container differs from SummaryCanvas — the panels/picker are the same components in `docked` mode.

  Persistence: the template + per-slot content + the shared view bag live in the analysisLayout store
  under this tab's `canvasKey`; the parent (TabbedCanvas) :keys us by it so a tab switch rebinds.
-->
<script setup lang="ts">
import { scopeCopy, scopeSetter } from '../../utils/scopeSwitch'
import { isTrackFamily } from '../../plots/popTypeRegistry'
import { toggleSelected, narrowToSingle } from '../../utils/selection'
import { computed, watch, ref, provide, nextTick, useTemplateRef, onBeforeUnmount } from 'vue'
import { awaitIdle, anyBusy } from '../../utils/awaitIdle'
import { useCanvasZoom, CANVAS_ZOOM_KEY } from '../../composables/useCanvasZoom'
import CanvasZoomControl from './CanvasZoomControl.vue'
import { remapPopKeys, watchPopRenames } from '../../utils/popRenameRemap'
import { plotHostToImageURL } from '../../plots/export'
import { useProjectStore } from '../../stores/project'
import { ApiError, getJson } from '../../utils/api'
import { useProjectMetaStore } from '../../stores/projectMeta'
import { useAnalysisLayoutStore, type SlotContent } from '../../stores/analysisLayout'
import { useSummaryData } from '../../composables/useSummaryData'
import { useClusterContext } from '../../composables/useClusterContext'
import { provideGatingStore } from '../../stores/gating'
import { tkey, seriesMemo } from '../../plots/series'
import { defaultVis, DEFAULT_VIS, type VisProps } from '../../plots/plot'
import { UNIFORM_PRESETS, COMIC_PRESETS, uniform, A4_PORTRAIT_ASPECT, A4_LANDSCAPE_ASPECT } from '../../plots/layoutTemplates'
import type { SeriesTarget } from '../../plots/types'
import { drawnPicks, migrateSpecId, isPrecomputedSpec } from '../../plots/popTypes'
import { emptyReadout, declaredReadout, type PlotReadout } from '../../plots/plotReadout'
import SummaryPanel from './SummaryPanel.vue'
import InteractivePanel from './InteractivePanel.vue'
import PlateBuilder from './PlateBuilder.vue'
import type { LayoutTemplate } from '../../plots/layoutTemplates'
import PlotPicker from './PlotPicker.vue'
import { specOption, type PlotOption } from '../../plots/plotPicker'
import { INTERACTIVE_VIEWS, boardViews, viewOption, railFor, popTypesFor, popTypeSpecFor, singlePopFor, migrateViewKey } from './interactiveViews'
import { DEFAULT_RAIL, type RailKind } from './canvasManager'
import { boardParamsScope, historyParamsUrl, type BoardParamsScope, type HistoryParamsRow } from '../../utils/chainFromHistory'
import { snapshotScope, paramsScopeKey, snapshotDue } from '../../utils/boardProvenance'
import { debouncedLatest } from '../../utils/debouncedLatest'
import { waitForPlotsIdle } from '../../utils/plotReady'
import SeriesPicker from './SeriesPicker.vue'
import PopulationManager from './PopulationManager.vue'
import ModelVault from '../../modules/modelTraining/ModelVault.vue'
import TeleportPopover from '../TeleportPopover.vue'
import ChipSelect, { type ChipOption } from '../ChipSelect.vue'
import { CLUSTER_PANELS, isClusterPanel, clusterPanelRail, registeredControls } from '../../modules/cluster/clusterPanels'
import CcToggle from '../CcToggle.vue'
import DotsSelect from './DotsSelect.vue'
import CanvasSelectionOverlay from './CanvasSelectionOverlay.vue'
import FrameAnnotator from '../FrameAnnotator.vue'
import CaptureViewSurface from '../CaptureViewSurface.vue'
import { useCaptureReshowStore } from '../../stores/captureReshow'
import { resolveStoredAddress } from '../../utils/captureAddress'
import type { CaptureEnvelope } from '../../utils/kiwiCaptures'
import type { PanelHit } from '../../utils/panelSelectionHit'
import { useCanvasShare, type SharePanelExported } from '../../composables/useCanvasShare'
import { PAPER } from '../../plots/fixedColours'
import type { PdfSlot } from '../../plots/pdf'
import type { StalePops } from '../../plots/types'
import { useToast } from '../../composables/useToast'
import { summaryLegend, viewLegend, panelLetters, type SummaryLegendFacts } from '../../utils/panelLegend'
import { yieldToPage } from '../../utils/yieldToPage'
import { undoKey } from '../../utils/undoKey'
import { useWindowListener } from '../../composables/useKeepAlive'

const props = defineProps<{ imageUids: string[]; module?: string | null; canvasKey: string }>()

const project = useProjectStore()
const meta = useProjectMetaStore()
const layout = useAnalysisLayoutStore()

const projectUid = computed(() => meta.current?.uid ?? '')
const imageUid = computed(() => props.imageUids[0] ?? null)
const setUid = computed(() => project.activeSetUid)

layout.ensure(props.canvasKey)
const entry = computed(() => layout.entries[props.canvasKey])
// minmax(0, 1fr) — NOT bare 1fr (= minmax(auto,1fr)). Bare 1fr lets a cell grow to its content's
// min-size, and a plot's ResizeObserver then re-renders taller → the grid keeps growing. minmax(0,1fr)
// pins every track to an equal share of the (bounded) grid height, so content clips/scrolls instead.
// board-level slot height: rows share a fixed total height (rowHeight × rows); the board scrolls in the
// page if it's taller than the viewport. Default 320px/row.
const rowHeight = computed({ get: () => entry.value.rowHeight ?? 320, set: v => (entry.value.rowHeight = v) })

// A4 sheet lock — undefined (older boards) reads as portrait so the "board is too wide" fix applies
// retroactively. In an A4 mode the board's WIDTH is derived from its height × the page aspect, so the
// on-screen layout matches the exported PDF page exactly (capturePage's measured aspect becomes exact).
const sheet = computed<'free' | 'a4-portrait' | 'a4-landscape'>({
  get: () => entry.value.sheet ?? 'a4-portrait', set: v => (entry.value.sheet = v) })
// only the plates that suit the current sheet orientation (all when Free); uniform grids are neutral
const platePresets = computed(() => {
  if (sheet.value === 'free') return COMIC_PRESETS
  const want = sheet.value === 'a4-portrait' ? 'portrait' : 'landscape'
  return COMIC_PRESETS.filter(t => (t.orient ?? 'any') === want || t.orient === 'any')
})

// grid size + height controls live in a ⚙ popover so the board bar doesn't crowd; close on outside click
// grid-size + custom-plate popovers use the shared TeleportPopover (escape the bar's clipping; the
// component handles outside-click/Escape dismiss). Anchor = each trigger button.
const optsOpen = ref(false)
const optsBtn = useTemplateRef<HTMLElement>('optsBtn')
const builderOpen = ref(false)
const builderBtn = useTemplateRef<HTMLElement>('builderBtn')
function applyCustomPlate(t: LayoutTemplate) { layout.applyTemplate(props.canvasKey, t); builderOpen.value = false }

// ── preset + sheet selectors (shared ChipSelect) ──────────────────────────────
const SHEET_OPTIONS: ChipOption[] = [
  { value: 'a4-portrait', label: 'A4 ↕' }, { value: 'a4-landscape', label: 'A4 ↔' }, { value: 'free', label: 'Free' },
]
// A preset row is a single-select whose active chip is DERIVED from the current grid matching a preset
// (none active when the grid is custom). Picking one applies that template.
const uniformOptions = computed<ChipOption[]>(() => UNIFORM_PRESETS.map(t => ({ value: t.id, label: t.label })))
const plateOptions   = computed<ChipOption[]>(() => platePresets.value.map(t => ({ value: t.id, label: t.label })))
const uniformMatchId = computed(() => {
  const e = entry.value; if (!e) return ''
  return UNIFORM_PRESETS.find(t => e.cols === t.cols && e.rows === t.rows && e.slotAreas.length === t.slots.length)?.id ?? ''
})
const plateMatchId = computed(() => {
  const e = entry.value; if (!e) return ''
  return platePresets.value.find(t => e.slotAreas.join('|') === t.slots.join('|'))?.id ?? ''
})
function applyPreset(presets: LayoutTemplate[], id: string) {
  const t = presets.find(p => p.id === id)
  if (t) layout.applyTemplate(props.canvasKey, t)
}
// board natural (unscaled) size — height from rows×rowHeight; width from the A4 page aspect (null in
// Free mode, where the grid fills the available width).
const boardH = computed(() => rowHeight.value * entry.value.rows + 8 * (entry.value.rows - 1))
const boardW = computed<number | null>(() => {
  if (sheet.value === 'a4-portrait') return boardH.value * A4_PORTRAIT_ASPECT
  if (sheet.value === 'a4-landscape') return boardH.value * A4_LANDSCAPE_ASPECT
  return null
})
const gridStyle = computed(() => {
  const base: Record<string, string> = {
    gridTemplateColumns: entry.value.colTracks ?? `repeat(${entry.value.cols}, minmax(0, 1fr))`,
    gridTemplateRows: entry.value.rowTracks ?? `repeat(${entry.value.rows}, minmax(0, 1fr))`,
    height: `${boardH.value}px`,
  }
  // A4: lock width to height × page aspect so the box IS the page. Free: leave width to CSS (fills).
  if (boardW.value != null) { base.width = `${boardW.value}px`; base.flex = 'none' }
  return base
})

// ── visual zoom (fit-to-view, Word/Illustrator style) — A4 modes only (Free already fills width) ──
const canvasWrapRef = useTemplateRef<HTMLElement>('canvasWrapRef')
const { zoom, zooming, fitWidth, fitHeight, fitWidthIfOverflow, setZoom, reset: resetZoom } =
  useCanvasZoom(canvasWrapRef, () => ({ w: boardW.value, h: boardH.value }))
provide(CANVAS_ZOOM_KEY, zoom)   // docked panels don't pixel-drag, but keep the contract uniform
// neutralise zoom during PDF capture so the measured slot rects are at full 1:1 size (the transform
// would otherwise scale getBoundingClientRect and throw off the hi-res composite)
const effZoom = computed(() => (capturing.value ? 1 : zoom.value))
const zoomWrapStyle = computed(() => boardW.value != null
  ? { width: `${boardW.value * effZoom.value}px`, height: `${boardH.value * effZoom.value}px`, margin: '0 auto' }
  : { width: '100%' })
const gridZoomStyle = computed(() => (boardW.value != null && effZoom.value !== 1)
  // `will-change` only WHILE zooming: it promotes the board to its own compositor layer so a drag
  // re-composites instead of re-rasterising every SVG plot per step. Held permanently it would keep a
  // full-board layer alive for nothing, so useCanvasZoom drops the flag shortly after the interaction.
  ? { transform: `scale(${effZoom.value})`, transformOrigin: 'top left',
      ...(zooming.value ? { willChange: 'transform' } : {}) }
  : {})
// first render (and image switch): fit-to-width if the board would overflow, so the whole board is
// visible without hiding the sidebar; a board that already fits stays at 100%.
watch(imageUid, () => nextTick(fitWidthIfOverflow), { immediate: true })

// shared summary-plot data + view-state (same composable the free-floating canvas uses)
const {
  specs, specById, segPops, popType: listedPopType, seriesColor, reloadToken, panelReloadToken, anyPopChange, localSelRemap, reload,
  compareMode, compareAttr, compareAttr2, scope, gSel, gVis, poolGroups,
  manualApply, stagedSel, hasStaged, stagedChangeCount, applyStaged, discardStaged,
  canCompare, panelSetUid, panelImageUids, panelScope, panelGroupAttr, attrOptions2, setAttrs, designReplicate, designMarkState, useDesignCompare, designUnit, designUidReplicate, dotsLevels, canvasDots,
  attrGroups, setAttrOrder,
} = useSummaryData({
  projectUid, imageUids: computed(() => props.imageUids), setUid, module: props.module,
  shared: computed(() => entry.value.shared),
  // the board is mixed-popType: point the picker at the ACTIVE summary slot so it surfaces THAT plot's
  // population family — either the family its spec carries, or (for a spec offering a choice, like the
  // one Population summary) the family the slot has picked.
  activeSpecId: computed(() => {
    const c = entry.value.contents[entry.value.activeIndex]
    return c && c.kind === 'summary' ? c.ref : null
  }),
  // NB: read `state` inline rather than via the `st()` helper — that is declared below, and this
  // computed can be evaluated during useSummaryData's own setup (temporal dead zone).
  activePopType: computed(() => {
    const c = entry.value.contents[entry.value.activeIndex]
    if (!c) return null
    return ((c.state as Record<string, unknown> | undefined)?.popType as string | undefined) ?? null
  }),
  // an INTERACTIVE slot that slices by population declares its families on its registry entry (the two
  // track plots) — so the rail lists that plot's family, exactly as it follows a summary slot's spec.
  activeFamily: computed(() => {
    const c = entry.value.contents[entry.value.activeIndex]
    return c && c.kind === 'interactive' ? popTypeSpecFor(c.ref) : null
  }),
})

// Migrate boards persisted before a rename: a summary slot's `ref` IS the spec id (the four per-popType
// population summaries collapsed into one), an interactive slot's `ref` IS the view key (`VIEW_ALIASES`).
// A stale ref resolves to nothing and renders an empty slot.
for (const c of entry.value.contents) {
  if (c?.kind === 'interactive') {
    const v = { kind: c.ref }
    if (migrateViewKey(v)) c.ref = v.kind
    continue
  }
  if (!c || c.kind !== 'summary') continue          // slots may be empty (null)
  const state = (c.state ?? {}) as Record<string, unknown>
  const s = { specId: c.ref, popType: state.popType as string | undefined }
  if (migrateSpecId(s)) {
    c.ref = s.specId
    state.popType = s.popType
    c.state = state
  }
}

// ── slot content: active slot, add/clear, drag-swap ──────────────────────────────────────────────
const activeContent = computed<SlotContent | null>(() => entry.value.contents[entry.value.activeIndex] ?? null)
type PState = { sel: string[]; vis: VisProps; [k: string]: unknown }
const st = (c: SlotContent): PState => c.state as PState

// Which MANAGER a slot needs, straight from the registry that owns the slot's kind. Summary slots have
// no registry entry and take the default (the population picker) — see canvasManager.ts.
function railOf(c: SlotContent | null): RailKind {
  if (!c || c.kind !== 'interactive') return DEFAULT_RAIL
  return isClusterPanel(c.ref) ? clusterPanelRail(c.ref) : railFor(c.ref)
}
// CLUSTERING plots — one clustering run per board (see useClusterContext / ANALYSIS_CANVAS_PLAN Phase G):
// the clustering-group interactive views (UMAP) + the cluster panels (CLUSTER_PANELS registry). "Driven
// by the board's clustering run" and "wants the cluster pop manager" are the same statement, so this is
// now the rail declaration rather than a second, parallel test that could disagree with it.
const isClusterSlot = (c: SlotContent | null): boolean => railOf(c) === 'clusterPops'
// The "+ Plot…" picker: every board plot, filed by category (plots/plotPicker.ts) like every other
// picker. The views come STRAIGHT from the registries' `analysisBoard` flag — no key list here. There
// used to be one (`ANALYSIS_VIEWS`/`IMAGE_VIEWS`), which made the flag a lie: a view could set
// `analysisBoard: true` and never appear, because nothing read it.
const pickerOptions = computed<PlotOption[]>(() => {
  const out: PlotOption[] = [
    ...specs.value.map(s => specOption(s, `summary:${s.id}`)),
    ...boardViews().map(v => ({ ...v, value: `interactive:${v.key}` })),
  ]
  for (const [key, def] of Object.entries(CLUSTER_PANELS)) {
    if (!def.analysisBoard) continue
    // `trackOnly` no longer filters the picker — picking such a plot AUTO-SETS `clustPopType` (see
    // addPlot below), so the plot always self-configures. The old filter made these plots
    // unreachable when they'd be the user's FIRST cluster slot (the popType toolbar select is
    // guarded by `v-if="hasClusterSlot"`). `needsCols` still filters — those columns come from the
    // RUN, not from a user choice, so hiding a plot that has no data to draw is right.
    if (def.needsCols === 'hmmState' && !clustHmmStateCols.value.length) continue
    if (def.needsCols === 'hmmTransition' && !clustHmmTransitionCols.value.length) continue
    out.push({ ...viewOption(key, def), value: `interactive:${key}` })
  }
  return out
})

// the "+ Plot" value is "summary:<specId>" or "interactive:<viewKey>"
function addPlot(i: number, val: string) {
  if (!val) return
  const sep = val.indexOf(':'); const kind = val.slice(0, sep); const ref = val.slice(sep + 1)
  if (kind === 'summary') layout.setContent(props.canvasKey, i, { kind: 'summary', ref, state: { specId: ref, sel: [], vis: defaultVis() } })
  else if (kind === 'interactive') {
    // a view seeds its own new-panel state (registry `initialState`); cluster PANELS carry a `hl`
    // (highlight) bag and self-seed the rest (e.g. heatmap features)
    const state = INTERACTIVE_VIEWS[ref]?.initialState?.() ?? (isClusterPanel(ref) ? { hl: [] } : {})
    // The picker gets the popType from the plot: a `trackOnly` cluster panel — HMM states/
    // transitions, cell cards — adopts trackclust when picked, so the board self-configures
    // rather than dead-ending on "you can't pick this until you switch popType" (the popType
    // select is `v-if="hasClusterSlot"`, unreachable before the first cluster slot).
    if (isClusterPanel(ref) && CLUSTER_PANELS[ref].trackOnly && clustPopType.value !== 'trackclust')
      clustPopType.value = 'trackclust'
    layout.setContent(props.canvasKey, i, { kind: 'interactive', ref, state })
  }
  layout.setActive(props.canvasKey, i)
}
function clearSlot(i: number) { layout.setContent(props.canvasKey, i, null) }

// Panel letters: A, B, C… on each filled slot — the same letters the Legends and the export use
// (`panelLetters`). Undefined (older boards) reads as on.
const letters = computed(() => panelLetters(entry.value.contents))
const showLetters = computed<boolean>({ get: () => entry.value.panelLetters ?? true, set: v => (entry.value.panelLetters = v) })
// per-slot title (figure caption) — persisted in the slot's own state bag (survives navigation with the
// rest of the layout). Empty by default; drawn above the plot in the PDF export.
const slotTitle = (i: number): string => (entry.value.contents[i]?.state.title as string) ?? ''
function setSlotTitle(i: number, v: string) { const c = entry.value.contents[i]; if (c) c.state.title = v }

// duplicate a slot's plot into the NEXT EMPTY slot (deep-copy its state so you can tweak one thing);
// a full grid says so rather than doing nothing silently.
const toast = useToast()
function nextEmpty(from: number): number {
  const c = entry.value.contents
  for (let k = 1; k <= c.length; k++) { const j = (from + k) % c.length; if (!c[j]) return j }
  return -1
}
function duplicateSlot(i: number) {
  const src = entry.value.contents[i]
  if (!src) return
  const j = nextEmpty(i)
  if (j < 0) { toast.add({ severity: 'warn', life: 4000, summary: 'No free slot', detail: 'Add a row or column under Grid size first.' }); return }
  layout.setContent(props.canvasKey, j, { kind: src.kind, ref: src.ref, state: JSON.parse(JSON.stringify(src.state)) })
  layout.setActive(props.canvasKey, j)
}

// Undo / redo of the arrangement (`stores/analysisLayout.ts` keeps the steps; a plot's settings are not in them)
useWindowListener('keydown', e => {
  const step = e.defaultPrevented ? null : undoKey(e)
  if (!step) return
  e.preventDefault()
  layout[step](props.canvasKey)
})

// drag reorder via the slot's GRIP handle only (so interacting with the plot itself never starts a
// drag); drop swaps the two slots' contents.
const dragFrom = { i: -1 }
function onDrop(i: number) { if (dragFrom.i >= 0) layout.swap(props.canvasKey, dragFrom.i, i); dragFrom.i = -1 }

// ── global/local scope (drives eye-selection + vis), targeting the ACTIVE slot when local ─────────
const panelSel = (c: SlotContent) => scope.value === 'global' ? gSel.value : (st(c).sel ?? [])
const panelVis = (c: SlotContent) => scope.value === 'global' ? gVis.value : (st(c).vis ?? DEFAULT_VIS)
// The picker eyes reflect the STAGED selection in manual-apply mode (so a click updates the eye
// immediately while the plots stay on the committed gSel until Apply). Local scope isn't staged —
// per-panel selection doesn't have the click-burst pattern.
const pickerSel = computed(() => scope.value === 'global'
  ? (manualApply.value ? stagedSel.value : gSel.value)
  : (activeContent.value ? st(activeContent.value).sel : []))
// fall back to defaultVis() when the active slot has no local vis yet (matches ClusterPlots) — else the
// pop manager's `vis` is undefined and the whole PlotOptions styling block is hidden (the "cluster-tracks
// manager has no plot params" bug).
const activeVis = computed(() => scope.value === 'global' ? gVis.value : (activeContent.value ? (st(activeContent.value).vis ?? DEFAULT_VIS) : DEFAULT_VIS))
// the ONE selection toggle (utils/selection.ts) — four hosts had a copy of it each
const toggle = (arr: string[], v: string) => toggleSelected(arr, v)
// Reads the SAME registry policy as the module canvases (`singlePopFor`), so a single-population view
// behaves identically wherever it is hosted. No board plot declares it today — the one that does
// MUTATES, and the board is read-only — but a policy honoured by one host and not the other is how the
// two drift apart. (No view id named here: `interactiveViews.test.ts` forbids it, correctly.)
const activeSinglePop = computed(() => {
  const c = entry.value.contents[entry.value.activeIndex]
  return !!c && c.kind === 'interactive' && singlePopFor(c.ref)
})
function toggleTarget(valueName: string, pop: string, pt: string) {
  const k = tkey(pt, valueName, pop)
  const next = (cur: string[]) => toggleSelected(cur, k, { single: activeSinglePop.value })
  if (scope.value === 'global') {
    // manual-apply: stage the toggle; the plots stay on gSel until Apply is pressed. Escape hatch
    // for a heavily-populated board — useSummaryData.manualApply covers the rationale.
    if (manualApply.value) stagedSel.value = next(stagedSel.value)
    else gSel.value = next(gSel.value)
  } else if (activeContent.value) st(activeContent.value).sel = next(st(activeContent.value).sel ?? [])
}
// the picker's plot-order strip: the same selection, re-ordered (or with a chip clicked off)
function reorderTargets(keys: string[]) {
  if (scope.value === 'global') {
    if (manualApply.value) stagedSel.value = [...keys]
    else gSel.value = [...keys]
  } else if (activeContent.value) st(activeContent.value).sel = [...keys]
}
// the policy can change under an existing selection when the active SLOT changes — narrow rather than
// let a single-population plot draw one of several and say nothing
watch(activeSinglePop, single => {
  if (!single) return
  if (scope.value === 'global') {
    gSel.value = narrowToSingle(gSel.value)
    // narrow the staged set too, or Apply puts the dropped pops back on a single-pop plot
    if (manualApply.value) stagedSel.value = narrowToSingle(stagedSel.value)
  } else if (activeContent.value) st(activeContent.value).sel = narrowToSingle(st(activeContent.value).sel ?? [])
})
function setVis(patch: Partial<VisProps>) {
  if (scope.value === 'global') gVis.value = { ...gVis.value, ...patch }
  else if (activeContent.value) st(activeContent.value).vis = { ...(st(activeContent.value).vis ?? defaultVis()), ...patch }
}
// keyed by SLOT INDEX so a slot keeps one entry; identity holds while its selection does (see
// seriesMemo) — a template-built list must not hand every panel a "new" series array per render.
const memoSeries = seriesMemo<number>()
const panelSeries = (i: number, c: SlotContent): SeriesTarget[] => memoSeries(i, panelSel(c))

// the stats test each summary slot's last result actually ran (`auto` resolves it server-side from the
// group count) — the rail shows the ACTIVE slot's, so the user can see what `auto` chose. Keyed by slot
// index; a readout of the current result, not a persisted setting.
const readouts = ref<Record<number, PlotReadout>>({})
// A summary slot reports its own; an interactive view or cluster panel has only its registry declaration
// (which rail settings it reacts to) — read per KIND, so a slot that was a summary plot before can't
// leave its stale readout behind.
const activeReadout = computed<PlotReadout>(() => {
  const c = activeContent.value
  if (c?.kind === 'interactive') return declaredReadout(registeredControls(c.ref))
  return readouts.value[entry.value.activeIndex] ?? emptyReadout()
})

// ── cluster context: ONE clustering run per board (board-level popType + suffix in the shared bag) so
// the board's gating store is driven unambiguously; only active when a cluster slot exists. ────────────
const hasClusterSlot = computed(() => entry.value.contents.some(isClusterSlot))
const clustPopType = computed<'clust' | 'trackclust'>({
  get: () => (entry.value.shared.clustPopType as 'clust' | 'trackclust') ?? 'clust',
  set: v => (entry.value.shared.clustPopType = v) })
const clustSuffix = computed<string>({
  get: () => (entry.value.shared.clustSuffix as string) ?? 'default',
  set: v => (entry.value.shared.clustSuffix = v) })
// the board's own gating store (its cluster slots' pop tree + read-only manager)
const clustG = provideGatingStore(clustPopType.value)
const { suffixes: clustSuffixes, clusterIds: clustClusterIds, clusterRunAt: clustRunAt, validUids: clustValidUids,
        featureOptions: clustFeatureOptions, labelMap: clustNameMap, channelNames: clustChannelNames,
        hmmStateCols: clustHmmStateCols, hmmTransitionCols: clustHmmTransitionCols, shownPopsFor,
        clusterAxes: clustAxes, allFeatures: clustAllFeatures } =
  useClusterContext({ projectUid, imageUids: computed(() => props.imageUids),
                      popType: clustPopType, suffix: clustSuffix, enabled: hasClusterSlot, g: clustG })

// cluster HIGHLIGHT — global (shared, one run per board) or per-slot (local), same scope as summary
const clustHl = computed<string[]>({ get: () => (entry.value.shared.clustHl as string[]) ?? [], set: v => (entry.value.shared.clustHl = v) })
const clustHlOf = (c: SlotContent): string[] => (st(c).hl as string[]) ?? []
const panelClustHl = (c: SlotContent) => scope.value === 'global' ? clustHl.value : clustHlOf(c)
const activeClustHl = computed(() => scope.value === 'global' ? clustHl.value
  : (activeContent.value ? clustHlOf(activeContent.value) : []))
const activeIsCluster = computed(() => isClusterSlot(activeContent.value))
// the manager the rail should show, from the active slot's registry entry
const activeRail = computed<RailKind>(() => railOf(activeContent.value))
// the active slot's plot is PRECOMPUTED (its populations come from an analysis run, not the picker)
const activeIsPrecomputed = computed(() => {
  const c = activeContent.value
  if (!c || c.kind !== 'summary') return false
  const spec = specById.value[c.ref]
  return !!spec && isPrecomputedSpec(spec)
})
// a renamed cluster pop stays highlighted under its new path (global + each slot's own), as on the
// cluster page — else the UMAP drops it until its eye is toggled again. Skipped while the tree is
// transiently empty (load / run switch), which would read as "every pop deleted".
watchPopRenames(() => clustG.flat, remap => {
  if (!clustG.flat.length) return
  clustHl.value = remapPopKeys(clustHl.value, remap)
  for (const c of layout.contentsAndHistory(props.canvasKey)) if (isClusterSlot(c) && Array.isArray(st(c).hl)) st(c).hl = remapPopKeys(clustHlOf(c), remap)
})
function toggleClustHl(path: string) {
  if (scope.value === 'global') clustHl.value = toggle(clustHl.value, path)
  else if (activeContent.value) st(activeContent.value).hl = toggle(clustHlOf(activeContent.value), path)
}

// ── flow-model rail: the vault's pick, held here exactly as the cluster highlight is — GLOBAL in the
// board's shared bag, LOCAL in the active slot's own state. Same shape `FlowPlots` uses on the module
// page, so a flow plot receives its model through the standard context bag on both surfaces and needs
// no board-specific branch of its own. ───────────────────────────────────────────────────────────────
const flowModel = computed<string>({
  get: () => (entry.value.shared.flowModel as string) ?? '', set: v => (entry.value.shared.flowModel = v) })
const panelFlowModel = (c: SlotContent) =>
  scope.value === 'global' ? flowModel.value : ((st(c).model as string | undefined) ?? flowModel.value)
const activeFlowModel = computed(() => scope.value === 'global' ? flowModel.value
  : (activeContent.value ? ((st(activeContent.value).model as string | undefined) ?? flowModel.value) : flowModel.value))
// global → local keeps what's drawn: each slot's own copy starts from the global value it showed —
// only the fields its rail reads (a self-contained view may own a same-named key for something else)
const setScope = scopeSetter(scope, () => {
  for (const c of layout.contentsAndHistory(props.canvasKey)) {
    const s = st(c), rail = railOf(c)
    s.vis = scopeCopy(gVis.value)
    if (rail === DEFAULT_RAIL || rail === 'pops') s.sel = scopeCopy(gSel.value)
    if (rail === 'clusterPops') s.hl = scopeCopy(clustHl.value)
    if (rail === 'flowModels') s.model = flowModel.value
  }
})
function setFlowModel(v: string) {
  if (scope.value === 'global') flowModel.value = v
  else if (activeContent.value) st(activeContent.value).model = v
}

// context handed to an interactive slot: cluster views get the board cluster run + shown pops; flow
// views get the vault's model; the self-contained views (gating strategy, filmstrip) just get the
// image/project context.
function ctxFor(c: SlotContent, i: number) {
  if (isClusterSlot(c)) return {
    projectUid: projectUid.value, imageUids: clustValidUids.value, setUid: setUid.value,
    popType: clustPopType.value, suffix: clustSuffix.value,
    shownPops: shownPopsFor(panelClustHl(c)), vis: panelVis(c),
    axes: clustAxes.value[clustSuffix.value] ?? null, nameMap: clustNameMap.value,
    features: clustAllFeatures.value,   // what the run clustered on — the map can be coloured by one
  }
  const base = { projectUid: projectUid.value, imageUids: props.imageUids, setUid: setUid.value, vis: panelVis(c) }
  if (railOf(c) === 'flowModels') return { ...base, model: panelFlowModel(c) }
  // A plot on the POPULATION rail is part of the board's comparison, so it gets the same four things a
  // SummaryPanel gets: the selection, the compare mode + its attributes, and the pool toggle. The plot
  // decides what to do with them; a self-contained view declares `rail: 'none'` and never sees them.
  // (No `popColors`: the two track plots identify a group by its facet TITLE, not by a colour, so
  // passing the map would be a prop wired to nothing — the failure this file's rail comments warn about.)
  if (railOf(c) === 'pops') return {
    ...base, series: panelSeries(i, c), popTypes: popTypesFor(c.ref),
    compareMode: compareMode.value, groupAttr: panelGroupAttr.value, groupOrder: attrGroups.value, poolGroups: poolGroups.value,
  }
  return base
}

// props for a cluster PANEL slot (CLUSTER_PANELS): the common bag + the panel-specific props its registry
// entry maps from the shared cluster context — so the slot renders with one generic <component v-bind>.
function clusterPanelProps(i: number) {
  const c = entry.value.contents[i]!
  const ctx = { featureOptions: clustFeatureOptions.value, nameMap: clustNameMap.value,
                channelNames: clustChannelNames.value,
                hmmStateCols: clustHmmStateCols.value, hmmTransitionCols: clustHmmTransitionCols.value }
  return {
    index: i, active: i === entry.value.activeIndex, arrange: null, docked: true,
    projectUid: projectUid.value, setUid: setUid.value, imageUids: clustValidUids.value,
    popType: clustPopType.value, suffix: clustSuffix.value,
    shownPops: shownPopsFor(panelClustHl(c)), vis: panelVis(c), state: c.state,
    persistKey: `${props.canvasKey}:slot:${i}`,
    // the rail's Reload plots button — cluster panels refetch on it, same as ClusterPlots' bag — and on
    // any gate write (their pops are cluster-run keys the targeted summary rule can't match)
    reloadToken: reloadToken.value + anyPopChange.value,
    ...(CLUSTER_PANELS[c.ref].props?.(ctx) ?? {}),
  }
}

// Remap vanished pops on every slot's LOCAL selection, those in the undo history included (the
// composable prunes the global one). Uses the composable's shared `localSelRemap` so a rename carries a
// local highlight over to the pop's new tkey with the same uid-aware semantics as the global prune. Guard on a non-empty segPops —
// it's transiently [] during load/image-switch, and remapping then would wipe (and then
// persist-empty) a restored per-slot selection.
watch(segPops, () => {
  if (!segPops.value.length) return
  const remap = localSelRemap.value
  for (const c of layout.contentsAndHistory(props.canvasKey)) if (Array.isArray(st(c).sel)) st(c).sel = remap(st(c).sel)
})

// ── PDF export: capture each filled slot to a PNG (hiding the drag grips), keyed by its grid-area ──
const gridRef = useTemplateRef<HTMLElement>('gridRef')
const capturing = ref(false)
function labelFor(c: SlotContent): string {
  if (c.kind === 'summary') return specById.value[c.ref]?.label ?? c.ref
  if (isClusterPanel(c.ref)) return CLUSTER_PANELS[c.ref].label
  return INTERACTIVE_VIEWS[c.ref]?.label ?? c.ref
}
// panel instances by slot index, so we can ask each for a PLOT-ONLY, LIGHT-theme image (no chrome) and
// pull the summary plot's aggregated CSV. Both panel types expose exportImage(); summary also getCsv().
type SummaryRef = { getCsv(): string | null | Promise<string | null>; getStatsCsv?(): string; csvName?(): string; exportImage(): Promise<string | null>; exportSvg?(): string | null | Promise<string | null>; isBusy?(): boolean; legendFacts?(): SummaryLegendFacts | null; stalePops?(): StalePops | undefined }
type ExportRef = { exportImage(): Promise<string | null>; exportSvg?(): string | null | Promise<string | null>; isBusy?(): boolean; stalePops?(): StalePops | undefined }
const summaryRefs = new Map<number, SummaryRef>()
const interactiveRefs = new Map<number, ExportRef>()
function setSummaryRef(i: number, el: unknown) { if (el) summaryRefs.set(i, el as SummaryRef); else summaryRefs.delete(i) }
function setInteractiveRef(i: number, el: unknown) { if (el) interactiveRefs.set(i, el as ExportRef); else interactiveRefs.delete(i) }

type PdfSlotOut = PdfSlot & { name: string }   // the export's slot (plots/pdf.ts), always named
// `vector` (board→SVG export): additionally capture each slot's true-vector SVG where the panel offers
// one (summary/heatmap/UMAP/gating); slots without `exportSvg` (image/filmstrip, HMM) leave `svg` null
// and the board embeds their PNG as raster (docs/ANALYSIS.md). PNG is always captured as the fallback.
async function capturePage(vector = false) {
  const gridEl = gridRef.value
  if (!gridEl) return { aspect: 1, slots: [] as PdfSlotOut[] }
  const slotEls = Array.from(gridEl.querySelectorAll('.lc-slot')) as HTMLElement[]
  capturing.value = true
  await new Promise(r => requestAnimationFrame(() => r(null)))   // let the grip-hide take effect
  // …and wait for every panel to STOP loading. One rAF only covered the grip; a slot still fetching or
  // drawing was captured as-is, which put a blank plot into the finished PDF with no error. Bounded, so
  // a stuck panel degrades to the old behaviour instead of hanging the export button.
  const settled = await awaitIdle(() => anyBusy([...summaryRefs.values(), ...interactiveRefs.values()]))
  if (!settled) console.warn('[board export] a panel was still loading; capturing anyway')
  // measure the grid + each slot so the PDF reproduces the ON-SCREEN layout (spans, plates, row height,
  // gaps) exactly — the board IS the layout guide, so slots land at their real proportions/positions.
  const gr = gridEl.getBoundingClientRect()
  const slots: PdfSlotOut[] = []
  try {
    for (let i = 0; i < entry.value.contents.length; i++) {
      const c = entry.value.contents[i]
      const el = slotEls[i]
      if (!c || !el) continue
      await yieldToPage()   // between slots: each capture is synchronous work, keep the page live
      // prefer the panel's plot-only light-theme export; fall back to a white-ground DOM snapshot
      // (e.g. filmstrip/image slots, which are already screenshots) with the chrome hidden.
      // summary + cluster-heatmap panels expose exportImage()/getCsv() (summaryRefs); other interactive
      // views expose exportImage() (interactiveRefs); anything else → white-ground DOM snapshot.
      const summaryLike = c.kind === 'summary' || isClusterPanel(c.ref)
      const ref = summaryLike ? summaryRefs.get(i) : c.kind === 'interactive' ? interactiveRefs.get(i) : undefined
      let png: string | null = null
      let svg: string | null = null
      if (vector) svg = (await ref?.exportSvg?.()) ?? null    // vector when the panel provides it
      png = (await ref?.exportImage?.()) ?? null              // always capture the raster fallback
      if (!png) png = await plotHostToImageURL(el, PAPER)
      const csv = summaryLike ? (await summaryRefs.get(i)?.getCsv?.() ?? null) : null
      const sr = el.getBoundingClientRect()
      const rect = { x: (sr.left - gr.left) / gr.width, y: (sr.top - gr.top) / gr.height,
                     w: sr.width / gr.width, h: sr.height / gr.height }
      slots.push({ rect, png, svg, name: dataName(c, i), title: (c.state.title as string) || undefined, csv,
                   letter: showLetters.value ? letters.value[i] ?? undefined : undefined })
    }
  } finally { capturing.value = false }
  return { aspect: gr.width / Math.max(1, gr.height), slots }
}
// A slot's data file name: the plot's label plus its axis descriptor (measure ± groupBy), so two
// same-type plots are told apart in the zip and among a PDF's attachments.
function dataName(c: SlotContent, i: number): string {
  const axis = summaryRefs.get(i)?.csvName?.() ?? ''
  return axis ? `${labelFor(c)}_${axis}` : labelFor(c)
}
// the shown (aggregated) data for every summary slot — for the standalone CSV export (data → Prism).
async function collectCsvs(): Promise<{ name: string; csv: string | null }[]> {
  const out: { name: string; csv: string | null }[] = []
  for (let i = 0; i < entry.value.contents.length; i++) {
    const c = entry.value.contents[i]
    if (c && (c.kind === 'summary' || isClusterPanel(c.ref))) {
      const base = dataName(c, i)
      out.push({ name: base, csv: await summaryRefs.get(i)?.getCsv?.() ?? null })
      // Stats sidecar: `{base}.stats.csv`. Emit only when the panel actually has a `comparisons`
      // result to serialise; skipped entries would just be empty files in the zip. See
      // STATS_ANNOTATIONS_PLAN.md → D7.
      const statsCsv = summaryRefs.get(i)?.getStatsCsv?.() ?? ''
      if (statsCsv) out.push({ name: `${base}.stats`, csv: statsCsv })
    }
  }
  return out
}
// One figure legend per filled slot, lettered in slot order (`utils/panelLegend.ts`): a summary panel
// from what it draws (`legendFacts`), any other view from its label, label set and populations.
function collectLegends(): string[] {
  const out: string[] = []
  entry.value.contents.forEach((c, i) => {
    if (!c) return
    const letter = letters.value[i] ?? ''
    // the caption typed above the slot names the panel; else the plot's own title
    const title = slotTitle(i).trim() || (st(c).vis as { title?: string } | undefined)?.title
    const facts = c.kind === 'summary' ? summaryRefs.get(i)?.legendFacts?.() : null
    const valueName = typeof st(c).valueName === 'string' ? st(c).valueName as string : undefined
    // the picks the view draws: the selection also keeps other plots' families
    const { popType, picks } = drawnPicks(c.kind === 'interactive' ? popTypeSpecFor(c.ref) : null, st(c).popType as string | undefined,
                                          railOf(c) === 'pops' ? panelSeries(i, c) : [])
    const legend = facts ? summaryLegend(letter, { ...facts, title })
                   : viewLegend(letter, { label: labelFor(c), title, valueName,
                     pops: picks.map(t => `${t.valueName}${t.pop}`), tracks: isTrackFamily(popType),
                     stale: (summaryRefs.get(i) ?? interactiveRefs.get(i))?.stalePops?.() })
    // a view's own addition (the image strip: its display ranges)
    const note = c.kind === 'interactive' ? INTERACTIVE_VIEWS[c.ref]?.legendNote?.(st(c)) : ''
    out.push(note ? `${legend} ${note}` : legend)
  })
  return out
}
// What this board shows, for the parameter table (`boardParamsScope`): each slot's rail + resolved
// selection, and the board's one cluster run.
function paramsScope(): BoardParamsScope {
  const slots = entry.value.contents.filter((c): c is SlotContent => !!c).map(c => ({
    rail: railOf(c), sel: panelSel(c),
    valueName: typeof st(c).valueName === 'string' ? st(c).valueName as string : undefined,
  }))
  return boardParamsScope(slots, { popType: clustPopType.value, suffix: clustSuffix.value })
}
// ── Frozen Parameters snapshot (utils/boardProvenance) ──────────────────────
// Re-taken when a plot is added, replaced or re-scoped, so the export can say what the board was made
// with instead of rebuilding it. Taken once the board's plots are idle (a selection still settling is
// not an edit) and re-checked then; the debounce makes a burst of edits one request.
const plotSig = computed(() => entry.value.contents.map(c => (c ? `${c.kind}:${c.ref}` : '')))
// the slots the board was OPENED with; a board replaced from disk (another client's write → `load()`)
// is opened afresh, so its new slots are not an edit made here
let baselinePlots = [...plotSig.value]
watch(entry, (n, o) => { if (n !== o) baselinePlots = [...plotSig.value] })
function snapKeyNow() {
  const sc = snapshotScope(props.imageUids, paramsScope())
  return { sc, key: paramsScopeKey(sc, plotSig.value) }
}
const snapshotter = debouncedLatest<void>(async (_arg, isCurrent, signal) => {
  await waitForPlotsIdle()
  const { sc, key } = snapKeyNow()
  if (!projectUid.value || !sc.imageUids.length || !isCurrent() ||
      !snapshotDue(entry.value.paramsSnapshot, key, plotSig.value, baselinePlots)) return
  // background snapshot: quiet, and a reply the server refused is simply not snapshotted (no reply → onError)
  const d = await getJson<{ rows?: HistoryParamsRow[] } | null>(
    historyParamsUrl(projectUid.value, sc.imageUids, { pops: sc.pops, clusterRuns: sc.clusterRuns }), { quiet: true, signal })
    .catch(e => { if (e instanceof ApiError && e.status > 0) return null; throw e })
  if (!d?.rows || !isCurrent() || snapKeyNow().key !== key) return
  entry.value.paramsSnapshot = { takenAt: new Date().toISOString(), key, scope: sc, rows: d.rows }
}, { wait: 1500, onError: e => console.warn('[board] parameters snapshot failed', e) })
watch(() => snapKeyNow().key, () => snapshotter.schedule(), { immediate: true })
onBeforeUnmount(() => snapshotter.cancel())

defineExpose({ capturePage, collectCsvs, collectLegends, paramsScope, paramsSnapshot: () => entry.value.paramsSnapshot ?? null })

// ── Canvas Share (Kiwi's canvas Share button) ──────────────────────────────
// LayoutCanvas is a GRID canvas — docked CanvasPanels skip `setGeom`, so the composable's default
// store-based `sharePanelHits` finds nothing. Instead, compute PanelHits from grid slot DOM rects
// on entry to share mode: each filled slot's `getBoundingClientRect()` minus the grid element's
// origin gives workspace-CSS-px coords the selection overlay can hit-test in the same frame the
// grid renders in.
// Reshow surface stays inline (same shape as ClusterPlots / GatingPlots); zoom-to-source is
// disabled — Analysis-board restore across projects would need SummaryCanvas-style
// `reresolvePops` + a cross-tab layout restore path.
const slotEls = new Map<number, HTMLElement>()
function setSlotEl(i: number, el: unknown) {
  if (el instanceof HTMLElement) slotEls.set(i, el)
  else slotEls.delete(i)
}
// A tick bumped on entering share mode + on window resize forces `sharePanelHits` to recompute
// against fresh DOM rects. Grid geometry doesn't change during a share session in practice, so a
// single snapshot per entry is enough — mid-share resize would just leave a stale hit region.
const slotHitsTick = ref(0)
function bumpSlotHits() { slotHitsTick.value += 1 }
const layoutHits = computed<PanelHit[]>(() => {
  void slotHitsTick.value
  const grid = gridRef.value; if (!grid) return []
  const gRect = grid.getBoundingClientRect()
  const out: PanelHit[] = []
  for (let i = 0; i < entry.value.contents.length; i++) {
    if (!entry.value.contents[i]) continue          // empty slot — nothing to share
    const el = slotEls.get(i); if (!el) continue
    const r = el.getBoundingClientRect()
    if (r.width <= 0 || r.height <= 0) continue
    out.push({ id: i, geom: { x: r.left - gRect.left, y: r.top - gRect.top, w: r.width, h: r.height } })
  }
  return out
})
const reshown = ref<CaptureEnvelope | null>(null)
const reshowStore = useCaptureReshowStore()
const moduleTag = computed(() => `analysis:${projectUid.value}`)
watch(() => reshowStore.pending, () => {
  const env = reshowStore.consumeFor(moduleTag.value)
  if (env) reshown.value = env
}, { immediate: true })
const share = useCanvasShare({
  projectUid: () => projectUid.value,
  canvasKey: () => props.canvasKey,
  panels: () => entry.value.contents.map((_, i) => ({ id: i })).filter((_, i) => !!entry.value.contents[i]),
  panelHits: () => layoutHits.value,
  label: () => `analysis · ${entry.value.contents.filter(Boolean).length}/${entry.value.contents.length} slots`,
  buildPlotSpec: ({ panelCount }) => ({ specId: 'analysis-board',
    params: { canvasKey: props.canvasKey, panelCount } }),
  buildEnvelope: ({ selected, workspaceOrigin }) => {
    // Envelope shape mirrors SummaryCanvas as closely as possible so a future zoom-to-source can
    // adopt the reresolvePops policy. plotRef.specId = the slot's ref (spec.id / view key /
    // cluster kind); plotRef.ui = the slot's state bag. dataSlice carries board imageUids +
    // setUid so a re-open picks the same context.
    const { x: x0, y: y0 } = workspaceOrigin
    return selected.map((e: SharePanelExported) => {
      const c = entry.value.contents[e.id]
      const plotRef: Record<string, unknown> = c
        ? { specId: String(c.ref ?? ''), kind: String(c.kind ?? ''), ui: { ...c.state } }
        : { specId: '' }
      return {
        panelId: String(e.id),
        position: { x: e.geom.x - x0, y: e.geom.y - y0, w: e.geom.w, h: e.geom.h },
        plotRef,
        dataSlice: {
          imageUids: props.imageUids,
          setUid: setUid.value ?? null,
          module: props.module ?? null,
        },
      }
    })
  },
  onSaveSuccess: (env) => { reshown.value = env },
})
const { shareSel, sharePanelHits, pendingShare, shareBusy, shareToast,
        onShareCancel, onShareConfirm, onAnnotateCancel, onAnnotateSave, dismissShareToast } = share
watch(() => shareSel.active.value, on => {
  if (on) { reshown.value = null; bumpSlotHits() }
})
// Reshow surface bindings (zoom-to-source deferred; frame + marks still show).
const reshownAddress = computed(() => resolveStoredAddress(reshown.value?.address, projectUid.value))
const reshownAddressLine = computed(() => {
  const panelsN = (reshown.value?.panels?.length) ?? 0
  return panelsN > 0 ? `analysis · ${panelsN} panels` : `analysis · board`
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
  <div class="layout-canvas">
    <div v-if="!imageUid" class="cc-empty-inline cc-empty-pane">Select images above to plot</div>
    <template v-else>
      <!-- controls, grouped so nothing crowds: Layout row (uniform + custom sliders), Plates row
           (varied presets, wraps to two lines), then the data/compare row. -->
      <div class="lc-bar">
        <div class="lc-row cc-row cc-row-loose">
          <span class="lc-lbl cc-eyebrow">Layout</span>
          <ChipSelect variant="segmented" :options="uniformOptions" :model-value="uniformMatchId"
                      v-tooltip.bottom="'Uniform grids'" aria-label="Uniform grid layout"
                      @update:model-value="v => applyPreset(UNIFORM_PRESETS, v as string)" />
          <!-- custom grid size + slot height, tucked into a ⚙ popover to keep the bar tidy -->
          <div class="lc-opts">
            <button ref="optsBtn" class="lc-gear cc-btn cc-btn-ghost cc-btn-icon" data-guide="board.options" :class="{ 'cc-btn-on': optsOpen }" @click="optsOpen = !optsOpen"
                    v-tooltip.bottom="'Grid size & slot height'"><i class="pi pi-sliders-h" /></button>
            <TeleportPopover v-model="optsOpen" :anchor="optsBtn">
              <div class="lc-pop">
                <label class="lc-pop-row cc-muted" v-tooltip.top="'Number of plot columns on the board'"><span>cols</span>
                  <input type="range" min="1" max="6" :value="entry.cols"
                         @input="layout.resizeLive(canvasKey, uniform(+($event.target as HTMLInputElement).value, entry.rows))"
                         @change="layout.endResize(canvasKey)" />
                  <span class="lc-val">{{ entry.cols }}</span></label>
                <label class="lc-pop-row cc-muted" v-tooltip.top="'Number of plot rows on the board'"><span>rows</span>
                  <input type="range" min="1" max="6" :value="entry.rows"
                         @input="layout.resizeLive(canvasKey, uniform(entry.cols, +($event.target as HTMLInputElement).value))"
                         @change="layout.endResize(canvasKey)" />
                  <span class="lc-val">{{ entry.rows }}</span></label>
                <label class="lc-pop-row cc-muted" v-tooltip.top="'Height of each plot slot in pixels'"><span>height</span>
                  <input type="range" min="160" max="720" step="10" :value="rowHeight"
                         @input="rowHeight = +($event.target as HTMLInputElement).value" />
                  <span class="lc-val">{{ rowHeight }}</span></label>
              </div>
            </TeleportPopover>
          </div>
          <div class="cc-btn-group">
            <button class="cc-btn cc-btn-bare cc-btn-icon" type="button" :disabled="!layout.canUndo(canvasKey)" aria-label="Undo"
                    v-tooltip.bottom="'Undo (Ctrl+Z)'" @click="layout.undo(canvasKey)"><i class="pi pi-undo" /></button>
            <button class="cc-btn cc-btn-bare cc-btn-icon" type="button" :disabled="!layout.canRedo(canvasKey)" aria-label="Redo"
                    v-tooltip.bottom="'Redo (Ctrl+Shift+Z)'" @click="layout.redo(canvasKey)"><i class="pi pi-undo cc-icon-redo" /></button>
          </div>
          <!-- A4 sheet lock: keep the board at page proportions (WYSIWYG with the PDF) or let it fill -->
          <ChipSelect variant="segmented" :options="SHEET_OPTIONS" :model-value="sheet" aria-label="Sheet size"
                      v-tooltip.bottom="'A4 locks the board to page proportions; Free fills the width'"
                      @update:model-value="v => sheet = v as 'free' | 'a4-portrait' | 'a4-landscape'" />
          <button class="lc-letters cc-btn cc-btn-ghost cc-btn-dense" type="button" :class="{ 'cc-btn-on': showLetters }"
                  :aria-pressed="showLetters" aria-label="Panel letters" data-guide="board.letters"
                  v-tooltip.bottom="showLetters ? 'Panel letters on — on the board and in the export' : 'Show panel letters A, B, C…'"
                  @click="showLetters = !showLetters">A B C</button>
          <!-- fit-to-view zoom (visual only; the exported page is unchanged) -->
          <CanvasZoomControl v-if="sheet !== 'free'" :zoom="zoom"
                             @update:zoom="setZoom" @fit-width="fitWidth" @fit-height="fitHeight" @reset="resetZoom" />
          <!-- clustering run: ONE per board (drives all cluster slots + the cluster pop manager) -->
          <div v-if="hasClusterSlot" class="lc-clust" v-tooltip.bottom="'Clustering run shown by this board’s cluster plots'">
            <span class="lc-lbl cc-eyebrow">cluster</span>
            <select v-model="clustPopType">
              <option value="clust">cells</option>
              <option value="trackclust">tracks</option>
            </select>
            <select v-model="clustSuffix">
              <option v-if="!clustSuffixes.length" :value="clustSuffix">{{ clustSuffix }}</option>
              <option v-for="s in clustSuffixes" :key="s" :value="s">{{ s }}</option>
            </select>
          </div>
          <!-- compare + pool sit at the right of the layout row -->
          <div class="lc-right">
            <!-- the tip sits on the mode select, not the row: the design mark below has its own -->
            <div v-if="canCompare" class="lc-compare">
              <span class="lc-lbl cc-eyebrow">compare</span>
              <select v-model="compareMode" v-tooltip.bottom="'Compare across the selected images'">
                <option value="image">this image</option>
                <option value="per_image">per image</option>
                <option value="summarised">pooled</option>
                <option value="by_attr" :disabled="!setAttrs.length">by attribute</option>
              </select>
              <template v-if="compareMode === 'by_attr'">
                <select v-model="compareAttr" v-tooltip.bottom="'Attribute to group by'"><option v-for="a in setAttrs" :key="a.name" :value="a.name">{{ a.name }}</option></select>
                <template v-if="attrOptions2.length">
                  <span class="lc-x">×</span>
                  <select v-model="compareAttr2" v-tooltip.bottom="'Optional second attribute to combine (e.g. Treatment × Mouse)'">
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
              <DotsSelect v-model="canvasDots" label-class="cc-eyebrow" :levels="dotsLevels" :design-n="dotsLevels.find(l => l.value === 'replicate')?.label" />
            </div>
            <CcToggle class="lc-pool" v-model="poolGroups" label="pool to groups"
              v-tooltip.bottom="'Pool across populations and images so each plot shows one series per Split-by group only'" />
          </div>
        </div>
        <div class="lc-row cc-row cc-row-loose">
          <span class="lc-lbl cc-eyebrow">Plates</span>
          <ChipSelect variant="pill" :options="plateOptions" :model-value="plateMatchId"
                      v-tooltip.bottom="'Comic plates — varied-size panels, matched to the sheet orientation'"
                      aria-label="Comic plate layout"
                      @update:model-value="v => applyPreset(platePresets, v as string)" />
          <!-- custom plate builder: drag cells to merge into varied-size panels -->
          <div class="lc-opts">
            <button ref="builderBtn" class="cc-btn cc-btn-ghost lc-custom" :class="{ 'cc-btn-on': builderOpen }" @click="builderOpen = !builderOpen"
                    v-tooltip.bottom="'Build a custom plate — drag cells to merge, click a merge to split'">
              <i class="pi pi-th-large" /> Custom…</button>
            <TeleportPopover v-model="builderOpen" :anchor="builderBtn">
              <div class="lc-pop">
                <PlateBuilder :cols="entry.cols" :rows="entry.rows" :slot-areas="entry.slotAreas"
                              @apply="applyCustomPlate" @cancel="builderOpen = false" />
              </div>
            </TeleportPopover>
          </div>
        </div>
      </div>

      <div class="lc-body">
        <!-- scroll viewport → .lc-zoom (scaled footprint, centred) → the grid (visually scaled) -->
        <div ref="canvasWrapRef" class="lc-canvas-wrap">
        <div class="lc-zoom" :style="zoomWrapStyle">
        <div ref="gridRef" class="lc-grid" :class="{ capturing }" :style="[gridStyle, gridZoomStyle]">
          <!-- reorder drag: the drag SOURCE is the panel header's drag icon (CanvasPanel, docked);
               its native dragstart bubbles here, so the grip lives IN the header (aligned with the
               other buttons) instead of a fragile absolute overlay that collided with the pin. -->
          <div v-for="(area, i) in entry.slotAreas" :key="i" class="lc-slot"
               :ref="el => setSlotEl(i, el)"
               :class="{ active: i === entry.activeIndex, filled: !!entry.contents[i] }"
               :style="{ gridArea: area }"
               @dragstart="dragFrom.i = i" @dragend="dragFrom.i = -1"
               @dragover.prevent @drop.prevent="onDrop(i)"
               @mousedown="layout.setActive(canvasKey, i)">
            <!-- per-slot title (figure caption) — persisted in the slot's state, drawn above the plot
                 in the PDF export (pdf.ts). Only for filled slots. -->
            <span v-if="showLetters && letters[i]" class="lc-slot-letter">{{ letters[i] }}</span>
            <input v-if="entry.contents[i]" class="lc-slot-cap" :value="slotTitle(i)" v-tooltip.top="'Caption drawn above this plot on export'"
                   @input="setSlotTitle(i, ($event.target as HTMLInputElement).value)"
                   @mousedown.stop placeholder="Add a title…" />
            <div class="lc-slot-plot">
            <!-- summary plot -->
            <SummaryPanel v-if="entry.contents[i]?.kind === 'summary' && specById[entry.contents[i]!.ref]"
                          :ref="el => setSummaryRef(i, el)"
                          :index="i" :active="i === entry.activeIndex" :docked="true" :arrange="null"
                          :spec="specById[entry.contents[i]!.ref]"
                          :project-uid="projectUid" :image-uid="imageUid"
                          :set-uid="panelSetUid" :image-uids="panelImageUids" :scope="panelScope"
                          :group-attr="panelGroupAttr" :group-order="attrGroups" :replicate-attrs="designReplicate" :unit-attrs="designUnit" :canvas-stat-unit="canvasDots" :uid-replicate="designUidReplicate" :series="panelSeries(i, entry.contents[i]!)" :series-color="seriesColor"
                          :vis="panelVis(entry.contents[i]!)" :ui="entry.contents[i]!.state" :collapse-series="poolGroups"
                          :reload-token="panelReloadToken(panelSeries(i, entry.contents[i]!))" :persist-key="`${canvasKey}:slot:${i}`" :any-pop-change="anyPopChange"
                          @activate="layout.setActive(canvasKey, i)" @remove="clearSlot(i)" @duplicate="duplicateSlot(i)"
                          @readout="readouts[i] = $event" />
            <!-- cluster PANEL (heatmap / HMM …) — rendered GENERICALLY from the CLUSTER_PANELS registry
                 (docked, board's single cluster run); no per-plot branch -->
            <component v-else-if="entry.contents[i] && isClusterPanel(entry.contents[i]!.ref)"
                       :is="CLUSTER_PANELS[entry.contents[i]!.ref].component" :ref="(el: unknown) => setSummaryRef(i, el)"
                       v-bind="clusterPanelProps(i)"
                       @activate="layout.setActive(canvasKey, i)" @remove="clearSlot(i)" @duplicate="duplicateSlot(i)" />
            <!-- interactive plot (UMAP / gating-strategy / …) -->
            <InteractivePanel v-else-if="entry.contents[i]?.kind === 'interactive' && INTERACTIVE_VIEWS[entry.contents[i]!.ref]"
                              :ref="el => setInteractiveRef(i, el)"
                              :index="i" :active="i === entry.activeIndex" :docked="true"
                              :view="entry.contents[i]!.ref" :context="ctxFor(entry.contents[i]!, i)" :state="entry.contents[i]!.state"
                              :duplicable="true" :persist-key="`${canvasKey}:slot:${i}`"
                              @activate="layout.setActive(canvasKey, i)" @remove="clearSlot(i)" @duplicate="duplicateSlot(i)" />
            <!-- empty slot: add a plot (summary spec or interactive view) -->
            <div v-else class="lc-add">
              <PlotPicker :options="pickerOptions" data-guide="board.addPlot" tip="Add a plot to this slot"
                          @pick="addPlot(i, $event)" />
              <span class="lc-add-hint cc-muted cc-fs-xs">empty slot</span>
            </div>
            </div>
          </div>
          <!-- Share Phase 1 — selection overlay. Mounted INSIDE .lc-grid so its hit-test coords
               are in the same frame `layoutHits` computed against. -->
          <CanvasSelectionOverlay v-if="shareSel.active.value"
                                  :panels="sharePanelHits"
                                  :selection="shareSel"
                                  address-line="analysis · board"
                                  @cancel="onShareCancel" @share="onShareConfirm" />
          <!-- Share Phase 2 — annotate + Save. -->
          <FrameAnnotator v-if="pendingShare && !reshown"
                          :frame-data-url="pendingShare.composite"
                          :address-line="`analysis · ${pendingShare.panels.length} panels`"
                          :busy="shareBusy"
                          v-model:attach-to-kiwi="share.captureDest.attachToKiwi.value"
                          v-model:send-to-paired="share.captureDest.sendToPaired.value"
                          @save="onAnnotateSave" @cancel="onAnnotateCancel" />
          <!-- Reshow (Kiwi refocus / Blackboard click). Zoom-to-source disabled — grid layout
               restore needs its own path; the frame + marks still show. -->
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
          <!-- Post-Save toast — inside .lc-grid (which is `position: relative`) so absolute
               positioning anchors on the grid, above the CaptureViewSurface. Mirrors the shape in
               SummaryCanvas / ClusterPlots / GatingPlots so all four canvases signal the same
               outcome on the same push branch. -->
          <div v-if="shareToast" class="cc-hud-chip cc-hud-chip-corner"
               :class="{ 'cc-hud-chip-error': shareToast.kind === 'fail' }">
            <i :class="['pi', shareToast.kind === 'ok' ? 'pi-clipboard' : 'pi-exclamation-triangle']" />
            <span>{{ shareToast.message }}</span>
            <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro cc-hud-chip-dismiss"
                    @click="dismissShareToast" v-tooltip.top="'Dismiss'"
                    aria-label="Dismiss share notice"><i class="pi pi-times" /></button>
          </div>
        </div>
        </div>
        </div>

        <!-- docked MANAGER (control, not content — excluded from PDF). Follows the ACTIVE slot, and
             WHICH manager comes from that plot's registry `rail` — never a key list here. `'none'`
             still renders the picker for its styling block + scope footer, with the (dead) population
             list suppressed. -->
        <div class="lc-rail" data-guide="board.rail">
          <ModelVault v-if="activeRail === 'flowModels'" :docked="true"
                      :selected="activeFlowModel" :scope="scope"
                      @update:selected="setFlowModel" @update:scope="setScope" />
          <PopulationManager v-else-if="activeIsCluster" :docked="true" :readonly="true"
                             :selected="''" :highlighted="activeClustHl" :scope="scope"
                             :line-width="1" :gate-labels="false" :axis-from-zero="false"
                             :pop-type="clustPopType" :cluster-ids="clustClusterIds[clustSuffix] ?? []"
                             :suffix="clustSuffix" :run-at="clustRunAt[clustSuffix]" :runs-at="clustRunAt" :vis="activeVis" :readout="activeReadout" :reloadable="true"
                             @update:scope="setScope" @update:vis="setVis"
                             @toggle-highlight="toggleClustHl" @reload="reload" />
          <SeriesPicker v-else :tracks="isTrackFamily(listedPopType)" :groups="segPops" :selected="pickerSel" :scope="scope" :vis="activeVis" :docked="true"
                        :single="activeSinglePop"
                        :readout="activeReadout" :selection-unused="activeIsPrecomputed || activeRail === 'none'"
                        :unused-note="activeRail === 'none' && !activeIsPrecomputed ? 'This plot picks its own data.' : undefined"
                        :manual-apply="manualApply" :has-staged="hasStaged"
                        :staged-change-count="stagedChangeCount" :reloadable="true"
                        @toggle="toggleTarget" @reorder="reorderTargets"
                        :attr-groups="attrGroups" @reorder:attrs="setAttrOrder" @update:scope="setScope" @update:vis="setVis"
                        @update:manualApply="manualApply = $event"
                        @apply:staged="applyStaged" @discard:staged="discardStaged"
                        @reload="reload" />
        </div>
      </div>
    </template>
  </div>
</template>

<style scoped>
.layout-canvas { display: flex; flex-direction: column; }
.lc-bar { display: flex; flex-direction: column; gap: 6px; padding: 8px 4px; font-size: var(--cc-fs-sm); flex-shrink: 0; }

/* sits right after the sliders (NOT pushed to the far right) so it doesn't shift when the compare
   dropdown changes width (e.g. "by attribute" adds selects) */
.lc-right { display: flex; align-items: center; gap: 10px; }

.lc-sep { width: 1px; height: 1.4rem; background: var(--cc-border); }
.lc-nm { display: inline-flex; align-items: center; gap: 6px; color: var(--cc-text-dim); }
.lc-nm input[type="range"] { width: 5rem; }
.lc-clust { display: inline-flex; align-items: center; gap: 6px; color: var(--cc-text-dim);
  padding: 2px 8px; border: 1px solid var(--cc-border); border-radius: var(--cc-radius-md); }
.lc-clust select { font-size: var(--cc-fs-xs); }
/* ⚙ grid-size / height popover */
.lc-opts { position: relative; display: inline-flex; }
/* .lc-gear → cc-btn cc-btn-ghost cc-btn-icon */
.lc-gear:hover { color: var(--cc-text); border-color: var(--cc-accent-strong); }
.lc-custom { font-size: var(--cc-fs-xs); padding: 0.22rem 0.55rem; }
/* inner layout only — TeleportPopover provides surface/border/shadow/position */
.lc-pop { min-width: 13rem; display: flex; flex-direction: column; gap: 8px; }   /* padding: TeleportPopover */
.lc-pop-row { display: flex; align-items: center; gap: 8px; }
.lc-pop-row span:first-child { width: 3rem; }
.lc-pop-row input[type="range"] { flex: 1; }
.lc-val { min-width: 0.9rem; text-align: center; font-weight: 700; color: var(--cc-text); }
.lc-compare { display: inline-flex; align-items: center; gap: 6px; color: var(--cc-text-dim);
  padding: 2px 8px; border: 1px solid var(--cc-border); border-radius: var(--cc-radius-md); }
.lc-x { opacity: 0.6; }
.lc-pool { display: flex; align-items: center; gap: 6px; color: var(--cc-text-dim); }
/* the board sizes to its grid (rowHeight × rows); the page's panel-scroll handles overflow */
.lc-body { display: flex; align-items: flex-start; gap: 8px; }
/* scroll viewport for the board. .lc-zoom holds the (visually scaled) footprint: fixed-size + centred
   via margin auto for an A4 board, full-width for a Free board (styled inline via zoomWrapStyle). */
.lc-canvas-wrap { flex: 1; min-width: 0; overflow: auto; }
.lc-zoom { display: block; }
.lc-grid { flex: 1; display: grid; gap: 8px; padding: 4px; overflow: hidden; position: relative; }
.lc-slot { position: relative; border: 1px dashed var(--cc-border); border-radius: var(--cc-radius-md); overflow: hidden;
  display: flex; flex-direction: column; min-width: 0; min-height: 0; background: var(--cc-bg); }
/* per-slot title (figure caption): a plain-looking, centred, editable line above the plot */
.lc-slot-cap { flex: 0 0 auto; width: 100%; box-sizing: border-box; border: none; background: transparent; font-weight: 600; text-align: center; padding: 3px 6px 1px; }
.lc-slot-cap::placeholder { color: var(--cc-text-dim); font-weight: 400; opacity: 0.55; }
/* panel letter (A, B, C…): top-left in the caption row, above the plot. Hidden while capturing — the
   export draws its own (pdf.ts letterBox), so a DOM-snapshot fallback must not bake in a second one. */
.lc-slot-letter { position: absolute; top: 1px; left: 5px; z-index: 2; pointer-events: none;
  font-weight: 700; font-size: var(--cc-fs-lg); line-height: 20px; color: var(--cc-text); }
.lc-grid.capturing .lc-slot-letter { display: none; }
.lc-letters { font-weight: 700; letter-spacing: 0.05em; }
/* the plot area fills the rest of the slot (was the slot itself before the caption was added) */
.lc-slot-plot { flex: 1; min-width: 0; min-height: 0; display: flex; position: relative; }
.lc-slot.filled { border-style: solid; }
/* selection = --cc-selected, matching CanvasPanel .panel.active and every module page.
   A FILLED slot's panel already draws the selection border + glow, so don't double it there — only an
   empty slot needs its own selection border. */
.lc-slot.active { border-color: var(--cc-selected); }
.lc-slot.filled.active { border-color: var(--cc-border); }
/* reorder drag handle now lives IN the panel header (CanvasPanel docked drag icon); its native
   dragstart bubbles to .lc-slot (@dragstart above). No absolute overlay grip here anymore. */
.lc-add { flex: 1; display: flex; flex-direction: column; align-items: center; justify-content: center; gap: 6px; }
.lc-add-hint { opacity: 0.6; }
/* stick to the top of the scroll viewport so the pop manager stays reachable as the (tall) board
   scrolls past — otherwise you must scroll back up to change the selection. align-self so the sticky
   box hugs the top of the flex row; its own overflow-y scrolls a manager taller than the viewport. */
.lc-rail { flex-shrink: 0; width: 300px; overflow-y: auto; padding-right: 10px; box-sizing: content-box;
  position: sticky; top: 8px; align-self: flex-start; max-height: calc(100vh - 16px); }

.design-mark-follows { cursor: default; }
.design-mark-differs { color: var(--cc-sev-warn); }
</style>
