<!--
  One modular gating plot (mirrors the old flowPlotManager "gating box"): its own X/Y column +
  transform, parent population, render mode + gate-draw tools, a 2D-canvas dot plot
  with a contour/population layer (PlotLayers) and a canvas2D gate overlay (GateOverlay), plus
  inline naming to persist a drawn shape.

  Render modes (R: cciaConf fcs.gating.plotTypes — pseudocolour/contour/raster):
   - points   → FlowJo pseudocolour (density-coloured points)
   - contour  → density contours over faint points
  Independent "pop colours" toggle overlays the visible child populations in their colours
  (works with either mode). The active panel (orange border) also follows the population the
  user selects in the manager.

  A third measure can be painted onto the dots as COLOUR (FlowJo's colour-by-parameter) — pick it with
  the colour button on the bar. It replaces the density pseudocolour in points mode and brings a colour bar;
  the ramp's range comes from the whole dataset, so it doesn't re-map as you walk the tree.

  `histogram` at the top of the Y picker makes it a 1D plot of the X channel (the server is asked for
  x = y = that channel; the client bins it, plots/histGeometry.ts), drawn with the 1D tools: range and
  bisector, a bisector optionally following the density valley. docs/POPULATION.md → 1D gates.

  Overlays put populations of another image and/or segmentation on this plot's axes, under its gates
  (plots/gateOverlays.ts; docs/POPULATION.md → Overlays on a gating plot). Their chips are the plot's
  legend; a layer the server can't draw is named under them with its reason.

  The controls sit ON the plot, FlowJo-style (docs/POPULATION.md → The gating plot's controls): each axis
  name opens its measure / transform menu, the population is a breadcrumb above the plot (its last crumb
  the tree picker), and the overlays are the legend in the corner. One line of chrome, not five rows.
-->
<script setup lang="ts">
import { axisQ, outlineToGate, type SrvGate } from '../../plots/montage'
import { isSplitGate, sliceRegions, quadrantRegions } from '../../plots/splitGeometry'
import { histogramView, bisectorRegions, defaultRuleWindow, defaultHistScale, HIST_AXIS, type HistScale } from '../../plots/histGeometry'
import { type GateOverlay, type OverlayBase, type PoolInfo, overlayChips, overlayKey, overlayLabel, addOverlay,
         reorderOverlays, nextOverlayColour, layerQ, skippedLine, movesWithBase, poolImages, loadPooledLayer,
         countQ } from '../../plots/gateOverlays'
import GateOverlayPicker from './GateOverlayPicker.vue'
import { useProjectStore } from '../../stores/project'
import GateNameBar from './GateNameBar.vue'
import { canFollow, follows, toggleFollow, FOLLOW_TIP } from '../../plots/followRule'
import CcToggle from '../../components/CcToggle.vue'
import RulePreviewDialog from './RulePreviewDialog.vue'
import { POPULATION_PALETTE } from '../../plots/plot'
import { useFieldDraft } from '../../composables/useFieldDraft'
import { ref, computed, watch, onBeforeUnmount, useTemplateRef } from 'vue'
import { useGatingStore, type GateSpec, type TransformSpec } from '../../stores/gating'
import { popNameError, popDisplayLabels, rootLabel } from '../../utils/popName'
import { useLogStore } from '../../stores/log'
import { useVisualPanel } from '../../composables/useVisualPanel'
import { useRoute } from 'vue-router'
import CanvasPanel from '../../components/canvas/CanvasPanel.vue'
import type { ArrangeCmd } from '../../composables/useFloatingPanel'
import GateScatterCell from '../../components/plots/GateScatterCell.vue'
import RenderModeToggle, { type RenderMode } from '../../components/plots/RenderModeToggle.vue'
import ChipSelect, { type ChipOption } from '../../components/ChipSelect.vue'
import type { PopLayer } from '../../components/plots/PlotLayers.vue'
import { downloadDataUrl, downloadText, rowsToCsv, svgSizeWarning } from '../../plots/export'
import { childGateSignature, liveGateColour } from '../../utils/childGateSig'
import { visibleGates } from '../../utils/hiddenGates'
import { axisLabelWithUnit, isImageYAxis } from '../../utils/gatingAxes'
import { measureGroups, groupedCols, isTrackPopType, STRUCTURAL_COL } from '../../utils/measureGroups'
import { splitTrackAxis, trackAxisColumn, TRACK_AGG_LABEL } from '../../utils/trackAxis'
import { coalesceByKey } from '../../utils/coalesce'
import { getBuffer, getJson, isAbort, refusalMessage } from '../../utils/api'
import { debouncedLatest } from '../../utils/debouncedLatest'
import { useDataRefresh } from '../../composables/useDataRefresh'
import { transformOverride, overrideTooltip } from '../../plots/autoOverride'
import { splitXYL, splitXYZL } from '../../plots/valueColour'
import { UNASSIGNED_POP, PAPER } from '../../plots/fixedColours'
import SearchSelect from '../../components/SearchSelect.vue'
import { measurePickGroups, popPickGroups } from '../../utils/searchSelect'
import TeleportPopover from '../../components/TeleportPopover.vue'
import ExportMenu from '../../components/ExportMenu.vue'
import { PLOT_EXPORT_OPTIONS } from '../../utils/exportOptions'

const props = defineProps<{
  index: number; active: boolean; parent: string; highlight: string[]
  gateLineWidth: number; gateLabels: boolean; axisFromZero: boolean; dotSize: number
  hiddenGates?: string[]     // pops whose gate outline is not drawn here (Populations ⋯ → Hide gate)
  // persisted per-plot axis config (owned by GatingPlots' PlotState) — channels, transforms, render
  // mode. Read/written directly like the summary panels' `ui` bag so these survive navigation.
  ui: { x?: string; y?: string; xt?: 'linear' | 'log' | 'asinh' | 'logicle'
        yt?: 'linear' | 'log' | 'asinh' | 'logicle'; renderMode?: RenderMode
        // colour-by: the third measure painted as the dot colour ('' = density pseudocolour)
        z?: string; zt?: 'linear' | 'log' | 'asinh' | 'logicle'
        // an asinh cofactor the user typed (unset = the server derives it from the data, `_auto_params`)
        xcof?: number; ycof?: number; zcof?: number
        // populations of other images / segmentations drawn on this plot (plots/gateOverlays.ts), in draw
        // order; a histogram's y scale (unset = counts, % of mode once a layer is on) and its stagger
        overlays?: GateOverlay[]; histScale?: HistScale; histOffset?: number }
  // window-arrangement command (Tile/Cascade); seq bumps to force re-apply
  arrange?: ArrangeCmd | null
  persistKey?: string        // CanvasPanel geometry persistence key
  reloadToken?: number       // bumped by the host to force a refetch (canvas reload button)
}>()
const emit = defineEmits<{ activate: [number]; 'update:parent': [string]; remove: []; duplicate: [] }>()
const g = useGatingStore()
const log = useLogStore()
const proj = useProjectStore()

// the free-floating chrome (drag/clamp/resize/arrange/active/remove) lives in CanvasPanel now.

type Kind = 'linear' | 'log' | 'asinh' | 'logicle'
const TRANSFORMS: Kind[] = ['linear', 'log', 'asinh', 'logicle']
// the ONE default-scale rule, shared with the pairs matrix and both colour-by rows (store:
// `defaultTransformFor` — logicle for a flow intensity, linear for a track property or a raw coordinate)
const axisDefaultTransform = (col: string): Kind => g.defaultTransformFor(col)
// axis config reads/writes the persisted `ui` bag (owned by GatingPlots) so it survives remount.
// Picking a NEW axis re-derives its transform (linear for spatial/centroid, logicle for flow) — the
// transform follows the parameter, FlowJo-style. Without this a once-set transform sticks across axis
// changes (e.g. logicle stays when you switch back to centroid_x). Only fires on user picks via the
// axis <select>'s v-model setter; loading a saved gate mutates ui.x/ui.xt directly (GatingPlots
// openPop), so a gate keeps the transform it was drawn in.
const xChan = computed({ get: () => props.ui.x ?? '', set: v => { props.ui.x = v; props.ui.xt = axisDefaultTransform(v) } })
const yChan = computed({ get: () => props.ui.y ?? '', set: v => { props.ui.y = v; if (v !== HIST) props.ui.yt = axisDefaultTransform(v) } })
// `histogram` on the Y picker: a 1D plot of X. The server reads x = y = X (`yAxis`), in X's transform.
const HIST = HIST_AXIS
const isHist = computed(() => yChan.value === HIST)
const yAxis = computed(() => isHist.value ? xChan.value : yChan.value)
const xt = computed<Kind>({ get: () => props.ui.xt ?? axisDefaultTransform(xChan.value), set: v => { props.ui.xt = v } })
const yt = computed<Kind>({ get: () => props.ui.yt ?? axisDefaultTransform(yChan.value), set: v => { props.ui.yt = v } })
// COLOUR BY (optional third measure). Same measure list and same transform default as an axis — a
// marker is colour-ramped in logicle like it is plotted, a centroid linearly — because the ramp is an
// axis in everything but geometry. '' = off (dots keep their local-density pseudocolour).
const zChan = computed({ get: () => props.ui.z ?? '', set: v => { props.ui.z = v; props.ui.zt = v ? axisDefaultTransform(v) : undefined } })
const zt = computed<Kind>({ get: () => props.ui.zt ?? axisDefaultTransform(zChan.value), set: v => { props.ui.zt = v } })
const renderMode = computed<RenderMode>({ get: () => props.ui.renderMode ?? 'points', set: v => { props.ui.renderMode = v } })
// displayed population is owned by GatingPlots (per-panel) so the manager can highlight it
const parent = computed({ get: () => props.parent, set: v => emit('update:parent', v) })
// draw tool is transient interaction state (not persisted): reopening a plot shouldn't leave a tool armed
const mode = ref<'off' | 'rectangle' | 'polygon' | 'slice' | 'quadrant' | 'range' | 'bisector'>('off')
// draw-tool selector: 'off' maps to the ChipSelect empty selection ('' via allowEmpty — re-clicking
// the armed tool disarms it back to 'off', preserving the old per-button toggle behaviour). The tools
// are the plot's kind: 1D on a histogram, 2D otherwise.
function drawModes(hist: boolean): ChipOption[] {
  return hist ? [
  { value: 'range',    label: '', icon: 'pi pi-arrows-h',      tip: 'Range gate: drag across the histogram' },
  { value: 'bisector', label: '', icon: 'pi pi-pause',         tip: 'Bisector: click the cut → + and −' },
  ] : [
  { value: 'rectangle', label: '', icon: 'pi pi-stop',      tip: 'Rectangle gate' },
  { value: 'polygon',   label: '', icon: 'pi pi-share-alt', tip: 'Polygon gate (click vertices, double-click to close)' },
  { value: 'slice',     label: '', icon: 'pi pi-chart-line', tip: 'Slice: draw a dividing line → + and − (double-click to end)' },
  { value: 'quadrant',  label: '', icon: 'pi pi-th-large',   tip: 'Quadrant: click the centre → four populations' },
  ]
}
// a tool of the other kind is disarmed when the plot switches between 1D and 2D
watch(isHist, () => { mode.value = 'off' })
// OVERLAYS: populations of other images / segmentations, saved with the plot. The base they are compared
// against is this page's image + segmentation + pop type and the population shown.
const overlays = computed<GateOverlay[]>({ get: () => props.ui.overlays ?? [], set: v => { props.ui.overlays = v } })
const overlayBase = computed<OverlayBase>(() =>
  ({ imageUid: g.imageUid ?? '', valueName: g.valueName ?? '', popType: g.popType ?? '', pop: props.parent }))
const imageName = (uid: string) => proj.imageByUid(uid)?.name ?? uid
// what each pooled layer drew (images × cells), for its chip
const pooledInfo = ref(new Map<string, PoolInfo>())
const overlayOptions = computed(() => overlayChips(overlays.value, overlayBase.value, imageName, k => pooledInfo.value.get(k)))
// …the legend's, by population name (the full ones above name the CSV's rows)
const legendOptions = computed(() =>
  overlayChips(overlays.value, overlayBase.value, imageName, k => pooledInfo.value.get(k), { short: true, tracks: isTrack.value }))
const setImages = computed(() => (proj.sets.find(s => s.uid === g.viewerSetUid())?.images ?? [])
  .map(i => ({ uid: i.uid, name: i.name, attr: i.attr })))
const overlayLayers = ref<PopLayer[]>([])
const skipped = ref<{ label: string; reason: string }[]>([])
const pickerOpen = ref(false)
const addBtn = ref<HTMLElement | null>(null)
function onAddOverlay(o: Omit<GateOverlay, 'colour'>) {
  const colour = nextOverlayColour(overlays.value, POPULATION_PALETTE, popLayers.value.map(l => l.colour))
  overlays.value = addOverlay(overlays.value, { ...o, colour })
}
// the histogram's y axis: counts while it shows only its own cells, % of mode once a layer is on
// (decision 6) — until the user picks one
const histScale = computed<HistScale>({ get: () => props.ui.histScale ?? defaultHistScale(overlays.value.length),
                                        set: v => { props.ui.histScale = v } })
const HIST_SCALES: ChipOption[] = [{ value: 'count', label: 'count', tip: 'Cells per bin' },
                                   { value: 'mode', label: '% mode', tip: '% of mode: each source scaled to its own peak' }]
const stagger = computed({ get: () => (props.ui.histOffset ?? 0) > 0, set: v => { props.ui.histOffset = v ? 1 : 0 } })
// pop-colour overlay is driven by the populations checked for THIS panel in the manager, and the overlays
const showPops = computed(() => (props.highlight?.length ?? 0) > 0 || overlayLayers.value.length > 0)

const points = ref<Float32Array | null>(null)
// BIDIR PR #4b Slice B — per-point labels aligned to `points` (cell label_id for flow/live, track_id
// for track), from the `withLabels=1` wire. Feeds GateScatterCell's pickHighlight/trackHighlight
// overlay (Decision 19).
const pointLabels = ref<Float32Array | null>(null)
const extents = ref({ xMin: 0, xMax: 1, yMin: 0, yMax: 1 })            // fixed (full data range)
const viewExtents = ref({ xMin: 0, xMax: 1, yMin: 0, yMax: 1 })        // = extents (camera fixed)
const viewTick = ref(0)
const xUnit = ref(''); const yUnit = ref(''); const zUnit = ref('')   // served by plotmeta; '' when the measure has no length unit
const xTicks = ref<{ pos: number; label: string }[]>([])
const yTicks = ref<{ pos: number; label: string }[]>([])
const popLayers = ref<PopLayer[]>([])
// painted in the store's LIVE colour: a recolour moves no popVersion, so the layers aren't re-fetched.
// The same array back unless a colour moved — g.flat changes on every pop edit, and a new array
// repaints every dot (PlotLayers' deep watch).
const livePopLayers = computed(() => {
  const colourOf = liveGateColour(g.flat)
  const live = popLayers.value.map(pl => colourOf(pl.path, pl.colour))
  return live.every((c, i) => c === popLayers.value[i].colour) ? popLayers.value
    : popLayers.value.map((pl, i) => ({ ...pl, colour: live[i] }))
})
// highlights first, then the overlays in chip order (decision 2): one draw path for both
const drawnLayers = computed(() => overlayLayers.value.length ? [...livePopLayers.value, ...overlayLayers.value] : livePopLayers.value)
// colour-by: one transformed value per base point, plus the ramp's whole-dataset range and its
// raw-value labels (both served by plotmeta — the client has no transform math to invert a logicle
// ramp itself). Cleared whenever the colour measure is off.
const baseValues = ref<Float32Array | null>(null)
const valueExtent = ref<[number, number] | null>(null)
const valueTicks = ref<{ pos: number; label: string }[]>([])
const loading = ref(false)
// server flag: a track-grained plot (popType track/trackclust) on a segmentation that hasn't been
// tracked → show a "track first" message instead of an empty plot. Set from plotmeta.
const notTracked = ref(false)
const pending = ref<Partial<GateSpec> | null>(null)
const newName = ref('')

// A transform on the wire: its kind and whatever parameters it carries. The PREFERRED transform goes
// to plotmeta with only what the user set (an asinh cofactor they typed) — the server fills the rest
// from the channel's own data (logicle top = the channel max, asinh cofactor from its spread) and
// reports the full spec back (`xSpec`…); `axisQ` (plots/montage.ts) puts a spec on the wire. Everything after that — the dots, child-pop overlays, a gate
// drawn or moved — uses exactly that reported spec, so they all share one transform.
const prefSpec = (k: Kind, cof?: number): TransformSpec =>
  k === 'asinh' && cof && cof > 0 ? { kind: k, cofactor: cof } : { kind: k }

// Colour-by paints in the two PER-EVENT modes: `points` (each dot takes the ramp) and `binned` (the
// mean of the measure per cell). Contour rings and the outlier tail describe a distribution, not
// per-cell values, so there is nothing to colour there — and the third column stays off the wire.
const colourOn = computed(() =>
  !isHist.value && !!zChan.value && (renderMode.value === 'points' || renderMode.value === 'binned'))
// query for a given population on given axis transforms. `zk` adds the colour-by measure (a third
// value per point); the child-POP overlays never ask for it — they're drawn in the pop's own colour.
function plotQ(pop: string, xs: TransformSpec, ys: TransformSpec, zs?: TransformSpec) {
  const z0 = props.axisFromZero ? 1 : 0
  return `projectUid=${g.projectUid()}&imageUid=${g.imageUid}&valueName=${g.valueName}&popType=${g.popType}` +
    `&x=${encodeURIComponent(xChan.value)}&y=${encodeURIComponent(yAxis.value)}` +
    `&pop=${encodeURIComponent(pop)}${axisQ('x', xs)}${axisQ('y', ys)}&x0=${z0}&y0=${z0}&autoLinear=1` +
    (zs && colourOn.value ? `&z=${encodeURIComponent(zChan.value)}${axisQ('z', zs)}` : '')
}
// meta is fetched with the PREFERRED transforms (xt/yt/zt); the server decides what's actually usable
// and reports it as usedX/usedY/usedZ (a non-linear transform that would collapse a bounded/0–1
// measure → linear).
const metaQ = computed(() => plotQ(parent.value, prefSpec(xt.value, props.ui.xcof),
                                    isHist.value ? prefSpec(xt.value, props.ui.xcof) : prefSpec(yt.value, props.ui.ycof),
                                    prefSpec(zt.value, props.ui.zcof)))

// The transform the server actually USED for each axis (from plotmeta). It differs from the preferred
// xt/yt when the measure's range can't use it (auto-linearised): the axis select then shows this and
// goes amber. It reverts to the preference automatically on a compatible measure (server re-decides).
const effXt = ref<Kind>(xt.value)
const effYt = ref<Kind>(yt.value)
const effZt = ref<Kind>(zt.value)
// …and with every parameter, as the server used it (plotmeta `xSpec`…)
const effXs = ref<TransformSpec>({ kind: xt.value })
const effYs = ref<TransformSpec>({ kind: yt.value })
const effZs = ref<TransformSpec>({ kind: zt.value })
// the shared "we substituted a setting" shape — one wording, one amber marker, and the WHY is never
// optional (the select's tooltip used to say only "Axis transform"). See plots/autoOverride.ts.
const xOverride = computed(() => transformOverride(xt.value, effXt.value))
const yOverride = computed(() => transformOverride(yt.value, effYt.value))
const zOverride = computed(() => colourOn.value ? transformOverride(zt.value, effZt.value) : null)
// the axis dropdown DISPLAYS the effective transform; changing it sets the user's PREFERENCE (persisted)
const xtSel = computed<Kind>({ get: () => effXt.value, set: v => { xt.value = v } })
const ytSel = computed<Kind>({ get: () => effYt.value, set: v => { yt.value = v } })
const ztSel = computed<Kind>({ get: () => effZt.value, set: v => { zt.value = v } })
// asinh cofactor box: shows the cofactor in use (auto or typed); typing sets it, clearing returns to
// auto. The logicle top (T) is always the channel's own max and is named in the select's tooltip.
const fmtParam = (v?: number) => v === undefined ? '' : String(Number(v.toPrecision(3)))
const xCofDraft = useFieldDraft(() => effXs.value.cofactor, fmtParam)
const yCofDraft = useFieldDraft(() => effYs.value.cofactor, fmtParam)
// (Vue's v-model hands a type="number" field back as a number once it parses, a string while empty)
function setCof(axis: 'x' | 'y', raw: string | number) {
  const v = Number(raw)
  props.ui[`${axis}cof`] = String(raw).trim() === '' || !(v > 0) ? undefined : v
}
function transformTip(axis: 'x' | 'y'): string {
  const s = axis === 'x' ? effXs.value : effYs.value
  return s.kind === 'logicle' && s.T !== undefined ? `Axis transform — logicle, top ${fmtParam(s.T)} (the channel's max)`
       : 'Axis transform'
}
const cofTip = (axis: 'x' | 'y') => props.ui[`${axis}cof`] ? 'asinh cofactor — linear below it. Clear for auto'
  : 'asinh cofactor, auto: 1% of the channel’s 99th percentile. Type to set'

// child-gate outlines for the current axes, already projected into the effective display transform by
// the server (plotmeta) — the client has no transform math, so it can't re-project a gate drawn under a
// different transform onto these axes. Colour/path arrive with them; we attach the current channels +
// effective transforms so a drag-edit round-trips (a moved gate is re-stored in the displayed transform).
const serverGates = ref<SrvGate[]>([])
// colour from the store, not plotmeta: a recolour doesn't move childGateSig, so no re-fetch brings it
// A hidden gate (utils/hiddenGates.ts) is left out here, so it is neither drawn nor grabbable.
const currentGates = computed(() => { const colourOf = liveGateColour(g.flat); return visibleGates(serverGates.value, props.hiddenGates).map(s => ({
  path: s.path, colour: colourOf(s.path, s.colour),
  gate: outlineToGate(s, xChan.value, yAxis.value, effXs.value, effYs.value) })) })

// The histogram (1D mode): the shown population's X values and each highlighted pop's, binned over the
// X view — the count axis replaces Y (extent, ticks), so the bars and the axis agree.
const histView = computed(() => isHist.value && points.value
  ? histogramView(points.value, [...livePopLayers.value, ...overlayLayers.value.map(l => ({ ...l, own: true }))],
                  viewExtents.value.xMin, viewExtents.value.xMax,
                  { scale: histScale.value, offset: props.ui.histOffset ?? 0 }) : null)
const hist = computed(() => histView.value?.hist ?? null)
const cellExtents = computed(() => histView.value ? { ...extents.value, yMin: 0, yMax: histView.value.yMax } : extents.value)
const cellViewExtents = computed(() => histView.value ? { ...viewExtents.value, yMin: 0, yMax: histView.value.yMax } : viewExtents.value)
const cellYTicks = computed(() => histView.value?.yTicks ?? yTicks.value)

async function fetchBuf(q: string, signal?: AbortSignal): Promise<Float32Array> {
  return new Float32Array(await getBuffer(`/api/gating/plotdata?${q}`, { signal }))
}
// BIDIR PR #4b Slice B — same fetch but with `withLabels=1`; response records carry the point's
// label at the end (pair→triple or triple→quad). Only used for the BASE cloud fetch — pop-overlay
// fetches stay label-less (the overlays don't subscribe to highlights, and adding labels there
// would double the wire cost for no benefit).
async function fetchBufWithLabels(q: string, signal?: AbortSignal): Promise<Float32Array> {
  return fetchBuf(`${q}&withLabels=1`, signal)
}

// axes/extents/ticks + effective transforms + projected gate outlines — only when X/Y/transform/parent
// change (NOT on membership change). Sends the PREFERRED transform; adopts what the server used.
async function fetchMeta(signal?: AbortSignal) {
  const key = metaQ.value                    // snapshot: drop the response if the view moved on
  const meta = await getJson<{
    xExtent: [number, number]; yExtent: [number, number]
    xTicks: { pos: number; label: string }[]; yTicks: { pos: number; label: string }[]
    usedX?: Kind; usedY?: Kind; gates?: SrvGate[]; tracked?: boolean
    xSpec?: TransformSpec; ySpec?: TransformSpec; zSpec?: TransformSpec
    xUnit?: string; yUnit?: string; zUnit?: string
    zExtent?: [number, number] | null; zTicks?: { pos: number; label: string }[]; usedZ?: Kind }>(`/api/gating/plotmeta?${key}`, { signal })
  // A newer fetch (image/segmentation/axis/parent switch) is already in flight — a late stale meta
  // would otherwise overwrite the fresh extents/ticks/gates (last-writer race), leaving the plot on
  // the wrong axes or blank until the user nudged a control. (Mirrors fetchGatesFor's key guard.)
  if (key !== metaQ.value) return
  notTracked.value = meta.tracked === false
  extents.value = { xMin: meta.xExtent[0], xMax: meta.xExtent[1], yMin: meta.yExtent[0], yMax: meta.yExtent[1] }
  viewExtents.value = { ...extents.value }
  xTicks.value = meta.xTicks; yTicks.value = meta.yTicks
  effXt.value = meta.usedX ?? xt.value
  effYt.value = meta.usedY ?? yt.value
  // when there is no colour measure the select just shows the preference — reporting the server's
  // "linear" default for a ramp nobody asked for would amber a control for no reason
  effZt.value = colourOn.value ? (meta.usedZ ?? zt.value) : zt.value
  effXs.value = meta.xSpec ?? { kind: effXt.value }
  effYs.value = meta.ySpec ?? { kind: effYt.value }
  effZs.value = colourOn.value ? (meta.zSpec ?? { kind: effZt.value }) : { kind: effZt.value }
  // the ramp's range is the server's (whole dataset, in the transform it actually used); null means it
  // has nothing to colour by — the dots fall back to density rather than to a made-up range
  valueExtent.value = colourOn.value ? (meta.zExtent ?? null) : null
  valueTicks.value = colourOn.value ? (meta.zTicks ?? []) : []
  // the unit the SERVER put the values in (µm / px for a spatial axis, '' otherwise) — never guessed
  // here, so the axis label can't claim µm while the numbers are pixels
  xUnit.value = meta.xUnit ?? ''; yUnit.value = meta.yUnit ?? ''; zUnit.value = meta.zUnit ?? ''
  serverGates.value = meta.gates ?? []
}
// refresh ONLY the server-projected child-gate outlines — gates come from plotmeta now, so a gate
// added/edited/deleted (here or on another plot) needs a re-fetch to appear. Keeps the current axes
// (no extent/tick reset), so it's cheap enough to run on every membership change.
// Coalesced (see utils/coalesce): adding a gate triggers this both from confirmGate (awaited, so the
// outline is painted before the call returns) and from the childGateSig watcher. metaQ is child-set-
// independent and the watcher flush always beats the network round-trip, so both share one in-flight
// request — one plotmeta call, not two. Keyed on metaQ so an axis change (different key) never reuses
// a stale in-flight promise.
const fetchGatesFor = coalesceByKey(async (key: string) => {
  const meta = await getJson<{ gates?: SrvGate[] }>(`/api/gating/plotmeta?${key}`)
  // drop a late response whose axes/parent (its metaQ key) no longer match the current view — else a
  // fetchGates in flight for the old axes could overwrite a fresh fetchMeta's outlines (last-writer race).
  if (key === metaQ.value) serverGates.value = meta.gates ?? []
})
function fetchGates(): Promise<void> {
  if (!g.imageUid || !xChan.value || !yChan.value) return Promise.resolve()
  return fetchGatesFor(metaQ.value)
}
// just the base population points (cheap; regl redraw is instant → smooth membership updates). Uses the
// EFFECTIVE transforms so the cloud matches the extent + projected gates fetchMeta set.
async function fetchPoints(signal?: AbortSignal) {
  if (!g.imageUid || !xChan.value || !yChan.value) return
  // plotmeta already answered `tracked: false` — a track-grained plot of an untracked segmentation
  // has no points, so don't ask for them (the server's own comment says the client skips the empty
  // data reads; only the message half was wired up). CLEAR them: leaving the previous image's cloud
  // under the "Not tracked yet" message would read as data.
  if (notTracked.value) { points.value = new Float32Array(0); baseValues.value = null; pointLabels.value = null; return }
  // snapshot the question, transforms included: a read sent between an axis switch and its plotmeta
  // already names the new axis but still carries the old one's transform
  const query = () => plotQ(parent.value, effXs.value, effYs.value, effZs.value)
  const asked = query()
  const colour = colourOn.value              // snapshot too: the response's stride depends on it
  const buf = await fetchBufWithLabels(asked, signal)
  // same last-writer guard as fetchMeta: if the image/segmentation/axis/parent changed while this
  // was in flight, an out-of-order resolve must NOT clobber the current cloud (the intermittent
  // "blank until I toggle a control" gap on image switch).
  if (asked !== query()) return
  // colour-by → the body is [x,y,z,label] QUADS; else [x,y,label] TRIPLES. Same aligned-by-position
  // invariant `splitXYZ` established. `pointLabels` feeds the pickHighlight/trackHighlight overlay
  // (BIDIR PR #4b Slice B).
  if (colour) {
    const { points: pts, values, labels } = splitXYZL(buf)
    points.value = pts; baseValues.value = values; pointLabels.value = labels
  } else {
    const { points: pts, labels } = splitXYL(buf)
    points.value = pts; baseValues.value = null; pointLabels.value = labels
  }
}

// full reload: axes + points + layers (axes / parent / image / value-name change)
// LAST REQUEST WINS (`debouncedLatest`): an axis or image switch aborts the older chain's request in
// flight (`signal`) and the older chain stops between steps (`isCurrent()`), so it never goes on to
// fetch layers for a view the user has left.
const plotRun = debouncedLatest<void>(async (_a, isCurrent, signal) => {
  if (!g.imageUid || !xChan.value || !yChan.value) return
  try {
    await fetchMeta(signal)
    if (!isCurrent()) return
    await fetchPoints(signal)
    if (!isCurrent()) return
    await Promise.all([loadPopLayers(signal), loadOverlayLayers(signal)])
  } catch (e) {
    if (isAbort(e) || !isCurrent()) return
    log.error(`Gating plot: ${e instanceof Error ? e.message : String(e)}`, { source: 'gating' })
  }
}, { wait: 0, onState: st => { loading.value = st !== 'idle' } })
function fetchPlot() { plotRun.schedule() }
onBeforeUnmount(() => plotRun.cancel())

// membership refresh (another plot changed a gate on the pop we're showing) — no axis reload
async function refreshMembership() {
  try {
    await fetchGates()                    // outlines are server-projected → refresh them on any gate change
    if (parent.value !== 'root') await fetchPoints()
    await loadPopLayers()
    // a layer of this tree may have changed with it, and a pooled one that may hold this image; others can't have
    if (overlays.value.some(o => movesWithBase(o, overlayBase.value))) await loadOverlayLayers()
  } catch (e) {
    log.error(`Gating refresh: ${e instanceof Error ? e.message : String(e)}`, { source: 'gating' })
  }
}

// per-population subset points (server owns membership) for the colour overlay — the pops
// highlighted (eye) for THIS panel in the manager, each plotted on the current axes
async function loadPopLayers(signal?: AbortSignal) {
  const hl = props.highlight ?? []
  if (!hl.length || notTracked.value) { popLayers.value = []; return }   // untracked → nothing to overlay
  // same last-writer guard as fetchPoints: a tick or a membership change reads outside `plotRun`, so an
  // axis switch doesn't abort it, and its late reply would put the old axis's points on the new one
  const queries = () => (props.highlight ?? []).map(path => plotQ(path, effXs.value, effYs.value))
  const asked = queries()
  try {
    const layers = await Promise.all(hl.map(async (path, i) =>
      ({ path, colour: g.flat.find(p => p.path === path)?.colour ?? UNASSIGNED_POP,
         points: await fetchBuf(asked[i]!, signal) })))
    if (asked.join('\n') === queries().join('\n')) popLayers.value = layers
  } catch (e) {
    if (isAbort(e)) return                     // superseded: the newer chain loads the layers
    log.error(`Gating population layers: ${e instanceof Error ? e.message : String(e)}`, { source: 'gating' })
  }
}

// the overlays, each on the base's columns and EFFECTIVE transforms with the base's ids as the ref: the
// server remaps the columns by channel name and answers a layer it can't draw with the reason (4xx),
// which goes on the line under the chips instead of the log rail. A pooled layer is read image by image
// (`loadPooledLayer`: counts first, then each capped at the smallest), an image it can't read named too.
async function loadOverlayLayers(signal?: AbortSignal) {
  const list = overlays.value
  if (!list.length || notTracked.value || !g.imageUid || !g.valueName) {
    overlayLayers.value = []; skipped.value = []; pooledInfo.value = new Map(); return
  }
  const viewKey = () => metaQ.value + JSON.stringify([effXs.value, effYs.value]) + JSON.stringify(overlays.value.map(o => [overlayKey(o), o.equal]))
  const key = viewKey()                          // drop a response the view moved on from
  const refIds = { imageUid: g.imageUid, valueName: g.valueName, popType: g.popType }
  const quiet = { quiet: [400, 404, 422], signal }
  const why = (e: unknown) => refusalMessage(e, 'no reply')
  const read = async (o: GateOverlay, pool: { imageUid: string; cap: number } | null = null) => new Float32Array(
    await getBuffer(`/api/gating/plotdata?${layerQ(g.projectUid(), refIds, o, xChan.value, yAxis.value,
                                                   effXs.value, effYs.value, props.axisFromZero, pool)}`, quiet))
  const info = new Map<string, PoolInfo>()
  const got = await Promise.all(list.map(async o => {
    const label = overlayLabel(o, overlayBase.value, imageName)
    try {
      if (!o.attr) return { layer: { path: overlayKey(o), colour: o.colour, points: await read(o) }, skip: [] }
      const uids = poolImages(setImages.value, o.attr)
      if (!uids.length) return { skip: [{ label, reason: 'no image has this value' }] }
      const r = await loadPooledLayer(uids, o.equal !== false, {
        count: async u => (await getJson<{ count: number }>(`/api/gating/stats?${countQ(g.projectUid(), u, o)}`, quiet)).count,
        points: (u, cap) => read(o, { imageUid: u, cap }),
      }, why)
      info.set(overlayKey(o), r.info)
      return { layer: r.info.images ? { path: overlayKey(o), colour: o.colour, points: r.points } : undefined,
               skip: r.failed.map(f => ({ label: `${label} · ${imageName(f.uid)}`, reason: f.reason })) }
    } catch (e) {
      return { skip: [{ label, reason: why(e) }] }
    }
  }))
  // superseded (a newer chain aborted this one) or the view moved on: the newer read writes the row
  if (signal?.aborted || key !== viewKey()) return
  overlayLayers.value = got.flatMap(r => r.layer ?? [])
  skipped.value = got.flatMap(r => r.skip)
  pooledInfo.value = info
}
// a layer added, removed or moved refetches; a recolour only repaints
watch(() => overlays.value.map(o => `${overlayKey(o)}|${o.equal}`).join('\n'), () => loadOverlayLayers())
watch(() => overlays.value.map(o => o.colour).join(), () => {
  const colourOf = new Map(overlays.value.map(o => [overlayKey(o), o.colour]))
  overlayLayers.value = overlayLayers.value.map(l => ({ ...l, colour: colourOf.get(l.path) ?? l.colour }))
})

function onDraw(geom: Partial<GateSpec>) {
  // stamp the EFFECTIVE transform (what the axis is actually displayed in), not the preference — the
  // geometry was drawn in that space, so this is what membership must test against.
  pending.value = { ...geom, x_channel: xChan.value, y_channel: yAxis.value,
                    x_transform: effXs.value, y_transform: effYs.value }
  pendingRule.value = false
  // keep the draw tool armed (rectangle/polygon) so you can gate repeatedly without re-selecting it.
  // To adjust a gate without disarming, hold Shift over the plot — GateOverlay grabs/moves/resizes the
  // gate under the cursor while armed (see its onDown/onMove); release Shift to keep drawing.
  newName.value = ''
}
// A split gate (slice / quadrant) adds one population per region: a slice's from the typed name
// (`name+`, `name-`), a quadrant's from the two axis labels. plots/splitGeometry.ts names them.
const pendingSplit = computed(() => isSplitGate(pending.value) || pending.value?.kind === 'bisector')
// a new bisector: follow the parent's density valley instead of a fixed cut; a new rectangle / polygon:
// follow its cloud per image (a choice made with its name; switched later on the selected gate)
const pendingRule = ref(false)
const splitRegions = computed(() => {
  const p = pending.value
  if (p?.kind === 'slice') return sliceRegions(newName.value.trim(), p.vertices ?? [])
  if (p?.kind === 'bisector') return bisectorRegions(newName.value)
  if (p?.kind === 'quadrant') return quadrantRegions(g.nameLabel(xChan.value), g.nameLabel(yChan.value))
  return []
})
// reserved-prefix + same-list duplicate, live as the user types; a cross-pop-type collision (e.g. a
// region already named this) is rejected by the server (pop_name_conflict) and surfaced as a toast.
// Not checked while the add is in flight: the add response puts the new pop into `g.flat` before
// `pending` clears, so the name would briefly "already exist" — against itself.
const submitting = ref(false)
const nameError = computed(() => {
  if (submitting.value) return null
  const taken = g.flat.map(p => p.name)
  if (pending.value?.kind === 'quadrant')
    return splitRegions.value.map(r => popNameError(r.name, taken)).find(e => e) ?? null
  if ((pending.value?.kind === 'slice' || pending.value?.kind === 'bisector') && newName.value.trim())
    return popNameError(newName.value, taken) ?? splitRegions.value.map(r => popNameError(r.name, taken)).find(e => e) ?? null
  return popNameError(newName.value, taken)
})
async function confirmGate() {
  if (!pending.value || nameError.value || submitting.value) return
  const palette = POPULATION_PALETTE
  submitting.value = true
  let ok
  try {
    const n = g.flat.length
    const gate = { ...pending.value } as GateSpec
    if (gate.kind === 'bisector' && pendingRule.value) {
      const [lo, hi] = defaultRuleWindow(gate.cut!, viewExtents.value)
      gate.rule = { kind: 'valley', lo, hi }
    }
    if (canFollow(gate) && pendingRule.value) gate.rule = { kind: 'follow' }
    ok = pendingSplit.value
      ? await g.addSplit(gate, parent.value,
          splitRegions.value.map((r, i) => ({ ...r, colour: palette[(n + i) % palette.length] })))
      : await g.addPop(newName.value.trim(), gate, parent.value, palette[n % palette.length])
  } finally { submitting.value = false }
  pending.value = null
  // await the outline so it's painted before we return; the childGateSig watcher fires too but
  // coalesces into this same request (see fetchGates). loadPopLayers pulls the new pop's colour layer.
  if (ok) {
    try { await fetchGates() } catch (e) {
      log.error(`Gating add: ${e instanceof Error ? e.message : String(e)}`, { source: 'gating' })
    }
    loadPopLayers()
  }

}

// Esc on the plot: drops a gate waiting for its name (the tool stays armed, as × leaves it), else
// disarms the tool
function onCancel() { if (pending.value) pending.value = null; else mode.value = 'off' }
// the draw tool's icon, which the naming bar shows for the kind
const toolIcon = (kind?: string) => [...drawModes(false), ...drawModes(true)].find(o => o.value === kind)?.icon ?? 'pi pi-plus'

// existing gate moved/resized/vertex-edited on the canvas → persist (server recomputes + broadcasts)
async function onEdit(e: { path: string; gate: GateSpec }) {
  await g.setGate(e.path, e.gate)
}
// the gate selected on the plot (GateOverlay `select`): a rectangle / polygon gets its follow switch in the
// population row, and once it follows, "Check images" — where it lands on the set's other images
// (RulePreviewDialog). Both are marked `data-keeps-gate-selection`, so pressing them keeps it selected.
const selectedGate = ref<string | null>(null)
const followCtl = computed(() => {
  // not while a draw tool is armed: the selection outlives a tool switch, and a new shape's naming bar
  // has its own follow switch
  const e = selectedGate.value && mode.value === 'off' && !pending.value
    ? currentGates.value.find(c => c.path === selectedGate.value) : undefined
  return e && canFollow(e.gate) ? { path: e.path, on: follows(e.gate) } : null
})
async function setFollow(on: boolean) {
  const e = followCtl.value && currentGates.value.find(c => c.path === followCtl.value!.path)
  if (e && on !== follows(e.gate)) await g.setGate(e.path, toggleFollow(JSON.parse(JSON.stringify(e.gate))))
}
const previewPath = ref<string | null>(null)

// export the plot — GateScatterCell owns the image composite (PNG = canvas pixels + overlays; SVG =
// true-vector dots/gates/axes, docs/PLOTS.md); CSV = the shown per-event channel values + population
// (Prism-ready). We name the file + assemble the CSV rows here.
const exportStem = () => (isHist.value ? `hist_${xChan.value}` : `gate_${xChan.value}_${yChan.value}`)
const cell = useTemplateRef<{
  exportImage(bg?: string, light?: boolean): Promise<string | null>
  exportSvg(bg?: string, light?: boolean): string
}>('cell')
async function exportAs(kind: string) {
  const stem = exportStem().replace(/[^\w.-]+/g, '_')
  if (kind === 'png') { const url = await cell.value?.exportImage(PAPER, true); if (url) downloadDataUrl(`${stem}.png`, url) }
  else if (kind === 'svg') {
    const svg = cell.value?.exportSvg(PAPER, true)
    if (svg) { const w = svgSizeWarning(svg, 'This gating plot'); if (w) log.warn(w, { source: 'gating' }); downloadText(`${stem}.svg`, svg, 'image/svg+xml') }
  }
  else if (kind === 'csv') { const csv = buildCsv(); if (csv) downloadText(`${stem}.csv`, csv, 'text/csv') }
}
// per-event rows for Prism: the base (parent) population's points, then each shown child-pop overlay's
// points, each row = {x-channel value, y-channel value, population}. Headers use the channel LABELS.
function buildCsv(): string {
  const pts = points.value; if (!pts) return ''
  const xName = g.colLabel(xChan.value) || 'x'
  if (isHist.value) {                   // one value per event: the histogram's channel
    const rows: Record<string, unknown>[] = []
    const names = popDisplayLabels([parent.value, ...popLayers.value.map(pl => pl.path)])
    const push = (arr: Float32Array, pop: string) => { for (let i = 0; i < arr.length; i += 2) rows.push({ [xName]: arr[i], population: pop }) }
    push(pts, parent.value === 'root' ? 'root' : names.get(parent.value)!)
    if (showPops.value) for (const pl of popLayers.value) push(pl.points, names.get(pl.path)!)
    for (const pl of overlayLayers.value) push(pl.points, overlayLabelOf(pl.path))
    return rowsToCsv(rows)
  }
  const yRaw = g.colLabel(yChan.value) || 'y'
  const yName = yRaw === xName ? `${yRaw} (y)` : yRaw
  // the colour-by measure is a real per-event column, so it belongs in the export too (blank for the
  // child-pop overlay rows — those are separate fetches, drawn in the pop colour, and carry no value)
  const zVals = baseValues.value
  const zRaw = g.colLabel(zChan.value) || 'colour'
  const zName = [xName, yName].includes(zRaw) ? `${zRaw} (colour)` : zRaw
  const rows: Record<string, unknown>[] = []
  const push = (arr: Float32Array, pop: string, vals: Float32Array | null = null) => {
    for (let i = 0; i < arr.length / 2; i++) rows.push({ [xName]: arr[2 * i], [yName]: arr[2 * i + 1],
      ...(vals ? { [zName]: vals[i] } : {}), population: pop })
  }
  // one `population` column: the parent + its drawn pops, named apart where they share a name
  const names = popDisplayLabels([parent.value, ...popLayers.value.map(pl => pl.path)])
  push(pts, parent.value === 'root' ? 'root' : names.get(parent.value)!,
       colourOn.value && zVals?.length === pts.length / 2 ? zVals : null)
  if (showPops.value) for (const pl of popLayers.value) push(pl.points, names.get(pl.path)!)
  for (const pl of overlayLayers.value) push(pl.points, overlayLabelOf(pl.path))
  return rowsToCsv(rows)
}
// an overlay's CSV population: its chip's name
const overlayLabelOf = (key: string) => overlayOptions.value.find(c => c.value === key)?.label ?? key
// Register with the plot registry (Claude finds it through `list_open_plots`, so it can point at it
// and note it) and for the canvas figure export (and Share): the same light-ground PNG / vector SVG /
// CSV as this panel's own Export. Family `gate-scatter` is the one GateScatterCell's point-out reads.
const _route = useRoute()
if (props.persistKey) {
  useVisualPanel(
    () => props.persistKey ?? '',
    () => ({
      family: 'gate-scatter',
      title: `${isHist.value ? `Histogram ${g.colLabel(xChan.value)}` : `${g.colLabel(yChan.value)} vs ${g.colLabel(xChan.value)}`} — ${parent.value}`,
      route: _route.path,
      content: {
        xChannel: xChan.value, xTransform: xt.value,
        ...(isHist.value ? { histogram: true } : { yChannel: yChan.value, yTransform: yt.value }),
        parent: parent.value,
        ...(zChan.value ? { colourBy: zChan.value } : {}),
        ...(overlays.value.length ? { overlays: overlays.value.map(({ imageUid, valueName, pop }) => ({ imageUid, valueName, pop })) } : {}),
      },
    }),
    async () => (await cell.value?.exportImage(PAPER, true)) ?? null,
    { svg: () => cell.value?.exportSvg(PAPER, true) ?? null, csv: () => buildCsv() || null, name: exportStem },
  )
}

// The X/Y options, headed by family (Morphology · Channels · Spatial / Time) instead of one flat run
// in which a shape descriptor and a marker looked alike — utils/measureGroups.ts, shared with the
// pairs picker, the population manager and the clustering feature picker.
// A TRACK plot also offers every cell measure, summarised per track (median nuc-GFP over the track):
// the picker lists the measure once, and an aggregate select beside it picks the summary
// (utils/trackAxis.ts; the server aggregates on read). docs/todo/TRACK_SUBPOP_GATING_PLAN.md (P2).
const isTrack = computed(() => isTrackPopType(g.popType))
const cellBases = computed(() => isTrack.value ? g.cellMeasures.filter(c => !STRUCTURAL_COL.test(c)) : [])
const trackAggs = computed(() => isTrack.value ? g.trackAggregates : [])
const axisGroups = computed(() => isTrack.value
  ? measureGroups({ trackColumns: g.columns, columns: cellBases.value, channels: g.channels, spatialAxes: g.spatialAxes })
  : measureGroups({ columns: g.columns, channels: g.channels, spatialAxes: g.spatialAxes, popType: g.popType }))
// The picker's view of one axis: the measure (`base`) and its per-track aggregate (`agg`, '' when the
// measure is not a summarised cell measure). Writing either rebuilds the stored axis column.
function aggAxis(chan: { value: string }) {
  const parts = () => splitTrackAxis(chan.value, cellBases.value, trackAggs.value)
  const base = computed({ get: () => parts().base,
    set: (v: string) => { chan.value = trackAxisColumn(v, parts().agg, cellBases.value, trackAggs.value) } })
  const agg = computed({ get: () => parts().agg ?? '',
    set: (v: string) => { chan.value = trackAxisColumn(parts().base, v, cellBases.value, trackAggs.value) } })
  return { base, agg }
}
const { base: xBase, agg: xAgg } = aggAxis(xChan)
const { base: yBase, agg: yAgg } = aggAxis(yChan)
const { base: zBase, agg: zAgg } = aggAxis(zChan)
const aggTip = 'How each track summarises this cell measure'
// The same groups for the searchable axis pickers — a multiplex panel lists 40+ channels per axis.
const axisPickGroups = computed(() => measurePickGroups(axisGroups.value, c => g.colLabel(c)))
const yPickGroups = computed(() =>
  measurePickGroups(axisGroups.value, c => g.colLabel(c), [{ value: HIST, label: 'histogram' }]))
const colourPickGroups = computed(() =>
  measurePickGroups(axisGroups.value, c => g.colLabel(c), [{ value: '', label: 'density' }]))

// THE CONTROLS ON THE PLOT. Each axis name is a button opening that axis's menu (measure, per-track
// summary, transform, asinh cofactor); the colour-by measure has its own button on the bar.
const axisMenu = ref<'x' | 'y' | 'z' | null>(null)
const xTitleEl = ref<HTMLElement | null>(null)
const yTitleEl = ref<HTMLElement | null>(null)
const zBtnEl = ref<HTMLElement | null>(null)
const menuOpen = (a: 'x' | 'y' | 'z') => computed({ get: () => axisMenu.value === a, set: v => { axisMenu.value = v ? a : null } })
const xMenuOpen = menuOpen('x'), yMenuOpen = menuOpen('y'), zMenuOpen = menuOpen('z')
const toggleMenu = (a: 'x' | 'y' | 'z') => { axisMenu.value = axisMenu.value === a ? null : a }
// the name on each axis (what the export draws too) and the transform beside it
const xName = computed(() => axisLabelWithUnit(g.colLabel(xChan.value), xUnit.value))
const yName = computed(() => isHist.value ? (histScale.value === 'mode' ? '% of mode' : 'count')
  : axisLabelWithUnit(g.colLabel(yChan.value), yUnit.value))
// The population as a breadcrumb: the ancestors are links up the tree, the last crumb is the tree picker
const popGroups = computed(() => popPickGroups(g.flat, { root: { value: 'root', label: rootLabel(isTrack.value) },
                                                          count: p => g.stats[p]?.count }))
const popName = (path: string) => path === 'root' ? rootLabel(isTrack.value)
  : g.flat.find(p => p.path === path)?.name ?? path.split('/').pop() ?? path
const crumbs = computed(() => {
  if (parent.value === 'root') return []
  const segs = parent.value.split('/').filter(Boolean)
  return ['root', ...segs.slice(0, -1).map((_, i) => '/' + segs.slice(0, i + 1).join('/'))]
})

function ensureChannels() {
  const cols = g.columns
  if (!cols.length) return
  // spatial/temporal axes are valid selections too — don't reset a persisted centroid_x/… axis
  const valid = groupedCols(axisGroups.value)
  if (!valid.includes(xBase.value)) xChan.value = g.channels[(props.index * 2) % Math.max(1, g.channels.length)] ?? cols[0]
  if (!valid.includes(yBase.value) && !isHist.value) yChan.value = g.channels[(props.index * 2 + 1) % Math.max(1, g.channels.length)] ?? cols[Math.min(1, cols.length - 1)]
}
// store readiness (channels/image/segmentation): pick default axes then load. `immediate` so the
// first appearance fetches whether the store became ready BEFORE this panel mounted (values already
// set → fires now) or AFTER (fires again on change) — previously the plot stayed empty on first open
// until the user nudged a dropdown.
// The store is this canvas's own (provideGatingStore), so its columns are always for this panel's
// pop type — no cross-page guard needed.
watch([() => g.columns, () => g.imageUid, () => g.valueName],
      () => { ensureChannels(); fetchPlot() }, { immediate: true, flush: 'post' })
// zChan/zt/colourOn are in here because the colour measure changes what the POINTS request returns
// (triples vs pairs) and what plotmeta reports for the ramp — not just how the dots are painted.
// A typed cofactor moves every point, like the transform it belongs to.
watch([xChan, yChan, xt, yt, zChan, zt, colourOn, parent, () => props.axisFromZero,
       () => props.ui.xcof, () => props.ui.ycof, () => props.ui.zcof], fetchPlot)
watch(() => props.highlight, () => loadPopLayers(), { deep: true })
// another plot changed the gate of the population we display (or an ancestor) → refresh smoothly
const parentVersion = computed(() => g.popVersion[parent.value] ?? 0)
watch(parentVersion, refreshMembership)
// the outlines we draw are the DIRECT CHILDREN of `parent`. Their set/geometry changes when a child
// is added, deleted, or edited — here, on another plot, from viewer, or via a WS broadcast — but that
// bumps the CHILD's popVersion, never the displayed parent's, so neither parentVersion nor fetchPlot
// (axis/parent watch) fires and a deleted child's outline would linger. Watch a signature of the
// parent's children and refresh on any change. Use fetchMeta (not the outlines-only fetchGates) so the
// autoscale re-runs: dragging a gate BEYOND the current axes regrows the extent to fit it (up to one
// data span beyond — `_include_edges`; farther reads as an open-ended threshold), so the gate
// snaps back on-plot on release — no more toggling the segmentation to force a redraw. fetchMeta also
// returns the outlines, so this covers add/delete too. Signature logic → utils/childGateSig.ts (tested).
const childGateSig = computed(() => childGateSignature(g.flat, parent.value))
watch(childGateSig, () => fetchMeta())
// a highlighted pop's membership changed elsewhere → refresh just its colour layer
const hlVersion = computed(() => (props.highlight ?? []).reduce((s, p) => s + (g.popVersion[p] ?? 0), 0))
watch(hlVersion, () => loadPopLayers())
// the same for a layer an edit on this tree can move (`movesWithBase`): its pop is often not `parent`
const ovVersion = computed(() => overlays.value.filter(o => movesWithBase(o, overlayBase.value))
  .reduce((s, o) => s + (g.popVersion[o.pop] ?? 0), 0))
watch(ovVersion, () => loadOverlayLayers())
// a task finished on the image we show (e.g. tracking → track_id appears, so a track plot goes from
// "not tracked" to populated) → full reload. Same universal mechanism every other plot uses; gated by
// the global autoRefreshOnTask setting. Interactive gating was the one plot family not wired in.
useDataRefresh(() => (g.imageUid ? [g.imageUid] : []), fetchPlot)
// Manual reload from the canvas — bumped by GatingPlots on the reload button; ungated by autoRefreshOnTask.
watch(() => props.reloadToken, fetchPlot)
// initial load is handled by the { immediate: true } store-readiness watch above.
</script>

<template>
  <!-- auto-hide OFF: you draw gates on this canvas constantly, so the render-mode / gate tools stay
       in flow rather than popping over the plot on hover -->
  <CanvasPanel data-guide="gate.plot" :index="index" :active="props.active" :arrange="props.arrange" :title="`Plot ${index + 1}`"
               :persist-key="props.persistKey" :auto-hide="false" :square="true"
               @activate="emit('activate', $event)" @remove="emit('remove')">
    <!-- The tools (render mode, draw tool) and ONE line under them: the population breadcrumb, and on its
         right what the plot kind adds (a histogram's scale, the dots' colour) or the selected gate's follow
         switch. Everything else is on the plot: the axis names open their menus, the overlays are its
         legend. In-flow, not auto-hidden — you draw with the cursor on the plot. -->
    <template #actions>
      <RenderModeToggle v-if="!isHist" v-model="renderMode" :colour-by="!!zChan" />
      <span class="cc-toolbar-sep" />
      <ChipSelect variant="segmented" allow-empty :options="drawModes(isHist)" data-guide="gate.drawTool"
                  :model-value="mode === 'off' ? '' : mode" aria-label="Gate draw tool"
                  @update:model-value="v => mode = (v || 'off') as typeof mode" />
      <div class="gp-bar cc-row cc-row-tight">
        <nav class="gp-crumbs cc-row cc-row-tight" aria-label="Population" v-tooltip.bottom="'Population to show; new gates are its children'">
          <template v-for="c in crumbs" :key="c">
            <button type="button" class="cc-btn cc-btn-bare gp-crumb" @click="parent = c">{{ popName(c) }}</button>
            <i class="pi pi-chevron-right cc-muted cc-fs-3xs" />
          </template>
          <SearchSelect variant="text" v-model="parent" :groups="popGroups" aria-label="Population to show" />
        </nav>
        <span class="gp-bar-end cc-row cc-row-tight">
          <template v-if="followCtl">
            <CcToggle data-keeps-gate-selection data-guide="gate.follow" :model-value="followCtl.on" label="follow"
                      v-tooltip.bottom="FOLLOW_TIP" @update:model-value="setFollow" />
            <button v-if="followCtl.on && g.popType === 'flow'" data-keeps-gate-selection class="cc-btn cc-btn-ghost cc-btn-dense"
                    v-tooltip.bottom="'Where it lands on the other images'"
                    @click="previewPath = followCtl.path">Check images</button>
          </template>
          <template v-else-if="isHist">
            <ChipSelect variant="segmented" :options="HIST_SCALES" :model-value="histScale" aria-label="Histogram scale"
                        @update:model-value="v => histScale = v as HistScale" />
            <CcToggle v-if="overlays.length" v-model="stagger" label="stagger"
                      v-tooltip.bottom="'Offset each overlay above the last'" />
          </template>
          <button v-else ref="zBtnEl" type="button" class="cc-btn cc-btn-bare cc-btn-dense gp-colour"
                  :class="{ 'cc-btn-on': !!zChan }" aria-label="Colour the dots by"
                  v-tooltip.bottom="'Colour the dots by a third measure (points / binned)'"
                  @click="toggleMenu('z')"><i class="pi pi-palette" />{{ zChan ? g.colLabel(zChan) : 'density' }}<i
                  v-if="zOverride" class="pi pi-exclamation-triangle ax-warn" /></button>
        </span>
      </div>
      <GateOverlayPicker v-if="g.imageUid" v-model="pickerOpen" :anchor="addBtn" :project-uid="g.projectUid()"
                         :base="overlayBase" :images="setImages" :set-uid="g.viewerSetUid()" :tracks="isTrack"
                         @add="onAddOverlay" />
      <!-- each axis's menu, opened from its name on the plot (and the colour's, from the bar) -->
      <TeleportPopover v-model="xMenuOpen" :anchor="xTitleEl" placement="bottom-start">
        <div class="ax-menu cc-muted">
          <SearchSelect class="ax-chan" v-model="xBase" :groups="axisPickGroups" aria-label="Measure on the X axis" />
          <div class="ax-row">
            <select v-if="xAgg" class="tsel" v-model="xAgg" aria-label="X per-track summary" v-tooltip.bottom="aggTip">
              <option v-for="a in trackAggs" :key="a" :value="a">{{ TRACK_AGG_LABEL[a] ?? a }}</option></select>
            <select class="tsel" :class="{ 'cc-auto-override': !!xOverride }" v-model="xtSel" aria-label="X axis transform"
                    v-tooltip.bottom="overrideTooltip(xOverride, transformTip('x'))">
              <option v-for="t in TRANSFORMS" :key="t" :value="t">{{ t }}</option></select>
            <input v-if="effXt === 'asinh'" type="number" min="0" step="any" class="cc-input-xs cof"
                   v-model="xCofDraft" aria-label="X asinh cofactor"
                   :class="{ 'cof-auto': !ui.xcof }" v-tooltip.bottom="cofTip('x')"
                   @change="setCof('x', xCofDraft)" />
          </div>
        </div>
      </TeleportPopover>
      <TeleportPopover v-model="yMenuOpen" :anchor="yTitleEl" placement="bottom-start">
        <div class="ax-menu cc-muted">
          <SearchSelect class="ax-chan" v-model="yBase" :groups="yPickGroups" aria-label="Measure on the Y axis, or a histogram of X" />
          <div v-if="!isHist" class="ax-row">
            <select v-if="yAgg" class="tsel" v-model="yAgg" aria-label="Y per-track summary" v-tooltip.bottom="aggTip">
              <option v-for="a in trackAggs" :key="a" :value="a">{{ TRACK_AGG_LABEL[a] ?? a }}</option></select>
            <select class="tsel" :class="{ 'cc-auto-override': !!yOverride }" v-model="ytSel" aria-label="Y axis transform"
                    v-tooltip.bottom="overrideTooltip(yOverride, transformTip('y'))">
              <option v-for="t in TRANSFORMS" :key="t" :value="t">{{ t }}</option></select>
            <input v-if="effYt === 'asinh'" type="number" min="0" step="any" class="cc-input-xs cof"
                   v-model="yCofDraft" aria-label="Y asinh cofactor"
                   :class="{ 'cof-auto': !ui.ycof }" v-tooltip.bottom="cofTip('y')"
                   @change="setCof('y', yCofDraft)" />
          </div>
        </div>
      </TeleportPopover>
      <TeleportPopover v-model="zMenuOpen" :anchor="zBtnEl" placement="bottom-end">
        <div class="ax-menu cc-muted">
          <SearchSelect class="ax-chan" v-model="zBase" :groups="colourPickGroups" aria-label="Colour the dots by" />
          <div class="ax-row">
            <select v-if="zAgg" class="tsel" v-model="zAgg" aria-label="Colour per-track summary" v-tooltip.bottom="aggTip">
              <option v-for="a in trackAggs" :key="a" :value="a">{{ TRACK_AGG_LABEL[a] ?? a }}</option></select>
            <select class="tsel" :class="{ 'cc-auto-override': !!zOverride }" v-model="ztSel" :disabled="!colourOn"
                    aria-label="Colour scale" v-tooltip.bottom="overrideTooltip(zOverride, 'Colour scale')">
              <option v-for="t in TRANSFORMS" :key="t" :value="t">{{ t }}</option></select>
          </div>
        </div>
      </TeleportPopover>
    </template>
    <!-- utility actions (export) in the footer, like the summary / cluster panels -->
    <template #footer>
      <ExportMenu :options="PLOT_EXPORT_OPTIONS" :run="exportAs" :disabled="!points" tooltip="Export the shown plot" />
      <button class="cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" type="button" @click="emit('duplicate')"
              v-tooltip.top="'Duplicate this plot (same settings)'" aria-label="Duplicate plot"><i class="pi pi-copy" /></button>
    </template>
    <GateScatterCell ref="cell" :points="points" :labels="pointLabels"
                     :image-uid="g.imageUid ?? ''" :value-name="g.valueName ?? ''" :pop-type="g.popType ?? ''"
                     :extents="cellExtents" :view-extents="cellViewExtents" :hist="hist"
                     :flip-y="!isHist && isImageYAxis(yChan)"
                     :x-ticks="xTicks" :y-ticks="cellYTicks" :gates="currentGates"
                     :x-label="xName" :y-label="yName"
                     :base-values="baseValues" :value-extent="valueExtent" :value-ticks="valueTicks"
                     :value-label="axisLabelWithUnit(g.colLabel(zChan), zUnit)"
                     :pop-layers="drawnLayers" :render-mode="renderMode" :show-pops="showPops"
                     :dot-size="props.dotSize"
                     :mode="mode" :gate-line-width="gateLineWidth" :gate-labels="gateLabels"
                     :view-tick="viewTick" :loading="loading"
                     :plot-id="props.persistKey"
                     :pending-gate="pending"
                     @draw="onDraw" @edit="onEdit" @cancel="onCancel" @select="selectedGate = $event">
      <template #x-label>
        <button ref="xTitleEl" type="button" class="cc-btn cc-btn-bare ax-title" data-guide="gate.axes"
                aria-label="X axis: measure and transform" :aria-expanded="axisMenu === 'x'"
                v-tooltip.top="'Measure on the X axis'" @click="toggleMenu('x')">{{ xName }}<span
                class="cc-muted cc-fs-xs ax-tf">{{ effXt }}</span><i v-if="xOverride" class="pi pi-exclamation-triangle ax-warn" /><i
                class="pi pi-chevron-down cc-muted cc-fs-3xs" /></button>
      </template>
      <template #y-label>
        <button ref="yTitleEl" type="button" class="cc-btn cc-btn-bare ax-title"
                aria-label="Y axis: measure and transform" :aria-expanded="axisMenu === 'y'"
                v-tooltip.right="'Measure on the Y axis, or a histogram of X'" @click="toggleMenu('y')">{{ yName }}<span
                v-if="!isHist" class="cc-muted cc-fs-xs ax-tf">{{ effYt }}</span><i v-if="yOverride" class="pi pi-exclamation-triangle ax-warn" /><i
                class="pi pi-chevron-down cc-muted cc-fs-3xs" /></button>
      </template>
      <!-- the legend: the shown population, then the overlays in draw order (drag to reorder, click to
           remove), then + to add one; a layer that could not be drawn is named under it -->
      <div class="gp-legend" data-guide="gate.overlay">
        <span v-if="overlays.length" class="gp-leg-base cc-fs-xs"><span class="cc-dot gp-leg-dot" />{{ popName(parent) }}</span>
        <ChipSelect v-if="overlays.length" multiple reorderable class="gp-leg-chips" :options="legendOptions"
                    :model-value="legendOptions.map(c => c.value)" aria-label="Overlays, in draw order"
                    v-tooltip.bottom="'Drag to reorder; click to remove'"
                    @update:model-value="v => overlays = reorderOverlays(overlays, v as string[])" />
        <button ref="addBtn" type="button" class="cc-btn cc-btn-bare cc-btn-dense gp-leg-add" aria-label="Add an overlay"
                v-tooltip.left="'Overlay a population of another image or segmentation'"
                :disabled="!g.imageUid" @click="pickerOpen = !pickerOpen"><i class="pi pi-plus" />overlay</button>
        <div v-if="skipped.length" class="gp-leg-skipped cc-muted-warn cc-fs-2xs" data-testid="overlay-skipped">{{ skippedLine(skipped) }}</div>
      </div>
      <span v-if="mode !== 'off' && !pending" class="cc-gesture-line cc-gesture-line-overlay">hold <kbd>Shift</kbd> to adjust gates</span>
      <!-- untracked segmentation on a track plot: nothing to show, point the user at tracking -->
      <div v-if="notTracked" class="gate-empty cc-empty-inline cc-card">
        <i class="pi pi-share-alt" />
        <span>Not tracked yet — run tracking on this segmentation first.</span>
      </div>
      <GateNameBar v-if="pending" v-model="newName" v-model:rule="pendingRule"
                   :kind="pending.kind ?? ''" :icon="toolIcon(pending.kind)"
                   :count="pending.kind === 'quadrant' ? splitRegions.length : null"
                   :name-tip="pending.kind === 'slice' || pending.kind === 'bisector' ? 'Gives name+ and name-' : 'Name for the new gate'"
                   :invalid="!!nameError && !!newName.trim()"
                   :error="nameError && (newName.trim() || pending.kind === 'quadrant') ? nameError : null"
                   :add-disabled="!!nameError || submitting"
                   :add-tip="pendingSplit && splitRegions.length ? splitRegions.map(r => r.name).join(' · ') : ''"
                   @add="confirmGate" @cancel="pending = null" />
    </GateScatterCell>
    <!-- teleported: the canvas may scale its panels, and a transformed ancestor traps a fixed modal -->
    <Teleport to="body">
      <RulePreviewDialog v-if="previewPath && g.imageUid" :set-uid="g.viewerSetUid()" :source-uid="g.imageUid"
                         :project-uid="g.projectUid()" :value-name="g.valueName ?? ''" :path="previewPath"
                         :plot-query="metaQ" @close="previewPath = null" />
    </Teleport>
  </CanvasPanel>
</template>

<style scoped>
/* the floating chrome (.panel / .panel-head / title / remove) lives in CanvasPanel; the styles
   below are gating-specific: the axis controls, the plot body, ticks/axes, and the header tools
   passed into CanvasPanel's #actions slot (`.cc-toolbar-sep`, global). */
/* the bar under the tools: the population breadcrumb, and on its right the plot kind's own control */
.gp-bar { flex-basis: 100%; min-width: 0; font-size: var(--cc-fs-sm); }
.gp-crumbs { min-width: 0; }
.gp-crumb { padding: 0.1rem 0.2rem; font-weight: 400; }
.gp-bar-end { margin-left: auto; }
.gp-colour { max-width: 11rem; overflow: hidden; text-overflow: ellipsis; }
/* an axis name on the plot is its menu: dashed, so it reads as a control */
.ax-title { padding: 0.05rem 0.3rem; gap: 0.3rem; font-size: inherit; font-weight: 600; color: var(--cc-text);
  border: 1px dashed color-mix(in srgb, var(--cc-accent) 45%, transparent); }
.ax-title:hover:not(:disabled) { border-color: var(--cc-accent); }
.ax-tf { font-weight: 400; }
/* an axis menu: the measure, then its summary / transform / cofactor on one line */
.ax-menu { display: flex; flex-direction: column; gap: 6px; width: 15rem; }
.ax-menu .ax-chan { width: 100%; }
.ax-row { display: flex; align-items: center; gap: 6px; }
.ax-row .tsel { width: 6rem; flex-shrink: 0; }
/* the asinh cofactor beside its transform; muted while it is the automatic one */
.ax-row .cof { width: 3.6rem; flex-shrink: 0; }
.ax-row .cof.cof-auto { color: var(--cc-text-dim); }
/* the amber marker for an auto-overridden control is the shared .cc-auto-override utility (style.css) */
.ax-warn { color: var(--cc-sev-warn); font-size: var(--cc-fs-xs); flex-shrink: 0; cursor: help; }
/* the legend, top-right over the plot: only its items take the pointer, so gating under it still works */
.gp-legend { position: absolute; top: 4px; right: 4px; z-index: 4; max-width: 60%;
  display: flex; flex-direction: column; align-items: flex-end; gap: 3px; pointer-events: none; }
.gp-legend > * { pointer-events: auto; }
.gp-leg-base, .gp-leg-add, .gp-leg-skipped { background: color-mix(in srgb, var(--cc-surface-1) 85%, transparent);
  border-radius: var(--cc-radius-sm); }
.gp-leg-base { display: inline-flex; align-items: center; gap: 5px; padding: 1px 7px; color: var(--cc-text); }
.gp-leg-dot { background: var(--cc-text-dim); }
/* stacked, one layer a line (outranks ChipSelect's own wrapping pill row) */
.gp-legend .gp-leg-chips.chip-select { flex-direction: column; align-items: flex-end; }
.gp-leg-add { padding: 0.1rem 0.4rem; }
.gp-leg-skipped { padding: 1px 5px; text-align: right; }

/* centred empty-state over the plot: track-grained pop type on an untracked segmentation.
   + .cc-empty-inline .cc-card — an inline empty wearing card chrome; only the centring is local */
.gate-empty { position: absolute; inset: 0; margin: auto; width: max-content; height: max-content;
  padding: 8px 12px; pointer-events: none; font-size: var(--cc-fs-sm); }
</style>
