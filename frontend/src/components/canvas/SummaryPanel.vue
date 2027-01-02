<!--
  One summary plot, rendered with Vega-Lite (theme_classic look). Wraps the shared CanvasPanel chrome
  (drag/resize/arrange/remove). Generic across modules — no module-specific logic.

  SERIES are the host's selected (segmentation, pop) targets; in CROSS-IMAGE mode (`setUid`) the data
  is pooled across the selected images (`scope` per_image = one series per image, summarised = pooled).
  The MEASURE TYPE (numeric/categorical), returned by /api/plot_data, decides which chart types the
  panel offers; the Vega spec itself is built by plots/vega.ts (one builder per chart type). Data is
  server-aggregated (binning/counts/stats/downsampled raw points) — docs/API.md, docs/PLOTS.md.
  Rendered with Observable Plot (plots/plot.ts builds the options; PlotChart.vue renders + resizes).
-->
<script setup lang="ts">
import { isTrackFamily, isBranchGrained } from '../../plots/popTypeRegistry'
import { ref, computed, watch, onMounted, onBeforeUnmount, useTemplateRef } from 'vue'
import CanvasPanel from './CanvasPanel.vue'
import { claudeProposal } from '../../utils/authorStamp'
import { panelHeading } from '../../utils/workbenchUnits'
import { popNamesToTkeys } from '../../utils/plotSettings'
import TeleportPopover from '../TeleportPopover.vue'
import PlotChart from '../plots/PlotChart.vue'
import { hmmFitNote } from '../../utils/hmmFitNote'
import type { ElbowMetric } from '../../utils/hmmElbow'
import { waveValues, type WaveValue } from '../../utils/proximityWave'
import { regionDensityNote } from '../../utils/regionDensity'
import PlotSpinner from '../plots/PlotSpinner.vue'
import { useDelayedLoading } from '../../composables/useDelayedLoading'
import { debouncedLatest } from '../../utils/debouncedLatest'
import { clusterAwareFetchToken } from '../../utils/popChanges'
import { plotAxisSuffix, seriesAreGrouped } from '../../utils/csvName'
import { backendChart, defaultNormalize, chartsForMeasure, COMPOSITION_CHARTS, plotDataToCsv, type CsvImageMeta, plotStatsToCsv, DEFAULT_VIS, emptySeriesLabels, seriesNames, superplotCellsCut, heatmapControls, type VisProps, type BuildOpts, facetMode, maxPointsFor } from '../../plots/plot'
import { zipTextFiles } from '../../utils/zip'
import { frameSecondsByImage, sharedFrameSeconds } from '../../utils/timeAxis'
import { centroidLabel } from '../../utils/gatingAxes'
import { useProjectStore } from '../../stores/project'
import { getJson, postJson, tryApi } from '../../utils/api'
import { useSettingsStore } from '../../stores/settings'
import type { ArrangeCmd } from '../../composables/useFloatingPanel'
import type { PlotSpec, PlotDataResponse, PlotSeries, ChartType, SeriesTarget, MatrixMode, MatrixNormalize } from '../../plots/types'
import { isRunMatrixMode } from '../../plots/types'
import { readoutOf, type PlotReadout } from '../../plots/plotReadout'
import { visControlsFor } from '../../plots/plotControls'
import { superplotClipNote, superplotOn } from '../../plots/superplot'
import { statsNotice } from '../../plots/statsInfo'
import { overrideNote, overrideTooltip, type AutoOverride } from '../../plots/autoOverride'
import { popTypeOptions, popTypeLabel, hasPopTypeChoice, resolvePopType, granularityFor,
         filterSeriesToPopType, isPrecomputedSpec, imageMetricPicksPops } from '../../plots/popTypes'
import { cellMeasureLabel } from '../../utils/cellMeasureLabel'
import { discoverObsMeasures, obsMeasureLabel, distinctValueNames, mergeColumnSets } from '../../plots/obsMeasures'
import type { ColumnSets } from '../../plots/obsMeasures'
import CcToggle from '../CcToggle.vue'
import ChipSelect, { type ChipOption } from '../ChipSelect.vue'
import SearchSelect from '../SearchSelect.vue'
import { STRUCTURAL_COL, summaryMeasurePicks } from '../../utils/measureGroups'
import PlotNotice from './PlotNotice.vue'
import { gonePick } from '../../utils/gonePicks'
import { facetLoad, explodeLoad } from '../../plots/renderLoad'
import { usePanelExport } from '../../stores/canvasPanelExports'
import { setting, type PlotSettings } from '../../utils/plotSettings'
import { useVisualPanel } from '../../composables/useVisualPanel'
import { plotSummaryText } from '../../utils/plotSummary'
import { useRoute } from 'vue-router'
import { rectFrame, type Frame, type FrameRect } from '../../plots/frame'
import { useViewerStore } from '../../stores/viewer'
import { useLinkedSelectionSource, useLinkedSelectionSubscriber } from '../../composables/useLinkedSelection'
import { useLinkedSelectionStore, linkedSourceKey } from '../../stores/linkedSelection'
import type { BrushDot, BrushSource } from '../../utils/brushSelection'
import { useDotSelection } from '../../composables/useDotSelection'
import { usePlotResize } from '../../composables/usePlotResize'
import PlotPointOutMark from '../plots/PlotPointOutMark.vue'
import ClaimStrip from './ClaimStrip.vue'
import type { PlotLead } from '../../utils/leadsApi'
import { DEFAULT_STAT_UNIT, plotCaption, stalePopsCaption, mergeStalePops, mergeUnevenImages, stalePopsNote, statUnitApplies, unevenImagesNote, unitCountLabel, type ImageAgg, type StatUnit } from '../../utils/statUnitState'
import { canDividePerPopulation, imageTotalOffered, perKey, splitPerTarget } from '../../utils/perPopulation'
import type { SummaryLegendFacts } from '../../utils/panelLegend'
import { dotLevels, replicateNoun, resolveDots, unitsBelowReplicate } from '../../utils/experimentDesign'
import { atTooltip, compareOptions, imageMetricLayout, metricAt, metricSelectionBody,
         type MetricCompare } from '../../utils/imageMetricView'
import { boutCountText, boutEmptyText, boutNote, boutPerOptions, partnerLeftOut, type BoutPer } from '../../utils/boutDuration'
import { EVENT_VIEWS, contactFlags, eventAxisLabel, eventDimsNote, eventEmptyText, eventLines, eventNote, eventTitle, eventView, hasDuring, withMovement,
         type EventReadout, type EventView } from '../../utils/contactEvents'
import { edgeRequestFields, edgeUnitNote, type EdgeWeight } from '../../utils/edgeProfile'
import ExportMenu from '../ExportMenu.vue'
import { PLOT_EXPORT_OPTIONS } from '../../utils/exportOptions'

const props = defineProps<{
  index: number; active: boolean; arrange?: ArrangeCmd | null
  spec: PlotSpec
  projectUid: string; imageUid: string | null
  setUid?: string | null               // cross-image: pool across this set's images
  imageUids?: string[]                 // cross-image: optional image subset (default = whole set)
  scope?: 'per_image' | 'summarised'   // cross-image scope (default per_image)
  groupAttr?: string[]                 // group cross-image series by these image attributes (combined; else per-image)
  groupOrder?: string[]                // the attribute groups in the user's order (the picker's "attribute order")
  replicateAttrs?: string[]            // the set's design replicate (its parents, outermost first); [] = none
  unitAttrs?: string[]                 // the set's design unit (parents then unit — utils/experimentDesign.ts designUnitAttrs); [] = none
  // the canvas lets `set_plot_view` set this plot's own populations (`set-pops`; it owns the scope)
  ownPops?: boolean
  // keep a saved measure / "Split by" the data no longer has, and say it is gone, rather than drawing
  // another or writing over it (the Workbench: utils/gonePicks.ts)
  keepMissingPicks?: boolean
  canvasStatUnit?: StatUnit            // the canvas's "dots" (DotsSelect); a plot's own ui.statUnit overrides it
  uidReplicate?: Record<string, string> // image uid → its replicate key, to say "9 locations from 3 mice"
  series: SeriesTarget[]               // selected (segmentation, pop) targets — each one a series
  seriesColor: (s: PlotSeries) => string
  vis?: VisProps                       // visual properties (log scale, legend, point size/opacity)
  // per-panel chart options, PERSISTED in the host's panel state (so chart type/measure/bins survive
  // navigation). Seeded lazily from the spec's defaults; written back on user change.
  ui: { popType?: string; chartType?: ChartType; measure?: string; bins?: number; normalize?: boolean; errorMetric?: 'sd' | 'sem' | 'ci95'; groupBy?: string;
        statsSuffix?: string; elbowMetric?: ElbowMetric; waveValue?: WaveValue; matrixMode?: MatrixMode; zscore?: boolean; heatmapValues?: boolean; matrixNormalize?: MatrixNormalize; tissueEdge?: string; smooth?: number; interval?: boolean;
        createdBy?: unknown   // set on a plot Claude added (the Workbench), shown as ✦
        heading?: unknown     // the header Claude gave it (a Workbench unit's title), over the spec's label
        statUnit?: StatUnit; imageAgg?: ImageAgg   // datapoint = each cell/track, or each image's mean/median/total (one dot per image)
        wholePops?: boolean   // a cell two of the populations share counts in each (a lead's plot asks for it)
        sharedImages?: boolean   // leave out images that hold only some of a replicate's populations
        lead?: PlotLead       // the lead this plot was opened for (find leads), for its claim
        perPop?: string       // one of the picked populations, dividing the others per image (utils/perPopulation.ts)
        bandWidth?: number; maxDist?: number; edgeWeight?: EdgeWeight   // measure along the edge (utils/edgeProfile.ts)
        eventFlag?: string; eventView?: EventView; eventReadout?: EventReadout; aroundMinutes?: number   // around a contact (utils/contactEvents.ts)
        boutPer?: BoutPer   // bout duration of a contact
        metricPop?: string    // per-image metric: which of the run's populations (or pairs) to plot
        statsPair?: string    // legacy name of metricPop, from boards saved before the pair plot became a metric
        metricAt?: string     // sliced per-image metric (proximity): the held band, or population
        metricCompare?: MetricCompare   // …and what goes on x: populations or bands
        claimEntryId?: string; claimText?: string; claimUnits?: string[]; claimUnit?: string }   // a claim stated from this plot (ClaimStrip)
  collapseSeries?: boolean             // pool across pops & images → series by the groupBy level only
  reloadToken?: number                 // bumped by the host to force a refetch (live gate updates)
  anyPopChange?: number                // bumped on EVERY pop edit — followed only while a cluster column is read
  persistKey?: string                  // CanvasPanel geometry persistence key
  docked?: boolean                     // fill a grid slot (Analysis board) instead of free-floating
  sendable?: boolean                   // show Send to Workbench in the footer (a module page's plot)
}>()
const emit = defineEmits<{ activate: [number]; remove: []; duplicate: []; explode: [string[]]; 'to-workbench': []
                           readout: [PlotReadout]; 'set-pops': [string[]] }>()
const plotRef = useTemplateRef<{
  toImageURL(t: 'png' | 'svg', caption?: string): Promise<string | null>
  axisRect(): FrameRect | null
}>('plotRef')
const settings = useSettingsStore()
const projectStore = useProjectStore()   // image metadata (the per-image frame interval for the time axis)
// Linked-brushing store instance — declared early because `buildOpts` (a few hundred lines down)
// references it to compute the subscribe-side dim. A later declaration would trip the temporal
// dead zone when the buildOpts computed first runs at setup.
const linkedBrushStore = useLinkedSelectionStore()

const param = (k: string, d: unknown) => props.spec.params?.find(p => p.key === k)?.default ?? d
// the columns actually present on the selected image+segmentation (loaded below), so we never offer a
// measure that doesn't exist — regionprops sets differ (2D vs 3D, version), so e.g. `aspect_ratio`
// may be absent and requesting it would 400 ("column not found"). Before the columns load, `present`
// is empty and we fall back to the spec's full list (the default measure is always valid).
// discovered columns of the selected image+segmentation (loaded in loadObsCols below). Declared up
// here — BEFORE measureOpts/its watch — because `watch(measureOpts)` evaluates its getter at setup,
// which reads these refs; declaring them later would be a temporal-dead-zone crash.
// structural regionprops that are not QC morphology measures (bounding box, centroid, raw inertia
// eigvals, the label index). New measurements no longer save bbox; this also hides it in existing data.
const CATEGORICAL_OBS = /(\.hmm\.state\.|\.hmm\.transitions\.|\.clusters?\.|track_generation|track_state)/
const varCols = ref<string[]>([])        // var columns (morphology + intensity)
const channelCols = ref<string[]>([])    // intensity var columns specifically (mean_intensity_* / renamed)
const channelNames = ref<string[]>([])   // display names by channel index (a marker is stored by name)
const obsCols = ref<string[]>([])        // obs columns (live.cell.*, hmm.state, cluster ids, …)
const temporalCols = ref<string[]>([])   // obsm temporal col(s) (e.g. "t") — groupable but not in obs
// which (imageUid, valueName) the loaded columns belong to. On an image/segmentation switch the col
// refs are NOT cleared mid-load (that would reset the user's measure pick and "cycle") — so they still
// describe the PREVIOUS image until loadObsCols resolves. `colsReady` tells the fetch to wait for the
// current image's columns, so it never requests the previous image's measure (see fetchData guard).
// keyed on EVERY selected segmentation (see distinctValueNames) — ticking a second one must reload,
// because its obs carry measures the first one doesn't have.
// …and on the GRAIN: a track-grained plot reads the per-track table, whose columns (motility, the
// track-cluster `clusters.*` runs) are not the cell table's — switching family must reload them.
const colsKey = () => `${props.imageUid ?? ''}|${distinctValueNames(ownSeries.value).join(',')}|${granularity.value}|${isBranchGrained(popType.value)}`
const colsFor = ref('')
const colsReady = computed(() => colsFor.value === colsKey())
// channelMeasures: the image's markers (by name), shape and the spec's own measures, grouped for the
// searchable picker — a multiplex panel's 40 channels are unreadable as one flat <select>.
// a measure before, during and after a contact (utils/contactEvents.ts)
const isEvents = computed(() => !!props.spec.dataSource.contactEvents)
const columnPicks = computed(() => props.spec.dataSource.channelMeasures && varCols.value.length
  ? summaryMeasurePicks({ columns: varCols.value, channels: channelCols.value, obsColumns: obsCols.value,
                          channelNames: channelNames.value,
                          // `categoricalMeasures`: the HMM states and cluster labels sit beside the markers
                          options: [...(props.spec.dataSource.measureOptions ?? []),
                                    ...(props.spec.dataSource.categoricalMeasures ? obsCols.value.filter(c => CATEGORICAL_OBS.test(c)) : [])] })
  : null)
const measurePicks = computed(() => isEvents.value
  ? withMovement(columnPicks.value, props.spec.dataSource.measureOptions ?? [], measureLabel) : columnPicks.value)
const measureOpts = computed<string[]>(() => {
  const ds = props.spec.dataSource
  if (measurePicks.value) return measurePicks.value.flatMap(g => g.options.map(o => o.value))
  // `ds.measure` is OPTIONAL (a population summary has none; a discovered-measure spec can't name one),
  // so normalise it here and keep this list strictly string[] for every consumer below.
  const def = ds.measure ?? ''
  // measuresFromData: offer every MORPHOLOGY measurement present — all var columns EXCEPT the
  // per-channel intensities (mean_intensity_*) — so segmentation QC lists the shape descriptors
  // (area, extent, eccentricity, solidity, axis lengths, aspect_ratio, …) it actually has, not a
  // curated subset and not the intensity channels. Default measure first.
  if (ds.measuresFromData && varCols.value.length) {
    const intensity = new Set(channelCols.value)
    // structural regionprops (bounding box, centroid, raw inertia eigvals, the label index) are not
    // QC morphology measures. New measurements no longer save bbox at all (measure_utils), but existing
    // h5ads still carry `bbox-*` — filter them here so the list stays to actual shape descriptors.
    const morph = varCols.value.filter(c => !intensity.has(c) && !STRUCTURAL_COL.test(c))
    const rest = morph.filter(c => c !== def).sort((a, b) => a.localeCompare(b))
    return morph.includes(def) ? [def, ...rest] : rest
  }
  // obsMeasurePatterns: measures whose NAMES embed the run and so cannot be listed in the spec — the
  // spatial readouts (`…cell.min_distance#<target>`, `…cell.contact#<target>`, `…is.aggregate`,
  // `spatial.comp.<basis>.<suffix>`). Discovered from the image's obs columns. Empty until the spatial
  // tasks have run, which is why `hasMeasure` below falls back to the population-count view.
  if (ds.obsMeasurePatterns?.length) return discoverObsMeasures(obsCols.value, ds.obsMeasurePatterns)
  // otherwise the static list, narrowed to what's actually present (avoids a 400 "column not found")
  const all = ds.measureOptions ?? (def ? [def] : [])
  const present = new Set([...varCols.value, ...obsCols.value])
  if (!present.size) return all
  const ok = all.filter(m => present.has(m))
  return ok.length ? ok : all
})
// display name for a measure option — obs-discovered spatial measures show the part that VARIES
// (the target population / region basis) rather than the family repeated on every row.
const measureLabel = (m: string) => {
  const named = props.spec.dataSource.measureLabels?.[m]
  if (named) return named
  const p = props.spec.dataSource.obsMeasurePatterns
  return p?.length ? obsMeasureLabel(m, p) : cellMeasureLabel(m)
}
// a group-by column: centroids / time by name, a per-cell measure (HMM state) in words
const groupByLabel = (g: string) => (centroidLabel(g) !== g ? centroidLabel(g) : cellMeasureLabel(g))
// each option reads the persisted panel state, falling back to the spec default; writing persists it.
// A DISCOVERED measure has no spec default, so fall back to the first option — and drop a persisted
// pick that is no longer present (a contact run against a different target population renames the
// column, and requesting the old one would 400 "column not found").
// a lead's plot keeps the lead's measure: this picker reads one image, which may lack what the others have
const keepMeasure = () => props.keepMissingPicks || !!props.ui.lead
const measure = computed<string>({
  get: () => {
    const want = props.ui.measure ?? props.spec.dataSource.measure
    if (want && measureOpts.value.includes(want)) return want
    if (keepMeasure() && props.ui.measure) return props.ui.measure
    return want && !props.spec.dataSource.obsMeasurePatterns?.length ? want : (measureOpts.value[0] ?? '')
  },
  set: v => (props.ui.measure = v) })
// A spec with NO measure is a POPULATION SUMMARY (count / proportion of each pop) — no measure picker,
// and never send a measure (the backend then treats boxplot/violin/strip/bar as a per-image count
// distribution, and count as per-image bars). See plot_data.jl _population_metric_frame.
//
// A spec with `obsMeasurePatterns` has a measure only once the data HAS one: the spatial readouts don't
// exist until contacts / aggregates / region clustering have run. Until then this plot degrades to the
// population-count view rather than offering a measure that would 400 — the honest empty state, and the
// reason it must be computed from the discovered columns and not from the spec alone.
const hasMeasure = computed(() =>
  !!props.spec.dataSource.measure || (keepMeasure() && !!props.ui.measure) ||
  (!!props.spec.dataSource.obsMeasurePatterns?.length && measureOpts.value.length > 0))

// ── population family (pop type) ───────────────────────────────────────────────────────────────────
// A spec may offer several families (the collapsed "Population summary"): ONE per plot, picked here and
// persisted in the panel's `ui`. The host mirrors this into useSummaryData as `activePopType`, so the
// population manager lists THIS family while the plot is active — one control, and the manager follows
// it rather than carrying a competing selector of its own. Granularity comes from the chosen family
// (cell for gated/clusters/regions, track for tracked/track-clusters), never from the spec as a whole.
const popTypeOpts = computed(() => popTypeOptions(props.spec))
const showPopTypePicker = computed(() => hasPopTypeChoice(props.spec))
const popType = computed<string>({
  get: () => resolvePopType(props.spec, props.ui.popType ?? null),
  set: v => (props.ui.popType = v) })
const granularity = computed(() => granularityFor(props.spec, popType.value))
// Only the selections belonging to the plotted family. Keys are family-tagged and deliberately kept
// across families (so switching back restores the old pick), so the panel must narrow at request time —
// otherwise it would ask the backend for e.g. `flow` populations under `popType=clust`.
const ownSeries = computed(() => filterSeriesToPopType(props.series, popType.value))
// drop a persisted/selected measure that isn't available for the current data (avoids a 400 fetch).
// Only act once columns have loaded (measuresFromData needs varCols; otherwise the transient fallback
// list would reset the user's pick mid-load and it'd "cycle"). No-op writes are skipped by the guard.
const colsLoaded = computed(() => varCols.value.length > 0 || obsCols.value.length > 0)
watch([measureOpts, colsLoaded], () => {
  if (!keepMeasure() && colsLoaded.value && measureOpts.value.length && !measureOpts.value.includes(measure.value))
    measure.value = measureOpts.value[0]
})
const chartType = computed<ChartType>({ get: () => props.ui.chartType ?? props.spec.chartTypes[0], set: v => (props.ui.chartType = v) })

// "Show series" (explode by measurement): a small dialog to pick measures, then the host duplicates
// this plot once per pick — so every track measurement is visible side by side, not one at a time.
// Only meaningful when this chart plots a measure (not heatmap/count) and there's more than one to pick.
// only for free-floating panels (the module canvas) — the Analysis board's docked grid has fixed slots
const canExplode = computed(() => !props.docked && chartType.value !== 'heatmap' && chartType.value !== 'count' && measureOpts.value.length > 1)
const showExplode = ref(false)
const explodeBtn = useTemplateRef<HTMLElement>('explodeBtn')
const explodeSel = ref<string[]>([])
// default-select every OTHER measure (the current one is already shown on this panel, so exploding it
// would just duplicate the source — leave it unticked; the user can re-tick it if they want a copy)
function openExplode() { explodeSel.value = measureOpts.value.filter(m => m !== measure.value); showExplode.value = true }
function toggleExplode(m: string) {
  explodeSel.value = explodeSel.value.includes(m) ? explodeSel.value.filter(x => x !== m) : [...explodeSel.value, m]
}
const explodeHeavy = computed(() => explodeLoad(explodeSel.value.length).heavy)
function applyExplode() {
  if (explodeSel.value.length) emit('explode', measureOpts.value.filter(m => explodeSel.value.includes(m)))
  showExplode.value = false
}
const bins = computed<number>({ get: () => props.ui.bins ?? Number(param('bins', 30)), set: v => (props.ui.bins = v) })
const normalize = computed<boolean>({ get: () => props.ui.normalize ?? defaultNormalize(chartType.value, param('normalize', undefined)), set: v => (props.ui.normalize = v) })
const errorMetric = computed<'sd' | 'sem' | 'ci95'>({ get: () => props.ui.errorMetric ?? 'ci95', set: v => (props.ui.errorMetric = v) })
// statistical unit: plot each cell/track ('individual') or each IMAGE's mean ('image' — one dot per
// image, the pseudoreplication-safe view). Only meaningful for the "each dot" charts with a measure.
// With a design, the default is its replicate (each dot a mouse): resolved here at read, never written
// back — see the NB below on writing `props.ui` from an effect. A saved 'replicate' with no design any
// more reads as each image.
const replicateAttrs = computed(() => props.replicateAttrs ?? [])
const unitAttrs = computed(() => props.unitAttrs ?? [])
const replicate = computed(() => replicateNoun(replicateAttrs.value))
// the levels a point can be (each cell/track, image, the design's unit, its replicate) — the canvas's
// "dots" picks one for every plot; a plot's own ui.statUnit overrides it (the footer line says so)
// a plot with no measure has no cell level: each point is at least an image's count or share
// how long contacts or states last, as survival curves (utils/boutDuration.ts)
const isBouts = computed(() => props.spec.chartTypes.includes('survival'))
// events across images are one dot per image or replicate: neither an event nor a track is an independent sample
const eventUnits = computed(() => isEvents.value && crossImage.value)
const levels = computed(() => dotLevels(replicateAttrs.value, unitAttrs.value,
  isBouts.value ? { one: 'bout', many: 'bouts' }
    : props.spec.dataSource.granularity === 'track' ? { one: 'track', many: 'tracks' } : { one: 'cell', many: 'cells' })
  .filter(l => (hasMeasure.value && !eventUnits.value) || l.value !== 'individual'))
const canvasUnit = computed<StatUnit>(() => resolveDots(props.canvasStatUnit, levels.value,
  replicate.value ? 'replicate' : eventUnits.value ? 'image' : DEFAULT_STAT_UNIT))
const statUnit = computed<StatUnit>({
  get: () => resolveDots(props.ui.statUnit, levels.value, canvasUnit.value),
  set: v => (props.ui.statUnit = v),
})
// the plot options' pick: '' = follow the canvas (the stored override is removed)
const statUnitPick = computed<StatUnit | ''>({
  get: () => (props.ui.statUnit ? statUnit.value : ''),
  set: v => { if (v) props.ui.statUnit = v; else delete props.ui.statUnit },
})
const overridesCanvas = computed(() => !!props.ui.statUnit && statUnit.value !== canvasUnit.value)
const levelOf = (u: StatUnit) => levels.value.find(l => l.value === u) ?? { value: u, label: 'images', one: 'image', many: 'images' }
// the n drawn, for the footer: per series, when each point is an image, a design unit or a replicate
const unitNoun = computed(() => { const l = levelOf(statUnit.value); return { one: l.one, many: l.many } })
const nLabel = computed(() => isBouts.value || !canStatUnit.value || statUnit.value === 'individual' ? ''
  : unitCountLabel((result.value?.series ?? []).map(s => s.n ?? s.points?.length ?? 0), unitNoun.value))
// the line every export of this plot carries under it: n, what a point is, what the test ran on
const boutLine = computed(() => (isBouts.value && result.value
  ? boutNote(result.value, seriesNames(result.value, byImage.value, isTrackFamily(popType.value)),
             result.value.statUnit === 'image' ? unitNoun.value : null) : ''))
const exportCaption = computed(() => boutLine.value ? [boutLine.value, ...partnerLeftOut(result.value), stalePopsCaption(result.value?.stalePops)].filter(Boolean).join(' · ')
  : [isEvents.value && hasData.value ? eventNote(result.value) : '', unitCaption.value].filter(Boolean).join(' · '))
// the small points under a replicate's: around a contact they are its images' means already
const beneath = computed(() => (isEvents.value ? 'images' : 'cells'))
const unitCaption = computed(() => plotCaption({ nLabel: nLabel.value, statUnit: statUnit.value,
  imageAgg: imageAgg.value, noun: unitNoun.value, test: result.value?.comparisons?.methodNote, cellsBeneath: cellsDrawn.value, beneath: beneath.value,
  whole: whole.value, leftOut: leftOut.value, stale: result.value?.stalePops }))
// one read gives a shared cell to one population; the server ignores this where the populations are pooled
const wholePopsBody = () => props.ui.wholePops && !props.collapseSeries && ownSeries.value.length > 1 ? { wholePops: true } : {}
const whole = computed(() => !Object.keys(wholePopsBody()).length ? undefined : granularity.value === 'track' ? 'tracks' as const : 'cells' as const)
// a replicate's means of its populations should cover the same images: the server counts those that hold only
// some of them, and leaves them out when asked (plot_data.jl `_uneven_images`)
const sharedImages = computed<boolean>({ get: () => !!props.ui.sharedImages,
  set: v => { if (v) props.ui.sharedImages = true; else delete props.ui.sharedImages } })
const uneven = computed(() => result.value?.unevenImages ?? null)
const leftOut = computed(() => (uneven.value?.leftOut ? uneven.value.images.length : 0))
const unevenNote = computed(() => unevenImagesNote(uneven.value, unitNoun.value, !!groupBy.value))
// a plotted cluster population whose clustering was re-run since its clusters were picked
const staleNote = computed(() => stalePopsNote(result.value?.stalePops))
// what the request sends for the unit: a design level needs its attributes — a unit pools exactly as a
// replicate does, keyed by the parents and then the unit (plot_data.jl `_replicate_frame`)
const designAttrsOf = (u: StatUnit) => u === 'unit' ? unitAttrs.value : u === 'replicate' ? replicateAttrs.value : []
const statUnitBody = () => !canStatUnit.value || statUnit.value === 'individual' ? {}
  : statUnit.value === 'image' ? { statUnit: 'image', imageAgg: imageAgg.value }
  : { statUnit: 'replicate', replicateAttrs: designAttrsOf(statUnit.value), imageAgg: imageAgg.value,
      ...(sharedImages.value ? { sharedImages: true } : {}) }
// the line under the plot: n, what a point is, what the test ran on — always, not only on export —
// marked when this plot overrides the canvas's dots
const footLine = computed(() => {
  const line = exportCaption.value || nLabel.value
  return line && overridesCanvas.value ? `${line} · this plot` : line
})
// each image or location while the design counts mice: the test counts every point as a replicate
const belowReplicate = computed(() => {
  if (!canStatUnit.value || !replicate.value || !result.value?.comparisons) return null
  if (statUnit.value !== 'image' && statUnit.value !== 'unit') return null
  const w = unitsBelowReplicate(result.value.series, props.uidReplicate ?? {}, replicateAttrs.value.length)
  return w ? { text: `${w.n} ${unitNoun.value.many} from ${w.reps} ${w.reps === 1 ? replicate.value.one : replicate.value.many}`,
               tip: `Test counts each ${unitNoun.value.one} as a replicate; set dots to ${replicate.value.many} for the design's n` } : null
})
// how each image is collapsed to its one point when statUnit==='image' (mean = average; median = robust)
// "total" is a count's alone: a share or a count per nucleus summed is no longer one, and the server
// takes the mean there (plot_data.jl), so a stored "total" reads as the mean the plot draws
// — judged on the denominator the request sends, not the stored perPop (utils/perPopulation.ts)
const sumOffered = computed(() => imageTotalOffered({ hasMeasure: hasMeasure.value, normalize: normalize.value,
  chartType: chartType.value, eligible: !imageMetric.value && !composition.value,
  series: ownSeries.value, perPop: props.ui.perPop }))
const imageAgg = computed<ImageAgg>({
  get: () => { const v = props.ui.imageAgg ?? 'mean'; return v === 'sum' && !sumOffered.value ? 'mean' : v },
  set: v => (props.ui.imageAgg = v) })
// a categorical measure on a box/strip/violin/bar IS per image already (one point per image per category,
// split by that category — plot.ts COMPOSITION_CHARTS), so neither the summary level nor a second
// "Split by" applies; the backend ignores both there.
const composition = computed(() => !!props.spec.dataSource.composition
  && COMPOSITION_CHARTS.includes(chartType.value))
const canStatUnit = computed(() => statUnitApplies({ crossImage: crossImage.value, imageMetric: !!imageMetric.value,
  composition: composition.value, chartType: chartType.value }))
// "per nucleus": one picked population divides the others' count or total in each image — it is the
// denominator, not a series (utils/perPopulation.ts)
const perOffered = computed(() => !imageMetric.value && !composition.value && canDividePerPopulation({
  hasMeasure: hasMeasure.value, chartType: chartType.value, normalize: normalize.value, canStatUnit: canStatUnit.value,
  statUnit: statUnit.value, imageAgg: imageAgg.value, nTargets: ownSeries.value.length,
  nPopTypes: new Set(ownSeries.value.map(t => t.popType)).size }))
const perPop = computed<string>({ get: () => props.ui.perPop ?? '', set: v => { if (v) props.ui.perPop = v; else delete props.ui.perPop } })
const perSplit = computed(() => splitPerTarget(ownSeries.value, props.ui.perPop, perOffered.value))
const perBody = () => { const p = perSplit.value.per; return p ? { perPop: { valueName: p.valueName, pop: p.pop } } : {} }
// NB an earlier version of this persisted the summary level EXPLICITLY from a `watchEffect` here, so
// that no reader had to resolve `?? 'individual'`. REVERTED 2026-08-08: the effect both read and wrote
// `props.ui`, which is a store-owned reactive object that every OTHER panel on the board also writes
// through the deep autosave watcher — a write-read cycle across ten mounted panels, not the isolated
// idempotent call its unit tests exercised. Boards rendered blank and the document version climbed on
// its own. The helper (utils/statUnitState.ts) is kept and still unit-tested; if this is retried it
// must be a one-shot on mount, not a reactive effect, and it must be watched in a real browser with
// ten panels on one board. `statUnit` therefore stays absent-when-default on disk, and
// `board_summaries` reports it only when the user set it — see docs/ANALYSIS.md.
// groupBy: split the measure by a categorical column (generic sub-axis, e.g. HMM state). '' = none.
// Options are DISCOVERED from the actual obs columns of the selected image+segmentation (so we never
// offer a column that doesn't exist — that produced an "ignoring unknown columns" warning and an
// empty split), filtered to categorical-looking names; a spec may add explicit hints that exist.
async function loadObsCols() {
  const key = colsKey()
  const vns = distinctValueNames(ownSeries.value)
  // nothing selected: clear EVERY list, or a column-built picker (`channelMeasures`) keeps offering the
  // previous image's markers and `colsReady` lets the fetch ask for them
  if (!props.imageUid || !vns.length) {
    varCols.value = []; channelCols.value = []; channelNames.value = []; obsCols.value = []; temporalCols.value = []
    colsFor.value = key; return
  }
  try {
    // one request per segmentation, unioned — see distinctValueNames / mergeColumnSets. Concurrent:
    // these are small metadata reads and the panel already defers its fetch until they all land.
    const parts = await Promise.all(vns.map(async vn => {
      // `popType=track` asks for the per-track table's columns — the frame a track-grained plot reads
      // (any track family reads the same table, so `track` stands for live/track/trackclust here);
      // `popType=branch` the skeleton table's (skan measures + per-branch channel means).
      const grain = granularity.value === 'track' ? '&popType=track'
        : isBranchGrained(popType.value) ? `&popType=${popType.value}` : ''
      const q = `projectUid=${props.projectUid}&imageUid=${props.imageUid}&valueName=${encodeURIComponent(vn)}${grain}`
      const r = await tryApi(getJson<Partial<ColumnSets> & { trackObsColumns?: string[] }>(`/api/gating/channels?${q}`))
      if (!r.ok || !r.data) return {}
      const d = r.data
      // the track table's obs replace the cell obs — never fall back to the cell ones (a cell
      // `clusters.*` run would then pose as a track-cluster measure)
      return granularity.value === 'track' ? { ...d, obsColumns: d.trackObsColumns ?? [] } : d
    }))
    if (colsKey() !== key) return          // image/segmentation switched mid-load — discard the stale response
    const merged = mergeColumnSets(parts)
    varCols.value = merged.columns
    channelCols.value = merged.channels
    channelNames.value = merged.channelNames
    obsCols.value = merged.obsColumns
    temporalCols.value = merged.temporalColumns
    colsFor.value = key
  } catch {
    if (colsKey() !== key) return
    varCols.value = []; channelCols.value = []; channelNames.value = []; obsCols.value = []; temporalCols.value = []
    colsFor.value = key
  }
}
watch([() => props.imageUid, () => distinctValueNames(ownSeries.value).join(','), () => granularity.value,
       () => isBranchGrained(popType.value)], loadObsCols, { immediate: true })
const groupByOpts = computed<string[]>(() => {
  if (isEvents.value) return []        // the phases are this plot's split
  // temporal cols live in obsm (not obs) but ARE groupable (the per-timepoint QC/consistency view),
  // so they count as "present" for spec hints alongside the discovered categorical obs columns.
  const present = new Set([...obsCols.value, ...temporalCols.value])
  const hints = (props.spec.dataSource.groupByOptions ?? []).filter(c => present.has(c))
  const discovered = obsCols.value.filter(c => CATEGORICAL_OBS.test(c))
  return [...new Set([...hints, ...discovered])]
})
const groupBy = computed<string>({ get: () => props.ui.groupBy ?? props.spec.dataSource.defaultGroupBy ?? '', set: v => (props.ui.groupBy = v) })

// ── Compare groups (between-group hypothesis test) ────────────────────────────────
// Only meaningful for chart types where between-series comparison reads (bar, boxplot, points,
// violin, strip). The controls live on the shared PlotOptions panel (pop-manager rail) so a Global
// scope applies to every plot on the canvas; here we just READ vis.stats* to shape the request body
// and the render flags. Off by default (see defaultVis).
// (a chart grouped by time draws a trend line, which shows no comparison — so none is requested)
const canCompareGroups = computed(() =>
  visControlsFor({ chartType: chartType.value, trend: timeSeries.value }).includes('stats'))
// the request's `stats` field — `paired` tests within each image/replicate where the dots pair (stats.jl)
const statsBody = () => vis.value.statsEnabled && canCompareGroups.value
  ? { stats: { enabled: true, test: vis.value.statsTest ?? 'auto', ...(vis.value.statsPaired ? { paired: true } : {}) } } : {}
// drop a persisted groupBy that isn't available for the current data (avoids requesting a missing col).
// Only once the columns have actually loaded (groupByOpts non-empty) — otherwise the transient empty
// list during an async reload would wipe a valid selection (e.g. per-timepoint `t`) and it'd "cycle".
watch(groupByOpts, opts => { if (!props.keepMissingPicks && opts.length && groupBy.value && !opts.includes(groupBy.value)) groupBy.value = '' })
// a saved pick the loaded columns lack, when the host keeps it (keepMissingPicks): said, never redrawn.
// A static measure list is read against the columns themselves — it falls back to the whole spec list
// when none is present, which would hide a gone one.
const pickColsReady = computed(() => !!props.keepMissingPicks && colsReady.value && colsLoaded.value)
const goneMeasure = computed(() => {
  const ds = props.spec.dataSource
  const discovered = ds.measuresFromData || ds.channelMeasures || ds.obsMeasurePatterns?.length
  return gonePick(props.ui.measure, discovered ? measureOpts.value : [...varCols.value, ...obsCols.value], pickColsReady.value)
})
const goneGroupBy = computed(() => gonePick(props.ui.groupBy, [...obsCols.value, ...temporalCols.value], pickColsReady.value))
// ── around a contact ──
const flagOpts = computed(() => (isEvents.value ? contactFlags(obsCols.value) : []))
const eventFlag = computed<string>({
  get: () => (props.ui.eventFlag && (flagOpts.value.includes(props.ui.eventFlag) || props.keepMissingPicks) ? props.ui.eventFlag : flagOpts.value[0] ?? ''),
  set: v => (props.ui.eventFlag = v) })
// bout duration of a contact: each contact, or each partner in it
const boutPer = computed<BoutPer>({
  get: () => (isBouts.value && props.ui.boutPer === 'partner' && contactFlags([measure.value]).length ? 'partner' : 'contact'),
  set: v => (props.ui.boutPer = v) })
const boutPerOpts = computed(() => (isBouts.value && contactFlags([measure.value]).length ? boutPerOptions(result.value, boutPer.value) : []))
const phaseView = computed<EventView>({ get: () => eventView(props.ui.eventView, measure.value), set: v => (props.ui.eventView = v) })
const viewOpts = computed(() => EVENT_VIEWS.filter(v => v.value !== 'during' || hasDuring(measure.value)))
const eventReadout = computed<EventReadout>({ get: () => props.ui.eventReadout ?? 'value', set: v => (props.ui.eventReadout = v) })
const around = computed<number>({
  get: () => { const v = Number(props.ui.aroundMinutes); return v > 0 ? v : Number(param('aroundMinutes', 2)) },
  set: v => (props.ui.aroundMinutes = v) })
const eventsBody = (raw = false): Record<string, unknown> => {
  const pt = ownSeries.value[0].popType
  const body: Record<string, unknown> = {
    projectUid: props.projectUid, popType: pt, granularity: 'cell', chartType: backendChart(chartType.value).chartType, measure: measure.value,
    series: ownSeries.value.filter(t => t.popType === pt).map(t => ({ valueName: t.valueName, pop: t.pop })),
    contactEvents: { flag: eventFlag.value, view: phaseView.value, readout: eventReadout.value, around: around.value },
    ...(maxPoints.value != null ? { maxPoints: maxPoints.value } : {}),
    ...statUnitBody(), ...groupAttrBody(), ...(raw ? { raw: true } : statsBody()),
  }
  applyImageSelector(body)
  return body
}
const goneFlag = computed(() => gonePick(props.ui.eventFlag, flagOpts.value, pickColsReady.value && isEvents.value))
const goneNote = computed(() => goneFlag.value ? `${cellMeasureLabel(goneFlag.value)} is gone` : goneMeasure.value ? `${measureLabel(goneMeasure.value)} is gone`
  : goneGroupBy.value ? `Split by ${groupByLabel(goneGroupBy.value)} is gone` : '')

// TIME SERIES: grouping by a TEMPORAL column (t) → a geom_smooth LOESS line over time (thousands of
// frames would be thousands of bars/boxes otherwise). Applies to count and to any measure — the
// per-frame mean is fitted, so the box/violin selection collapses to a clean trend. Declared here
// (before the fetch watch, which lists it as a source) to avoid a temporal-dead-zone crash at setup.
const timeSeries = computed(() => !!groupBy.value && temporalCols.value.includes(groupBy.value))
// LOESS span as a % of points (geom_smooth `span`); the CI ribbon toggle. Render-only, persisted.
const smooth = computed<number>({ get: () => props.ui.smooth ?? 30, set: v => (props.ui.smooth = v) })
const interval = computed<boolean>({ get: () => props.ui.interval ?? true, set: v => (props.ui.interval = v) })

// ── heatmap (matrix) options — generic profile / crosstab grid (docs/PLOTS.md §9) ──
// profile = measures × category (the discovered categorical column) → "signature" (z-scorable);
// crosstab = a "from_to" categorical (e.g. HMM transitions) → transition matrix. The category reuses
// the discovered groupBy options; measures (profile rows) are the spec's measureOptions.
// a preset that pins its mode (state signature / transition matrix) hides the Mode toggle, so the two
// plot types keep distinct purposes; a generic heatmap (no pinned mode) shows the toggle.
const specPinnedMode = computed(() => !!props.spec.dataSource.matrix?.mode)
// An INTERACTION matrix is a precomputed population×population statistic read from a
// `spatialStats/{suffix}.json` sidecar, not an aggregation of selected populations. So it needs no
// series and no category column — what it needs is WHICH RUN, which the response reports back in
// `suffixes` (there is no spec field for a run picker, so the data supplies the options).
// one predicate, shared with the population picker and mirrored server-side — see isPrecomputedSpec
const isPrecomputed = computed(() => isPrecomputedSpec(props.spec))
// a run-backed heatmap (interaction / proximity): its grid comes from a task's run, not the ticked pops
const runMatrixMode = computed(() =>
  isPrecomputed.value && isRunMatrixMode(props.spec.dataSource.matrix?.mode) ? props.spec.dataSource.matrix!.mode! : null)
const isRunMatrix = computed(() => runMatrixMode.value !== null)
// measure along the edge: the ticked populations' measure over the signed distance to a regionEdge run,
// which the header's run picker names (`statsSuffix`, options from the response's `suffixes`)
const isEdge = computed(() => !!props.spec.dataSource.edgeRun)
const bandWidth = computed<number>({ get: () => props.ui.bandWidth ?? Number(param('bandWidth', 10)), set: v => (props.ui.bandWidth = v) })
const maxDist = computed<number>({ get: () => props.ui.maxDist ?? Number(param('maxDist', 0)), set: v => (props.ui.maxDist = v) })
const edgeWeight = computed<EdgeWeight>({
  get: () => props.ui.edgeWeight ?? (param('edgeWeight', 'track') === 'cell' ? 'cell' : 'track'), set: v => (props.ui.edgeWeight = v) })
// the HMM state-count elbow: y = log-likelihood (the elbow) or BIC
const elbowMetric = computed<ElbowMetric>({
  get: () => props.ui.elbowMetric ?? 'logLik', set: v => (props.ui.elbowMetric = v) })
// the proximity wave line: y = share of band (the default), log2 enrichment, or density (a run with band areas)
const waveValue = computed<WaveValue>({
  get: () => props.ui.waveValue ?? 'share', set: v => (props.ui.waveValue = v) })
const statsSuffix = computed<string>({
  get: () => props.ui.statsSuffix ?? '', set: v => (props.ui.statsSuffix = v) })
const runOptions = computed<string[]>(() => (result.value as { suffixes?: string[] } | null)?.suffixes ?? [])
// A PER-IMAGE METRIC (spec `dataSource.imageMetric`): one number per image from a run's sidecars — a
// spatial-pattern population or an interaction pair — grouped by image attribute (SPATIAL_PATTERN_PLAN
// Decision 8). A run keyed by picker populations (`pickPops`, spatial pattern) plots the PICKED ones —
// the server tests attribute groups within each, as on every attribute-grouped plot; otherwise
// (interaction pairs) one of the run's at a time.
const imageMetric = computed(() => props.spec.dataSource.imageMetric)
const metricPicksPops = computed(() => imageMetricPicksPops(props.spec))
const metricPopOptions = computed<string[]>(() => result.value?.pops ?? [])
const metricPop = computed<string>({
  get: () => props.ui.metricPop ?? props.ui.statsPair ?? '', set: v => (props.ui.metricPop = v) })
// which of the run's rows to draw (utils/imageMetricView.ts): one row from the dropdown (interaction
// pairs), every row (wave statistics), or a sliced run (proximity: hold a band, compare populations —
// or hold a population, compare its bands)
const metricLayout = computed(() => imageMetricLayout(imageMetric.value))
const metricCompare = computed<MetricCompare>({
  get: () => props.ui.metricCompare ?? 'pops', set: v => { props.ui.metricCompare = v; props.ui.metricAt = '' } })
const metricAtSel = computed<string>({
  get: () => result.value?.at ?? metricAt(props.ui), set: v => (props.ui.metricAt = v) })
const metricAtOptions = computed<string[]>(() => result.value?.atOptions ?? [])
const metricUi = computed(() => ({ metricPop: metricPop.value, metricAt: props.ui.metricAt,
                                   metricCompare: props.ui.metricCompare }))
const matrixMode = computed<MatrixMode>({
  get: () => (specPinnedMode.value ? props.spec.dataSource.matrix!.mode! : (props.ui.matrixMode ?? 'profile')),
  set: v => (props.ui.matrixMode = v) })
// which heatmap controls actually do something for the active matrix mode — ONE table (see
// heatmapControls). The ad-hoc v-ifs it replaces rendered two INERT controls for the interaction
// matrix: Category (the request sends `category: ''`) and Normalize (it sat in the `v-else` of a
// profile test, so a third mode silently inherited crosstab's control). Turning either changed nothing.
const hmCtl = computed(() => heatmapControls(matrixMode.value))
// z-score OFF by default → per-feature 0–1 viridis (the old R heat-plot look); ON → diverging RdBu.
const zscore = computed<boolean>({ get: () => props.ui.zscore ?? false, set: v => (props.ui.zscore = v) })
// cell numbers: off by default for a profile signature (matches R), on where the NUMBER is the readout
// — a crosstab (counts/probs) and an interaction matrix (the log-odds effect size). NB the panel always
// sends a boolean, so `buildHeatmap`'s own `??` default can never fire; this is the only default.
const heatmapValues = computed<boolean>({
  get: () => props.ui.heatmapValues ?? (matrixMode.value !== 'profile'),
  set: v => (props.ui.heatmapValues = v) })
// composition defaults to "fraction of region" (what is each region made of — the CytoMAP / CN
// composition view); a crosstab to P(to|from). Enrichment is composition-only, so a crosstab never sends it.
const matrixNormalize = computed<MatrixNormalize>({
  get: () => {
    const v = props.ui.matrixNormalize ?? (matrixMode.value === 'composition' ? 'col' : 'row')
    return (v === 'enrichment' || v === 'density') && matrixMode.value !== 'composition' ? 'row' : v
  },
  set: v => (props.ui.matrixNormalize = v) })
// composition per mm² of region: the tissue outline (a region-edge run on all cells) the areas come from
const tissueEdge = computed<string>({
  get: () => props.ui.tissueEdge ?? 'tissue', set: v => (props.ui.tissueEdge = v) })
// effective category: the user's chosen column, else the spec's pinned hint (if available), else a
// sensible default for the mode. Crosstab needs a "from_to" transitions column; profile needs a real
// multi-level state column — NB `track_state` also contains "state" but is usually constant, so match
// `.hmm.state.` specifically and never fall back to a bare /state/ (that picked the constant
// `track_state` → a single "5" column). Transitions are pair-encoded, so they're excluded from the
// profile fallback.
const matrixCategory = computed<string>(() => {
  // a composition crosses the populations with the plot's MEASURE (the region run picked in the Measure
  // dropdown, discovered via obsMeasurePatterns) — one control for the heatmap and the stacked/box views
  if (matrixMode.value === 'composition') return measure.value
  if (groupBy.value) return groupBy.value
  const opts = groupByOpts.value
  if (!opts.length) return ''
  // the pinned hint only applies in the spec's intended mode (a state column makes no sense for
  // crosstab; a transitions column makes no sense for profile) — otherwise fall through to the pick.
  const hint = props.spec.dataSource.matrix?.category
  const specMode = props.spec.dataSource.matrix?.mode ?? 'profile'
  if (hint && opts.includes(hint) && matrixMode.value === specMode) return hint
  const pick = (re: RegExp) => opts.find(o => re.test(o))
  return matrixMode.value === 'crosstab'
    ? (pick(/\.hmm\.transitions\.|transition/i) ?? opts[0])
    : (pick(/\.hmm\.state\./i) ?? opts.find(o => !/transition/i.test(o)) ?? opts[0])
})
// the Category dropdown shows the effective default until the user picks one (then it persists).
const categorySel = computed<string>({ get: () => matrixCategory.value, set: v => (groupBy.value = v) })

// secondary-options popover (Split by + chart-specific control) — keeps the header bar uncluttered.
// Uses the shared TeleportPopover: escapes the panel's `overflow: hidden`, positions from the trigger
// button, clamps to the viewport + flips above when needed, and self-dismisses. (Was a bespoke
// fixed-position impl — folded into the one component so there's a single popover everywhere.)
const optsOpen = ref(false)
const optsBtn = useTemplateRef<HTMLElement>('optsBtn')
const hasOpts = computed(() => (groupByOpts.value.length > 0 && !composition.value)
  || chartType.value === 'heatmap' || chartType.value === 'elbow' || chartType.value === 'wave' || isEdge.value
  || canStatUnit.value || isEvents.value
  || (['histogram', 'bar', 'frequency', 'count'] as ChartType[]).includes(chartType.value))
// friendly menu labels (the internal ChartType value stays as-is, e.g. 'strip' renders a beeswarm)
const CHART_LABELS: Partial<Record<ChartType, string>> = { edge: 'along edge', survival: 'survival curve', strip: 'beeswarm', stacked100: '100% stacked', trend: 'trend (mean/t)', count: 'count', percent: '% positive' }
const chartLabel = (c: ChartType) => CHART_LABELS[c] ?? c

const crossImage = computed(() => !!props.setUid)
// "compare by attribute" — the attributes to group by and the user's order of the groups, in every
// request that draws the data (plot, CSV, raw export)
const groupAttrBody = () => props.groupAttr?.length && crossImage.value
  ? { groupAttr: props.groupAttr, ...(props.groupOrder?.length ? { groupOrder: props.groupOrder } : {}) } : {}
const result = ref<PlotDataResponse | null>(null)
// default to the run's first population once the response names them; drop a pick the run lacks
// (declared after `result`: a watch evaluates its source at setup)
watch(metricPopOptions, opts => {
  if (metricLayout.value === 'one' && opts.length && !opts.includes(metricPop.value)) metricPop.value = opts[0]
})
// The temporal group levels are FRAME INDICES; the x axis should read in real elapsed time. The
// interval is per IMAGE (OME `timeIncrement`), so this is a uID → seconds-per-frame map — and it is
// `null` unless EVERY plotted image has one, because an unknown interval must not be drawn as
// 1 s/frame (docs/ARCHITECTURE.md → *Calibration*: "a unit-less t scale is a placeholder, not a
// reading"). Null → the axis stays in frames and keeps saying `centroid_t`.
// The uIDs come from the RESPONSE (the images that actually returned data), not the props:
// `imageUids` is empty for "the whole set", and a single-image plot carries uID ''. Declared here,
// after `result`, so the getter can never be evaluated before it exists.
const timeScale = computed(() => {
  const fromSeries = [...new Set((result.value?.series ?? [])
    .map(s => s.uID).filter((u): u is string => !!u))]
  if (fromSeries.length) return frameSecondsByImage(fromSeries, projectStore.imageByUid)
  // The series carry NO image identity — a single-image plot, or a `summarised` scope that folded
  // several movies into one curve. The lookup key is then '', so one interval has to cover
  // everything plotted; `sharedFrameSeconds` returns null if the movies disagree. With `imageUids`
  // empty ("the whole set") we can't enumerate them, so we stay in frames rather than assume.
  const uids = crossImage.value ? (props.imageUids ?? []) : (props.imageUid ? [props.imageUid] : [])
  const s = sharedFrameSeconds(uids, projectStore.imageByUid)
  return s == null ? null : { '': s }
})
const loading = ref(false)
// delayed spinner — only shows if a fetch runs past the threshold, so quick plots never flash it
const showSpinner = useDelayedLoading(loading)
const error = ref('')
// Fetch coordination — the shared scheduler (`utils/debouncedLatest`, docs/UI.md → *Continuous
// controls*). Rapid setting changes cascade through several watchers (measure → validCharts →
// chartType, groupBy → timeSeries, …); without this those fired overlapping requests whose responses
// landed out of order — the panel showed a stale result and the chart-type/measure selects appeared to
// "cycle". The short window coalesces a burst into one request, only one runs at a time, and the
// running call's `isCurrent()` goes false the moment a newer one starts, so an older response is
// discarded rather than written over a newer one. (Was a hand-rolled timer + sequence token.)
//
// `wait` stays at the standard ~80 ms (docs/UI.md → *Continuous controls*) so a single deliberate
// change fires promptly. Discrete population TOGGLES at ~200 ms cadence don't batch at that window
// — each fetch completes and applies before the next click, so on a heatmap the pops used to
// TRICKLE in one by one. Rather than tuning `wait` up (would make single clicks feel laggy),
// `onState` drives the loading flag directly and a small STICKY window keeps it true through the
// gap between fetches. Result: the spinner (already ovelaying via PlotSpinner) covers the
// intermediate re-renders during a burst, so the user sees one state change instead of five.
const STICKY_MS = 200                                // just longer than a natural click cadence
let stickyTimer: ReturnType<typeof setTimeout> | null = null
const fetchRun = debouncedLatest<void>(
  (_arg, isCurrent, signal) => fetchData(isCurrent, signal),
  { wait: 80,
    onState: s => {
      if (stickyTimer !== null) { clearTimeout(stickyTimer); stickyTimer = null }
      if (s === 'idle') stickyTimer = setTimeout(() => { loading.value = false; stickyTimer = null }, STICKY_MS)
      else loading.value = true
    },
    onError: e => {
      error.value = e instanceof Error ? e.message : String(e); result.value = null; loading.value = false
    } },
)
const scheduleFetch = () => fetchRun.schedule()
onBeforeUnmount(() => {
  fetchRun.cancel()
  if (stickyTimer !== null) { clearTimeout(stickyTimer); stickyTimer = null }
})

// applicable chart types = the spec's allowed set ∩ the charts valid for the detected measure type
// (docs/PLOTS.md §2). Before the first response (no measureType) just show the spec's set.
const validCharts = computed<ChartType[]>(() => {
  // TIME SERIES (grouped by a temporal column, t): the only sensible charts are a trend LINE over
  // time — measure mean per frame (`trend`, geom_smooth/LOESS) or cell count per frame (`count`).
  // Distribution charts (boxplot/histogram/violin) would be thousands of per-frame boxes, so they're
  // dropped — which is why selecting `t` swaps the menu to [trend, count] and the reset watch below
  // moves the selection onto `trend` (no more "boxplot that secretly renders a smooth line").
  if (timeSeries.value) return ['trend', 'count']
  const mt = result.value?.measureType
  if (!mt) return props.spec.chartTypes
  // `measureBoolean` adds `% positive` for a 0/1 measure — offered from the DATA, so the spec need only
  // list `percent` once and it appears exactly on the measures where it means something.
  const ok = new Set(chartsForMeasure(mt, result.value?.measureBoolean))
  // a composition spec plots a categorical measure per image on the distribution charts too
  if (mt === 'categorical' && props.spec.dataSource.composition) COMPOSITION_CHARTS.forEach(c => ok.add(c))
  // heatmap (pooled grid), wave (the same run's grid as lines), count (row count) and edge are
  // measure-independent — always keep them.
  const v = props.spec.chartTypes.filter(c => ok.has(c) || c === 'heatmap' || c === 'wave' || c === 'count' || c === 'edge' || c === 'survival')
  return v.length ? v : props.spec.chartTypes
})
watch(validCharts, v => { if (!goneNote.value && !v.includes(chartType.value)) chartType.value = v[0] })

// image/set selector shared by every request body (single image vs cross-image set + scope)
function applyImageSelector(body: Record<string, unknown>) {
  if (crossImage.value) {
    body.setUid = props.setUid
    if (props.imageUids?.length) body.imageUids = props.imageUids
    body.scope = props.scope ?? 'per_image'
  } else {
    body.imageUid = props.imageUid
  }
}

/** `isCurrent()` comes from the scheduler: false once a newer fetch has started. `signal` aborts the
 *  request itself once a newer one is due (a filter changed the images mid-fetch); every catch below
 *  returns on `!isCurrent()` first, so the abort never shows as an error. */
async function fetchData(isCurrent: () => boolean, signal?: AbortSignal) {
  // a precomputed readout has no series — its content is fixed by the runs it reads
  // (a picker-keyed metric still asks with none picked: the reply names the run's populations, which
  // is what the picker greys the rest out against)
  if (!isPrecomputed.value && !ownSeries.value.length && !metricPicksPops.value) { result.value = null; return }
  if (!crossImage.value && !props.imageUid) { result.value = null; return }
  // measuresFromData offers measures built from THIS image's columns, so a fetch fired before the new
  // image's columns have loaded would request the previous image's measure (e.g. 3D-only `euler_number`
  // against a 2D image) → a backend "ignoring unknown columns" warning + a transient empty plot. Defer
  // until loadObsCols reports the current (imageUid, valueName)'s columns; the `colsReady` fetch-watch
  // re-fires this, by which point the measure-reset watch has moved `measure` onto a valid option.
  if ((props.spec.dataSource.measuresFromData || props.spec.dataSource.channelMeasures) && !colsReady.value) return
  // a host that keeps missing picks asks only once it knows this image's columns, and not at all for a
  // pick that is gone: the body says so instead
  if (props.keepMissingPicks && (!colsReady.value || goneNote.value)) { if (goneNote.value) result.value = null; return }
  // `loading` is driven by the scheduler's onState (with a small sticky window), not per-fetch —
  // toggling it here would flash the spinner off between two fast fetches during a click burst.
  error.value = ''

  // matrix/heatmap pools the whole frame into ONE grid, so it's a single request (not the per-popType
  // series merge below). All targets go under the first target's popType — behaviour heatmaps are
  // live-only; a target whose pop only exists under another popType would simply contribute no cells.
  // the HMM state-count elbow reads every recorded run's fit — one request, no populations
  if (chartType.value === 'elbow') {
    try {
      const body: Record<string, unknown> = {
        projectUid: props.projectUid, popType: popType.value, granularity: granularity.value, chartType: 'elbow' }
      applyImageSelector(body)
      const r = await postJson<PlotDataResponse>('/api/plot_data', body, { signal })
      if (!isCurrent()) return
      result.value = r
    } catch (e) {
      if (!isCurrent()) return
      error.value = e instanceof Error ? e.message : String(e); result.value = null
    }
    return
  }

  if (isEdge.value) {
    try {
      const pt = ownSeries.value[0].popType
      const body: Record<string, unknown> = {
        projectUid: props.projectUid, popType: pt, granularity: 'cell', chartType: 'edge', measure: measure.value,
        series: ownSeries.value.filter(t => t.popType === pt).map(t => ({ valueName: t.valueName, pop: t.pop })),
        ...edgeRequestFields(props.ui, param), ...groupAttrBody(),
      }
      applyImageSelector(body)
      const r = await postJson<PlotDataResponse>('/api/plot_data', body, { signal })
      if (!isCurrent()) return
      result.value = r
    } catch (e) {
      if (!isCurrent()) return
      error.value = e instanceof Error ? e.message : String(e); result.value = null
    }
    return
  }

  if (isBouts.value) {
    if (!hasMeasure.value) { result.value = null; return }     // no contact or state on these images yet
    try {
      const pt = ownSeries.value[0].popType
      const body: Record<string, unknown> = {
        projectUid: props.projectUid, popType: pt, granularity: 'cell', chartType: 'survival', measure: measure.value,
        ...(boutPer.value === 'partner' ? { boutPer: boutPer.value } : {}),
        series: ownSeries.value.map(t => ({ valueName: t.valueName, pop: t.pop })),
        ...statUnitBody(), ...groupAttrBody(),
      }
      applyImageSelector(body)
      const r = await postJson<PlotDataResponse>('/api/plot_data', body, { signal })
      if (!isCurrent()) return
      result.value = r
    } catch (e) {
      if (!isCurrent()) return
      error.value = e instanceof Error ? e.message : String(e); result.value = null
    }
    return
  }

  if (isEvents.value) {
    if (!eventFlag.value) { result.value = null; return }     // no contact on these images yet
    try {
      const r = await postJson<PlotDataResponse>('/api/plot_data', eventsBody(), { signal })
      if (!isCurrent()) return
      result.value = r
    } catch (e) {
      if (!isCurrent()) return
      error.value = e instanceof Error ? e.message : String(e); result.value = null
    }
    return
  }

  // the wave line reads the same run-backed grid as the heatmap (one request, drawn as lines)
  if (chartType.value === 'heatmap' || (chartType.value === 'wave' && isRunMatrix.value)) {
    try {
      const cat = isRunMatrix.value ? '' : matrixCategory.value
      if (!isRunMatrix.value && !cat) {
        result.value = null
        error.value = matrixMode.value === 'composition'
          ? 'No region run on these images yet — run Cluster regions first.'
          : 'Pick a Category column (plot options) for the heatmap.'
        return
      }
      const body: Record<string, unknown> = isRunMatrix.value ? {
        projectUid: props.projectUid,
        popType: popType.value, granularity: granularity.value,
        chartType: 'matrix', matrixMode: runMatrixMode.value,
        // `suffix` names which run; '' lets the backend pick the first and report the rest
        ...(statsSuffix.value ? { suffix: statsSuffix.value } : {}),
      } : {
        projectUid: props.projectUid,
        popType: popType.value, granularity: granularity.value,
        chartType: 'matrix', matrixMode: matrixMode.value, category: cat, separator: '_',
        series: ownSeries.value.map(t => ({ valueName: t.valueName, pop: t.pop })),
        ...(matrixMode.value === 'profile'
          ? { measures: measureOpts.value, zscore: zscore.value }
          : { matrixNormalize: matrixNormalize.value,
              ...(matrixNormalize.value === 'density' ? { tissueEdge: tissueEdge.value } : {}) }),
      }
      applyImageSelector(body)
      const r = await postJson<PlotDataResponse>('/api/plot_data', body, { signal })
      if (!isCurrent()) return                             // superseded by a newer request — discard
      result.value = r
    } catch (e) {
      if (!isCurrent()) return
      error.value = e instanceof Error ? e.message : String(e); result.value = null
    }
    return
  }

  // a per-image metric: ONE request, each dot is an image; the populations are the picked ones
  // (`pickPops`) or the run's
  if (imageMetric.value) {
    try {
      const body = imageMetricBody(imageMetric.value.source)
      const r = await postJson<PlotDataResponse>('/api/plot_data', body, { signal })
      if (!isCurrent()) return
      result.value = r
    } catch (e) {
      if (!isCurrent()) return
      error.value = e instanceof Error ? e.message : String(e); result.value = null
    }
    return
  }

  // several charts share one server aggregation. For a TIME SERIES (grouped by t) we fit a LOESS line
  // client-side, so we only need the per-frame AGGREGATE: `count` for the count chart, else the MEAN
  // (the `bar` aggregation) — the box/violin selection collapses to the trend.
  const be = timeSeries.value
    ? { chartType: chartType.value === 'count' ? 'count' : 'bar', rawPoints: false }
    : backendChart(chartType.value)
  try {
    // Group targets by pop_type — each /api/plot_data request resolves all its series under ONE
    // pop_type, so a plot mixing `live` (/_tracked) with `track` gates needs one request per group.
    // The series arrays are concatenated into a single response. (NB: for `histogram` the bin edges
    // come from the first group; mixing pop_types on a histogram can misalign bars — box/violin/bar/
    // beeswarm are per-series and unaffected. Tracked as a follow-up if it matters.)
    const byType = new Map<string, SeriesTarget[]>()
    for (const t of perSplit.value.plotted) (byType.get(t.popType) ?? byType.set(t.popType, []).get(t.popType)!).push(t)

    const requests = [...byType.entries()].map(async ([pt, targets]) => {
      const body: Record<string, unknown> = {
        projectUid: props.projectUid,
        popType: pt, granularity: granularity.value,
        chartType: be.chartType,
        // count is a row count — no measure. A measure-less (population summary) spec sends none for
        // any chart, so the backend runs the per-image count/proportion distribution. Else send it.
        ...(chartType.value === 'count' || !hasMeasure.value ? {} : { measure: measure.value }),
        series: targets.map(t => ({ valueName: t.valueName, pop: t.pop })),
        bins: bins.value,
        normalize: be.normalize ?? normalize.value,
        rawPoints: be.rawPoints ?? false,
        ...(maxPoints.value != null ? { maxPoints: maxPoints.value } : {}),
        ...(groupBy.value ? { groupBy: groupBy.value } : {}),
        ...statUnitBody(), ...wholePopsBody(),
        ...perBody(),
        ...(composition.value ? { composition: true } : {}),
        ...(props.collapseSeries ? { collapseSeries: true } : {}),
        ...groupAttrBody(),
        ...statsBody(),
      }
      applyImageSelector(body)
      return await postJson<PlotDataResponse>('/api/plot_data', body, { signal })
    })

    const parts = await Promise.all(requests)
    if (!isCurrent()) return                               // superseded by a newer request — discard
    result.value = { ...parts[0], series: parts.flatMap(p => p.series), unevenImages: mergeUnevenImages(parts.map(p => p.unevenImages)),
                     stalePops: mergeStalePops(parts.map(p => p.stalePops)) }
  } catch (e) {
    if (!isCurrent()) return
    error.value = e instanceof Error ? e.message : String(e); result.value = null
  }
}

// raw points per series for the box/strip dots (the Subsample toggle) — a fetch input, unlike the
// other point settings, which only restyle the drawn dots
const maxPoints = computed(() => timeSeries.value ? undefined : maxPointsFor(chartType.value, props.vis ?? DEFAULT_VIS))

// errorMetric is render-only (the bar response carries sd/sem/ci95) → not a fetch trigger.
// matrixCategory is included because for heatmaps the category resolves ASYNC (from obsCols loaded on
// mount) — without it the heatmap's first fetch bails ("pick a category") and never re-runs until the
// user re-picks. (Vue batches multi-source watches, so a user pick that changes groupBy + category
// still fires once.)
// Watch STABLE primitive keys (not the series array by identity — the parent rebuilds it every render,
// which fired spurious refetches). `timeSeries` is included because it selects the aggregation
// (count/bar) but isn't otherwise a fetch input; matrixCategory drives the heatmap category.
// a cluster column is named by the cluster pops → follow every pop edit, not only the targeted token
const fetchToken = computed(() => clusterAwareFetchToken(props.reloadToken ?? 0, props.anyPopChange ?? 0,
  [measure.value, matrixCategory.value, groupBy.value]))
watch([() => ownSeries.value.map(t => `${t.popType}:${t.valueName}${t.pop}`).join('|'), popType,
       measure, chartType, bins, normalize, groupBy, timeSeries, () => props.collapseSeries,
       statUnit, imageAgg, () => props.ui.wholePops, sharedImages, () => perSplit.value.per ? perKey(perSplit.value.per) : '', matrixMode, statsSuffix, zscore, matrixNormalize, tissueEdge, matrixCategory, colsReady,
       () => props.imageUid, () => props.setUid, () => (props.groupAttr ?? []).join(','), () => (props.groupOrder ?? []).join('\u0000'),
       () => (props.imageUids ?? []).join(','), () => props.scope, fetchToken,
       () => !!props.vis?.statsEnabled, () => props.vis?.statsTest ?? 'auto', () => !!props.vis?.statsPaired,
       // the run (interaction matrix / per-image metric) and the metric's population are fetch inputs
       // too — without them a run picked in the header changed nothing until another setting did
       statsSuffix, metricPop, () => props.ui.metricAt, metricCompare, maxPoints, bandWidth, maxDist, edgeWeight,
       eventFlag, phaseView, eventReadout, around, boutPer],
      scheduleFetch)
onMounted(scheduleFetch)

// settings the RENDERER substituted (rotated x labels that wouldn't fit). Not persisted — a readout of
// the current render, like the stats test. Announced rather than done silently: see autoOverride.ts.
const autoOverrides = ref<AutoOverride[]>([])
const overrideText = computed(() => overrideNote(autoOverrides.value))
const overrideTip = computed(() =>
  autoOverrides.value.map(o => overrideTooltip(o, '')).join(' · '))

// Which test the server ACTUALLY ran, and WHY it chose it. With `auto` the choice is resolved
// server-side from the group count, so the picker can show neither — report both up and the shared
// Stats options echo the name under the Test select, with the basis as its tooltip. One object, so a
// host can't thread the name and forget the reason.
// …and which shared settings this plot reacts to, so the rail offers only those (plots/plotControls.ts)
const hasCells = computed(() => superplotOn(result.value?.series ?? [], true))
// the SuperPlot cell layer is on screen: this chart draws it (box/strip) and the toggle is on
const cellsDrawn = computed(() => visControls.value.includes('superplot') && superplotOn(result.value?.series ?? [], vis.value.superplot))
// the auto axis covers most cells, not all: say so, or a cut cloud looks complete
const clipNote = computed(() => (result.value && cellsDrawn.value ? superplotClipNote(superplotCellsCut(result.value, buildOpts.value)) : null))
const visControls = computed(() => visControlsFor({ chartType: chartType.value, trend: timeSeries.value,
  ...(hasCells.value ? { superplot: vis.value.superplot === false ? 'off' as const : 'on' as const } : {}) }))
const readout = computed<PlotReadout>(() =>
  readoutOf(result.value?.comparisons, autoOverrides.value, visControls.value,
    metricPicksPops.value ? (result.value?.pops ?? []) : null))
// QC on the comparison drawn here (cells as replicates, too few images): it undermines the p-values on
// the plot, so it shows on the plot, not only in the options popover (plots/statsInfo.ts).
const statsNote = computed(() => statsNotice(readout.value.stats, !!vis.value?.statsEnabled))
watch(readout, n => emit('readout', n), { immediate: true, deep: true })

const byImage = computed(() => crossImage.value && (props.scope ?? 'per_image') === 'per_image')

/** The header (and the export's name): the heading a Workbench unit carries, else the spec's label. */
const panelTitle = computed(() => { const t = panelHeading(props.ui, props.spec?.label || 'Summary'); return isEvents.value ? eventTitle(t, phaseView.value) : t })
const vis = computed<VisProps>(() => props.vis ?? DEFAULT_VIS)
const hasData = computed(() => {
  const r = result.value
  if (!r) return false
  if (r.chartType === 'elbow') return (r.curves?.length ?? 0) > 0
  if (r.chartType === 'survival') return r.series.some(s => (s.n ?? 0) > 0)
  return r.chartType === 'matrix' ? (r.cells?.length ?? 0) > 0 : r.series.length > 0
})
// An interaction matrix reads a `neighbourStats` run, not the ticked populations, so "no data" means
// the run is missing — name the task that produces it rather than blaming the selection.
const emptyMessage = computed(() => isEdge.value
  ? (runOptions.value.length ? 'No cells with a distance in this run.' : `No ${props.spec.dataSource.edgeRun!.task} run on these images yet.`)
  : isBouts.value
  ? (hasMeasure.value ? boutEmptyText(result.value) : 'No contacts or HMM states on these images yet.')
  : isEvents.value
  ? (colsReady.value ? eventEmptyText(result.value, flagOpts.value.length > 0) : '')
  : imageMetric.value
  ? `No ${imageMetric.value.task} run on these images yet.`
  : runMatrixMode.value === 'interaction'
  ? 'No interaction run yet — run "Interaction matrix" on this image.'
  : runMatrixMode.value === 'proximity'
  ? 'No proximity run yet — run "Proximity profile" on these images.'
  : chartType.value === 'elbow'
    ? 'No HMM fits recorded yet — run "HMM states" at several state counts.'
    : 'No data for the selected populations.')
// Named empty series (see emptySeriesLabels): only meaningful for a measure plot — a population summary
// legitimately reports a zero count, and a matrix has no series.
// Faceting splits the panel into one small multiple per image/series. Past a dozen they are slivers
// and the comparison — the whole reason to facet — stops working. Say so; never refuse to draw it
// (the threshold is a guess about someone else's screen).
const facetNote = computed(() => {
  const r = result.value
  if (!r || facetMode(buildOpts.value) === 'none') return null
  const panels = new Set(facetMode(buildOpts.value) === 'image'
    ? r.series.map(s => s.uID ?? '') : r.series.map(s => `${s.value_name}${s.pop}${s.group ?? ''}`)).size
  const load = facetLoad(panels)
  return load.heavy
    ? { text: `${load.n} panels`, tip: `Faceting into ${load.n} small multiples — each is narrow. Select fewer images, or facet by series.` }
    : null
})
// state signature over an HMM run: which measures drove the states, and how well the run fit
const fitNote = computed(() => (result.value?.chartType === 'matrix' ? hmmFitNote(result.value.fit, result.value.fitMixed) : null))

// a track run's share rows show what it clustered on; a gate edited since leaves the clusters out of date
const sharesNote = computed(() => (result.value?.popFractionsChanged
  ? { text: 'Gates changed since this run', tip: 'Shares show the values clustered on. Re-run clustering to update' } : null))

// composition per mm² of region: the outlines every image has, and why there is no density (if not)
const tissueEdgeOptions = computed(() => [...new Set([tissueEdge.value, ...(result.value?.tissueEdges ?? [])])])
const densityNote = computed(() => regionDensityNote(result.value?.densityProblems))

// images left out: their run of this name measured something else (any per-image metric, the proximity
// matrix), or they have no run of it (edge profile)
const skippedNote = computed(() => {
  const n = result.value?.nSkipped ?? 0
  return n > 0 ? { text: `${n} image${n === 1 ? '' : 's'} left out`,
                   tip: isEdge.value ? 'No edge run of this name on them'
                     : isBouts.value ? 'This measure is not on them'
                     : isEvents.value ? 'This contact or measure is not on them'
                     : 'Their run of this name was set up differently (structure, populations, bands or null)' } : null
})

// a stratified null ("Keep position along"): the p-values answer a narrower question than the plain
// shuffle, so the plot says which one it shows
const nullNote = computed(() => {
  const t = result.value?.nullNote ?? ''
  return t ? { text: t, tip: `${t}: chance is judged among cells at the same place on this measure` } : null
})

const emptyNote = computed(() => {
  const r = result.value
  if (!r || !hasMeasure.value || r.chartType === 'matrix') return ''
  const names = emptySeriesLabels(r, isTrackFamily(popType.value))
  return names.length && names.length < r.series.length ? `No values: ${names.join(', ')}` : ''
})

// the build options handed to PlotChart (which lazy-loads Plot and renders). Render-only inputs
// (chart type, error metric, vis props) recompute here without a refetch.
// Linked-brushing subscribe side (LINKED_BRUSHING_PLAN.md Option B, read). When the response
// carries `pointIdKind` (a per-point identity — boxplot jitter today) AND a matching-scope
// selection is active in the shared bag, hand the id set to the renderer so non-selected dots
// dim. Idle bag → undefined → no dimming (base opacity throughout).
const pointBrushScope = computed<'tracks' | 'cells' | null>(() => {
  const kind = (result.value as { pointIdKind?: 'track' | 'cell' } | null)?.pointIdKind
  return kind === 'track' ? 'tracks' : kind === 'cell' ? 'cells' : null
})
// Two shapes flow to the renderer depending on what the producer knew about source provenance:
//   • `Map<sourceKey, Set<number>>` when the producer set `perSource` (a brush that swept
//     per-(uid, vn, pop) groups). Renderer matches on `linkedSourceKey(uid, vn, pop) + id`
//     with a fallback to `linkedSourceKey(uid, vn) + id` — so a plot brush (specific) and a
//     Show / MCP writer (generic) both land on the right dots without either bleeding
//     across sibling populations.
//   • `Set<number>` when the producer only knew ids (legacy). Renderer falls back to a flat
//     id match — same behaviour as before this store carried perSource.
const pointBrushActive = computed<Set<number> | Map<string, Set<number>> | undefined>(() => {
  const scope = pointBrushScope.value
  if (!scope) return undefined
  const b = linkedBrushStore.bag
  if (!b || b.scope !== scope || !b.ids.length) return undefined
  if (b.perSource && Object.keys(b.perSource).length) {
    return new Map(Object.entries(b.perSource).map(([k, ids]) => [k, new Set(ids)]))
  }
  return new Set(b.ids)
})

const eventBuildOpts = computed<Partial<BuildOpts>>(() => {
  const r = result.value
  if (!isEvents.value || !r) return {}
  // what was drawn, from the reply: the controls may already ask for something else
  const diff = r.eventReadout === 'difference'
  return { zeroLine: diff, ...(diff ? { logScale: false } : {}),
           labY: vis.value.labY || eventAxisLabel(r.measure ?? '', measureLabel(r.measure ?? ''), r.eventReadout ?? 'value', r.eventView ?? 'before') }
})
const buildOpts = computed<BuildOpts>(() => ({
  chartType: chartType.value, byImage: byImage.value, normalize: normalize.value,
  trackFamily: isTrackFamily(popType.value),
  errorMetric: errorMetric.value, colorOf: props.seriesColor,
  nonNegative: result.value?.eventReadout !== 'difference',   // the measures plotted here are non-negative
  trend: timeSeries.value, smooth: smooth.value, interval: interval.value,
  timeScale: timeSeries.value ? (timeScale.value ?? undefined) : undefined,
  ...vis.value,                    // logScale, legend, pointSize, pointOpacity, statsShowNs, statsUseStars
  heatmapScale: zscore.value ? 'zscore' : 'minmax', heatmapValues: heatmapValues.value,
  elbowMetric: elbowMetric.value,
  waveValue: waveValue.value,
  ...eventBuildOpts.value,
  brushActiveIds: pointBrushActive.value ?? null,
  // For single-image panels the server strips per-series uID (by_image=false), so the plot's
  // per-dot pointUid ends up "" and the (uid, vn) source key collapses to `|vn`. The panel
  // knows its imageUid — hand it down so pts rows stamp the right uid and the brush's
  // perSource key matches on the render side. Null for cross-image pooled panels (they need
  // per-dot uids from the server, tracked separately).
  defaultImageUid: props.imageUid ?? null,
}))

// ── export: the shown DATA as CSV, or the rendered chart as PNG / SVG (like the R version) ──
function downloadBlob(name: string, blob: Blob) {
  const url = URL.createObjectURL(blob)
  const a = document.createElement('a'); a.href = url; a.download = name; a.click()
  URL.revokeObjectURL(url)
}
// true while an export (raw-CSV fetch or image render) is in flight — drives the export control's
// busy state so a slower raw-datapoint pull gives the user feedback instead of a dead-looking menu.
const exporting = ref(false)
function exportAs(kind: string): Promise<unknown> | undefined {
  // the board's axis descriptor (`csvName`: measure, sub-axis, held band), so both downloads name alike
  const stem = `${props.spec.id}_${csvName() || measure.value}`.replace(/[^\w.-]+/g, '_')
  if (kind === 'csv') {
    exporting.value = true
    return fetchRawCsv().then(csv => {
      // When stats are also computed for this plot, deliver BOTH files as one `{stem}.zip`
      // (raw + `.stats.csv` sibling) — a single download, cleanly named. When there's no
      // stats sidecar, deliver a plain `.csv`. See STATS_ANNOTATIONS_PLAN.md → D7.
      const statsCsv = result.value ? plotStatsToCsv(result.value) : ''
      if (csv && statsCsv) {
        downloadBlob(`${stem}.zip`, zipTextFiles([
          { name: `${stem}.csv`, text: csv },
          { name: `${stem}.stats.csv`, text: statsCsv },
        ]))
      } else if (csv) {
        downloadBlob(`${stem}.csv`, new Blob([csv], { type: 'text/csv' }))
      } else if (statsCsv) {
        downloadBlob(`${stem}.stats.csv`, new Blob([statsCsv], { type: 'text/csv' }))
      }
    }).finally(() => { exporting.value = false })
  } else if (kind === 'png' || kind === 'svg') {
    exporting.value = true
    return plotRef.value?.toImageURL(kind, exportCaption.value).then(url => {
      if (!url) return
      const a = document.createElement('a'); a.href = url; a.download = `${stem}.${kind}`; a.click()
    }).finally(() => { exporting.value = false })
  }
}
// The /api/plot_data body for a per-image metric — shared by the render fetch and the CSV export
function imageMetricBody(source: string, raw = false): Record<string, unknown> {
  const body: Record<string, unknown> = {
    projectUid: props.projectUid,
    chartType: backendChart(chartType.value).chartType, imageMetric: source, measure: measure.value,
    ...(statsSuffix.value ? { suffix: statsSuffix.value } : {}),
    // the picked populations, in the run's own key (`<value_name><path>`); else '' until the first
    // response names the run's populations — the server then plots them all
    ...(metricPicksPops.value ? { pops: ownSeries.value.map(t => `${t.valueName}${t.pop}`) }
      : metricSelectionBody(metricLayout.value, metricUi.value)),
    ...groupAttrBody(),
    ...statsBody(),
    ...(raw ? { raw: true } : {}),
  }
  applyImageSelector(body)
  return body
}

// The raw per-datapoint rows behind this plot, fetched on demand for the CSV export so the data can be
// re-plotted elsewhere (Prism etc). This is NOT the render path: it asks the backend for ALL points
// (identity — uID/label/track_id/value_name/pop — + the groupBy level + the measure value), a one-off
// export cost rather than a per-render one. Mirrors fetchData's per-popType request grouping. Heatmaps
// have no per-datapoint form, so they export their aggregated grid as before.
async function fetchRawCsv(): Promise<string | null> {
  // a per-image metric has no population series: one request, one row per image
  if (imageMetric.value) {
    return plotDataToCsv(await postJson<PlotDataResponse>('/api/plot_data', imageMetricBody(imageMetric.value.source, true)), csvMeta())
  }
  // a precomputed readout (interaction matrix, HMM state count) has no series — export what it drew
  if (!isPrecomputed.value && !ownSeries.value.length) return null
  if (!crossImage.value && !props.imageUid) return null
  if (chartType.value === 'heatmap' || chartType.value === 'elbow' || chartType.value === 'wave' || isEdge.value || isBouts.value)
    return result.value ? plotDataToCsv(result.value, csvMeta()) : null
  if (isEvents.value)
    return eventFlag.value ? plotDataToCsv(await postJson<PlotDataResponse>('/api/plot_data', eventsBody(true)), csvMeta()) : null
  const byType = new Map<string, SeriesTarget[]>()
  for (const t of perSplit.value.plotted) (byType.get(t.popType) ?? byType.set(t.popType, []).get(t.popType)!).push(t)
  const requests = [...byType.entries()].map(async ([pt, targets]) => {
    const body: Record<string, unknown> = {
      projectUid: props.projectUid,
      popType: pt, granularity: granularity.value,
      chartType: backendChart(chartType.value).chartType, raw: true,
      ...(chartType.value === 'count' || !hasMeasure.value ? {} : { measure: measure.value }),
      series: targets.map(t => ({ valueName: t.valueName, pop: t.pop })),
      normalize: normalize.value,
      ...(groupBy.value ? { groupBy: groupBy.value } : {}),
      ...statUnitBody(), ...wholePopsBody(),
      ...perBody(),
      ...(composition.value ? { composition: true } : {}),
      ...(props.collapseSeries ? { collapseSeries: true } : {}),
      ...groupAttrBody(),
    }
    applyImageSelector(body)
    return await postJson<PlotDataResponse>('/api/plot_data', body)
  })
  const parts = await Promise.all(requests)
  return plotDataToCsv({ ...parts[0], rows: parts.flatMap(p => p.rows ?? []) }, csvMeta())
}
// each row's image name + attributes ride along unless the user switched that off (settings.csvIncludeAttrs)
function csvMeta(): CsvImageMeta | undefined {
  if (!settings.csvIncludeAttrs) return undefined
  return { lookup: uid => projectStore.imageByUid(uid), defaultUid: crossImage.value ? null : props.imageUid }
}
// raw per-datapoint CSV string — for the board zip export and the PDF attachment (data → Prism)
function getCsv(): Promise<string | null> { return fetchRawCsv() }
// stats CSV string (or null/empty when no `comparisons` on the current result). Used by the board
// zip export to add a sibling `{plot}.stats.csv` alongside `{plot}.csv`. See STATS_ANNOTATIONS_PLAN
// D7. Sync — reads what's already in memory, no extra request needed.
function getStatsCsv(): string { return result.value ? plotStatsToCsv(result.value) : '' }
// a filename hint describing which measure(s)/axes this plot shows — appended to the board CSV export
// filename so two same-type plots (e.g. two "Track measures" boxplots) are distinguishable by their
// axis, not just "Board_1_Track_measures". Mirrors the single-panel export stem (`spec.id_measure`):
// the measure is the plotted axis; a groupBy adds a sub-axis. '' for a measure-less population summary.
// gate the by_{groupBy} suffix on whether the split ACTUALLY happened: a cell-level groupBy on a
// track-level measure is echoed but not applied (series come back group=''), so the plot — and thus
// the filename — is by population. Heatmaps (matrix) always apply their category, so keep it there.
function csvName(): string {
  const r = result.value
  const applied = !!r && (r.chartType === 'matrix' || seriesAreGrouped(r.series))
  return plotAxisSuffix(measure.value, applied ? groupBy.value : '', hasMeasure.value, r?.at)
}
// a plot-only, LIGHT-theme PNG for the PDF export (no panel chrome; dark theme is on-screen only)
async function exportImage(): Promise<string | null> { return (await plotRef.value?.toImageURL('png', exportCaption.value)) ?? null }
// full vector <svg> string for the board→SVG export (docs/ANALYSIS.md). PlotChart.toImageURL('svg')
// returns an SVG DATA URL; decode its payload back to the raw markup so the board can nest it.
async function exportSvg(): Promise<string | null> {
  const url = await plotRef.value?.toImageURL('svg', exportCaption.value)
  if (!url) return null
  const i = url.indexOf(','); return i < 0 ? null : decodeURIComponent(url.slice(i + 1))
}
// `isBusy` is read by the board EXPORT before it captures: capturing a panel mid-fetch put a blank
// or half-drawn plot into the finished PDF, silently. See utils/awaitIdle.ts.
// Point-out Frame — the padded axis rect from PlotChart. A 0..1 against the panel body would land
// on the axis-label / legend gutter; SummaryPanel is Observable Plot rendered edge-to-edge inside
// `.sp-body`, so we honour `scale('x')/'y')` the same way ClusterHeatmapPanel does.
const summaryFrame: Frame = rectFrame(() => plotRef.value?.axisRect?.() ?? null)
// The facts a figure legend states (`utils/panelLegend.ts`), from what the panel draws now; null before
// the first draw. The test is the one drawn — none when stats are off or the plot cannot compare.
function legendFacts(): SummaryLegendFacts | null {
  const r = result.value
  if (!r) return null
  return {
    plot: props.spec.label, title: vis.value.title || undefined,
    measure: measure.value && props.spec.dataSource.measureLabels?.[measure.value] ? measureLabel(measure.value) : (measure.value || props.spec.label),
    chart: chartType.value,
    series: r.series.map(s => ({ pop: s.pop, uID: s.uID, n: s.n ?? s.points?.length ?? 0 })),
    pointKind: r.pointIdKind, tracks: r.granularity === 'track' || isTrackFamily(popType.value), statUnit: canStatUnit.value ? statUnit.value : 'individual', imageAgg: imageAgg.value,
    unitNoun: unitNoun.value, test: vis.value.statsEnabled ? (r.comparisons?.methodNote ?? '') : '', whole: whole.value, leftOut: leftOut.value, stale: r.stalePops, bouts: boutLine.value || undefined,
    ...(boutLine.value && r.boutPer === 'partner' ? { partners: partnerLeftOut(r) } : {}),
    ...(isEvents.value && hasData.value ? { events: { note: eventNote(r), view: r.eventView, difference: r.eventReadout === 'difference' } } : {}),
  }
}
defineExpose({ getCsv, getStatsCsv, csvName, exportImage, exportSvg, legendFacts,
               isBusy: () => loading.value, getFrame: (): Frame => summaryFrame })

// Register this panel as PNG-exportable so the canvas Share compositor can request its plot
// bitmap by panelId. Reuses the same `exportImage` the PDF export uses (plot-only, light theme).
// Only registers when a persistKey is present — a bare/inline panel without one has no id the
// selection overlay can address.
// what MCP set_plot_view may change: the panel's own chart controls, with their values — built per ask,
// since a measure can appear once the data has one
const plotSettings = (): PlotSettings => ({
  chartType: setting(chartType, () => [...props.spec.chartTypes]),
  ...(hasMeasure.value ? { measure: setting(measure, () => [...measureOpts.value]) } : {}),
  ...(showPopTypePicker.value ? { popType: setting(popType, () => popTypeOpts.value.map(o => o.popType)) } : {}),
  statUnit: setting(statUnit, () => levels.value.map(l => l.value)),
  imageAgg: setting(imageAgg, () => (sumOffered.value ? ['mean', 'median', 'sum'] : ['mean', 'median'])),
  ...(designAttrsOf(statUnit.value).length ? { sharedImages: setting(sharedImages) } : {}),
  errorMetric: setting(errorMetric, () => ['sd', 'sem', 'ci95']),
  normalize: setting(normalize),
  bins: setting(bins),
  ...(isEvents.value ? { contact: setting(eventFlag, () => [...flagOpts.value]), phase: setting(phaseView, () => viewOpts.value.map(v => v.value)),
                         readout: setting(eventReadout, () => ['value', 'difference']), aroundMinutes: setting(around) } : {}),
  ...(boutPerOpts.value.length ? { boutPer: setting(boutPer, () => boutPerOpts.value.filter(o => !o.disabled).map(o => o.value)) } : {}),
  // the plot's populations as "valueName/pop" (get_populations' names), written as this plot's
  // family, as the picker would tag them
  ...(props.ownPops ? { pops: { multi: true, get: () => props.series.map(t => `${t.valueName}${t.pop}`),
                                set: (v: unknown) => emit('set-pops', popNamesToTkeys(v as string[], popType.value)) } } : {}),
})
if (props.persistKey) {
  usePanelExport(() => props.persistKey ?? '', () => exportImage(), { settings: plotSettings,
    // the canvas figure export (useCanvasFigureExport): the same vector + data the board's slots give
    svg: exportSvg, csv: getCsv, name: () => [panelTitle.value, csvName()].filter(Boolean).join('_') })
}

// BIDIR PR #8 — register the panel so Claude's `list_open_plots` can discover it. Family stays
// `'summary'` (the same string mark_plot's frontend consumer already filters on at :727); title
// is `panelTitle`, the same one CanvasPanel renders in the panel header. Route pulled
// from vue-router so a panel on `/gating` reads differently from one on `/analysis`, even though
// both use SummaryPanel. Left as a SECOND registration next to the existing `usePanelExport`
// call above — the export path already works; folding both into `useVisualPanel` would touch a
// working plot for no user-visible gain (see BIDIR PR #8 spec, decision 3).
const _route = useRoute()
// the numbers this panel is drawing, as text — what Kiwi reads when the plot is attached
const plotSummary = computed(() => result.value
  ? plotSummaryText(result.value, uid => projectStore.imageByUid(uid)?.name ?? uid, unitNoun.value) : '')
useVisualPanel(
  () => props.persistKey ?? '',
  () => ({
    family: 'summary',
    title: panelTitle.value,
    route: _route.path,
    // BIDIR PR #8 addendum — panel-specific discriminators so Claude can pick the right one when
    // several summary panels share the same title (e.g. four "Track measures" boxes differing only
    // by measure). Sourced from the same computed refs the header controls read, so the content
    // bag always matches what the panel is showing right now.
    content: {
      chartType: chartType.value,
      measure: measure.value || undefined,
      popType: popType.value,
      statsEnabled: !!vis.value?.statsEnabled,
      // Axis meta (BIDIR PR #8 extension) — the display name for the measure axis and the
      // population axis label. `xLabel` is omitted on heatmaps: those axes are features/category,
      // not populations. `yScale` reports the log-scale toggle state (vis.logScale) — a numeric
      // axis knob on this panel.
      ...(measure.value ? { yLabel: measureLabel(measure.value) } : {}),
      ...(chartType.value !== 'heatmap' ? { xLabel: 'populations' } : {}),
      yScale: vis.value?.logScale ? 'log' : 'linear',
      // WHAT is plotted — the series and the images — so an assistant handed this plot (Kiwi's
      // "Add to Kiwi") reads its scope here instead of guessing from the board. `imageUids` empty
      // with a `setUid` means the whole set.
      series: props.series.map(s => `${s.valueName}${s.pop}`),
      ...(groupBy.value ? { groupBy: groupBy.value } : {}),
      ...(props.setUid ? { setUid: props.setUid, imageUids: props.imageUids ?? [], statUnit: statUnit.value,
                           ...(designAttrsOf(statUnit.value).length ? { replicateAttrs: designAttrsOf(statUnit.value) } : {}) }
                       : props.imageUid ? { imageUid: props.imageUid } : {}),
    },
    summary: plotSummary.value,
  }),
)

// BIDIR PR #4b point-out consumer. Marks addressed at this panel (`family='summary'`,
// `plotId=persistKey`). Position calc reads `axisRect()` in client space, subtracts the body's
// own client-space origin → local px inside `.sp-body`. Reactive on resize via a tick counter.
const viewer = useViewerStore()
const summaryBodyEl = useTemplateRef<HTMLElement>('summaryBodyEl')
const summaryMarks = computed(() => {
  const pid = props.persistKey
  if (!pid) return []
  return viewer.plotMarks.filter(m => m.family === 'summary' && m.plotId === pid && !m.cell)
})
// Reactivity trigger for the marker positions on a panel resize — same shape as ClusterHeatmapPanel.
// `usePlotResize` on `summaryBodyEl` with a tick-bumper "render" cannot self-loop.
const summaryResizeTick = ref(0)
usePlotResize(summaryBodyEl, () => { summaryResizeTick.value += 1 })
function summaryMarkStyle(m: { u: number; v: number }): Record<string, string> | null {
  void summaryResizeTick.value
  const axis = plotRef.value?.axisRect?.()
  const bodyRect = summaryBodyEl.value?.getBoundingClientRect()
  if (!axis || !bodyRect || axis.width <= 0 || axis.height <= 0) return null
  const left = (axis.left - bodyRect.left) + m.u * axis.width
  const top  = (axis.top  - bodyRect.top)  + m.v * axis.height
  return { left: `${left}px`, top: `${top}px` }
}

// BIDIR PR #4b residual (Decision 19) — SummaryPanel renders aggregated data (boxplot / violin /
// bar / heatmap / matrix …), so individual tracks/cells don't have their own visible glyph to
// ring. Chip in the top-right corner announces "Claude marked N tracks/cells" when the bag is
// origin=claude AND the highlighted image is included in this panel's scope. `granularity`
// selects the bag: track-grained plots subscribe to trackHighlight, cell-grained to pickHighlight.
// Strip / beeswarm chart type (the one per-point-glyph case) is a follow-up: raw refetch overlay
// on top of the chip.
const claudeChip = computed<{ count: number; kind: 'tracks' | 'cells' } | null>(() => {
  const isTrack = granularity.value === 'track'
  const bag = isTrack ? viewer.trackHighlight : viewer.pickHighlight
  if (!bag || bag.origin !== 'claude') return null
  const ids: number[] = isTrack
    ? (bag as { trackIds: number[] }).trackIds
    : (bag as { labels: number[] }).labels
  if (!ids?.length) return null
  const uids = crossImage.value ? (props.imageUids ?? []) : (props.imageUid ? [props.imageUid] : [])
  if (!uids.includes(bag.imageUid)) return null
  return { count: ids.length, kind: isTrack ? 'tracks' : 'cells' }
})

// ── Linked brushing (LINKED_BRUSHING_PLAN.md P3 — category-source, CELL SCOPE) ─────────
// Categorical frequency-family charts (`frequency` / `stacked` / `stacked100`) aggregate per
// (cell, timepoint). A chip strip below the plot lets the user click a category; the endpoint
// resolves the matching per-cell LABEL ids (not track_ids — a track has cells in many states
// over its lifetime, so "at least one cell in state X" is not a track identity). The label ids
// drop into the shared linkedSelection store at `scope: 'cells'` and are mirrored into
// `PickHighlight` so the viewer's per-label pick outline lights up. Toggle-off by re-clicking
// the same chip (ChipSelect's `allow-empty` contract).
//
// MVP scope:
//  - Only categorical frequency-family charts on cell-level pops.
//  - One pop at a time: the FIRST series' (valueName, pop) is what the endpoint queries.
//  - Single-image target: label ids are per-image, so a cross-image plot picks ONE image
//    (open viewer image if in scope, else the panel's own imageUid, else the first).
//  - Does NOT collapse per-cell observations to tracks — that jump is the "murky line" the
//    revised plan refuses to cross. Track-scope Option A stays parked, safe only where the plot
//    glyph IS a track identity (e.g. dominant-state-per-track bar).
// linkedBrushStore is declared at the top of the setup block (needed by buildOpts).
const linkedBrushSub     = useLinkedSelectionSubscriber('cells')
// Source id — stable across chip clicks so this panel replaces its OWN selection rather than
// stacking. Falls back to a synthetic id when the panel has no persistKey (inline / preview).
const linkedBrushSourceId = computed(() => props.persistKey || `sp:${props.spec.id}:${props.index}`)
const linkedBrushSource   = useLinkedSelectionSource(linkedBrushSourceId.value, 'cells')

// Only offer the chip strip when the current chart is categorical-frequency AND we have a
// non-empty category list from the response AND at least one series (so we know which pop to
// query). Keep it strict — misleading affordances on charts that can't produce a valid
// selection are worse than none.
const linkedBrushCategories = computed<string[]>(() => {
  if (!['frequency', 'stacked', 'stacked100'].includes(chartType.value)) return []
  const r = result.value
  if (!r || r.measureType !== 'categorical') return []
  const cats = (r as { categories?: string[] }).categories
  if (!cats?.length) return []
  if (!ownSeries.value.length) return []
  if (!measure.value) return []
  return cats
})

const linkedBrushImageUids = computed<string[]>(() =>
  crossImage.value ? (props.imageUids ?? []) : (props.imageUid ? [props.imageUid] : []))

// The active category on THIS panel — undefined when the bag was set by a different source, or
// is empty. Used to render the pressed-state chip and to implement toggle-off.
const linkedBrushActiveCategory = ref<string | null>(null)
const linkedBrushBusy = ref(false)

// Target image for the query + mirror. `PickHighlight` is per-(image, vn), and label ids are
// per-image, so this picks ONE image up-front: the currently-open viewer image if it's in the
// panel's scope, else the panel's own imageUid, else the first of the cross-image set.
function linkedBrushTargetImage(): string | null {
  const uids = linkedBrushImageUids.value
  const openUid = projectStore.openImageUid
  if (openUid && uids.includes(openUid)) return openUid
  return props.imageUid || uids[0] || null
}

// Mirror the linkedSelection bag into the shipped PickHighlight bag so the viewer's per-label
// pick outline lights up (correction cockpit + cell-card halos are already subscribed). A cleared
// bag takes the outline with it (`selectionMirror.ts`). `focusId: 0` = a bulk pick with no
// distinguished label.
function mirrorPickHighlight(ids: number[]) {
  const s0 = ownSeries.value[0]
  const targetUid = linkedBrushTargetImage()
  if (!s0 || !targetUid || !ids.length) return
  viewer.setPickHighlight({ imageUid: targetUid, valueName: s0.valueName, labels: [...ids], focusId: 0, origin: 'user' })
}

// ChipSelect's `allowEmpty` (single-select variant) emits '' when the user re-clicks the active
// chip — same toggle-off semantics we want for "clear my selection". Any string ⇒ fetch; empty ⇒
// clear.
function onLinkedBrushCategoryChange(v: string | string[]) {
  const cat = Array.isArray(v) ? (v[0] ?? '') : v
  if (!cat) {
    linkedBrushSource.clear()
    linkedBrushActiveCategory.value = null
    return
  }
  void onLinkedBrushCategory(cat)
}

async function onLinkedBrushCategory(cat: string) {
  const targetUid = linkedBrushTargetImage()
  if (!targetUid || !measure.value || linkedBrushBusy.value) return
  const s0 = ownSeries.value[0]
  if (!s0) return
  // a NAMED cluster category ("Directed") pools raw IDs; the cells carry the codes. Resolve the chip
  // against the TARGET image's own names: its IDs for a name, and nothing for a raw ID that image
  // names otherwise (its tracks are counted under the name, not under the number).
  const at = result.value?.categoryMembers
  const mem = at?.[`${targetUid}|${s0.valueName}`] ?? at?.[`|${s0.valueName}`]
  const cats = mem?.[cat] ?? (mem && Object.values(mem).some(ids => ids.includes(cat)) ? [] : [cat])
  if (!cats.length) { linkedBrushSource.clear(); linkedBrushActiveCategory.value = null; return }
  linkedBrushBusy.value = true
  try {
    // a failure lands in the catch below (the busy flag clears in `finally`)
    const body = await postJson<{ labelIds?: number[] } | null>('/api/labels/by_category', {
      projectUid: props.projectUid,
      imageUid: targetUid,
      valueName: s0.valueName,
      pop: s0.pop,
      popType: s0.popType,
      measure: measure.value,
      category: cat,
      categories: cats,
    })
    const ids = body?.labelIds ?? []
    linkedBrushSource.set(ids, { [linkedSourceKey(targetUid, s0.valueName)]: ids })
    mirrorPickHighlight(ids)
    linkedBrushActiveCategory.value = ids.length ? cat : null
  } catch {
    // Network failure or aborted request — silent for the prototype; a real UX would surface it.
  } finally {
    linkedBrushBusy.value = false
  }
}

// If the bag is cleared elsewhere (Escape / follow-up "Clear selection" button), our local
// active-category tracking must fall back to null so the pressed-chip visual clears too.
// Local pressed-chip fallback: fire when the bag is empty (Escape / Clear) OR when a different
// panel became the source (its click overwrote our selection). Reading `sourcePlotId` off the bag
// keeps the O(1) reactivity cheap.
watch(
  () => ({ empty: linkedBrushStore.isEmpty, src: linkedBrushStore.bag?.sourcePlotId ?? null }),
  ({ empty, src }) => {
    if (empty || (src && src !== linkedBrushSourceId.value)) linkedBrushActiveCategory.value = null
  },
  { deep: false },
)

// Count of cells (labels) in the active bag (scope-gated to 'cells'). Rendered as a `badge` on
// the active chip only — same convention as ChipSelect's `ChipOption.badge`.
const linkedBrushBadgeCount = computed(() => linkedBrushSub.activeIds.value.size)

// ChipOption[] fed to the canonical <ChipSelect>. Badge is attached only to the active option so
// the user reads "N selected" against the chip that produced them, not against every neighbour.
const linkedBrushChipOptions = computed<ChipOption[]>(() =>
  linkedBrushCategories.value.map(cat => {
    const active = linkedBrushActiveCategory.value === cat
    return {
      value: cat,
      label: cat,
      tip: `Select tracks with ${measure.value} = ${cat}`,
      ...(active && linkedBrushBadgeCount.value > 0 ? { badge: linkedBrushBadgeCount.value } : {}),
    }
  }))

const dotSelection = useDotSelection(() => linkedBrushSourceId.value)
const onPlotPointClick = ({ kind, additive, ...dot }: BrushDot & { kind: 'track' | 'cell'; additive: boolean }) =>
  dotSelection.click(kind, dot, additive)
const onPlotPointBrush = (p: { kind: 'track' | 'cell'; sources: BrushSource[] }) => dotSelection.drag(p.kind, p.sources)
</script>

<template>
  <CanvasPanel :index="index" :active="active" :arrange="arrange" :title="panelTitle" :claude="claudeProposal(ui?.createdBy)"
               :persist-key="persistKey" :docked="docked"
               @activate="emit('activate', $event)" @remove="emit('remove')">
    <template #actions>
      <!-- which population family this plot shows; only when the spec offers a choice. The population
           manager follows it, so this is the single control for "which pops am I looking at". -->
      <!-- which run this precomputed plot shows (interaction matrix / per-image metric); options come
           from the response -->
      <select v-if="(isRunMatrix || imageMetric || isEdge) && runOptions.length > 1" v-model="statsSuffix" class="sp-poptype"
              v-tooltip.bottom="'Which run to show'">
        <option v-for="s in runOptions" :key="s" :value="s">{{ s }}</option>
      </select>
      <select v-if="metricLayout === 'one' && metricPopOptions.length > 1" v-model="metricPop" class="sp-poptype"
              v-tooltip.bottom="'Population from the run'">
        <option v-for="o in metricPopOptions" :key="o" :value="o">{{ o }}</option>
      </select>
      <template v-if="metricLayout === 'slice' && imageMetric">
        <select v-model="metricCompare" class="sp-poptype" v-tooltip.bottom="'What to compare on x'">
          <option v-for="o in compareOptions(imageMetric)" :key="o.value" :value="o.value">{{ o.label }}</option>
        </select>
        <select v-if="metricAtOptions.length > 1" v-model="metricAtSel" class="sp-poptype"
                v-tooltip.bottom="atTooltip(imageMetric, metricCompare)">
          <option v-for="o in metricAtOptions" :key="o" :value="o">{{ o }}</option>
        </select>
      </template>
      <select v-if="showPopTypePicker && !isPrecomputed" v-model="popType" class="sp-poptype"
              v-tooltip.bottom="'Population type'">
        <option v-for="o in popTypeOpts" :key="o.popType" :value="o.popType">{{ popTypeLabel(o) }}</option>
      </select>
      <!-- primary: what to plot + how (the single-measure picker is irrelevant for the matrix grid and
           for a row count) -->
      <SearchSelect v-if="chartType !== 'heatmap' && chartType !== 'count' && hasMeasure && measurePicks"
                    v-model="measure" :groups="measurePicks" class="sp-measure" aria-label="Measure to plot"
                    v-tooltip.bottom="'Measure to plot'" />
      <select v-else-if="chartType !== 'heatmap' && chartType !== 'count' && hasMeasure" v-model="measure" class="sp-measure" v-tooltip.bottom="'Measure to plot'">
        <option v-if="goneMeasure" disabled :value="goneMeasure">{{ measureLabel(goneMeasure) }} (gone)</option>
        <option v-for="m in measureOpts" :key="m" :value="m">{{ measureLabel(m) }}</option>
      </select>
      <select v-if="flagOpts.length > 1" v-model="eventFlag" class="sp-poptype" v-tooltip.bottom="'Which contact'">
        <option v-if="goneFlag" disabled :value="goneFlag">{{ cellMeasureLabel(goneFlag) }} (gone)</option>
        <option v-for="f in flagOpts" :key="f" :value="f">{{ cellMeasureLabel(f) }}</option>
      </select>
      <select v-if="isEvents" v-model="phaseView" class="sp-poptype" aria-label="Phase"
              v-tooltip.bottom="'All phases: only contacts that have them all'">
        <option v-for="v in viewOpts" :key="v.value" :value="v.value">{{ v.label }}</option>
      </select>
      <select v-if="boutPerOpts.length" v-model="boutPer" class="sp-poptype" aria-label="One bout is"
              v-tooltip.bottom="'One bout is a contact, or the time with one partner'">
        <option v-for="o in boutPerOpts" :key="o.value" :value="o.value" :disabled="o.disabled">{{ o.label }}</option>
      </select>
      <select v-if="validCharts.length > 1" v-model="chartType" class="sp-chart"
              v-tooltip.bottom="'Chart type'">
        <option v-for="c in validCharts" :key="c" :value="c">{{ chartLabel(c) }}</option>
      </select>

      <!-- secondary options (split-by + chart-specific) tucked into a popover to keep the bar tidy -->
      <div v-if="hasOpts" class="sp-pop-wrap">
        <button ref="optsBtn" class="sp-iconbtn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" type="button" :class="{ 'cc-btn-on': optsOpen }" @click.stop="optsOpen = !optsOpen"
                v-tooltip.bottom="'Plot options'">
          <i class="pi pi-sliders-h" />
        </button>
        <TeleportPopover v-model="optsOpen" :anchor="optsBtn" placement="bottom-end">
        <div class="sp-pop" @click.stop>
          <!-- generic split-by (sub-axis) for the per-series charts; the heatmap uses Category below -->
          <label v-if="chartType !== 'heatmap' && !composition && groupByOpts.length" class="sp-pop-row cc-muted"
                 v-tooltip.top="'Split the measure by a categorical column (e.g. HMM state)'">
            <span>Split by</span>
            <select v-model="groupBy">
              <option value="">none</option>
              <option v-if="goneGroupBy" disabled :value="goneGroupBy">{{ groupByLabel(goneGroupBy) }} (gone)</option>
              <option v-for="g in groupByOpts" :key="g" :value="g">{{ groupByLabel(g) }}</option>
            </select>
          </label>
          <!-- statistical unit: each cell/track, or one point per image (its mean) — "each dot an image" -->
          <label v-if="canStatUnit" class="sp-pop-row cc-muted"
                 v-tooltip.top="'Each point; the test runs on these'">
            <span>Datapoint</span>
            <select v-model="statUnitPick">
              <option value="">canvas ({{ levelOf(canvasUnit).label }})</option>
              <option v-for="l in levels" :key="l.value" :value="l.value">{{ l.label }}</option>
            </select>
          </label>
          <label v-if="canStatUnit && statUnit !== 'individual' && !isBouts" class="sp-pop-row cc-muted"
                 v-tooltip.top="`How to collapse each ${unitNoun.one} to one point`">
            <span>Per {{ unitNoun.one }}</span>
            <select v-model="imageAgg">
              <option value="mean">mean</option>
              <option value="median">median</option>
              <option v-if="sumOffered" value="sum">total</option>
            </select>
          </label>
          <div v-if="canStatUnit && (uneven || (sharedImages && imageAgg !== 'sum'))" class="sp-pop-row cc-muted"
               v-tooltip.top="`Leave out images that lack a population${groupBy ? ' or category' : ''} their ${unitNoun.one} has elsewhere`">
            <span>Shared images only</span>
            <CcToggle aria-label="Shared images only" v-model="sharedImages" />
          </div>
          <label v-if="perOffered" class="sp-pop-row cc-muted"
                 v-tooltip.top="'Divide by this population\'s count in each image'">
            <span>Per</span>
            <select v-model="perPop">
              <option value="">none</option>
              <option v-for="t in ownSeries" :key="perKey(t)" :value="perKey(t)">{{ perKey(t) }}</option>
            </select>
          </label>
          <!-- heatmap (matrix) controls: mode · category · z-score (profile) / normalize (crosstab).
               The Mode toggle is shown only for a GENERIC heatmap; the behaviour presets
               (state signature = profile, transition matrix = crosstab) pin their mode, so the two
               plots stay distinct rather than each being able to become the other. -->
          <label v-if="chartType === 'elbow'" class="sp-pop-row cc-muted" v-tooltip.top="'Value on the y axis'">
            <span>Show</span>
            <select v-model="elbowMetric">
              <option value="logLik">log-likelihood</option>
              <option value="bic">BIC</option>
            </select>
          </label>
          <label v-if="chartType === 'wave'" class="sp-pop-row cc-muted" v-tooltip.top="'Value on the y axis'">
            <span>Show</span>
            <select v-model="waveValue">
              <option value="share">share of band</option>
              <option value="log2Enrichment">log2 enrichment</option>
              <option v-if="waveValues(result).includes('density')" value="density">density per area</option>
            </select>
          </label>
          <template v-if="chartType === 'heatmap'">
            <label v-if="hmCtl.mode && !specPinnedMode" class="sp-pop-row cc-muted" v-tooltip.top="'profile = measures × category (signature); crosstab = a from_to column → transition matrix'">
              <span>Mode</span>
              <select v-model="matrixMode">
                <option value="profile">profile</option>
                <option value="crosstab">crosstab</option>
              </select>
            </label>
            <label v-if="hmCtl.category && groupByOpts.length" class="sp-pop-row cc-muted"
                   v-tooltip.top="'Categorical column: profile columns / crosstab from_to pairs'">
              <span>Category</span>
              <select v-model="categorySel">
                <option v-for="g in groupByOpts" :key="g" :value="g">{{ groupByLabel(g) }}</option>
              </select>
            </label>
            <div v-if="hmCtl.zscore" class="sp-pop-row cc-muted"
                   v-tooltip.top="'Off = 0–1 per feature; on = z-score rows'">
              <span>Z-score rows</span>
              <CcToggle aria-label="Z-score rows" v-model="zscore" />
            </div>
            <label v-if="hmCtl.normalize && matrixMode === 'composition'" class="sp-pop-row cc-muted"
                   v-tooltip.top="'What each cell shows'">
              <span>Show</span>
              <select v-model="matrixNormalize">
                <option value="col">% of region</option>
                <option value="row">% of population</option>
                <option value="enrichment">enrichment (log2)</option>
                <option value="density">cells per mm² of region</option>
                <option value="none">counts</option>
              </select>
            </label>
            <label v-else-if="hmCtl.normalize" class="sp-pop-row cc-muted" v-tooltip.top="'Normalise the transition matrix'">
              <span>Normalize</span>
              <select v-model="matrixNormalize">
                <option value="row">row · P(to|from)</option>
                <option value="col">col · P(from|to)</option>
                <option value="total">total</option>
                <option value="none">counts</option>
              </select>
            </label>
            <label v-if="hmCtl.normalize && matrixMode === 'composition' && matrixNormalize === 'density'"
                   class="sp-pop-row cc-muted" v-tooltip.top="'Region edge run on all cells; areas are inside it'">
              <span>Tissue</span>
              <select v-model="tissueEdge">
                <option v-for="e in tissueEdgeOptions" :key="e" :value="e">{{ e }}</option>
              </select>
            </label>
            <div v-if="hmCtl.cellValues" class="sp-pop-row cc-muted" v-tooltip.top="'Print the value in each cell'">
              <span>Cell values</span>
              <CcToggle aria-label="Cell values" v-model="heatmapValues" />
            </div>
          </template>
          <template v-if="isEvents">
            <label class="sp-pop-row cc-muted" v-tooltip.top="'Length of before and after'">
              <span>Around (min)</span>
              <input type="number" min="0.1" step="0.5" v-model.number.lazy="around" aria-label="Around (min)" />
            </label>
            <label class="sp-pop-row cc-muted"
                   v-tooltip.top="'Difference: minus cells without contact at the same time, which may differ anyway'">
              <span>Show</span>
              <select v-model="eventReadout" aria-label="Show">
                <option value="value">value</option>
                <option value="difference">difference</option>
              </select>
            </label>
          </template>
          <template v-if="isEdge">
            <label class="sp-pop-row cc-muted" v-tooltip.top="'Width of each distance band'">
              <span>Band (µm)</span>
              <input type="number" min="1" step="1" v-model.number="bandWidth" />
            </label>
            <label class="sp-pop-row cc-muted" v-tooltip.top="'Furthest distance each side; 0 = all'">
              <span>Max (µm)</span>
              <input type="number" min="0" step="5" v-model.number="maxDist" />
            </label>
            <label class="sp-pop-row cc-muted" v-tooltip.top="'Track: each track counts once per band'">
              <span>Unit</span>
              <select v-model="edgeWeight">
                <option value="track">track</option>
                <option value="cell">cell-frame</option>
              </select>
            </label>
            <label v-if="result?.measureType !== 'categorical'" class="sp-pop-row cc-muted" v-tooltip.top="'Spread the ribbon shows'">
              <span>Ribbon</span>
              <select v-model="errorMetric">
                <option value="ci95">95% CI</option>
                <option value="sem">SEM</option>
                <option value="sd">SD</option>
              </select>
            </label>
          </template>
          <label v-else-if="chartType === 'histogram'" class="sp-pop-row cc-muted" v-tooltip.top="'Number of histogram bins'">
            <span>Bins</span>
            <input type="number" min="5" max="100" step="5" v-model.number="bins" />
          </label>
          <label v-else-if="chartType === 'bar'" class="sp-pop-row cc-muted" v-tooltip.top="'Spread the error bars show'">
            <span>Error</span>
            <select v-model="errorMetric">
              <option value="ci95">95% CI</option>
              <option value="sem">SEM</option>
              <option value="sd">SD</option>
            </select>
          </label>
          <div v-else-if="chartType === 'frequency' || chartType === 'count' || !hasMeasure" class="sp-pop-row cc-muted"
                 v-tooltip.top="hasMeasure && chartType === 'frequency' ? '' : 'Plot each population’s FRACTION of its image’s (plotted) total instead of the raw count'">
            <span>Proportion</span>
            <CcToggle aria-label="Proportion" v-model="normalize" />
          </div>
          <template v-if="timeSeries">
            <label class="sp-pop-row cc-muted" v-tooltip.top="'LOESS span — % of points in each local fit (geom_smooth span)'">
              <span>Smooth span</span>
              <input type="number" min="5" max="100" step="5" v-model.number="smooth" />
            </label>
            <div class="sp-pop-row cc-muted" v-tooltip.top="'Show the ±95% confidence ribbon of the fit'">
              <span>Interval</span>
              <CcToggle aria-label="Interval" v-model="interval" />
            </div>
          </template>
        </div>
        </TeleportPopover>
      </div>

    </template>

    <!-- utility actions live in the footer so the header/controls never clip -->
    <template #footer>
      <button class="sp-iconbtn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" type="button" @click="emit('duplicate')"
              v-tooltip.top="docked ? 'Duplicate this plot into the next empty slot' : 'Duplicate this plot (same series + settings) to tweak one thing'">
        <i class="pi pi-copy" />
      </button>
      <button v-if="sendable" class="sp-iconbtn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" type="button" @click="emit('to-workbench')"
              v-tooltip.top="'Send to the Workbench'">
        <i class="pi pi-send" />
      </button>
      <!-- Show series: pick measures → one copy of this plot per measure, to see them all at once -->
      <template v-if="canExplode">
        <button ref="explodeBtn" class="sp-iconbtn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" type="button"
                :class="{ 'cc-btn-on': showExplode }" @click.stop="showExplode ? (showExplode = false) : openExplode()"
                v-tooltip.top="'Show series: duplicate this plot for each selected measurement'">
          <i class="pi pi-chart-bar" />
        </button>
        <!-- teleported: the panel's overflow:hidden clipped an in-panel popup at the plot edge -->
        <TeleportPopover v-model="showExplode" :anchor="explodeBtn" placement="bottom-end">
        <div class="sp-explode-pop" @click.stop>
          <div class="sp-explode-hd cc-muted cc-fs-xs">Measurements to plot</div>
          <label v-for="m in measureOpts" :key="m" class="sp-explode-row" v-tooltip.top="'Tick to give this measure its own plot'">
            <input type="checkbox" :checked="explodeSel.includes(m)" @change="toggleExplode(m)" /> {{ measureLabel(m) }}
          </label>
          <PlotNotice v-if="explodeHeavy" class="sp-explode-warn" :text="`${explodeSel.length} new plots`"
                      :tip="'Each is a real plot on the canvas with its own data — they stay until closed.'" />
          <div class="sp-explode-ft">
            <button class="cc-btn" type="button" @click="showExplode = false">Cancel</button>
            <button class="cc-btn cc-btn-primary" type="button" :disabled="!explodeSel.length"
                    @click="applyExplode">Show {{ explodeSel.length }}</button>
          </div>
        </div>
        </TeleportPopover>
      </template>
      <!-- Notices about THIS render, in the chrome so they can't be clipped by the plot area:
           a setting the renderer had to substitute, and series the chosen measure has no values for.
           Icon-only, text on hover: a wrapped sentence here made the footer row grow. -->
      <PlotNotice v-if="statsNote" class="sp-foot-note" icon-only :text="statsNote.text" :tip="statsNote.tip" />
      <PlotNotice v-if="skippedNote" class="sp-foot-note" icon-only :text="skippedNote.text" :tip="skippedNote.tip" />
      <PlotNotice v-if="isEvents && eventDimsNote(result)" class="sp-foot-note" icon-only :text="eventDimsNote(result)!.text" :tip="eventDimsNote(result)!.tip" />
      <PlotNotice v-if="densityNote" class="sp-foot-note" icon-only :text="densityNote.text" :tip="densityNote.tip" />
      <PlotNotice v-if="sharesNote" class="sp-foot-note" icon-only :text="sharesNote.text" :tip="sharesNote.tip" />
      <PlotNotice v-if="nullNote" class="sp-foot-note" icon-only tone="muted" :text="nullNote.text" :tip="nullNote.tip" />
      <PlotNotice v-if="clipNote" class="sp-foot-note" icon-only tone="muted" :text="clipNote.text" :tip="clipNote.tip" />
      <PlotNotice v-if="overrideText" class="sp-foot-note" icon-only :text="overrideText" :tip="overrideTip" />
      <PlotNotice v-else-if="facetNote" class="sp-foot-note" icon-only :text="facetNote.text" :tip="facetNote.tip" />
      <PlotNotice v-else-if="emptyNote" class="sp-foot-note" icon-only tone="muted" :text="emptyNote"
                  tip="This measure has no values for those series" />
      <PlotNotice v-else-if="fitNote" class="sp-foot-note" icon-only :tone="fitNote.tone" :text="fitNote.text" :tip="fitNote.tip" />
      <span v-if="isEdge && edgeUnitNote(result)" class="sp-n cc-muted cc-fs-xs">{{ edgeUnitNote(result) }}</span>
      <span v-if="footLine" class="sp-n cc-muted cc-fs-xs" v-tooltip.top="cellsDrawn ? `${footLine} — ${beneath} beneath in their ${unitNoun.one}'s colour` : footLine">{{ footLine }}</span>
      <PlotNotice v-if="belowReplicate" class="sp-foot-note" icon-only :text="belowReplicate.text" :tip="belowReplicate.tip" />
      <PlotNotice v-if="unevenNote" class="sp-foot-note" icon-only :text="unevenNote.text" :tip="unevenNote.tip" />
      <PlotNotice v-if="staleNote" class="sp-foot-note" icon-only :text="staleNote.text" :tip="staleNote.tip" />
      <!-- a claim stated from this plot, and what the record checks found (claim recital) -->
      <ClaimStrip v-if="setUid && !isPrecomputed && !isEvents" :project-uid="projectUid" :set-uid="setUid" :series="ownSeries"
                  :measure="hasMeasure ? measure : ''" :group-attrs="crossImage ? (groupAttr ?? []) : []"
                  :replicate-attrs="replicateAttrs" :ui="ui" />
      <!-- per-plot export is dropped in a slot (the whole page exports to PDF); keep it when floating -->
      <CcToggle v-if="!docked" v-model="settings.csvIncludeAttrs" label="Attributes" class="sp-attrs cc-fs-xs"
                v-tooltip.top="'Add image name + attributes to the CSV'" />
      <ExportMenu v-if="!docked" :options="PLOT_EXPORT_OPTIONS" :run="exportAs" :busy="exporting" :disabled="!result"
                  tooltip="Export the shown plot" />
    </template>

    <div ref="summaryBodyEl" class="sp-body">
      <div v-if="!series.length && !isPrecomputed" class="sp-msg cc-muted">Select one or more populations (eye icon) to plot.</div>
      <PlotNotice v-else-if="goneNote" variant="banner" :text="goneNote" tip="Pick another, or re-run the task that made it" />
      <div v-else-if="error" class="sp-msg cc-muted-error">{{ error }}</div>
      <div v-else-if="!hasData && !loading" class="sp-msg cc-muted">{{ emptyMessage }}</div>
      <PlotChart v-else-if="hasData" ref="plotRef" class="sp-plot" :data="result" :opts="buildOpts" :host-busy="showSpinner"
                 @auto-override="autoOverrides = $event"
                 @point-click="onPlotPointClick"
                 @point-brush="onPlotPointBrush" />
      <div v-if="isBouts && hasData" class="sp-bout-count cc-muted cc-fs-xs">
        <div>{{ boutCountText(result) }}</div>
        <div v-for="l in partnerLeftOut(result)" :key="l">{{ l }}</div>
      </div>
      <div v-if="isEvents && hasData" class="sp-bout-count cc-muted cc-fs-xs">
        <div v-for="l in eventLines(result)" :key="l">{{ l }}</div>
      </div>
      <PlotSpinner v-if="showSpinner" label="Loading…" />
      <template v-for="m in summaryMarks" :key="m.markerId">
        <PlotPointOutMark v-if="summaryMarkStyle(m)" :mark="m" :style="summaryMarkStyle(m)!" />
      </template>
      <!-- BIDIR PR #4b Decision 19 residual — aggregate-plot chip. Individual glyphs aren't
           rendered; the chip signals "Claude marked N tracks/cells scoped to an image this plot
           includes" so the visual grounding is preserved even without per-point rings. -->
      <span v-if="claudeChip" class="cc-claude-chip sp-claude-chip"
            v-tooltip.top="`Claude highlighted ${claudeChip.count} ${claudeChip.kind}`">
        <span class="cc-claude-badge">C</span>{{ claudeChip.count }}
      </span>
      <!-- Linked-brushing chip strip (LINKED_BRUSHING_PLAN.md P3). Categorical frequency-family
           charts render one chip per category — click writes the matching track_ids into the
           shared linkedSelection store; the source panel also mirrors into `TrackHighlight` so
           the shipped 10-family fan-out reacts (viewer, TrackScheme, cell cards, …). Uses the
           canonical `ChipSelect` (single, `allow-empty` for re-click-to-clear) so it agrees with
           every other chip picker in the app. -->
      <div v-if="linkedBrushChipOptions.length" class="sp-brush-strip cc-card cc-card-2 cc-row cc-row-tight">
        <span class="cc-eyebrow cc-fs-2xs">Select</span>
        <ChipSelect variant="pill" allow-empty :disabled="linkedBrushBusy"
                    :options="linkedBrushChipOptions"
                    :model-value="linkedBrushActiveCategory ?? ''"
                    aria-label="Select tracks by category"
                    @update:model-value="onLinkedBrushCategoryChange" />
      </div>
    </div>
  </CanvasPanel>
</template>

<style scoped>
.sp-poptype { max-width: 9rem; }   /* font-size comes from the global input base — don't re-state it */
.sp-measure { max-width: 12rem; }
.sp-chart { font-size: var(--cc-fs-sm); max-width: 8rem; }
.sp-attrs { color: var(--cc-text-dim); }
.sp-n { white-space: nowrap; overflow: hidden; text-overflow: ellipsis; min-width: 0; }   /* the full line is its tooltip */
/* footer notices sit in the panel CHROME, never in `.sp-body`: the chart is height:100% there and the
   body is overflow:hidden, so a sibling after it is pushed out of view (which is why the first version
   of these notes was emitted correctly and never seen). */
.sp-foot-note { margin-left: auto; }        /* colour + size from .cc-muted / .cc-muted-warn */

/* compact icon buttons (options / duplicate) */
/* .sp-iconbtn → cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense */
.sp-iconbtn:hover { color: var(--cc-text); border-color: var(--cc-border-hover); }

/* BIDIR PR #4b Decision 19 residual — corner chip for Claude highlight on aggregate plots. Same
   magenta accent as the per-glyph consumers (TrackScheme, cards, UMAP, gate scatter). Anchored
   top-right so it doesn't overlap the plot's own axis labels (which live at the left/bottom). */
.sp-claude-chip { position: absolute; top: 6px; right: 6px; z-index: 5; }

/* LINKED_BRUSHING_PLAN.md P3 — chip strip for category-source brushing on categorical
   frequency-family charts. Surface + row chrome come from the composed .cc-card + .cc-row
   utilities. It sits IN FLOW below the chart (.sp-body is a flex column; the chart flexes to the
   remaining height), never as an overlay — an absolute strip covered the rotated x-axis labels. */
.sp-brush-strip { flex: none; align-self: flex-start; margin-top: 6px; max-width: 100%; padding: 2px 6px; }

/* "show series" measure picker, anchored on the footer button (flips above when there's no room below) */
/* inner layout only — TeleportPopover provides surface/border/shadow/position/padding/scroll */
.sp-explode-pop { min-width: 13rem; font-size: var(--cc-fs-sm); }
.sp-explode-hd { margin-bottom: 6px; }
.sp-explode-warn { margin: 4px 0 2px; }
.sp-explode-row { display: flex; align-items: center; gap: 6px; padding: 2px 0; color: var(--cc-text); cursor: pointer; }
.sp-explode-ft { display: flex; justify-content: flex-end; gap: 6px; margin-top: 8px; }

/* options popover */
.sp-pop-wrap { position: relative; display: inline-flex; }
/* position: fixed so the popover escapes the panel's overflow:hidden and never clips; the exact
   top/left are set inline on open (see the popStyle watcher). fixed here (not just inline) keeps it out
   of flow on the first render frame too, so it never inflates the anchor wrap. Only the box look + this
   positioning mode live here. New plot popovers should reuse this pattern (docs/PLOTS.md §0). */
/* inner layout only — TeleportPopover provides surface/border/shadow/position/padding */
.sp-pop { min-width: 11rem; display: flex; flex-direction: column; gap: 6px; }
.sp-pop-row { display: flex; align-items: center; justify-content: space-between; gap: 8px; }
.sp-pop-row select { max-width: 7rem; }
.sp-pop-row input[type="number"] { width: 3.6rem; padding: 2px 4px; }
.sp-body { position: relative; flex: 1; min-height: 200px; padding: 8px; overflow: hidden;
  display: flex; flex-direction: column; }
/* chart takes whatever the in-flow chip strip leaves (PlotChart's root is height:100% on its own) */
.sp-bout-count { flex: none; padding-top: 4px; }
.sp-body > .sp-plot { flex: 1 1 0; min-height: 0; height: auto; }
.sp-msg { display: flex; align-items: center; justify-content: center; height: 100%; padding: 12px; }
</style>
