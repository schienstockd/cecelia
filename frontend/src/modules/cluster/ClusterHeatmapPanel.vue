<!--
  Cluster heatmap — a SUMMARY plot (server-aggregated, drawn by the generic PlotChart): cluster
  signature = clusters × the features the run used (mean / z-score), via the shared matrix
  aggregation (POST /api/plot_data, chartType=matrix/profile, category=clusters.{suffix}). Wrapped in
  CanvasPanel like any plot. Non-interactive — contrast ClusterMapView (a WebGL interactive view).

  Features default to exactly the columns the clustering run used (the {props}.clustfeatures sidecar,
  surfaced as `featureOptions`), pickable in the controls. Channel measures are selected, requested and
  shown by CHANNEL NAME (docs/todo/CHANNEL_NAMES_PLAN.md); `nameMap` relabels a region run's columns.
-->
<script setup lang="ts">
import { useDelayedLoading } from '../../composables/useDelayedLoading'
import { ref, computed, watch, onMounted, onBeforeUnmount, useTemplateRef } from 'vue'
import { useLogStore } from '../../stores/log'
import { isTrackPopType } from '../../utils/measureGroups'
import { useDataRefresh } from '../../composables/useDataRefresh'
import CanvasPanel from '../../components/canvas/CanvasPanel.vue'
import type { ArrangeCmd } from '../../composables/useFloatingPanel'
import PlotChart from '../../components/plots/PlotChart.vue'
import PlotSpinner from '../../components/plots/PlotSpinner.vue'
import CcToggle from '../../components/CcToggle.vue'
import { stalePopsNote, stalePopsWords } from '../../utils/statUnitState'
import PlotNotice from '../../components/canvas/PlotNotice.vue'
import { defaultVis, plotDataToCsv, type BuildOpts, type VisProps } from '../../plots/plot'
import { downloadDataUrl, downloadBlob } from '../../plots/export'
import type { PlotDataResponse } from '../../plots/types'
import { rectFrame, type Frame, type FrameRect } from '../../plots/frame'
import { buildClusterHeatmapBody } from '../../utils/clusterHeatmapBody'
import { heatmapRequestFeatures, reconcileHeatmapFeatures } from '../../utils/clusterHeatmapFeatures'
import { debouncedLatest } from '../../utils/debouncedLatest'
import { useViewerStore } from '../../stores/viewer'
import { usePlotResize } from '../../composables/usePlotResize'
import PlotPointOutMark from '../../components/plots/PlotPointOutMark.vue'
import { useVisualPanel } from '../../composables/useVisualPanel'
import { useRoute } from 'vue-router'
import { NEUTRAL } from '../../plots/fixedColours'
import { popRowLabels } from '../../utils/popName'
import { postJson, tryApi } from '../../utils/api'
import ExportMenu from '../../components/ExportMenu.vue'
import { PLOT_EXPORT_OPTIONS } from '../../utils/exportOptions'

const props = defineProps<{
  index: number; active: boolean; arrange?: ArrangeCmd | null; persistKey?: string
  projectUid: string; setUid: string | null; imageUids: string[]
  popType: 'clust' | 'trackclust' | 'region'; suffix: string
  featureOptions: string[]; nameMap: Record<string, string>
  channelNames?: string[]        // a pick saved as raw columns migrates to channel names with these
  // populations shown in the manager: when present, columns become these pops (per-population
  // profile) instead of the raw cluster IDs. Empty → per-cluster. `clusterIds` is carried only so
  // the reload watch fires when the cluster→pop assignment changes (membership changes, same path).
  shownPops?: { path: string; name: string; colour: string; clusterIds: number[] }[]
  vis?: VisProps                 // canvas plot styling (dark-theme etc.) — see ClusterPlots panelVis
  state: { features?: string[]; featuresSeen?: string[]; heatmapScale?: 'minmax' | 'zscore'; heatmapValues?: boolean }
  docked?: boolean               // fill a grid slot (Analysis board) instead of free-floating
  reloadToken?: number           // bumped by the host to force a refetch (canvas reload button)
}>()
const emit = defineEmits<{ activate: [number]; remove: []; duplicate: [] }>()
const log = useLogStore()
const plotRef = useTemplateRef<{
  toImageURL(t: 'png' | 'svg', caption?: string): Promise<string | null>
  axisRect(): FrameRect | null
}>('plotRef')

// export the shown heatmap: CSV (the aggregated cells) or PNG/SVG (the rendered chart) — like SummaryPanel
async function exportAs(kind: string) {
  const stem = `cluster_heatmap_${props.suffix}`.replace(/[^\w.-]+/g, '_')
  if (kind === 'csv') { if (heatmap.value) downloadBlob(`${stem}.csv`, new Blob([plotDataToCsv(heatmap.value)], { type: 'text/csv' })) }
  else if (kind === 'png' || kind === 'svg') { const url = await plotRef.value?.toImageURL(kind, exportCaption.value); if (url) downloadDataUrl(`${stem}.${kind}`, url) }
}

const granularity = computed(() => (isTrackPopType(props.popType) ? 'track' : 'cell'))
const features = computed(() => props.state.features ?? [])
const heatmap = ref<PlotDataResponse | null>(null)
const staleNote = computed(() => stalePopsNote(heatmap.value?.stalePops))   // a column's clusters picked before a re-run
// the line every exported image of this heatmap carries under it
const exportCaption = computed(() => (heatmap.value?.stalePops ? stalePopsWords(heatmap.value.stalePops) : ''))
const loading = ref(false)
// board idle (utils/plotReady): a board export / headless render waits on this load, not a guess
const showSpinner = useDelayedLoading(loading)   // + the wheel over a heatmap being replaced (run switch)
const err = ref('')
// merge the canvas vis (dark-theme, font size, legend, …) over the defaults so the pop-manager
// styling knobs drive the heatmap too; the matrix-specific fields below stay fixed regardless.
// scale/annotation controls (persisted in panel state) — default to the R look: per-feature 0–1
// viridis, no in-cell numbers. `zscore` flips to the diverging above/below-mean view.
const heatmapScale = computed<'minmax' | 'zscore'>({
  get: () => props.state.heatmapScale ?? 'minmax', set: v => (props.state.heatmapScale = v) })
const heatmapValues = computed<boolean>({
  get: () => props.state.heatmapValues ?? false, set: v => (props.state.heatmapValues = v) })
const opts = computed<BuildOpts>(() => ({
  ...defaultVis(), ...(props.vis ?? {}), chartType: 'heatmap', byImage: false, normalize: false, errorMetric: 'sd', colorOf: () => NEUTRAL,
  heatmapScale: heatmapScale.value, heatmapValues: heatmapValues.value,
}))
const label = (raw: string) => props.nameMap[raw] ?? raw

function toggleFeature(f: string) {
  props.state.features = features.value.includes(f) ? features.value.filter(x => x !== f) : [...features.value, f]
}

// Only the run's own columns are requested: while a host switches run (the board's cells/tracks
// select) the options are `[]` until the new run's metadata lands, so nothing is fetched with the old
// run's features (utils/clusterHeatmapFeatures).
const requestFeatures = computed(() => heatmapRequestFeatures(features.value, props.featureOptions))

// Fetches go through the shared scheduler (utils/debouncedLatest), like SummaryPanel: a run switch
// fires several watchers in a burst, and an older response must not land over a newer state.
const loadRun = debouncedLatest<void>((_arg, isCurrent, signal) => fetchHeatmap(isCurrent, signal), {
  wait: 80,
  onState: s => { loading.value = s !== 'idle' },
  onError: e => {
    heatmap.value = null; err.value = e instanceof Error ? e.message : String(e)
    log.error(`Cluster heatmap: ${err.value}`, { source: 'cluster' })
  },
})
const load = () => loadRun.schedule()
onBeforeUnmount(() => loadRun.cancel())

// `signal` aborts the request once a newer one is due; the abort rejects past `tryApi` and the
// scheduler keeps it out of `onError`
async function fetchHeatmap(isCurrent: () => boolean, signal?: AbortSignal) {
  err.value = ''
  if (!props.projectUid || !props.imageUids.length) { heatmap.value = null; return }
  if (!props.featureOptions.length) { heatmap.value = null; return }   // run metadata not loaded yet
  if (!requestFeatures.value.length) { heatmap.value = null; err.value = 'Pick at least one feature for the heatmap.'; return }
  // per-population when pops are shown (category = the pop_df `pop` column over those pops);
  // otherwise per-cluster (category = the cluster column over root). `suffix` is always sent so the
  // backend resolves value_name to the run's segmentation (see clusterHeatmapBody / _cluster_pop_vn).
  const pops = props.shownPops ?? []
  const body = buildClusterHeatmapBody({
    projectUid: props.projectUid, popType: props.popType, suffix: props.suffix,
    granularity: granularity.value, features: requestFeatures.value,
    popPaths: pops.map(p => p.path), setUid: props.setUid, imageUids: props.imageUids,
  })
  const popMode = pops.length > 0
  const res = await tryApi(postJson<PlotDataResponse & { yLabels?: string[]; xLabels?: string[]; cells?: { x: string; y: string }[] }>(
    '/api/plot_data', body, { signal }))
  if (!isCurrent()) return                                  // superseded — a newer request applies
  if (!res.ok) { heatmap.value = null; err.value = res.error; return }
  const r = res.data
  // resolve channel row names to display names (matrix aggregates by raw name; we relabel for show)
  if (r.yLabels) r.yLabels = r.yLabels.map(label)
  if (r.cells) for (const c of r.cells) c.y = label(c.y)
  // per-population columns come back as pop PATHS → show the pop name instead
  if (popMode) {
    // two pops sharing a name would merge into one column: name each by as much path as tells it apart
    const names = popRowLabels(pops)
    const nameByPath = Object.fromEntries(pops.map((p, i) => [p.path, names[i]!]))
    const xlabel = (path: string) => nameByPath[path] ?? path
    if (r.xLabels) r.xLabels = r.xLabels.map(xlabel)
    if (r.cells) for (const c of r.cells) c.x = xlabel(c.x)
  }
  if (!isCurrent()) return
  heatmap.value = r
}

watch([() => props.projectUid, () => props.imageUids.join(','), () => props.setUid, () => props.popType,
       () => props.suffix, () => requestFeatures.value.join(','),
       () => JSON.stringify((props.shownPops ?? []).map(p => [p.path, p.clusterIds])),
       () => props.reloadToken], load)
useDataRefresh(() => props.imageUids, load)   // refetch when a task finishes on one of THESE images
onMounted(load)
// self-seed the run's full feature set once known, and reconcile a persisted pick with the run shown:
// drop columns a re-run no longer has, add the ones it newly has (`featuresSeen`), and reseed when the pick came from ANOTHER run (the board's
// cells/tracks switch) — rules in utils/clusterHeatmapFeatures. `[]` options = not loaded yet: wait.
watch(() => props.featureOptions, opts => {
  if (!opts.length) return
  const next = reconcileHeatmapFeatures(props.state.features, opts, props.channelNames ?? [], props.state.featuresSeen)
  const cur = props.state.features
  if (cur === undefined || next.join('\n') !== cur.join('\n')) props.state.features = next
  // the options this pick now stands against: a re-run's NEW columns are the ones not in here
  if (props.state.featuresSeen?.join('\n') !== opts.join('\n')) props.state.featuresSeen = [...opts]
}, { immediate: true })

// docked (Analysis board) export: plot-only LIGHT-theme PNG + the shown cells as CSV (like SummaryPanel)
async function exportImage(): Promise<string | null> { return (await plotRef.value?.toImageURL('png', exportCaption.value)) ?? null }
// full vector <svg> for the board→SVG export — decode PlotChart's SVG data URL (like SummaryPanel)
async function exportSvg(): Promise<string | null> {
  const url = await plotRef.value?.toImageURL('svg', exportCaption.value)
  if (!url) return null
  const i = url.indexOf(','); return i < 0 ? null : decodeURIComponent(url.slice(i + 1))
}
function getCsv(): string | null { return heatmap.value ? plotDataToCsv(heatmap.value) : null }
// Point-out Frame — the padded axis rect from PlotChart (Observable Plot's `scale('x')/'y'` range),
// NOT the panel body. A 0..1 against the body would land on the axis-label / legend gutter.
const heatmapFrame: Frame = rectFrame(() => plotRef.value?.axisRect?.() ?? null)
defineExpose({ exportImage, getCsv, exportSvg, stalePops: () => heatmap.value?.stalePops, getFrame: (): Frame => heatmapFrame })

const colAxis = computed(() => ((props.shownPops?.length ?? 0) > 0 ? 'populations' : 'clusters'))
// BIDIR PR #8 — plot registry adopter. Suffix in the title so two heatmap runs disambiguate.
const _route = useRoute()
useVisualPanel(
  () => props.persistKey ?? '',
  () => ({
    family: 'cluster-heatmap',
    title: props.suffix ? `Heatmap (${props.suffix})` : 'Heatmap',
    route: _route.path,
    // BIDIR PR #8 extension — axis meta. Rows are features; columns are populations when shownPops
    // carries picks, else raw cluster ids — swapped onto the other axes when Rotate 90° transposes the
    // grid. `nCols` counts the columns the response resolved (0 while the fetch is in flight).
    content: {
      xLabel: props.vis?.rotate ? 'features' : colAxis.value,
      yLabel: props.vis?.rotate ? colAxis.value : 'features',
      nFeatures: features.value.length,
      nCols: (heatmap.value as (PlotDataResponse & { xLabels?: string[] }) | null)?.xLabels?.length ?? 0,
    },
  }),
  exportImage,
  { svg: exportSvg, csv: getCsv, name: () => (props.suffix ? `Heatmap_${props.suffix}` : 'Heatmap') },
)

// BIDIR PR #4b point-out consumer. Marks addressed at this panel (`family='heatmap'`,
// `plotId=persistKey`). Position calc reads `axisRect()` in client space, subtracts the body's
// own client-space origin → local px inside `.hm-body`. Reactive on resize via a tick counter
// bumped by a ResizeObserver on the body; PlotChart re-renders on resize too, so `axisRect()`
// stays fresh.
const viewer = useViewerStore()
const bodyEl = useTemplateRef<HTMLElement>('bodyEl')
const heatmapMarks = computed(() => {
  const pid = props.persistKey
  if (!pid) return []
  return viewer.plotMarks.filter(m => m.family === 'heatmap' && m.plotId === pid && !m.cell)
})
// Reactivity trigger for the marker positions on a panel resize. `usePlotResize` handles the raf
// coalescing + lifecycle; the "render" here is a tick bump — no DOM write into `bodyEl` (the plot
// itself is rendered by PlotChart, which has its own resize plumbing), so there's no self-loop.
const resizeTick = ref(0)
usePlotResize(bodyEl, () => { resizeTick.value += 1 })
function markStyle(m: { u: number; v: number }): Record<string, string> | null {
  // `resizeTick` read intentional — makes this a reactive dependency so a resize re-renders.
  void resizeTick.value
  const axis = plotRef.value?.axisRect?.()
  const bodyRect = bodyEl.value?.getBoundingClientRect()
  if (!axis || !bodyRect || axis.width <= 0 || axis.height <= 0) return null
  const left = (axis.left - bodyRect.left) + m.u * axis.width
  const top  = (axis.top  - bodyRect.top)  + m.v * axis.height
  return { left: `${left}px`, top: `${top}px` }
}
</script>

<template>
  <CanvasPanel :index="index" :active="active" :arrange="arrange" :persist-key="persistKey" title="Heatmap"
               :docked="docked" @activate="emit('activate', $event)" @remove="emit('remove')">
    <template #actions>
      <details class="feat">
        <summary v-tooltip.bottom="'Features (rows) — the measures this clustering run used'">
          features ({{ features.length }})
        </summary>
        <div class="feat-list">
          <label v-for="f in featureOptions" :key="f" class="feat-row" v-tooltip.top="'Show this feature as a heatmap row'">
            <input type="checkbox" :checked="features.includes(f)" @change="toggleFeature(f)" /> {{ label(f) }}
          </label>
          <p v-if="!featureOptions.length" class="feat-empty cc-muted cc-fs-xs">No recorded features — re-run clustering, or this run predates feature tracking.</p>
        </div>
      </details>
      <select v-model="heatmapScale" class="hm-sel"
              v-tooltip.bottom="'0–1 rescales each feature; z-score shows above/below its mean'">
        <option value="minmax">0–1</option>
        <option value="zscore">z-score</option>
      </select>
      <CcToggle class="hm-chk" v-model="heatmapValues" label="values"
        v-tooltip.bottom="'Print the value in each cell'" />
    </template>
    <!-- utility actions (duplicate / export) in the footer, like SummaryPanel / the HMM panels -->
    <template #footer>
      <!-- share rows show what the run clustered on; the clusters predate a gate edit (freeze_run_pop_fractions!) -->
      <PlotNotice v-if="heatmap?.popFractionsChanged" icon-only text="Gates changed since this run"
                  tip="Shares show the values clustered on. Re-run clustering to update" />
      <PlotNotice v-if="staleNote" icon-only :text="staleNote.text" :tip="staleNote.tip" />
      <button class="hm-iconbtn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" type="button" @click="emit('duplicate')"
              v-tooltip.top="'Duplicate this plot (same features) to tweak one thing'"><i class="pi pi-copy" /></button>
      <!-- per-plot export dropped in a docked slot (the board exports to PDF); kept when floating -->
      <ExportMenu v-if="!docked" :options="PLOT_EXPORT_OPTIONS" :run="exportAs" :disabled="!heatmap" tooltip="Export the shown plot" />
    </template>
    <div ref="bodyEl" class="hm-body">
      <PlotChart v-if="heatmap" ref="plotRef" :data="heatmap" :opts="opts" :host-busy="showSpinner" />
      <div v-else class="hm-empty cc-empty cc-empty-overlay">
        <i :class="['pi', loading ? 'pi-spin pi-spinner' : 'pi-table']" />
        <p>{{ loading ? 'Loading…' : (err || 'Pick features to build the cluster heatmap.') }}</p>
      </div>
      <PlotSpinner v-if="heatmap && showSpinner" label="Loading…" />
      <template v-for="m in heatmapMarks" :key="m.markerId">
        <PlotPointOutMark v-if="markStyle(m)" :mark="m" :style="markStyle(m)!" />
      </template>
    </div>
  </CanvasPanel>
</template>

<style scoped>
.feat { position: relative; font-size: var(--cc-fs-sm); }
.feat summary { cursor: pointer; color: var(--cc-text-dim); list-style: none; padding: 2px 6px; border: 1px solid var(--cc-border); border-radius: var(--cc-radius-xs); }
.feat[open] summary { color: var(--cc-text); }
.feat-list { position: absolute; z-index: 10; top: 1.7rem; left: 0; min-width: 12rem; max-height: 16rem; overflow-y: auto;
  background: var(--cc-surface-1); border: 1px solid var(--cc-border); border-radius: var(--cc-radius-sm); padding: 5px; box-shadow: 0 4px 14px var(--cc-shadow); }
.feat-row { display: flex; align-items: center; gap: 5px; padding: 2px 3px; color: var(--cc-text); white-space: nowrap; }
.feat-empty { margin: 4px; }   /* + .cc-muted .cc-fs-xs */
.hm-sel { margin-left: 6px; }
.hm-chk { display: inline-flex; align-items: center; gap: 3px; font-size: var(--cc-fs-sm); color: var(--cc-text-dim); margin-left: 6px; cursor: pointer; }
/* .hm-iconbtn → cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense */
.hm-iconbtn:hover { color: var(--cc-text); border-color: var(--cc-border-hover); }
.hm-body { position: relative; display: flex; flex: 1; min-height: 0; padding: 6px; }
/* + .cc-empty .cc-empty-overlay (was a byte-identical copy of the same overlay empty in ClusterMapView + the two HMM panels) */
.hm-empty { padding: 1rem; }
.hm-empty .pi { font-size: 1.4rem; opacity: 0.6; }
.hm-empty p { margin: 0; font-size: var(--cc-fs-md); max-width: 22rem; }
</style>
