<!--
  HMM transitions — a per-population / per-cluster behaviour plot for TRACK clustering (ports
  behaviourDTx.Rmd's transitions heat). Two modes, mirroring the heatmap:
   • pops highlighted (eye) → one from→to dot grid per shown population.
   • none highlighted     → one grid per CLUSTER (per-cluster fallback).
  Each facet is a from-state × to-state grid of dots sized + coloured by within-group transition
  frequency (live.cell.hmm.transitions.<measure>, whose values are "from_to"). Follows the manager's
  global/local scope.

  Data: the shared `frequency` aggregation (POST /api/plot_data, popType=trackclust, granularity=cell
  → member cells carry their transition; scope=summarised pools images). One series per group (pop, or
  cluster via groupBy=clusters.<suffix> + collapseSeries over root); each category "from_to" is split
  on the first "_" and rendered as a faceted dot grid (self-contained Observable Plot).
-->
<script setup lang="ts">
import { useDelayedLoading } from '../../composables/useDelayedLoading'
import { ref, computed, watch, onMounted, onBeforeUnmount, useTemplateRef, nextTick } from 'vue'
import { usePlotResize } from '../../composables/usePlotResize'
import { useLogStore } from '../../stores/log'
import { useDataRefresh } from '../../composables/useDataRefresh'
import CanvasPanel from '../../components/canvas/CanvasPanel.vue'
import { DEFAULT_VIS, fitAxisTitles, fitFacetHeaders, type VisProps } from '../../plots/plot'
import { elementToImageURL, imageUrlWithCaption, downloadDataUrl, downloadBlob, rowsToCsv } from '../../plots/export'
import { applyPlotTheme, plotTheme, titleOverlay, titleShortenedTicks } from '../../plots/overlays'
import { usePlotDark } from '../../composables/usePlotDark'
import type { ArrangeCmd } from '../../composables/useFloatingPanel'
import { clientAxisRectOf } from '../../plots/plotAxisRect'
import { rectFrame, type Frame } from '../../plots/frame'
import { useViewerStore } from '../../stores/viewer'
import PlotPointOutMark from '../../components/plots/PlotPointOutMark.vue'
import { useVisualPanel } from '../../composables/useVisualPanel'
import { useRoute } from 'vue-router'
import { fetchHmmFrequency } from '../../utils/hmmFrequency'
import { debouncedLatest } from '../../utils/debouncedLatest'
import ExportMenu from '../../components/ExportMenu.vue'
import PlotNotice from '../../components/canvas/PlotNotice.vue'
import { stalePopsCaption, stalePopsNote } from '../../utils/statUnitState'
import type { StalePops } from '../../plots/types'
import { PLOT_EXPORT_OPTIONS } from '../../utils/exportOptions'

const props = defineProps<{
  index: number; active: boolean; arrange?: ArrangeCmd | null; persistKey?: string
  projectUid: string; setUid: string | null; imageUids: string[]
  suffix: string
  shownPops: { path: string; name: string; colour: string; clusterIds: number[] }[]
  hmmCols: string[]                       // live.cell.hmm.transitions.<measure>
  vis?: VisProps                          // plot styling (from the pop manager, global/local scope)
  state: { measure?: string }
  docked?: boolean                        // fill a grid slot (Analysis board) instead of free-floating
  reloadToken?: number                    // bumped by the host to force a refetch (canvas reload)
}>()
const emit = defineEmits<{ activate: [number]; remove: []; duplicate: [] }>()
const log = useLogStore()
const v = computed<VisProps>(() => props.vis ?? DEFAULT_VIS)

const measure = computed({
  get: () => (props.state.measure && props.hmmCols.includes(props.state.measure)) ? props.state.measure : (props.hmmCols[0] ?? ''),
  set: v => (props.state.measure = v),
})
const shortName = (c: string) => c.replace(/^live\.cell\.hmm\.transitions\./, '')

const host = useTemplateRef<HTMLElement>('host')
const loading = ref(false)
// board idle (utils/plotReady): a board export / headless render waits on this load, not a guess
useDelayedLoading(loading)
const err = ref('')
// eslint-disable-next-line @typescript-eslint/no-explicit-any
let Plot: any = null
let node: (HTMLElement | SVGElement) | null = null
let legendNode: HTMLElement | null = null
let titleNode: HTMLElement | null = null
// `forceLight` flips to a light render for every export; on screen the plot follows the app scheme
const forceLight = ref(false)
const plotDark = usePlotDark()
const effDark = computed(() => !forceLight.value && plotDark.value)
const hostBg = computed(() => plotTheme(effDark.value).ground)
// reactive so the empty-state / host v-show re-evaluate when data arrives (a bare array does not).
const rows = ref<{ group: string; from: string; to: string; freq: number }[]>([])

// distinct HMM states across the rendered rows' from ∪ to values — for the plot registry `content`
// bag (BIDIR PR #8). 0 until `rows` populates.
const nStates = computed(() => {
  const s = new Set<string>()
  for (const r of rows.value) { s.add(r.from); s.add(r.to) }
  return s.size
})

// the shown populations picked before their clustering was re-run (the footer note, the export caption)
const stalePops = ref<StalePops>()
const staleNote = computed(() => stalePopsNote(stalePops.value))

// Fetches go through the shared scheduler (utils/debouncedLatest), like ClusterHeatmapPanel: the
// instance is reused across a run switch, so an older run's slower response must not land over the
// newer run's rows — utils/hmmFrequency drops a superseded reply.
const loadRun = debouncedLatest<void>((_arg, isCurrent, signal) => fetchRows(isCurrent, signal), {
  wait: 80,
  onState: s => { loading.value = s !== 'idle' },
  onError: e => {
    err.value = e instanceof Error ? e.message : String(e)
    log.error(`HMM transitions: ${err.value}`, { source: 'cluster' })
    render()
  },
})
const load = () => loadRun.schedule()
onBeforeUnmount(() => loadRun.cancel())

async function fetchRows(isCurrent: () => boolean, signal?: AbortSignal) {
  err.value = ''
  rows.value = []; stalePops.value = undefined
  if (!props.projectUid || !props.imageUids.length) { render(); return }
  if (!measure.value) { err.value = 'No HMM transition columns found for this run.'; render(); return }
  const r = await fetchHmmFrequency({
    projectUid: props.projectUid, setUid: props.setUid, imageUids: props.imageUids,
    suffix: props.suffix, measure: measure.value, shownPops: props.shownPops,
  }, isCurrent, signal)
  if (!r) return                                            // superseded — a newer request applies
  if (!r.ok) { err.value = r.error; render(); return }
  stalePops.value = r.stalePops
  const out: { group: string; from: string; to: string; freq: number }[] = []
  for (const g of r.groups) {
    r.categories.forEach((c, i) => {
      const sep = c.indexOf('_')                          // "from_to" — split on the first "_" (matches crosstab)
      if (sep < 0) return
      out.push({ group: g.group, from: c.slice(0, sep), to: c.slice(sep + 1), freq: g.values[i] ?? 0 })
    })
  }
  rows.value = out
  render()
}

async function render() {
  if (!host.value) return
  if (!Plot) Plot = await import('@observablehq/plot')
  if (!host.value) return                        // closed while the library loaded
  node?.remove(); node = null
  legendNode?.remove(); legendNode = null
  titleNode?.remove(); titleNode = null
  if (!rows.value.length) return
  const w = Math.max(220, host.value.clientWidth || 380)
  const h = Math.max(180, host.value.clientHeight || 280)
  const o = v.value
  const { ink: fg, ground: bg } = plotTheme(effDark.value)
  const hi = Math.max(1e-9, ...rows.value.map(r => r.freq))
  const colorScale = { scheme: 'YlOrRd', label: 'freq', domain: [0, hi] }
  // The continuous colour ramp is placed as a VERTICAL bar in the right margin (not a top overlay) so
  // it never overlaps the faceted grid / facet-label row. Reserve `marginRight` for it; the top margin
  // only needs room for the title (+ the facet-label row, which fitFacetHeaders reserves).
  const topPad = o.title ? 24 : 4   // fitFacetHeaders adds the header row below this
  const opts: Record<string, unknown> = {
    width: w, height: h, marginLeft: 40, marginBottom: 40, marginTop: topPad, marginRight: o.legend ? 52 : 12, grid: o.grid,
    style: { background: bg, color: fg, fontSize: `${o.fontSize || 11}px` },
    x: { label: o.labX || 'to state', type: 'point' },
    y: { label: o.labY || 'from state', type: 'point', reverse: true },
    r: { range: [1, 10] },
    color: colorScale,
    fx: { label: null },
    marks: [
      Plot.dot(rows.value, { fx: 'group', x: 'to', y: 'from', r: 'freq', fill: 'freq', stroke: fg, strokeWidth: 0.4, tip: true }),
    ],
  }
  // the y title's room, before the facet headers read the margins
  fitAxisTitles(opts, o)
  // long population names as facet headers: shortened to their panel, full name on hover (#1770)
  fitFacetHeaders(opts, [...new Set(rows.value.map(r => r.group))], { plotWidth: w, fontSize: o.fontSize })
  node = Plot.plot(opts) as SVGElement
  // Plot fills a tip rect from `--plot-background`, which its own stylesheet sets to white — see
  // `applyPlotTheme`. Without this the hover is theme-ink text on a white box.
  applyPlotTheme(node, effDark.value)
  titleShortenedTicks(node, opts._tickTitles as Parameters<typeof titleShortenedTicks>[1])
  host.value.append(node)
  if (o.legend) { legendNode = vRampLegend(hi, fg); host.value.append(legendNode) }
  if (o.title) { titleNode = titleOverlay(o.title, fg); host.value.append(titleNode) }
}

// vertical YlOrRd colour ramp for the right margin (max at top, 0 at bottom). Matches the plot's
// `scheme: 'YlOrRd'` colour encoding; an HTML overlay so it's captured on export (foreignObject).
function vRampLegend(hi: number, ink: string): HTMLElement {
  const el = document.createElement('div')
  el.className = 'hmm-vlegend'; el.style.color = ink
  const fmt = (x: number) => Math.abs(x) >= 1 ? x.toFixed(1) : x.toFixed(2)
  el.innerHTML = `<span class="vl-cap">freq</span><span class="vl-hi">${fmt(hi)}</span>` +
                 `<span class="vl-ramp"></span><span class="vl-lo">0</span>`
  return el
}

// export the shown chart (PNG/SVG) or its data (CSV) — shared helpers, like SummaryPanel
async function exportAs(kind: string) {
  const stem = `hmm_transitions_${measure.value}`.replace(/[^\w.-]+/g, '_')
  if (kind === 'csv') { if (rows.value.length) downloadBlob(`${stem}.csv`, new Blob([rowsToCsv(rows.value)], { type: 'text/csv' })) }
  else if (kind === 'png' || kind === 'svg') { const url = await lightImage(kind); if (url) downloadDataUrl(`${stem}.${kind}`, url) }
}

watch([() => props.projectUid, () => props.imageUids.join(','), () => props.setUid, () => props.suffix,
       () => measure.value, () => JSON.stringify(props.shownPops.map(p => [p.path, p.clusterIds])),
       () => props.reloadToken], load)
useDataRefresh(() => props.imageUids, load)   // refetch when a task finishes on one of THESE images
// styling is render-only (no refetch) — re-render when the vis bag changes
watch(v, () => plotBox.redraw(), { deep: true })
watch(plotDark, () => plotBox.redraw())
onMounted(() => {
  load()
})
// the observer's callback appends into the element it observes — usePlotResize explains why
// that loops ("ResizeObserver loop completed with undelivered notifications") and what stops it
const plotBox = usePlotResize(host, render)
onBeforeUnmount(() => { node?.remove(); node = null; legendNode?.remove(); legendNode = null; titleNode?.remove(); titleNode = null })

// board export: a plot-only LIGHT re-render → PNG, and the shown rows as CSV (generic panel contract)
// every export is light (a figure goes on paper); on screen the plot follows the app scheme
async function lightImage(kind: 'png' | 'svg'): Promise<string | null> {
  forceLight.value = true
  await nextTick(); await render()
  const ground = plotTheme(false).ground
  const url = await imageUrlWithCaption(await elementToImageURL(host.value, kind, ground),
                                        stalePopsCaption(stalePops.value), host.value?.clientWidth ?? 0, ground)
  forceLight.value = false; await render()
  return url
}
const exportImage = () => lightImage('png')
function getCsv(): string | null { return rows.value.length ? rowsToCsv(rows.value) : null }
// Point-out Frame — same axis-rect extraction as ClusterHmmStatesPanel / ClusterHeatmapPanel.
// This panel is a faceted dot grid, but the outer scale('x')/'y') still expose the OUTER plot
// area (facets subdivide it internally). Per-facet subFrames would be a follow-up if a consumer
// needs per-facet addressing.
const hmmFrame: Frame = rectFrame(() => {
  const n = node as (Element & { scale?: (name: string) => { range?: readonly number[] } | null }) | null
  if (!n || typeof n.scale !== 'function') return null
  return clientAxisRectOf(n, n.scale('x'), n.scale('y'))
})
defineExpose({ exportImage, getCsv, stalePops: () => stalePops.value, getFrame: (): Frame => hmmFrame })

// BIDIR PR #8 — plot registry adopter.
const _route = useRoute()
useVisualPanel(
  () => props.persistKey ?? '',
  () => ({
    family: 'cluster-hmm-transitions',
    title: props.suffix ? `HMM transitions (${props.suffix})` : 'HMM transitions',
    route: _route.path,
    // BIDIR PR #8 extension — axis labels match the Plot.plot() call in render() (x = 'to state',
    // y = 'from state'). `nStates` = the distinct states across the from ∪ to values (populated
    // once rows land; 0 until then).
    content: {
      xLabel: 'to state',
      yLabel: 'from state',
      nStates: nStates.value,
    },
  }),
  exportImage,
  { csv: getCsv, name: () => (props.suffix ? `HMM_transitions_${props.suffix}` : 'HMM_transitions') },
)

// BIDIR PR #4b point-out consumer. Same shape as ClusterHmmStatesPanel. This panel is faceted
// but the outer scale('x')/('y') expose the WHOLE plot area; per-facet subFrames is a follow-up.
const viewer = useViewerStore()
const trMarks = computed(() => {
  const pid = props.persistKey
  if (!pid) return []
  return viewer.plotMarks.filter(m => m.family === 'hmm-transitions' && m.plotId === pid && !m.cell)
})
// Reactivity trigger for the marker positions on a panel resize — see ClusterHeatmapPanel for the
// same shape. `usePlotResize` on `bodyEl` with a tick-bumper "render" (no DOM write into the
// observed element) can't self-loop.
const bodyEl = useTemplateRef<HTMLElement>('bodyEl')
const resizeTick = ref(0)
usePlotResize(bodyEl, () => { resizeTick.value += 1 })
function markStyle(m: { u: number; v: number }): Record<string, string> | null {
  void resizeTick.value
  const n = node as (Element & { scale?: (nm: string) => { range?: readonly number[] } | null }) | null
  if (!n || typeof n.scale !== 'function') return null
  const axis = clientAxisRectOf(n, n.scale('x'), n.scale('y'))
  const bodyRect = bodyEl.value?.getBoundingClientRect()
  if (!axis || !bodyRect || axis.width <= 0 || axis.height <= 0) return null
  const left = (axis.left - bodyRect.left) + m.u * axis.width
  const top  = (axis.top  - bodyRect.top)  + m.v * axis.height
  return { left: `${left}px`, top: `${top}px` }
}
</script>

<template>
  <CanvasPanel :index="index" :active="active" :arrange="arrange" :persist-key="persistKey" title="HMM transitions"
               :docked="docked" @activate="emit('activate', $event)" @remove="emit('remove')">
    <template #actions>
      <select v-if="hmmCols.length > 1" v-model="measure" class="cc-sel"
              v-tooltip.bottom="'Which HMM measure to show'">
        <option v-for="c in hmmCols" :key="c" :value="c">{{ shortName(c) }}</option>
      </select>
    </template>
    <!-- utility actions (duplicate / export) in the footer, like SummaryPanel -->
    <template #footer>
      <button class="hmm-iconbtn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" type="button" @click="emit('duplicate')"
              v-tooltip.top="'Duplicate this plot (same settings) to tweak one thing'"><i class="pi pi-copy" /></button>
      <PlotNotice v-if="staleNote" icon-only :text="staleNote.text" :tip="staleNote.tip" />
      <ExportMenu v-if="!docked" :options="PLOT_EXPORT_OPTIONS" :run="exportAs" :disabled="!rows.length" tooltip="Export the shown plot" />
    </template>
    <div ref="bodyEl" class="hmm-body">
      <div v-show="rows.length" ref="host" class="hmm-host" :style="{ background: hostBg }" />
      <div v-if="!rows.length" class="hmm-empty cc-empty cc-empty-overlay">
        <i :class="['pi', loading ? 'pi-spin pi-spinner' : 'pi-circle']" />
        <p>{{ loading ? 'Loading…' : (err || 'No HMM transitions to show.') }}</p>
      </div>
      <template v-for="m in trMarks" :key="m.markerId">
        <PlotPointOutMark v-if="markStyle(m)" :mark="m" :style="markStyle(m)!" />
      </template>
    </div>
  </CanvasPanel>
</template>

<style scoped>
.hmm-body { position: relative; display: flex; flex: 1; min-height: 0; padding: 6px; }
.hmm-host { position: relative; flex: 1; min-height: 0; background: var(--cc-paper); border-radius: var(--cc-radius-xs); overflow: hidden; }
.hmm-host :deep(svg) { display: block; }
/* vertical colour ramp in the right margin (max at top, 0 at bottom) */
.hmm-host :deep(.hmm-vlegend) { position: absolute; top: 50%; right: 5px; transform: translateY(-50%);
  display: flex; flex-direction: column; align-items: center; gap: 3px; font-size: var(--cc-fs-2xs); line-height: 1; }
.hmm-host :deep(.hmm-vlegend .vl-ramp) { width: 11px; height: 90px; border-radius: var(--cc-radius-xs); border: 1px solid var(--cc-swatch-edge);
  /* COLOUR-OK: the yellow-to-red data ramp the dots are coloured by — a data scale, not chrome */
  background: linear-gradient(to top, #ffffcc, #ffeda0, #fed976, #feb24c, #fd8d3c, #fc4e2a, #e31a1c, #b10026); }
.hmm-host :deep(.hmm-vlegend .vl-cap) { font-weight: 600; }
.hmm-host :deep(.plot-title-overlay) { position: absolute; top: 4px; left: 8px; max-width: 70%; font-weight: 600;
  font-size: var(--cc-fs-sm); white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.cc-sel { font-size: var(--cc-fs-sm); }
/* .hmm-iconbtn → cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense */
.hmm-iconbtn:hover { color: var(--cc-text); border-color: var(--cc-border-hover); }
/* + .cc-empty .cc-empty-overlay (was a byte-identical copy of the same overlay empty in ClusterMapView + ClusterHeatmapPanel) */
.hmm-empty { padding: 1rem; }
.hmm-empty .pi { font-size: 1.4rem; opacity: 0.6; }
.hmm-empty p { margin: 0; font-size: var(--cc-fs-md); max-width: 22rem; }
</style>
