<!--
  UMAP interactive view (one entry in the interactive-view registry; see components/canvas/
  interactiveViews.ts). Self-contained: fetches the joint embedding for the selected image(s)
  (GET /api/plots/cluster-map → binary Float32 [x, y, clusterCode, popIdx] per point), renders a 2D-canvas
  scatter with a legend, and owns its own controls. Points can be coloured by CLUSTER (default),
  by POPULATION (membership of the picked cell-type pops → popIdx, resolved server-side) or by an
  image ATTRIBUTE (client-side uid→attr join) — "where do the tracked pops / treatments fall on the
  embedding" (docs/todo/UMAP_COLOUR_FACET_PLAN.md). Clustering is set-scope, so all selected images
  share one UMAP space; we fetch per image (tagging each point with its image) and concatenate.

  This is an INTERACTIVE plot (client/WebGL point cloud), distinct from SUMMARY plots (server-
  aggregated, drawn by PlotChart). It is hosted by the generic InteractivePanel, which gives it the
  CanvasPanel chrome — this component knows nothing about panels/canvas, only how to draw a UMAP.

  Props are the generic plot `context` (projectUid/imageUids/setUid/popType/suffix) plus `state` —
  the panel's persisted per-panel options bag (here just `labels`).
-->
<script setup lang="ts">
import { tooManyClustersToDraw, tooManyClustersText } from '../../utils/clusterLimit'
import { useDelayedLoading } from '../../composables/useDelayedLoading'
import { ref, computed, watch, onMounted, onBeforeUnmount, nextTick, useTemplateRef, toRaw } from 'vue'
import { observeBoxChanges } from '../../composables/usePlotResize'
import { resizePaint } from '../../utils/resizePaint'
import { rafCoalesce } from '../../utils/rafCoalesce'
import { splatDots, cssRgb, SPLAT_MIN, SPLAT_MAX_RD } from '../../plots/dotSplat'
import { letterboxFrame, type Frame, type FrameCell, type FrameRect } from '../../plots/frame'
import { useViewerStore } from '../../stores/viewer'
import PlotPointOutMark from './PlotPointOutMark.vue'
import { useLogStore } from '../../stores/log'
import { shownPopsStale } from '../../utils/clusterMeasure'
import { stalePopsCaption } from '../../utils/statUnitState'
import { getBuffer, getJson, queryList, tryApi } from '../../utils/api'
import { useProjectStore } from '../../stores/project'
import { useDataRefresh } from '../../composables/useDataRefresh'
import { imageUrlWithCaption, svgTextWithCaption, plotHostToImageURL, rasterPlotToImageURL, downloadDataUrl, downloadBlob, rowsToCsv,
         svgDoc, svgCircles, svgText, svgRect, downloadText, svgSizeWarning } from '../../plots/export'
import { paletteRange, POPULATION_PALETTE, type VisProps } from '../../plots/plot'
import { categoryColours } from '../../plots/categoryColours'
import { fitLabel, colourBarSvg } from '../../plots/valueColour'
import { valueBins } from '../../plots/valueBins'
import ColourBarLegend from './ColourBarLegend.vue'
import SearchSelect from '../SearchSelect.vue'
import { placeChips } from '../../plots/chipPlacement'
import { asinhSpread } from '../../plots/diffmapScale'
import { tkey, parseTkey } from '../../plots/series'
import { popWireToken } from '../../plots/popPositions'
import { debouncedLatest, latestRun } from '../../utils/debouncedLatest'
import { popDisplayLabels, popRowLabels, withOwnName } from '../../utils/popName'
import { setting, type PlotSettings } from '../../utils/plotSettings'
import type { SegmentationPops } from '../../plots/types'
import TeleportPopover from '../TeleportPopover.vue'
import SquarePlot from './SquarePlot.vue'
import PlotSpinner from './PlotSpinner.vue'
import { useVisualPanel } from '../../composables/useVisualPanel'
import { useRoute } from 'vue-router'
import type { ShownPop } from './cardsPanel'
import { axisTitle, type BehaviourAxes } from '../../utils/behaviourAxes'
import { plotTheme } from '../../plots/overlays'
import { usePlotDark } from '../../composables/usePlotDark'
import { PAPER, PAPER_INK, HALO_LIGHT, UNCLUSTERED, CLUSTER_GHOST, LABEL_EDGE } from '../../plots/fixedColours'

const props = defineProps<{
  projectUid: string; imageUids: string[]; setUid: string | null
  popType: 'clust' | 'trackclust' | 'region'; suffix: string
  // populations whose eye is on in the manager: colour their clusters in the pop colour, grey the
  // rest. Empty → plain colour-by-cluster. Live from the gating store via ClusterPlots' viewContext.
  shownPops?: ShownPop[]
  vis?: VisProps                 // canvas plot styling — we honour the dark-theme knob + the palette choice
  // colourBy: how to colour the embedding — 'cluster' (default), 'population' (membership of the picked
  // populations — colourPops tkeys), or 'attribute' (each point's image attribute — colourAttr).
  // facetBy: split into small multiples — 'none' (default), 'attribute' (facetAttr) or 'population'.
  // See docs/todo/UMAP_COLOUR_FACET_PLAN.md.
  // basis: the layout — the UMAP (default), or a track run's two named diffusion axes. Offered only
  // when the run recorded `axes` (docs/todo/TRACK_BEHAVIOUR_AXES_PLAN.md).
  // axisScale: diffusion axes only — 'spread' (default, asinh: plots/diffmapScale) or 'linear'.
  state: { labels?: boolean; basis?: 'umap' | 'diffmap'; axisScale?: 'spread' | 'linear'
           colourBy?: 'cluster' | 'population' | 'attribute' | 'feature'
           colourPops?: string[]; colourAttr?: string; colourFeature?: string
           facetBy?: 'none' | 'attribute' | 'population'; facetAttr?: string }
  // BIDIR PR #4b — the panel's `persistKey`, forwarded from InteractivePanel so this view can
  // filter Claude's point-out marks by `(family='cluster-map', plotId=<this>)`. Absent → no marker.
  plotId?: string
  axes?: BehaviourAxes | null   // the run's diffusion axis names (cluster context); absent on cell runs
  nameMap?: Record<string, string>   // the run's column → label map (`labelMap`), for the axis titles
  features?: string[]                // the columns the run clustered on — colour by feature offers these
}>()
const log = useLogStore()
const project = useProjectStore()
const colourBy = computed({ get: () => props.state.colourBy ?? 'cluster', set: v => (props.state.colourBy = v) })
const colourPops = computed<string[]>({ get: () => props.state.colourPops ?? [], set: v => (props.state.colourPops = v) })
const colourAttr = computed({ get: () => props.state.colourAttr ?? '', set: v => (props.state.colourAttr = v) })
// colour by a feature the run clustered on (speed, a marker, an HMM frequency): a per-point value the
// server appends to the map (`colourFeature`), drawn on the value ramp with a colour bar
const colourFeature = computed({ get: () => props.state.colourFeature ?? '', set: v => (props.state.colourFeature = v) })
const featureLabel = (f: string) => props.nameMap?.[f] ?? f
const featureGroups = computed(() => [{ options: (props.features ?? []).map(f => ({ value: f, label: featureLabel(f) })) }])
const useValue = computed(() => colourBy.value === 'feature' && !!colourFeature.value)
const facetBy = computed({ get: () => props.state.facetBy ?? 'none', set: v => (props.state.facetBy = v) })
const facetAttr = computed({ get: () => props.state.facetAttr ?? '', set: v => (props.state.facetAttr = v) })
// the population dimension (popIdx) is needed whenever EITHER colour OR facet is by population
const usePopIdx = computed(() => colourBy.value === 'population' || facetBy.value === 'population')
const labels = computed({ get: () => props.state.labels !== false, set: v => (props.state.labels = v) })
const hasAxes = computed(() => !!props.axes?.axes?.length)
// a saved diffmap choice on a run without axes falls back to the UMAP rather than drawing nothing
const basis = computed<'umap' | 'diffmap'>({
  get: () => (hasAxes.value && props.state.basis === 'diffmap' ? 'diffmap' : 'umap'),
  set: v => (props.state.basis = v) })
const axisScale = computed<'spread' | 'linear'>({
  get: () => (props.state.axisScale === 'linear' ? 'linear' : 'spread'),
  set: v => (props.state.axisScale = v) })
const layoutName = computed(() => (basis.value === 'diffmap' ? 'Diffusion axes' : 'UMAP'))
const xTitle = computed(() => (basis.value === 'diffmap' ? axisTitle(props.axes?.axes[0], 'DC1', props.nameMap) : ''))
const yTitle = computed(() => (basis.value === 'diffmap' ? axisTitle(props.axes?.axes[1], 'DC2', props.nameMap) : ''))
const pathTip = computed(() => {
  const c = props.axes?.root?.cluster
  return c == null ? '' : `Path position starts in cluster ${c}`
})
// show/hide the population legend — follows the picker's Legend option (vis.legend), like the other
// plots, rather than a UMAP-only toggle. Default on when no vis is supplied.
const showLegend = computed(() => props.vis?.legend !== false)
const unit = computed(() => (props.popType === 'trackclust' ? 'tracks' : 'cells'))

// `forceLight` flips to a light render for every export (on screen it follows the app scheme) —
// like the cluster panels. It re-themes the OVERLAYS (label chips, legend ink) + the composite ground,
// but deliberately NOT the WebGL scatter's own background (see `scatterGround`).
const forceLight = ref(false)
// On-screen scatter ground. Deliberately independent of `forceLight`: changing the base canvas's
// background prop fires an async re-render that races `exportCanvas` and snapshots a BLANK point
// cloud. The export goes light via the composite `bg` arg + transparent host instead
// (exactly like the gating cell, which never re-grounds its scatter for export).
const screenDark = usePlotDark()
const scatterGround = computed(() => plotTheme(screenDark.value).ground)
// the app scheme: drives the label chip / legend ink AND the composite ground used as
// the PNG background (points are drawn transparent, so this fill IS the exported ground).
const dark = computed(() => !forceLight.value && screenDark.value)
const ground = computed(() => plotTheme(dark.value).ground)
// cluster label chip: the ggplot `geom_label` look (white box, thin black border, black text) in BOTH
// themes — it reads on the dark on-screen ground AND the white PDF export (the old light-export chip
// was a dark box with white text, which didn't match the R figures). See geom_label_repel in
// plotClustersUMAPServer.R.
const labelStyle = computed(() => ({ color: PAPER_INK, background: HALO_LIGHT, borderColor: LABEL_EDGE }))
const legendInk = computed(() => plotTheme(dark.value).ink)
// legend box background follows the theme too — in light mode the dark ink sat on the app's dark
// panel surface (unreadable on the canvas); give it a light box so the pop names are legible.
const legendBg = computed(() => (dark.value ? 'transparent' : PAPER))

// default cluster colours = the population palette by sorted cluster id — the palette Julia's
// `category_colours` defaults to for tracks and movies. 12 colours, colour-blind safe to 8; past 12 it repeats
// and the cluster label chips carry identity. The pop-manager palette knob still overrides via
// paletteRange.
const PALETTE = POPULATION_PALETTE
// faint whole-cloud backdrop behind each facet — dark grey on the dark ground, light grey on the light
// (export) ground, so it always reads as a subtle "shape" layer rather than competing with the dots.
const ghostColour = () => (dark.value ? CLUSTER_GHOST.dark : CLUSTER_GHOST.light)
const points = ref<Float32Array | null>(null)   // display coordinates (diffmap: asinh-spread, plots/diffmapScale)
let rawPoints: Float32Array | null = null         // as stored — what the CSV exports
const categories = ref<Float32Array | null>(null)
const palette = ref<string[]>([])
const legend = ref<{ label: string; colour: string; n: number }[]>([])
// colour by feature: the ramp's range + ticks for the colour bar (null in every other mode)
const valueScale = ref<{ extent: [number, number]; ticks: { pos: number; label: string }[]; label: string } | null>(null)
const centroids = ref<{ label: string; x: number; y: number }[]>([])
// cluster count when it is over the drawing limit (utils/clusterLimit) — labels and legend are skipped
const tooManyClusters = ref(0)
const extents = ref({ xMin: 0, xMax: 1, yMin: 0, yMax: 1 })
const loading = ref(false)
// board idle (utils/plotReady): a board export / headless render waits on this load, not a guess; the
// same flag drives the wheel over a map that is being replaced (a big run takes seconds to arrive)
const showSpinner = useDelayedLoading(loading)
// Which run the drawn points belong to. On a run switch the host's pops (names, colours, cluster ids)
// change at once but the new embedding takes seconds; recolouring the OLD points with the NEW run's
// pops showed new labels over the old map, so the map looked identical between runs until it flipped.
// recolour() holds until the drawn data matches the requested run.
const runKey = computed(() => [props.projectUid, props.imageUids.join(','), props.popType, props.suffix, basis.value].join('|'))
let drawnKey = ''
const err = ref('')
const total = computed(() => (points.value ? points.value.length / 2 : 0))
// current on-screen plot box (px) — tracked so the label map matches the canvas one under resize
const boxW = ref(0), boxH = ref(0)
// data→px with a SINGLE uniform scale (letterboxed/centred), so the embedding stays isotropic — a UMAP
// warps if x and y stretch independently to fill a non-square box (e.g. after hiding the legend). Used
// by BOTH the dot canvas and the HTML labels so they stay aligned.
function mapPx(x: number, y: number, w: number, h: number): [number, number] {
  return rectMap({ px: 0, py: 0, pw: w, ph: h })(x, y)
}
// The data→px map for one rect, with the extents read ONCE: the paint loops call it per point, and
// re-reading the reactive `extents` (a proxy) per point made a 100k-point repaint several times slower.
function rectMap(r: { px: number; py: number; pw: number; ph: number }): (x: number, y: number) => [number, number] {
  const { xMin, xMax, yMin, yMax } = toRaw(extents.value)
  const xr = xMax > xMin ? xMax - xMin : 1, yr = yMax > yMin ? yMax - yMin : 1
  const sc = Math.min(r.pw / xr, r.ph / yr) || 0
  const ox = r.px + (r.pw - xr * sc) / 2, oy = r.py + (r.ph - yr * sc) / 2
  return (x, y) => [ox + (x - xMin) * sc, oy + (yMax - y) * sc]   // y flips (screen down)
}
// Centroid label chips, placed whole inside a WxH box and clear of each other (plots/chipPlacement) —
// a chip on a cluster at the edge used to hang off it and clip. The on-screen overlay and the SVG
// export share this, so the figure matches the panel. The size estimate is the bold label chip's
// 0.6·font per char + padding/border; on diffusion axes the titles' bands along the left and bottom
// edges are kept clear too.
const chipSize = (s: string, fsz: number) => ({ w: s.length * fsz * 0.6 + 10, h: fsz * 1.4 + 2 })
function placedChips(W: number, H: number, fsz: number): { label: string; x: number; y: number; w: number; h: number }[] {
  const cs = centroids.value.map(c => { const [x, y] = mapPx(c.x, c.y, W, H); return { label: c.label, x, y, ...chipSize(c.label, fsz) } })
  const band = fsz * 1.4 + 4
  const pos = placeChips(cs, W, H, { left: yTitle.value ? band : 0, bottom: xTitle.value ? band : 0 })
  return cs.map((c, i) => ({ ...c, ...pos[i] }))
}
const chipLabels = computed(() => (labels.value && facetBy.value === 'none' && boxW.value > 0
  ? placedChips(boxW.value, boxH.value, labelFont.value) : []))

// ── faceting: split points into small multiples by an attribute value / population ──────────────────
// facetBy='attribute' groups by each point's image attribute (facetAttr); 'population' by its popIdx;
// 'none' → one facet. All facets share the SAME extents + colour map (comparable), and a single legend.
const FACET_TITLE_H = 15   // px reserved at each cell's top for its title
// facets present in the data (first-appearance order; the 'n/a'/'other' catch-all sorts last). The
// per-point label source is precomputed once per pass (attr: per-IMAGE value; population: per-popIdx
// label) so this stays O(n), not O(n·images).
const facets = computed<{ label: string; idx: number[] }[]>(() => {
  const pts = points.value, img = pointImg.value
  if (!pts || facetBy.value === 'none') return [{ label: '', idx: [] }]   // idx unused when single
  const n = pts.length / 2
  const attrByImg = facetBy.value === 'attribute'
    ? props.imageUids.map(uid => project.imageAttr(uid)[facetAttr.value] || 'n/a') : null
  const popLabel = facetBy.value === 'population'
    ? colourPops.value.map(k => popLabelForKey(k)) : null
  const labelOf = (i: number): string => {
    if (attrByImg) return attrByImg[img?.[i] ?? -1] ?? 'n/a'
    if (popLabel) { const k = popIdxRef.value ? popIdxRef.value[i] : -1; return k >= 0 ? (popLabel[k] ?? 'other') : 'other' }
    return ''
  }
  const order: string[] = [], byLabel = new Map<string, number[]>()
  for (let i = 0; i < n; i++) {
    const l = labelOf(i)
    let a = byLabel.get(l); if (!a) { a = []; byLabel.set(l, a); order.push(l) }
    a.push(i)
  }
  const tail = (l: string) => (l === 'n/a' || l === 'other' ? 1 : 0)
  order.sort((a, b) => tail(a) - tail(b))
  return order.map(l => ({ label: l, idx: byLabel.get(l)! }))
})
const facetGrid = (nf: number) => { const cols = Math.ceil(Math.sqrt(nf)); return { cols, rows: Math.ceil(nf / cols) } }
// cell rect + inner plot sub-rect (below the title strip) for facet fi in a w×h box
function facetCell(fi: number, nf: number, w: number, h: number) {
  const { cols } = facetGrid(nf)
  const col = fi % cols, row = Math.floor(fi / cols)
  const cw = w / cols, ch = h / facetGrid(nf).rows
  const ox = col * cw, oy = row * ch, th = nf > 1 ? FACET_TITLE_H : 0, pad = nf > 1 ? 4 : 0
  return { ox, oy, cw, ch, px: ox + pad, py: oy + th, pw: cw - 2 * pad, ph: ch - th - pad }
}
// data→px into an arbitrary sub-rect, SHARED extents (uniform isotropic scale, letterboxed)
function mapRect(x: number, y: number, r: { px: number; py: number; pw: number; ph: number }): [number, number] {
  return rectMap(r)(x, y)
}
// A facet title wider than its cell is middle-shortened to it (#1770, same cut as the plot facet
// headers); the full name goes on hover. Bold, so the estimate is the label chip's 0.6·font per char.
const fitFacetTitle = (s: string, cellW: number, fsz: number) =>
  fitLabel(s, Math.max(fsz * 3, cellW - 8), t => t.length * fsz * 0.6, 'middle')
// facet titles as HTML overlay (CSS px), composited into the export like the centroid labels/legend
const facetTitles = computed(() => {
  const fs = facets.value
  if (facetBy.value === 'none' || fs.length <= 1) return []
  return fs.map((f, fi) => { const c = facetCell(fi, fs.length, boxW.value, boxH.value)
    const label = fitFacetTitle(f.label, c.cw, labelFont.value)
    return { label, full: label === f.label ? undefined : f.label, x: c.ox + c.cw / 2, y: c.oy + 1 } })
})

// ── 2D dot render (no WebGL) ──────────────────────────────────────────────────────────────────────
// Draw each point via the SAME data→px map as the labels (lx/ly), so cluster labels sit exactly on
// their dots — regl-scatterplot's aspectRatio fill drifted from the HTML-stretched labels. Colour by
// category (palette index), bucketed so fillStyle is set once per cluster.
const dotsEl = useTemplateRef<HTMLCanvasElement>('dotsEl')
// the square plot box — ALWAYS rendered (unlike the canvas, which is behind v-if until data loads), so
// the ResizeObserver attaches at mount and resizes actually fire redraw (the "labels don't reposition"
// bug: the observer was on the conditional canvas and never attached when the panel started empty).
const plotBoxEl = useTemplateRef<HTMLElement>('plotBoxEl')
let dctx: CanvasRenderingContext2D | null = null
let dro: ResizeObserver | null = null
// point radius + opacity follow the pop-manager knobs (vis.pointSize / vis.pointOpacity); the redraw
// watch below fires when they change so the canvas repaints without a refetch.
const dotR = computed(() => Math.max(0.5, props.vis?.pointSize ?? 2))
const dotAlpha = computed(() => Math.min(1, Math.max(0.05, props.vis?.pointOpacity ?? 0.9)))
const TAU = Math.PI * 2
// draw one filled circle (fillStyle is set by the caller, once per colour bucket)
function dot(c: CanvasRenderingContext2D, px: number, py: number, r: number) {
  c.beginPath(); c.arc(px, py, r, 0, TAU); c.fill()
}
// centroid labels + facet titles scale with the pop-manager font-size slider (vis.fontSize)
const labelFont = computed(() => props.vis?.fontSize ?? 11)
// paint point indices `idx` (all points when null) through `toPx`, bucketed by category so fillStyle
// is set once per colour. Everything reactive is read once up front, not per point.
function paintInto(c: CanvasRenderingContext2D, pts: Float32Array, idx: number[] | null,
                   toPx: (x: number, y: number) => [number, number], r: number) {
  const cats = toRaw(categories.value)!, pal = palette.value
  const groups: number[][] = pal.map(() => [])
  if (idx) for (const i of idx) { const g = groups[cats[i]]; if (g) g.push(i) }
  else for (let i = 0, n = pts.length / 2; i < n; i++) { const g = groups[cats[i]]; if (g) g.push(i) }
  for (let gi = 0; gi < pal.length; gi++) {
    const g = groups[gi]; if (!g.length) continue
    c.fillStyle = pal[gi]
    for (const i of g) { const [px, py] = toPx(pts[2 * i], pts[2 * i + 1]); dot(c, px, py, r) }
  }
}
// A large cloud (600k cells) is the SAME dots in the same order, stamped into one image (plots/dotSplat):
// an arc per point cost ~0.7 s per paint there, and ~2.7 s faceted (the ghost redraws the whole cloud per
// facet; stamped, it is laid once per cell). Below SPLAT_MIN, past SPLAT_MAX_RD (a hi-res export's big disks), or with no offscreen, the arcs stay.
function splatPaint(c: CanvasRenderingContext2D, w: number, h: number, pts: Float32Array, cats: Float32Array,
                    pal: string[], fs: { idx: number[] }[] | null, r: number, alpha: number): boolean {
  const n = pts.length / 2
  if ((fs ? n * (fs.length + 1) : n) < SPLAT_MIN || r * c.getTransform().a > SPLAT_MAX_RD) return false
  const rgb = pal.map(p => cssRgb(c, p)), ghost = cssRgb(c, ghostColour())
  return splatDots(c, w, h, r, (dot, layer) => {
    const each = (toPx: (x: number, y: number) => [number, number], idx: number[] | null) => {
      const groups: number[][] = pal.map(() => [])
      if (idx) for (const i of idx) { const g = groups[cats[i]]; if (g) g.push(i) }
      else for (let i = 0; i < n; i++) { const g = groups[cats[i]]; if (g) g.push(i) }
      for (let gi = 0; gi < pal.length; gi++) for (const i of groups[gi]) {
        const [px, py] = toPx(pts[2 * i], pts[2 * i + 1]); dot(px, py, rgb[gi])
      }
    }
    if (!fs) { each(rectMap({ px: 0, py: 0, pw: w, ph: h }), null); return }
    // the ghost is the same cloud in every cell (cells share one size, so a cell's map is the first one
    // moved): stamped once, laid into each cell before that cell's own points
    const c0 = facetCell(0, fs.length, w, h)
    const ghostAt = layer(c0.pw, c0.ph, d => {
      const toPx = rectMap({ px: 0, py: 0, pw: c0.pw, ph: c0.ph })
      for (let i = 0; i < n; i++) { const [px, py] = toPx(pts[2 * i], pts[2 * i + 1]); d(px, py, ghost) }
    })
    for (let fi = 0; fi < fs.length; fi++) {
      const cell = facetCell(fi, fs.length, w, h)
      ghostAt(cell.px, cell.py)
      each(rectMap(cell), fs[fi].idx)
    }
  }, { alpha })
}
function paintDots(c: CanvasRenderingContext2D, w: number, h: number) {
  const pts = toRaw(points.value), cats = toRaw(categories.value), pal = palette.value
  if (!pts || !cats || !pal.length) return
  const alpha = dotAlpha.value, r = dotR.value
  const fs = facets.value
  const single = facetBy.value === 'none' || fs.length <= 1
  if (splatPaint(c, w, h, pts, cats, pal, single ? null : fs, r, alpha)) return
  c.globalAlpha = alpha
  if (single) {
    paintInto(c, pts, null, rectMap({ px: 0, py: 0, pw: w, ph: h }), r)
  } else {
    const n = pts.length / 2
    for (let fi = 0; fi < fs.length; fi++) {
      const toPx = rectMap(facetCell(fi, fs.length, w, h))
      // GHOST: the whole cloud in faint grey behind each facet, so the UMAP shape stays legible and
      // facets are comparable (you see where this facet's points sit within the full embedding).
      c.globalAlpha = alpha; c.fillStyle = ghostColour()
      for (let i = 0; i < n; i++) { const [px, py] = toPx(pts[2 * i], pts[2 * i + 1]); dot(c, px, py, r) }
      paintInto(c, pts, fs[fi].idx, toPx, r)
    }
  }
  c.globalAlpha = 1
}
// the box the canvas was last painted at: the observer also reports a change the paint already met (the
// legend appearing with the data reflows the box before the frame's paint reads it), and repainting that
// is a second whole-cloud paint for nothing
let painted = ''
function redraw() {
  const el = dotsEl.value; if (!el) return
  if (!dctx) dctx = el.getContext('2d')
  if (!dctx) return
  const dpr = window.devicePixelRatio || 1
  const w = el.clientWidth, h = el.clientHeight
  boxW.value = w; boxH.value = h   // keep the label map in sync with the canvas box
  painted = `${w}x${h}@${dpr}`
  el.width = Math.max(1, w * dpr); el.height = Math.max(1, h * dpr)
  dctx.setTransform(dpr, 0, 0, dpr, 0, 0)
  dctx.clearRect(0, 0, w, h)
  paintDots(dctx, w, h)
}
// A content change paints at once; a resize step paints live only while painting is cheap, else the
// browser stretches the old bitmap until the drag settles (utils/resizePaint). The box is square
// (SquarePlot), so the stretch keeps the embedding isotropic and the labels — which follow boxW/boxH
// on EVERY step — stay on their dots.
const painter = resizePaint(redraw)
// one paint per frame however many watchers ask in it: a refetch changes the points, the colours AND the
// facets, and each used to queue its own whole-cloud paint
const paintSoon = rafCoalesce(() => painter.paint())
const repaint = () => paintSoon.schedule()
function onBoxResize() {
  const el = dotsEl.value
  if (el) { boxW.value = el.clientWidth; boxH.value = el.clientHeight }
  if (el && painted === `${el.clientWidth}x${el.clientHeight}@${window.devicePixelRatio || 1}`) return
  painter.resized()
}
// hi-res export: re-paint at scale× onto an offscreen canvas (crisp; a 2D canvas can't clip)
async function exportDots(scale: number): Promise<HTMLCanvasElement | null> {
  const el = dotsEl.value; if (!el) return null
  const w = el.clientWidth, h = el.clientHeight; if (!w || !h) return null
  const off = document.createElement('canvas')
  off.width = Math.max(1, Math.round(w * scale)); off.height = Math.max(1, Math.round(h * scale))
  const octx = off.getContext('2d'); if (!octx) return null
  octx.setTransform(scale, 0, 0, scale, 0, 0)
  paintDots(octx, w, h)
  return off
}

// per-point cluster codes + their tallies, kept so highlighting recolours without refetching.
const codesRef = ref<Float32Array | null>(null)
let countsMap = new Map<number, number>()
let distinctCodes: number[] = []
let sumX = new Map<number, number>(), sumY = new Map<number, number>()   // per-cluster centroid sums
// per-point POPULATION index (colour-by-population; -1 = in none of the picked pops) and per-point
// IMAGE index into props.imageUids (colour-by-attribute joins this → the image's attr client-side).
const popIdxRef = ref<Float32Array | null>(null)
const pointImg = ref<Uint16Array | null>(null)   // reactive so facets/attr colouring recompute on load
// BIDIR PR #4b Slice B — per-point label id (cell label_id for `clust`; track_id for `trackclust`),
// read from the `withLabels=1` wire. Enables per-point subscription to pickHighlight (Decision 19)
// without a second round-trip.
const labelsRef = ref<Float32Array | null>(null)
// per-point `colourFeature` value (NaN = none), present only while colouring by feature
const valuesRef = ref<Float32Array | null>(null)

// ── colour-by pickers (populations + image attributes), reusing the shared endpoints/helpers ────────
// colour + facet controls live in ONE options popover (the bar gets crowded, esp. docked on the board)
const optsOpen = ref(false)
const optsBtn = useTemplateRef<HTMLElement>('optsBtn')
// populations available to colour by — GRANULARITY-matched to the embedding (trackclust → track-grained
// pops, clust → cell-grained), clusters excluded (we colour by the INPUT cell-type pops, not the
// clusters). Same /api/plots/populations picker the summary canvas uses.
const popGroups = ref<SegmentationPops[]>([])
// latest-wins: a quick image / set / popType switch fires this per switch, and the earlier reply
// arriving last would list the previous selection's populations in the picker
const popGroupsLoader = latestRun<string>(async (url, isCurrent, signal) => {
  let groups: SegmentationPops[]
  try { groups = await getJson<SegmentationPops[]>(url, { signal }) ?? [] } catch { groups = [] }
  if (isCurrent()) popGroups.value = groups
})
function loadPopGroups(): Promise<void> {
  if (!props.projectUid || !props.imageUids.length) { popGroupsLoader.cancel(); popGroups.value = []; return Promise.resolve() }
  const p = new URLSearchParams({ projectUid: props.projectUid, popType: props.popType,
    popScope: props.popType === 'trackclust' ? 'tracks' : 'cells', includeClusters: 'false' })
  if (props.setUid) { p.set('setUid', props.setUid); p.set('imageUids', props.imageUids.join(',')) }
  else p.set('imageUid', props.imageUids[0])
  return popGroupsLoader.run(`/api/plots/populations?${p}`)
}
// attributes available to colour by — derived from the SAME client-side source (project store) the
// colouring reads, so the picker can't offer an attr we can't resolve (and needs no setUid, unlike
// GET /api/plots/attrs — which left the picker empty when the set wasn't the active one).
const attrs = computed(() => project.imageAttrsFor(props.imageUids))
// a colour-pop is stored as a tkey (popType::valueName+pop); the endpoint wants "popType~vnPrefixedPath"
const popToken = (key: string) => popWireToken(parseTkey(key))
// the colour-pops' paths, labelled together: two sharing a name (every tracked pop is `_tracked`) by
// as much of their path as tells them apart
const colourPopLabels = computed(() => popDisplayLabels(colourPops.value.map(k => parseTkey(k).pop)))
// the pop list's rows, per segmentation group (the group header names the segmentation)
const groupPopLabels = computed(() => popGroups.value.map(g => popRowLabels(g.populations)))
const popLabelForKey = (key: string) => {
  const t = parseTkey(key)
  const grp = popGroups.value.find(g => g.valueName === t.valueName)
  const nm = withOwnName(colourPopLabels.value.get(t.pop) ?? popDisplayLabels([t.pop]).get(t.pop)!,
                         grp?.populations.find(pp => pp.path === t.pop)?.name)
  return `${t.valueName}·${nm}`
}
const togglePop = (vn: string, pop: string, pt: string) => {
  const k = tkey(pt, vn, pop), cur = colourPops.value
  colourPops.value = cur.includes(k) ? cur.filter(x => x !== k) : [...cur, k]
}
const isPopOn = (vn: string, pop: string, pt: string) => colourPops.value.includes(tkey(pt, vn, pop))

// Generic key→colour path shared by colour-by-population and colour-by-attribute: colour each point by
// an integer key (popIdx, or an attribute-value index), grey the "unassigned" bucket (key < 0), and
// build the legend + centroids from the keys present. Honours the pop-manager palette choice
// (paletteRange). Keeps ONE colouring impl instead of a bespoke one per mode.
function recolourByKey(keyArr: ArrayLike<number>, labelFor: (k: number) => string, unassignedLabel: string) {
  const pts = points.value; if (!pts) return
  const n = keyArr.length
  const counts = new Map<number, number>(), sX = new Map<number, number>(), sY = new Map<number, number>()
  for (let i = 0; i < n; i++) {
    const k = keyArr[i]
    counts.set(k, (counts.get(k) ?? 0) + 1)
    sX.set(k, (sX.get(k) ?? 0) + pts[2 * i]); sY.set(k, (sY.get(k) ?? 0) + pts[2 * i + 1])
  }
  const distinct = [...counts.keys()].sort((a, b) => a - b)   // -1 (unassigned) sorts first
  const pal = (props.vis ? paletteRange(props.vis, distinct.filter(k => k >= 0).length) : null) ?? PALETTE
  const idxOf = new Map<number, number>(), colourFor = new Map<number, string>()
  let pi = 0
  distinct.forEach((k, i) => { idxOf.set(k, i); colourFor.set(k, k < 0 ? UNCLUSTERED : pal[pi++ % pal.length]) })
  const cats = new Float32Array(n)
  for (let i = 0; i < n; i++) cats[i] = idxOf.get(keyArr[i])!
  palette.value = distinct.map(k => colourFor.get(k)!)
  categories.value = cats
  legend.value = distinct.map(k => ({ label: k < 0 ? unassignedLabel : labelFor(k), colour: colourFor.get(k)!, n: counts.get(k)! }))
  centroids.value = distinct.filter(k => k >= 0)
    .map(k => ({ label: labelFor(k), x: sX.get(k)! / counts.get(k)!, y: sY.get(k)! / counts.get(k)! }))
}

// colour-by-attribute: build a per-point key from each point's image attribute value (distinct values
// → 0..m-1, empty → -1), then colour by key. Uses the client-side uid→attr join (project store).
function recolourByAttr() {
  const img = pointImg.value, pts = points.value
  if (!img || !pts) return
  const vals: string[] = [], keyOf = new Map<string, number>()
  const key = new Int32Array(pts.length / 2)
  for (let i = 0; i < key.length; i++) {
    const v = project.imageAttr(props.imageUids[img[i]] ?? '')[colourAttr.value] ?? ''
    if (!v) { key[i] = -1; continue }
    let k = keyOf.get(v); if (k === undefined) { k = vals.length; vals.push(v); keyOf.set(v, k) }
    key[i] = k
  }
  recolourByKey(key, k => vals[k], 'n/a')
}

// (re)compute the per-point colours + legend. Population / attribute modes go through the generic
// key path; cluster mode keeps its shownPops-aware behaviour (colour each cluster by the population
// that owns it and grey the rest; otherwise plain colour-by-cluster).
// colour-by-feature: each point on the value ramp, binned (plots/valueBins) so the categorical painter
// and its SVG export draw it unchanged; a point with no value is grey, and the colour bar names the range
function recolourByValue(vals: Float32Array) {
  const b = valueBins(vals, UNCLUSTERED)
  palette.value = b.palette
  categories.value = b.cats
  legend.value = []
  centroids.value = []
  valueScale.value = b.extent ? { extent: b.extent, ticks: b.ticks, label: featureLabel(colourFeature.value) } : null
}

function recolour() {
  if (drawnKey !== runKey.value) return   // the old run's points are still up — keep their own colours
  valueScale.value = null
  // until a feature is picked and its values are in, the map stays coloured by cluster
  if (useValue.value && valuesRef.value) { recolourByValue(valuesRef.value); return }
  if (colourBy.value === 'population') {
    const pk = popIdxRef.value
    if (pk) recolourByKey(pk, k => popLabelForKey(colourPops.value[k] ?? ''), 'other')
    return
  }
  if (colourBy.value === 'attribute') { recolourByAttr(); return }
  const codes = codesRef.value
  if (!codes) return
  const counts = countsMap, distinct = distinctCodes
  const colourFor = new Map<number, string>(), idxOf = new Map<number, number>()
  const pops = props.shownPops ?? []
  const nClusters = distinct.filter(c => c >= 0).length
  tooManyClusters.value = pops.length === 0 && tooManyClustersToDraw(nClusters) ? nClusters : 0
  if (pops.length > 0) {
    const clusterColour = new Map<number, string>()
    for (const p of pops) for (const id of p.clusterIds) clusterColour.set(id, p.colour)
    distinct.forEach((c, i) => { idxOf.set(c, i); colourFor.set(c, clusterColour.get(c) ?? UNCLUSTERED) })
    const popNames = popRowLabels(pops)
    const popN = pops.map((p, i) => ({ label: popNames[i]!, colour: p.colour,
      n: p.clusterIds.reduce((s, id) => s + (counts.get(id) ?? 0), 0) }))
    const shownIds = new Set(pops.flatMap(p => p.clusterIds))
    const otherN = distinct.filter(c => !shownIds.has(c)).reduce((s, c) => s + (counts.get(c) ?? 0), 0)
    legend.value = otherN ? [...popN, { label: 'other', colour: UNCLUSTERED, n: otherN }] : popN
  } else {
    // colour-by-cluster: honour the pop manager's palette choice (vis.palette / userColors — e.g.
    // "distinct"); fall back to the built-in PALETTE for the default 'standard' (paletteRange → null).
    // THE category rule (plots/categoryColours.ts): every cluster keeps its own palette slot by sorted
    // id, populations or not — what the movie does
    const pal = (props.vis ? paletteRange(props.vis, distinct.filter(c => c >= 0).length) : null) ?? PALETTE
    const byCluster = categoryColours(distinct.filter(c => c >= 0), pal)
    distinct.forEach((c, i) => { idxOf.set(c, i); colourFor.set(c, c < 0 ? UNCLUSTERED : byCluster.get(String(c))!) })
    legend.value = tooManyClustersToDraw(nClusters) ? [] : distinct.map(c => ({ label: c < 0 ? 'unclustered' : `cluster ${c}`, colour: colourFor.get(c)!, n: counts.get(c)! }))
  }
  const cats = new Float32Array(codes.length)
  for (let i = 0; i < codes.length; i++) cats[i] = idxOf.get(codes[i])!
  palette.value = distinct.map(c => colourFor.get(c)!)
  categories.value = cats
  // labels at centroids: pop NAMES (at each pop's centroid) when pops are shown, else cluster numbers
  if (pops.length > 0) {
    const names = popRowLabels(pops)   // as the legend names them
    centroids.value = pops.map((p, i) => {
      let sx = 0, sy = 0, nn = 0
      for (const id of p.clusterIds) { sx += sumX.get(id) ?? 0; sy += sumY.get(id) ?? 0; nn += counts.get(id) ?? 0 }
      return nn > 0 ? { label: names[i]!, x: sx / nn, y: sy / nn } : null
    }).filter((c): c is { label: string; x: number; y: number } => c !== null)
  } else if (tooManyClusters.value) {
    centroids.value = []
  } else {
    centroids.value = distinct.filter(c => c >= 0)
      .map(c => ({ label: `${c}`, x: sumX.get(c)! / counts.get(c)!, y: sumY.get(c)! / counts.get(c)! }))
  }
}

// Every refetch goes through ONE latest-wins scheduler: ticking several populations in a row (each
// changes `colourPops`) is one fetch of the last pick, and a fetch a newer pick superseded never paints.
// A large map is a multi-MB body per image, so firing per tick queued seconds of stale redraws.
// `loading` follows the scheduler, so a queued refetch already reads as busy (an export waits for it)
const loader = debouncedLatest<void>((_a, isCurrent, signal) => fetchMap(isCurrent, signal),
  { wait: 200, onState: st => { loading.value = st !== 'idle' } })
function load() { loader.schedule() }
// `signal` aborts the per-image requests once a newer map is due; the catch's `isCurrent()` check
// keeps the abort from reading as an error
async function fetchMap(isCurrent: () => boolean, signal?: AbortSignal) {
  err.value = ''
  const key = runKey.value
  if (!props.projectUid || !props.imageUids.length) { points.value = null; rawPoints = null; codesRef.value = null; legend.value = []; centroids.value = []; return }
  try {
    // wire = flat Float32 [x, y, clusterCode, popIdx, label] per point (20 B via `withLabels=1`). We
    // fetch per image (so we can tag each point with its image → colour/facet by attribute) and
    // concatenate. colourPops (only in population mode) asks the server to resolve per-point
    // membership → popIdx. `label` = cell label_id (`clust`) or track_id (`trackclust`), read
    // alongside x/y so a per-point subscription to pickHighlight/trackHighlight (BIDIR PR #4b
    // Decision 19) can find the highlighted points without a second round-trip.
    const cp = usePopIdx.value ? colourPops.value.map(popToken).filter(Boolean) : []
    const feat = useValue.value ? colourFeature.value : ''
    const stride = feat ? 6 : 5
    const parts: { f: Float32Array; ui: number }[] = []
    for (let ui = 0; ui < props.imageUids.length; ui++) {
      const q = new URLSearchParams({ projectUid: props.projectUid, imageUid: props.imageUids[ui], popType: props.popType,
                                      suffix: props.suffix, basis: basis.value, withLabels: '1' })
      // every image reads the run of the set-order first image, the heatmap's anchor (server resolves it)
      if (props.setUid) { q.set('setUid', props.setUid); q.set('imageUids', queryList(props.imageUids)) }
      if (cp.length) q.set('colourPops', queryList(cp))
      if (feat) q.set('colourFeature', feat)
      const r = await tryApi(getBuffer(`/api/plots/cluster-map?${q}`, { signal }))
      if (!isCurrent()) return
      if (!r.ok) continue
      const f = new Float32Array(r.data)
      if (!isCurrent()) return
      parts.push({ f, ui })
    }
    const n = parts.reduce((a, p) => a + Math.floor(p.f.length / stride), 0)
    drawnKey = key
    if (n === 0) {
      points.value = null; rawPoints = null; categories.value = null; legend.value = []; centroids.value = []
      err.value = basis.value === 'diffmap'
        ? `No diffusion axes at suffix “${props.suffix}”. Re-run the track clustering.`
        : `No UMAP at suffix “${props.suffix}”. Run clustering with “Calculate UMAP” enabled.`
      return
    }
    const pts = new Float32Array(n * 2), codes = new Float32Array(n), popIdx = new Float32Array(n)
    const labs = new Float32Array(n)
    const vals = feat ? new Float32Array(n) : null
    const img = new Uint16Array(n)   // per-point image index (colour/facet by attribute, the highlight bag)
    let i = 0
    for (const { f, ui } of parts) for (let k = 0; k + stride <= f.length; k += stride, i++) {
      pts[2 * i] = f[k]; pts[2 * i + 1] = f[k + 1]
      codes[i] = f[k + 2]; popIdx[i] = f[k + 3]
      labs[i] = f[k + 4]
      if (vals) vals[i] = f[k + 5]
      img[i] = ui
    }
    rawPoints = pts
    codesRef.value = codes
    popIdxRef.value = popIdx
    pointImg.value = img
    labelsRef.value = labs
    valuesRef.value = vals
    countsMap = new Map<number, number>()
    for (let i = 0; i < n; i++) countsMap.set(codes[i], (countsMap.get(codes[i]) ?? 0) + 1)
    distinctCodes = [...countsMap.keys()].sort((a, b) => a - b)
    applyDisplay()
  } catch (e) {
    if (!isCurrent()) return
    // a failed run switch must not leave the previous run's map up as if it were this one
    if (drawnKey !== key) { points.value = null; rawPoints = null; codesRef.value = null; legend.value = []; centroids.value = [] }
    err.value = e instanceof Error ? e.message : String(e)
    log.error(`${layoutName.value}: ${err.value}`, { source: 'cluster' })
  }
}

// raw → display coordinates, extents and centroid sums, then recolour. Diffusion axes crowd most
// tracks into one corner on a linear scale, so by default they are spread for display. Re-run on an
// axis-scale flip without refetching.
function applyDisplay() {
  const pts = rawPoints, codes = codesRef.value
  if (!pts || !codes) return
  const n = codes.length
  const disp = basis.value === 'diffmap' && axisScale.value === 'spread' ? asinhSpread(pts) : pts
  let xMin = Infinity, xMax = -Infinity, yMin = Infinity, yMax = -Infinity
  for (let i = 0; i < n; i++) {
    const x = disp[2 * i], y = disp[2 * i + 1]
    if (x < xMin) xMin = x; if (x > xMax) xMax = x
    if (y < yMin) yMin = y; if (y > yMax) yMax = y
  }
  const px = (xMax - xMin || 1) * 0.04, py = (yMax - yMin || 1) * 0.04
  extents.value = { xMin: xMin - px, xMax: xMax + px, yMin: yMin - py, yMax: yMax + py }
  points.value = disp
  // per-cluster centroid sums (recolour turns these into cluster-number or pop-name labels)
  sumX = new Map<number, number>(); sumY = new Map<number, number>()
  for (let i = 0; i < n; i++) {
    const c = codes[i]; if (c < 0) continue
    sumX.set(c, (sumX.get(c) ?? 0) + disp[2 * i]); sumY.set(c, (sumY.get(c) ?? 0) + disp[2 * i + 1])
  }
  recolour()
}
watch(axisScale, applyDisplay)

watch([() => props.projectUid, () => props.imageUids.join(','), () => props.popType, () => props.suffix, basis],
  () => { load(); loadPopGroups() })
useDataRefresh(() => props.imageUids, load)   // refetch when a task finishes on one of THESE images
// highlight a pop / tick clusters / rename or recolour a pop → recolour from cached codes (no refetch).
// The name is in the key: the legend and the centroid labels read it.
watch(() => JSON.stringify((props.shownPops ?? []).map(p => [p.name, p.colour, p.clusterIds])), recolour)
// re-colour when the pop manager's palette choice changes (e.g. standard → distinct)
watch(() => [props.vis?.palette, props.vis?.userColors], recolour)
// colour-by: switching to population needs the per-point popIdx (refetch); cluster/attribute just
// recolour from cached data. Changing the picked populations refetches (server resolves membership).
// colour-by re-colours from cached data; the fetch (for popIdx) is driven by usePopIdx below, so this
// avoids a double load when switching to population also flips usePopIdx.
watch(colourBy, () => recolour())
watch(() => colourPops.value.join(','), () => { if (usePopIdx.value) load() })
watch(colourAttr, () => { if (colourBy.value === 'attribute') recolour() })
// colour by feature needs the values from the server: refetch when it turns on/off or the feature changes
watch([useValue, colourFeature], () => { if (useValue.value || valuesRef.value) load() })
// usePopIdx flips (colour OR facet by population toggled on/off) → refetch to get/drop popIdx
watch(usePopIdx, () => load())
// facet controls only re-partition + redraw (no refetch, except the popIdx case above); attribute
// faceting reads the store-derived facets computed, so a redraw is enough
watch([facetBy, facetAttr, facets], repaint)
// lazily fill the population picker when population mode (colour or facet) is first entered
watch(usePopIdx, v => { if (v && !popGroups.value.length) loadPopGroups() }, { immediate: true })
// redraw the 2D dots when the data / colouring / extents change; also on theme flip (the facet ghost
// backdrop is theme-coloured — dark grey on dark, light grey on light/export)
watch([points, categories, palette, extents], repaint, { deep: true })
watch(dark, repaint)
// styling knobs that only affect the canvas paint (no refetch): point size + opacity
watch([() => props.vis?.pointSize, () => props.vis?.pointOpacity], repaint)
onMounted(() => {
  load(); loader.flush()   // the first map needs no debounce
  // observe the STABLE square box (present from mount) so a panel resize always repaints + repositions
  // the HTML labels/titles (which read boxW/boxH, set on every step by onBoxResize)
  if (plotBoxEl.value) dro = observeBoxChanges(plotBoxEl.value, onBoxResize)
  repaint()
})
onBeforeUnmount(() => { dro?.disconnect(); dro = null; painter.cancel(); paintSoon.cancel(); loader.cancel(); popGroupsLoader.cancel() })

// the shown populations colour the map in cluster colouring, and by feature until its values are in
// (`recolour`); the colour-by picks are never cluster ones
const stalePops = computed(() => (colourBy.value === 'cluster' || (colourBy.value === 'feature' && !(useValue.value && valuesRef.value))
  ? shownPopsStale(props.shownPops) : undefined))
const captioned = (url: string | null) => imageUrlWithCaption(url, stalePopsCaption(stalePops.value), plotEl.value?.clientWidth ?? 0)

// ── export (surfaced by the host InteractivePanel via defineExpose) ──
// PNG composites the 2D dot canvas + the HTML labels/legend (plots/export.ts); CSV is x,y,cluster.
const plotEl = useTemplateRef<HTMLElement>('plotEl')
// re-render the dots at export resolution so the cloud is crisp (not a 2×-upscaled 1× canvas)
const hiRes = async (cv: HTMLCanvasElement, scale: number) =>
  cv === dotsEl.value ? (await exportDots(scale)) : null
function exportAs(kind: string) {
  const stem = `${basis.value}_${props.suffix}`.replace(/[^\w.-]+/g, '_')
  if (kind === 'png') {   // light like every export: flip the overlays, then rasterise over the white ground
    forceLight.value = true
    return nextTick().then(() => plotHostToImageURL(plotEl.value, ground.value, { hiRes })).then(captioned)
      .then(url => url && downloadDataUrl(`${stem}.png`, url)).finally(() => { forceLight.value = false })
  }
  else if (kind === 'svg') {
    const svg = exportSvg()
    if (svg) {
      const warn = svgSizeWarning(svg, `${layoutName.value} (${total.value.toLocaleString()} ${unit.value})`)
      if (warn) log.warn(warn, { source: 'cluster' })
      downloadText(`${stem}.svg`, svg, 'image/svg+xml')
    }
  }
  else if (kind === 'csv') {
    const pts = rawPoints, codes = codesRef.value
    if (!pts || !codes) return
    const rows = Array.from({ length: codes.length }, (_, i) =>
      ({ x: pts[2 * i], y: pts[2 * i + 1], cluster: codes[i] < 0 ? '' : codes[i] }))
    downloadBlob(`${stem}.csv`, new Blob([rowsToCsv(rows)], { type: 'text/csv' }))
  }
}

// TRUE-VECTOR SVG export (docs/PLOTS.md): re-emit the SAME colour-bucketed dots as `<circle>`s grouped
// by cluster/population — one `<g fill=…>` per group, so selecting a group in Illustrator and changing
// its fill recolours that whole cluster at once. Uses the identical mapPx/mapRect maps + facet layout as
// the on-screen paint, so the vector output matches the canvas 1:1. Always light-themed (figure on white).
function exportSvg(): string {
  const pts = points.value, cats = categories.value, pal = palette.value
  if (!pts || !cats || !pal.length) return ''
  const S = Math.round(boxH.value || boxW.value || 600)   // square plot area (vector = resolution-free)
  const LW = (showLegend.value && (legend.value.length || valueScale.value)) ? 150 : 0
  const alpha = dotAlpha.value, r = dotR.value, fsz = labelFont.value
  const ghostLight = CLUSTER_GHOST.light
  // ggplot geom_label look: white box + thin dark border + dark text (matches labelStyle, both themes)
  const chip = (px: number, py: number, s: string): string => {
    const { w, h } = chipSize(s, fsz)
    return svgRect(px - w / 2, py - h / 2, w, h, { fill: PAPER, stroke: LABEL_EDGE, width: 0.8, rx: 3, opacity: 0.9 }) +
           svgText(px, py + fsz * 0.35, s, { fill: PAPER_INK, size: fsz, anchor: 'middle', weight: 700 })
  }
  let body = ''
  const fs = facets.value
  if (facetBy.value === 'none' || fs.length <= 1) {
    const n = pts.length / 2, groups: number[][] = pal.map(() => [])
    const toPx = rectMap({ px: 0, py: 0, pw: S, ph: S })
    for (let i = 0; i < n; i++) { const g = groups[cats[i]]; if (g) g.push(i) }
    for (let gi = 0; gi < pal.length; gi++) {
      const g = groups[gi]; if (!g.length) continue
      body += svgCircles(g.map(i => toPx(pts[2 * i], pts[2 * i + 1])),
                         { fill: pal[gi], opacity: alpha, r, label: legend.value[gi]?.label })
    }
    if (labels.value) for (const c of placedChips(S, S, fsz)) body += chip(c.x, c.y, c.label)
  } else {
    const n = pts.length / 2
    for (let fi = 0; fi < fs.length; fi++) {
      const cell = facetCell(fi, fs.length, S, S), toPx = rectMap(cell)
      const ghost: [number, number][] = []
      for (let i = 0; i < n; i++) ghost.push(toPx(pts[2 * i], pts[2 * i + 1]))
      body += svgCircles(ghost, { fill: ghostLight, opacity: alpha, r, label: 'ghost' })
      const groups: number[][] = pal.map(() => [])
      for (const i of fs[fi].idx) { const g = groups[cats[i]]; if (g) g.push(i) }
      for (let gi = 0; gi < pal.length; gi++) {
        const g = groups[gi]; if (!g.length) continue
        body += svgCircles(g.map(i => toPx(pts[2 * i], pts[2 * i + 1])),
                           { fill: pal[gi], opacity: alpha, r, label: legend.value[gi]?.label })
      }
      body += svgText(cell.ox + cell.cw / 2, cell.oy + fsz, fitFacetTitle(fs[fi].label, cell.cw, fsz), { fill: PAPER_INK, size: fsz, anchor: 'middle', weight: 700 })
    }
  }
  // named diffusion axes: x title along the bottom edge, y title up the left edge, inside the square
  if (xTitle.value) body += svgText(S / 2, S - 4, xTitle.value, { fill: PAPER_INK, size: fsz, anchor: 'middle' })
  if (yTitle.value) body += svgText(fsz, S / 2, yTitle.value, { fill: PAPER_INK, size: fsz, anchor: 'middle', rotate: -90 })
  // legend column (swatch + label + count per row) as vector, right of the plot
  if (LW && valueScale.value) {
    const v = valueScale.value
    body += colourBarSvg({ x: S + 8, y: 16, w: 132, h: 8 },
                         { extent: v.extent, ticks: v.ticks, label: v.label, ink: PAPER_INK, orient: 'h' })
  } else if (LW) {
    let ly0 = 14
    for (const l of legend.value) {
      body += svgRect(S + 8, ly0 - 8, 9, 9, { fill: l.colour, rx: 1, stroke: PAPER_INK, width: 0.75 })
      body += svgText(S + 21, ly0, `${l.label}  (${l.n.toLocaleString()})`, { fill: PAPER_INK, size: 11 })
      ly0 += 15
    }
  }
  return svgTextWithCaption(svgDoc({ width: S + LW, height: S, background: PAPER, body }), stalePopsCaption(stalePops.value))
}
// board export (surfaced by InteractivePanel.exportImage → the PDF): a plot-only, LIGHT-theme, HI-RES
// PNG via the SHARED raster-export helper (rasterPlotToImageURL — the same crisp fixed-resolution path
// as the gating scatter, GateScatterCell.exportImage), with the theme forced light so it reads on white.
async function exportImage(): Promise<string | null> {
  forceLight.value = true
  await nextTick()   // let the ground + label/legend ink flip to light before we rasterize the host
  try { return await captioned(await rasterPlotToImageURL(plotEl.value, ground.value, hiRes)) }
  finally { forceLight.value = false }
}
// Frame accessor for the (soon) point-out consumer. Single facet: the whole `plotBoxEl` box
// letterboxed by the data extents' aspect — same math `mapPx` uses to letterbox the dots. Faceted:
// each facet cell exposes its own inner rect (below the title strip) letterboxed the same way,
// so a point-out at `(family, plotId, cell: '<label>')` addresses one facet.
const naturalAspect = () => {
  const { xMin, xMax, yMin, yMax } = extents.value
  const xr = xMax > xMin ? xMax - xMin : 1
  const yr = yMax > yMin ? yMax - yMin : 1
  return xr / yr
}
const singleFrame: Frame = letterboxFrame(
  () => plotBoxEl.value?.getBoundingClientRect() ?? null,
  naturalAspect,
)
function facetInnerRect(fi: number, nf: number): FrameRect | null {
  const el = plotBoxEl.value; if (!el) return null
  const r = el.getBoundingClientRect()
  if (r.width <= 0 || r.height <= 0) return null
  const c = facetCell(fi, nf, r.width, r.height)
  return { left: r.left + c.px, top: r.top + c.py, width: c.pw, height: c.ph }
}
const umapFrame: Frame = {
  toNorm(x, y) {
    return (facetBy.value === 'none' || facets.value.length <= 1) ? singleFrame.toNorm(x, y) : null
  },
  fromNorm(u, v) {
    return (facetBy.value === 'none' || facets.value.length <= 1) ? singleFrame.fromNorm(u, v) : null
  },
  subFrames(): FrameCell[] {
    const nf = facets.value.length
    if (facetBy.value === 'none' || nf <= 1) return []
    return facets.value.map((f, fi) => ({
      key: f.label || `facet=${fi}`,
      label: f.label || undefined,
      frame: letterboxFrame(() => facetInnerRect(fi, nf), naturalAspect),
    }))
  },
}
// what MCP set_plot_view may change — the options popover's own controls, with the values it offers
const plotSettings: PlotSettings = {
  colourBy: setting(colourBy, () => ['cluster', 'population', 'attribute', ...(props.features?.length ? ['feature'] : [])]),
  colourFeature: setting(colourFeature, () => props.features ?? []),
  colourPops: setting(colourPops, async () => {
    if (!popGroups.value.length) await loadPopGroups()
    return popGroups.value.flatMap(g => g.populations.map(p => tkey(p.popType, g.valueName, p.path)))
  }, true),
  colourAttr: setting(colourAttr, () => attrs.value.map(a => a.name)),
  facetBy: setting(facetBy, () => ['none', 'attribute', 'population']),
  facetAttr: setting(facetAttr, () => attrs.value.map(a => a.name)),
  basis: setting(basis, () => (hasAxes.value ? ['umap', 'diffmap'] : ['umap'])),
  axisScale: setting(axisScale, () => ['spread', 'linear']),
  labels: setting(labels),
}
defineExpose({ exportFormats: ['png', 'svg', 'csv'], exportAs, exportImage, plotSettings, stalePops: () => stalePops.value,
               getFrame: (): Frame => umapFrame })

// BIDIR PR #8 — plot registry adopter. Registers under the same plotId (the panel's persistKey
// forwarded by InteractivePanel), overriding the outer InteractivePanel's raw view-key family
// with the descriptive `'cluster-map'` family. Suffix in the title so two UMAP runs in the same page
// disambiguate.
const _route = useRoute()
useVisualPanel(
  () => props.plotId ?? '',
  () => ({
    family: 'cluster-map',
    title: props.suffix ? `${layoutName.value} (${props.suffix})` : layoutName.value,
    route: _route.path,
    // BIDIR PR #8 extension — axis meta for a UMAP: dimensions are canonical (UMAP1 × UMAP2), plus
    // the colouring mode + point count so a caller with several UMAP panels can pick the right one.
    content: {
      xLabel: basis.value === 'diffmap' ? xTitle.value : 'UMAP1',
      yLabel: basis.value === 'diffmap' ? yTitle.value : 'UMAP2',
      colourBy: colourBy.value,
      nPoints: total.value,
    },
  }),
)

// BIDIR PR #4b point-out consumer. Marks addressed at this panel (`family='cluster-map'`,
// `plotId=persistKey`); a mark's `cell` field selects a facet on faceted layouts. Positions
// computed in plotBoxEl-local px — the same letterbox math `singleFrame` / `facetInnerRect` use,
// via `boxW`/`boxH` (kept in sync on every resize step by `onBoxResize`) so a resize repositions
// the marker without extra wiring.
const viewer = useViewerStore()
const umapMarks = computed(() => {
  const pid = props.plotId
  if (!pid) return []
  return viewer.plotMarks.filter(m => m.family === 'cluster-map' && m.plotId === pid)
})
function letterboxLocal(u: number, v: number,
                        rect: { x: number; y: number; w: number; h: number }, asp: number,
): { left: number; top: number } | null {
  if (rect.w <= 0 || rect.h <= 0 || !(asp > 0)) return null
  const cAsp = rect.w / rect.h
  const w = asp > cAsp ? rect.w : rect.h * asp
  const h = asp > cAsp ? rect.w / asp : rect.h
  return { left: rect.x + (rect.w - w) / 2 + u * w,
           top:  rect.y + (rect.h - h) / 2 + v * h }
}
function markStyle(m: { u: number; v: number; cell?: string }): Record<string, string> | null {
  if (boxW.value <= 0 || boxH.value <= 0) return null
  const asp = naturalAspect()
  if (!(asp > 0)) return null
  const facs = facets.value
  const nf = facs.length
  const faceted = facetBy.value !== 'none' && nf > 1
  if (faceted) {
    // `cell` must name a facet — either its label (getFrame's subFrames key when non-empty) or
    // `facet=<idx>` (the fallback key). A cell-less mark on a faceted plot has no meaningful
    // target here (no "whole panel" surface); drop it.
    const cell = m.cell || ''; if (!cell) return null
    const idx = facs.findIndex((f, i) => (f.label || `facet=${i}`) === cell)
    if (idx < 0) return null
    const c = facetCell(idx, nf, boxW.value, boxH.value)
    const pos = letterboxLocal(m.u, m.v, { x: c.px, y: c.py, w: c.pw, h: c.ph }, asp)
    return pos ? { left: `${pos.left}px`, top: `${pos.top}px` } : null
  }
  // Single facet: cell should be absent. Mark carrying a cell address on a non-faceted plot is a
  // consumer mismatch — drop rather than render at the wrong spot.
  if (m.cell) return null
  const pos = letterboxLocal(m.u, m.v, { x: 0, y: 0, w: boxW.value, h: boxH.value }, asp)
  return pos ? { left: `${pos.left}px`, top: `${pos.top}px` } : null
}

// BIDIR PR #4b Slice B (Decision 19) — pickHighlight (clust/region) or trackHighlight (trackclust)
// subscribers. For each highlighted (imageUid, label) in the bag, project the matching data point
// through the same `mapPx` / `mapRect` used for the dot canvas and render a magenta "C" ring on
// top. Same origin='claude' + magenta palette convention as Slice A (TrackScheme / TrackPaths /
// cards). Non-strict on valueName: the pooled-vn UMAP wire doesn't carry per-point vn, so a match
// on (imageUid, label) may false-positive across vns that share label id namespaces — rare in
// practice (usually one vn per popType per image), noted in the reservations.
const isTrackGrained = computed(() => props.popType === 'trackclust')
const claudeHits = computed<{ px: number; py: number; label: number }[]>(() => {
  const pts = points.value, labs = labelsRef.value, imgArr = pointImg.value
  if (!pts || !labs || !imgArr) return []
  const bag = isTrackGrained.value ? viewer.trackHighlight : viewer.pickHighlight
  if (!bag || bag.origin !== 'claude') return []
  const ids: number[] = isTrackGrained.value
    ? (bag as { trackIds: number[] }).trackIds
    : (bag as { labels: number[] }).labels
  if (!ids?.length) return []
  const idSet = new Set(ids)
  const wantImgIdx = props.imageUids.indexOf(bag.imageUid)
  if (wantImgIdx < 0) return []
  const facs = facets.value
  const nf = facs.length
  const faceted = facetBy.value !== 'none' && nf > 1
  // facet-of-point lookup: iterate facets once, mark point→facet.
  const facetOf = new Int16Array(pts.length / 2).fill(-1)
  if (faceted) for (let fi = 0; fi < facs.length; fi++) for (const i of facs[fi].idx) facetOf[i] = fi
  const out: { px: number; py: number; label: number }[] = []
  const n = pts.length / 2
  const w = boxW.value, h = boxH.value
  if (w <= 0 || h <= 0) return []
  for (let i = 0; i < n; i++) {
    if (imgArr[i] !== wantImgIdx) continue
    const l = labs[i]
    if (!idSet.has(l)) continue
    const x = pts[2 * i], y = pts[2 * i + 1]
    if (faceted) {
      const fi = facetOf[i]; if (fi < 0) continue
      const c = facetCell(fi, nf, w, h)
      const [px, py] = mapRect(x, y, { px: c.px, py: c.py, pw: c.pw, ph: c.ph })
      out.push({ px, py, label: l })
    } else {
      const [px, py] = mapPx(x, y, w, h)
      out.push({ px, py, label: l })
    }
  }
  return out
})
</script>

<template>
  <div class="uv">
    <div class="uv-ctrl cc-panel-controls cc-muted">
      <button class="cc-btn cc-btn-ghost" :class="{ 'cc-btn-on cc-btn-on-solid':labels }" @click="labels = !labels"
              v-tooltip.bottom="'Toggle centroid labels'"><i class="pi pi-tag" /> #</button>
      <!-- legend visibility follows the picker's Legend option (vis.legend) — no separate toggle here -->
      <!-- colour + facet controls live in a single options popover to keep the (often docked) bar tidy -->
      <button ref="optsBtn" class="cc-btn cc-btn-ghost" :class="{ 'cc-btn-on cc-btn-on-solid':optsOpen }" @click="optsOpen = !optsOpen"
              v-tooltip.bottom="'Colour & facet options'"><i class="pi pi-palette" /> options</button>
      <TeleportPopover v-model="optsOpen" :anchor="optsBtn" placement="bottom-start">
        <div class="uv-opts">
          <label v-if="hasAxes" class="uv-opt cc-muted" v-tooltip.top="pathTip || 'Where the points sit'"><span>Layout</span>
            <select v-model="basis">
              <option value="umap">UMAP</option>
              <option value="diffmap">Diffusion axes</option>
            </select>
          </label>
          <label v-if="basis === 'diffmap'" class="uv-opt cc-muted" v-tooltip.top="'Spread opens up the crowded core'"><span>Axis scale</span>
            <select v-model="axisScale">
              <option value="spread">Spread</option>
              <option value="linear">Linear</option>
            </select>
          </label>
          <label class="uv-opt cc-muted" v-tooltip.top="'What the point colours encode'"><span>Colour by</span>
            <select v-model="colourBy">
              <option value="cluster">cluster</option>
              <option value="population">population</option>
              <option value="attribute">attribute</option>
              <option v-if="features?.length" value="feature">feature</option>
            </select>
          </label>
          <label v-if="colourBy === 'feature'" class="uv-opt cc-muted" v-tooltip.top="'A feature the clustering run used'"><span>Feature</span>
            <SearchSelect v-model="colourFeature" :groups="featureGroups" aria-label="Feature" placeholder="feature…" />
          </label>
          <label v-if="colourBy === 'attribute'" class="uv-opt cc-muted" v-tooltip.top="'Image attribute mapped to colour'"><span>Colour attribute</span>
            <select v-model="colourAttr">
              <option value="" disabled>attribute…</option>
              <option v-for="a in attrs" :key="a.name" :value="a.name">{{ a.name }}</option>
            </select>
          </label>
          <label class="uv-opt cc-muted" v-tooltip.top="'Split into one small panel per value'"><span>Facet by</span>
            <select v-model="facetBy">
              <option value="none">no facet</option>
              <option value="attribute">attribute</option>
              <option value="population">population</option>
            </select>
          </label>
          <label v-if="facetBy === 'attribute'" class="uv-opt cc-muted" v-tooltip.top="'Image attribute the panels split on'"><span>Facet attribute</span>
            <select v-model="facetAttr">
              <option value="" disabled>attribute…</option>
              <option v-for="a in attrs" :key="a.name" :value="a.name">{{ a.name }}</option>
            </select>
          </label>
          <!-- populations to colour/facet by (shown whenever EITHER uses population) -->
          <template v-if="usePopIdx">
            <div class="uv-opt-sep">Populations</div>
            <div class="uv-pop">
              <div v-if="!popGroups.length" class="uv-pop-empty cc-muted">No populations in the clustered segmentations.</div>
              <template v-for="(grp, gi) in popGroups" :key="grp.valueName">
                <div v-if="grp.populations.length" class="uv-pop-head cc-eyebrow cc-fs-2xs">{{ grp.valueName }}</div>
                <div v-for="(p, pi) in grp.populations" :key="p.popType + grp.valueName + p.path"
                     class="uv-pop-row" :class="{ on: isPopOn(grp.valueName, p.path, p.popType) }"
                     @click="togglePop(grp.valueName, p.path, p.popType)">
                  <i :class="isPopOn(grp.valueName, p.path, p.popType) ? 'pi pi-check-square' : 'pi pi-stop'" />
                  <span class="uv-pop-name">{{ groupPopLabels[gi]?.[pi] ?? p.name }}</span>
                  <span v-if="p.popType !== 'live'" class="uv-pop-tag">{{ p.popType }}</span>
                </div>
              </template>
            </div>
          </template>
        </div>
      </TeleportPopover>
      <span class="uv-spacer" />
      <span v-if="total" class="uv-count">{{ total.toLocaleString() }} {{ unit }}<template v-if="!valueScale"> · {{ legend.length }} {{ colourBy === 'cluster' ? 'clusters' : 'groups' }}</template></span>
    </div>
    <div ref="plotEl" class="uv-body">
      <!-- SquarePlot keeps the embedding a 1:1 square (centred in the panel), so it never warps and the
           HTML overlays (centroid labels / facet titles) line up with the canvas dots exactly. -->
      <SquarePlot class="uv-square">
        <!-- during export the inner ground MUST be transparent, else the overlay pass (host→SVG) paints
             this opaque div OVER the transparent hi-res points. forceLight = board/PDF export: drop the
             bounding-box border so the exported figure has no frame; on-screen it keeps the border. -->
        <div ref="plotBoxEl" class="uv-plot" :style="{ background: forceLight ? 'transparent' : scatterGround,
                                       border: forceLight ? 'none' : undefined,
                                       borderRadius: forceLight ? '0' : undefined }">
          <template v-if="points && points.length">
            <canvas ref="dotsEl" class="uv-canvas" />
            <PlotSpinner v-if="showSpinner" label="Loading…" />
            <!-- centroid labels only when NOT faceted (their full-box positions don't map into cells) -->
            <span v-for="c in chipLabels" :key="c.label" class="uv-label"
                  :style="{ left: c.x + 'px', top: c.y + 'px', fontSize: labelFont + 'px', ...labelStyle }">{{ c.label }}</span>
            <!-- per-facet titles (small multiples) -->
            <span v-for="(t, ti) in facetTitles" :key="'f'+ti" class="uv-facet-title" :class="{ 'is-short': t.full }"
                  v-tooltip.top="t.full"
                  :style="{ left: t.x + 'px', top: t.y + 'px', fontSize: labelFont + 'px', color: legendInk }">{{ t.label }}</span>
            <!-- Claude's plot point-out marks. Position computed in plotBoxEl-local px (accounts
                 for the letterbox + facet cell). A mark whose position doesn't resolve (no facet
                 match, aspect not yet known) is skipped rather than rendered at the top-left. -->
            <!-- named diffusion axes (diffmap layout only) -->
            <span v-if="xTitle" class="uv-axis uv-axis-x" :style="{ fontSize: labelFont + 'px', color: legendInk }">{{ xTitle }}</span>
            <span v-if="yTitle" class="uv-axis uv-axis-y" :style="{ fontSize: labelFont + 'px', color: legendInk }">{{ yTitle }}</span>
            <template v-for="m in umapMarks" :key="m.markerId">
              <PlotPointOutMark v-if="markStyle(m)" :mark="m" :style="markStyle(m)!" />
            </template>
            <!-- BIDIR PR #4b Slice B — pickHighlight/trackHighlight (origin=claude) hits, drawn on
                 top of the dot canvas at the same projection the dots use. Ring + "C" glyph shape
                 shared with the cards/track family (Slice A). -->
            <span v-for="(h, hi) in claudeHits" :key="'ch'+hi" class="cc-claude-badge cc-claude-badge-ring uv-claude-hit"
                  v-tooltip.top="`Claude: ${isTrackGrained ? 'track' : 'cell'} ${h.label}`"
                  :style="{ left: h.px + 'px', top: h.py + 'px' }">C</span>
          </template>
          <div v-else class="uv-empty cc-empty cc-empty-overlay">
            <i :class="['pi', loading ? 'pi-spin pi-spinner' : 'pi-chart-scatter']" />
            <p>{{ loading ? 'Loading…' : (err || 'Select clustered images above to view the cluster map') }}</p>
          </div>
        </div>
      </SquarePlot>
      <div v-if="showLegend && tooManyClusters" class="uv-legend cc-fs-2xs" :style="{ color: legendInk, background: legendBg }">
        {{ tooManyClustersText(tooManyClusters) }}
      </div>
      <div v-if="showLegend && valueScale" class="uv-legend" :style="{ color: legendInk, background: legendBg }">
        <ColourBarLegend :extent="valueScale.extent" :ticks="valueScale.ticks" :label="valueScale.label" />
      </div>
      <div v-if="showLegend && legend.length" class="uv-legend" :style="{ color: legendInk, background: legendBg }">
        <div v-for="l in legend" :key="l.label" class="leg-row">
          <span class="leg-dot" :style="{ background: l.colour }" />
          <span class="leg-lbl">{{ l.label }}</span>
          <span class="leg-n">{{ l.n.toLocaleString() }}</span>
        </div>
      </div>
    </div>
  </div>
</template>

<style scoped>
/* position: relative so the overlaid .uv-ctrl (.cc-panel-controls) anchors to the plot box */
.uv { position: relative; display: flex; flex-direction: column; flex: 1; min-height: 0; }
.uv-ctrl { display: flex; align-items: center; gap: 8px; padding: 4px 6px; }
/* active (ticked) label toggle: filled accent so it's clearly on/off */
.uv-spacer { flex: 1; }
.uv-count { font-variant-numeric: tabular-nums; }
/* named diffusion axes, inside the square: x along the bottom edge, y up the left edge */
.uv-axis { position: absolute; pointer-events: none; white-space: nowrap; opacity: 0.85; }
.uv-axis-x { left: 50%; bottom: 2px; transform: translateX(-50%); }
.uv-axis-y { left: 2px; top: 50%; writing-mode: vertical-rl; transform: translateY(-50%) rotate(180deg); }
/* colour & facet options popover (inner layout only — TeleportPopover gives surface/border/shadow) */
.uv-opts { width: 15rem; display: flex; flex-direction: column; gap: 8px; }   /* padding: TeleportPopover */
.uv-opt { display: flex; align-items: center; justify-content: space-between; gap: 8px; }
.uv-opt select { padding: 2px 1.4rem 2px 4px; max-width: 8.5rem; }
.uv-opt-sep { font-size: var(--cc-fs-2xs); text-transform: uppercase; letter-spacing: 0.06em; color: var(--cc-text-dim);
  border-top: 1px solid var(--cc-border); padding-top: 6px; margin-top: 2px; }
/* population checklist (inside the options popover) */
.uv-pop { max-height: 14rem; overflow-y: auto; border: 1px solid var(--cc-border); border-radius: var(--cc-radius-sm); }
.uv-pop-empty { padding: 10px; }   /* + .cc-muted */
/* + .cc-eyebrow .cc-fs-2xs (case/tracking/weight/colour at the 10px tier) */
.uv-pop-head { padding: 4px 8px; background: var(--cc-surface-2); position: sticky; top: 0; }
.uv-pop-row { display: flex; align-items: center; gap: 6px; padding: 4px 8px; cursor: pointer; font-size: var(--cc-fs-sm); color: var(--cc-text); }
.uv-pop-row:hover { background: var(--cc-surface-2); }
.uv-pop-row.on { color: var(--cc-accent); }
.uv-pop-name { flex: 1; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.uv-pop-tag { font-size: var(--cc-fs-3xs); text-transform: uppercase; color: var(--cc-text-dim); border: 1px solid var(--cc-border); border-radius: var(--cc-radius-xs); padding: 0 3px; }
.uv-body { display: flex; flex: 1; min-height: 0; gap: 8px; padding: 0 6px 6px; }
/* .uv-square (SquarePlot) provides the centred 1:1 box; .uv-plot fills it and carries the ground/frame */
.uv-plot { position: absolute; inset: 0; background: #0d0b1a;   /* COLOUR-OK: the map's figure ground, part of the plot not the app */
  border: 1px solid var(--cc-border); border-radius: var(--cc-radius-sm); overflow: hidden; }
.uv-canvas { position: absolute; inset: 0; width: 100%; height: 100%; }
/* BIDIR PR #4b Slice B — pickHighlight/trackHighlight (origin=claude) point ring + "C" glyph. Same
   magenta accent as the cards/track family. Anchor centered on the projected point (`translate`);
   large enough to sit above the dot (`dotR` is typically ~2 px). */
.uv-claude-hit { position: absolute; transform: translate(-50%, -50%); pointer-events: auto;
  z-index: 3; }
.uv-label { position: absolute; transform: translate(-50%, -50%); pointer-events: none; font-weight: 700; white-space: nowrap;
  color: var(--cc-paper-ink); background: color-mix(in srgb, var(--cc-paper) 90%, transparent); border: 1px solid var(--cc-hud-bg-soft); border-radius: var(--cc-radius-xs); padding: 0 4px; line-height: 1.4; z-index: 2; }
/* small-multiples facet title: centred at the top of each cell (positioned in CSS px from facetTitles) */
.uv-facet-title { position: absolute; transform: translateX(-50%); pointer-events: none; z-index: 2;
  font-size: var(--cc-fs-2xs); font-weight: 700; white-space: nowrap; }
.uv-facet-title.is-short { pointer-events: auto; }   /* shortened: hover for the full name */
.uv-empty { padding: 1rem; }   /* + .cc-empty .cc-empty-overlay (stretched over the plot box) */
.uv-empty .pi { font-size: 1.4rem; opacity: 0.6; }
.uv-empty p { margin: 0; font-size: var(--cc-fs-md); max-width: 22rem; }
.uv-legend { width: 9.5rem; flex-shrink: 0; overflow-y: auto; border: 1px solid var(--cc-border); border-radius: var(--cc-radius-sm); padding: 5px; }
.leg-row { display: flex; align-items: center; gap: 5px; padding: 1px 2px; font-size: var(--cc-fs-xs); }
.leg-dot { width: 0.65rem; height: 0.65rem; border-radius: var(--cc-radius-pill); flex-shrink: 0;
           border: 1px solid currentColor; }   /* ink edge: a white cluster still reads on white */
/* legend ink is themed inline on .uv-legend (light on dark ground, dark on light) so it stays
   legible in the exported PNG; children inherit it. */
.leg-lbl { flex: 1; color: inherit; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.leg-n { color: inherit; opacity: 0.7; font-variant-numeric: tabular-nums; }
</style>
