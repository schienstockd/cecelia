<!--
  The shared scatter+gate PLOT BODY: a 2D-canvas dot/contour + population layer (PlotLayers)
  (PlotLayers) + canvas2D gate layer (GateOverlay), with axis lines/ticks/labels and PNG export. This
  is the ONE gate-scatter renderer — extracted from GatePlotPanel so the read-only gating-strategy plot
  (Analysis board) reuses it instead of forking a second one (feedback_use_existing_framework).

  It renders whatever it's given: the host owns data fetching, axis selection, and gate state. Interactive
  use (Gate page) passes `mode` = rectangle/polygon/slice/quadrant (range/bisector on a histogram, `hist`) and handles @draw/@edit; read-only use (Analysis
  canvas) passes `mode='off'` so nothing can be drawn or edited. Host-specific overlays (e.g. the gate
  naming input) go in the default slot (absolutely positioned inside the plot body); `#x-label` /
  `#y-label` replace the axis names on screen (the Gate page's axis menus) — exports draw the text props.

  Exposes `exportImage(bg)` → composites the stacked canvases + HTML/canvas2D overlays to a PNG data URL
  (each layer re-renders hi-res), so both hosts export identically.
-->
<script setup lang="ts">
import { useTemplateRef, toRef, computed } from 'vue'
import { dataToPx, yFrac } from '../../plots/axisMap'
import type { GateSpec } from '../../stores/gating'
import PlotSpinner from './PlotSpinner.vue'
import { useDelayedLoading } from '../../composables/useDelayedLoading'
import PlotLayers, { type PopLayer } from './PlotLayers.vue'
import type { RenderMode } from './RenderModeToggle.vue'
import GateOverlay from './GateOverlay.vue'
import HistogramLayer, { type HistData } from './HistogramLayer.vue'
import { svgDoc, svgLine, svgText } from '../../plots/export'
import { rectFrame, type Frame } from '../../plots/frame'
import { useViewerStore } from '../../stores/viewer'
import PlotPointOutMark from './PlotPointOutMark.vue'
import { PAPER, PAPER_INK, PAPER_INK_DIM, PAPER_BORDER } from '../../plots/fixedColours'
import { fmtCompact } from '../../utils/compactNumber'

type Ext = { xMin: number; xMax: number; yMin: number; yMax: number }

const props = withDefaults(defineProps<{
  points: Float32Array | null
  extents: Ext                                   // fixed full-data range (base layer)
  viewExtents: Ext                               // live (zoom-synced) extents (PlotLayers/GateOverlay/ticks)
  xTicks: { pos: number; label: string }[]
  yTicks: { pos: number; label: string }[]
  gates?: { path: string; colour: string; gate: GateSpec; label?: string }[]   // gate outlines (label overrides name)
  xLabel: string
  yLabel: string
  popLayers?: PopLayer[]                         // coloured child-pop overlays
  // COLOUR BY a third measure (points mode): one transformed value per base point + the ramp's
  // range/labels from plotmeta. Straight through to PlotLayers, which owns the ramp and its bar.
  baseValues?: Float32Array | null
  valueExtent?: [number, number] | null
  valueTicks?: { pos: number; label: string }[]
  valueLabel?: string
  valueLegend?: boolean
  dotSize?: number                               // dot radius (px) — scales every dot on the layer
  // the shared mode set (RenderModeToggle): contour = contours only; outliers = + tail dots;
  // binned = the colour-by mean field
  renderMode?: RenderMode
  showPops?: boolean
  baseGrey?: boolean                             // the base dots in one neutral grey (PlotLayers)
  mode?: 'off' | 'rectangle' | 'polygon' | 'slice' | 'quadrant' | 'range' | 'bisector'   // 'off' = read-only (no draw/edit)
  // a 1D plot: this histogram (the host bins it, plots/histGeometry.ts) instead of the dots
  hist?: HistData | null
  gateLineWidth?: number
  gateLabels?: boolean
  viewTick?: number
  loading?: boolean
  compact?: boolean                              // tight chrome for small montage panels (gating strategy)
  readonly?: boolean                             // static gates — no move/resize (read-only Analysis board)
  pendingGate?: Partial<GateSpec> | null         // a drawn gate waiting for its name — GateOverlay `pending`
  flipY?: boolean                                // y is an IMAGE row coordinate (grows downward)
  hideAxisLabels?: boolean                       // drop the x/y axis-name labels (pairs matrix — the
                                                 // diagonal names each channel, so per-tile labels only
                                                 // clutter/clip); also reclaims their padding
  aspect?: number                                // dots width / height (default 1, square); a map whose
                                                 // x and y are both image distance passes the image's
  fontSize?: number                              // base axis font size (px) — the vis slider; scales the
                                                 // tick labels + axis names (--gate-font). Default 11.
  // BIDIR PR #4b point-out plotId — the stable id (panel `persistKey`) Claude addresses this cell by
  // via `point_at_plot(family=<this.family>, plot_id=<this>, u, v)`. Absent → no marker rendered.
  // Passed here rather than pushed down from the panel so this component owns both the frame AND
  // the marker paint; the two match by construction.
  plotId?: string
  // Family name this cell answers to. Default `gate-scatter` for the standalone gating scatter;
  // `pairs-matrix` / `gating-strategy` when mounted inside `GateMontage` (which passes its own).
  family?: string
  // Sub-frame key for multi-cell parents (`pairs-matrix`, `gating-strategy` — each tile is a
  // sub-frame keyed by the pane's `key`). Absent = single-cell address (a match requires the
  // mark to carry no `cell`).
  cellKey?: string
  // BIDIR PR #4b Slice B — per-point label (cell label_id for `flow`/`live`, track_id for `track`)
  // aligned 1:1 with `points`, from the backend `withLabels=1` wire. Enables per-point subscription
  // to pickHighlight (Decision 19). Absent → subscription is inert (no highlight painted).
  labels?: Float32Array | null
  imageUid?: string        // bag scope — highlight only fires when the bag matches this image
  valueName?: string       // bag scope — highlight only fires when the bag matches this vn
  popType?: string         // determines which bag: `track` → trackHighlight; else → pickHighlight
}>(), {
  gates: () => [], popLayers: () => [], renderMode: 'points', showPops: false,
  mode: 'off', gateLineWidth: 1.5, gateLabels: false, viewTick: 0, loading: false, compact: false, readonly: false,
  hideAxisLabels: false, fontSize: 11, plotId: '', family: 'gate-scatter', cellKey: '',
  labels: null, hist: null, imageUid: '', valueName: '', popType: '',
})
const emit = defineEmits<{ draw: [Partial<GateSpec>]; edit: [{ path: string; gate: GateSpec }]; cancel: []; select: [string | null] }>()

// delayed spinner for the full-size scatter only; compact montage cells (gating strategy) are small
// plots — they keep the unobtrusive dot rather than a wheel over every tile.
const showSpinner = useDelayedLoading(toRef(props, 'loading'))

// ticks positioned against the LIVE view extents so labels track pan/zoom
const tickX = (pos: number, e: Ext) => `${((pos - e.xMin) / Math.max(1e-9, e.xMax - e.xMin)) * 100}%`
// the ticks come off the SAME mapping as the dots, so an axis label can never sit at a different
// height from the value it names
const tickY = (pos: number, e: Ext) => `${yFrac(e, pos, props.flipY) * 100}%`
// abbreviate big numbers (262144 → 262.1k) so axis labels don't crowd; leave small ones as-is
function fmtTick(label: string): string {
  const n = parseFloat(label)
  if (!isFinite(n)) return label
  return Math.abs(n) >= 1e3 ? fmtCompact(n) : label
}

// export: each stacked canvas (WebGL scatter + canvas2D contours/gates) re-renders itself at export
// scale so nothing is upscaled from the screen-DPR backing store; route each live canvas to its layer.
const hostEl = useTemplateRef<HTMLElement>('hostEl')
const panelPlotEl = useTemplateRef<HTMLElement>('panelPlotEl')
type LayerExport = { exportCanvas(scale: number): Promise<HTMLCanvasElement | null>; getCanvas(): HTMLCanvasElement | null; exportSvgContent(): string }
const layersRef = useTemplateRef<LayerExport>('layersRef')
const overlayRef = useTemplateRef<LayerExport>('overlayRef')
const hiRes = async (cv: HTMLCanvasElement, scale: number) => {
  for (const r of [layersRef, overlayRef]) {
    if (cv === r.value?.getCanvas()) return (await r.value?.exportCanvas(scale)) ?? null
  }
  return null
}

// Draw the axis (lines, tick marks + labels, axis names) onto the export ctx, using the SAME
// data→plot-area mapping as the dot/gate canvases. This is the whole point of the unified export: the
// axis is NOT a separately-composited HTML overlay any more (that desynced from the canvas in the PDF —
// "dots and axis on a different scale"), it's painted on the same canvas from the same viewExtents, so
// it can't drift. `pr` = plot-area rect (the panel-plot) within the capture, in CSS px.
function drawAxes(c: CanvasRenderingContext2D, pr: { x: number; y: number; w: number; h: number }) {
  const e = props.viewExtents
  // both axes through the ONE mapping, so the exported capture cannot orient differently from the
  // live canvas it is a picture of
  const b = { w: pr.w, h: pr.h, x0: pr.x, y0: pr.y, flipY: props.flipY }
  const px = (v: number) => dataToPx(e, b, v, e.yMin)[0]
  const py = (v: number) => dataToPx(e, b, e.xMin, v)[1]
  const cssVar = (n: string, fb: string) => {
    const v = hostEl.value && getComputedStyle(hostEl.value).getPropertyValue(n).trim()
    return v || fb
  }
  const ink = cssVar('--cc-text', PAPER_INK), dim = cssVar('--cc-text-dim', PAPER_INK_DIM), border = cssVar('--cc-border', PAPER_BORDER)
  const tickFont = Math.max(7, props.fontSize - 1), nameFont = props.fontSize + 2, MARK = 5, GAP = 3
  const bottom = pr.y + pr.h, left = pr.x
  c.save()
  // axis lines (L: left + bottom)
  c.strokeStyle = border; c.lineWidth = 1
  c.beginPath(); c.moveTo(left, pr.y); c.lineTo(left, bottom); c.moveTo(left, bottom); c.lineTo(pr.x + pr.w, bottom); c.stroke()
  // x ticks
  c.fillStyle = dim; c.strokeStyle = dim; c.font = `${tickFont}px system-ui, sans-serif`
  c.textAlign = 'center'; c.textBaseline = 'top'
  for (const t of props.xTicks) {
    const x = px(t.pos)
    c.beginPath(); c.moveTo(x, bottom); c.lineTo(x, bottom + MARK); c.stroke()
    if (!props.compact) c.fillText(fmtTick(t.label), x, bottom + MARK + GAP)
  }
  // y ticks
  c.textAlign = 'right'; c.textBaseline = 'middle'
  for (const t of props.yTicks) {
    const y = py(t.pos)
    c.beginPath(); c.moveTo(left, y); c.lineTo(left - MARK, y); c.stroke()
    if (!props.compact) c.fillText(fmtTick(t.label), left - MARK - GAP, y)
  }
  // axis names (skip when hidden — pairs matrix names each channel on the diagonal). Compact hides tick
  // labels (see .plot-capture.compact .xtick-lbl { display: none }), so the x-name sits right against
  // the axis line — match the CSS offsets (`compact .axis-x { bottom: -15 }` / `.axis-x { bottom: -40 }`)
  // instead of always reserving room for a hidden tick-label row, or PDF clips the compact name.
  if (!props.hideAxisLabels) {
    c.fillStyle = ink; c.font = `600 ${nameFont}px system-ui, sans-serif`
    c.textAlign = 'center'; c.textBaseline = 'alphabetic'
    const xNameY = props.compact ? bottom + MARK + GAP + nameFont * 0.5
                                 : bottom + MARK + GAP + tickFont + nameFont + 6
    c.fillText(props.xLabel, pr.x + pr.w / 2, xNameY)
    const yNameX = props.compact ? Math.max(nameFont * 0.8, left - 12)
                                 : Math.max(nameFont, left - 44)
    c.save(); c.translate(yNameX, pr.y + pr.h / 2); c.rotate(-Math.PI / 2)
    c.textBaseline = 'top'; c.fillText(props.yLabel, 0, 0); c.restore()
  }
  c.restore()
}

// `light` = flip the ink/border vars (via .cc-light) so ticks/axis names read dark on a white ground —
// used by the PDF export (dark theme is only for on-screen display). UNIFIED export: one canvas holding
// the dots + gate + axis (all from the same viewExtents), instead of compositing a canvas + a cloned
// HTML axis overlay (which desynced in the PDF). Aim for a ~2200px long side so a small slot isn't soft.
async function exportImage(bg = PAPER, light = true): Promise<string | null> {
  const host = hostEl.value, pp = panelPlotEl.value
  if (!host || !pp) return null
  if (light) host.classList.add('cc-light')
  try {
    const capW = host.clientWidth, capH = host.clientHeight
    if (!capW || !capH) return null
    const scale = Math.min(14, Math.max(4, Math.ceil(2200 / Math.max(capW, capH))))
    const out = document.createElement('canvas')
    out.width = Math.round(capW * scale); out.height = Math.round(capH * scale)
    const ctx = out.getContext('2d'); if (!ctx) return null
    ctx.scale(scale, scale)
    if (bg && bg !== 'transparent') { ctx.fillStyle = bg; ctx.fillRect(0, 0, capW, capH) }
    // plot-area rect within the capture (panel-plot, offset by the capture's padding); offsetLeft/Top +
    // clientWidth/Height are the UNTRANSFORMED layout box, so this is immune to any ancestor zoom.
    const pr = { x: pp.offsetLeft, y: pp.offsetTop, w: pp.clientWidth, h: pp.clientHeight }
    for (const r of [layersRef, overlayRef]) {   // dots first, then gates — both fill the plot-area
      const layer = await r.value?.exportCanvas(scale)
      if (layer) ctx.drawImage(layer, pr.x, pr.y, pr.w, pr.h)
    }
    drawAxes(ctx, pr)
    return out.toDataURL('image/png')
  } finally { if (light) host.classList.remove('cc-light') }
}
// TRUE-VECTOR SVG export (docs/PLOTS.md): compose the layers' vector bodies (dots/contours/gates —
// PlotLayers + GateOverlay emit local-plot-area coords) translated into the capture, PLUS a VECTOR axis
// built from the SAME math as drawAxes (so it can't drift from the dots). The density BASE stays a raster
// <image> (PlotLayers' decision); everything categorical is editable vector. `light` flips the themed
// ink/border to dark-on-white (figure ground), like exportImage. Returns a full <svg> string.
function drawAxesSvg(pr: { x: number; y: number; w: number; h: number }): string {
  const e = props.viewExtents
  // both axes through the ONE mapping, so the exported capture cannot orient differently from the
  // live canvas it is a picture of
  const b = { w: pr.w, h: pr.h, x0: pr.x, y0: pr.y, flipY: props.flipY }
  const px = (v: number) => dataToPx(e, b, v, e.yMin)[0]
  const py = (v: number) => dataToPx(e, b, e.xMin, v)[1]
  const cssVar = (n: string, fb: string) => {
    const v = hostEl.value && getComputedStyle(hostEl.value).getPropertyValue(n).trim()
    return v || fb
  }
  const ink = cssVar('--cc-text', PAPER_INK), dim = cssVar('--cc-text-dim', PAPER_INK_DIM), border = cssVar('--cc-border', PAPER_BORDER)
  const tickFont = Math.max(7, props.fontSize - 1), nameFont = props.fontSize + 2, MARK = 5, GAP = 3
  const bottom = pr.y + pr.h, left = pr.x
  let s = ''
  // axis lines (L: left + bottom)
  s += svgLine(left, pr.y, left, bottom, { stroke: border, width: 1 })
  s += svgLine(left, bottom, pr.x + pr.w, bottom, { stroke: border, width: 1 })
  // x ticks
  for (const t of props.xTicks) {
    const x = px(t.pos)
    s += svgLine(x, bottom, x, bottom + MARK, { stroke: dim, width: 1 })
    if (!props.compact) s += svgText(x, bottom + MARK + GAP + tickFont * 0.8, fmtTick(t.label), { fill: dim, size: tickFont, anchor: 'middle' })
  }
  // y ticks
  for (const t of props.yTicks) {
    const y = py(t.pos)
    s += svgLine(left, y, left - MARK, y, { stroke: dim, width: 1 })
    if (!props.compact) s += svgText(left - MARK - GAP, y + tickFont * 0.35, fmtTick(t.label), { fill: dim, size: tickFont, anchor: 'end' })
  }
  // axis names — same compact/full offsets as drawAxes (mirror the CSS positions, don't reserve room
  // for the hidden tick-label row in compact or PDF clips the name)
  if (!props.hideAxisLabels) {
    const xNameY = props.compact ? bottom + MARK + GAP + nameFont * 0.5
                                 : bottom + MARK + GAP + tickFont + nameFont + 6
    const yNameX = props.compact ? Math.max(nameFont * 0.8, left - 12)
                                 : Math.max(nameFont, left - 44)
    s += svgText(pr.x + pr.w / 2, xNameY, props.xLabel, { fill: ink, size: nameFont, anchor: 'middle', weight: 600 })
    s += svgText(yNameX, pr.y + pr.h / 2, props.yLabel, { fill: ink, size: nameFont, anchor: 'middle', weight: 600, rotate: -90 })
  }
  return s
}
// the plot's vector body (dots/gates translated into the capture + the vector axis), in this cell's
// capture coords. ONE builder used by both the single-plot `exportSvg` and the montage stitch
// (`exportSvgBody`), so they can't drift. Caller manages the `.cc-light` theme flip.
function plotBody(): string {
  const pp = panelPlotEl.value; if (!pp) return ''
  const pr = { x: pp.offsetLeft, y: pp.offsetTop, w: pp.clientWidth, h: pp.clientHeight }
  const layers = layersRef.value?.exportSvgContent() ?? ''      // local [0..pr.w, 0..pr.h] coords
  const gates = overlayRef.value?.exportSvgContent() ?? ''
  return `<g transform="translate(${pr.x} ${pr.y})">${layers}${gates}</g>` + drawAxesSvg(pr)
}
function withLight<T>(light: boolean, fn: () => T, fallback: T): T {
  const host = hostEl.value; if (!host) return fallback
  if (light) host.classList.add('cc-light')
  try { return fn() } finally { if (light) host.classList.remove('cc-light') }
}
function exportSvg(bg = PAPER, light = true): string {
  const host = hostEl.value; if (!host) return ''
  return withLight(light, () => {
    const capW = host.clientWidth, capH = host.clientHeight
    if (!capW || !capH) return ''
    return svgDoc({ width: capW, height: capH, background: bg, body: plotBody() })
  }, '')
}
// `hiRes` is exposed so a host that captures a LARGER element containing several of these cells (the
// gating-strategy MONTAGE grid) can still re-render each cell's canvases at export scale. `getHost`
// lets the montage place each tile's UNIFIED export image at the tile's grid rect. `exportSvg` gives the
// host a full vector SVG (single-plot export); the montage stitches per-tile `exportSvgBody`.
//
// `getFrame` returns a normalised (0..1) coord frame anchored on the AXIS rect (`.panel-plot`), NOT
// the padded host — a point-out at (0.5, 0.5) belongs in the scatter, not on an axis label. The
// gating pairs matrix / gating-strategy montage exposes each tile's frame through this same accessor
// via its own `subFrames()`.
const plotFrame: Frame = rectFrame(() => panelPlotEl.value?.getBoundingClientRect() ?? null)
defineExpose({ exportImage, exportSvg, hiRes, getHost: () => hostEl.value,
               exportSvgBody: (light = true) => withLight(light, plotBody, ''),
               getFrame: (): Frame => plotFrame })

// BIDIR PR #4b point-out marks addressed at this cell. Family + plotId + optional cellKey filter
// so the same GateScatterCell shape works standalone (family=`gate-scatter`, no cell) and inside
// `GateMontage` (family=`pairs-matrix` / `gating-strategy`, cellKey=<pane key>). Rendered as an
// amber ring inside `.panel-plot`; position is (u × 100%, v × 100%) — the frame IS the container
// (rectFrame over `.panel-plot`) so percentages match `getFrame().fromNorm(u, v)` exactly.
const viewer = useViewerStore()
const plotPointOuts = computed(() => {
  const pid = props.plotId
  if (!pid) return []
  return viewer.plotMarks.filter(m =>
    m.family === props.family && m.plotId === pid && (m.cell || '') === props.cellKey)
})

// BIDIR PR #4b Slice B (Decision 19) — per-point subscription to pickHighlight / trackHighlight
// (origin=claude). Match highlighted labels against `props.labels` (aligned 1:1 with `points`),
// project matched points through the same `viewExtents` fraction that the tick math uses so the
// ring lands on the SAME pixel the dot occupies. Same magenta "C" glyph as Slice A. Non-strict
// on valueName in the pop-scope of the current image (bag guard is imageUid + optional vn).
const isTrackScope = computed(() => props.popType === 'track')
const claudeGateHits = computed<{ xf: number; yf: number; label: number }[]>(() => {
  const pts = props.points, labs = props.labels
  // a histogram has no dot per cell to ring
  if (!pts || !labs || !props.imageUid || props.hist) return []
  const bag = isTrackScope.value ? viewer.trackHighlight : viewer.pickHighlight
  if (!bag || bag.origin !== 'claude') return []
  if (bag.imageUid !== props.imageUid) return []
  if (props.valueName && bag.valueName && bag.valueName !== props.valueName) return []
  const ids: number[] = isTrackScope.value
    ? (bag as { trackIds: number[] }).trackIds
    : (bag as { labels: number[] }).labels
  if (!ids?.length) return []
  const idSet = new Set(ids)
  const e = props.viewExtents
  const xr = Math.max(1e-9, e.xMax - e.xMin)
  const out: { xf: number; yf: number; label: number }[] = []
  const n = pts.length / 2
  for (let i = 0; i < n; i++) {
    const l = labs[i]
    if (!idSet.has(l)) continue
    const x = pts[2 * i], y = pts[2 * i + 1]
    const xf = (x - e.xMin) / xr
    const yf = yFrac(e, y, props.flipY)
    out.push({ xf, yf, label: l })
  }
  return out
})

</script>

<template>
  <div ref="hostEl" class="plot-capture" :class="{ compact, 'no-axis': hideAxisLabels }"
       :style="{ '--gate-font': `${fontSize}px` }">
    <div ref="panelPlotEl" class="panel-plot" :style="aspect ? { aspectRatio: String(aspect) } : undefined">
      <!-- base cloud (density raster / contours), child-pop overlays, and outliers — all 2D, no WebGL -->
      <HistogramLayer v-if="hist" ref="layersRef" :view-extents="viewExtents" :hist="hist"
                      :show-pops="showPops" :view-tick="viewTick" />
      <PlotLayers v-else ref="layersRef" :view-extents="viewExtents" :render-mode="renderMode" :base-points="points"
                  :flip-y="flipY"
                  :base-values="baseValues" :value-extent="valueExtent" :value-ticks="valueTicks"
                  :value-label="valueLabel" :value-legend="valueLegend" :dot-size="dotSize"
                  :pop-layers="popLayers" :show-pops="showPops" :base-grey="baseGrey" :view-tick="viewTick" />
      <GateOverlay ref="overlayRef" :extents="viewExtents" :mode="mode" :gates="gates" :view-tick="viewTick"
                   :flip-y="flipY"
                   :line-width="gateLineWidth" :show-labels="gateLabels" :readonly="readonly" :pending="pendingGate"
                   @draw="emit('draw', $event)" @edit="emit('edit', $event)" @cancel="emit('cancel')"
                   @select="emit('select', $event)" />
      <span class="axisline axisline-x" />
      <span class="axisline axisline-y" />
      <span v-for="t in xTicks" :key="'x'+t.pos" class="xtick" :style="{ left: tickX(t.pos, viewExtents) }">
        <span class="xtick-mark" /><span class="xtick-lbl cc-muted">{{ fmtTick(t.label) }}</span>
      </span>
      <span v-for="t in yTicks" :key="'y'+t.pos" class="ytick" :style="{ top: tickY(t.pos, viewExtents) }">
        <span class="ytick-lbl cc-muted">{{ fmtTick(t.label) }}</span><span class="ytick-mark" />
      </span>
      <!-- the host may make a name a control (the Gate page's axis menus); the export draws `xLabel`/`yLabel` -->
      <span v-if="!hideAxisLabels" class="axis-x"><slot name="x-label">{{ xLabel }}</slot></span>
      <span v-if="!hideAxisLabels" class="axis-y"><slot name="y-label">{{ yLabel }}</slot></span>
      <PlotSpinner v-if="showSpinner && !compact" label="Loading…" />
      <div v-else-if="loading && compact" class="panel-loading cc-muted cc-fs-xs">…</div>
      <!-- Claude's plot point-out marks addressed at this cell. Position via % since the frame is
           the container itself (rectFrame). Shared marker styling in `PlotPointOutMark`. -->
      <PlotPointOutMark v-for="m in plotPointOuts" :key="m.markerId" :mark="m"
                        :style="{ left: `${m.u * 100}%`, top: `${m.v * 100}%` }" />
      <!-- BIDIR PR #4b Slice B — pickHighlight/trackHighlight (origin=claude) hits, positioned by
           the SAME viewExtents fraction as the tick math so the ring lands on the actual dot pixel. -->
      <span v-for="(h, hi) in claudeGateHits" :key="'gh'+hi" class="cc-claude-badge cc-claude-badge-ring gsc-claude-hit"
            v-tooltip.top="`Claude: ${isTrackScope ? 'track' : 'cell'} ${h.label}`"
            :style="{ left: `${h.xf * 100}%`, top: `${h.yf * 100}%` }">C</span>
      <slot />
    </div>
  </div>
</template>

<style scoped>
/* capture host for PNG export: the axis labels/ticks live in this padding (relative to .panel-plot,
   at negative offsets), so exporting THIS element — not .panel-plot — includes the x/y axis names
   instead of clipping them at the edge. */
.plot-capture { position: relative; flex: 1; min-height: 218px; min-width: 0; display: flex; box-sizing: border-box;
  padding: 18px 22px 50px 84px; }
/* compact: tight chrome for small montage squares (gating-strategy) — smaller padding, no min-height,
   axis names pulled in, tick labels hidden to avoid crowding */
.plot-capture.compact { min-height: 0; padding: 10px 8px 20px 30px; }
.plot-capture.compact .axis-x { bottom: -15px; font-size: calc(var(--gate-font, 11px) - 1px); }
.plot-capture.compact .axis-y { left: -24px; font-size: calc(var(--gate-font, 11px) - 1px); }
.plot-capture.compact .xtick-lbl, .plot-capture.compact .ytick-lbl { display: none; }
/* BIDIR PR #4b Slice B — pickHighlight/trackHighlight (origin=claude) point ring + "C" glyph. Same
   magenta accent as UMAP + Slice A. `transform: translate(-50%, -50%)` centres the badge on the
   projected point (`(xf, yf) * 100%` positions the top-left corner otherwise). */
.gsc-claude-hit { position: absolute; transform: translate(-50%, -50%); pointer-events: auto;
  z-index: 6; }
/* compact tiles can be smaller than the full-size 150px plot floor — lift it so the plot shrinks to the
   (square) tile instead of overflowing and being clipped by the cell (the pairs matrix packs small tiles). */
.plot-capture.compact .panel-plot { min-height: 0; }
/* montage tiles (board gating-strategy + wrap): the SQUARE must be the PLOT AREA (.panel-plot, the dots),
   NOT this outer capture box. The axis padding is asymmetric (84+22 horizontal for the rotated y-name vs
   18+50 vertical for the x-name), so squaring the outer box left the dots ~38px taller than wide — the
   "flow plots elongate on export" bug. Square .panel-plot instead and let the capture height to fit; the
   dots then stay square on screen AND in every export path (single capW/capH + the multi-tile host rect
   both reflect the real geometry). align-items:flex-start so the aspect-ratio drives the height rather
   than flex stretch. The pairs MATRIX (.no-axis) keeps its own square-cell alignment — excluded here. */
.plot-capture.gm-plot:not(.no-axis), .plot-capture.compact:not(.no-axis) { flex: none; min-height: 0; align-items: flex-start; }
.plot-capture.gm-plot:not(.no-axis) .panel-plot,
.plot-capture.compact:not(.no-axis) .panel-plot { flex: none; width: 100%; min-height: 0; aspect-ratio: 1; }
/* GATE MODULE PAGE (the default full-size cell — no gm-plot/compact/no-axis): the DOTS must be a 1:1
   square too — SAME mechanism as the montage above (aspect-ratio on .panel-plot), so gating has ONE
   dots-square method across its contexts. (aspect-ratio, not SquarePlot's container-query, because the
   montage tiles have a content-driven height where cqh is indeterminate; using it here too keeps them
   uniform. It also keeps .panel-plot a direct offset-child of .plot-capture, which the zoom-immune PNG
   export relies on.) The square fills the capture width and centres; the panel itself is snapped 1:1 by
   CanvasPanel :square, so there's no blank space. */
.plot-capture:not(.gm-plot):not(.compact):not(.no-axis) { align-items: center; justify-content: center; }
.plot-capture:not(.gm-plot):not(.compact):not(.no-axis) .panel-plot {
  flex: none; width: 100%; min-height: 0; aspect-ratio: 1; }
/* no-axis (pairs matrix): no axis-name labels → drop the padding they lived in so the scatter fills
   the tile. Small uniform inset just for the axis lines / tick marks. */
.plot-capture.no-axis { padding: 6px 6px 10px 12px; }
/* min-width:0 so this flex-row item can shrink below the scatter canvas's intrinsic width. */
.panel-plot { position: relative; flex: 1; min-height: 150px; min-width: 0; }
.axisline { position: absolute; background: var(--cc-border); pointer-events: none; }
.axisline-x { left: 0; right: 0; bottom: 0; height: 1px; }
.axisline-y { left: 0; top: 0; bottom: 0; width: 1px; }
.xtick { position: absolute; bottom: 0; transform: translate(-50%, 100%); display: flex; flex-direction: column; align-items: center; pointer-events: none; }
.xtick-mark { width: 1px; height: 5px; background: var(--cc-text-dim); }
.xtick-lbl { margin-top: 3px; font-size: calc(var(--gate-font, 11px) - 1px); white-space: nowrap; }
.ytick { position: absolute; left: 0; transform: translate(-100%, -50%); display: flex; align-items: center; pointer-events: none; }
.ytick-mark { width: 5px; height: 1px; background: var(--cc-text-dim); }
.ytick-lbl { margin-right: 3px; font-size: calc(var(--gate-font, 11px) - 1px); white-space: nowrap; }
/* nowrap so a long channel name (e.g. "Bcells-ubiTom") stays on ONE line in the axis gutter instead of
   wrapping into the plot; it sits in the .plot-capture padding, which overflows visibly if needed */
.axis-x { position: absolute; bottom: -40px; left: 50%; transform: translateX(-50%); white-space: nowrap; font-size: calc(var(--gate-font, 11px) + 2px); font-weight: 600; color: var(--cc-text); }
/* vertical text via writing-mode (rotate's origin offsets by half the text width → overlap) */
.axis-y { position: absolute; left: -66px; top: 50%; transform: translateY(-50%) rotate(180deg);
  writing-mode: vertical-rl; white-space: nowrap; font-size: calc(var(--gate-font, 11px) + 2px); font-weight: 600; color: var(--cc-text); }
.panel-loading { position: absolute; top: 4px; right: 6px; }
</style>
