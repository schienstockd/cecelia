<!--
  Observable Plot renderer for the analysis-plot canvas (summary panels: histogram, boxplot, violin,
  beeswarm/strip, bar, frequency/stacked). Lazy-imports @observablehq/plot (heavy, like vega-embed
  was) and hands it to plots/plot.ts's buildPlotOptions; the builders return a Plot options object,
  this component injects width/height from the panel box and calls Plot.plot().

  Resize is trivial here (the Vega pain point): Plot has no signal graph — we just re-render with the
  parent's current width/height whenever the ResizeObserver fires. The big point clouds stay on
  regl-scatterplot; this is server-aggregated summaries only, so re-rendering on resize is cheap.
-->
<script setup lang="ts">
import { computed, ref, watch, onMounted, onBeforeUnmount, useTemplateRef } from 'vue'
import { observeBoxChanges } from '../../composables/usePlotResize'
import { buildPlotOptions, type BuildOpts } from '../../plots/plot'
import { svgToImageURL, svgOf, collectOverlayItems, svgWithOverlays, svgWithCaption } from '../../plots/export'
import { applyPlotTheme, legendOverlay, plotTheme, titleOverlay, titleShortenedTicks, yTickLabelPx } from '../../plots/overlays'
import { xRotationOverride, sameOverrides, type AutoOverride } from '../../plots/autoOverride'
import { rafCoalesce } from '../../utils/rafCoalesce'
import { slowPaint } from '../../utils/slowPaint'
import PlotSpinner from './PlotSpinner.vue'
import { usePlotDark } from '../../composables/usePlotDark'
import { attachDotGestures } from '../../plots/dotGestures'
import type { PlotDataResponse } from '../../plots/types'
import type { BrushDot, BrushSource } from '../../utils/brushSelection'
import { clientAxisRectOf } from '../../plots/plotAxisRect'
import type { FrameRect } from '../../plots/frame'

// `hostBusy`: the host is already showing its own loading wheel over this chart — don't stack a second
const props = defineProps<{ data: PlotDataResponse | null; opts: BuildOpts; hostBusy?: boolean }>()
const plotDark = usePlotDark()
// settings the RENDERER had to substitute (today: rotating x tick labels that wouldn't fit). Reported
// up so the host can say so — a plot silently disagreeing with its own controls is the thing we avoid.
// See plots/autoOverride.ts.
// `point-click` — a jitter/scatter dot was clicked. Payload carries the point identity + the
// source (image, valueName) so the host can mirror into PickHighlight / TrackHighlight for the
// RIGHT image without guessing (LINKED_BRUSHING_PLAN.md Option B write side). `additive`: Shift, Ctrl
// or ⌘ was held.
// `point-brush` — user drag-selected a region over brushable dots. Plain drag = freeform lasso
// (polygon), shift+drag = axis-aligned rect. Payload is one entry per hit SERIES `(uid, vn,
// pop)` — not per (uid, vn) — because two populations under the same segmentation collide on
// the shorter key, and a lasso on one would silently drop into a bag that the renderer then
// hit-tests against the other. Same delivery model as point-click (host writes the shared bag +
// mirrors) but a whole set at once. No sources = drawn around no dots.
const emit = defineEmits<{
  'auto-override': [AutoOverride[]]
  'point-click': [BrushDot & { kind: 'track' | 'cell'; additive: boolean }]
  'point-brush': [{ kind: 'track' | 'cell'; sources: BrushSource[] }]
}>()
const host = useTemplateRef<HTMLElement>('host')
// @observablehq/plot is loosely typed for our purposes; keep it as any (its types are large).
let Plot: any = null                                   // eslint-disable-line @typescript-eslint/no-explicit-any
let node: HTMLElement | SVGElement | null = null
let ro: ResizeObserver | null = null

let legendNode: HTMLElement | null = null
let titleNode: HTMLElement | null = null
// Measured height of the rendered legend overlay. The legend is absolute HTML, so how many rows it
// wraps to depends on the label texts and the panel width — neither of which the option builder can
// see, and guessing "3 entries per row" is what made the reserved band look arbitrary (3 long labels
// wrap to 2 rows, one row was reserved, the second sat on the frame). So: render, measure, and if the
// reservation was wrong, render ONCE more with the real number. Remembered across renders so a resize
// starts from the last known height instead of flashing the estimate again.
let legendH = 0
// Same for the y tick labels' width: the y title sits left of them (plot.ts `fitAxisTitles`), and Plot
// picks the ticks at render — measured, then folded into the same one corrective pass.
let yTickW = 0
// last set announced to the host — the emit is change-gated against it (see below). `null` until the
// first render, so a REMOUNT always re-announces (the host keeps its own copy and would otherwise
// stay on the previous chart's note).
let lastOverrides: AutoOverride[] | null = null

async function render(pass = 0) {
  if (!host.value) return
  if (!Plot) Plot = await import('@observablehq/plot')
  if (!host.value) return                        // closed while the library loaded
  // size from the panel body; fall back to sensible defaults before layout settles. Measured BEFORE the
  // build because the builder needs the width to decide whether the x tick labels fit their bands.
  const w = Math.max(160, host.value.clientWidth || 320)
  const h = Math.max(140, host.value.clientHeight || 260)
  const buildOpts = { ...props.opts, darkTheme: plotDark.value, plotWidth: w, plotHeight: h, ...(legendH > 0 ? { legendHeight: legendH } : {}), ...(yTickW > 0 ? { yTickPx: yTickW } : {}) }
  const base = props.data ? buildPlotOptions(Plot, props.data, buildOpts) as any : null
  node?.remove(); node = null
  legendNode?.remove(); legendNode = null
  titleNode?.remove(); titleNode = null
  if (!base) return
  // The colour scale carries no `legend` (plot.ts), so Plot returns a BARE <svg> sized exactly to the
  // panel — the bottom x-axis can't be clipped. We draw the legend ourselves as an absolute overlay
  // (consumes no layout height), so it never pushes the axis out of view.
  node = Plot.plot({ ...base, width: w, height: h }) as SVGElement
  // Point Plot's `--plot-background` at the theme ground so a `tip: true` rect matches the plot ink
  // rather than staying white — see `applyPlotTheme`, which every Plot.plot() site now shares.
  applyPlotTheme(node as SVGElement, plotDark.value)
  titleShortenedTicks(node, base._tickTitles)
  host.value.append(node)
  // Dots carry who they are when the response says what their ids name; without `pointIdKind` there is
  // nothing to select (LINKED_BRUSHING_PLAN.md Option B write side).
  const kind = props.data?.pointIdKind
  if (kind) {
    const dotOf = (c: Element): BrushDot | null => {
      const pid = c.getAttribute('data-pid')
      return pid ? { id: Number(pid), imageUid: c.getAttribute('data-uid') ?? '', valueName: c.getAttribute('data-vn') ?? '',
                     pop: c.getAttribute('data-pop') ?? '' } : null
    }
    attachDotGestures(node as SVGSVGElement, {
      click: (c, additive) => { const dot = dotOf(c); if (dot) emit('point-click', { ...dot, kind, additive }) },
      drag: dots => {
        // Keyed by the FULL source (uid, vn, pop): on fewer, dots of two segmentations or populations on
        // one image land in one group. A swarm can draw one id twice after a downsample, hence the Set.
        const groups = new Map<string, { imageUid: string; valueName: string; pop: string; ids: Set<number> }>()
        for (const c of dots) {
          const d = dotOf(c)
          if (!d) continue
          const key = `${d.imageUid}\u0000${d.valueName}\u0000${d.pop}`
          const g = groups.get(key) ?? { imageUid: d.imageUid, valueName: d.valueName, pop: d.pop, ids: new Set<number>() }
          groups.set(key, g); g.ids.add(d.id)
        }
        emit('point-brush', { kind, sources: [...groups.values()].map(g => ({ ...g, ids: [...g.ids] })) })
      },
    })
  }
  // report any setting the builder substituted (`_autoRotatedX`) — but only when it actually CHANGED.
  // The host stores this and the board stores the host's readout, so an unconditional emit makes every
  // render a state write, which renders again. See sameOverrides in plots/autoOverride.ts.
  const overrides = [
    xRotationOverride(!!base._autoRotatedX, !!props.opts.rotateXLabel),
  ].filter(Boolean) as AutoOverride[]
  if (!lastOverrides || !sameOverrides(overrides, lastOverrides)) {
    lastOverrides = overrides; emit('auto-override', overrides)
  }

  const ink = plotTheme(plotDark.value).ink
  if (props.opts.legend && base._colorLegend) {
    // continuous colour legend for matrix/heatmap (plot.ts stashes the colour scale in `_colorLegend`).
    legendNode = legendOverlay(Plot, base._colorLegend.color, ink)
    if (legendNode) host.value.append(legendNode)
  } else {
    // deduped legend (plot.ts `_legend`) — one entry per DISTINCT colour, not per series key
    const leg = base._legend ?? base.color
    const dom: string[] = leg?.domain ?? []
    if (props.opts.legend && dom.length > 1) {
      legendNode = legendOverlay(Plot, { domain: leg.domain, range: leg.range }, ink)
      if (legendNode) host.value.append(legendNode)
    }
  }
  // title as an overlay (top-left) with the theme ink — see plot.ts note on why not opts.title
  if (props.opts.title) { titleNode = titleOverlay(props.opts.title, ink); host.value.append(titleNode) }

  // …now that the legend is in the document, measure it. One corrective re-render at most (`pass`),
  // so a legend whose height depends on the reserved margin can't oscillate.
  const measured = legendNode ? Math.ceil(legendNode.getBoundingClientRect().height) : 0
  const tickW = yTickLabelPx(node)
  const legendOff = measured > 0 && Math.abs(measured - legendH) > 1
  const ticksOff = tickW > 0 && Math.abs(tickW - yTickW) > 1
  if (measured === 0) legendH = 0                // legend gone (single series / toggled off)
  if (tickW === 0) yTickW = 0                    // no y tick labels (a hidden axis)
  if (pass === 0 && (legendOff || ticksOff)) {
    if (legendOff) legendH = measured
    if (ticksOff) yTickW = tickW
    await render(1)
  }
}

// host background follows the dark-theme flag so there are no white gaps around a dark plot
const hostBg = computed(() => plotTheme(plotDark.value).ground)

// expose image export to the host panel (shared helper — see plots/export.ts). SVG = native
// serialisation (crisp); PNG = rasterise onto a 2× canvas over white.
// Every export is LIGHT: a one-off light-theme node (dark ink on white), without disturbing the on-screen
// chart, which follows the app scheme. The legend + title are HTML
// overlays (not in the SVG), so both paths draw them in from the on-screen layout
// (`collectOverlayItems` → `svgWithOverlays`) — without that a legend-dependent chart exported with no way
// to tell its series apart, and a heatmap with no colour bar.
// `caption`: one line drawn under the chart in the export only (`svgWithCaption`) — the n and the test.
async function toImageURL(type: 'png' | 'svg', caption = ''): Promise<string | null> {
  // renders are coalesced to a frame, so `node` can be one frame behind the current props — an export
  // must never serialise the PREVIOUS chart (nor the previous chart's legend).
  await frame.flush()
  if (!host.value) return null
  const overlays = () => collectOverlayItems(host.value!, [legendNode, titleNode], plotTheme(false).ink)
  if (!Plot) Plot = await import('@observablehq/plot')
  if (!host.value) return null                   // closed while the library loaded
  const w = Math.max(160, host.value.clientWidth || 320)
  const h = Math.max(140, host.value.clientHeight || 260)
  // the SAME build inputs as the on-screen render (width for the x-label fit, the measured legend band),
  // so the light copy has the on-screen layout and the measured overlays land where they belong
  const opts = { ...props.opts, darkTheme: false, plotWidth: w, plotHeight: h, ...(legendH > 0 ? { legendHeight: legendH } : {}), ...(yTickW > 0 ? { yTickPx: yTickW } : {}) }
  const base = props.data ? buildPlotOptions(Plot, props.data, opts) as any : null   // eslint-disable-line @typescript-eslint/no-explicit-any
  if (!base) return null
  const off = Plot.plot({ ...base, width: w, height: h }) as SVGSVGElement
  // Light by construction (`darkTheme: false` above), so this only restates Plot's own default — but
  // stated, so the ratchet holds and an export never inherits a ground nobody chose.
  applyPlotTheme(off, false)
  const svg = svgOf(off as unknown as Element)
  return svgToImageURL(svg && svgWithCaption(svgWithOverlays(svg, overlays()), caption, plotTheme(false).ink), type)
}
// The rendered plot's AXIS RECT in client space — Observable Plot attaches `scale(name)` to the
// returned node; `range` on `scale('x')/'y'` is the axis edge in SVG px. Returned as a `FrameRect`
// (nullable) so a cluster panel's `getFrame()` can wrap it in `rectFrame` for point-out. Reads live
// (no cache) — a resize / re-render swaps `node`, so any snapshot would go stale on the next paint.
function axisRect(): FrameRect | null {
  const n = node as (Element & { scale?: (name: string) => { range?: readonly number[] } | null }) | null
  if (!n || typeof n.scale !== 'function') return null
  return clientAxisRectOf(n, n.scale('x'), n.scale('y'))
}
defineExpose({ toImageURL, axisRect })

// Coalesce to at most ONE render per animation frame (docs/UI.md → "Continuous controls"). Both
// triggers are burst sources: a styling slider (point size, font size, x angle) fires per pixel of
// travel, and the ResizeObserver fires per frame while a panel/row-height is dragged — and a board can
// hold up to 36 slots, each of which rebuilds its whole Plot from scratch. Rendering per event queued
// tens of superseded rebuilds and the board kept redrawing well after the mouse was released.
// `render(0)`: never the legend's corrective second pass, which drives itself from inside `render`.
//
// A redraw that is known to be slow (Rotate 90° on a big heatmap: no request, all browser work) shows
// the wheel first and dims the old chart — otherwise the toggle reads as "did nothing" until the new
// chart lands. Fast plots never cross the threshold. See utils/slowPaint.ts.
const redrawing = ref(false)
const painter = slowPaint(() => render(0), b => { redrawing.value = b })
const frame = rafCoalesce(() => painter.run())
const scheduleRender = () => frame.schedule()

watch(() => [props.data, props.opts, plotDark.value], scheduleRender, { deep: true })
onMounted(async () => {
  if (host.value && typeof ResizeObserver !== 'undefined') {
    ro = observeBoxChanges(host.value, scheduleRender)
  }
  // load the library before the first timed draw, so a one-off chunk download isn't counted as draw cost
  if (!Plot) Plot = await import('@observablehq/plot')
  void painter.run()
})
onBeforeUnmount(() => { frame.cancel(); ro?.disconnect(); ro = null; node?.remove(); node = null; legendNode?.remove(); legendNode = null; titleNode?.remove(); titleNode = null })
</script>

<template>
  <div ref="host" class="plot-host" :class="{ 'plot-host--stale': redrawing }" :style="{ background: hostBg }">
    <PlotSpinner v-if="redrawing && !hostBusy" label="Redrawing…" />
    <!-- brushable dots: name the brush gestures on hover (docs/UI.md → *Hidden gestures need a
         visible surface*); not part of the SVG, so exports never carry it -->
    <span v-if="data?.pointIdKind" class="pc-gestures cc-gesture-line cc-gesture-line-overlay">drag lassoes · <kbd>Shift</kbd>-drag a rectangle · <kbd>Shift</kbd>-click adds</span>
  </div>
</template>

<style scoped>
/* white plot ground (theme_classic) — fills the panel body. position:relative anchors the legend
   overlay. color:#111 so any HTML text (legend) is dark on the white ground (not the app's light grey). */
.plot-host { position: relative; width: 100%; height: 100%; background: var(--cc-paper); border-radius: var(--cc-radius-xs); overflow: hidden; color: var(--cc-paper-ink); }
.plot-host :deep(svg) { display: block; }
.pc-gestures { opacity: 0; transition: opacity 0.15s; }
.plot-host:hover .pc-gestures { opacity: 1; }
/* the chart on screen is about to be replaced — say so (docs/UI.md → *Plot loading state*) */
.plot-host--stale > :deep(svg) { opacity: 0.45; }
/* legend drawn as an absolute overlay (top-right) so it never eats height / clips the x-axis.
   colour is set inline by PlotChart (theme ink); descendants inherit it (force inherit so Plot's
   own swatch styles don't override the dark-theme ink). */
/* legend + title overlay POSITIONING is global (style.css `.plot-legend-overlay` / `.plot-title-overlay`)
   — two hosts draw them and the copies had drifted. All this host owes them is `position: relative`
   (above) and the ink colour, which PlotChart sets inline. */
</style>
