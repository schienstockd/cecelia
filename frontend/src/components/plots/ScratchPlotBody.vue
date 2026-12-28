<!--
  A Plot spec drawn in the house look: an agent's (`<name>.plot.json`) fetched from `src`, or one the app
  built itself (`given`, e.g. a lead's replicate values). Checked against
  the whitelist and built by `plots/scratchPlot.ts`, then drawn here with the panel's size and the app's
  colour scheme. A spec it refuses shows the first reason. Exports are light, like every plot's.
  docs/todo/SCRATCH_VIEWS_PLAN.md → S2.
-->
<script setup lang="ts">
import { ref, watch, nextTick, onBeforeUnmount, useTemplateRef } from 'vue'
import * as Plot from '@observablehq/plot'
import { getText, tryApi } from '../../utils/api'
import { usePlotResize } from '../../composables/usePlotResize'
import { usePlotDark } from '../../composables/usePlotDark'
import { applyPlotTheme, plotTheme } from '../../plots/overlays'
import { rowsToCsv, downloadText, downloadDataUrl, elementToImageURL, svgOf } from '../../plots/export'
import { buildScratchPlot, validateScratchPlot, type ScratchPlotSpec } from '../../plots/scratchPlot'
import { fitAxisTitles } from '../../plots/plot'
import PlotSpinner from './PlotSpinner.vue'

const props = defineProps<{ src?: string; given?: ScratchPlotSpec; file: string; missingText?: string }>()

const host = useTemplateRef<HTMLElement>('host')
const spec = ref<ScratchPlotSpec | null>(null)
const problem = ref('')
const plotDark = usePlotDark()
const forceLight = ref(false)
let node: Element | null = null

watch([() => props.src, () => props.given], async ([url, given]) => {
  spec.value = null; problem.value = ''
  if (given) { take(given); return }
  if (!url) return
  const r = await tryApi(getText(url))
  if (url !== props.src) return
  if (!r.ok) { problem.value = props.missingText ?? 'Could not load this file'; return }
  let parsed: unknown
  try { parsed = JSON.parse(r.data) } catch { problem.value = 'Not a valid plot spec (bad JSON)'; return }
  take(parsed)
}, { immediate: true })
function take(parsed: unknown) {
  const errs = validateScratchPlot(parsed)
  if (errs.length) problem.value = `Plot spec refused: ${errs[0]}`
  else spec.value = parsed as ScratchPlotSpec
}

function render() {
  const el = host.value
  if (!el || !spec.value) return
  const dark = !forceLight.value && plotDark.value
  const { ink, ground } = plotTheme(dark)
  try {
    // Plot's height is the svg's; a title, subtitle or caption is drawn outside it, so leave their room
    const s = spec.value
    const textRoom = (s.title ? 24 : 0) + (s.subtitle ? 18 : 0) + (s.caption ? 18 : 0)
    const opts = buildScratchPlot(s, { width: el.clientWidth, height: Math.max(60, el.clientHeight - textRoom), ink, ground })
    node = Plot.plot(fitAxisTitles(opts as Record<string, unknown>, { fontSize: 11 }) as Plot.PlotOptions)
  } catch (e) {
    problem.value = `Plot spec could not be drawn: ${e instanceof Error ? e.message : String(e)}`
    return
  }
  // a figure (title/caption) wraps the svg; the tip ground goes on the svg itself
  applyPlotTheme((node.tagName.toLowerCase() === 'svg' ? node : node.querySelector('svg')) as SVGElement | null, dark)
  el.replaceChildren(node)
}
// up to the row cap (20,000 dots): a redraw can be felt, so it shows the wheel
const plotBox = usePlotResize(host, render, { slowPaint: true })
const redrawing = plotBox.redrawing
watch([spec, plotDark], () => nextTick(() => plotBox.redraw()))
onBeforeUnmount(() => { node?.remove(); node = null })

// ── export (the generic panel contract — plots/export.ts); every export is light ──
const exportFormats = ['png', 'svg', 'csv']
const stem = () => props.file.replace(/^.*\//, '').replace(/\.plot\.json$/i, '').replace(/[^\w.-]+/g, '_') || 'plot'
async function lightImage(kind: 'png' | 'svg'): Promise<string | null> {
  forceLight.value = true
  await nextTick(); render()
  const url = await elementToImageURL(host.value, kind, plotTheme(false).ground)
  forceLight.value = false; render()
  return url
}
function exportAs(kind: string) {
  if (kind === 'csv') {
    if (spec.value?.data.length) downloadText(`${stem()}.csv`, rowsToCsv(spec.value.data), 'text/csv')
  } else if (kind === 'png' || kind === 'svg') {
    return lightImage(kind).then(url => url && downloadDataUrl(`${stem()}.${kind}`, url))
  }
}
const exportImage = () => lightImage('png')
async function exportSvg(): Promise<string | null> {
  forceLight.value = true
  await nextTick(); render()
  const svg = svgOf(host.value)?.outerHTML ?? null
  forceLight.value = false; render()
  return svg
}
defineExpose({ exportFormats, exportAs, exportImage, exportSvg })
</script>

<template>
  <div v-if="problem" class="cc-empty">{{ problem }}</div>
  <div v-show="!problem" class="spb-wrap">
    <div ref="host" class="spb-host" />
    <PlotSpinner v-if="redrawing" label="Redrawing…" />
  </div>
</template>

<style scoped>
.spb-wrap { position: relative; flex: 1; min-height: 0; min-width: 0; display: flex; }
.spb-host { flex: 1; min-height: 0; min-width: 0; overflow: hidden; }
</style>
