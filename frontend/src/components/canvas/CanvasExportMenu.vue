<!--
  Export for a free-floating plot canvas (SummaryCanvas, ClusterPlots, GatingPlots): the Analysis
  board's figure/data export (PDF, SVG, CSV or both) for the plots as arranged. A canvas taller than an
  A4 sheet is split between rows (useCanvasFigureExport → plots/pdf.ts `paginateCanvas`).
  Same control shape as the board's ⤓ Export select (TabbedCanvas), so the two read as one feature.
-->
<script setup lang="ts">
import { useCanvasFigureExport, CANVAS_EXPORT_KINDS, type CanvasExportKind } from '../../composables/useCanvasFigureExport'

const props = defineProps<{ canvasKey: string; panels: { id: number }[]; title: string; source?: string }>()
const { exporting, exportFigure } = useCanvasFigureExport({
  canvasKey: () => props.canvasKey, panels: () => props.panels, title: () => props.title, source: props.source,
})
function onPick(e: Event) {
  const el = e.target as HTMLSelectElement
  const v = el.value as CanvasExportKind | ''
  el.value = ''
  if (v) void exportFigure(v)
}
</script>

<template>
  <select class="cc-input-xs" data-guide="canvas.export" :disabled="exporting || !panels.length"
          v-tooltip.bottom="'Export these plots as laid out — figure, data, or both'" aria-label="Export plots"
          @change="onPick">
    <option value="">{{ exporting ? '⋯ exporting…' : '⤓ Export' }}</option>
    <option v-for="k in CANVAS_EXPORT_KINDS" :key="k.value" :value="k.value">{{ k.label }}</option>
  </select>
</template>

