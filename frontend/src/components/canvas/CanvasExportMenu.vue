<!--
  Export for a free-floating plot canvas (SummaryCanvas, ClusterPlots, GatingPlots): the Analysis
  board's figure/data export (PDF, SVG, CSV or both) for the plots as arranged. A canvas taller than an
  A4 sheet is split between rows (useCanvasFigureExport → plots/pdf.ts `paginateCanvas`).
  The same ExportMenu as the board's (TabbedCanvas), so the two read as one feature.
-->
<script setup lang="ts">
import ExportMenu from '../ExportMenu.vue'
import { FIGURE_EXPORT_OPTIONS } from '../../utils/exportOptions'
import { useCanvasFigureExport, type CanvasExportKind } from '../../composables/useCanvasFigureExport'

const props = defineProps<{ canvasKey: string; panels: { id: number }[]; title: string; source?: string }>()
const { exporting, exportFigure } = useCanvasFigureExport({
  canvasKey: () => props.canvasKey, panels: () => props.panels, title: () => props.title, source: props.source,
})
</script>

<template>
  <ExportMenu data-guide="canvas.export" :options="FIGURE_EXPORT_OPTIONS" :run="v => exportFigure(v as CanvasExportKind)"
              :busy="exporting" :disabled="!panels.length" tooltip="Export these plots as laid out — figure, data, or both"
              tooltip-placement="bottom" />
</template>
