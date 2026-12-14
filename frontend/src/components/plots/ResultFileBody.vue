<!--
  One result file served by URL, shown as what it is (utils/keptAnalysis.ts → keptFileKind): a figure as
  an image, a CSV / TSV as its first rows, a Plot spec (`.plot.json`) drawn by `ScratchPlotBody`. The body of the Kept analysis and Scratch Workbench units.
  A file that does not load says `missingText`.
-->
<script setup lang="ts">
import { ref, computed, watch, useTemplateRef } from 'vue'
import { getText, tryApi } from '../../utils/api'
import { keptFileKind, previewTable } from '../../utils/keptAnalysis'
import SelectionTable, { type SelectionColumn } from '../SelectionTable.vue'
import ScratchPlotBody from './ScratchPlotBody.vue'

const props = defineProps<{ src: string; file: string; missingText?: string }>()

const kind = computed(() => props.file ? keptFileKind(props.file) : null)
const missing = ref(false)
const table = ref<ReturnType<typeof previewTable> | null>(null)
watch(() => props.src, async url => {
  table.value = null; missing.value = false
  if (!url || kind.value !== 'table') return
  const r = await tryApi(getText(url))
  if (url !== props.src) return
  if (r.ok) table.value = previewTable(r.data, props.file.toLowerCase().endsWith('.tsv') ? '\t' : ',')
  else missing.value = true
}, { immediate: true })

// the preview as table rows: one column per header, keyed by position (headers may repeat or be empty)
const tableColumns = computed<SelectionColumn[]>(() => (table.value?.header ?? []).map((h, i) =>
  ({ key: `c${i}`, label: h || `(${i + 1})`, sortable: true, ellipsis: true })))
const tableRows = computed(() => (table.value?.rows ?? []).map((r, ri) =>
  Object.fromEntries([['_id', String(ri)], ...r.map((c, i) => [`c${i}`, c])])))

// a Plot spec exports like any plot; the panel asks the view, the view asks this
const plotBody = useTemplateRef<InstanceType<typeof ScratchPlotBody>>('plotBody')
const exportFormats = computed(() => kind.value === 'plot' ? (plotBody.value?.exportFormats ?? []) : [])
const exportAs = (k: string) => plotBody.value?.exportAs(k)
const exportImage = () => plotBody.value?.exportImage() ?? Promise.resolve(null)
const exportSvg = () => plotBody.value?.exportSvg() ?? Promise.resolve(null)
defineExpose({ exportFormats, exportAs, exportImage, exportSvg })
</script>

<template>
  <div v-if="missing" class="cc-empty">{{ missingText ?? 'Could not load this file' }}</div>
  <ScratchPlotBody v-else-if="kind === 'plot'" ref="plotBody" :src="src" :file="file" :missing-text="missingText" />
  <img v-else-if="kind === 'figure'" class="rfb-img" :src="src" :alt="file" @error="missing = true" />
  <div v-else-if="kind === 'table' && table" class="rfb-table">
    <SelectionTable selection-mode="none" density="compact" :columns="tableColumns" :rows="tableRows" id-key="_id" />
    <div v-if="table.more" class="cc-muted cc-fs-2xs rfb-more">{{ table.more }} more rows</div>
  </div>
</template>

<style scoped>
/* paper behind the figure only: a saved figure is drawn for white; a table follows the theme (white
   behind theme-coloured text is unreadable on a dark theme) */
.rfb-img { flex: 1; min-height: 0; object-fit: contain; max-width: 100%; background: var(--cc-paper); }
.rfb-table { flex: 1; min-height: 0; overflow: auto; padding: 0 6px 6px; }
.rfb-more { padding-top: 4px; }
</style>
