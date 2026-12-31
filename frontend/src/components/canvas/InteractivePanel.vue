<!--
  Generic interactive-plot panel: the CanvasPanel chrome (drag/resize/active/remove) wrapping a
  registered interactive VIEW (interactiveViews.ts) resolved by `view` key. Knows nothing about any
  specific plot — it spreads `context` (the generic plot context: project/images/popType/…) and the
  panel's persisted per-panel `state` onto the view. The view owns its data fetch, rendering, and its
  own controls. This is the interactive counterpart of SummaryPanel (which renders summary specs via
  PlotChart). Shared infra: any canvas (cluster now, universal later) hosts interactive plots with it.
-->
<script setup lang="ts">
import { computed, useTemplateRef } from 'vue'
import { useRoute } from 'vue-router'
import CanvasPanel from './CanvasPanel.vue'
import { claudeProposal } from '../../utils/authorStamp'
import { panelHeading } from '../../utils/workbenchUnits'
import type { ArrangeCmd } from '../../composables/useFloatingPanel'
import { INTERACTIVE_VIEWS } from './interactiveViews'
import { useVisualPanel } from '../../composables/useVisualPanel'
import { plotHostToImageURL } from '../../plots/export'
import { PAPER } from '../../plots/fixedColours'
import ExportMenu from '../ExportMenu.vue'
import PlotNotice from './PlotNotice.vue'
import { stalePopsNote } from '../../utils/statUnitState'
import { plotExportOptions } from '../../utils/exportOptions'

const props = defineProps<{
  index: number; active: boolean; arrange?: ArrangeCmd | null; persistKey?: string
  view: string
  context: Record<string, unknown>
  state: Record<string, unknown>
  duplicable?: boolean            // show a footer Duplicate button (host wires @duplicate)
  sendable?: boolean              // show a footer Send to Workbench button (host wires @to-workbench)
  docked?: boolean                // fill a grid slot (Analysis board) instead of free-floating
}>()
const emit = defineEmits<{ activate: [number]; remove: []; duplicate: []; 'to-workbench': [] }>()
const entry = computed(() => INTERACTIVE_VIEWS[props.view])

// a view MAY expose `exportFormats: string[]` + `exportAs(kind)` (defineExpose) — if so, the footer
// shows an Export dropdown that delegates to it. Views without export just get the Duplicate button.
// eslint-disable-next-line @typescript-eslint/no-explicit-any
const viewRef = useTemplateRef<any>('viewRef')
const exportFormats = computed<string[]>(() => viewRef.value?.exportFormats ?? [])
const onExport = (kind: string) => viewRef.value?.exportAs?.(kind)
// plot-only, light-theme PNG for the PDF export — delegated to the view if it implements exportImage
async function exportImage(): Promise<string | null> { return (await viewRef.value?.exportImage?.()) ?? null }
// full vector <svg> for the board→SVG export — forwarded to the view (UMAP/gating strategy). Views
// without it (none currently, but future raster-only views) return null → board falls back to raster.
async function exportSvg(): Promise<string | null> { return (await viewRef.value?.exportSvg?.()) ?? null }
// the drawn populations picked before their clustering was re-run, for the views that expose `stalePops`:
// the one footer note for all of them, and the board's figure legend
const stalePops = () => viewRef.value?.stalePops?.()
const staleNote = computed(() => stalePopsNote(stalePops()))
defineExpose({ exportImage, exportSvg, stalePops })

// BIDIR PR #8 — register the panel so Claude's `list_open_plots` can discover it. `family` prefers the
// view key (`umap`, `gatingStrategy`, `filmstrip` …) since it's what INTERACTIVE_VIEWS keys on and
// what Claude reads back from the label; `title` is the human label from the same registry so
// "the UMAP" resolves the same panel the user names. The exporter (canvas Share + MCP
// `get_plot_image`) is the board export's: the view's `exportImage`, else a snapshot of the view —
// the same fallback `LayoutCanvas.capturePage` uses.
/** The header (and the export's name): the heading a Workbench unit carries, else the view's label. */
const panelTitle = computed(() => panelHeading(props.state, entry.value?.label ?? props.view))
const _route = useRoute()
useVisualPanel(
  () => props.persistKey ?? '',
  () => ({
    family: props.view,
    title: panelTitle.value,
    route: _route.path,
  }),
  async () => (await exportImage()) ?? plotHostToImageURL(viewRef.value?.$el ?? null, PAPER),
  // the settings MCP set_plot_view may change — declared by the view (`plotSettings`), none if it has none
  { settings: () => viewRef.value?.plotSettings, svg: exportSvg, name: () => panelTitle.value },
)
</script>

<template>
  <CanvasPanel :index="index" :active="active" :arrange="arrange" :persist-key="persistKey" :docked="docked"
               :title="panelTitle" :square="entry?.square ?? false" :claude="claudeProposal(state?.createdBy)"
               @activate="emit('activate', $event)" @remove="emit('remove')">
    <!-- `plot-id` forwards the panel's persistKey to the interactive view so the view can filter
         Claude's point-out marks (`stores/viewer.ts::plotMarks`) by (family, plotId). Views that
         don't opt in ignore it; the ones that do (ClusterMapView, cluster panels) declare it a prop. -->
    <component v-if="entry" :is="entry.component" ref="viewRef" v-bind="context" :state="state"
               :plot-id="persistKey" />
    <div v-else class="ip-missing cc-muted cc-fs-md">Unknown interactive plot “{{ view }}”.</div>
    <template v-if="duplicable || sendable || exportFormats.length || staleNote" #footer>
      <button v-if="duplicable" class="ip-iconbtn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" type="button" @click="emit('duplicate')"
              v-tooltip.top="'Duplicate this plot (same settings) to tweak one thing'"><i class="pi pi-copy" /></button>
      <button v-if="sendable" class="ip-iconbtn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" type="button" @click="emit('to-workbench')"
              v-tooltip.top="'Send to the Workbench'"><i class="pi pi-send" /></button>
      <PlotNotice v-if="staleNote" icon-only :text="staleNote.text" :tip="staleNote.tip" />
      <ExportMenu v-if="exportFormats.length && !docked" :options="plotExportOptions(exportFormats)" :run="onExport"
                  tooltip="Export the shown plot" />
    </template>
  </CanvasPanel>
</template>

<style scoped>
.ip-missing { padding: 1rem; }
/* .ip-iconbtn → cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense */
.ip-iconbtn:hover { color: var(--cc-text); border-color: var(--cc-border-hover); }
</style>
