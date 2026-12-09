<!--
  The Workbench (docs/todo/WORKBENCH_PLAN.md): one set, a free canvas the user and an agent discuss it
  on. It offers what the other pages offer, in one place — the module pages' plots, the board's
  self-contained views (figures, gating strategies, track plots, cards), the set's images and runs —
  and the same two-way tools: Share pushes plots into the paired session, the agent's marks land on
  them as on any page. Nothing here is new data; clearing the canvas loses only the layout.

  The set is the app's active set (the set bar above), as on every page. The canvas is keyed per set
  (`summary:workbench:<setUid>`, saved to that set's moduleCanvases.json) and re-keyed on a switch.

  Reopening a capture shared from here: the capture is tagged `workbench` with its set. This page —
  not the canvas — consumes it, switches to that set, and hands it to the set's canvas, so a canvas
  open on another set cannot take it.

  The agent's units (`add_to_workbench`, utils/workbenchUnits.ts) are read for the open set on mount,
  on a set switch and on `workbench:changed`, and handed to the canvas, which places each one once.
-->
<script setup lang="ts">
import { computed, nextTick, onBeforeUnmount, ref, watch } from 'vue'
import ModuleLayout from '../components/ModuleLayout.vue'
import SummaryCanvas from '../components/canvas/SummaryCanvas.vue'
import { useProjectStore } from '../stores/project'
import { useCaptureReshowStore } from '../stores/captureReshow'
import { workbenchCanvasKey, workbenchCaptureSet, WORKBENCH_TAG } from '../utils/workbench'
import { parseWorkbenchUnits } from '../utils/workbenchUnits'
import { useProjectMetaStore } from '../stores/projectMeta'
import { useWsStore } from '../stores/ws'
import { getJson } from '../utils/api'
import { useAnalysisTabsStore } from '../stores/analysisTabs'
import { useAnalysisLayoutStore } from '../stores/analysisLayout'
import { useLogStore } from '../stores/log'
import { useToast } from '../composables/useToast'
import { useRouter } from 'vue-router'

const project = useProjectStore()
const reshowStore = useCaptureReshowStore()
const canvasKey = computed(() => workbenchCanvasKey(project.activeSetUid))
const canvas = ref<InstanceType<typeof SummaryCanvas> | null>(null)

watch(() => reshowStore.pending, async () => {
  const env = reshowStore.consumeFor(WORKBENCH_TAG)
  if (!env) return
  const sid = workbenchCaptureSet(env)
  if (sid && sid !== project.activeSetUid && project.sets.some(s => s.uid === sid)) {
    project.activeSetUid = sid
    await nextTick()                      // the canvas re-mounts under the new set's key
  }
  canvas.value?.reshow(env)
}, { immediate: true })

// The agent's units for the open set. A reply for a set the user has since left is dropped: the
// canvas now on screen is another set's.
const meta = useProjectMetaStore()
async function placeAgentUnits() {
  const projectUid = meta.current?.uid, setUid = project.activeSetUid
  if (!projectUid || !setUid) return
  const raw = await getJson('/api/workbench/units', { query: { projectUid, setUid } })
    .catch(() => null)                    // logged by the client; the canvas stays as the user left it
  if (setUid !== project.activeSetUid) return
  await nextTick()                        // the canvas for this set is mounted
  canvas.value?.placeAgentUnits(parseWorkbenchUnits(raw))
}
watch(canvasKey, () => { void placeAgentUnits() }, { immediate: true })
const onChanged = (frame: unknown) => {
  const f = frame as { projectUid?: string; setUid?: string }
  if (f.projectUid === meta.current?.uid && f.setUid === project.activeSetUid) void placeAgentUnits()
}
const ws = useWsStore()
ws.on('workbench:changed', onChanged)
onBeforeUnmount(() => ws.off('workbench:changed', onChanged))

// "Send to board": the plots on this set's canvas become a NEW Analysis board, in the rows they sit
// in (docs/todo/WORKBENCH_PLAN.md → Decision 12). The Workbench is where the two of you work it out,
// the board is what is kept; the canvas is left as it was. The board autosaves like any other.
const tabs = useAnalysisTabsStore()
const boards = useAnalysisLayoutStore()
const log = useLogStore()
const toast = useToast()
const router = useRouter()
function sendToBoard() {
  const uid = meta.current?.uid
  const b = canvas.value?.boardSnapshot()
  if (!uid || !b) return
  const left = b.skipped.length ? ` ${b.skipped.length} stay here: the board has no ${[...new Set(b.skipped)].join(' or ')} plot.` : ''
  if (!b.contents.length) {
    log.info(`No plots to send.${left}`, { source: 'workbench' })
    toast.add({ severity: 'info', summary: 'No plots to send', detail: left.trim() || undefined, life: 4000 })
    return
  }
  const group = `analysis:${uid}`
  const setName = project.activeSet()?.name ?? 'Workbench'
  const name = `${setName} · Workbench`
  const key = `${group}:tab:${tabs.addTab(group, name)}`
  boards.applyTemplate(key, { id: 'workbench', label: 'Workbench', cols: b.cols, rows: b.rows, slots: b.slotAreas })
  b.contents.forEach((c, i) => boards.setContent(key, i, c))
  const entry = boards.ensure(key)
  entry.shared = b.shared
  entry.sheet = b.cols > b.rows ? 'a4-landscape' : 'a4-portrait'
  const sent = `Sent ${b.contents.length} plot${b.contents.length === 1 ? '' : 's'} to the Analysis board "${name}".`
  log.info(sent + left, { source: 'workbench' })
  // on screen too: the log rail alone left the click looking like it did nothing
  toast.add({ severity: 'success', summary: `Board "${name}" made`, life: 6000,
              detail: `${b.contents.length} plot${b.contents.length === 1 ? '' : 's'} · click to open${left}`,
              onClick: () => { void router.push('/analysis') } })
}
</script>

<template>
  <ModuleLayout module="workbench" :show-attrs="true" :show-filter="true" plots-label="Workbench">
    <template #plots="{ selectedUids }">
      <SummaryCanvas ref="canvas" :key="canvasKey" :canvas-key="canvasKey" :module="null" workbench
                     :image-uids="selectedUids" @send-to-board="sendToBoard" />
    </template>
  </ModuleLayout>
</template>
