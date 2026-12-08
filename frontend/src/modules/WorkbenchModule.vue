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
</script>

<template>
  <ModuleLayout module="workbench" :show-attrs="true" :show-filter="true" plots-label="Workbench">
    <template #plots="{ selectedUids }">
      <SummaryCanvas ref="canvas" :key="canvasKey" :canvas-key="canvasKey" :module="null" workbench
                     :image-uids="selectedUids" />
    </template>
  </ModuleLayout>
</template>
