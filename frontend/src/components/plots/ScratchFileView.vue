<!--
  One figure or table from the agent's scratch on a Workbench (docs/todo/SCRATCH_VIEWS_PLAN.md → S1): what
  run_scratch wrote, shown so the user and the agent can look at it together. Not kept and never a
  result: scratch is swept 30 days after its last write, and keeping it is promote_scratch. The agent
  adds it (`add_to_canvas`, view "scratch"); `state.file` is relative to `<project>/scratch/`, and
  `state.sha256` is the file's content when it was added: the server serves only that version, so a
  unit never shows a figure redrawn under its name after it was added. It says so instead. Once the unit's
  Blackboard thread is parked or resolved its figure is kept as a capture (KEPT_CAPTURES_KEY, by
  `state.unitId`), and that copy is what shows: it outlives the sweep (WORKBENCH_ROUNDS_PLAN → Decision 9).
-->
<script setup lang="ts">
import { computed, inject, ref, useTemplateRef, watch } from 'vue'
import { scratchFileUrl } from '../../utils/keptAnalysis'
import { fetchCaptureFrame } from '../../utils/kiwiCaptures'
import { KEPT_CAPTURES_KEY, keptFileKey } from '../../utils/workbenchUnits'
import { useDelayedLoading } from '../../composables/useDelayedLoading'
import PlotSpinner from './PlotSpinner.vue'
import ResultFileBody from './ResultFileBody.vue'

const props = defineProps<{ projectUid: string; state: { file?: string; sha256?: string; unitId?: string } }>()

const file = computed(() => props.state.file ?? '')
// the kept copy, a PNG capture, once the unit's thread was parked or resolved
const keptMap = inject(KEPT_CAPTURES_KEY, ref(new Map<string, string>()))
const keptId = computed(() => (props.state.unitId ? keptMap.value.get(props.state.unitId) : undefined)
  ?? keptMap.value.get(keptFileKey(props.state)) ?? '')
const keptSrc = ref('')
watch([keptId, () => props.projectUid], async ([id, pu]) => {
  keptSrc.value = ''
  if (!id || !pu) return
  const frame = await fetchCaptureFrame(pu, id)
  if (id === keptId.value) keptSrc.value = frame
}, { immediate: true })
const kept = computed(() => !!keptId.value)
const showSpinner = useDelayedLoading(computed(() => kept.value && !keptSrc.value))
const src = computed(() => kept.value ? keptSrc.value
  : props.projectUid && file.value ? scratchFileUrl(props.projectUid, file.value, props.state.sha256) : '')
const name = computed(() => file.value.split('/').pop() ?? '')   // the unit's title is the panel header

// a Plot spec's export (png / svg / csv) reaches the panel's footer through the view
const body = useTemplateRef<InstanceType<typeof ResultFileBody>>('body')
const exportFormats = computed(() => body.value?.exportFormats ?? [])
const exportAs = (k: string) => body.value?.exportAs(k)
const exportImage = () => body.value?.exportImage() ?? Promise.resolve(null)
const exportSvg = () => body.value?.exportSvg() ?? Promise.resolve(null)
defineExpose({ exportFormats, exportAs, exportImage, exportSvg })
</script>

<template>
  <div class="sfv">
    <div class="sfv-ctrl cc-panel-controls cc-row cc-row-tight">
      <span v-if="kept" class="cc-label-chip cc-label-chip-green" v-tooltip.top="'Kept with its Blackboard entry'">Kept</span>
      <span v-else class="cc-label-chip cc-label-chip-amber" v-tooltip.top="'Not kept: the agent can promote it'">Scratch</span>
      <span class="sfv-name cc-fs-sm" v-tooltip.top="file">{{ name }}</span>
    </div>
    <ResultFileBody ref="body" v-if="src" :src="src" :file="kept ? 'kept.png' : file" missing-text="Redrawn or removed since it was added" />
    <PlotSpinner v-else-if="showSpinner" />
    <div v-else-if="!kept" class="cc-empty">No scratch file</div>
  </div>
</template>

<style scoped>
.sfv { display: flex; flex-direction: column; height: 100%; min-height: 0; position: relative; }
.sfv-ctrl { padding: 4px 6px; }
.sfv-name { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
</style>
