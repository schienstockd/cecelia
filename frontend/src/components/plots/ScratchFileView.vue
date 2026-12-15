<!--
  One figure or table from the agent's scratch on a Workbench (docs/todo/SCRATCH_VIEWS_PLAN.md → S1): what
  run_scratch wrote, shown so the user and the agent can look at it together. Not kept and never a
  result: scratch is swept 30 days after its last write, and keeping it is promote_scratch. The agent
  adds it (`add_to_workbench`, view "scratch"); `state.file` is relative to `<project>/scratch/`, and
  `state.sha256` is the file's content when it was added: the server serves only that version, so a
  unit never shows a figure redrawn under its name after it was added. It says so instead.
-->
<script setup lang="ts">
import { computed, useTemplateRef } from 'vue'
import { scratchFileUrl } from '../../utils/keptAnalysis'
import ResultFileBody from './ResultFileBody.vue'

const props = defineProps<{ projectUid: string; state: { file?: string; sha256?: string } }>()

const file = computed(() => props.state.file ?? '')
const src = computed(() => props.projectUid && file.value ? scratchFileUrl(props.projectUid, file.value, props.state.sha256) : '')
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
      <span class="cc-label-chip cc-label-chip-amber" v-tooltip.top="'Not kept: the agent can promote it'">Scratch</span>
      <span class="sfv-name cc-fs-sm" v-tooltip.top="file">{{ name }}</span>
    </div>
    <ResultFileBody ref="body" v-if="src" :src="src" :file="file" missing-text="Redrawn or removed since it was added" />
    <div v-else class="cc-empty">No scratch file</div>
  </div>
</template>

<style scoped>
.sfv { display: flex; flex-direction: column; height: 100%; min-height: 0; }
.sfv-ctrl { padding: 4px 6px; }
.sfv-name { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
</style>
