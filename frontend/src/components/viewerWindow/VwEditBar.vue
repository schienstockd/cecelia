<!--
  The strip under the viewer's header while Edit is on: Cells or Tracks, Undo / Redo, *Update measures* (the default
  slot, `VwUpdateMeasures.vue`) and the way out. What can be done to the selection is the row under it (`VwEditRow.vue`).
-->
<script setup lang="ts">
import ChipSelect from '../ChipSelect.vue'
import type { EditStrip } from '../../utils/viewer/trackEdit'

defineProps<{
  canUndo: boolean; canRedo: boolean
  /** what they would take back or do again, '' when that isn't known */
  undoes: string; redoes: string
  strip: EditStrip
  /** a movie: a still has no tracks to edit */
  timed: boolean
}>()
const STRIPS = [{ value: 'cells', label: 'Cells', tip: 'Correct cell outlines' }, { value: 'tracks', label: 'Tracks', tip: 'Correct tracks' }]
defineEmits<{ 'update:strip': [EditStrip]; undo: []; redo: []; close: [] }>()
</script>

<template>
  <div class="vw-edit-bar cc-row cc-row-tight" data-guide="viewer.editBar">
    <b>Edit</b>
    <ChipSelect v-if="timed" variant="segmented" :options="STRIPS" :model-value="strip" aria-label="What to edit"
                @update:model-value="v => $emit('update:strip', v as EditStrip)" />
    <button class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!canUndo" v-tooltip.bottom="`${undoes || 'Undo'} (Ctrl+Z)`" @click="$emit('undo')">
      <i class="pi pi-undo" /> Undo</button>
    <button class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!canRedo" v-tooltip.bottom="`${redoes || 'Redo'} (Ctrl+Shift+Z)`" @click="$emit('redo')">
      <i class="pi pi-undo cc-icon-redo" /> Redo</button>
    <span class="vw-edit-bar-end cc-row-group"><slot /></span>
    <button class="cc-btn cc-btn-ghost cc-btn-dense" v-tooltip.left="'Back to viewing; your edits stay'" @click="$emit('close')">Done</button>
  </div>
</template>

<style scoped>
.vw-edit-bar {
  flex-shrink: 0; gap: 0.5rem; padding: 0.35rem 0.75rem;
  background: var(--cc-tint-amber); border-bottom: 1px solid var(--cc-border);
}
.vw-edit-bar-end { margin-left: auto; }
</style>
