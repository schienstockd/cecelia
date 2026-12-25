<!--
  The strip under the viewer's header while Edit is on: what is being edited, whether it is saved,
  Undo / Redo and the way out. Layout: docs/todo/correction-draw/mock.html.
-->
<script setup lang="ts">
import ComingSoonBadge from '../ComingSoonBadge.vue'

defineProps<{ pending: number; saving: boolean; canUndo: boolean; canRedo: boolean }>()
defineEmits<{ undo: []; redo: []; close: [] }>()
</script>

<template>
  <div class="vw-edit-bar cc-row cc-row-tight">
    <b>Edit</b> <ComingSoonBadge />
    <span class="cc-muted">Edits are saved, but can't be measured yet</span>
    <span class="vw-edit-bar-end cc-muted cc-fs-2xs" role="status">{{ saving ? 'Saving…' : pending ? 'Saved' : '' }}</span>
    <button class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!canUndo" v-tooltip.bottom="'Ctrl+Z'" @click="$emit('undo')">
      <i class="pi pi-undo" /> Undo</button>
    <button class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="!canRedo" v-tooltip.bottom="'Ctrl+Shift+Z'" @click="$emit('redo')">
      <i class="pi pi-undo vw-edit-redo" /> Redo</button>
    <button class="cc-btn cc-btn-ghost cc-btn-dense" @click="$emit('close')">Back to View</button>
  </div>
</template>

<style scoped>
.vw-edit-bar {
  flex-shrink: 0; gap: 0.5rem; padding: 0.35rem 0.75rem;
  background: var(--cc-tint-amber); border-bottom: 1px solid var(--cc-border);
}
.vw-edit-bar-end { margin-left: auto; }
.vw-edit-redo { transform: scaleX(-1); }
</style>
