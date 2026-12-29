<!--
  Edit's settings at the top of the viewer's side panel: the mask, how it is drawn, and whether drawing may take pixels
  from a neighbour. Tools and actions are the row under the Edit bar (`VwEditRow.vue`).
-->
<script setup lang="ts">
import CcToggle from '../CcToggle.vue'

defineProps<{
  valueName: string
  /** the mask is drawn filled, not as outlines */
  filled: boolean
  keepNeighbours: boolean
  /** outlines can be drawn now: the Cells strip, or *Draw cell* */
  drawing: boolean
}>()
defineEmits<{ 'update:keepNeighbours': [boolean]; 'update:filled': [boolean] }>()
</script>

<template>
  <div class="vw-edit">
    <span class="vw-edit-name">{{ valueName || 'No segmentation' }}</span>
    <div class="cc-row cc-row-tight">
      <span class="cc-muted cc-fs-xs">Fill cells</span>
      <CcToggle class="vw-edit-end" :model-value="filled" aria-label="Fill cells" v-tooltip.bottom="'Off: outlines only, so the image shows'"
                @update:model-value="(v: boolean) => $emit('update:filled', v)" />
    </div>
    <div v-if="drawing" class="cc-row cc-row-tight">
      <span class="cc-muted cc-fs-xs">Keep neighbours intact</span>
      <CcToggle class="vw-edit-end" :model-value="keepNeighbours" aria-label="Keep neighbours intact"
                v-tooltip.bottom="'Drawing never takes pixels from another cell'" @update:model-value="(v: boolean) => $emit('update:keepNeighbours', v)" />
    </div>
  </div>
</template>

<style scoped>
.vw-edit { display: flex; flex-direction: column; gap: 0.5rem; }
.vw-edit-name { font-weight: 600; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; min-width: 0; }
.vw-edit-end { margin-left: auto; }
</style>
