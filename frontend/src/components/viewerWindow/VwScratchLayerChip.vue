<!--
  The agent's scratch labels layer on this image, as a ✦ row with a close (docs/todo/SCRATCH_VIEWS_PLAN.md
  → S3). The layer comes from the kernel's `show_layer` through `viewer:scratchLayer`; closing it here is
  the only way it goes (create-only, Decision 7), and the slot goes back to the ticked mask. Rendered in
  "On the image" (VwOnImageOverlay).
-->
<script setup lang="ts">
import { computed } from 'vue'
import { useViewerStore } from '../../stores/viewer'
import { scratchLayerOf } from '../../utils/viewer/scratchLayers'

const props = defineProps<{ imageUid: string; /** the image version on screen */ version?: string }>()
const viewerStore = useViewerStore()
const layer = computed(() => scratchLayerOf(viewerStore.scratchLayers, props.imageUid, 'labels'))
// written on another version: not drawn here (its ids would land shifted), and the chip says where
const otherVersion = computed(() => {
  const l = layer.value
  return l?.valueName && props.version && l.valueName !== props.version ? l.valueName : ''
})
function close() {
  if (props.imageUid) viewerStore.setScratchLayer(props.imageUid, 'labels', null)
}
</script>

<template>
  <div v-if="layer" class="vw-scratch">
    <i class="pi pi-sparkles vw-scratch-mark" v-tooltip.bottom="'Claude\'s scratch layer, not kept'" />
    <span class="cc-fs-2xs vw-scratch-name" :title="layer.name">{{ layer.name }}</span>
    <i v-if="otherVersion" class="pi pi-exclamation-triangle cc-muted-warn"
       v-tooltip.bottom="`Made on ${otherVersion}: open that version to see it`" />
    <button class="cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" :aria-label="`Close ${layer.name}`"
            v-tooltip.bottom="'Close it'" @click="close"><i class="pi pi-times" /></button>
  </div>
</template>

<style scoped>
.vw-scratch { display: flex; align-items: center; gap: 0.2rem; }
.vw-scratch-name { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.vw-scratch-mark { color: var(--cc-kiwi); }   /* the ✦ colour on a Claude proposal (PopulationManager) */
</style>
