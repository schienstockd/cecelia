<!--
  The agent's scratch layers on this image, one ✦ row each with its own close
  (docs/todo/SCRATCH_VIEWS_PLAN.md → S3, S4): the labels layer (drawn in the mask slot) and the image
  layer (one channel drawn in place of its source). They come from the kernel's `show_layer` through
  `viewer:scratchLayer`; closing a row is the only way that layer goes (create-only, Decision 7), and
  the other stays. Closing the labels layer gives the slot back to the ticked mask; closing the image
  layer brings the source channel back. Rendered in "On the image" (VwOnImageOverlay).
-->
<script setup lang="ts">
import { computed } from 'vue'
import { useViewerStore } from '../../stores/viewer'
import { scratchLayerOf, scratchSpanText, type ScratchLayerKind } from '../../utils/viewer/scratchLayers'

const props = defineProps<{
  imageUid: string
  /** the image version on screen */
  version?: string
  /** the image's channel names, to name the channel an image layer replaces */
  channelNames?: string[]
  /** the image layer is not drawn: the brick renderer does not swap its channel */
  imageNotDrawn?: boolean
}>()
const viewerStore = useViewerStore()
const KINDS: ScratchLayerKind[] = ['labels', 'image']
const rows = computed(() => KINDS.flatMap(kind => {
  const layer = scratchLayerOf(viewerStore.scratchLayers, props.imageUid, kind)
  if (!layer) return []
  // written on another version: not drawn here (its ids or pixels would land shifted), and the row says where
  const otherVersion = layer.valueName && props.version && layer.valueName !== props.version ? layer.valueName : ''
  const ch = kind === 'image' && layer.channel !== undefined
    ? props.channelNames?.[layer.channel] ?? `channel ${layer.channel}` : ''
  const notDrawn = kind === 'image' && !otherVersion && !!props.imageNotDrawn
  return [{ kind, layer, otherVersion, ch, notDrawn, span: scratchSpanText(layer) }]
}))
function close(kind: ScratchLayerKind) {
  if (props.imageUid) viewerStore.setScratchLayer(props.imageUid, kind, null)
}
</script>

<template>
  <div v-for="r in rows" :key="r.kind" class="vw-scratch" :data-kind="r.kind">
    <i class="pi pi-sparkles vw-scratch-mark"
       v-tooltip.bottom="r.kind === 'image' ? 'Claude\'s scratch image, not kept' : 'Claude\'s scratch layer, not kept'" />
    <span class="cc-fs-2xs vw-scratch-name"
          v-tooltip.bottom="r.span ? `${r.layer.name}: drawn at ${r.span} only` : r.layer.name">{{ r.layer.name }}</span>
    <span v-if="r.ch" class="cc-fs-3xs cc-muted" v-tooltip.bottom="`Shown in place of ${r.ch}`">{{ r.ch }}</span>
    <i v-if="r.otherVersion" class="pi pi-exclamation-triangle cc-muted-warn"
       v-tooltip.bottom="`Made on ${r.otherVersion}: open that version to see it`" />
    <i v-if="r.notDrawn" class="pi pi-exclamation-triangle cc-muted-warn"
       v-tooltip.bottom="'Not drawn with the Brick renderer: select Flat in Advanced to see it'" />
    <button class="cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" :aria-label="`Close ${r.layer.name} (${r.kind})`"
            v-tooltip.bottom="'Close it'" @click="close(r.kind)"><i class="pi pi-times" /></button>
  </div>
</template>

<style scoped>
.vw-scratch { display: flex; align-items: center; gap: 0.2rem; }
.vw-scratch-name { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.vw-scratch-mark { color: var(--cc-kiwi); }   /* the ✦ colour on a Claude proposal (PopulationManager) */
</style>
