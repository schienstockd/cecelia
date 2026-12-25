<script setup lang="ts">
/**
 * The other models' panes in the side-by-side layout. The viewer's own canvas is the first pane; each of
 * these copies its frame after every draw (`copyFrom`), so contrast, channels, time and z are the
 * same by construction and there is no second renderer. Pointer and wheel go back to the viewer's own
 * handlers as if they had happened on its canvas (`onCanvas`).
 */
import { ref } from 'vue'
import VwCompareOutlines, { type OutlineLayer } from './VwCompareOutlines.vue'
import type { ComparePane } from '../../utils/modelCompare'

defineProps<{ panes: ComparePane[]; layers: OutlineLayer[][]; matrix: string | null; cursor: { x: number; y: number } | null }>()
const emit = defineEmits<{ down: [PointerEvent]; move: [PointerEvent]; up: [PointerEvent]; leave: []; wheel: [WheelEvent] }>()

const els = ref<HTMLCanvasElement[]>([])
/** Must run in the task that drew `src`: a WebGPU canvas reads back empty once it was presented. */
function copyFrom(src: HTMLCanvasElement) {
  for (const el of els.value) {
    if (el.width !== src.width) el.width = src.width
    if (el.height !== src.height) el.height = src.height
    const g = el.getContext('2d')
    if (!g || !src.width || !src.height) continue
    g.clearRect(0, 0, el.width, el.height)
    g.drawImage(src, 0, 0)
  }
}
defineExpose({ copyFrom })
</script>

<template>
  <div v-for="(p, i) in panes" :key="i" class="vwcm" :data-model="p.model">
    <canvas ref="els" class="vwcm-canvas" @pointerdown="emit('down', $event)" @pointermove="emit('move', $event)"
            @pointerup="emit('up', $event)" @pointercancel="emit('up', $event)" @pointerleave="emit('leave')"
            @wheel="emit('wheel', $event)" />
    <VwCompareOutlines :layers="layers[i] ?? []" :matrix="matrix" :cursor="cursor" />
    <div v-if="p.state === 'running'" class="cc-hud-chip vwcm-wait">Running…</div>
  </div>
</template>

<style scoped>
.vwcm { position: relative; flex: 1 1 0; min-width: 0; min-height: 320px; border-left: 2px solid var(--cc-border); background: var(--cc-media-bg); }
.vwcm-canvas { position: absolute; inset: 0; width: 100%; height: 100%; cursor: grab; touch-action: none; }
.vwcm-canvas:active { cursor: grabbing; }
.vwcm-wait { position: absolute; top: 50%; left: 50%; transform: translate(-50%, -50%); pointer-events: none; }
</style>
