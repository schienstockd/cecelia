<!--
  Edit on the image: the tools, the strokes in flight, the brush, the selected cell's outline from its nearest
  plane when it isn't on this one (dashed, to trace against), and the one line saying what a drag does.
  Paths are in level-0 pixels under one transform, so pan, zoom and turns keep them on the image.
-->
<script setup lang="ts">
import { computed, ref, watch } from 'vue'
import { useBoxSize } from '../../composables/usePlotResize'
import { isBrush, runsOutline, type CellRun, type EditStroke } from '../../utils/viewer/labelEdit'

const props = defineProps<{
  /** SVG matrix from level-0 pixels to canvas CSS px */
  matrix: [number, number, number, number, number, number] | null
  strokes: EditStroke[]
  /** the brush under the pointer: where, how wide, and whether it erases */
  brush: { at: [number, number]; size: number; erase: boolean } | null
  ghost: CellRun[] | null
  hint: string
  /** the strip's buttons, and the one in use */
  tools: readonly { value: string; name: string; key: string; tip: string; disabled?: boolean }[]
  tool: string
  /** the mask takes edits now */
  ready: boolean
  /** the *On the image* box, top left: the tools move beside it where it reaches down to them */
  beside?: HTMLElement | null
}>()
defineEmits<{ tool: [string] }>()
const drawn = computed(() => props.strokes.map(s => {
  const pts = s.tool === 'split' ? [s.pts[0], s.pts[s.pts.length - 1]] : s.pts
  // the first point twice: a line of no length still draws a dab's round ends
  return { ...s, brush: isBrush(s.tool), d: 'M' + [pts[0], ...pts].map(p => p.join(' ')).join('L') }
}))
const clip = ref<HTMLElement | null>(null)
const bar = ref<HTMLElement | null>(null)
const toolsLeft = ref<string>()
function placeTools() {
  if (!clip.value || !bar.value) return
  const box = props.beside?.getBoundingClientRect()
  toolsLeft.value = box && box.bottom > bar.value.getBoundingClientRect().top
    ? `calc(${box.right - clip.value.getBoundingClientRect().left}px + 0.5rem)` : undefined
}
const boxes = [clip, bar, computed(() => props.beside ?? null)].map(el => useBoxSize(el))
watch(boxes, placeTools, { flush: 'post' })
const ghostPath = computed(() => props.ghost ? runsOutline(props.ghost) : '')
</script>

<template>
  <div ref="clip" class="vw-edit-clip">
    <svg v-if="matrix" class="vw-edit-svg">
      <g :transform="`matrix(${matrix.join(' ')})`">
        <path v-if="ghostPath" class="vw-edit-ghost" :d="ghostPath" />
        <path v-for="s in drawn" :key="s.id" :d="s.d" :stroke-width="s.brush ? s.size : undefined"
              :class="[s.brush ? 'vw-edit-brush' : 'vw-edit-stroke', { 'vw-edit-off': s.tool === 'erase' }]" />
        <circle v-if="brush" class="vw-edit-cursor" :class="{ 'vw-edit-off': brush.erase }"
                :cx="brush.at[0]" :cy="brush.at[1]" :r="brush.size / 2" />
      </g>
    </svg>
    <div v-if="ready" ref="bar" class="vw-edit-tools" :style="{ left: toolsLeft }" role="toolbar" aria-label="Edit tools">
      <button v-for="x in tools" :key="x.value" class="cc-btn cc-btn-bare vw-edit-tool"
              :class="{ 'cc-btn-on cc-btn-on-solid': tool === x.value }" :aria-pressed="tool === x.value" :disabled="x.disabled"
              v-tooltip.right="x.tip" @click="$emit('tool', x.value)">{{ x.name }} <kbd class="cc-fs-2xs">{{ x.key }}</kbd></button>
    </div>
    <div v-if="hint" class="cc-hud-chip vw-edit-hint">{{ hint }}</div>
  </div>
</template>

<style scoped>
.vw-edit-clip { position: absolute; inset: 0; overflow: hidden; pointer-events: none; }
.vw-edit-svg { position: absolute; inset: 0; width: 100%; height: 100%; }
.vw-edit-svg :is(path, circle) { fill: none; stroke: var(--cc-hud-text); stroke-linejoin: round; stroke-linecap: round; }
.vw-edit-svg :not(.vw-edit-brush) { vector-effect: non-scaling-stroke; }
.vw-edit-stroke { stroke-width: 2; }
/* a stroke as wide as the brush, in image pixels: what it covers */
.vw-edit-brush { opacity: 0.45; }
.vw-edit-cursor { stroke-width: 1.5; }
.vw-edit-svg .vw-edit-off { stroke: var(--cc-hud-fail); }
.vw-edit-ghost { stroke-width: 1.5; stroke-dasharray: 4 4; }
.vw-edit-tools {
  position: absolute; left: 0.75rem; top: 50%; transform: translateY(-50%); pointer-events: auto;
  display: flex; flex-direction: column; gap: 0.2rem; padding: 0.3rem;
  background: var(--cc-hud-bg); border-radius: var(--cc-radius-md);
}
.vw-edit-tool { justify-content: space-between; gap: 0.9rem; min-width: 6rem; color: var(--cc-hud-text); }
.vw-edit-tool kbd { color: inherit; opacity: 0.65; }
.vw-edit-hint { position: absolute; left: 50%; top: 0.75rem; transform: translateX(-50%); white-space: nowrap; }
</style>
