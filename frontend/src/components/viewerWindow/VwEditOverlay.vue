<!--
  Edit on the image: the strokes in flight, the brush, the selected cell's outline from its nearest
  plane when it isn't on this one (dashed, to trace against), the one line saying what a drag does, and what the last edit did.
  Paths are in level-0 pixels under one transform, so pan, zoom and turns keep them on the image.
-->
<script setup lang="ts">
import { computed } from 'vue'
import { isBrush, runsOutline, type CellRun, type EditStroke } from '../../utils/viewer/labelEdit'

const props = defineProps<{
  /** SVG matrix from level-0 pixels to canvas CSS px */
  matrix: [number, number, number, number, number, number] | null
  strokes: EditStroke[]
  /** the brush under the pointer: where, how wide, and whether it erases */
  brush: { at: [number, number]; size: number; erase: boolean } | null
  ghost: CellRun[] | null
  hint: string
  /** what the last edit did, or why it was refused */
  note: { text: string; bad?: boolean } | null
}>()
const drawn = computed(() => props.strokes.map(s => {
  const pts = s.tool === 'split' ? [s.pts[0], s.pts[s.pts.length - 1]] : s.pts
  // the first point twice: a line of no length still draws a dab's round ends
  return { ...s, brush: isBrush(s.tool), d: 'M' + [pts[0], ...pts].map(p => p.join(' ')).join('L') }
}))
const ghostPath = computed(() => props.ghost ? runsOutline(props.ghost) : '')
</script>

<template>
  <div class="vw-edit-clip">
    <svg v-if="matrix" class="vw-edit-svg">
      <g :transform="`matrix(${matrix.join(' ')})`">
        <path v-if="ghostPath" class="vw-edit-ghost" :d="ghostPath" />
        <path v-for="s in drawn" :key="s.id" :d="s.d" :stroke-width="s.brush ? s.size : undefined"
              :class="[s.brush ? 'vw-edit-brush' : 'vw-edit-stroke', { 'vw-edit-off': s.tool === 'erase' }]" />
        <circle v-if="brush" class="vw-edit-cursor" :class="{ 'vw-edit-off': brush.erase }"
                :cx="brush.at[0]" :cy="brush.at[1]" :r="brush.size / 2" />
      </g>
    </svg>
    <div class="vw-edit-says">
      <div v-if="hint" class="cc-hud-chip vw-edit-hint">{{ hint }}</div>
      <div v-if="note" class="cc-hud-chip vw-edit-note" :class="{ 'cc-hud-chip-error': note.bad }" role="status">{{ note.text }}</div>
    </div>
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
/* clear of the boxes at both sides */
.vw-edit-says {
  position: absolute; left: 50%; top: 0.75rem; transform: translateX(-50%); width: max-content; max-width: min(38rem, 100% - 16rem);
  display: flex; flex-direction: column; align-items: center; gap: 0.3rem; text-align: center;
}
.vw-edit-says > .cc-hud-chip { pointer-events: none; }
</style>
