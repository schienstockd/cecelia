<!--
  Edit on the image: the tools, the stroke in flight, the selected cell's outline from its nearest
  plane when it isn't on this one (dashed, to trace against), and the one line saying what a drag does.
  Paths are in level-0 pixels under one transform, so pan, zoom and turns keep them on the image.
-->
<script setup lang="ts">
import { computed } from 'vue'
import { EDIT_TOOLS, runsOutline, type CellRun, type EditTool } from '../../utils/viewer/labelEdit'
import type { Point } from '../../utils/drawGeometry'

const props = defineProps<{
  /** SVG matrix from level-0 pixels to canvas CSS px */
  matrix: [number, number, number, number, number, number] | null
  stroke: Point[] | null
  ghost: CellRun[] | null
  hint: string
  tool: EditTool
  /** the mask takes edits now */
  ready: boolean
}>()
defineEmits<{ tool: [EditTool] }>()
const strokePath = computed(() => props.stroke?.length ? 'M' + props.stroke.map(p => p.join(' ')).join('L') : '')
const ghostPath = computed(() => props.ghost ? runsOutline(props.ghost) : '')
</script>

<template>
  <div class="vw-edit-clip">
    <svg v-if="matrix" class="vw-edit-svg">
      <g :transform="`matrix(${matrix.join(' ')})`">
        <path v-if="ghostPath" class="vw-edit-ghost" :d="ghostPath" />
        <path v-if="strokePath" class="vw-edit-stroke" :d="strokePath" />
      </g>
    </svg>
    <div v-if="ready" class="vw-edit-tools" role="toolbar" aria-label="Edit tools">
      <button v-for="x in EDIT_TOOLS" :key="x.value" class="cc-btn cc-btn-bare vw-edit-tool"
              :class="{ 'cc-btn-on cc-btn-on-solid': tool === x.value }" :aria-pressed="tool === x.value"
              v-tooltip.right="x.tip" @click="$emit('tool', x.value)">{{ x.name }} <kbd class="cc-fs-2xs">{{ x.key }}</kbd></button>
    </div>
    <div v-if="hint" class="cc-hud-chip vw-edit-hint">{{ hint }}</div>
  </div>
</template>

<style scoped>
.vw-edit-clip { position: absolute; inset: 0; overflow: hidden; pointer-events: none; }
.vw-edit-svg { position: absolute; inset: 0; width: 100%; height: 100%; }
.vw-edit-svg path { fill: none; vector-effect: non-scaling-stroke; stroke-linejoin: round; stroke-linecap: round; }
.vw-edit-stroke { stroke: var(--cc-hud-text); stroke-width: 2; }
.vw-edit-ghost { stroke: var(--cc-hud-text); stroke-width: 1.5; stroke-dasharray: 4 4; }
.vw-edit-tools {
  position: absolute; left: 0.75rem; top: 50%; transform: translateY(-50%); pointer-events: auto;
  display: flex; flex-direction: column; gap: 0.2rem; padding: 0.3rem;
  background: var(--cc-hud-bg); border-radius: var(--cc-radius-md);
}
.vw-edit-tool { justify-content: space-between; gap: 0.9rem; min-width: 6rem; color: var(--cc-hud-text); }
.vw-edit-tool kbd { color: inherit; opacity: 0.65; }
.vw-edit-hint { position: absolute; left: 50%; top: 0.75rem; transform: translateX(-50%); white-space: nowrap; }
</style>
