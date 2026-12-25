<script setup lang="ts">
/**
 * Outlines of one or more compared models over an image pane (docs/UI.md → *Comparing models in the
 * preview*). The paths are in the region's own pixels; `matrix` puts them on the pane, so a pan or a zoom
 * moves one attribute and rebuilds no path.
 */
export interface OutlineLayer { key: string; d: string; colour?: string; dashed?: boolean }
defineProps<{ layers: OutlineLayer[]; matrix: string | null; cursor: { x: number; y: number } | null }>()
</script>

<template>
  <svg class="vwc-svg" aria-hidden="true">
    <g v-if="matrix" :transform="matrix">
      <template v-for="l in layers" :key="l.key">
        <!-- the dark line under each outline keeps it readable on bright cells -->
        <path v-if="l.d" :d="l.d" class="vwc-halo" />
        <path v-if="l.d" :d="l.d" class="vwc-line" :class="{ 'vwc-dashed': l.dashed }"
              :style="l.colour ? { stroke: l.colour } : undefined" />
      </template>
    </g>
    <path v-if="cursor" class="vwc-cursor" :d="`M${cursor.x - 8} ${cursor.y}h16M${cursor.x} ${cursor.y - 8}v16`" />
  </svg>
</template>

<style scoped>
.vwc-svg { position: absolute; inset: 0; width: 100%; height: 100%; pointer-events: none; }
.vwc-svg path { fill: none; vector-effect: non-scaling-stroke; }
.vwc-halo { stroke: var(--cc-hud-shade); stroke-width: 3.5; }
.vwc-line { stroke: var(--cc-hud-text); stroke-width: 1.5; }
.vwc-dashed { stroke-dasharray: 4 3; }
.vwc-cursor { stroke: var(--cc-hud-text); stroke-width: 1; opacity: 0.7; }
</style>
