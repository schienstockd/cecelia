<!--
  The Tracks strip on the image: the selected track (past solid, future dashed, a dot per cell; white with a dark edge,
  so it shows on any cell and among any tracks), the connection a
  Link would make, and each cell's track number. The other tracks are the renderer's own lines, darkened.
  Points are level-0 pixels under Edit's matrix, so pan, zoom and turns keep them on the image.
-->
<script setup lang="ts">
import { computed } from 'vue'
import { overlayPlaneWindow, trackIdHex } from '../../utils/viewerOverlays'
import { TRACK_JUMP } from '../../plots/fixedColours'
import { NUMBERS_MAX, trackPaths, trackNumberColour, type TrackCell } from '../../utils/viewer/trackEdit'

type Matrix = [number, number, number, number, number, number]
const props = defineProps<{
  matrix: Matrix | null
  size: { w: number; h: number }
  line: { colour: string; t: number; cells: TrackCell[] } | null
  joining: { from: [number, number]; to: [number, number]; on: boolean } | null
  numbers: (TrackCell & { track: number })[]
  /** the selected track, 0 for none */
  track: number
  /** the selected track's jumps (`jumpPath`), drawn in red */
  jump?: string
  plane: number
  /** planes away from this one a cell still gets its number */
  zTol: number
}>()
const paths = computed(() => props.line ? trackPaths(props.line.cells, props.line.t) : null)
const core = computed(() => props.line ? trackNumberColour(props.line.colour) : '')
const labels = computed(() => {
  if (!props.matrix) return []
  const [a, b, c, d, e, f] = props.matrix, { w, h } = props.size
  const [lo, hi] = overlayPlaneWindow([props.plane, props.plane], props.zTol, 'plane')
  const all = props.numbers.flatMap(n => {
    const x = a * n.x + c * n.y + e, y = b * n.x + d * n.y + f, on = n.track === props.track
    if (x < 0 || y < 0 || x > w || y > h || (!on && (n.z < lo || n.z > hi))) return []
    return [{ key: n.label, x, y, on, text: String(n.track), colour: trackNumberColour(trackIdHex(n.track)) }]
  })
  return all.length > NUMBERS_MAX ? all.filter(n => n.on) : all
})
</script>

<template>
  <svg v-if="matrix" class="vw-track-svg">
    <g :transform="`matrix(${matrix.join(' ')})`" fill="none">
      <template v-if="line && paths">
        <path class="vw-track-future-edge" :d="paths.future" />
        <path class="vw-track-future" :d="paths.future" />
        <path class="vw-track-edge" :d="paths.past" />
        <path class="vw-track-white" :d="paths.past" />
        <path class="vw-track-line" :d="paths.past" :stroke="core" />
        <path v-if="jump" class="vw-track-jump" :d="jump" :stroke="TRACK_JUMP" />
        <path class="vw-track-dot-edge" :d="paths.futureDots + paths.pastDots" />
        <path class="vw-track-dot" :d="paths.futureDots + paths.pastDots" />
      </template>
      <path v-if="joining" class="vw-track-join" :class="{ 'vw-track-join-on': joining.on }"
            :d="`M${joining.from.join(' ')}L${joining.to.join(' ')}`" />
    </g>
    <text v-for="n in labels" :key="n.key" :x="n.x + 10" :y="n.y - 10" :style="{ fill: n.colour }" class="vw-track-no cc-fs-xs"
          :class="{ 'vw-track-no-dim': track > 0 && !n.on }">{{ n.text }}</text>
  </svg>
</template>

<style scoped>
.vw-track-svg { position: absolute; inset: 0; width: 100%; height: 100%; overflow: hidden; pointer-events: none; }
.vw-track-svg path { vector-effect: non-scaling-stroke; stroke-linecap: round; stroke-linejoin: round; }
.vw-track-edge { stroke: var(--cc-hud-halo); stroke-width: 10; }
.vw-track-white { stroke: var(--cc-hud-text); stroke-width: 7; }
.vw-track-line, .vw-track-jump { stroke-width: 3.5; }
.vw-track-future-edge { stroke: var(--cc-hud-halo); stroke-width: 7; }
.vw-track-future { stroke: var(--cc-hud-text); stroke-width: 3; stroke-dasharray: 4 7; }
.vw-track-dot-edge { stroke: var(--cc-hud-halo); stroke-width: 8; }
.vw-track-dot { stroke: var(--cc-hud-text); stroke-width: 5; }
.vw-track-join { stroke: var(--cc-hud-text); stroke-width: 2; stroke-dasharray: 6 5; opacity: 0.5; }
.vw-track-join-on { opacity: 1; }
.vw-track-no { font-weight: 600; paint-order: stroke; stroke: var(--cc-hud-halo); stroke-width: 3px; }
.vw-track-no-dim { opacity: 0.8; }
</style>
