<!--
  A still figure that zooms and pans inside its box: what an agent drops on a Workbench (a scratch or kept
  PNG) and a project figure on the Analysis board. Drawn `object-fit: contain`, so the fit is the start;
  Ctrl+wheel (a trackpad pinch) zooms at the cursor, drag pans, double-click toggles 1:1 ↔ fit, and the
  corner chip steps and fits. A plain wheel is left to scroll the board, and shift+wheel to zoom the
  canvas (useCanvasZoom). Maths in utils/imagePanZoom.ts. The view is transient, like the viewer camera:
  it resets when the figure changes.
  `shared` (optional, v-model:shared) holds one view for several figures (the Workbench's Compare) in
  fractions of the figure (`NormView`), since each figure has its own size. Only the figure the user is
  moving writes it, after its own clamp; the others follow and clamp on their own, writing nothing back.
-->
<script setup lang="ts">
import { ref, computed, watch, onBeforeUnmount, useTemplateRef } from 'vue'
import { useBoxSize } from '../composables/usePlotResize'
import { rafCoalesce } from '../utils/rafCoalesce'
import { FIT, containRect, clampView, zoomAt, zoomTo, panBy, nativeScale, maxScale, isFit, toNorm, fromNorm,
  type PanZoom, type Size, type NormView } from '../utils/imagePanZoom'

const props = defineProps<{ src: string; alt?: string; shared?: NormView | null }>()
const emit = defineEmits<{ error: []; 'update:shared': [NormView] }>()

const root = useTemplateRef<HTMLElement>('root')
const view = ref<PanZoom>(FIT)
const box = useBoxSize(root)   // the box fills its slot, so its size never depends on the zoom
const natural = ref<Size>({ w: 0, h: 0 })
const rect = computed(() => containRect(box.value, natural.value))
const cap = computed(() => maxScale(rect.value, natural.value))

// wheel / drag steps land once per frame; a step computed from the PENDING view compounds. Every step
// here is the user's, so it is the one that writes the shared view.
const lead = (v: PanZoom) => { if (props.shared !== undefined) emit('update:shared', toNorm(v, box.value, rect.value)) }
const frame = rafCoalesce<PanZoom>(v => { view.value = v; lead(v) })
const current = () => frame.peek() ?? view.value
const set = (v: PanZoom) => { frame.cancel(); view.value = v; lead(v) }
// another figure moved: follow, clamped here, without writing back
const follow = () => {
  if (!props.shared) return
  frame.cancel()
  view.value = fromNorm(props.shared, box.value, rect.value, cap.value)
}
watch(() => props.shared, follow)

function local(e: MouseEvent) {
  const r = root.value!.getBoundingClientRect()
  return { x: e.clientX - r.left, y: e.clientY - r.top }
}
function stepAt(factor: number, x = box.value.w / 2, y = box.value.h / 2) {
  set(zoomAt(current(), factor, x, y, box.value, rect.value, cap.value))
}
const fit = () => set(FIT)

function onWheel(e: WheelEvent) {
  if (!(e.ctrlKey || e.metaKey)) return
  e.preventDefault()   // not the browser's page zoom
  const p = local(e)
  frame.schedule(zoomAt(current(), Math.exp(-e.deltaY * 0.002), p.x, p.y, box.value, rect.value, cap.value))
}

let drag: { id: number; x: number; y: number } | null = null
const panning = ref(false)
function onPointerDown(e: PointerEvent) {
  if (e.button !== 0 || isFit(view.value)) return
  e.preventDefault(); e.stopPropagation()
  drag = { id: e.pointerId, x: e.clientX, y: e.clientY }
  panning.value = true
  root.value?.setPointerCapture(e.pointerId)
}
function onPointerMove(e: PointerEvent) {
  if (!drag || e.pointerId !== drag.id) return
  const dx = e.clientX - drag.x, dy = e.clientY - drag.y
  drag.x = e.clientX; drag.y = e.clientY
  frame.schedule(panBy(current(), dx, dy, box.value, rect.value, cap.value))
}
function onPointerUp(e: PointerEvent) {
  if (!drag || e.pointerId !== drag.id) return
  drag = null; panning.value = false
}
function onDblClick(e: MouseEvent) {
  if (!isFit(view.value)) return fit()
  const p = local(e)
  set(zoomTo(view.value, Math.max(2, nativeScale(rect.value, natural.value)), p.x, p.y, box.value, rect.value, cap.value))
}

function onLoad(e: Event) {
  const img = e.target as HTMLImageElement
  natural.value = { w: img.naturalWidth, h: img.naturalHeight }
  follow()
}
watch(() => props.src, () => (props.shared ? follow() : fit()))

// a resized panel keeps the zoom, pulled back inside the new box (a shared view is re-read, not written)
watch(box, () => (props.shared ? follow() : set(clampView(current(), box.value, rect.value, cap.value))))
onBeforeUnmount(() => frame.cancel())

const pct = computed(() => {
  const n = nativeScale(rect.value, natural.value)   // shown against the figure's own pixels
  return Math.round((view.value.s / n) * 100)
})
// past 2 screen px per figure px, show the pixels rather than a blur
const pixelated = computed(() => view.value.s / nativeScale(rect.value, natural.value) >= 2)
const imgStyle = computed(() => ({
  transform: `translate(${view.value.tx}px, ${view.value.ty}px) scale(${view.value.s})`,
  imageRendering: pixelated.value ? 'pixelated' as const : undefined,
}))
</script>

<template>
  <div ref="root" class="zi" :class="{ 'zi-zoomed': !isFit(view), 'zi-panning': panning }"
       @wheel="onWheel" @pointerdown="onPointerDown" @pointermove="onPointerMove"
       @pointerup="onPointerUp" @pointercancel="onPointerUp" @dblclick="onDblClick">
    <img class="zi-img" :src="src" :alt="alt ?? ''" :style="imgStyle" draggable="false"
         @load="onLoad" @error="emit('error')" />
    <div class="zi-ctrl" @pointerdown.stop @dblclick.stop>
      <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro" v-tooltip.top="'Zoom out'"
              :disabled="isFit(view)" @click="stepAt(1 / 1.5)"><i class="pi pi-search-minus" /></button>
      <button class="zi-pct cc-btn cc-btn-bare cc-btn-micro cc-fs-2xs" v-tooltip.top="'Fit · Ctrl+wheel zooms, drag pans'" @click="fit">{{ pct }}%</button>
      <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro" v-tooltip.top="'Zoom in'"
              :disabled="view.s >= cap" @click="stepAt(1.5)"><i class="pi pi-search-plus" /></button>
    </div>
  </div>
</template>

<style scoped>
.zi { position: relative; flex: 1; align-self: stretch; min-height: 0; width: 100%; overflow: hidden; touch-action: none; }
/* paper behind the figure only: a saved figure is drawn for white */
.zi-img { position: absolute; inset: 0; width: 100%; height: 100%; object-fit: contain;
  transform-origin: 0 0; user-select: none; background: var(--cc-paper); }
.zi-zoomed { cursor: grab; }
.zi-panning { cursor: grabbing; }
.zi-ctrl { position: absolute; left: 6px; bottom: 6px; display: inline-flex; align-items: center; gap: 2px;
  padding: 1px 3px; border: 1px solid var(--cc-border); border-radius: var(--cc-radius-sm);
  background: var(--cc-surface-2); opacity: 0; transition: opacity 0.12s; }
.zi:hover .zi-ctrl, .zi-zoomed .zi-ctrl { opacity: 1; }
.zi-pct { min-width: 2.6rem; font-variant-numeric: tabular-nums; }
</style>
