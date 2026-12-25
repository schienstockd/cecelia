// The viewer window's side of a model comparison (docs/UI.md → *Comparing models in the preview*): what
// each pane draws, where, and the pointer routed from a mirrored pane to the canvas.
import { computed, ref, shallowRef } from 'vue'
import { useSettingsStore } from '../stores/settings'
import { useViewerStore } from '../stores/viewer'
import { onCanvas, outlinesApply, regionMatrix } from '../utils/modelCompare'
import { l0BoxCorners } from '../utils/viewerPick'
import type { OrbitCamera, ViewerMeta } from '../utils/volumeViewer'
import type { OutlineLayer } from '../components/viewerWindow/VwCompareOutlines.vue'
import type VwCompareMirrors from '../components/viewerWindow/VwCompareMirrors.vue'
import { POPULATION_PALETTE } from '../plots/plot'

/** The extra cells of each compared model. Amber first: the same mark whether one or three are shown. */
export const COMPARE_COLOURS = ['var(--cc-hud-warn)', POPULATION_PALETTE[1], POPULATION_PALETTE[2]]

export function useVwCompare(d: {
  imageUid: string; mode: () => 'plane' | 'volume'; canvas: () => HTMLCanvasElement | null
  canvasSize: () => { w: number; h: number }; meta: () => ViewerMeta | null; cam: () => OrbitCamera
  zLoaded: () => [number, number]; zPlane: () => number; t: () => number
}) {
  const settings = useSettingsStore(), store = useViewerStore()
  /** Only the 2D view: an outline belongs to one plane. */
  const compare = computed(() => {
    const c = store.modelCompare
    return c && c.imageUid === d.imageUid && d.mode() === 'plane' ? c : null
  })
  const compareSide = computed(() => !!compare.value && settings.viewerCompareLayout === 'side')

  const compareMatrix = computed(() => {
    const c = compare.value, m = d.meta(), { w, h } = d.canvasSize()
    if (!c || !m || h <= 0 || !outlinesApply(c, d.zPlane(), d.t())) return null
    const { x0, y0, x1, y1, z } = c.region
    const p = l0BoxCorners({ x0, y0, x1: x1 - 1, y1: y1 - 1, z0: z, z1: z }, d.cam(), m, d.zLoaded(), true, w, h)
    return p ? regionMatrix(c.region, p[0], p[4], p[2]) : null
  })

  const layersOf = (i: number): OutlineLayer[] => {
    const p = compare.value?.panes[i], diff = settings.viewerCompareDiff
    if (!p?.paths) return []
    return [
      { key: 'same', d: p.paths.same },
      // in its own pane the difference is always amber; the overlay tells the models apart
      { key: 'extra', d: p.paths.extra, colour: diff ? COMPARE_COLOURS[0] : undefined },
      { key: 'missing', d: diff ? p.paths.missing : '', dashed: true },
    ]
  }
  /** Over the canvas: the form's model; in the overlay layout, also what each other model adds. */
  const canvasLayers = computed<OutlineLayer[]>(() => {
    const c = compare.value
    if (!c) return []
    if (compareSide.value) return layersOf(0)
    return [...layersOf(0), ...c.panes.slice(1).map((p, i) => ({
      key: `extra-${i}`, d: p.paths?.extra ?? '',
      colour: settings.viewerCompareDiff ? COMPARE_COLOURS[i] : undefined }))]
  })
  const mirrorLayers = computed(() => (compare.value?.panes ?? []).slice(1).map((_, i) => layersOf(i + 1)))

  const mirrors = shallowRef<InstanceType<typeof VwCompareMirrors> | null>(null)
  const setMirrors = (el: unknown) => { mirrors.value = el as InstanceType<typeof VwCompareMirrors> | null }
  function copyToMirrors() {
    const c = d.canvas()
    if (c) mirrors.value?.copyFrom(c)
  }

  const comparePointer = ref<{ x: number; y: number } | null>(null)
  function trackComparePointer(e: PointerEvent) {
    const c = d.canvas()
    if (!compareSide.value || !c) return
    const r = c.getBoundingClientRect()
    comparePointer.value = { x: e.clientX - r.left, y: e.clientY - r.top }
  }
  function leaveCompare() { comparePointer.value = null }
  /** A mirrored pane's event, as the canvas would have got it. */
  function fromMirror<E extends PointerEvent | WheelEvent>(e: E): E {
    const c = d.canvas()
    return c ? onCanvas(e, (e.currentTarget as HTMLElement).getBoundingClientRect(), c.getBoundingClientRect()) : e
  }

  return { compare, compareSide, compareMatrix, canvasLayers, mirrorLayers, setMirrors, copyToMirrors,
           comparePointer, trackComparePointer, leaveCompare, fromMirror }
}
