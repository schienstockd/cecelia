// The viewer window's side of Edit: where the pointer is on the mask, why the mask on screen can't be
// edited, and putting an edit's log position into the mask's URL. The tools, the selection and the
// requests are `useVwLabelEdit`; this binds them to the window's view state.
import { computed, onMounted, onUnmounted, toRef, watch, type Ref } from 'vue'
import { useSettingsStore } from '../stores/settings'
import { useWsStore } from '../stores/ws'
import { screenToImagePx, screenToL0, l0RectToScreen } from '../utils/viewerPick'
import { labelDimsMismatch, newerEditSeqs, type OrbitCamera, type ViewerMeta } from '../utils/volumeViewer'
import { editHint, type LabelEditState } from '../utils/viewer/labelEdit'
import { useWindowListener } from './useKeepAlive'
import { useVwLabelEdit, type VwLabelEditDeps } from './useVwLabelEdit'
import { useVwMeasureUpdate } from './useVwMeasureUpdate'

export interface VwEditModeDeps extends Pick<VwLabelEditDeps, 'projectUid' | 'imageUid' | 'on' | 't' | 'z' | 'shown'> {
  meta: Ref<ViewerMeta | null>
  cam: Ref<OrbitCamera>
  canvas: Ref<HTMLCanvasElement | null>
  canvasSize: Ref<{ w: number; h: number }>
  mode: Ref<'plane' | 'volume'>
  labelName: Ref<string>
  imageName: () => string
  /** several planes are projected together */
  zWindowActive: Ref<boolean>
  /** a preview or scratch mask stands in for the saved one */
  otherMask: () => boolean
  slabLevel: Ref<number>
  /** the size of the level the canvas shows */
  renderNX: Ref<number>
  renderNY: Ref<number>
  redraw: () => void
  leave: () => void
}

export function useVwEditMode(d: VwEditModeDeps) {
  const settings = useSettingsStore()
  const ws = useWsStore()

  /** Only ever forward: two replies can land out of order, and an older one names a mask already replaced. */
  function setSeq(vn: string, seq: number) {
    const m = d.meta.value
    if (m && seq > (m.labelEditSeqs?.[vn] ?? 0)) m.labelEditSeqs = newerEditSeqs(m.labelEditSeqs, { [vn]: seq })
  }
  function pointer(e: PointerEvent) {
    const c = d.canvas.value, m = d.meta.value
    if (!c || !m) return null
    const r = c.getBoundingClientRect()
    return { m, x: e.clientX - r.left, y: e.clientY - r.top, w: c.clientWidth, h: c.clientHeight }
  }

  const edit = useVwLabelEdit({
    projectUid: d.projectUid, imageUid: d.imageUid, on: d.on, t: d.t, z: d.z, shown: d.shown,
    tool: toRef(settings, 'viewerEditTool'), brush: toRef(settings, 'viewerEditBrush'),
    keepNeighbours: toRef(settings, 'viewerEditKeepNeighbours'),
    valueName: () => d.labelName.value,
    notHere: () => d.zWindowActive.value ? 'Switch off ± planes to edit'
      : d.otherMask() ? 'Close the preview mask to edit'
      : d.meta.value && labelDimsMismatch(d.meta.value, d.labelName.value) ? 'Segmented on another image version' : '',
    toL0: e => {
      const p = pointer(e)
      return p && screenToL0(p.x, p.y, d.cam.value, p.m, p.w, p.h)
    },
    // a zoomed-out view shows every nth pixel, so a click means that one
    shownPixel: e => {
      const p = pointer(e)
      if (!p) return null
      const n = 2 ** d.slabLevel.value
      const at = screenToImagePx(p.x, p.y, p.w, p.h, d.cam.value, p.m, d.renderNX.value, d.renderNY.value)
      return at.in ? [Math.min(at.x * n, p.m.nX - 1), Math.min(at.y * n, p.m.nY - 1)] : null
    },
    onSeq: setSeq,
  })
  const measures = useVwMeasureUpdate({ projectUid: d.projectUid, imageUid: d.imageUid, imageName: d.imageName, edit })

  watch([edit.selected, d.on], () => d.redraw())
  // a saved view or keyframe sets the mode itself, so leaving Edit hangs on the mode, not on the 2D / 3D buttons
  watch(d.mode, m => { if (m !== 'plane' && d.on.value) d.leave() })

  /** SVG matrix from level-0 pixels to the canvas (`l0RectToScreen`, for the whole overlay at once). */
  const matrix = computed<[number, number, number, number, number, number] | null>(() => {
    const m = d.meta.value, { w, h } = d.canvasSize.value
    if (!m || !d.on.value || h <= 0) return null
    const at = (x: number, y: number) => l0RectToScreen({ x0: x, y0: y, x1: x, y1: y }, d.cam.value, m, w, h)
    const o = at(0, 0), i = at(m.nX, 0), j = at(0, m.nY)
    return [(i.x - o.x) / m.nX, (i.y - o.y) / m.nX, (j.x - o.x) / m.nY, (j.y - o.y) / m.nY, o.x, o.y]
  })
  const hint = computed(() =>
    edit.ready.value ? editHint(settings.viewerEditTool, edit.selected.value.length, edit.onPlane.value, edit.gone.value) : '')

  /** A mask was edited, here or in another window: its new log position refetches the mask. */
  function onLabelsEdited(msg: unknown) {
    const e = msg as LabelEditState & { projectUid: string; imageUid: string }
    if (e.projectUid !== d.projectUid || e.imageUid !== d.imageUid || !d.meta.value) return
    if (d.on.value) edit.onEdited(e)
    setSeq(e.valueName, e.seq)
  }
  // back to painting when Alt is let go, here or in another window
  const altUp = (e: Event) => { if (!(e instanceof KeyboardEvent) || e.key === 'Alt') edit.alt.value = false }
  useWindowListener('keyup', altUp)
  useWindowListener('blur', altUp)
  onMounted(() => ws.on('labels:edited', onLabelsEdited))
  onUnmounted(() => ws.off('labels:edited', onLabelsEdited))

  return { ...edit, ...measures, matrix, hint }
}
