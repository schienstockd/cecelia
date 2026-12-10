// The viewer window's box tools: the task preview's region box, crop mode's area (the same box,
// no budget, optionally square) and Measure mode's ruler, with their pointer gestures
// (docs/todo/VIEWER_SPLIT_PLAN.md, S2).
//
// The window keeps owning the view state (`meta`, `cam`, `mode`, the canvas); this takes it as refs, so
// nothing here holds a second copy — the `useVwPlayback` pattern. The window's pointer handlers call the
// gesture hooks here (`boxDrawDown`, `rulerDown`, …) and stop when one consumed the event.
import { ref, computed, watch, type Ref } from 'vue'
import { useViewerStore } from '../stores/viewer'
import { visibleRegion as computeVisibleRegion, type VisibleRegion } from '../utils/viewer/visibleRegion'
import { resizeBox, drawnBox, squareBox, previewBoxNeeded, type BoxHandle, type BoxLimits } from '../utils/viewer/previewBox'
import { cropTaskBox, type CropPick } from '../utils/viewer/cropPick'
import { beginRect, updateRect, finishRect, type RectDraft } from '../utils/drawGeometry'
import { placeBox } from '../utils/anchorPosition'
import { fmtMeasure, rulerLength } from '../utils/viewer/cursorReadout'
import { cameraViewL0, l0RectToScreen, screenToL0, type L0Rect } from '../utils/viewerPick'
import type { ViewerMeta, OrbitCamera } from '../utils/volumeViewer'

export interface VwBoxToolsDeps {
  meta: Ref<ViewerMeta | null>
  cam: Ref<OrbitCamera>
  canvas: Ref<HTMLCanvasElement | null>
  /** the canvas in CSS px */
  canvasSize: Ref<{ w: number; h: number }>
  mode: Ref<'plane' | 'volume'>
  /** the version asked for (`meta.valueName` is the one loaded) */
  valueName: Ref<string>
  /** the region the last task preview of this image ran on — seeds the box */
  previewedRegion: Readonly<Ref<VisibleRegion | null>>
  imageUid: string
  /** a press that travels less than this (canvas px) is a click */
  clickMaxTravelPx: number
}

export function useVwBoxTools(d: VwBoxToolsDeps) {
  const { meta, cam, canvas, canvasSize, mode, valueName, previewedRegion, imageUid } = d
  const viewerStore = useViewerStore()

  /** Measure mode is on, and its ruler in L0 pixels (`rulerScreen` draws it). Not persisted, as Edit. */
  const measureMode = ref(false)
  const ruler = ref<{ a: [number, number]; b: [number, number] } | null>(null)

  // ── The preview box (#1554) ───────────────────────────────────────────────────
  // The task preview's region is a box on the image the user owns: seeded from the first preview (the
  // view, capped), then panning leaves it alone and a parameter change re-runs the same box. Edges and
  // corners resize, the grip moves, the pencil draws a new one (`drawGeometry`'s rect gesture). Geometry
  // is `utils/viewer/previewBox.ts`; the box itself is bridged through `viewerStore.previewBox`.
  // An image that fits the budget has no box: the whole image is the region (`previewRegionBox`).
  const boxNeeded = computed(() => !!meta.value && previewBoxNeeded(meta.value.nX, meta.value.nY)
    // a preview of the whole image (split into tissues) ignores the region, so a box would mislead
    && !(viewerStore.previewLabels?.imageUid === imageUid && viewerStore.previewLabels?.wholeImage))
  const ownPreviewBox = computed(() => {
    const b = viewerStore.previewBox
    return boxNeeded.value && b && b.imageUid === imageUid ? b : null
  })
  /** The box the region is computed from: the user's, or the whole image when it needs none — so a pan
   *  doesn't re-run the preview there either. */
  const previewRegionBox = computed<L0Rect | null>(() => {
    const m = meta.value
    if (m && !boxNeeded.value) return { x0: 0, y0: 0, x1: m.nX, y1: m.nY }
    return ownPreviewBox.value
  })
  /** a drag in flight — drawn locally, written to the store on release so the preview re-runs once */
  const boxDraft = ref<L0Rect | null>(null)
  /** the pencil was pressed: the next canvas drag draws a new box */
  const boxDrawing = ref(false)
  let boxRectDraft: RectDraft | null = null

  // ── Crop mode ─────────────────────────────────────────────────────────────────
  // A crop task form asked for an area on THIS image (`utils/viewer/cropPick.ts`): the same box, with
  // no budget and optionally square, edits the crop area instead of the preview region until Use or
  // Cancel. The box is in the L0 px of the version on screen, so Use waits for the form's version.
  const cropPickHere = computed<CropPick | null>(() => {
    const p = viewerStore.cropPick
    return p && p.status === 'drawing' && p.imageUid === imageUid ? p : null
  })
  // The version whose pixels the box is in: the LOADED meta's, not the picker's — `changeVersion` sets
  // `valueName` before the new meta lands, and until then nX/nZ/nT are still the old version's.
  const cropShownVersion = computed(() => meta.value?.valueName || valueName.value || '')
  const cropVersionOk = computed(() => {
    const p = cropPickHere.value, shown = cropShownVersion.value
    return !p || !p.valueName || !shown || p.valueName === shown
  })
  // A box drawn over one version is in that version's pixels; any version change drops it (and re-arms
  // the pencil), so a box can never carry over to another extent.
  watch(cropShownVersion, (now, before) => {
    if (!cropPickHere.value || !before || now === before) return
    if (cropPickHere.value.box) patchCropPick({ box: null })
    boxDraft.value = null; boxRectDraft = null
    boxDrawing.value = true
  })
  const cropBlocked = computed(() =>
    !cropVersionOk.value ? `Show version ${cropPickHere.value?.valueName} to crop it`
    : mode.value !== 'plane' ? 'Switch to 2D to draw'
    : !cropPickHere.value?.box ? 'Draw the area first'
    : '')
  function patchCropPick(patch: Partial<CropPick>) {
    const p = cropPickHere.value
    if (!p) return
    const next = { ...p, ...patch }
    // Square switched on over an existing box: square it now, not on the next drag.
    if (patch.square && next.box) next.box = squareBox(next.box, boxLimits())
    viewerStore.setCropPick(next)
  }
  function useCropPick() {
    const p = cropPickHere.value, m = meta.value
    if (!p?.box || !m || cropBlocked.value) return
    viewerStore.setCropPick({ ...p, status: 'done', result: cropTaskBox(p.box, p.z, p.t, m.nZ, m.nT) })
  }
  // Entering crop mode with no area yet arms the pencil, so the first drag draws it.
  watch(() => cropPickHere.value?.requestId, id => {
    boxDraft.value = null; boxRectDraft = null
    boxDrawing.value = !!id && !cropPickHere.value?.box
  }, { immediate: true })

  /** The box the handles edit: the crop area in crop mode, else the preview region. */
  const activeBox = computed<L0Rect | null>(() =>
    cropPickHere.value ? cropPickHere.value.box : ownPreviewBox.value)
  function commitBox(b: L0Rect) {
    if (cropPickHere.value) patchCropPick({ box: b })
    else viewerStore.setPreviewBox({ imageUid, ...b })
  }
  const boxLimits = (): BoxLimits => {
    const lim = { imageW: meta.value?.nX ?? 1, imageH: meta.value?.nY ?? 1 }
    const p = cropPickHere.value
    return p ? { ...lim, maxSide: Infinity, square: p.square } : lim
  }
  const boxNoun = computed(() => cropPickHere.value ? 'crop area' : 'preview region')

  // Seed: the first preview that lands for this image becomes the box.
  watch(previewedRegion, r => {
    if (!r || !boxNeeded.value || ownPreviewBox.value) return
    viewerStore.setPreviewBox({ imageUid, x0: r.xy.X[0], x1: r.xy.X[1], y0: r.xy.Y[0], y1: r.xy.Y[1] })
  })

  /** The box (or the drag in flight) in canvas CSS px — follows pan and zoom, it is anchored to the image. */
  const previewBoxScreen = computed(() => {
    const r = boxDraft.value ?? activeBox.value
    const m = meta.value, { w, h } = canvasSize.value
    if (!r || !m || mode.value !== 'plane' || h <= 0) return null
    return l0RectToScreen(r, cam.value, m, w, h)
  })

  /** the box's button bar, measured once it renders — `placeBox` needs its size */
  const pboxBarSize = ref({ width: 0, height: 0 })
  function measurePboxBar(el: unknown) {
    if (!(el instanceof HTMLElement)) return
    const { offsetWidth: width, offsetHeight: height } = el
    if (width !== pboxBarSize.value.width || height !== pboxBarSize.value.height) pboxBarSize.value = { width, height }
  }
  /** The bar above the box's top-left corner, kept inside the canvas — the box is clipped to it, so a
   *  bar that followed the corner off-screen would take the controls with it. */
  const previewBarStyle = computed(() => {
    const b = previewBoxScreen.value, { w, h } = canvasSize.value
    if (!b) return undefined
    const p = placeBox({
      anchor: { left: b.x, top: b.y, width: b.w, height: b.h }, box: pboxBarSize.value,
      viewport: { width: w, height: h },
      placement: 'top-start', gap: 6, margin: 4, fallbacks: [],
    })
    return { left: p.left + 'px', top: p.top + 'px' }
  })

  /** canvas-relative L0 point under a pointer event */
  function eventL0(e: PointerEvent): [number, number] | null {
    const c = canvas.value, m = meta.value
    if (!c || !m) return null
    const rect = c.getBoundingClientRect()
    return screenToL0(e.clientX - rect.left, e.clientY - rect.top, cam.value, m, c.clientWidth, c.clientHeight)
  }

  let boxGrab: { handle: BoxHandle; from: [number, number]; box: L0Rect } | null = null
  function onBoxDown(e: PointerEvent, handle: BoxHandle) {
    const b = activeBox.value, p = eventL0(e)
    if (!b || !p) return
    boxGrab = { handle, from: p, box: { x0: b.x0, y0: b.y0, x1: b.x1, y1: b.y1 } }
    ;(e.currentTarget as HTMLElement).setPointerCapture?.(e.pointerId)
  }
  function onBoxMove(e: PointerEvent) {
    const p = boxGrab && eventL0(e)
    if (!boxGrab || !p) return
    boxDraft.value = resizeBox(boxGrab.box, boxGrab.handle, p[0] - boxGrab.from[0], p[1] - boxGrab.from[1],
                               boxLimits())
  }
  function onBoxUp() {
    if (boxGrab && boxDraft.value) commitBox(boxDraft.value)
    boxGrab = null
    boxDraft.value = null
  }
  /** Drop the box back onto what is on screen (capped) — the "follow me here" escape after a long pan. */
  function previewBoxToView() {
    const m = meta.value, c = canvas.value
    if (!m || !c) return
    if (cropPickHere.value) {
      // crop: what is on screen, clipped to the image — no budget
      const v = cameraViewL0(cam.value, m, Math.max(1, c.clientWidth), Math.max(1, c.clientHeight))
      commitBox(drawnBox([v.x0, v.y0], [v.x1, v.y1], boxLimits()))
      return
    }
    const r = computeVisibleRegion({
      view: cameraViewL0(cam.value, m, Math.max(1, c.clientWidth), Math.max(1, c.clientHeight)),
      imageW: m.nX, imageH: m.nY, currentZ: 0, currentT: 0, ndisplay: 2,
    })
    viewerStore.setPreviewBox({ imageUid, x0: r.xy.X[0], x1: r.xy.X[1], y0: r.xy.Y[0], y1: r.xy.Y[1] })
  }
  /** Canvas pointer hooks for the pencil's draw gesture. Return true when they consumed the event. */
  function boxDrawDown(e: PointerEvent): boolean {
    if (!boxDrawing.value || mode.value !== 'plane') return false
    const p = eventL0(e)
    if (!p) return false
    boxRectDraft = beginRect(p)
    ;(e.target as HTMLElement).setPointerCapture?.(e.pointerId)
    return true
  }
  function boxDrawMove(e: PointerEvent): boolean {
    if (!boxRectDraft) return false
    const p = eventL0(e)
    if (p) {
      boxRectDraft = updateRect(boxRectDraft, p)
      boxDraft.value = drawnBox(boxRectDraft.start, p, boxLimits())
    }
    return true
  }
  function boxDrawUp(e: PointerEvent): boolean {
    if (!boxRectDraft) return false
    const p = eventL0(e)
    // click-vs-drag is judged in canvas px (the user's gesture), not L0 px
    const m = meta.value, c = canvas.value
    const toPx = (q: [number, number]): [number, number] => {
      const s = m && c ? l0RectToScreen({ x0: q[0], y0: q[1], x1: q[0], y1: q[1] }, cam.value, m,
                                         c.clientWidth, c.clientHeight) : { x: q[0], y: q[1] }
      return [s.x, s.y]
    }
    if (p && finishRect({ start: toPx(boxRectDraft.start), cur: toPx(p) }, toPx(p))) {
      commitBox(drawnBox(boxRectDraft.start, p, boxLimits()))
    }
    boxRectDraft = null
    boxDraft.value = null
    boxDrawing.value = false
    return true
  }
  // ── Measure mode: a ruler on the image (2D) ───────────────────────────────────────
  // A drag draws a line, its length in the image's unit (`rulerLength` — x and y scaled by their own
  // voxel size). Either end drags; a click or Esc clears it. Anchored in L0 pixels so pan and zoom keep
  // it on the image. A tool on screen, like the select rectangle: not part of the look, not recorded.
  let rulerGrab: 'a' | 'b' | null = null
  /** How close (canvas px) a press must land to an end to drag it rather than start a new line. */
  const RULER_GRAB_PX = 8
  function l0ToCanvas(p: readonly [number, number]): { x: number; y: number } | null {
    const m = meta.value, { w, h } = canvasSize.value
    if (!m || h <= 0) return null
    const s = l0RectToScreen({ x0: p[0], y0: p[1], x1: p[0], y1: p[1] }, cam.value, m, w, h)
    return { x: s.x, y: s.y }
  }
  const rulerScreen = computed(() => {
    const r = ruler.value, m = meta.value
    if (!r || !m || mode.value !== 'plane') return null
    const a = l0ToCanvas(r.a), b = l0ToCanvas(r.b)
    if (!a || !b) return null
    const len = rulerLength(r.a, r.b, m)
    return { a, b, label: `${fmtMeasure(len.value)} ${len.unit}` }
  })
  function rulerDown(e: PointerEvent): boolean {
    // Shift+drag still pans, as in Select mode
    if (!measureMode.value || mode.value !== 'plane' || e.shiftKey) return false
    const p = eventL0(e), c = canvas.value
    if (!p || !c) return false
    const s = rulerScreen.value
    const rect = c.getBoundingClientRect()
    const near = (q: { x: number; y: number }) =>
      Math.hypot(e.clientX - rect.left - q.x, e.clientY - rect.top - q.y) <= RULER_GRAB_PX
    if (s && ruler.value && near(s.b)) rulerGrab = 'b'
    else if (s && ruler.value && near(s.a)) rulerGrab = 'a'
    else { ruler.value = { a: p, b: p }; rulerGrab = 'b' }
    ;(e.target as HTMLElement).setPointerCapture?.(e.pointerId)
    return true
  }
  function rulerMove(e: PointerEvent): boolean {
    if (!rulerGrab || !ruler.value) return false
    const p = eventL0(e)
    if (p) ruler.value = { ...ruler.value, [rulerGrab]: p }
    return true
  }
  function rulerUp(): boolean {
    if (!rulerGrab) return false
    rulerGrab = null
    // a click (no travel) clears rather than leaving a zero-length line
    const s = rulerScreen.value
    if (s && Math.hypot(s.b.x - s.a.x, s.b.y - s.a.y) < d.clickMaxTravelPx) ruler.value = null
    return true
  }


  return {
    measureMode,
    ruler,
    previewRegionBox,
    boxDraft,
    boxDrawing,
    cropPickHere,
    cropBlocked,
    patchCropPick,
    useCropPick,
    boxNoun,
    previewBoxScreen,
    measurePboxBar,
    previewBarStyle,
    onBoxDown,
    onBoxMove,
    onBoxUp,
    previewBoxToView,
    boxDrawDown,
    boxDrawMove,
    boxDrawUp,
    rulerScreen,
    rulerDown,
    rulerMove,
    rulerUp,
  }
}
