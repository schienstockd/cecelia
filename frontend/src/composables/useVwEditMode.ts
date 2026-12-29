// The viewer window's side of Edit: where the pointer is on the mask, why the mask on screen can't be
// edited, and putting an edit's log position into the mask's URL. The tools, the selection and the
// requests are `useVwLabelEdit`; this binds them to the window's view state.
import { computed, onMounted, onUnmounted, toRef, watch, type Ref } from 'vue'
import { useSettingsStore } from '../stores/settings'
import { useWsStore } from '../stores/ws'
import { screenToImagePx, screenToL0, l0RectToScreen } from '../utils/viewerPick'
import { labelDimsMismatch, newerEditSeqs, panDrag, type OrbitCamera, type ViewerMeta } from '../utils/volumeViewer'
import { actionName, EDIT_TOOLS, editHint, isBrush, type EditTool, type LabelEditState } from '../utils/viewer/labelEdit'
import type { OverlayStyle } from '../utils/viewerOverlays'
import { maskPopTable } from '../utils/maskPopTable'
import { OTHER_TRACKS_PX, trackMaskLayer, TRACK_TOOLS, type TrackTool } from '../utils/viewer/trackEdit'
import { useWindowListener } from './useKeepAlive'
import { useVwLabelEdit, type EditStripHooks, type VwLabelEditDeps } from './useVwLabelEdit'
import type { useVwTrackChanges } from './useVwTrackChanges'
import { useVwTrackEdit } from './useVwTrackEdit'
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
  /** move to a plane, as the z slider does */
  setZ: (z: number) => void
  /** move to a timepoint, as the time slider does */
  setT: (t: number) => void
  /** the size of the level the canvas shows */
  renderNX: Ref<number>
  renderNY: Ref<number>
  redraw: () => void
  /** what the waiting edits do to the tracks, which the window's other layers read too */
  changes: ReturnType<typeof useVwTrackChanges>
  /** the tracks on screen are others: draw them again. `ended`: a run on this image ended, so read them again first */
  onTracks: (ended?: boolean) => void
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

  // the Tracks strip gets the outline edits' queue and gives them its clicks: each is asked for when used
  const strip: EditStripHooks = {
    on: () => track.hooks.on(), ready: () => track.hooks.ready(), loading: () => track.hooks.loading(), drawing: () => track.hooks.drawing(),
    pick: () => track.hooks.pick(), draw: () => track.hooks.draw(), onKey: e => track.hooks.onKey(e),
    conflict: () => track.hooks.conflict(),
  }
  const edit = useVwLabelEdit({
    strip,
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
    updating: () => measures.updating.value,
  })
  /** Centre a point (level-0 pixels) that is outside the canvas. */
  function reveal(x: number, y: number) {
    const m = d.meta.value, { w, h } = d.canvasSize.value
    if (!m || h <= 0) return
    const p = l0RectToScreen({ x0: x, y0: y, x1: x, y1: y }, d.cam.value, m, w, h)
    if (p.x < 0 || p.y < 0 || p.x > w || p.y > h) d.cam.value = panDrag(d.cam.value, w / 2 - p.x, h / 2 - p.y, h)
  }
  const track = useVwTrackEdit({
    projectUid: d.projectUid, imageUid: d.imageUid, editing: d.on, valueName: () => d.labelName.value,
    meta: () => d.meta.value, t: d.t, z: d.z, setZ: d.setZ, setT: d.setT, reveal, edit: () => edit, changes: d.changes,
  })
  const measures = useVwMeasureUpdate({ projectUid: d.projectUid, imageUid: d.imageUid, imageName: d.imageName, edit, flags: track.flags,
                                        onRun: () => { void track.reread(); d.onTracks(true) } })

  watch([edit.selected, track.here, track.loose, track.on, d.on], () => d.redraw())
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
  const hint = computed(() => edit.loading.value
    ? `Loading ${track.on.value ? 'tracks' : 'cells'}…${edit.early.value.length ? ' Your click is next' : ''}` : track.on.value ? track.hint.value :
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

  watch([track.on, track.tracks, d.changes.changes], () => d.onTracks())

  /** the cells outlined on the mask */
  const outlined = computed(() => !track.on.value ? edit.selected.value : track.here.value ? [track.here.value.label] : track.loose.value ? [track.loose.value.label] : [])

  /** The tools of the strip that is on: Link and Break need a track, and Link and Draw cell go off by a second press. */
  const tools = computed(() => !track.on.value ? { tools: EDIT_TOOLS, tool: settings.viewerEditTool as string, ready: edit.ready.value } : {
    tools: TRACK_TOOLS.filter(x => x.value !== 'select').map(x => ({ ...x, disabled: !track.picked.value && (x.value === 'link' || x.value === 'break') })),
    tool: track.tool.value as string, ready: track.ready.value })
  const pickTool = (v: string) => track.on.value ? track.setTool(v === track.tool.value ? 'select' : v as TrackTool | 'break') : edit.setTool(v as EditTool)
  /** the row under the Edit bar (`VwEditRow.vue`) */
  const row = computed(() => {
    const s = edit.state.value, { flags, ...box } = track.box.value
    return {
      ...tools.value, ...box, flags, strip: track.strip.value, blocked: edit.blocked.value || (track.on.value ? track.blocked.value : ''),
      foreign: s?.foreign ?? 0, stale: s?.tracks?.stale ?? 0, canRetire: track.canRetire.value, saving: edit.waiting.value > 0, updating: edit.busy.value,
      selected: edit.selected.value, cell: edit.cell.value, stack: (d.meta.value?.nZ ?? 1) > 1,
      brush: isBrush(settings.viewerEditTool) ? settings.viewerEditBrush : null,
    }
  })
  const rowOn = {
    tool: pickTool, 'update:brush': (v: number) => { settings.viewerEditBrush = v },
    fill: edit.fill, merge: edit.merge, remove: edit.remove, clear: edit.clear, discard: edit.discard, retire: track.retire,
    takeOut: track.takeOut, removeTrack: track.removeTrack, split: track.splitOutline, giveBack: track.giveBack, start: track.startTrack, add: track.addCell,
    go: track.flags.go, answer: () => { edit.note.value = null; void track.flags.answerCurrent() }, again: track.flags.again,
  }
  /** the Edit bar (`VwEditBar.vue`), and *Update measures* in it (`VwUpdateMeasures.vue`) */
  const undoName = (word: string, action: string | null | undefined) => { const n = actionName(action); return n && `${word}: ${n}` }
  const bar = computed(() => ({
    strip: track.strip.value, timed: (d.meta.value?.nT ?? 1) > 1,
    canUndo: track.on.value ? track.canUndo.value : edit.canUndo.value, canRedo: edit.canRedo.value,
    undoes: track.on.value && track.flags.canTakeBack.value ? 'Undo: Fine' : undoName('Undo', edit.state.value?.undo), redoes: undoName('Redo', edit.state.value?.redo),
  }))
  const barOn = { 'update:strip': track.setStrip, undo: () => track.on.value ? track.undo() : edit.undo(), redo: edit.redo }
  const update = computed(() => ({
    // nothing to update from a mask that can't be edited here, or with edits of an older one
    state: edit.blocked.value || edit.state.value?.foreign ? null : edit.state.value, updating: measures.updating.value, saving: edit.waiting.value > 0, canRetire: track.canRetire.value, question: measures.question.value,
    images: d.meta.value?.valueNames ?? [], image: d.meta.value?.valueName ?? '', stack: (d.meta.value?.nZ ?? 1) > 1,
  }))
  const updateOn = { update: measures.update, updateAnyway: measures.updateAnyway, goBack: measures.goBack }
  /** The Tracks strip colours each cell by its track; null = the mask keeps its own colour. */
  const trackTable = computed(() => {
    const s = track.on.value ? track.tracks.value : null
    return s && s.valueName === d.labelName.value ? maskPopTable([trackMaskLayer(s)]) : null
  })

  // How Edit draws, whatever the view is set to. A working look: no movie or still records it.
  /** The mask as outlines, unless told to fill it: a filled cell hides the image it is corrected against. */
  const contour = (px: number) => !d.on.value ? px : settings.viewerEditFill ? 0 : px || 1
  /** In the Tracks strip the other tracks are thin, so the selected one stands out. */
  const overlayStyle = (s: OverlayStyle): OverlayStyle => track.on.value ? { ...s, tailPx: OTHER_TRACKS_PX } : s
  watch(() => settings.viewerEditFill, () => d.redraw())

  return { ...edit, ...measures, contour, overlayStyle, matrix, hint, track, outlined, trackTable, row, rowOn, bar, barOn, updateBox: update, updateOn }
}
