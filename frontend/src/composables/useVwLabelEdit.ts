// The viewer's Edit mode: the tool, the selected cells, the stroke in flight and the requests
// (docs/todo/CORRECTION_DIRECT_PLAN.md → P2). The server changes the pixels and keeps the log; an edit
// answers with the log's new `seq`, which `onSeq` puts into the mask's URL, so the plane is refetched.
//
// The window keeps the view state and its pointer handlers; they call `down` / `move` / `up` here and
// stop when one took the event — the `useVwBoxTools` pattern.
import { computed, ref, watch, type Ref } from 'vue'
import { ApiError, errorMessage, getJson, postJson } from '../utils/api'
import { beginStroke, extendStroke, finishStroke, isClickNotDrag, type StrokeDraft } from '../utils/drawGeometry'
import {
  editCommand, ghostPlane, outcomeText, takesText,
  type EditCell, type EditTool, type LabelEditState,
} from '../utils/viewer/labelEdit'

export interface VwLabelEditDeps {
  projectUid: string
  imageUid: string
  /** Edit mode is on */
  on: Ref<boolean>
  /** the segmentation on screen, '' for none */
  valueName: () => string
  /** why the mask on screen can't be edited (a preview, another image version), '' when it can */
  notHere: () => string
  t: Ref<number>
  z: Ref<number>
  /** the canvas shows `t` and `z` now, not the frame before them */
  shown: () => boolean
  tool: Ref<EditTool>
  keepNeighbours: Ref<boolean>
  /** pointer → level-0 pixels (floats), and → the pixel the mask on screen shows there */
  toL0: (e: PointerEvent) => [number, number] | null
  shownPixel: (e: PointerEvent) => [number, number] | null
  onSeq: (valueName: string, seq: number) => void
}

type Reply = LabelEditState & { outcome: string; cell: number }

export function useVwLabelEdit(d: VwLabelEditDeps) {
  const state = ref<LabelEditState | null>(null)
  /** The selected cells at this timepoint; ids are not shared between timepoints. Every action keeps the
   *  selection it was made on: clearing starts a new one, so an edit still in the queue keeps its cells. */
  interface Selection { ids: number[] }
  const current = ref<Selection>({ ids: [] })
  const selected = computed(() => current.value.ids)
  /** Where the one selected cell is (none for several, or while it loads). */
  const cell = ref<EditCell | null>(null)
  const note = ref<{ text: string; bad?: boolean } | null>(null)
  const stroke = ref<StrokeDraft | null>(null)
  /** edits sent and not answered yet */
  const waiting = ref(0)
  /** The press, and whether it has moved: an outline closed on its start is still a drag. */
  let from: { x: number; y: number; moved: boolean } | null = null

  const blocked = computed(() =>
    !d.valueName() ? 'Show a segmentation to edit it' : d.notHere() || state.value?.blocked || '')
  const ready = computed(() => d.on.value && !!state.value && !blocked.value && !state.value.foreign && !state.value.updating)
  const ghost = computed(() => d.on.value ? ghostPlane(cell.value, Math.round(d.z.value)) : null)
  const onPlane = computed(() => !!cell.value?.planes.some(p => p.z === Math.round(d.z.value)))

  const at = () => ({ projectUid: d.projectUid, imageUid: d.imageUid, valueName: d.valueName() })
  const fail = (e: unknown) => { note.value = { text: errorMessage(e), bad: true } }
  function adopt(s: LabelEditState) {
    if (s.valueName !== d.valueName()) return
    state.value = { measured: state.value?.measured, tableIntensity: state.value?.tableIntensity, ...s }
    d.onSeq(s.valueName, s.seq)
  }

  // ── Requests, one at a time: a pick decides what the next key acts on, an edit names the `seq` the one
  // before it left ──────
  let queue: Promise<void> = Promise.resolve()
  function enqueue(run: () => Promise<void>): Promise<void> {
    const vn = d.valueName()
    queue = queue.then(async () => { if (d.valueName() === vn) await run() })
    return queue
  }
  /** `body` gets the selected cells as the queue left them; null = nothing to do. */
  function send(action: string, body: (ids: number[]) => Record<string, unknown> | null = () => ({})): Promise<void> {
    const t = Math.round(d.t.value), on = current.value
    waiting.value++
    return enqueue(async () => {
      const what = body(on.ids)
      if (!what) return
      try {
        const r = await postJson<Reply>('/api/labels/edits',
          { ...at(), action, t, seq: state.value?.seq ?? 0, ...what }, { quiet: [409, 422] })
        adopt(r)
        if (action === 'open') return
        note.value = { text: outcomeText(r.outcome, r.cell) }
        if (action === 'draw' || action === 'merge') on.ids = [r.cell]
        else if (action === 'delete' || action === 'discard') on.ids = []
        if (on === current.value) await loadCell()
      } catch (e) {
        const now = e instanceof ApiError && e.status === 409 ? (e.body as { state?: LabelEditState } | null)?.state : null
        if (now) adopt(now)
        fail(e)
      }
    }).finally(() => { waiting.value-- })
  }

  let cellAsk = 0
  /** Where the one selected cell is. After an undo it may be nowhere: then nothing is selected. */
  async function loadCell(): Promise<void> {
    const ask = ++cellAsk, ids = selected.value
    if (ids.length !== 1) { cell.value = null; return }
    try {
      const c = await getJson<EditCell>('/api/labels/edits/cell',
        { query: { ...at(), t: Math.round(d.t.value), id: ids[0] }, cache: 'no-store' })
      if (ask !== cellAsk) return
      cell.value = c.planes.length ? c : null
      if (!c.planes.length) current.value.ids = []
    } catch (e) { if (ask === cellAsk) fail(e) }
  }

  function pick(e: PointerEvent, add: boolean): Promise<void> {
    const p = d.shownPixel(e)
    if (!p) return Promise.resolve()
    const t = Math.round(d.t.value), z = Math.round(d.z.value), on = current.value
    return enqueue(async () => {
      try {
        const c = await getJson<EditCell>('/api/labels/edits/cell',
          { query: { ...at(), t, z, x: p[0], y: p[1] }, cache: 'no-store' })
        note.value = null
        if (!add) on.ids = c.cell ? [c.cell] : []
        else if (c.cell) on.ids = on.ids.includes(c.cell) ? on.ids.filter(i => i !== c.cell) : [...on.ids, c.cell]
        if (on !== current.value) return
        if (add) await loadCell()
        else { cellAsk++; cell.value = c.cell ? c : null }
      } catch (err) { on.ids = []; fail(err) }     // the next key must not act on the cell before this one
    })
  }

  function clear() { cellAsk++; current.value = { ids: [] }; cell.value = null }

  // ── What the panel and the keys do ────────────────────────────────────────────
  const canUndo = computed(() => ready.value && !!state.value?.undo)
  const canRedo = computed(() => ready.value && !!state.value?.redo)
  const undo = () => { if (canUndo.value || waiting.value) void send('undo') }
  const redo = () => { if (canRedo.value || waiting.value) void send('redo') }
  // merged into the first cell picked
  const merge = () => { if (ready.value)
    void send('merge', ids => ids.length > 1 ? { ids, into: ids[0] } : null) }
  const remove = () => { if (ready.value) void send('delete', ids => ids.length ? { ids } : null) }
  const discard = () => void send('discard')
  function setTool(v: EditTool) { stroke.value = null; from = null; d.tool.value = v }

  function onKey(e: KeyboardEvent): boolean {
    if (!d.on.value || e.defaultPrevented || takesText(e.target as HTMLElement | null)) return false
    const c = editCommand(e)
    if (!c) return false
    if (c.do === 'tool') setTool(c.tool)
    else if (c.do === 'escape') { if (stroke.value) { stroke.value = null; from = null } else clear() }
    else if (c.do === 'delete') remove()
    else ({ undo, redo, merge })[c.do]()
    return true
  }

  // ── Pointer ───────────────────────────────────────────────────────────────────
  // Shift+drag is left to the window: it pans, as in Select mode. So a Shift press only becomes a pick
  // on release, and only when it did not travel.
  function down(e: PointerEvent): boolean {
    if (!d.on.value || e.button !== 0 || e.shiftKey) return false
    if (!ready.value) return false
    if (!d.shown()) return true     // the frame before is still on screen: a stroke would land elsewhere
    from = { x: e.clientX, y: e.clientY, moved: false }
    const p = d.toL0(e)
    stroke.value = d.tool.value === 'draw' && p ? beginStroke(p) : null
    ;(e.target as HTMLElement).setPointerCapture?.(e.pointerId)
    return true
  }
  function move(e: PointerEvent): boolean {
    if (!from) return false
    from.moved ||= !isClickNotDrag([from.x, from.y], [e.clientX, e.clientY])
    const p = d.toL0(e)
    // half a pixel: the outline is cut to pixels on the server
    if (stroke.value && p) stroke.value = extendStroke(stroke.value, p, 0.5)
    return true
  }
  function up(e: PointerEvent): boolean {
    if (!from) return false
    const start = from, s = stroke.value
    from = null
    if (e.type === 'pointercancel') { stroke.value = null; return true }
    // a click picks, in Draw too
    if (!start.moved && isClickNotDrag([start.x, start.y], [e.clientX, e.clientY])) { stroke.value = null; void pick(e, false); return true }
    if (!s) return true
    const points = finishStroke(s, 0.25), z = Math.round(d.z.value)
    const keepNeighbours = d.keepNeighbours.value
    void send('draw', ids => ({ z, points, keepNeighbours, selected: ids.length === 1 ? ids[0] : 0 })).finally(() => { if (stroke.value === s) stroke.value = null })
    return true
  }
  /** A Shift+click the window saw (its pan did not move): add the cell, or take it out. */
  const shiftClick = (e: PointerEvent) => { if (ready.value && d.shown()) void pick(e, true) }

  /** Another window edited this mask (`labels:edited`): take its state, and look the cell up again. */
  function onEdited(s: LabelEditState) {
    if (s.valueName !== d.valueName() || waiting.value || s.seq <= (state.value?.seq ?? 0)) return
    state.value = { measured: state.value?.measured, tableIntensity: state.value?.tableIntensity, ...s }
    void loadCell()
  }

  /** Ask the server again, after the edits on their way: a task may have written the mask. */
  const refresh = (): Promise<void> => !d.on.value || !d.valueName() ? Promise.resolve() : enqueue(async () => {
    try {
      adopt(await getJson<LabelEditState>('/api/labels/edits', { query: at(), cache: 'no-store' }))
      await loadCell()
    } catch (e) { fail(e) }
  })

  // ── Following the window ──────────────────────────────────────────────────────
  watch([d.t, d.z], () => { stroke.value = null; from = null })     // it was drawn on the plane left
  watch(d.t, clear)
  watch([d.on, d.valueName], async ([on, vn]) => {
    clear(); stroke.value = null; from = null; note.value = null; state.value = null
    if (!on || !vn) return
    try {
      const s = await getJson<LabelEditState>('/api/labels/edits', { query: at(), cache: 'no-store' })
      if (!d.on.value || d.valueName() !== vn) return
      adopt(s)
      // reads the whole mask once (its highest id), so the first stroke doesn't wait for that
      if (!s.blocked && !s.foreign && !d.notHere()) void send('open', () => ({ z: Math.round(d.z.value) }))
    } catch (e) { fail(e) }
  }, { immediate: true })

  return {
    state, selected, cell, note, stroke, waiting, blocked, ready, ghost, onPlane, canUndo, canRedo,
    setTool, undo, redo, merge, remove, discard, clear, onKey, down, move, up, shiftClick, onEdited, refresh,
  }
}
