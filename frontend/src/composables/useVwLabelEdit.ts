// The viewer's Edit mode: the tool, the selected cells, the stroke in flight and the requests
// (docs/todo/CORRECTION_DIRECT_PLAN.md → P2). The server changes the pixels and keeps the log; an edit
// answers with the log's new `seq`, which `onSeq` puts into the mask's URL, so the plane is refetched.
//
// The window keeps the view state and its pointer handlers; they call `down` / `move` / `up` here and
// stop when one took the event — the `useVwBoxTools` pattern.
import { computed, ref, shallowRef, watch, type Ref } from 'vue'
import { ApiError, errorMessage, getJson, postJson } from '../utils/api'
import { extendStroke, finishStroke, isClickNotDrag } from '../utils/drawGeometry'
import {
  editCommand, ghostPlane, isBrush, outcomeText, stepBrush,
  type EditCell, type EditStroke, type EditTool, type LabelEditState,
} from '../utils/viewer/labelEdit'
import { undoKey } from '../utils/undoKey'
import { takesText } from '../utils/typingTarget'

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
  /** brush width, level-0 pixels */
  brush: Ref<number>
  keepNeighbours: Ref<boolean>
  /** pointer → level-0 pixels (floats), and → the pixel the mask on screen shows there */
  toL0: (e: PointerEvent) => [number, number] | null
  shownPixel: (e: PointerEvent) => [number, number] | null
  onSeq: (valueName: string, seq: number) => void
  /** a task is putting the edits into the mask */
  updating?: () => boolean
  /** the Tracks strip (`useVwTrackEdit`), which takes the clicks, keys and drawn cells while it is on */
  strip?: EditStripHooks
}

/** What a strip with its own meaning for a click answers; asked at the click, so a later key can't change it. */
export interface EditStripHooks {
  on: () => boolean
  ready: () => boolean
  /** its tracks are on their way */
  loading: () => boolean
  drawing: () => boolean
  /** gets the cell under the click, `cell: 0` for background, null when it could not be read */
  pick: () => (cell: EditCell | null) => Promise<void>
  /** what a drawn outline is sent with, worked out when its turn comes (null: not sent), and what to do with the answer */
  draw: () => { body: () => Promise<Record<string, unknown> | null>; done: (r: EditReply) => Promise<void> }
  onKey: (e: KeyboardEvent) => boolean
  /** the server refused an edit because this window's picture is old */
  conflict: () => void
}

export type EditReply = LabelEditState & {
  outcome: string; cell: number; from?: number; joined?: boolean
  mothers?: { joined: number; cut: number }; giveBack?: { trackId: number; other: number } | null
}

export function useVwLabelEdit(d: VwLabelEditDeps) {
  const state = ref<LabelEditState | null>(null)
  /** The selected cells at this timepoint; ids are not shared between timepoints. Every action keeps the
   *  selection it was made on: clearing starts a new one, so an edit still in the queue keeps its cells.
   *  `gone`: the cells it had, when it is empty because they are no more, not because nothing was picked
   *  (empty: a click that found out nothing). Erase and Split reach any cell only with nothing picked. */
  interface Selection { ids: number[]; gone?: number[] }
  const select = (on: Selection, ids: number[]) => { on.ids = ids; on.gone = undefined }
  const lose = (on: Selection, gone: number[]) => { on.ids = []; on.gone = gone }
  const current = ref<Selection>({ ids: [] })
  const selected = computed(() => current.value.ids)
  /** Where the one selected cell is (none for several, or while it loads). */
  const cell = ref<EditCell | null>(null)
  const note = ref<{ text: string; bad?: boolean } | null>(null)
  /** The stroke being drawn, last, and those sent and not answered yet: each stays on screen until then. */
  const strokes = shallowRef<EditStroke[]>([])
  const stroke = computed(() => strokes.value[strokes.value.length - 1] ?? null)
  const dropStroke = (id: number) => { strokes.value = strokes.value.filter(s => s.id !== id) }
  let strokeId = 0
  /** Where the pointer is, and whether Alt is held: the brush's circle. */
  const hover = ref<[number, number] | null>(null)
  const alt = ref(false)
  /** edits sent and not answered yet */
  const waiting = ref(0)
  /** The press, and whether it has moved: an outline closed on its start is still a drag. */
  let from: { x: number; y: number; moved: boolean; stroke: number } | null = null
  /** Edit was just opened and the mask's state is on its way */
  const starting = ref(false)
  /** Clicks made while loading, done in order once it is over: where they were. A plain one starts anew, as it does later. */
  let press: { x: number; y: number } | null = null
  const early = shallowRef<{ p: [number, number]; t: number; z: number; add: boolean }[]>([])
  function keep(e: PointerEvent, add: boolean) {
    const p = d.shownPixel(e)
    if (p) early.value = [...(add ? early.value : []), { p, t: Math.round(d.t.value), z: Math.round(d.z.value), add }]
  }
  /** Let go of the press; true when a stroke went with it. */
  function dropPress(): boolean {
    const id = from?.stroke
    from = null
    if (!id) return false
    dropStroke(id)
    return true
  }

  const blocked = computed(() =>
    !d.valueName() ? 'Show a segmentation to edit it' : d.notHere() || state.value?.blocked || '')
  /** a task is writing the mask, or was just sent off to: the state says so later */
  const busy = computed(() => !!state.value && (!!state.value.updating || !!d.updating?.()))
  const ready = computed(() => d.on.value && !!state.value && !blocked.value && !state.value.foreign && !busy.value)
  const ghost = computed(() => d.on.value ? ghostPlane(cell.value, Math.round(d.z.value)) : null)
  const strip = () => d.strip?.on() ? d.strip : null
  const loading = computed(() => d.on.value && !blocked.value && (starting.value || (ready.value && !!strip()?.loading())))
  const brushAt = computed(() => ready.value && !strip() && hover.value && isBrush(d.tool.value)
    ? { at: hover.value, size: d.brush.value, erase: d.tool.value === 'erase' || alt.value } : null)
  const gone = computed(() => !!current.value.gone)
  const onPlane = computed(() => !!cell.value?.planes.some(p => p.z === Math.round(d.z.value)))

  const at = () => ({ projectUid: d.projectUid, imageUid: d.imageUid, valueName: d.valueName() })
  /** the log positions edits of this window made (undo and redo too), as `mask|seq` */
  const made = new Set<string>()
  /** The `open` on its way: edits wait for it (it starts the log they go into), clicks don't. */
  let opening: Promise<void> = Promise.resolve()
  const opened = () => opening
  /** the log `open` started, and the position the state named before there was one */
  let began: { vn: string; from: number; to: number } | null = null
  /** From position `from` to `to` the log holds nothing but what was done here. */
  function onlyMine(from: number, to: number): boolean {
    // a log starts counting at the clock, so the step onto its first position is a big one
    const start = began && began.vn === d.valueName() && from === began.from && to >= began.to ? began.to : from
    for (let n = start + 1; n <= to; n++) if (!made.has(`${d.valueName()}|${n}`)) return false
    return to >= from
  }
  const fail = (e: unknown) => { note.value = { text: errorMessage(e), bad: true } }
  function adopt(s: LabelEditState) {
    if (s.valueName !== d.valueName()) return
    state.value = { measured: state.value?.measured, tableIntensity: state.value?.tableIntensity, trackMeasured: state.value?.trackMeasured, ...s }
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
  type Body = Record<string, unknown> | null
  /** One edit, now; the caller holds the queue. Null when it was refused, which `note` then says. */
  async function post(action: string, what: Record<string, unknown>): Promise<EditReply | null> {
    await opening
    try {
      const r = await postJson<EditReply>('/api/labels/edits',
        { ...at(), action, seq: state.value?.seq ?? 0, ...what }, { quiet: [409, 422] })
      made.add(`${r.valueName}|${r.seq}`)
      adopt(r)
      return r
    } catch (e) {
      const now = e instanceof ApiError && e.status === 409 ? (e.body as { state?: LabelEditState } | null)?.state : null
      if (now) { adopt(now); strip()?.conflict() }
      fail(e)
      return null
    }
  }
  /** `body` gets the selected cells as the queue left them; null = nothing to do. `done`: the answer is the
   *  caller's, and the selected cells stay. */
  function send(action: string, body: (ids: number[]) => Body | Promise<Body> = () => ({}),
                done?: (r: EditReply) => Promise<void> | void): Promise<void> {
    const t = Math.round(d.t.value), on = current.value
    waiting.value++
    return enqueue(async () => {
      const what = await body(on.ids)
      if (!what) return
      const of = action === 'undo' ? state.value?.undo : action === 'redo' ? state.value?.redo : null
      const r = await post(action, { t, ...what })
      // what is said is about that frame, which may be left by now
      const late = () => { if (Math.round(d.t.value) !== t && !note.value?.bad) note.value = null }
      if (done) { if (r) { await done(r); late() } return }
      if (r) {
        note.value = { text: outcomeText(r.outcome, r.cell, of) }
        late()
        if (action === 'draw' || action === 'paint' || action === 'merge') select(on, [r.cell])
        else if (action === 'split') select(on, [r.from ?? 0, r.cell].filter(i => i > 0))
        // the part split off is no cell any more
        else if (action === 'undo' && r.redo === 'split' && on.ids.length > 1) select(on, on.ids.filter(i => i !== r.cell))
        else if (action === 'delete') lose(on, on.ids)
        else if (action === 'discard') select(on, [])
      }
      if (on === current.value) await loadCell()
    }).finally(() => { waiting.value-- })
  }

  let cellAsk = 0
  /** Where the one selected cell is. After an edit or an undo it may be nowhere: then nothing is selected,
   *  until an undo brings it, or the several deleted at once, back. */
  async function loadCell(): Promise<void> {
    const ask = ++cellAsk, on = current.value, ids = on.ids.length ? on.ids : on.gone ?? []
    if (on.ids.length > 1 || !ids.length) { cell.value = null; return }
    try {
      const cells = await Promise.all(ids.map(id => getJson<EditCell>('/api/labels/edits/cell',
        { query: { ...at(), t: Math.round(d.t.value), id }, cache: 'no-store' })))
      if (ask !== cellAsk) return
      const here = cells.filter(c => c.planes.length)
      cell.value = here.length === 1 ? here[0] : null
      if (here.length) select(on, here.map(c => c.cell)); else lose(on, ids)
    } catch (e) { if (ask === cellAsk) fail(e) }
  }

  function pick(e: PointerEvent, add: boolean): Promise<void> {
    const p = d.shownPixel(e)
    return p ? pickAt(p, add) : Promise.resolve()
  }
  function pickAt(p: [number, number], add: boolean): Promise<void> {
    const t = Math.round(d.t.value), z = Math.round(d.z.value), on = current.value, theirs = strip()?.pick()
    return enqueue(async () => {
      try {
        const c = await getJson<EditCell>('/api/labels/edits/cell',
          { query: { ...at(), t, z, x: p[0], y: p[1] }, cache: 'no-store' })
        note.value = null
        if (theirs) { await theirs(c); return }
        if (!add) select(on, c.cell ? [c.cell] : [])
        else if (c.cell) select(on, on.ids.includes(c.cell) ? on.ids.filter(i => i !== c.cell) : [...on.ids, c.cell])
        if (on !== current.value) return
        if (add) await loadCell()
        else { cellAsk++; cell.value = c.cell ? c : null }
      } catch (err) {     // the next key must not act on the cell before this one
        if (theirs) { await theirs(null); fail(err); return }
        lose(on, []); fail(err)
        if (on === current.value) { cellAsk++; cell.value = null }
      }
    })
  }

  /** Select one cell of this timepoint by its id. */
  function selectCell(id: number): Promise<void> {
    clear()
    const on = current.value
    return enqueue(async () => { select(on, [id]); if (on === current.value) await loadCell() })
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
  const fill = () => { if (ready.value) {
    const keepNeighbours = d.keepNeighbours.value
    void send('fill', ids => ids.length === 1 ? { selected: ids[0], keepNeighbours } : null)
  } }
  const remove = () => { if (ready.value) void send('delete', ids => ids.length ? { ids } : null) }
  const discard = () => void send('discard')
  function setTool(v: EditTool) { dropPress(); d.tool.value = v }

  function onKey(e: KeyboardEvent): boolean {
    if (!d.on.value || e.defaultPrevented) return false
    if (!undoKey(e) && takesText(e.target as HTMLElement | null)) return false
    const s = strip()
    if (s) return s.onKey(e)
    // kept from the browser, which opens its menu bar on Alt
    if (e.key === 'Alt' && d.tool.value === 'paint') { alt.value = true; return true }
    const c = editCommand(e)
    if (!c) return false
    if (c.do === 'tool') setTool(c.tool)
    else if (c.do === 'brush') d.brush.value = stepBrush(d.brush.value, c.by)
    else if (c.do === 'escape') { if (!dropPress()) clear() }
    else if (c.do === 'delete') remove()
    else ({ undo, redo, fill, merge })[c.do]()
    return true
  }

  // ── Pointer ───────────────────────────────────────────────────────────────────
  // Shift+drag is left to the window: it pans, as in Select mode. So a Shift press only becomes a pick
  // on release, and only when it did not travel.
  function down(e: PointerEvent): boolean {
    if (!d.on.value || e.button !== 0 || e.shiftKey) return false
    const s = strip()
    press = null; early.value = []
    // a brush would leave paint nobody saw coming; anything else picks on a click
    if (loading.value) { if ((s || !isBrush(d.tool.value)) && d.shown()) press = { x: e.clientX, y: e.clientY }; return false }
    if (!ready.value || (s && !s.ready())) return false
    if (!d.shown()) return true     // the frame before is still on screen: a stroke would land elsewhere
    const p = d.toL0(e), tool = s ? (s.drawing() ? 'draw' : 'select') : d.tool.value === 'paint' && e.altKey ? 'erase' : d.tool.value
    from = { x: e.clientX, y: e.clientY, moved: false, stroke: 0 }
    if (tool !== 'select' && p) {
      from.stroke = ++strokeId
      strokes.value = [...strokes.value, { id: strokeId, tool, size: d.brush.value, pts: [p] }]
    }
    ;(e.target as HTMLElement).setPointerCapture?.(e.pointerId)
    return true
  }
  function move(e: PointerEvent): boolean {
    if (!d.on.value) return false
    const p = d.toL0(e)
    hover.value = p; alt.value = e.altKey
    if (!from) return false
    from.moved ||= !isClickNotDrag([from.x, from.y], [e.clientX, e.clientY])
    const id = from.stroke
    // half a pixel: the outline is cut to pixels on the server
    if (id && p) strokes.value = strokes.value.map(s => s.id === id ? { ...s, ...extendStroke(s, p, 0.5) } : s)
    return true
  }
  function up(e: PointerEvent): boolean {
    if (press) {      // the drag was the window's; a click waits for the load
      if (e.type !== 'pointercancel' && isClickNotDrag([press.x, press.y], [e.clientX, e.clientY])) keep(e, false)
      press = null
      return false
    }
    if (!from) return false
    const s = strokes.value.find(x => x.id === from?.stroke)
    if (e.type === 'pointercancel') { dropPress(); return true }
    // a click picks, but with a brush it is a dab
    if (!(s && isBrush(s.tool)) && !from.moved && isClickNotDrag([from.x, from.y], [e.clientX, e.clientY])) { dropPress(); void pick(e, false); return true }
    from = null
    if (!s) return true
    const { tool, size } = s, z = Math.round(d.z.value), keepNeighbours = d.keepNeighbours.value
    const points = tool === 'split' ? [s.pts[0], s.pts[s.pts.length - 1]] : finishStroke(s, 0.25)
    const one = (ids: number[]) => ids.length === 1 ? ids[0] : 0
    const on = current.value, theirs = strip()?.draw()
    if (theirs) {
      void send(tool, async () => { const more = await theirs.body(); return more && { z, points, keepNeighbours, ...more } }, theirs.done).finally(() => dropStroke(s.id))
      return true
    }
    void send(tool, ids => {
      // a stroke for a cell that is gone still names it, and the server says so
      const lost = ids.length ? undefined : on.gone
      if (lost && !lost.length) { note.value = { text: 'Select a cell first, or press Esc', bad: true }; return null }
      if (tool === 'erase') return { z, points, size, ids: lost ?? ids }
      if (tool === 'split') return { z, points, selected: lost?.[0] ?? one(ids) }
      return { z, points, keepNeighbours, selected: one(ids), ...(tool === 'paint' && { size }) }
    }).finally(() => dropStroke(s.id))
    return true
  }
  /** A Shift+click the window saw (its pan did not move): add the cell, or take it out. */
  const shiftClick = (e: PointerEvent) => {
    if (strip() || !d.shown()) return
    if (loading.value) keep(e, true)
    else if (ready.value) void pick(e, true)
  }

  /** Another window edited this mask (`labels:edited`): take its state, and look the cell up again. */
  function onEdited(s: LabelEditState) {
    if (s.valueName !== d.valueName() || waiting.value || s.seq <= (state.value?.seq ?? 0)) return
    state.value = { measured: state.value?.measured, tableIntensity: state.value?.tableIntensity, trackMeasured: state.value?.trackMeasured, ...s }
    void loadCell()
  }

  /** Ask the server again, after the edits on their way: a task may have written the mask. */
  const refresh = (): Promise<void> => !d.on.value || !d.valueName() ? Promise.resolve() : enqueue(async () => {
    try {
      adopt(await getJson<LabelEditState>('/api/labels/edits', { query: at(), cache: 'no-store' }))
      await loadCell()
    } catch (e) { fail(e) }
  })

  /** Reads the whole mask once (its highest id), so the first stroke doesn't wait for that. */
  async function open(vn: string): Promise<void> {
    const from = state.value?.seq ?? 0
    try {
      const r = await postJson<EditReply>('/api/labels/edits', { ...at(), action: 'open', seq: from, t: Math.round(d.t.value), z: Math.round(d.z.value) }, { quiet: [409, 422] })
      if (r.valueName !== vn || d.valueName() !== vn || r.seq < (state.value?.seq ?? 0)) return
      made.add(`${vn}|${r.seq}`)
      if (r.seq !== from) began = { vn, from, to: r.seq }
      adopt(r)
    } catch (e) { if (d.on.value && d.valueName() === vn) fail(e) }
  }

  // ── Following the window ──────────────────────────────────────────────────────
  const forget = () => { from = null; press = null; early.value = []; strokes.value = [] }
  watch(loading, on => {
    const made = early.value
    early.value = []
    if (!on && ready.value) for (const e of made) if (e.t === Math.round(d.t.value) && e.z === Math.round(d.z.value)) void pickAt(e.p, e.add)
  })
  watch([d.t, d.z], forget)     // they were drawn on the plane left
  watch(d.t, () => { clear(); note.value = null })     // what was said was about that frame
  watch([d.on, d.valueName], async ([on, vn]) => {
    clear(); forget(); note.value = null; state.value = null; began = null
    starting.value = on && !!vn
    if (!on || !vn) return
    try {
      const s = await getJson<LabelEditState>('/api/labels/edits', { query: at(), cache: 'no-store' })
      if (!d.on.value || d.valueName() !== vn) return
      adopt(s)
      if (!s.blocked && !s.foreign && !d.notHere()) opening = open(vn)
    } catch (e) { if (d.on.value && d.valueName() === vn) fail(e) } finally { if (d.valueName() === vn) starting.value = false }
  }, { immediate: true })

  return {
    state, selected, cell, note, stroke, strokes, brushAt, hover, alt, waiting, blocked, busy, ready, loading, early, ghost, onPlane, gone, canUndo, canRedo,
    setTool, undo, redo, fill, merge, remove, discard, clear, onKey, down, move, up, shiftClick, onEdited, refresh,
    enqueue, send, post, opened, onlyMine, selectCell, dropPress, fail,
  }
}
