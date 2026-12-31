// The Tracks strip of the viewer's Edit mode: the selected track, the tool and what each sends
// (docs/todo/TRACK_DIRECT_PLAN.md → T2). It shares the outline edits' queue, log and undo (`useVwLabelEdit`),
// which hands it the clicks, keys and drawn cells while it is on.
//
// What is on screen is `tracks`: the stored tracks with the waiting edits on them, both of the stamp the state names.
// A request that names a track sends the stamp of the tracks DRAWN. When the state names others, the drawn ones are
// loaded again and the selection is dropped first (`fresh`), so an id never stands for a track nobody has seen.
import { computed, onScopeDispose, ref, shallowRef, watch, type Ref } from 'vue'
import { ApiError, errorMessage, getJson, isAbort, postJson } from '../utils/api'
import { debouncedLatest } from '../utils/debouncedLatest'
import { overlaysUrl, trackIdHex, type OverlayPayload } from '../utils/viewerOverlays'
import type { ViewerMeta } from '../utils/volumeViewer'
import { outcomeText, type EditCell } from '../utils/viewer/labelEdit'
import {
  cellAt, linkWarning, numberedCells, shownTracks, trackCells, trackCommand, trackHint, trackOf, withTrackChanges, TRACKS_MOVED,
  type EditStrip, type ShownTracks, type TrackCell, type TrackTool,
} from '../utils/viewer/trackEdit'
import type { EditReply, EditStripHooks, useVwLabelEdit } from './useVwLabelEdit'
import type { useVwTrackChanges } from './useVwTrackChanges'
import { useVwTrackAdd, type PickedTrack } from './useVwTrackAdd'
import { useVwTrackFlags } from './useVwTrackFlags'
import type { TrackIssue } from '../lib/trackCorrection'
import { flagTarget, isJointOutline } from '../utils/viewer/trackFlags'

type LabelEdit = Pick<ReturnType<typeof useVwLabelEdit>,
  'state' | 'ready' | 'busy' | 'note' | 'hover' | 'waiting' | 'selected' | 'canUndo' | 'undo' | 'redo' | 'clear' | 'refresh'
  | 'enqueue' | 'send' | 'post' | 'opened' | 'onlyMine' | 'selectCell' | 'setTool' | 'dropPress' | 'fail'>

export function useVwTrackEdit(d: {
  projectUid: string; imageUid: string
  /** Edit mode is on */
  editing: Ref<boolean>
  valueName: () => string
  meta: () => Pick<ViewerMeta, 'voxelUm' | 'nZ' | 'nT'> | null
  t: Ref<number>
  z: Ref<number>
  setZ: (z: number) => void
  setT: (t: number) => void
  /** move the picture when this point (level-0 pixels) is outside it */
  reveal: (x: number, y: number) => void
  /** called when used, not here: the two are made together */
  edit: () => LabelEdit
  changes: ReturnType<typeof useVwTrackChanges>
}) {
  const strip = ref<EditStrip>('cells')
  const on = computed(() => d.editing.value && strip.value === 'tracks')
  const tool = ref<TrackTool>('select')
  const tracks = shallowRef<ShownTracks | null>(null)
  /** The selected track. */
  const picked = shallowRef<PickedTrack | null>(null)
  /** After a Link: the end it cut off, and the track it was taken from. Good until the next edit. */
  const offer = ref<{ seq: number; trackId: number; other: number } | null>(null)
  /** The cell under the pointer while linking: what to know before the link is made, or why it can't be. */
  const target = shallowRef<{ cell: EditCell; track: number; z: number; t: number; seq: number; stamp: string; warns: string; error: string } | null>(null)

  const voxel = (): ViewerMeta['voxelUm'] => d.meta()?.voxelUm ?? [1, 1, 1]
  const frame = () => Math.round(d.t.value)
  const cells = computed<TrackCell[]>(() => tracks.value && picked.value ? trackCells(tracks.value, picked.value.id, voxel()) : [])
  const here = computed(() => cells.value.find(c => c.t === frame()) ?? null)
  const before = computed(() => cells.value.filter(c => c.t < frame()).at(-1) ?? null)
  const colour = computed(() => picked.value ? trackIdHex(picked.value.id) : '')

  function clear() { picked.value = null; add.clicked.value = null; offer.value = null; target.value = null; if (tool.value === 'link') tool.value = 'select' }
  function select(id: number) {
    const s = tracks.value, rows = id > 0 ? s?.byTrack.get(id) : undefined
    if (!s || !rows) { clear(); return }
    if (picked.value?.id !== id) { offer.value = null; target.value = null }
    add.clicked.value = null
    picked.value = { id, cells: new Set(rows.map(r => s.payload.cells.label![r])) }
  }

  // ── The tracks on screen ──────────────────────────────────────────────────────
  let stored: { valueName: string; payload: OverlayPayload } | null = null
  let job: { key: string; ac: AbortController; done: Promise<void> } | null = null
  const stated = computed(() => {
    const s = d.edit().state.value
    return s && s.valueName === d.valueName() && s.tracks?.stamp ? { valueName: s.valueName, stamp: s.tracks.stamp, seq: s.seq } : null
  })
  const named = computed(() => on.value ? stated.value : null)
  type Named = NonNullable<typeof named.value>
  /** tracks to read again although nothing names others (`reread`) */
  let old: ShownTracks | null = null
  /** a load is on its way */
  const busy = ref(false)
  const isShown = (n: Named, s = tracks.value) => !!s && s !== old && s.valueName === n.valueName && s.stamp === n.stamp && s.seq >= n.seq

  /** Settles once the tracks on screen are those the state names; true when they are. The newest call wins. */
  async function fresh(): Promise<boolean> {
    const n = named.value
    if (!n) { job?.ac.abort(); job = null; busy.value = false; tracks.value = null; clear(); return false }
    if (!isShown(n)) {
      const key = `${n.valueName}|${n.stamp}|${n.seq}`
      if (job?.key !== key) {
        job?.ac.abort()
        const ac = new AbortController()
        const mine = { key, ac, done: load(n, ac.signal).catch(e => { if (!isAbort(e)) d.edit().fail(e) }) }
        job = mine; busy.value = true
        void mine.done.then(() => { if (job === mine) { job = null; busy.value = false } })
      }
      await job!.done
    }
    const now = named.value
    return !!now && isShown(now)
  }
  async function load(n: Named, signal: AbortSignal) {
    if (stored?.valueName !== n.valueName || stored.payload.trackStamp !== n.stamp) {
      if (tracks.value?.stamp !== n.stamp || tracks.value.valueName !== n.valueName) clear()      // its ids are of the tracks before
      const payload = await getJson<OverlayPayload>(
        overlaysUrl({ projectUid: d.projectUid, imageUid: d.imageUid, valueName: n.valueName }), { cache: 'no-store', signal })
      stored = { valueName: n.valueName, payload }
    }
    const { payload } = stored
    const other = () => { const c = d.changes.changes.value.get(n.valueName); return !!c?.stamp && c.stamp !== n.stamp }
    await d.changes.follow(n.valueName, n.seq, other())
    if (signal.aborted) return
    if (payload.trackStamp !== n.stamp || other()) { void d.edit().refresh(); return }      // replaced once more meanwhile
    const by = d.changes.changes.value.get(n.valueName)
    tracks.value = shownTracks(n.valueName, Math.max(n.seq, by?.seq ?? 0), withTrackChanges(payload, by, voxel()))
    // the same track still: some cell it had is in it
    const p = picked.value, label = tracks.value.payload.cells.label ?? []
    if (p && !tracks.value.byTrack.get(p.id)?.some(r => p.cells.has(label[r]))) clear()
    else if (p) select(p.id)
  }
  /** A run on this image ended: the cells may be where they were not, in the same tracks (no new stamp). */
  function reread(): Promise<boolean> {
    job?.ac.abort(); job = null; stored = null; old = tracks.value
    flags.reread()
    return fresh()
  }
  /** Every press that names a track starts here, and gets the tracks it may name, with the stamp to send, from nowhere else.
   *  Called at the press; the function given back when its turn in the queue comes. That one answers null, and says
   *  so, unless the tracks are those drawn at the press but for the edits made here since. */
  function pressed(): () => Promise<ShownTracks | null> {
    const was = tracks.value
    return async () => {
      await d.edit().opened()
      const ok = await fresh(), s = tracks.value
      if (ok && was && s && s.valueName === was.valueName && s.stamp === was.stamp && d.edit().onlyMine(was.seq, s.seq)) return s
      say(TRACKS_MOVED, true)
      return null
    }
  }
  watch(() => named.value && `${named.value.valueName}|${named.value.stamp}|${named.value.seq}`, () => { void fresh() })
  onScopeDispose(() => job?.ac.abort())

  // ── What can be done ──────────────────────────────────────────────────────────
  const blocked = computed(() => d.edit().state.value?.tracks?.blocked ?? '')
  const ready = computed(() => on.value && d.edit().ready.value && !blocked.value && !!tracks.value)
  /** nothing on screen yet, and it is coming */
  const loading = computed(() => on.value && !blocked.value && !tracks.value && busy.value)
  const say = (text: string, bad = false) => { d.edit().note.value = { text, bad } }

  /** One edit, when its turn in the queue comes. `make` gets the tracks as they are then; a text says why not. */
  function sendOn(action: string, make: (s: ShownTracks) => Record<string, unknown> | string | Promise<Record<string, unknown> | string>,
                  done: (r: EditReply) => Promise<void> | void): Promise<void> {
    if (!ready.value) return Promise.resolve()
    const theirs = pressed()
    return d.edit().send(action, async () => {
      const s = await theirs()
      if (!s) return null
      const what = await make(s)
      if (typeof what === 'string') { say(what, true); return null }
      return { ...what, trackStamp: s.stamp }
    }, async r => { target.value = null; offer.value = null; await fresh(); await done(r) })
  }
  /** … of the selected track. */
  const act = (action: string, make: (s: ShownTracks, id: number, cells: TrackCell[]) => Record<string, unknown> | string,
               done: (r: EditReply) => Promise<void> | void) =>
    sendOn(action, s => { const p = picked.value; return p ? make(s, p.id, trackCells(s, p.id, voxel())) : 'Select a track first' }, done)
  const nowOf = (label: number) => tracks.value ? trackOf(tracks.value, label) : 0

  function breakHere(): Promise<void> {
    const t = frame()
    let from = 0
    return act('track_break', (_, __, cs) => {
      const next = cs.find(c => c.t >= t)
      if (!next || !cs.some(c => c.t < t)) return 'Go to a frame inside the track to break it'
      from = next.label
      return { label: from }
    }, () => say(`From this frame on it is track ${nowOf(from)}`))
  }
  function takeOut(): Promise<void> {
    const t = frame()
    return act('track_points_remove', (_, id, cs) => {
      const c = cs.find(x => x.t === t)
      return c ? { labels: [c.label] } : `Track ${id} has no cell in this frame`
    }, () => say('The cell stays, without a track'))
  }
  const removeTrack = () => act('track_remove', (_, id) => ({ trackId: id }), () => say('The cells stay, without a track'))
  function giveBack(): Promise<void> {
    const o = offer.value
    if (!o) return Promise.resolve()
    return act('track_give_back', () => o.seq === d.edit().state.value?.seq ? { trackId: o.trackId, other: o.other } : TRACKS_MOVED,
               () => say(`Track ${o.other} got the end. Both tracks are whole.`))
  }
  /** Take off the edits made on tracks since replaced, or one that no longer fits; their outlines stay. */
  const retire = () => d.edit().send('track_retire', () => ({}), async () => { await fresh(); say('Track edits removed') })
  const canRetire = computed(() => {
    const s = d.edit().state.value?.tracks
    return !!s && (s.stale > 0 || (!!s.blocked && s.pending > 0)) && !d.edit().state.value?.updating
  })

  // ── Link ──────────────────────────────────────────────────────────────────────
  /** Ask what the link would do. Saves nothing. Null when the tracks moved meanwhile. */
  async function preview(cell: EditCell, at: { t: number; z: number }, signal?: AbortSignal) {
    const s = tracks.value, p = picked.value
    if (!s || !p) return null
    const known = { cell, ...at, track: p.id, seq: s.seq, stamp: s.stamp, warns: '', error: '' }
    if (trackOf(s, cell.cell) === p.id) return { ...known, error: 'That cell is already in this track' }
    if (!trackCells(s, p.id, voxel()).some(c => c.t < at.t)) return { ...known, error: `Track ${p.id} has no earlier cell to link from` +
      (trackOf(s, cell.cell) ? '' : '. To add this cell to it, press V and click the cell') }
    try {
      const r = await postJson<{ seq: number; mothers: { joined: number; cut: number }; daughters?: number[] }>('/api/labels/edits/link-preview',
        { projectUid: d.projectUid, imageUid: d.imageUid, valueName: s.valueName, trackId: p.id, label: cell.cell, trackStamp: s.stamp },
        { quiet: [409, 422], signal })
      return { ...known, warns: linkWarning(p.id, r) }
    } catch (e) {
      if (isAbort(e)) return null
      if (e instanceof ApiError && e.status === 409) { void d.edit().refresh(); return { ...known, error: TRACKS_MOVED } }
      return { ...known, error: errorMessage(e) }
    }
  }
  /** `target` still says what a link to this cell does: it was asked about the tracks as they are now. */
  const stillTrue = (label: number, t: number) => {
    const x = target.value, s = tracks.value, now = d.edit().state.value
    return !!x && !!s && now?.seq === s.seq && now.tracks?.stamp === s.stamp && x.cell.cell === label && x.t === t && x.track === picked.value?.id && x.seq === s.seq && x.stamp === s.stamp
  }
  async function link(s: ShownTracks, cell: EditCell, at: { t: number; z: number }): Promise<void> {
    const id = picked.value?.id
    if (!id) return
    // what it does to a family is said before it is saved: seen under the pointer already, else one more click
    const seen = stillTrue(cell.cell, at.t)
    if (!seen) target.value = await preview(cell, at)
    const x = target.value
    if (!x) return
    if (x.error) { say(x.error, true); return }
    // edited in another window while that was asked: look again, and wait for a click on what is shown then
    if (!stillTrue(cell.cell, at.t)) {
      say(TRACKS_MOVED, true)
      target.value = await fresh() ? await preview(cell, at) : null
      return
    }
    if (x.warns && !seen) return
    const tail = trackCells(s, id, voxel()).find(c => c.t >= at.t)?.label
    d.edit().waiting.value++
    const r = await d.edit().post('track_link', { t: at.t, trackId: id, label: cell.cell, trackStamp: s.stamp })
      .finally(() => { d.edit().waiting.value-- })
    target.value = null
    if (!r) return
    tool.value = 'select'
    await fresh()
    offer.value = r.giveBack ? { seq: r.seq, ...r.giveBack } : null
    if (frame() === at.t) say(`Track ${id} goes on with this cell.` + (tail ? ` The end it had is now track ${nowOf(tail)}.` : ''))
  }
  const inCell = (c: EditCell, z: number, x: number, y: number) =>
    !!c.planes.find(p => p.z === z)?.runs.some(([rx, ry, n]) => ry === y && x >= rx && x < rx + n)
  const look = debouncedLatest<{ x: number; y: number }>(async ({ x, y }, isCurrent, signal) => {
    const at = { t: frame(), z: Math.round(d.z.value) }
    if (!await fresh() || !isCurrent()) return
    const cell = await getJson<EditCell>('/api/labels/edits/cell',
      { query: { projectUid: d.projectUid, imageUid: d.imageUid, valueName: d.valueName(), ...at, x, y }, cache: 'no-store', quiet: true, signal })
    const next = cell.cell ? await preview(cell, at, signal) : null
    if (isCurrent() && tool.value === 'link') target.value = next
  }, { wait: 60, maxWait: 200, onError: () => { target.value = null } })
  onScopeDispose(() => look.cancel())
  watch(() => tool.value === 'link' && ready.value ? d.edit().hover.value : null, p => {
    if (!p) { look.cancel(); target.value = null; return }
    const x = Math.floor(p[0]), y = Math.floor(p[1]), was = target.value
    if (was && was.z === Math.round(d.z.value) && stillTrue(was.cell.cell, frame()) && inCell(was.cell, was.z, x, y)) { look.cancel(); return }
    look.schedule({ x, y })
  })
  watch([d.t, d.z], () => { look.cancel(); target.value = null })

  const toPlane = (z: number) => { const nZ = d.meta()?.nZ ?? 1; if (nZ > 1) d.setZ(Math.min(Math.max(z, 0), nZ - 1)) }
  /** Frame `t`, and the cell in view on its plane. */
  function goTo(c: TrackCell | null, t: number) {
    if (c) d.reveal(c.x, c.y)
    d.setT(t)
    if (c) toPlane(c.z)
  }

  // ── The flags ─────────────────────────────────────────────────────────────────
  /** counts the flags opened: a click before one, answered after it, must not act on the flag's track */
  let opened = 0
  function openFlag(f: TrackIssue) {
    const { track, cell, tool: next } = flagTarget(f), s = tracks.value, row = s?.rowOf(cell.label) ?? -1
    opened++
    d.edit().dropPress(); d.edit().note.value = null
    clear()
    select(track)
    const c = s && row >= 0 ? cellAt(s.payload.cells, row, voxel()) : null
    goTo(c, cell.t)
    tool.value = next === 'link' && !picked.value ? 'select' : next
  }
  const flags = useVwTrackFlags({
    projectUid: d.projectUid, imageUid: d.imageUid, on: () => on.value && !blocked.value,
    // not while a task writes the edits, nor for edits of an older mask
    named: () => { const s = d.edit().state.value; return s && (d.edit().busy.value || s.foreign) ? null : stated.value },
    tracks: () => tracks.value, edit: d.edit, open: openFlag,
  })
  const add = useVwTrackAdd({
    projectUid: d.projectUid, imageUid: d.imageUid, ready: () => ready.value, frame, tool, tracks, picked,
    flagged: () => { const f = flags.current.value; return on.value && f?.kind === 'new' ? f.cells?.[0] : undefined },
    edit: d.edit, send: sendOn, select, say,
  })

  // ── What the outline edits hand over ──────────────────────────────────────────
  const hooks: EditStripHooks = {
    on: () => on.value, ready: () => ready.value, loading: () => loading.value, drawing: () => tool.value === 'draw',
    conflict: () => { clear(); void fresh() },
    pick: () => {
      const at = { t: frame(), z: Math.round(d.z.value) }, linking = tool.value === 'link' ? pressed() : null, was = opened
      return async cell => {
        if (was !== opened) return
        if (linking) {
          const s = await linking()
          if (s && cell?.cell) await link(s, cell, at)
          return
        }
        if (!await fresh()) { say(TRACKS_MOVED, true); return }
        if (!cell) { clear(); return }     // the next key must not act on the track before
        const id = cell.cell ? nowOf(cell.cell) : 0
        if (id || !cell.cell) { select(id); return }
        const from = picked.value ?? add.clicked.value?.from ?? null
        clear()
        add.clicked.value = { label: cell.cell, t: at.t, from }
        if (frame() === at.t && !add.loose.value) say('This cell is in no track')
      }
    },
    draw: () => {
      const t = frame(), theirs = pressed()
      let track = 0
      return {
        body: async () => {
          const s = await theirs(), p = picked.value
          if (!s) return null       // drawn again it is sent right: without the track's own cell it would be a second one
          const own = p ? trackCells(s, p.id, voxel()).find(c => c.t === t) : undefined
          track = p && !own ? p.id : 0
          const why = track ? await add.hold(s, track, t, 'Draw it again to add it anyway') : ''
          if (why) { say(why, true); return null }
          // round the track's own cell it is redrawn, as in the Cells strip
          return { selected: own?.label ?? 0, ...(track ? { trackId: track, trackStamp: s.stamp } : {}) }
        },
        done: async r => {
          tool.value = 'select'
          await fresh()
          say(r.outcome !== 'new' ? outcomeText(r.outcome, r.cell) : r.joined ? `New cell, in track ${track}` : 'New cell, in no track')
        },
      }
    },
    onKey: e => {
      const c = trackCommand(e)
      if (!c) return false
      if (c.do === 'tool') setTool(c.tool)
      else if (c.do === 'break') void breakHere()
      else if (c.do === 'flag') flags.go(c.by)
      else if (c.do === 'undo') undo()
      else if (c.do === 'redo') d.edit().redo()
      else if (!d.edit().dropPress()) { if (tool.value !== 'select') tool.value = 'select'; else clear() }
      return true
    },
  }

  /** A *Fine* is not in the log: right after it, Undo takes that back, and then is the log's again. */
  const canUndo = computed(() => flags.canTakeBack.value && !d.edit().waiting.value || d.edit().canUndo.value)
  function undo() {
    if (flags.answering.value) return           // still being saved: the edit before it must not go instead
    if (flags.canTakeBack.value && !d.edit().waiting.value) { d.edit().note.value = null; void flags.answerCurrent().then(() => { if (!d.edit().note.value) say('Undone: Fine') }) }
    else d.edit().undo()
  }
  function setTool(v: TrackTool | 'break') {
    if (v === 'break') { void breakHere(); return }
    if (v === 'link' && !picked.value && !d.edit().waiting.value) return
    d.edit().dropPress()
    tool.value = v
  }
  /** Between the strips the selection goes along: a cell to its track, a track to its cell in this frame. */
  function setStrip(v: EditStrip): void {
    if (v === strip.value) return
    const e = d.edit(), ids = e.selected.value, cell = here.value?.label
    e.dropPress(); e.note.value = null
    strip.value = v; tool.value = 'select'
    if (v === 'cells') { if (cell) void e.selectCell(cell); return }
    e.clear()
    // waits for a log being started, which loads the tracks anew; with no cell to carry over nothing has to
    if (ids.length === 1) void e.enqueue(async () => { await e.opened(); if (await fresh()) select(nowOf(ids[0])) })
  }
  /** Opened on this track (the timeline's *Correct*, a dot of *Track diagnostics*): select it once the tracks are here, and
   *  go to its cell nearest in time to the frame asked for, or to the one on screen. */
  const wanted = shallowRef<{ id: number; t?: number } | null>(null)
  function want(id: number, t?: number) { wanted.value = id ? { id, t: Number.isFinite(t) ? t : undefined } : null }
  watch([wanted, ready], () => {
    if (!wanted.value || !ready.value) return
    const { id, t = frame() } = wanted.value
    wanted.value = null
    select(id)
    const c = cells.value.reduce<TrackCell | null>((a, x) => a && Math.abs(a.t - t) <= Math.abs(x.t - t) ? a : x, null)
    if (!c) { say(`Track ${id} is not there any more`, true); return }
    goTo(c, c.t)
  })
  watch(on, v => { if (!v) wanted.value = null })
  /** Splitting the outline first is offered, never needed. */
  function splitOutline() { setStrip('cells'); d.edit().setTool('split') }

  // the plane follows the selected cell through time
  watch(d.t, () => {
    if (on.value && here.value) toPlane(here.value.z)
  })

  // ── What is drawn ─────────────────────────────────────────────────────────────
  const line = computed(() => on.value && cells.value.length ? { colour: colour.value, t: frame(), cells: cells.value } : null)
  const joining = computed(() => {
    const a = before.value, p = d.edit().hover.value, x = target.value
    if (tool.value !== 'link' || !ready.value || !a || !p) return null
    const s = tracks.value, r = x && !x.error ? s?.rowOf(x.cell.cell) ?? -1 : -1
    const c = s?.payload.cells, [vx, vy] = voxel()
    const to: [number, number] = r >= 0 && c?.x && c.y ? [c.x[r] / vx + 0.5, c.y[r] / vy + 0.5] : p
    return { from: [a.x, a.y] as [number, number], to, on: r >= 0 }
  })
  const numbers = computed(() => on.value && tracks.value ? numberedCells(tracks.value, frame(), voxel()) : [])
  const hint = computed(() => {
    if (!ready.value) return ''
    const x = tool.value === 'link' ? target.value : null
    if (x?.error) return x.error
    if (x?.warns) return `${x.warns}. Click to link anyway`
    const free = add.loose.value
    if (tool.value !== 'draw') {
      if (free?.taken) return `Track ${free.track} already has a cell in this frame. Take that one out first`
      if (free && add.warns.value) return add.warns.value
      if (flagHint.value && (tool.value === 'select' || flags.current.value)) return flagHint.value
    }
    const text = trackHint(tool.value, picked.value?.id ?? 0, !!here.value, free?.label)
    return tool.value === 'draw' && add.warns.value ? `${text}. ${add.warns.value}` : text
  })
  /** the flag's own words, while it is what is on screen */
  const flagHint = computed(() => {
    const f = flags.says.value
    return f && Math.round(f.cell.t) === frame() && (f.left || f.track === (picked.value?.id ?? 0)) ? f.text : ''
  })
  const offered = computed(() => offer.value && offer.value.seq === d.edit().state.value?.seq ? offer.value : null)

  /** What the row under the Edit bar and the lines on the image show. */
  const box = computed(() => ({ track: picked.value?.id ?? 0, colour: colour.value, cells: cells.value, here: !!here.value, offer: offered.value,
    loose: add.loose.value,
    touching: isJointOutline(flags.current.value, here.value), flags: flags.box.value }))
  const drawn = computed(() => ({ line: line.value, joining: joining.value, numbers: numbers.value, track: picked.value?.id ?? 0 }))

  return {
    strip, on, tool, tracks, picked, cells, here, colour, blocked, ready, canRetire, hint, box, drawn, target, flags, loose: add.loose, startTrack: add.start, addCell: add.add,
    want, canUndo, undo, setStrip, setTool, breakHere, takeOut, removeTrack, giveBack, retire, splitOutline, clear, fresh, reread, hooks,
  }
}
