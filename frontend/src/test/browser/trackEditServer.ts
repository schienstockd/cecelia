// Edit mode's Tracks strip put together as the viewer window does (bar, tools, lines, panel), against a stand-in
// server that answers with what the real one said (`trackCases.json`, held to it by api/test/suite/track_edits_cases.jl).
import { afterEach, beforeEach, expect, vi } from 'vitest'
import { h, ref, shallowRef } from 'vue'
import { mountInto } from './mount'
import VwEditBar from '../../components/viewerWindow/VwEditBar.vue'
import VwEditOverlay from '../../components/viewerWindow/VwEditOverlay.vue'
import VwEditPanel from '../../components/viewerWindow/VwEditPanel.vue'
import VwTrackBox from '../../components/viewerWindow/VwTrackBox.vue'
import VwTrackFlags from '../../components/viewerWindow/VwTrackFlags.vue'
import VwTrackOverlay from '../../components/viewerWindow/VwTrackOverlay.vue'
import { useVwTrackChanges } from '../../composables/useVwTrackChanges'
import { useVwEditMode } from '../../composables/useVwEditMode'
import { useWsStore } from '../../stores/ws'
import { extentUm, fitCamera, type OrbitCamera, type ViewerMeta } from '../../utils/volumeViewer'
import type { TrackChanges } from '../../utils/viewer/trackEdit'
import { at } from './labelEditServer'

type Body = Record<string, any>
export type CaseCell = [label: number, t: number, track: number]
export interface Answer { post: Body; tracks: Pick<TrackChanges, 'changes' | 'cells'> }
const NONE: Answer = { post: {}, tracks: { changes: [], cells: [] } }

/** What the server holds and was sent; a test changes it. */
export const net = {
  cells: [] as CaseCell[], stamp: 'S1', seq: 0, sent: [] as Body[], asked: [] as string[], aborted: [] as string[],
  /** the answers to come, and those given: an undo takes one back */
  answers: [] as Answer[], given: [] as Answer[],
  tracks: {} as Body, state: {} as Body, mothers: { joined: 0, cut: 0 }, daughters: [] as number[],
  /** what a cell put into a track leaves side by side (`link-preview` with a frame) */
  family: { daughters: [] as number[], mother: 0 },
  /** the scan's flags now, and how many of them only the waiting edits show */
  flags: [] as Body[], fine: [] as Body[], calledFine: [] as Body[], unfinished: 0,
  /** overrides one reply; undefined = the usual one */
  reply: (_: string, __: Body): Response | Promise<Response> | undefined => undefined,
}
const VOX = 2, SIZE = { w: 600, h: 400 }
/** A cell is 4 × 4 pixels, a column per track, as in the Julia test. */
const corner = (l: number): [number, number] => l === 26 ? [2, 20] : [2 + 12 * (Math.floor(l / 10) - 1), 4]
export const json = (o: unknown, status = 200) => new Response(JSON.stringify(o), { status, headers: { 'Content-Type': 'application/json' } })
const now = () => net.given.at(-1) ?? NONE
export const state = (over: Body = {}) => ({
  valueName: 'A', seq: net.seq, logId: 'a', pending: net.given.length,
  undo: now().post.undo ?? null, redo: null, foreign: 0, alsoMasks: [], blocked: null, updating: false,
  tracks: { pending: net.given.filter(a => a.post.joined || String(a.post.outcome).startsWith('track_')).length, stale: 0, blocked: null, stamp: net.stamp, ...net.tracks },
  ...net.state, ...over })
const cellReply = (label: number) => ({ cell: label, planes: label ? [{ z: 0, runs: [0, 1, 2, 3].map(i => [corner(label)[0], corner(label)[1] + i, 4]) }] : [] })

/** The scan's answer as things are now. */
export const issues = () => ({ valueName: 'A', tracked: true, issues: net.flags, fine: [], unfinished: net.unfinished, seq: net.seq, stamp: net.stamp, paths: {} })

function answer(path: string, q: URLSearchParams, body: Body): Response {
  if (path.endsWith('/viewer/overlays')) {
    const col = (f: (c: CaseCell) => number) => net.cells.map(f)
    return json({ nCells: net.cells.length, nDropped: 0, axes: ['x', 'y'], hasT: true, pops: [], colourColumns: [], colourBy: null, values: null,
      valueName: 'A', popType: 'flow', trackStamp: net.stamp,
      cells: { label: col(c => c[0]), t: col(c => c[1]), x: col(c => (corner(c[0])[0] + 1.5) * VOX), y: col(c => (corner(c[0])[1] + 1.5) * VOX), z: [],
               track: col(c => c[2] || -1), trackSource: [] } })
  }
  if (path.endsWith('/edits/tracks')) return json({ seq: net.seq, stamp: net.stamp, ...now().tracks })
  if (path.endsWith('/edits/cell')) {
    if (q.has('id')) return json(cellReply(Number(q.get('id'))))
    const [x, y, t] = ['x', 'y', 't'].map(k => Number(q.get(k)))
    const all: [number, number][] = [...net.cells.map(c => [c[0], c[1]] as [number, number]), ...now().tracks.cells.map(c => [c.label, c.t] as [number, number])]
    const hit = all.find(([l, f]) => f === t && x >= corner(l)[0] && x < corner(l)[0] + 4 && y >= corner(l)[1] && y < corner(l)[1] + 4)
    return json(cellReply(hit?.[0] ?? 0))
  }
  if (path.endsWith('/link-preview')) return json('t' in body ? { seq: net.seq, ...net.family } : { seq: net.seq, mothers: net.mothers, daughters: net.daughters })
  if (path.endsWith('/tracking/issues')) return json(issues())
  if (path.endsWith('/tracking/flag-fine')) { net.fine.push(body)
    if (body.fine) { net.calledFine.push(...net.flags.filter(f => f.key === body.key)); net.flags = net.flags.filter(f => f.key !== body.key) }
    else net.flags = [...net.calledFine.filter(f => f.key === body.key), ...net.flags]
    return json({ ok: true }) }
  if (body.action === undefined) return json({ measured: null, trackMeasured: null, ...state() })
  if (body.action === 'open') return json({ ...state(), outcome: 'open', cell: 0 })
  net.sent.push(body)
  if (body.seq !== net.seq) return json({ error: 'This mask was edited in another window', state: state() }, 409)
  if ((body.action.startsWith('track_') || body.trackId) && body.action !== 'track_retire' && body.trackStamp !== net.stamp)
    return json({ error: 'The tracks have changed. Look at them again first.', state: state() }, 409)
  net.seq++
  if (body.action === 'undo') { net.given.pop(); return json({ ...state(), outcome: 'undo', cell: 0 }) }
  const a = net.answers.shift() ?? { ...NONE, post: { outcome: body.action, cell: 0 } }
  net.given.push(a)
  return json({ ...state(), ...a.post })
}

export function useTrackEditServer() {
  beforeEach(() => {
    Object.assign(net, { cells: [], stamp: 'S1', seq: 1, sent: [], asked: [], aborted: [], answers: [], given: [], tracks: {}, state: {},
                         mothers: { joined: 0, cut: 0 }, daughters: [], family: { daughters: [], mother: 0 }, flags: [], fine: [], calledFine: [], unfinished: 0, reply: () => undefined })
    vi.stubGlobal('fetch', (url: string, init?: RequestInit) => {
      const u = new URL(url, 'http://x'), body = init?.body ? JSON.parse(String(init.body)) : {}
      net.asked.push(u.pathname.replace('/api/', ''))
      // a request given up on rejects, as the browser's does
      return new Promise<Response>((ok, no) => {
        init?.signal?.addEventListener('abort', () => { net.aborted.push(u.pathname.replace('/api/', '')); no(new DOMException('aborted', 'AbortError')) })
        Promise.resolve(net.reply(u.pathname, body) ?? answer(u.pathname, u.searchParams, body)).then(ok, no)
      })
    })
  })
  afterEach(() => { vi.unstubAllGlobals(); vi.restoreAllMocks() })
}

/** The strip on screen, on the Tracks side once its tracks are up. */
export async function openTracks(over: { nZ?: number } = {}) {
  const m = { nT: 6, nC: 1, nZ: over.nZ ?? 1, nX: 60, nY: 40, bytesPerVoxel: 2, slabBytes: 0, contrastSource: 'sampled', voxelUm: [VOX, VOX, 3],
    calibrated: { xy: true, z: false, t: false }, spaceUnit: null, frameIntervalMin: null, channels: [], labelEditSeqs: { A: net.seq } } as unknown as ViewerMeta
  const on = ref(true), t = ref(0), z = ref(0), meta = ref<ViewerMeta | null>(m), canvas = shallowRef<HTMLCanvasElement | null>(null)
  const heard: ((d: Body) => void)[] = [], ended: ((d: Body) => void)[] = [], ran: Body[] = [], reread = { n: 0 }
  const cam = ref<OrbitCamera>(fitCamera(extentUm(m, 1), SIZE.w / SIZE.h))
  let e!: ReturnType<typeof useVwEditMode>
  const host = mountInto({ setup() {
    const ws = useWsStore()
    vi.spyOn(ws, 'on').mockImplementation((type, f) => { if (type === 'labels:edited') heard.push(f as never); if (type === 'task:status') ended.push(f as never) })
    vi.spyOn(ws, 'send').mockImplementation(msg => { ran.push(msg as Body); return true as never })
    const changes = useVwTrackChanges({ projectUid: 'p', imageUid: 'i', seqs: () => meta.value?.labelEditSeqs })
    e = useVwEditMode({ projectUid: 'p', imageUid: 'i', on, t, z, shown: () => true, meta,
      cam, canvas, canvasSize: ref(SIZE), mode: ref('plane'), labelName: ref('A'),
      zWindowActive: ref(false), otherMask: () => false, slabLevel: ref(0), renderNX: ref(60), renderNY: ref(40), setZ: v => { z.value = v }, setT: v => { t.value = v },
      redraw: () => {}, changes, onTracks: ended => { if (ended) reread.n++ }, leave: () => {}, imageName: () => 'movie' })
    const tk = e.track
    return () => h('div', { class: 'track-strip', style: 'width:850px;background:var(--cc-bg)' }, [
      h(VwEditBar as never, { pending: e.state.value?.pending ?? 0, saving: e.waiting.value > 0, canUndo: e.canUndo.value, canRedo: e.canRedo.value,
        strip: tk.strip.value, timed: true, 'onUpdate:strip': tk.setStrip, onUndo: e.undo, onRedo: e.redo }),
      h('div', { style: 'display:flex' }, [
        h('div', { style: `position:relative;width:${SIZE.w}px;height:${SIZE.h}px;background:#000` }, [
          h('canvas', { ref: canvas, style: 'display:block;width:100%;height:100%' }),
          h(VwTrackOverlay, { matrix: e.matrix.value, size: SIZE, ...tk.drawn.value, plane: z.value, zTol: 1 }),
          h(VwEditOverlay as never, { matrix: e.matrix.value, strokes: e.strokes.value, brush: e.brushAt.value, ghost: null, hint: e.hint.value,
            ...e.tools.value, onTool: e.pickTool })]),
        h('div', { style: 'width:250px;padding:10px;background:var(--cc-surface-1)' }, [
          h(VwEditPanel as never, { valueName: 'A', keepNeighbours: true, brush: null, state: e.state.value, blocked: e.blocked.value,
            selected: e.selected.value, cell: e.cell.value, stack: false, note: e.note.value, images: ['default'], image: 'default',
            updating: e.updating.value, saving: e.waiting.value > 0, tracks: tk.on.value, drawing: tk.tool.value === 'draw', canRetire: tk.canRetire.value,
            onMerge: e.merge, onRetire: tk.retire, onUpdate: e.update,
            question: e.question.value, onUpdateAnyway: e.updateAnyway, onGoBack: e.goBack },
            { default: () => [h(VwTrackFlags, { ...tk.flags.box.value, onGo: tk.flags.go, onAnswer: tk.flags.answerCurrent, onAgain: tk.flags.again }), h(VwTrackBox, { ...tk.box.value, onGiveBack: tk.giveBack, onTakeOut: tk.takeOut, onRemove: tk.removeTrack, onSplit: tk.splitOutline, onStart: tk.startTrack, onAdd: tk.addCell })] })]),
      ])])
  } })
  await vi.waitFor(() => { expect(e.ready.value).toBe(true); expect(e.waiting.value).toBe(0) })
  const button = (name: string) => [...host.querySelectorAll('button')].find(b => (b.textContent ?? '').trim().startsWith(name)) as HTMLButtonElement
  const px = (x: number, y: number): [number, number] => {      // a level-0 pixel, where it is on the page
    const [a, b, c, d, ox, oy] = e.matrix.value!, r = canvas.value!.getBoundingClientRect()
    return [r.left + a * x + c * y + ox, r.top + b * x + d * y + oy]
  }
  const over_ = (l: number) => px(corner(l)[0] + 2, corner(l)[1] + 2)
  /** Until everything asked for has been answered and shown. */
  const settle = async () => {
    await e.enqueue(async () => {}); await vi.waitFor(() => expect(e.waiting.value).toBe(0)); await e.enqueue(async () => {}); await e.track.fresh()
  }
  const u = {
    e, on, over: over_, t, z, cam, host, button, settle, meta, ran, heard, px, reread, ended: () => ended.forEach(f => f({ taskId: 'other', imageUid: 'i', status: 'done' })),
    /** the scan of the tracks as they are now has been answered */
    scanned: () => vi.waitFor(() => expect(e.track.flags.box.value).toMatchObject({ state: 'known' })),
    text: () => host.textContent!.replace(/\s+/g, ' '),
    hint: () => host.querySelector('.vw-edit-hint')?.textContent ?? '',
    tool: (name: string) => [...host.querySelectorAll<HTMLButtonElement>('.vw-edit-tool')].find(b => b.textContent!.startsWith(name))!,
    key: (k: string, o: KeyboardEventInit = {}) => e.onKey(new KeyboardEvent('keydown', { key: k, ...o })),
    hover: (l: number) => { e.move(at(...over_(l))) },
    async click(l: number, shift = false) {
      if (shift) e.shiftClick(at(...over_(l), { shiftKey: true }))
      else { e.down(at(...over_(l))); e.up(at(...over_(l), {}, 'pointerup')) }
      await settle()
    },
    async draw(pts: [number, number][]) {
      e.down(at(...px(...pts[0]))); for (const p of pts.slice(1)) e.move(at(...px(...p))); e.up(at(...px(...pts.at(-1)!), {}, 'pointerup'))
      await settle()
    },
    async step(to: number) { t.value = to; await Promise.resolve(); await settle() },
    async strip(name: 'Cells' | 'Tracks') { button(name).click(); await settle() },
    /** which cells each track holds, as shown */
    tracks: () => {
      const s = e.track.tracks.value!
      return Object.fromEntries([...s.byTrack].map(([id, rows]) => [id, rows.map(r => s.payload.cells.label![r]).sort((a, b) => a - b)]))
    },
    push: (d: Body) => heard.forEach(f => f({ projectUid: 'p', imageUid: 'i', ...state(), ...d })),
  }
  await u.strip('Tracks')
  await vi.waitFor(() => expect(e.track.ready.value).toBe(true))
  net.sent = []; net.asked = []
  return u
}
