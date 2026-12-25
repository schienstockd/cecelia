// A stand-in for `/api/labels/edits` and the pointer events Edit mode sees, shared by its browser tests.
import { afterEach, beforeEach, expect, vi } from 'vitest'
import { effectScope, ref, type EffectScope } from 'vue'
import { useVwLabelEdit } from '../../composables/useVwLabelEdit'
import type { EditCell, EditTool } from '../../utils/viewer/labelEdit'

type Sent = Record<string, any>
type Answer = Response | Promise<Response>
/** What the server holds and was sent; a test changes it. `under`: the cell at the pointer. */
export const srv = {
  sent: [] as Sent[], cells: {} as Record<number, EditCell>, under: 0, seq: 4, seqs: [] as number[],
  reply: (_: Sent): Answer => new Response(), cellReply: (r: Response): Answer => r,
}
export const json = (o: unknown, status = 200) =>
  new Response(JSON.stringify(o), { status, headers: { 'Content-Type': 'application/json' } })
export const state = (over: object = {}) =>
  ({ valueName: 'Tcells', seq: srv.seq, logId: 'a', pending: 0, undo: null, redo: null, foreign: 0, alsoMasks: [], blocked: null, ...over })
export const done = (outcome: string, cell: number) => { srv.seq++; return json(state({ outcome, cell, pending: 1, undo: 'draw' })) }

let scope: EffectScope
export function useLabelEditServer() {
  beforeEach(() => {
    Object.assign(srv, {
      sent: [], seq: 4, seqs: [], under: 0, cellReply: (r: Response) => r,
      cells: { 7: { cell: 7, planes: [{ z: 2, runs: [[0, 0, 5]] }] }, 9: { cell: 9, planes: [{ z: 3, runs: [[8, 0, 5]] }] } },
      reply: (b: Sent) => b.action === 'open' ? json(state({ outcome: 'open', cell: 0 })) : done('new', 9),
    })
    vi.stubGlobal('fetch', async (url: string, init?: RequestInit) => {
      const u = new URL(url, 'http://x')
      if (init?.method === 'POST') { const b = JSON.parse(String(init.body)); srv.sent.push(b); return srv.reply(b) }
      if (u.pathname.endsWith('/cell')) {
        const id = u.searchParams.has('id') ? Number(u.searchParams.get('id')) : srv.under
        return srv.cellReply(json(srv.cells[id] ?? { cell: id, planes: [] }))
      }
      return json(state())
    })
    scope = effectScope()
  })
  afterEach(() => { scope.stop(); vi.unstubAllGlobals() })
}

export const at = (x: number, y: number, o: PointerEventInit = {}, type = 'pointermove') =>
  // a press has a target; capture itself needs a live pointer, which a made-up event has not
  Object.defineProperty(new PointerEvent(type, { clientX: x, clientY: y, button: 0, ...o }), 'target', { value: {} })
export const key = (k: string, o: KeyboardEventInit = {}) => new KeyboardEvent('keydown', { key: k, ...o })
export async function setup(tool: EditTool = 'draw') {
  const t = ref(0), z = ref(2), brush = ref(8), on = ref(true), vn = ref('Tcells'), shown = ref(true)
  const e = scope.run(() => useVwLabelEdit({
    projectUid: 'p', imageUid: 'i', on, t, z, shown: () => shown.value, tool: ref(tool), brush, keepNeighbours: ref(true),
    valueName: () => vn.value, notHere: () => '',
    toL0: ev => [ev.clientX, ev.clientY], shownPixel: ev => [ev.clientX, ev.clientY],
    onSeq: (_, s) => srv.seqs.push(s),
  }))!
  await vi.waitFor(() => { expect(e.ready.value).toBe(true); expect(e.waiting.value).toBe(0) })
  srv.sent = []
  return { e, t, z, brush, on, vn, shown }
}
type Edit = Awaited<ReturnType<typeof setup>>['e']
export const settle = (e: Edit) => vi.waitFor(() => expect(e.waiting.value).toBe(0))
export function circle(e: Edit) {
  expect(e.down(at(10, 10))).toBe(true)
  for (const [x, y] of [[30, 10], [30, 30], [10, 30]]) e.move(at(x, y))
  e.up(at(10, 30, {}, 'pointerup'))
}
/** A drag through these points. */
export function drag(e: Edit, pts: [number, number][], o: PointerEventInit = {}) {
  expect(e.down(at(...pts[0], o))).toBe(true)
  for (const p of pts.slice(1)) e.move(at(...p, o))
  e.up(at(...pts[pts.length - 1], o, 'pointerup'))
}
export const click = (e: Edit, id: number, shift = false) => {
  srv.under = id
  if (shift) { expect(e.down(at(5, 5, { shiftKey: true }))).toBe(false); e.shiftClick(at(5, 5, { shiftKey: true })) }
  else { e.down(at(5, 5)); e.up(at(5, 5, {}, 'pointerup')) }
}
