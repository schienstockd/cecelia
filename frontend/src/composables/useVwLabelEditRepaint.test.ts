// RESULT-REVIEW: result-7ae583d7
// Delete, then paint the cell again in two strokes: one new cell, not two.
import { beforeEach, expect, it, vi } from 'vitest'
class PE { type: string; constructor(t: string, o: object) { this.type = t; Object.assign(this, { altKey: false, shiftKey: false }, o) } }
vi.stubGlobal('PointerEvent', PE)
import { click, done, drag, settle, setup, srv, useLabelEditServer } from '../test/browser/labelEditServer'
useLabelEditServer(); beforeEach(() => { vi.stubGlobal('PointerEvent', PE) })
it('delete, paint queued, paint again', async () => {
  const { e } = await setup('select')
  click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
  let next = 12
  srv.reply = b => {
    if (b.action === 'delete') { delete srv.cells[7]; return done('delete', 0) }
    const c = b.selected || next++
    srv.cells[c] = { cell: c, planes: [{ z: 2, runs: [[0, 0, 5]] }] }
    return done('paint', c)
  }
  e.remove(); e.setTool('paint')
  drag(e, [[10, 10], [30, 10]]); await settle(e)
  drag(e, [[30, 10], [30, 30]]); await settle(e)
  expect(srv.sent.map(b => [b.action, b.ids ?? b.selected])).toEqual([['delete', [7]], ['paint', 0], ['paint', 12]])
})
