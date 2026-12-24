// RESULT-REVIEW: result-dadbbd7d
// The selected cell is gone after an undo: Erase does not turn to the cells beside it.
import { beforeEach, expect, it, vi } from 'vitest'
class PE { type: string; constructor(t: string, o: object) { this.type = t; Object.assign(this, { altKey: false, shiftKey: false }, o) } }
vi.stubGlobal('PointerEvent', PE)
import { click, done, drag, json, settle, setup, srv, state, useLabelEditServer } from '../test/browser/labelEditServer'
useLabelEditServer(); beforeEach(() => { vi.stubGlobal('PointerEvent', PE) })
it.each(['split', 'paint'] as const)('undo of a %s with only the new cell selected, then erase', async kind => {
  const { e } = await setup('select')
  srv.cells[12] = { cell: 12, planes: [{ z: 2, runs: [[0, 0, 5]] }] }
  click(e, 12); await vi.waitFor(() => expect(e.selected.value).toEqual([12])); await settle(e)
  srv.reply = b => { if (b.action === 'undo') { delete srv.cells[12]; return json(state({ seq: ++srv.seq, outcome: 'undo', cell: 12, redo: kind })) } return done(b.action, 0) }
  e.onEdited(state({ seq: ++srv.seq, undo: kind, pending: 1 }) as never); await settle(e)
  e.undo(); await settle(e)
  e.setTool('erase')
  drag(e, [[10, 10], [30, 10]]); await settle(e)
  expect(srv.sent.at(-1)!.ids).toEqual([12])
})
