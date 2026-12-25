// RESULT-REVIEW: result-81bff800
// Erase with a cell selected takes from that cell only, also once its last pixels are gone.
import { expect, it, vi } from 'vitest'
class PE { type: string; constructor(t: string, o: object) { this.type = t; Object.assign(this, { altKey: false, shiftKey: false }, o) } }
vi.stubGlobal('PointerEvent', PE)
import { click, done, drag, settle, setup, srv, useLabelEditServer } from '../test/browser/labelEditServer'
useLabelEditServer()
it('erasing the last of the selected cell does not let the next stroke erase other cells', async () => {
  const { e } = await setup('erase')
  // select cell 7
  e.setTool('select'); click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7])); e.setTool('erase')
  // first stroke removes cell 7's last pixels: the server no longer finds it
  srv.reply = () => { delete srv.cells[7]; return done('erase', 0) }
  drag(e, [[10, 10], [30, 10]]); drag(e, [[30, 10], [30, 30]])   // two quick strokes, both drawn with 7 selected
  await settle(e)
  expect(srv.sent.filter(b => b.action === 'erase').map(b => b.ids)).toEqual([[7], [7]])
})
