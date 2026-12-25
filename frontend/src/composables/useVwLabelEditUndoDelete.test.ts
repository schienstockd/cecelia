// RESULT-REVIEW: result-2d1c514b
// Several cells deleted and brought back are selected again, and the next stroke acts on what is shown selected:
// Erase on those two, Split on the cell under the line.
import { beforeEach, expect, it, vi } from 'vitest'
class PE { type: string; constructor(t: string, o: object) { this.type = t; Object.assign(this, { altKey: false, shiftKey: false }, o) } }
vi.stubGlobal('PointerEvent', PE)
import { click, done, drag, settle, setup, srv, useLabelEditServer } from '../test/browser/labelEditServer'
useLabelEditServer(); beforeEach(() => { vi.stubGlobal('PointerEvent', PE) })
it.each(['split','erase'] as const)('two deleted, undone, then %s', async tool => {
  const { e } = await setup('select'); const was = { ...srv.cells }
  click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
  click(e, 9, true); await vi.waitFor(() => expect(e.selected.value).toEqual([7, 9])); await settle(e)
  srv.reply = b => { if (b.action === 'delete') srv.cells = {}; if (b.action === 'undo') srv.cells = was; return done(b.action, 0) }
  e.remove(); await settle(e); e.undo(); await settle(e)
  expect([e.selected.value, e.gone.value]).toEqual([[7, 9], false])     // both are back, and shown selected
  e.setTool(tool); drag(e, [[10, 10], [30, 10], [50, 10]]); await settle(e)
  expect(srv.sent.at(-1)!.selected ?? srv.sent.at(-1)!.ids).toEqual(tool === 'split' ? 0 : [7, 9])
})
