// RESULT-REVIEW: result-f0ad635a
// The selected cell is deleted while a stroke meant for it is in hand: the stroke never reaches another cell.
import { beforeEach, expect, it, vi } from 'vitest'
class PE { type: string; constructor(t: string, o: object) { this.type = t; Object.assign(this, { altKey: false, shiftKey: false }, o) } }
vi.stubGlobal('PointerEvent', PE)
import { at, click, done, settle, setup, srv, useLabelEditServer } from '../test/browser/labelEditServer'
useLabelEditServer(); beforeEach(() => { vi.stubGlobal('PointerEvent', PE) })
it.each(['erase', 'split'] as const)('delete answered while %s stroke in hand', async tool => {
  const { e } = await setup('select')
  click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
  srv.reply = b => { if (b.action === 'delete') delete srv.cells[7]; return done(b.action, 0) }
  e.remove(); e.setTool(tool)
  e.down(at(10, 10)); e.move(at(30, 10)); await settle(e); e.move(at(50, 10)); e.up(at(50, 10, {}, 'pointerup'))
  await settle(e)
  // no ids, or 0, would mean whichever cell is there
  for (const b of srv.sent.filter(x => x.action !== 'delete')) expect(b.ids ?? [b.selected]).toEqual([7])
})
