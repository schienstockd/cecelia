// RESULT-REVIEW: result-dfe9a8c4
// A stroke drawn with several cells selected makes a new cell, also when one of them is gone by the time it is sent.
import { beforeEach, expect, it, vi } from 'vitest'
class PE { type: string; constructor(t: string, o: object) { this.type = t; Object.assign(this, { altKey: false, shiftKey: false }, o) } }
vi.stubGlobal('PointerEvent', PE)
import { click, done, drag, settle, setup, srv, useLabelEditServer } from '../test/browser/labelEditServer'
useLabelEditServer(); beforeEach(() => { vi.stubGlobal('PointerEvent', PE) })
it.each(['paint', 'draw'] as const)('two selected, one erased whole, %s queued', async tool => {
  const { e } = await setup('select')
  click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
  click(e, 9, true); await vi.waitFor(() => expect(e.selected.value).toEqual([7, 9]))
  srv.reply = b => { if (b.action === 'erase') delete srv.cells[9]; return done(b.action, b.selected || 12) }
  e.setTool('erase'); drag(e, [[10, 10], [30, 10]])
  e.setTool(tool); drag(e, [[50, 50], [60, 50], [60, 60]])
  await settle(e)
  expect(srv.sent.map(b => [b.action, b.ids ?? b.selected])).toEqual([['erase', [7, 9]], [tool, 0]])
})
