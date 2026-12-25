// RESULT-REVIEW: result-3b048e17
// After a click that found out nothing, no stroke is sent: it would make or change the wrong cell.
import { beforeEach, expect, it, vi } from 'vitest'
class PE { type: string; constructor(t: string, o: object) { this.type = t; Object.assign(this, { altKey: false, shiftKey: false }, o) } }
vi.stubGlobal('PointerEvent', PE)
import { click, done, drag, json, settle, setup, srv, useLabelEditServer } from '../test/browser/labelEditServer'
useLabelEditServer(); beforeEach(() => { vi.stubGlobal('PointerEvent', PE) })
it.each(['paint','draw','erase'] as const)('failed click then %s before the answer', async tool => {
  const { e } = await setup('select')
  srv.reply = b => done(b.action === 'erase' ? 'erase' : 'new', 12)
  srv.cellReply = () => json({ error: 'no' }, 500)
  click(e, 7); e.setTool(tool); drag(e, [[10, 10], [30, 10], [30, 30]])
  await settle(e)
  expect(srv.sent).toEqual([])
})
