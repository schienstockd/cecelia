// RESULT-REVIEW: result-dd7432b3
// A cell deselected by a click on background is not what the next stroke is for.
import { beforeEach, expect, it, vi } from 'vitest'
class PE { type: string; constructor(t: string, o: object) { this.type = t; Object.assign(this, { altKey: false, shiftKey: false }, o) } }
vi.stubGlobal('PointerEvent', PE)
import { click, done, drag, settle, setup, srv, useLabelEditServer } from '../test/browser/labelEditServer'
useLabelEditServer(); beforeEach(() => { vi.stubGlobal('PointerEvent', PE) })
it.each(['erase', 'split'] as const)('click background to deselect, then %s before the answer', async tool => {
  const { e } = await setup('select')
  click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7])); await settle(e)
  srv.reply = b => done(b.action, 0)
  click(e, 0); e.setTool(tool); drag(e, [[10, 10], [30, 10], [50, 10]]); await settle(e)
  await vi.waitFor(() => expect(srv.sent.length).toBe(1))
  expect(srv.sent[0].ids ?? srv.sent[0].selected).toEqual(tool === 'erase' ? [] : 0)
})
