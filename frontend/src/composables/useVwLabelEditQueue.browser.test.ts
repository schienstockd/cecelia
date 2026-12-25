// RESULT-REVIEW: result-dfe9a8c4
// RESULT-REVIEW: result-7ba20bd7
// RESULT-REVIEW: result-d5a7aac2
// RESULT-REVIEW: result-0b65d70b
//
// An edit acts on the cell, timepoint and plane that were on screen when it was made, however late the
// answers come.
import { describe, expect, it, vi } from 'vitest'
import { nextTick } from 'vue'
import { at, circle, click, done, key, settle, setup, srv, useLabelEditServer } from '../test/browser/labelEditServer'

describe('Edit: slow answers', () => {
  useLabelEditServer()
  const later = () => { let go = () => {}; const wait = new Promise<void>(r => { go = r }); return { go, wait } }

  it('Delete right after a click deletes the clicked cell', async () => {
    const { e } = await setup('select')
    click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
    const slow = later(); srv.cellReply = async r => { await slow.wait; return r }
    click(e, 9); e.onKey(key('Delete'))
    slow.go(); await settle(e)
    expect(srv.sent.map(b => [b.action, b.ids])).toEqual([['delete', [9]]])
  })
  it('…and nothing when that click failed', async () => {
    const { e } = await setup('select')
    click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
    srv.cellReply = () => new Response('{}', { status: 500 })
    click(e, 9); e.onKey(key('Delete')); await settle(e)
    expect(srv.sent).toEqual([])
  })
  it('a queued stroke keeps its cell and timepoint after a step in time', async () => {
    const { e, t } = await setup()
    click(e, 7); await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
    const slow = later(); srv.reply = async () => { await slow.wait; return done('replaced', 7) }
    circle(e); circle(e)
    t.value = 1; await nextTick()
    slow.go(); await settle(e)
    expect(srv.sent.map(b => [b.t, b.selected])).toEqual([[0, 7], [0, 7]])
    expect(e.selected.value).toEqual([])
  })
  it('a stroke is dropped when the plane changes under it', async () => {
    const { e, z } = await setup()
    e.down(at(10, 10)); e.move(at(30, 10)); e.move(at(30, 30))
    z.value = 3; await nextTick()
    e.move(at(10, 30)); e.up(at(10, 30, {}, 'pointerup')); await settle(e)
    expect(srv.sent).toEqual([])
  })
  it('no edit while the frame before is still on screen', async () => {
    const { e, shown } = await setup()
    shown.value = false
    circle(e); click(e, 9, true); await settle(e)
    expect(srv.sent).toEqual([]); expect(e.selected.value).toEqual([])
  })
})
