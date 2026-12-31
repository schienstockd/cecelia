// Opening Edit: what works before everything is read, and what is said meanwhile.
import { describe, expect, it, vi } from 'vitest'
import { nextTick } from 'vue'
import { at, circle, click, json, setup, srv, state, useLabelEditServer } from '../test/browser/labelEditServer'
import { net, openTracks, state as trackState, useTrackEditServer, type CaseCell } from '../test/browser/trackEditServer'

const later = () => { let go = () => {}; const wait = new Promise<void>(r => { go = r }); return { go, wait } }

describe('Edit while it loads', () => {
  useLabelEditServer()
  /** Edit opened again, its first answer held back. */
  async function reopen(tool: 'select' | 'paint' = 'select') {
    const s = await setup(tool), slow = later(), was = fetch
    s.on.value = false; await nextTick()
    vi.stubGlobal('fetch', async (url: string, init?: RequestInit) => {
      if (!init?.method && !String(url).includes('/cell')) await slow.wait
      return was(url, init)
    })
    s.on.value = true; await nextTick()
    return { ...s, slow }
  }
  const press = (e: Awaited<ReturnType<typeof setup>>['e'], to = 5) => { srv.under = 7; const took = e.down(at(5, 5)); e.up(at(to, 5, {}, 'pointerup')); return took }

  it('a click made before the mask is ready picks once it is; nothing says Saving', async () => {
    const { e, slow } = await reopen()
    expect([e.loading.value, e.ready.value, e.waiting.value]).toEqual([true, false, 0])
    expect(press(e)).toBe(false)
    expect(e.early.value).toHaveLength(1)
    slow.go()
    await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
    expect([e.loading.value, e.early.value]).toEqual([false, []])
  })
  it('so does a Shift+click after it, which adds', async () => {
    const { e, slow } = await reopen()
    press(e); e.shiftClick(at(6, 5, { shiftKey: true }))
    expect(e.early.value.map(x => x.add)).toEqual([false, true])
    // the cell under each, in the order asked for
    const under = [7, 9]
    srv.cellReply = r => { srv.under = under[1]; return r }
    slow.go()
    await vi.waitFor(() => expect(e.selected.value).toEqual([7, 9]))
  })
  it('a drag meanwhile moves the view and picks nothing; nor does a click on a frame since left, or with a brush', async () => {
    for (const how of ['drag', 'step', 'brush']) {
      const { e, slow, t } = await reopen(how === 'brush' ? 'paint' : 'select')
      press(e, how === 'drag' ? 90 : 5)
      if (how === 'step') t.value = 1
      await nextTick(); slow.go()
      await vi.waitFor(() => expect(e.ready.value).toBe(true))
      await e.enqueue(async () => {})
      expect(e.selected.value, how).toEqual([])
    }
  })
  it('a pick does not wait for the read of the whole mask; an edit does, and names the log it started', async () => {
    const { e, on } = await setup('draw')
    on.value = false; await nextTick()
    const slow = later(), usual = srv.reply
    srv.reply = async b => { if (b.action !== 'open') return usual(b); await slow.wait; srv.seq = 1000; return json(state({ outcome: 'open', cell: 0 })) }
    on.value = true
    await vi.waitFor(() => expect(e.ready.value).toBe(true))
    click(e, 7)
    await vi.waitFor(() => expect(e.selected.value).toEqual([7]))
    expect(e.waiting.value).toBe(0)
    circle(e); await new Promise(r => setTimeout(r, 30))
    expect(srv.sent.map(b => b.action)).toEqual(['open'])
    slow.go()
    await vi.waitFor(() => expect(srv.sent.map(b => [b.action, b.seq])).toEqual([['open', 4], ['draw', 1000]]))
  })
})

describe('Tracks strip opened', () => {
  useTrackEditServer()
  const reopened = () => json({ ...trackState(), outcome: 'open', cell: 0 })
  const TWO: CaseCell[] = [[10, 2, 1], [11, 3, 1], [20, 0, 2], [21, 1, 2]]

  it('on a track: it is selected, at its cell nearest in time', async () => {
    net.cells = TWO
    const u = await openTracks()
    u.e.track.want(1); await u.settle()
    expect([u.e.track.picked.value?.id, u.t.value]).toEqual([1, 2])
    u.e.track.want(1, 3); await u.settle()              // a dot of *Track diagnostics*: at the frame it names
    expect([u.e.track.picked.value?.id, u.t.value]).toEqual([1, 3])
    u.e.track.want(9); await u.settle()
    expect(u.text()).toContain('Track 9 is not there any more')
  })
  it('from Cells while a mask\'s log is only being started: the picked cell\'s track is selected', async () => {
    net.cells = TWO; net.seq = 0
    const slow = later(), tracks = later()
    const u = await openTracks()
    await u.strip('Cells'); await u.click(20)
    // opened again, on a mask with no log, its tracks read anew
    void u.e.track.reread()
    let held = false
    const usual = () => fetch('/api/viewer/overlays')
    net.reply = (path, b) => path.endsWith('/overlays') && !held ? (held = true, tracks.wait.then(() => usual())) as Promise<Response>
      : b.action !== 'open' ? undefined : slow.wait.then(() => { net.seq = 5000; return reopened() })
    u.on.value = false; await Promise.resolve(); u.on.value = true
    await vi.waitFor(() => expect(u.e.ready.value).toBe(true))
    u.e.down(at(...u.over(20))); u.e.up(at(...u.over(20), {}, 'pointerup'))
    await vi.waitFor(() => expect(u.e.selected.value).toEqual([20]))
    u.button('Tracks').click(); await new Promise(r => setTimeout(r, 30))
    slow.go(); await vi.waitFor(() => expect(u.e.state.value?.seq).toBe(5000))
    tracks.go(); await u.settle()
    expect(u.e.track.picked.value?.id).toBe(2)
  })
  it('while a mask\'s log is only being started, a track edit still counts', async () => {
    net.cells = TWO; net.seq = 0
    const slow = later()
    net.reply = (_, b) => b.action !== 'open' ? undefined
      : slow.wait.then(() => { net.seq = 5000; return reopened() })
    const u = await openTracks()
    await u.click(20)
    void u.e.track.removeTrack()
    slow.go()
    await vi.waitFor(() => expect(net.sent.map(b => [b.action, b.seq])).toEqual([['track_remove', 5000]]))
  })
})
