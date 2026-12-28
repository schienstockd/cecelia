// RESULT-REVIEW: result-1c26df8e
// A Link asks the server what it does before it is saved. An edit made in another window during that request changes
// the tracks: the link must not be saved on them until the user has seen them and clicked again.
import { expect, it, vi } from 'vitest'
import { json, net, openTracks, useTrackEditServer } from '../test/browser/trackEditServer'

useTrackEditServer()
it('a link is not saved on tracks another window changed while it was being checked', async () => {
  net.cells = [[10, 0, 1], [11, 1, 1], [12, 2, 1], [13, 3, 1], [20, 0, 2], [21, 1, 2], [22, 2, 2], [23, 3, 2]]
  const u = await openTracks()
  await u.click(10); await u.step(2); u.key('l')
  let answer = () => {}
  net.reply = p => { if (!p.endsWith('/link-preview')) return undefined
    net.reply = () => undefined
    return new Promise<Response>(r => { answer = () => r(json({ seq: 1, mothers: { joined: 0, cut: 0 }, daughters: [] })) }) }
  const clicked = u.click(22)
  await vi.waitFor(() => expect(net.asked).toContain('labels/edits/link-preview'))
  // the other window breaks track 1 at frame 1
  net.given = [{ post: { undo: 'track_break' }, tracks: { cells: [], changes: [11, 12, 13].map(label => ({ label, before: 1, after: 3, source: '' })) } }]
  net.mothers = { joined: 7, cut: 0 }
  u.push({ seq: ++net.seq })
  answer(); await clicked

  expect(net.sent).toEqual([])
  expect(u.text()).toContain('The tracks have changed. Look at them again first.')
  expect(u.tracks()[1]).toEqual([10])
  expect(u.hint()).toContain('Track 7 loses a daughter')          // asked again, about the tracks as they are now
  await u.click(22)
  expect(net.sent).toMatchObject([{ action: 'track_link', trackId: 1, label: 22, seq: 2 }])
})
