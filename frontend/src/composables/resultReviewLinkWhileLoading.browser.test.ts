// RESULT-REVIEW: result-66d896ab
// Another window links the selected track to a cell further back. A Link click made while this window still draws the
// old tracks must save nothing: the track the cell would join is not the one on screen.
import { expect, it } from 'vitest'
import { json, net, openTracks, useTrackEditServer } from '../test/browser/trackEditServer'

useTrackEditServer()
it('a link clicked on tracks another window changed is not saved while the old ones are drawn', async () => {
  net.cells = [[10, 0, 1], [11, 1, 1], [12, 2, 1], [13, 3, 1], [22, 2, 2], [23, 3, 2], [31, 1, 3], [32, 2, 3], [33, 3, 3]]
  const u = await openTracks()
  await u.click(10); await u.step(2); u.key('l')
  let answer = () => {}
  const late = new Promise<void>(r => { answer = r })
  net.reply = p => p.endsWith('/edits/tracks') ? late.then(() => json({ seq: net.seq, stamp: net.stamp, ...net.given.at(-1)!.tracks })) : undefined
  net.given = [{ post: { undo: 'track_link', outcome: 'track_link' }, tracks: { cells: [], changes: [
    ...[11, 12, 13].map(label => ({ label, before: 1, after: 4, source: '' })), ...[31, 32, 33].map(label => ({ label, before: 3, after: 1, source: '' }))] } }]
  u.push({ seq: ++net.seq })
  expect(u.tracks()[1]).toEqual([10, 11, 12, 13])
  const clicked = u.click(22)
  answer(); await clicked

  expect(net.sent).toEqual([])
  expect(u.text()).toContain('The tracks have changed. Look at them again first.')
  expect(u.tracks()[1]).toEqual([10, 31, 32, 33])
  await u.click(22)                                 // now they were seen
  expect(net.sent).toMatchObject([{ action: 'track_link', trackId: 1, label: 22, seq: 2 }])
})
