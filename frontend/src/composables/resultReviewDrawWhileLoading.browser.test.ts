// RESULT-REVIEW: result-93bf562a
// Redrawing the selected track's cell while another window's edit is loading: sent without knowing that cell, the
// stroke would make a second cell beside it. It is refused instead, and works once the tracks are up.
import { expect, it } from 'vitest'
import { json, net, openTracks, useTrackEditServer } from '../test/browser/trackEditServer'

useTrackEditServer()
it('an outline drawn while another window\'s edit loads makes no second cell', async () => {
  net.cells = [[10, 0, 1], [11, 1, 1], [12, 2, 1], [13, 3, 1]]
  const u = await openTracks()
  await u.click(10); await u.step(2); u.key('d')
  let answer = () => {}
  const late = new Promise<void>(r => { answer = r })
  net.reply = p => p.endsWith('/edits/tracks') ? late.then(() => json({ seq: net.seq, stamp: net.stamp, changes: [], cells: [] })) : undefined
  u.push({ seq: ++net.seq })                        // an outline elsewhere: the tracks stay as they were
  const round12: [number, number][] = [[1, 3], [7, 3], [7, 9], [1, 9]]
  const drawn = u.draw(round12)
  answer(); await drawn
  expect(net.sent).toEqual([])
  expect(u.text()).toContain('The tracks have changed. Look at them again first.')
  expect(u.e.strokes.value).toEqual([])

  await u.draw(round12)
  expect(net.sent).toMatchObject([{ action: 'draw', selected: 12 }])
})
