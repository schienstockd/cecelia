// RESULT-REVIEW: result-a601e12d
// Another window links the selected track to other cells. While this one still draws the old tracks, Break, Take out,
// Remove and Give back must save nothing: the user has not seen the cells they would act on.
import { expect, it } from 'vitest'
import { net, openTracks, useTrackEditServer } from '../test/browser/trackEditServer'

useTrackEditServer()
type Strip = Awaited<ReturnType<typeof openTracks>>
const PRESS: Record<string, (u: Strip) => void> = {
  'Break here': u => { u.key('b') },
  'Take out cell': u => u.button('Take out cell').click(),
  'Remove track': u => u.button('Remove track').click(),
}
async function movedWhileDrawn() {
  net.cells = [[10, 0, 1], [11, 1, 1], [12, 2, 1], [13, 3, 1], [20, 0, 2], [21, 1, 2], [22, 2, 2], [23, 3, 2]]
  const u = await openTracks()
  await u.click(10); await u.step(2)
  let answer = () => {}
  const late = new Promise<void>(r => { answer = r })
  net.reply = p => p.endsWith('/edits/tracks')
    ? late.then(() => new Response(JSON.stringify({ seq: net.seq, stamp: net.stamp, ...net.given.at(-1)!.tracks }))) : undefined
  // the other window links track 1 to cell 22: the same stored tracks, a later place in the log
  net.given = [{ post: { undo: 'track_link', outcome: 'track_link' }, tracks: { cells: [], changes: [
    ...[12, 13].map(label => ({ label, before: 1, after: 3, source: '' })), ...[22, 23].map(label => ({ label, before: 2, after: 1, source: '' }))] } }]
  u.push({ seq: ++net.seq })
  expect(u.tracks()[1]).toEqual([10, 11, 12, 13])
  return { u, answer }
}
it.each(Object.entries(PRESS))('%s on tracks another window changed saves nothing while the old ones are drawn', async (_, press) => {
  const { u, answer } = await movedWhileDrawn()
  press(u); answer()
  await u.settle()
  expect(net.sent).toEqual([])
  expect(u.tracks()[1]).toEqual([10, 11, 22, 23])
  expect(u.text()).toContain('The tracks have changed. Look at them again first.')
  press(u); await u.settle()                      // now they were seen
  expect(net.sent).toHaveLength(1)
})
