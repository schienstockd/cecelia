// The breaks a track can have (docs/todo/TRACK_DIRECT_PLAN.md → cases 1 to 7), each repaired by hand on the image.
// The answers are the server's own (`trackCases.json`, written by api/test/suite/track_edits_cases.jl).
import { describe, expect, it } from 'vitest'
import cases from '../test/browser/trackCases.json'
import { net, openTracks, useTrackEditServer, type Answer, type CaseCell } from '../test/browser/trackEditServer'

type Strip = Awaited<ReturnType<typeof openTracks>>
const pickAt = async (u: Strip, t: number, label: number) => { await u.step(t); await u.click(label) }
const linkAt = async (u: Strip, t: number, label: number) => { await u.step(t); u.key('l'); await u.click(label) }
const mergeAt2 = async (u: Strip) => {
  await pickAt(u, 2, 12); await u.strip('Cells')           // the track's cell comes along
  await u.click(22, true); u.button('Merge').click(); await u.settle(); await u.strip('Tracks')
}
const BY_HAND: Record<string, (u: Strip) => Promise<void>> = {
  1: async u => { await pickAt(u, 1, 11); await u.step(2); u.key('d'); await u.draw([[2, 20], [6, 20], [6, 23], [2, 23]]); await linkAt(u, 3, 23) },
  2: async u => { await pickAt(u, 2, 12); await linkAt(u, 4, 34) },
  3: async u => { await pickAt(u, 2, 12); await linkAt(u, 4, 24); await pickAt(u, 3, 23); await linkAt(u, 4, 34) },
  4: async u => { await pickAt(u, 0, 10); await u.step(3); u.key('b'); await u.settle() },
  5: async u => { await mergeAt2(u); await linkAt(u, 3, 23) },
  6: async u => { await mergeAt2(u); await linkAt(u, 3, 23) },
  7: async u => { await pickAt(u, 2, 12); await linkAt(u, 3, 23); u.button('Give track 3 to track 2').click(); await u.settle() },
}

describe('Tracks strip: a broken track is repaired by hand', () => {
  useTrackEditServer()
  it.each(cases.cases.map(c => [c.name, c] as const))('%s', async (_, c) => {
    net.cells = c.cells as CaseCell[]; net.answers = structuredClone(c.answers) as unknown as Answer[]
    const u = await openTracks()
    await BY_HAND[c.name[0]](u)
    expect(net.sent).toMatchObject(c.sends)
    expect(net.sent).toHaveLength(c.sends.length)
    for (const s of net.sent.filter(b => b.action.startsWith('track_') || b.trackId)) expect(s.trackStamp).toBe('S1')
    expect(u.tracks()).toEqual(c.after)
    expect(u.e.note.value?.bad).toBeFalsy()
  })
})
