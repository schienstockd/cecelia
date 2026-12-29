// The Tracks strip on a cell in no track: start a track from it, add it to one, also before that track's first cell;
// and the word about the family before a cell is drawn or added into a track.
import { describe, expect, it, vi } from 'vitest'
import { json, net, openTracks, useTrackEditServer, type Answer, type CaseCell } from '../test/browser/trackEditServer'

// 1 ends at frame 1, 2 starts at 3; 35, 32 and 44 are in no track
const CELLS: CaseCell[] = [[10, 0, 1], [11, 1, 1], [23, 3, 2], [24, 4, 2], [35, 1, 0], [32, 2, 0], [44, 4, 0]]
const put = (outcome: string, label: number, after: number): Answer =>
  ({ post: { outcome, cell: label, undo: outcome }, tracks: { cells: [], changes: [{ label, before: 0, after, source: '' }] } })
const RING: [number, number][] = [[2, 20], [6, 20], [6, 23], [2, 23]]
const previews = () => net.asked.filter(a => a.endsWith('link-preview')).length

describe('Tracks strip: a cell in no track', () => {
  useTrackEditServer()
  const open = () => { net.cells = CELLS; return openTracks() }
  /** the next preview fails, so nothing is on screen when the edit is made */
  const unseen = () => { net.reply = p => { if (!p.endsWith('link-preview')) return undefined; net.reply = () => undefined; return json({ error: 'x' }, 500) } }

  it('a track is started from it, and undone in one step', async () => {
    const u = await open()
    await u.step(1); await u.click(35)
    expect(u.text()).toContain('Cell 35 is in no track'); expect(u.e.outlined.value).toEqual([35])
    expect(u.button('Add to track')).toBeUndefined()
    expect(u.hint()).toBe('To add this cell to a track, select the track first, then click the cell')
    net.answers = [put('track_start', 35, 3)]
    u.button('Start a track').click(); await u.settle()
    expect(net.sent).toMatchObject([{ action: 'track_start', label: 35, trackStamp: 'S1', seq: 1 }])
    expect(u.text()).toContain('Track 3Frames 1 to 1, 1 cell'); expect(u.tracks()[3]).toEqual([35])
    expect(u.tool('Link').disabled).toBe(false)            // goes on from there
    u.key('z', { ctrlKey: true }); await u.settle()
    expect(u.tracks()[3]).toBeUndefined(); expect(u.text()).toContain('No track selected')
  })
  it('it is added to the track selected before, ahead of that one\'s first cell', async () => {
    const u = await open()
    await u.step(4); await u.click(24); await u.step(1); await u.click(35)
    expect(u.tool('Break here').disabled).toBe(true)       // no key acts on the track before
    u.key('b'); await u.settle(); expect(net.sent).toEqual([])
    net.answers = [put('track_add', 35, 2)]
    u.button('Add to track 2').click(); await u.settle()
    expect(net.sent).toMatchObject([{ action: 'track_add', trackId: 2, label: 35, trackStamp: 'S1' }])
    expect(u.tracks()[2]).toEqual([23, 24, 35]); expect(u.text()).toContain('Track 2Frames 1 to 4, 3 cells')
    expect(u.text()).toContain('The cell is in track 2 now')
  })
  it('the track stays on offer from one such cell to the next, and Esc drops both', async () => {
    const u = await open()
    await u.click(10); await u.step(2); await u.click(32); await u.step(4); await u.click(44)
    expect(u.button('Add to track 1')).toBeTruthy()
    await u.step(2); expect(u.button('Add to track 1')).toBeUndefined()      // that cell is in frame 4
    await u.step(4); u.key('Escape'); await u.settle()
    expect(u.button('Start a track')).toBeUndefined(); expect(u.text()).toContain('No track selected')
  })
  it('not where the track has a cell already, and says so', async () => {
    const u = await open()
    await u.click(10); await u.step(1); await u.click(35)
    expect(u.text()).toContain('Track 1 already has a cell in this frame. Take that one out first.')
    expect(u.button('Add to track')).toBeUndefined(); expect(u.button('Start a track')).toBeTruthy()
  })
  it('Link before the track\'s first cell says how to add it', async () => {
    const u = await open()
    await u.step(4); await u.click(24); await u.step(1); u.key('l'); await u.click(35)
    expect(u.text()).toContain('Track 2 has no earlier cell to link from. To add this cell to it, press V and click the cell')
    expect(net.sent).toEqual([])
    u.key('v'); await u.click(35); expect(u.button('Add to track 2')).toBeTruthy()
  })
  it('a mother left beside the track is named before it is added', async () => {
    net.family = { daughters: [], mother: 1 }
    const u = await open()
    await u.step(4); await u.click(24); await u.step(1); await u.click(35)
    await vi.waitFor(() => expect(u.text()).toContain('Track 1 stays beside its daughter 2'))
    u.button('Add to track 2').click(); await u.settle()
    expect(net.sent.map(b => b.action)).toEqual(['track_add'])
  })
  it('… and when it was not on screen yet, the first press only shows it', async () => {
    net.family = { daughters: [], mother: 1 }
    const u = await open(); unseen()
    await u.step(4); await u.click(24); await u.step(1); await u.click(35)
    await vi.waitFor(() => expect(previews()).toBe(1))
    u.button('Add to track 2').click(); await u.settle()
    expect(net.sent).toEqual([]); expect(u.text()).toContain('Track 1 stays beside its daughter 2. Press Add again to do it anyway')
    u.button('Add to track 2').click(); await u.settle()
    expect(net.sent.map(b => b.action)).toEqual(['track_add'])
  })

  it('drawn into a mother past her division: the hint says she stays beside her daughters', async () => {
    net.family = { daughters: [7, 8], mother: 0 }
    const u = await open()
    await u.click(10); await u.step(4); u.key('d')
    await vi.waitFor(() => expect(u.hint()).toBe('Draw round the cell: it joins track 1. Track 1 stays beside its daughters 7, 8'))
    await u.draw(RING)
    expect(net.sent).toMatchObject([{ action: 'draw', trackId: 1 }])
  })
  it('… and a cell drawn before that was shown is not saved', async () => {
    net.family = { daughters: [7], mother: 0 }
    const u = await open(); unseen()
    await u.click(10); await u.step(4); u.key('d'); await vi.waitFor(() => expect(previews()).toBe(1))
    await u.draw(RING)
    expect(net.sent).toEqual([]); expect(u.text()).toContain('Track 1 stays beside its daughter 7. Draw it again to add it anyway')
    await u.draw(RING)
    expect(net.sent.map(b => b.action)).toEqual(['draw'])
  })
  it('a cell drawn into no track, or round the track\'s own cell, asks nothing', async () => {
    const u = await open()
    u.key('d'); await u.draw(RING)
    await u.click(10); u.key('d'); await u.draw(RING)
    expect(net.sent.map(b => b.action)).toEqual(['draw', 'draw']); expect(previews()).toBe(0)
  })
})
