// The Tracks strip: what each action sends, what is said before and after it, and that no edit is ever made on
// tracks other than those on screen. The repairs themselves are `trackCases.browser.test.ts`.
import { describe, expect, it, vi } from 'vitest'
import { trackNumberColour } from '../utils/viewer/trackEdit'
import { json, net, openTracks, useTrackEditServer, type Answer, type CaseCell } from '../test/browser/trackEditServer'

const TWO: CaseCell[] = [[10, 0, 1], [11, 1, 1], [12, 2, 1], [13, 3, 1], [20, 0, 2], [21, 1, 2], [22, 2, 2], [23, 3, 2], [35, 1, 0]]
const said = (post: object, changes: Answer['tracks']['changes'] = []): Answer => ({ post: { cell: 0, undo: 'x', ...post }, tracks: { changes, cells: [] } })
const cut = said({ outcome: 'track_break', undo: 'track_break' }, [{ label: 12, before: 1, after: 3, source: '' }, { label: 13, before: 1, after: 3, source: '' }])

describe('Tracks strip', () => {
  useTrackEditServer()
  const open = (over = {}) => { net.cells = TWO; return openTracks(over) }

  it('a click selects a cell\'s track, which stays selected through time; one in no track takes its place', async () => {
    const u = await open()
    expect(u.hint()).toBe('Click a cell to select its track')
    expect([u.tool('Link').disabled, u.tool('Break here').disabled, u.tool('Draw cell').disabled]).toEqual([true, true, false])
    await u.click(10)
    expect(u.text()).toContain('Track 1Frames 0 to 3, 4 cells')
    expect(u.tool('Link').disabled).toBe(false)
    await u.step(2)
    expect(u.hint()).toBe('Track 1. Step to the first wrong frame, then L or B')
    expect(u.e.outlined.value).toEqual([12])
    await u.step(4); expect(u.hint()).toBe('Track 1 has no cell in this frame')
    expect(u.button('Take out cell').disabled).toBe(true)
    await u.step(1); await u.click(35)
    expect(u.text()).toContain('Cell 35 is in no track'); expect(u.text()).not.toContain('Frames 0 to 3')
    expect([u.tool('Link').disabled, u.tool('Break here').disabled]).toEqual([true, true])
    expect(net.sent).toEqual([])
  })
  it('past solid in the track\'s colour, future dashed, both edged so they show on any cell, a dot per cell', async () => {
    const u = await open()
    await u.click(10); await u.step(1)
    const one = (c: string) => u.host.querySelector<SVGPathElement>(`.${c}`)!, wide = (c: string) => parseFloat(getComputedStyle(one(c)).strokeWidth)
    const future = one('vw-track-future'), past = one('vw-track-line')
    expect(getComputedStyle(past).strokeDasharray).toBe('none')
    expect(getComputedStyle(future).strokeDasharray).not.toBe('none')
    // cells 0, 1 | 1, 2, 3: a point at the middle of the cell's 4 pixels
    expect([past, future].map(p => p.getAttribute('d')!.split('L').length)).toEqual([2, 3])
    expect(past.getAttribute('d')).toBe('M4 6L4 6')
    expect(past.getAttribute('stroke')).toBe(trackNumberColour(u.e.track.colour.value))
    expect(one('vw-track-dot').getAttribute('d')!.split('M').length - 1).toBe(4)
    // colour in white in dark, and the line wider than the other tracks at their width in Edit
    expect(wide('vw-track-edge')).toBeGreaterThan(wide('vw-track-white')); expect(wide('vw-track-white')).toBeGreaterThan(wide('vw-track-line'))
    expect(u.e.overlayStyle({ tailPx: 4 } as never).tailPx).toBeLessThan(4)
    expect([...u.host.querySelectorAll('.vw-track-no')].map(n => n.textContent)).toEqual(['1', '2'])
  })
  it('B ends the track before this frame; Undo and Redo are the shared ones', async () => {
    const u = await open()
    await u.click(10)
    u.key('b'); await u.settle()
    expect(net.sent).toEqual([]); expect(u.text()).toContain('Go to a frame inside the track to break it')
    net.answers = [cut]
    await u.step(2); u.tool('Break here').click(); await u.settle()
    expect(net.sent).toMatchObject([{ action: 'track_break', label: 12, trackStamp: 'S1', seq: 1 }])
    expect(u.text()).toContain('From this frame on it is track 3'); expect(u.text()).toContain('1 edit not in the measures yet')
    expect(u.tracks()[1]).toEqual([10, 11])
    u.key('z', { ctrlKey: true }); await u.settle()
    expect(net.sent.at(-1)!.action).toBe('undo'); expect(u.tracks()[1]).toEqual([10, 11, 12, 13])
  })
  it('takes out one cell, or removes the whole track', async () => {
    const u = await open()
    await u.click(10); await u.step(3)
    net.answers = [said({ outcome: 'track_points_remove' }, [{ label: 13, before: 1, after: 0, source: '' }]),
                   said({ outcome: 'track_remove' }, [10, 11, 12, 13].map(label => ({ label, before: 1, after: 0, source: '' })))]
    u.button('Take out cell').click(); await u.settle()
    expect(net.sent.at(-1)).toMatchObject({ action: 'track_points_remove', labels: [13], trackStamp: 'S1' })
    expect(u.text()).toContain('Frames 0 to 2, 3 cells')
    u.button('Remove track').click(); await u.settle()
    expect(net.sent.at(-1)).toMatchObject({ action: 'track_remove', trackId: 1, trackStamp: 'S1' })
    expect(u.tracks()).toEqual({ 2: [20, 21, 22, 23] }); expect(u.text()).toContain('No track selected')
  })

  it('a link that takes nothing away is made with one click, and the line shows where it would go', async () => {
    const u = await open()
    await u.click(10); await u.step(2); u.key('l'); await u.settle()
    expect(u.hint()).toBe('Click the cell track 1 should go on with')
    u.hover(22); await vi.waitFor(() => expect(u.host.querySelector('.vw-track-join-on')).not.toBeNull())
    expect(u.host.querySelector('.vw-track-join')!.getAttribute('d')).toBe('M4 6L16 6')
    await u.click(22)
    expect(net.sent).toMatchObject([{ action: 'track_link', t: 2, trackId: 1, label: 22, trackStamp: 'S1' }])
    expect(u.e.track.tool.value).toBe('select')
  })
  it('says which mother a link takes away before it is saved', async () => {
    net.mothers = { joined: 7, cut: 5 }
    const u = await open()
    await u.click(10); await u.step(2); u.key('l')
    await u.click(22)                                  // not looked at before: this click only asks
    expect(net.sent).toEqual([])
    expect(u.hint()).toBe('Track 7 loses a daughter. The end cut off is no daughter of track 5 any more. Click to link anyway')
    await u.click(22)
    expect(net.sent.map(b => b.action)).toEqual(['track_link'])
    // seen under the pointer first: one click is enough
    await u.click(12); u.key('l'); u.hover(22)
    await vi.waitFor(() => expect(u.hint()).toContain('Track 7 loses a daughter'))
    await u.click(22)
    expect(net.sent).toHaveLength(2)
  })
  it('says when a mother linked after her division stays beside her daughters', async () => {
    net.daughters = [7, 8]
    const u = await open()
    await u.click(10); await u.step(2); u.key('l')
    await u.click(22)
    expect(net.sent).toEqual([])
    expect(u.hint()).toBe('Track 1 stays beside its daughters 7, 8. Click to link anyway')
    await u.click(22)
    expect(net.sent.map(b => b.action)).toEqual(['track_link'])
  })
  it('a link that can\'t be made says why and saves nothing', async () => {
    const u = await open()
    await u.click(10); u.key('l'); await u.click(20)
    expect(u.text()).toContain('Track 1 has no earlier cell to link from')
    await u.step(2); await u.click(12)
    expect(u.text()).toContain('That cell is already in this track')
    net.reply = p => p.endsWith('link-preview') ? json({ error: 'No' }, 422) : undefined
    await u.click(22)
    expect(u.text()).toContain('No'); expect(net.sent).toEqual([]); expect(u.e.track.tool.value).toBe('link')
  })
  it('only the last cell pointed at is asked about', async () => {
    const u = await open()
    await u.click(10); await u.step(2); u.key('l')
    let slow = () => {}; net.asked = []
    net.reply = p => { if (!p.endsWith('/cell')) return undefined; net.reply = () => undefined
      return new Promise<Response>(r => { slow = () => r(json({ cell: 12, planes: [] })) }) }
    u.hover(12); await vi.waitFor(() => expect(net.asked.filter(a => a.endsWith('/cell'))).toHaveLength(1))
    u.hover(22); await vi.waitFor(() => expect(u.e.track.target.value?.cell.cell).toBe(22))      // did not wait for the first
    expect(net.aborted).toContain('labels/edits/cell')
    slow(); await u.settle()
    expect(u.e.track.target.value?.cell.cell).toBe(22)
  })
  it('the end is offered back until the next edit', async () => {
    const u = await open()
    net.answers = [said({ outcome: 'track_link', giveBack: { trackId: 3, other: 2 } }, [{ label: 12, before: 1, after: 3, source: '' }, { label: 13, before: 1, after: 3, source: '' },
      { label: 22, before: 2, after: 1, source: '' }, { label: 23, before: 2, after: 1, source: '' }]), cut]
    await u.click(10); await u.step(2); u.key('l'); await u.click(22)
    expect(u.text()).toContain('Track 1 goes on with this cell. The end it had is now track 3.')
    expect(u.button('Give track 3 to track 2')).toBeTruthy()
    u.push({ seq: ++net.seq }); await u.settle()       // edited elsewhere
    expect(u.button('Give track')).toBeUndefined()
  })

  it('a drawn cell joins the selected track where that has none, and the answer is what is said', async () => {
    const u = await open(), ring: [number, number][] = [[2, 20], [6, 20], [6, 23], [2, 23]]
    await u.click(10); await u.step(4); u.key('d'); await u.settle()
    expect(u.hint()).toBe('Draw round the cell: it joins track 1')
    net.answers = [said({ outcome: 'new', cell: 26, joined: true }), said({ outcome: 'new', cell: 27, joined: false }), said({ outcome: 'new', cell: 28 })]
    await u.draw(ring)
    expect(net.sent[0]).toMatchObject({ action: 'draw', t: 4, z: 0, trackId: 1, trackStamp: 'S1', selected: 0 })
    expect(u.text()).toContain('New cell, in track 1')
    u.key('d'); await u.draw(ring); expect(u.text()).toContain('New cell, in no track')
    // it has a cell here: that one is redrawn, or a new one is made without a track
    await u.step(2); u.key('d'); await u.settle(); expect(u.hint()).toBe('Draw round a cell to add it')
    await u.draw(ring)
    expect(net.sent[2]).toMatchObject({ selected: 12 }); expect(net.sent[2]).not.toHaveProperty('trackId')
  })

  it('tracks replaced while the old ones are drawn: the next click changes none, and the new ones appear', async () => {
    const u = await open()
    await u.click(10); await u.step(2)
    net.stamp = 'S2'; net.cells = TWO.map(([l, t, id]) => [l, t, id ? 3 - id : 0])       // the same ids, on the other cells
    u.key('b'); await u.settle()
    expect(net.sent.map(b => [b.action, b.trackStamp])).toEqual([['track_break', 'S1']])  // refused: S1 is gone
    expect(net.given).toEqual([])
    expect(u.text()).toContain('The tracks have changed. Look at them again first.')
    expect(u.e.track.picked.value).toBeNull()
    await vi.waitFor(() => expect(u.tracks()).toEqual({ 2: [10, 11, 12, 13], 1: [20, 21, 22, 23] }))
    u.key('b'); await u.settle(); expect(net.sent).toHaveLength(1)
    await u.click(12); u.key('b'); await u.settle()
    expect(net.sent.at(-1)).toMatchObject({ action: 'track_break', label: 12, trackStamp: 'S2' })
  })
  it('a run that ends brings the new tracks, and drops the selection first', async () => {
    const u = await open()
    await u.click(10)
    net.stamp = 'S2'; net.cells = TWO.map(([l, t, id]) => [l, t, id ? 3 - id : 0])
    let go = () => {}
    net.reply = p => p.endsWith('/overlays') ? new Promise<Response>(r => { net.reply = () => undefined; go = () => { void fetch('/api/viewer/overlays').then(r) } }) : undefined
    void u.e.refresh(); await vi.waitFor(() => expect(net.asked).toContain('viewer/overlays'))
    expect(u.e.track.picked.value).toBeNull()                // before they are there
    go(); await vi.waitFor(() => expect(u.tracks()[2]).toEqual([10, 11, 12, 13]))
  })
  it('an edit refused because another window came first drops the selection too', async () => {
    const u = await open()
    await u.click(10); await u.step(2)
    net.given = [cut]; net.seq++                             // no message about it reached this window
    u.key('b'); await u.settle()
    expect(net.sent).toHaveLength(1); expect(u.text()).toContain('edited in another window')
    expect(u.e.track.picked.value).toBeNull(); expect(u.tracks()[1]).toEqual([10, 11])
  })
  it('changes of other tracks than those drawn are not laid on them', async () => {
    const u = await open()
    net.reply = p => p.endsWith('/edits/tracks') ? json({ seq: 2, stamp: 'S9', changes: [{ label: 10, before: 9, after: 2, source: '' }], cells: [] }) : undefined
    u.push({ seq: ++net.seq }); await vi.waitFor(() => expect(net.asked).toContain('labels/edits'))
    expect(u.tracks()).toEqual({ 1: [10, 11, 12, 13], 2: [20, 21, 22, 23] })
  })

  it('an edit, undo or redo in another window moves the tracks here, and a late older answer does not', async () => {
    const u = await open()
    await u.click(20)
    net.given = [cut]; u.push({ seq: ++net.seq }); await u.settle()
    expect(u.tracks()).toEqual({ 1: [10, 11], 2: [20, 21, 22, 23], 3: [12, 13] })
    expect(u.e.track.picked.value?.id).toBe(2)               // still the same track
    let late = () => {}
    net.reply = p => { if (!p.endsWith('/edits/tracks')) return undefined; net.reply = () => undefined
      return new Promise<Response>(r => { late = () => r(json({ seq: 3, stamp: 'S1', changes: [{ label: 10, before: 1, after: 9, source: '' }], cells: [] })) }) }
    u.push({ seq: ++net.seq }); await vi.waitFor(() => expect(net.asked.filter(a => a.endsWith('/tracks'))).toHaveLength(2))
    net.given = []; u.push({ seq: ++net.seq })               // undone there
    await vi.waitFor(() => expect(net.aborted).toContain('labels/edits/tracks'))
    late(); await vi.waitFor(() => expect(u.tracks()).toEqual({ 1: [10, 11, 12, 13], 2: [20, 21, 22, 23] }))
    net.given = [cut]; u.push({ seq: ++net.seq }); await u.settle()
    expect(u.tracks()[1]).toEqual([10, 11])                  // redone
    // an id that comes back on other cells is not the track that was selected
    await u.click(10); net.given = [said({}, [...[10, 11, 12, 13].map(label => ({ label, before: 1, after: 2, source: '' })), ...[20, 21, 22, 23].map(label => ({ label, before: 2, after: 1, source: '' }))])]
    u.push({ seq: ++net.seq }); await u.settle()
    expect(u.e.track.picked.value).toBeNull()
  })

  it('a run that ends brings the cells\' new places, in the same tracks, and keeps the selection', async () => {
    const u = await open()
    await u.click(10); await u.step(1)
    expect(u.e.track.here.value?.x).toBe(4)
    await u.strip('Cells')
    net.reply = p => p.endsWith('/overlays') ? json({ nCells: 2, cells: { label: [10, 11], t: [0, 1], x: [7, 41], y: [11, 11], z: [], track: [1, 1] }, pops: [], values: null, trackStamp: 'S1' }) : undefined
    u.ended(); await u.settle()                              // the strip is off, as while drawing
    await u.strip('Tracks'); await u.click(11)
    expect(u.e.track.here.value?.x).toBe(21)
    net.reply = p => p.endsWith('/overlays') ? json({ nCells: 2, cells: { label: [10, 11], t: [0, 1], x: [7, 61], y: [11, 11], z: [], track: [1, 1] }, pops: [], values: null, trackStamp: 'S1' }) : undefined
    u.ended(); await vi.waitFor(() => expect(u.e.track.here.value?.x).toBe(31))
    expect(u.e.track.picked.value?.id).toBe(1)
    expect(u.reread.n).toBe(2)                               // and the window reads its ribbons and dots again
  })
  it('one\'s own edit is no other window\'s: the next press counts while its tracks are still loading', async () => {
    net.cells = [[10, 0, 1], [11, 1, 1], [12, 2, 1], [13, 3, 1]]
    const cut = [12, 13].map(label => ({ label, before: 1, after: 2, source: '' }))
    net.answers = [{ post: { undo: 'track_break', outcome: 'track_break', cell: 12 }, tracks: { cells: [], changes: cut } },
                   { post: { undo: 'track_break', outcome: 'track_break', cell: 11 }, tracks: { cells: [], changes: [{ label: 11, before: 1, after: 3, source: '' }, ...cut] } }]
    const u = await openTracks()
    await u.click(10); await u.step(2)
    let answer = () => {}
    const late = new Promise<void>(r => { answer = r })
    net.reply = p => p.endsWith('/edits/tracks') ? late.then(() => json({ seq: net.seq, stamp: net.stamp, ...net.given.at(-1)!.tracks })) : undefined
    u.key('b')
    await vi.waitFor(() => expect([net.sent.length, u.e.state.value?.seq]).toEqual([1, 2]))
    expect(u.tracks()[1]).toEqual([10, 11, 12, 13])
    u.t.value = 1; u.key('b'); answer()
    await vi.waitFor(() => expect(net.sent.map(b => b.label)).toEqual([12, 11]))
    await u.settle()
    expect(u.tracks()).toEqual({ 1: [10], 2: [12, 13], 3: [11] })
    expect(u.e.note.value?.bad).toBeFalsy()
  })
  it('a cell in no track, looked up after its frame was left, says nothing about the new frame', async () => {
    const u = await open()
    let answer = () => {}
    const late = new Promise<void>(r => { answer = r })
    net.reply = p => p.endsWith('/edits/cell') ? late.then(() => json({ cell: 35, planes: [], n: 9 })) : undefined
    await u.step(1)
    const click = u.click(35)
    await vi.waitFor(() => expect(net.asked.some(a => a.endsWith('edits/cell'))).toBe(true))
    u.t.value = 2; answer(); await click; await u.settle()
    expect(u.text()).not.toContain('in no track')
  })
  it('its keys are its own: Delete and M do nothing, B breaks here and paints in Cells', async () => {
    const u = await open()
    await u.click(10)
    expect([u.key('Delete'), u.key('m'), u.key('e')]).toEqual([false, false, false])
    u.key('l'); u.key('Escape'); expect([u.e.track.tool.value, u.e.track.picked.value?.id]).toEqual(['select', 1])
    u.key('Escape'); expect(u.e.track.picked.value).toBeNull()
    await u.strip('Cells'); u.key('b'); await u.settle()
    expect(net.sent).toEqual([])
  })
  it('splitting the outline is offered: the Cells strip opens on that cell with Split', async () => {
    const u = await open()
    // track 8 ends in frame 0, track 9 starts in frame 3, and between them track 1 is round both cells
    net.flags = [{ kind: 'touch', key: 'k', op: { op: 'track.join', trackIds: [8, 9] }, trackIds: [8, 9, 1], atT: 1, centroid: [], severity: 1, reason: 'one object', cells: [{ label: 80, t: 0 }, { label: 90, t: 3 }], joint: [{ label: 11, t: 1 }, { label: 12, t: 2 }] }] as never
    u.e.track.flags.again(); await u.scanned()
    expect(u.button('Split outline')).toBeUndefined()        // only at a flag about it
    u.key('.'); await u.settle(); u.key('v')
    await u.click(13); expect(u.button('Split outline')).toBeUndefined()
    await u.step(1); await u.click(21); expect(u.button('Split outline')).toBeUndefined()
    await u.click(11)
    u.button('Split outline').click(); await u.settle()
    expect([u.e.track.strip.value, u.e.selected.value]).toEqual(['cells', [11]])
    await u.strip('Tracks'); expect(u.e.track.picked.value?.id).toBe(1)      // and back
  })
  it('the plane follows the selected cell', async () => {
    const u = await open({ nZ: 5 })
    net.reply = p => p.endsWith('/overlays') ? json({ nCells: 2, cells: { label: [10, 11], t: [0, 1], x: [8, 8], y: [12, 12], z: [0, 9], track: [1, 1] }, pops: [], values: null, trackStamp: 'S3' }) : undefined
    net.stamp = 'S3'; await u.e.refresh(); await u.settle()
    await u.click(10); await u.step(1)
    expect(u.z.value).toBe(3)                                                // 9 µm, 3 µm a plane
  })

  it('edits made on older tracks can be taken off, and hold the update until then', async () => {
    const u = await open()
    net.tracks = { stale: 2 }; net.given = [cut]; u.push({ seq: ++net.seq }); await u.settle()
    expect(u.text()).toContain('2 edits made on older tracks')
    expect(u.button('Update measures').disabled).toBe(true)
    u.button('Remove track edits').click(); await u.settle(); expect(net.sent).toEqual([])
    net.tracks = {}
    u.button('Remove track edits').click(); await u.settle()
    expect(net.sent).toMatchObject([{ action: 'track_retire' }])
    expect(u.button('Remove track edits')).toBeUndefined()
  })
  it('says why tracks can\'t be edited, in place of the tools', async () => {
    const u = await open()
    net.tracks = { blocked: 'A task is replacing the tracks of \'A\'. Wait for it to finish.', stamp: net.stamp }
    u.push({ seq: ++net.seq }); await u.settle()
    expect(u.text()).toContain('Wait for it to finish'); expect(u.host.querySelector('.vw-edit-tool')).toBeNull()
    expect(u.button('Remove track edits')).toBeUndefined()
  })
  it.each([
    { fun: 'tracking.update_tracks', toMeasure: true, asks: ['tracks'], sends: { dims: 'auto', windowMinutes: 0 } },
    { fun: 'segment.update_measures', toMeasure: true, asks: ['cells', 'tracks'], sends: { dims: 'auto', windowMinutes: 0, intensityMeasure: 'mean' } },
    { fun: 'segment.update_measures', toMeasure: false, asks: ['cells'], sends: { intensityMeasure: 'mean' } },
  ])('Update measures starts $fun and asks for what is not on record ($asks)', async ({ fun, toMeasure, asks, sends }) => {
    const u = await open(), asked = () => ['cells', 'tracks'].filter(x => u.text().includes(`No record of how these ${x} were measured`))
    net.given = [cut]; net.state = { updateWith: fun, measured: null, trackMeasured: null }; net.tracks = { toMeasure }
    u.push({ seq: ++net.seq }); await u.settle()
    await u.e.refresh(); await u.settle()
    expect(asked()).toEqual([])
    u.button('Update measures').click(); await u.settle()
    expect(asked()).toEqual(asks); expect(u.ran).toEqual([])
    u.button('Update now').click()
    await vi.waitFor(() => expect(u.ran).toHaveLength(1))
    const run = u.ran.at(-1)!
    expect(run).toMatchObject({ type: 'task:run', funName: fun, params: { valueName: 'A', ...sends } })
    expect('dims' in run.params).toBe(asks.includes('tracks')); expect('intensityMeasure' in run.params).toBe(asks.includes('cells'))
  })
  it('asks nothing that is on record', async () => {
    const u = await open()
    net.given = [cut]; net.state = { updateWith: 'tracking.update_tracks', trackMeasured: { dims: '2D', windowMinutes: 3 } }; net.tracks = { toMeasure: true }
    u.push({ seq: ++net.seq }); await u.e.refresh(); await u.settle()
    expect(u.text()).not.toContain('No record of')
    u.button('Update measures').click()
    await vi.waitFor(() => expect(u.ran).toHaveLength(1))
    expect(u.ran.at(-1)!.params).toEqual({ valueName: 'A' })
  })
  it('Link and Draw cell go off by a second press, and what was said goes with its frame', async () => {
    const u = await open()
    await u.click(10); u.tool('Link').click(); expect(u.e.track.tool.value).toBe('link')
    await u.settle(); u.tool('Link').click(); expect(u.e.track.tool.value).toBe('select')
    u.key('b'); await u.settle(); expect(u.text()).toContain('Go to a frame inside the track')
    await u.step(2); expect(u.text()).not.toContain('Go to a frame inside the track')
  })
  it('what an edit did is not said on a frame it is not about', async () => {
    const u = await open()
    await u.click(10); await u.step(2); net.answers = [cut]
    let answer = () => {}
    net.reply = (p, b) => { if (!p.endsWith('/labels/edits') || !b.action) return undefined; net.reply = () => undefined
      return new Promise<Response>(r => { answer = () => { void fetch('/api/labels/edits', { method: 'POST', body: JSON.stringify(b) }).then(r) } }) }
    u.key('b'); await new Promise(r => setTimeout(r, 30)); u.t.value = 0; answer(); await u.settle()
    expect(u.tracks()[1]).toEqual([10, 11]); expect(u.e.note.value).toBeNull()
  })
  it('the tools are off from the press of Update measures until the run ends', async () => {
    const u = await open()
    net.given = [cut]; net.state = { updateWith: 'tracking.update_tracks', trackMeasured: { dims: '2D', windowMinutes: 3 } }
    u.push({ seq: ++net.seq }); await u.e.refresh(); await u.settle(); await u.click(10); await u.step(1)
    u.button('Update measures').click(); await vi.waitFor(() => expect(u.ran).toHaveLength(1)); await u.settle()
    expect(u.tool('Break here').disabled).toBe(true); expect(u.button('Next')).toBeUndefined(); u.key('b'); await u.settle()
    expect(net.sent).toEqual([])
  })
  it('nothing is wider than its place, with every tool and action up', async () => {
    const u = await open()
    await u.click(10); await u.step(1)
    for (const el of u.host.querySelectorAll('.vw-edit-bar, .vw-edit-row-in, .track-strip')) expect(el.scrollWidth).toBeLessThanOrEqual(el.clientWidth + 1)
  })
})
