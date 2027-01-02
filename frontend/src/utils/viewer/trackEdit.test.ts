import { describe, expect, it } from 'vitest'
import { filterPayloadByLabels, filterPayloadByTracks, filterPayloadByTrackSource, SEG_STRIDE, trackIdHex, type OverlayPayload } from '../viewerOverlays'
import { dimSegments, familyWarning, jumpPath, linkWarning, shownTracks, trackCells, trackCommand, trackMaskLayer, trackOf, trackPaths, updateFun, withTrackChanges, type TrackChanges } from './trackEdit'

const payload = (over: Partial<OverlayPayload> = {}): OverlayPayload => ({
  nCells: 3, nDropped: 0, axes: ['x', 'y'], hasT: true, pops: [], colourColumns: [], colourBy: null, values: [1, 2, 3], trackStamp: 'S',
  cells: { label: [5, 6, 7], t: [1, 0, 0], x: [2, 4, 6], y: [1, 1, 1], z: [], track: [1, 1, -1] }, ...over })
const by: TrackChanges = { seq: 4, stamp: 'S', changes: [{ label: 5, before: 1, after: 0, source: '' }, { label: 7, before: 0, after: 2, source: '' }],
  cells: [{ label: 9, t: 2, track: 1, source: '', x: 10, y: 20, z: 0 }] }

describe('withTrackChanges', () => {
  it('moves the changed cells and adds the drawn ones, in µm, with a value of none', () => {
    const p = payload(), out = withTrackChanges(p, by, [0.5, 2, 1])
    expect(out.cells).toMatchObject({ label: [5, 6, 7, 9], t: [1, 0, 0, 2], x: [2, 4, 6, 5], y: [1, 1, 1, 40], track: [-1, 1, 2, 1] })
    expect([out.nCells, out.values]).toEqual([4, [1, 2, 3, null]])
    expect(p.cells.track).toEqual([1, 1, -1])
    expect(withTrackChanges(p, by, [0.5, 2, 1])).toBe(out)
    expect(withTrackChanges(p, by, [0.5, 2, 1], false).cells.label).toEqual([5, 6, 7])
  })
  it('coloured by track, the values follow; a population that gets its first tracked cell can draw it', () => {
    const p = payload({ colourBy: 'track_id', valueKind: 'track', values: [1, 1, null],
                        pops: [{ path: '/a', labels: [7], hasTracks: false }, { path: '/b', labels: [5], hasTracks: false }] as never })
    const out = withTrackChanges(p, by, [1, 1, 1])
    expect(out.values).toEqual([null, 1, 2, 1])
    expect(out.pops.map(x => x.hasTracks)).toEqual([true, false])
  })
  it('two populations tracked apart: a link across them is one ribbon of the first, a cell drawn into it as well', () => {
    const p = payload({ values: null, cells: { label: [1, 2, 3, 4], t: [0, 1, 2, 3], x: [0, 1, 2, 3], y: [0, 0, 0, 0], z: [], track: [1, 1, 2, 2], trackSource: ['A', 'A', 'B', 'B'] } })
    const linked = { ...by, changes: [3, 4].map(label => ({ label, before: 2, after: 1, source: 'A' })), cells: [{ label: 9, t: 4, track: 1, source: 'A', x: 4, y: 0, z: 0 }] }
    const out = withTrackChanges(p, linked, [1, 1, 1])
    expect([filterPayloadByTrackSource(out, 'A').cells.label, filterPayloadByTrackSource(out, 'B').cells.label]).toEqual([[1, 2, 3, 4, 9], []])
    expect(p.cells.trackSource).toEqual(['A', 'A', 'B', 'B'])
  })
  it('a population gets a ribbon only for tracks it may draw: its own, those of the whole segmentation, or unmarked', () => {
    // `_pop_has_authored_tracks`: cell 7, in population B alone, joins a track of each source in turn
    const p = payload({ pops: [{ path: '/B', uid: 'B', labels: [7], hasTracks: false }] as never })
    const row = (source: string) => withTrackChanges(p, { ...by, changes: [{ label: 7, before: 0, after: 1, source }] }, [1, 1, 1]).pops[0].hasTracks
    expect(['A', 'B', 'whole_seg', ''].map(row)).toEqual([false, true, true, true])
  })
  it('track ids picked elsewhere are of the table: they light the cells listed there, drawn as they are now', () => {
    const p = payload({ values: null, cells: { label: [1, 2, 3, 4], t: [0, 1, 2, 3], x: [0, 1, 2, 3], y: [0, 0, 0, 0], z: [], track: [1, 1, 2, 2], trackSource: ['A', 'A', 'A', 'A'] } })
    const moved = { ...by, changes: [{ label: 2, before: 1, after: 3, source: 'A' }, { label: 4, before: 2, after: 1, source: 'A' }], cells: [{ label: 9, t: 4, track: 1, source: 'A', x: 4, y: 0, z: 0 }] }
    const out = withTrackChanges(p, moved, [1, 1, 1])
    // as the window narrows them: by population and its source first, then to the ids
    const pop = filterPayloadByTrackSource(filterPayloadByLabels(out, new Set([1, 2, 3, 4, 9])), 'A')
    for (const x of [out, pop]) expect(filterPayloadByTracks(x, new Set([1])).cells).toMatchObject({ label: [1, 2], track: [1, 3] })
    expect(filterPayloadByTracks(p, new Set([1])).cells.label).toEqual([1, 2])
  })
  it('leaves other tracks than the edits were made on alone', () => {
    for (const p of [payload({ trackStamp: 'T' }), payload({ trackStamp: null }), payload({ trackStamp: undefined })]) expect(withTrackChanges(p, by, [1, 1, 1])).toBe(p)
    expect(withTrackChanges(payload(), { ...by, stamp: null }, [1, 1, 1]).cells.track).toEqual([1, 1, -1])
  })
})
it('a cell is found by its id, a track by its cells in time order, and the mask takes the track\'s colour', () => {
  const s = shownTracks('A', 4, payload())
  expect([trackOf(s, 5), trackOf(s, 7), trackOf(s, 99)]).toEqual([1, 0, 0])
  expect(s.byTrack.get(1)).toEqual([1, 0])
  expect(trackMaskLayer(s)).toMatchObject({ rest: '#9ca3af', payload: { cells: { label: [5, 6, 7] }, pops: [{ colour: trackIdHex(1), labels: [6, 5] }] } })
})
it('the past ends at this frame and the future starts from it', () => {
  const cells = [0, 1, 3].map(t => ({ label: t, t, x: t, y: 0, z: 0 }))
  expect(trackPaths(cells, 1)).toEqual({ past: 'M0 0L1 0', future: 'M1 0L3 0', pastDots: 'M0 0h0M1 0h0', futureDots: 'M3 0h0' })
  expect(trackPaths(cells, 5).future).toBe('')
})
it('a jump of the selected track is drawn while the track still makes that step', () => {
  // 3-4-0 µm over a missed frame; voxels of 1, 1, 2 µm
  const at = (x: number) => shownTracks('T', 0, payload({ cells: { label: [1, 2, 3], t: [0, 1, 3], x: [0, 0, x], y: [0, 0, 4], z: [0, 0, 0], track: [1, 1, 1] } }))!
  const path = (x: number, jumps: [number, number, number][]) => { const s = at(x); return jumpPath(s, 1, trackCells(s, 1, [1, 1, 2]), jumps) }
  expect(path(3, [[1, 3, 5]])).toBe('M0.5 0.5L3.5 4.5')
  expect(path(0, [[1, 3, 5]])).toBe('')                            // another cell in that frame now
  expect([path(3, [[2, 3, 5]]), path(3, [[1, 1, 5]]), path(3, [])]).toEqual(['', '', ''])
})
it('only the colour of a line is darkened', () => {
  const data = new Float32Array(SEG_STRIDE).fill(1), out = dimSegments({ data, firstAt: new Int32Array(1), endAt: new Int32Array(1), count: 1 }, 0.5)
  expect([...out.data]).toEqual([1, 1, 1, 1, 1, 1, 0.5, 0.5, 0.5, 1, 1])
  expect(data[6]).toBe(1)
})
it('a key means something here only without a modifier, and not where text is typed', () => {
  const key = (k: string, o: object = {}) => trackCommand({ key: k, ctrlKey: false, metaKey: false, shiftKey: false, altKey: false, target: null, ...o })
  expect([key('L'), key('b'), key('z', { ctrlKey: true }), key('Z', { metaKey: true, shiftKey: true })]).toEqual(
    [{ do: 'tool', tool: 'link' }, { do: 'break' }, { do: 'undo' }, { do: 'redo' }])
  expect([key('l', { ctrlKey: true }), key('l', { altKey: true }), key('l', { target: { tagName: 'INPUT', type: 'text' } }), key('Delete')]).toEqual([null, null, null, null])
})
it('names each mother a link takes away, and the daughters left beside theirs', () => {
  const none = { joined: 0, cut: 0 }
  expect([linkWarning(1, { mothers: none, daughters: [] }), linkWarning(1, { mothers: none }), linkWarning(1, { mothers: { joined: 4, cut: 0 } })]).toEqual(['', '', 'Track 4 loses a daughter'])
  expect(linkWarning(1, { mothers: none, daughters: [3] })).toBe('Track 1 stays beside its daughter 3')
  expect(linkWarning(1, { mothers: { joined: 4, cut: 0 }, daughters: [2, 3] })).toBe('Track 4 loses a daughter. Track 1 stays beside its daughters 2, 3')
})
it('what a cell put into a track leaves side by side', () => {
  expect([familyWarning(2, { daughters: [], mother: 0 }), familyWarning(2, { daughters: [], mother: 9 }), familyWarning(2, { daughters: [5, 6], mother: 9 })]).toEqual(
    ['', 'Track 9 stays beside its daughter 2', 'Track 2 stays beside its daughters 5, 6. Track 9 stays beside its daughter 2'])
})
it('the server says which task writes the edits', () => {
  expect([updateFun({ updateWith: 'tracking.update_tracks' }), updateFun({ updateWith: 'segment.update_measures' }), updateFun({})]).toEqual(
    ['tracking.update_tracks', 'segment.update_measures', 'segment.update_measures'])
})
it('a cell is on the plane its dot is drawn on', () => {
  const p = payload(); p.cells.z = [2.6 * 0.7, 3 * 0.7, 0]
  expect(trackCells(shownTracks('A', 1, p), 1, [1, 1, 0.7]).map(c => c.z)).toEqual([3, 2])       // floored, and 2.999… is 3
})
