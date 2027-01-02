import { describe, expect, it } from 'vitest'
import type { TrackIssue } from '../../lib/trackCorrection'
import { flagTarget, flagText, flagTip, isJointOutline, lostText, movePlace, noPlace, stepPlace } from './trackFlags'

type Cell = [label: number, t: number]
const flag = (kind: TrackIssue['kind'], op: TrackIssue['op'], cells: Cell[], over: Partial<TrackIssue> = {}): TrackIssue =>
  ({ kind, op, trackIds: [], atT: 0, centroid: [], severity: 1, reason: 'ends', cells: cells.map(([label, t]) => ({ label, t })), ...over })
const join = (a: number, b: number, from: Cell, to: Cell, kind: TrackIssue['kind'] = 'gap') => flag(kind, { op: 'track.join', trackIds: [a, b] }, [from, to])
const jump = (id: number, t: number) => flag('jump', { op: 'track.split', trackId: id, atT: t }, [[id * 10 + t - 1, t - 1], [id * 10 + t, t]])
const A = join(1, 2, [12, 2], [24, 4]), B = jump(3, 5), C = jump(4, 2)

describe('what a flag opens', () => {
  it('gap and touch link the first track onto the second\'s first cell; a jump stands on the cell after it', () => {
    expect(flagTarget(A)).toEqual({ track: 1, cell: { label: 24, t: 4 }, tool: 'link' })
    expect(flagTarget(join(4, 5, [41, 1], [56, 6], 'touch'))).toEqual({ track: 4, cell: { label: 56, t: 6 }, tool: 'link' })
    expect(flagTarget(B)).toEqual({ track: 3, cell: { label: 35, t: 5 }, tool: 'select' })
  })
  it('a new cell is in no track; a short track opens where it begins', () => {
    expect(flagTarget(flag('new', { op: 'points.add', labels: [9] }, [[9, 3]]))).toEqual({ track: 0, cell: { label: 9, t: 3 }, tool: 'select' })
    expect(flagTarget(flag('short', { op: 'track.remove', trackIds: [6] }, [[60, 1], [61, 2]]))).toEqual({ track: 6, cell: { label: 60, t: 1 }, tool: 'select' })
  })
})

describe('the place in the list', () => {
  const at = (n: number) => { let p = noPlace([A, B, C]); for (let i = 0; i < n; i++) p = stepPlace(p, 1); return p }
  it('starts at the first, or the last going back, and goes round', () => {
    expect([at(1).current, at(3).current, at(4).current]).toEqual([A, C, A])
    expect(stepPlace(noPlace([A, B, C]), -1).current).toBe(C)
    expect(stepPlace(noPlace(), 1).current).toBeNull()
  })
  it('a fixed one is left behind: Next is the one after it, Previous the one before', () => {
    const p = movePlace(at(2), [A, C])
    expect(flagText(p)).toBe('Fixed. Go to the next one.')
    expect([stepPlace(p, 1).current, stepPlace(p, -1).current]).toEqual([C, A])
    // and still so when the list changes once more, or its order does
    expect(stepPlace(movePlace(p, [C, A]), 1).current).toBe(C)
    expect(stepPlace(movePlace(p, [A]), 1).current).toBe(A)
    expect(flagText(movePlace(p, []))).toBe('')
  })
  it('an undo brings it back', () => {
    const p = movePlace(movePlace(at(2), [A, C]), [A, B, C])
    expect([p.current, p.left]).toEqual([B, null])
  })
  it('stays on a break whose cell was redrawn, or whose gap got one cell shorter', () => {
    const drawn = join(1, 2, [77, 3], [24, 4]), renumbered = join(8, 9, [12, 2], [24, 4])
    for (const now of [drawn, renumbered]) expect(movePlace(at(1), [B, now, C])).toMatchObject({ current: now, at: 1, left: null })
  })
  it('two cells that changed places: after the first link the second is next', () => {
    const touch = join(4, 5, [41, 1], [56, 6], 'touch'), rest = join(3, 5, [35, 5], [56, 6], 'touch')
    const p = movePlace(stepPlace(noPlace([touch, B, C]), 1), [B, C, rest])
    expect([flagText(p), stepPlace(p, 1).current]).toEqual(['Fixed. Go to the next one.', rest])
  })
})

it('the tip names the strip\'s tools, not the timeline\'s', () => {
  const touch = join(4, 5, [41, 1], [56, 6], 'touch')
  expect(flagTip({ ...touch, advice: 'swap 3 and 5, then join 4 and 5' })).toBe('Click the cell it goes on with. If the cells changed places, link the other track too.')
  expect(flagTip({ ...touch, joint: [{ label: 32, t: 2 }, { label: 34, t: 4 }] })).toMatch(/link the other track too\. To split their outline, go to frame 4 and select it \(V\)\.$/)
  expect(flagTip({ ...touch, joint: [] })).not.toContain('split')
  for (const f of [A, B, flag('short', { op: 'track.remove', trackIds: [6] }, [[60, 1]])]) expect(flagTip({ ...f, advice: 'x' })).not.toMatch(/swap|join|split|^x$/i)
  expect(flagTip(flag('new', { op: 'points.add', labels: [9] }, [[9, 3]], { advice: 'Link it' }))).toBe('Start a track with it, or link a track to it')
})
it('two cells in one: opens on that cell, which can be split there', () => {
  const two = flag('merged', { op: 'points.remove', labels: [66] }, [[66, 6]], { trackIds: [6], advice: 'x' })
  expect(flagTarget(two)).toEqual({ track: 6, cell: { label: 66, t: 6 }, tool: 'select' })
  expect([flagText(stepPlace(noPlace([two]), 1)), flagTip(two)]).toEqual(['Track 6 may be two cells in one here', 'If so, press Split outline'])
  expect([{ label: 66, t: 6 }, { label: 65, t: 5 }, null].map(c => isJointOutline(two, c))).toEqual([true, false, false])
})
it('says what is wrong with which track', () => {
  const text = (f: TrackIssue) => flagText(stepPlace(noPlace([f]), 1))
  expect(text(A)).toBe('Track 1 ends, and track 2 starts close by')
  expect(text(flag('new', { op: 'points.add', labels: [9] }, [[9, 3]], { reason: 'new cell without a track' }))).toBe('This cell is in no track')
  const twice = flag('duplicate', { op: 'track.remove', trackIds: [6] }, [[60, 1], [65, 9]], { trackIds: [6, 2], advice: 'x' })
  expect([text(twice), flagTip(twice)]).toEqual(['Track 6 stays on track 2: one cell or two?', 'If it is one cell in pieces, remove this track'])
  expect(flagTarget(twice)).toEqual({ track: 6, cell: { label: 60, t: 1 }, tool: 'select' })
  expect(flagTip({ ...twice, lost: 3 })).toBe('If it is one cell in pieces, remove this track (loses 3 frames)')
  // a jump of the same track at the same frame is another flag
  const brk = (kind: TrackIssue['kind']) => flag(kind, { op: 'track.split', trackId: 6, atT: 5 }, [[63, 4], [64, 5]], { trackIds: [6, 2] })
  expect(movePlace(stepPlace(noPlace([brk('duplicate')]), 1), [brk('jump')]).left).toBe('fixed')
  // the two come together at 4, long after the track's first cell
  expect(flagTarget({ ...twice, cells: [...twice.cells!, { label: 62, t: 4 }] }).cell).toEqual({ label: 62, t: 4 })
  const over = flag('duplicate', { op: 'track.split', trackId: 6, atT: 5 }, [[63, 4], [64, 5]], { trackIds: [6, 2] })
  expect([text(over), flagTip(over), flagTarget(over)]).toEqual(['Track 6 takes over from track 2: one cell or two?',
    'If one, press B, then link track 2 to it', { track: 6, cell: { label: 64, t: 5 }, tool: 'select' }])
  expect(text({ ...A, outlineFixed: true })).toBe('Track 1 ends, and track 2 starts close by. The outlines are right')
  expect([lostText(1), lostText(3)]).toEqual(['1 track flag will be lost. Check it under Tracks first, or update anyway.',
                                             '3 track flags will be lost. Check them under Tracks first, or update anyway.'])
})
