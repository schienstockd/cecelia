// RESULT-REVIEW: result-186bf5f3
// Two pooled populations of one segmentation can split a track's frames between two lanes. The
// shared-frames check has to look at all of them, or two tracks that coexist read as joinable.
import { describe, expect, it } from 'vitest'
import { buildLanes, selectedLanes, trackOverlaps } from './trackScheme'

const path = (from: number, to: number) => {
  const t = Array.from({ length: to - from + 1 }, (_, i) => from + i)
  return { t, x: t, y: t, label: t }
}
const sources = ['moving', 'arrested'].map(label => ({ label, imageUid: 'u1', valueName: 'B' }))
const overlapsOf = (paths: Record<string, ReturnType<typeof path>>, ids: string[]) =>
  trackOverlaps(buildLanes(paths), new Set(selectedLanes(Object.keys(paths), sources, 'u1', () => ids)), sources)

describe('shared frames on a pooled timeline', () => {
  it('finds the overlap in a lane of the track that is not its first', () => {
    const o = overlapsOf({ 'moving:2': path(0, 4), 'arrested:2': path(5, 9), 'arrested:3': path(5, 9) }, ['2', '3'])
    expect(o).toEqual([{ a: 'arrested:2', b: 'arrested:3', spans: [{ t0: 5, t1: 9 }] }])
  })
  it('two lanes of one track are not an overlap', () => {
    expect(overlapsOf({ 'moving:2': path(0, 9), 'arrested:2': path(0, 9) }, ['2'])).toEqual([])
  })
  it('the same id in two segmentations is two tracks', () => {
    const two = ['A', 'B'].map(v => ({ label: v, imageUid: 'u1', valueName: v }))
    const lanes = buildLanes({ 'A:2': path(0, 4), 'B:2': path(3, 9) })
    expect(trackOverlaps(lanes, new Set(['A:2', 'B:2']), two).map(o => o.spans)).toEqual([[{ t0: 3, t1: 4 }]])
  })
})
