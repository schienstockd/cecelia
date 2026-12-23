// RESULT-REVIEW: result-e9e4b7f4
// An image with no recorded interval runs at 1 min/frame (`img_physical_sizes`). The read-back must
// say so beside a 15 s/frame image instead of passing it off as 15 s, and an old frames value is kept
// as stored rather than converted at either interval.
import { describe, it, expect } from 'vitest'
import type { ParamDef, TaskDef } from './types'
import { framesReadback } from './timeParams'
import { resolveInitialParams, flattenParams } from './paramValues'

describe('an image with no interval', () => {
  it('reads back at 1 min/frame, not its neighbour\'s interval', () => {
    expect(framesReadback({ timeAs: 'missed' }, 1, [{ timeIncrement: 15, timeIncrementUnit: 's' }, {}])
      .map(r => [r.secs, r.frames])).toEqual([[15, 3], [60, 0]])
  })
  it('leaves an old frames value as stored', () => {
    const def = { params: [{ key: 'maxGapMin', type: 'float', unit: 'min', default: 1, timeAs: 'missed',
                             framesKey: 'maxLost' } as ParamDef] } as unknown as TaskDef
    expect(flattenParams(def, resolveInitialParams(def, undefined, { maxLost: 3 })!).maxLost).toBe(3)
  })
})
