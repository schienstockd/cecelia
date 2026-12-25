// RESULT-REVIEW: result-533cb80d
// `img_physical_sizes` reads a 0 interval as 0 (every duration is 0 frames) and an unknown unit as
// seconds; the read-back must show the frames the run measures, not a 1 min/frame guess.
import { describe, it, expect } from 'vitest'
import { framesReadback } from './timeParams'

describe('an odd recorded interval', () => {
  it('0 reads back as 0 frames', () => {
    expect(framesReadback({ timeAs: 'interval' }, 5, [{ timeIncrement: 0, timeIncrementUnit: 's' }])
      .map(r => [r.secs, r.frames])).toEqual([[0, 0]])
  })
  it('an unknown unit reads as seconds', () => {
    expect(framesReadback({ timeAs: 'interval' }, 5, [{ timeIncrement: 15, timeIncrementUnit: 'frame' }])
      .map(r => [r.secs, r.frames])).toEqual([[15, 20]])
  })
})
