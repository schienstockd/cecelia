// RESULT-REVIEW: result-fb1e538e
// A chain node stored flat (as a run record is) with two minutes children of one section, each beside
// its old frames key: editing one child drops only that child's old key — the untouched sibling still
// runs its stored frames.
import { describe, it, expect } from 'vitest'
import type { ParamDef } from './types'
import { withStoredValue, storedValueFor } from './paramValues'

const sec = { key: 'adv', type: 'section', params: [
  { key: 'timeThreshMin', type: 'float', unit: 'min', default: 1.25, timeAs: 'interval', framesKey: 'timeThresh' },
  { key: 'maxGapMin', type: 'float', unit: 'min', default: 1, timeAs: 'missed', framesKey: 'maxLost' },
] } as unknown as ParamDef

describe('a flat-stored section edit', () => {
  it('keeps the untouched sibling\'s old frames', () => {
    const saved = { timeThreshMin: 1, timeThresh: 5, maxGapMin: 1, maxLost: 3 }
    const before = storedValueFor(sec, saved) as Record<string, unknown>
    const out = withStoredValue(sec, 'adv', { ...before, timeThreshMin: 2 }, saved)
    expect(out.maxLost).toBe(3)
    expect(out.timeThresh).toBeUndefined()
  })
})
