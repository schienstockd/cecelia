// RESULT-REVIEW: result-a9fdc76a
// A chain node saved before the change holds its old frame keys nested in the section
// (`{ adv: { timeThresh: 5, maxLost: 3 } }`). Editing `timeThreshMin` must drop the nested
// `timeThresh` so the new minutes run, keep the untouched `maxLost`, and before the edit the advisory
// must warn that the setting still runs as the stored frames.
import { describe, it, expect } from 'vitest'
import type { ParamDef } from './types'
import { withStoredValue, storedValueFor } from './paramValues'
import { timeFramesAdvisory } from './paramAdvisors'

const sec = { key: 'adv', type: 'section', params: [
  { key: 'timeThreshMin', type: 'float', unit: 'min', default: 1.25, timeAs: 'interval', framesKey: 'timeThresh' },
  { key: 'maxGapMin', type: 'float', unit: 'min', default: 1, timeAs: 'missed', framesKey: 'maxLost' },
] } as unknown as ParamDef
const node = { adv: { timeThresh: 5, maxLost: 3 } }

describe('a nested old frames key in a chain node', () => {
  it('an edit drops it from the section and keeps the sibling', () => {
    const before = storedValueFor(sec, node) as Record<string, unknown>
    const out = withStoredValue(sec, 'adv', { ...before, timeThreshMin: 2 }, node)
    expect(out.adv).toEqual({ maxLost: 3, timeThreshMin: 2 })
  })
  it('warns before the edit', () => {
    const a = timeFramesAdvisory(1.25, { key: 'timeThreshMin', unit: 'min', framesKey: 'timeThresh' },
                                 { images: [{ timeIncrement: 15, timeIncrementUnit: 's' }], values: node })
    expect(a).toMatchObject({ severity: 'warn', message: 'Runs as 5 frames, saved before minutes' })
  })
})
