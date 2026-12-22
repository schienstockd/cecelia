// RESULT-REVIEW: result-85b59832
// RESULT-REVIEW: result-c5eb363b
// An old frames value runs rounded (half to even) and capped but never floored (`time_param_frames`).
// The form never turns it into minutes, so 0, 2.5 and 12 reach the run exactly as saved and Julia
// applies its own rule — no form-side rounding or floor to disagree with it.
import { describe, it, expect } from 'vitest'
import type { ParamDef, TaskDef } from './types'
import { resolveInitialParams, flattenParams } from './paramValues'

const def = { params: [
  { key: 'maxGapMin', label: 'Max gap (min)', type: 'float', unit: 'min', default: 1, timeAs: 'missed',
    minFrames: 1, maxFrames: 10, framesKey: 'maxLost' } as ParamDef,
] } as unknown as TaskDef

describe('old frames reach the run as saved', () => {
  for (const v of [0, 2.5, 12]) {
    it(`maxLost ${v}`, () => {
      expect(flattenParams(def, resolveInitialParams(def, undefined, { maxLost: v })!).maxLost).toBe(v)
    })
  }
})
