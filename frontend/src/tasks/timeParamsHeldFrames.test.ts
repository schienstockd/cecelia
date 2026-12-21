// RESULT-REVIEW: result-4eacd71e
// A value saved in frames before its setting was in minutes must survive into the form and the run
// payload as stored — Julia's `time_param_frames` runs it ahead of the minutes value — and the advisory
// must warn, on images at different intervals as on one.
import { describe, it, expect } from 'vitest'
import type { ParamDef, TaskDef } from './types'
import { resolveInitialParams, flattenParams } from './paramValues'
import { timeFramesAdvisory } from './paramAdvisors'

const def = { params: [
  { key: 'maxGapMin', label: 'Max gap (min)', type: 'float', unit: 'min', default: 1, timeAs: 'missed',
    minFrames: 1, maxFrames: 10, framesKey: 'maxLost' } as ParamDef,
] } as unknown as TaskDef
const images = [{ timeIncrement: 15, timeIncrementUnit: 's' }, { timeIncrement: 2, timeIncrementUnit: 'min' }]

describe('an old frames value on mixed intervals', () => {
  it('runs as stored and warns', () => {
    const form = resolveInitialParams(def, undefined, { maxLost: 3 })!
    expect(flattenParams(def, form).maxLost).toBe(3)
    const a = timeFramesAdvisory(form.maxGapMin, { key: 'maxGapMin', unit: 'min', framesKey: 'maxLost' },
                                 { images, values: form })
    expect(a?.severity).toBe('warn')
  })
})
