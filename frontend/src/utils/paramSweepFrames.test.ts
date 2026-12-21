// RESULT-REVIEW: result-9021b4c3
// A sweep over a minutes setting must run each swept value: an old frames value saved under its
// `framesKey` would run ahead of every one (`time_param_frames`), giving identical outputs under
// different names. Each run's params drop it.
import { describe, it, expect } from 'vitest'
import type { TaskDef } from '../tasks/types'
import { expandSweep } from './paramSweep'

const def = {
  params: [
    { key: 'maxGapMin', type: 'float', unit: 'min', default: 1, timeAs: 'missed', framesKey: 'maxLost' },
    { key: 'valueName', type: 'string', default: 'tr' },
  ],
  sweep: { params: ['maxGapMin'], output: 'valueName' },
} as unknown as TaskDef

describe('sweeping a minutes setting', () => {
  it('drops the old frames value from every run', () => {
    const plan = expandSweep(def, { maxGapMin: 1, maxLost: 3, valueName: 'tr' },
                             { on: true, param: 'maxGapMin', values: '0.5, 2', names: '{name}_{v}' }, [])
    expect(plan.error).toBeUndefined()
    expect(plan.runs.map(r => [r.params.maxGapMin, r.params.maxLost])).toEqual([[0.5, undefined], [2, undefined]])
  })
})
