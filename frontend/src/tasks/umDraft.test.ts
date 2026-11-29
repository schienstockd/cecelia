// RESULT-REVIEW: result-c6d5e1ef
// A draft written while the form held SIM-scaled µm defaults must not freeze them: restored later for
// a 2P selection under the same draft key, an untouched µm param starts at the 2P default again, while
// an edited one keeps the edit. The draft is `draftValues` of the form, as TaskRunner saves it.
import { describe, it, expect } from 'vitest'
import { buildParamValues, resolveInitialParams, draftValues, type UmDefaulted } from './paramValues'
import type { TaskDef, ParamValues } from './types'

const SEG: TaskDef = {
  task: 's', fun_name: 'segment.cellpose', label: 'S',
  params: [
    { key: 'normalise', label: 'Normalise', type: 'float', min: 90, max: 100, default: 99.9 },
    { key: 'labelModifications', label: 'Mods', type: 'section', params: [
      { key: 'labelSmoothing', label: 'Smoothing (µm)', type: 'float', unit: 'um', min: 0, max: 3, step: 0.1, default: 0.5 },
    ] },
    { key: 'models', label: 'Models', type: 'group', repeatable: true, default: { 0: { cellDiameter: 10 } },
      params: [{ key: 'cellDiameter', label: 'Diameter (µm)', type: 'float', unit: 'um', min: 2, max: 60, step: 0.5, default: 10 }] },
  ],
} as unknown as TaskDef

describe('a draft does not freeze scaled µm defaults', () => {
  it('restores the untouched ones at the new scale and keeps edits', () => {
    const filled: UmDefaulted = new Map()
    const sim = buildParamValues(SEG, {}, 0.1, filled)                  // SIM selection: diameter 1
    expect((sim.models as Record<string, ParamValues>)['0'].cellDiameter).toBe(1)
    sim.normalise = 99                                                   // the user edits something else
    const draft = draftValues(SEG, sim, filled)
    const twoP = resolveInitialParams(SEG, draft, null, 1, new Map())!   // later, 2P images
    expect((twoP.models as Record<string, ParamValues>)['0'].cellDiameter).toBe(10)
    expect((twoP.labelModifications as ParamValues).labelSmoothing).toBe(0.5)
    expect(twoP.normalise).toBe(99)
    // an edited µm value is the user's and stays
    ;(sim.labelModifications as ParamValues).labelSmoothing = 0.2
    const kept = resolveInitialParams(SEG, draftValues(SEG, sim, filled), null, 1, new Map())!
    expect((kept.labelModifications as ParamValues).labelSmoothing).toBe(0.2)
  })
})
