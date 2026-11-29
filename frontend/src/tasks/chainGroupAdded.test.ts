// RESULT-REVIEW: result-4eacd71e
// Adding or duplicating a group entry in a chain node must not pin the editor's µm scale on the new
// entry: its diameter, still the shown default, is left to the server like entry 0's, so both passes
// run at the image's own scale.
import { describe, it, expect } from 'vitest'
import { withoutEntryUmDefaults, newEntryDefaults, scaledParamDefault } from './paramValues'
import type { ParamDef, ParamValues } from './types'

const MODELS = {
  key: 'models', label: 'Models', type: 'group', repeatable: true,
  default: { 0: { model: 'cpsam', cellDiameter: 10 } },
  params: [
    { key: 'model', label: 'Model', type: 'select', default: 'cpsam' },
    { key: 'cellDiameter', label: 'Diameter (µm)', type: 'float', unit: 'um', min: 2, max: 60, step: 0.5, default: 10 },
  ],
} as unknown as ParamDef

describe('an added or duplicated chain group entry follows the image', () => {
  it('drops the new entry\'s shown diameter', () => {
    const shown0 = (scaledParamDefault(MODELS, 0.1) as Record<string, ParamValues>)['0']
    const added = { 0: { model: 'cpsam' }, 1: newEntryDefaults(MODELS, 1, shown0, 0.1) }
    expect(withoutEntryUmDefaults(MODELS, added, 0.1, undefined)).toEqual({ 0: { model: 'cpsam' }, 1: { model: 'cpsam' } })
    const dup = { 0: { model: 'cpsam' }, 1: { ...shown0 } }
    expect(withoutEntryUmDefaults(MODELS, dup, 0.1, { 0: { model: 'cpsam' } })).toEqual({ 0: { model: 'cpsam' }, 1: { model: 'cpsam' } })
  })
})
