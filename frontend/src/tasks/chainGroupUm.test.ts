// RESULT-REVIEW: result-91916486
// A chain node stores no image-dependent default; its form shows the µm values scaled to the editor's
// run images. Editing a non-µm field of a group entry writes the whole entry back, so the shown,
// untouched µm values must be left out again (`withoutEntryUmDefaults`) — else the editor's factor
// (×0.1 from a SIM image) is pinned on every image the chain runs on, a 2P one included.
import { describe, it, expect } from 'vitest'
import { scaledParamDefault, withoutEntryUmDefaults, topLevelDefaults } from './paramValues'
import type { ParamDef, ParamValues, TaskDef } from './types'

const MODELS = {
  key: 'models', label: 'Models', type: 'group', repeatable: true,
  default: { 0: { model: 'cpsam', cellDiameter: 10 } },
  params: [
    { key: 'model', label: 'Model', type: 'select', default: 'cpsam' },
    { key: 'cellDiameter', label: 'Diameter (µm)', type: 'float', unit: 'um', min: 2, max: 60, step: 0.5, default: 10 },
  ],
} as unknown as ParamDef

describe('a chain group edit does not pin the editor scale', () => {
  it('drops the shown µm default, keeps the edit and a µm value the user changed', () => {
    expect(topLevelDefaults({ params: [MODELS] } as unknown as TaskDef)).toEqual({})
    const shown = scaledParamDefault(MODELS, 0.1) as Record<string, ParamValues>
    expect(shown['0'].cellDiameter).toBe(1)
    const edited = { 0: { ...shown['0'], model: 'cyto3' } }           // the user changes the model
    expect(withoutEntryUmDefaults(MODELS, edited, 0.1, undefined)).toEqual({ 0: { model: 'cyto3' } })
    const typed = { 0: { model: 'cyto3', cellDiameter: 1.5 } }          // the user typed a diameter
    expect(withoutEntryUmDefaults(MODELS, typed, 0.1, undefined)).toEqual(typed)
  })
})
