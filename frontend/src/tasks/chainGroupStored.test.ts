// RESULT-REVIEW: result-2a1b2e63
// A chain node's STORED µm value in a group entry is the user's, whatever it equals: editing the entry's
// model must keep `cellDiameter: 10` even when 10 is also the shown default at the editor's ×1 (a node
// saved before µm defaults scaled, or a value set on purpose). Only a value the node never stored —
// the form showed it from the scaled default — is left to the server again.
import { describe, it, expect } from 'vitest'
import { withoutEntryUmDefaults } from './paramValues'
import type { ParamDef } from './types'

const MODELS = {
  key: 'models', label: 'Models', type: 'group', repeatable: true,
  default: { 0: { model: 'cpsam', cellDiameter: 10 } },
  params: [
    { key: 'model', label: 'Model', type: 'select', default: 'cpsam' },
    { key: 'cellDiameter', label: 'Diameter (µm)', type: 'float', unit: 'um', min: 2, max: 60, step: 0.5, default: 10 },
  ],
} as unknown as ParamDef

describe('a stored chain group value survives an edit of its entry', () => {
  it('keeps a stored diameter equal to the shown default', () => {
    const stored = { 0: { model: 'cpsam_v2', cellDiameter: 10 } }
    const edited = { 0: { model: 'cyto3', cellDiameter: 10 } }
    expect(withoutEntryUmDefaults(MODELS, edited, 1, stored)).toEqual(edited)
    const sim = { 0: { model: 'cpsam_v2', cellDiameter: 1 } }        // set to 1 on purpose
    expect(withoutEntryUmDefaults(MODELS, { 0: { ...sim[0], model: 'cyto3' } }, 0.1, sim))
      .toEqual({ 0: { model: 'cyto3', cellDiameter: 1 } })
  })

})
