// RESULT-REVIEW: result-38dc11e1
// "Use this model" changes the passes the comparison ran. A pass switched off in the order chips was not
// one of them, so it keeps the model the user gave it.
import { describe, expect, it } from 'vitest'
import { withModel } from './modelCompare'

describe('using a compared model', () => {
  it('leaves a switched-off pass alone', () => {
    const p = { models: { '0': { model: 'cpsam_v2', matchAs: 'base' }, '1': { model: 'mine', matchAs: 'base' } }, modelsOrder: ['0'] }
    expect(Object.values(withModel(p, 'cpsam').models).map(m => (m as { model: string }).model)).toEqual(['cpsam', 'mine'])
  })
})
