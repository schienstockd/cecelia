// RESULT-REVIEW: result-1cb170dd
// The preview and the run segment the passes `modelsOrder` lists (Julia `_apply_group_order`), so the
// comparison must name, and offer models against, those passes only.
import { describe, expect, it } from 'vitest'
import { compareOptions, formModels } from './modelCompare'
import type { TaskDef } from '../tasks/types'

const def = { params: [{ key: 'models', type: 'group', params: [{ key: 'model', type: 'select', options: [
  { value: 'cpsam_v2', label: 'v2', backend: 'v4' }, { value: 'cpsam', label: 'v1', backend: 'v4' },
  { value: 'cyto3', label: 'cyto3', backend: 'v3' }] }] }] } as unknown as TaskDef
const form = (a: string, b: string, modelsOrder?: string[]) =>
  ({ models: { '0': { model: a, matchAs: 'base' }, '1': { model: b, matchAs: 'base' } }, ...(modelsOrder ? { modelsOrder } : {}) })

describe('a pass switched off in the order chips', () => {
  it('is not named as the form\'s model', () => {
    expect(formModels(form('cpsam_v2', 'cpsam', ['1']))).toEqual(['cpsam'])
    expect(formModels(form('cpsam_v2', 'cpsam', ['1', '0']))).toEqual(['cpsam', 'cpsam_v2'])
    expect(formModels(form('cpsam_v2', 'cpsam', []))).toEqual([])
  })
  it('does not decide what is offered', () => {
    expect(compareOptions(def, form('cpsam_v2', 'cpsam', ['1'])).map(o => o.value)).toEqual(['cpsam_v2'])
    expect(compareOptions(def, form('cyto3', 'cpsam', ['1'])).map(o => o.value)).toEqual(['cpsam_v2'])
  })
})
