// RESULT-REVIEW: result-850dbf3c — a row of missing values at the END of a kept-run table (pandas writes
// a trailing NaN as an empty line before the final newline) must stay a row, as it does mid-table.
import { describe, it, expect } from 'vitest'
import { previewTable } from './keptAnalysis'

describe('previewTable keeps a last row of missing values', () => {
  it('one column', () => {
    expect(previewTable('speed\n1.2\n\n')).toEqual({ header: ['speed'], rows: [['1.2'], ['']], more: 0 })
  })
  it('two columns', () => {
    expect(previewTable('a,b\n1,2\n,\n')).toEqual({ header: ['a', 'b'], rows: [['1', '2'], ['', '']], more: 0 })
  })
  it('the final newline alone is no row', () => {
    expect(previewTable('speed\n1.2\n')).toEqual({ header: ['speed'], rows: [['1.2']], more: 0 })
  })
})
