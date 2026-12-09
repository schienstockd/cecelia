// RESULT-REVIEW: result-da82377a — a row of missing values (pandas writes a NaN in a one-column CSV as
// an empty line) must stay a row in the Kept analysis preview, not vanish.
import { describe, it, expect } from 'vitest'
import { previewTable } from './keptAnalysis'

describe('previewTable keeps rows of missing values', () => {
  it('keeps an empty line in a one-column table as an empty row', () => {
    expect(previewTable('speed\n1.2\n\n3.4\n')).toEqual({ header: ['speed'], rows: [['1.2'], [''], ['3.4']], more: 0 })
  })
  it('keeps a row whose every cell is empty', () => {
    expect(previewTable('a,b\n1,2\n,\n3,4\n')).toEqual({ header: ['a', 'b'], rows: [['1', '2'], ['', ''], ['3', '4']], more: 0 })
  })
})
