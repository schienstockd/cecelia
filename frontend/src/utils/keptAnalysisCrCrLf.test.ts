// RESULT-REVIEW: result-56581269 — a kept-run table written by csv.writer through a text-mode file on
// Windows ends each row with `\r\r\n`; that is one line end, not a row of missing values after each row.
import { describe, it, expect } from 'vitest'
import { previewTable } from './keptAnalysis'

describe('previewTable reads \\r\\r\\n as one line end', () => {
  it('adds no empty rows', () => {
    expect(previewTable('speed,n\r\r\n1.2,3\r\r\n4.5,6\r\r\n')).toEqual({ header: ['speed', 'n'], rows: [['1.2', '3'], ['4.5', '6']], more: 0 })
  })
  it('still keeps a real row of missing values', () => {
    expect(previewTable('speed\r\r\n1.2\r\r\n\r\r\n3.4\r\r\n')).toEqual({ header: ['speed'], rows: [['1.2'], [''], ['3.4']], more: 0 })
  })
})
