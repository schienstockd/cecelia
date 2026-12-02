// RESULT-REVIEW: result-8650de4b
// The image-table CSV export: a Y (or X) pixel size stored in its own unit must not read as being in
// the shared `Pixel unit` — 500 nm exported under `micrometer` is a 1000× error in the spreadsheet.
import { describe, it, expect } from 'vitest'
import { imageTableCsvRows } from './imageTable'
import type { CciaImage } from '../stores/project'

const img = (o: Partial<CciaImage>): CciaImage => ({ uid: 'u', name: 'n', status: 'done', ...o } as CciaImage)

describe('image table CSV — per-axis XY units', () => {
  it('exports each axis with its own unit when it has one', () => {
    const [row] = imageTableCsvRows([img({ physicalSizeX: 0.5, physicalSizeY: 500, physicalSizeUnit: 'micrometer',
                                            extraMeta: { PhysicalSizeYUnit: 'nm' } })], [])
    expect(row).toMatchObject({ 'Pixel size X': 0.5, 'Pixel unit X': 'micrometer',
                                'Pixel size Y': 500, 'Pixel unit Y': 'nm' })
  })

  it('an X in its own unit gets it too; a missing size gets no unit', () => {
    const [row] = imageTableCsvRows([img({ physicalSizeX: 331, physicalSizeUnit: 'micrometer',
                                            extraMeta: { PhysicalSizeXUnit: 'nm' } })], [])
    expect(row).toMatchObject({ 'Pixel unit X': 'nm', 'Pixel unit Y': '' })
  })
})
