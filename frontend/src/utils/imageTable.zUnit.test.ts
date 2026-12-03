// The image table CSV states Z in the shared `Pixel unit` column beside it. A Z stored in its own unit
// (`extraMeta.PhysicalSizeZUnit`) is converted into it (1 nm = 1e-3 µm), or — when its unit can't be
// converted — keeps that unit in the cell instead of a bare number a reader takes in the shared unit.
import { describe, it, expect } from 'vitest'
import { imageTableCsvRows } from './imageTable'
import type { CciaImage } from '../stores/project'

const img = (z: number, own?: string): CciaImage => ({
  uid: 'a', name: 'a', status: 'done', physicalSizeX: 0.5, physicalSizeY: 0.5, physicalSizeZ: z,
  physicalSizeUnit: 'micrometer', extraMeta: own ? { PhysicalSizeZUnit: own } : {},
})

describe('image table CSV Z unit', () => {
  it('a Z in nm is exported in the shared µm', () => {
    const [row] = imageTableCsvRows([img(2000, 'nm')], [])
    expect(row['Pixel size Z']).toBeCloseTo(2)
    expect(row['Pixel unit']).toBe('micrometer')
  })
  it('a Z in an unconvertible unit names its unit', () => {
    expect(imageTableCsvRows([img(20000, 'angstrom')], [])[0]['Pixel size Z']).toBe('20000 angstrom')
  })
  it('a Z in the shared unit is unchanged', () => {
    expect(imageTableCsvRows([img(2)], [])[0]['Pixel size Z']).toBe(2)
  })
})
