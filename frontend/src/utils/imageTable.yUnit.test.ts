// RESULT-REVIEW: result-bfa2eb10 — the image table CSV states every pixel-size column in the shared
// `Pixel unit`. A Y stored in its own unconvertible unit (5000 angstrom = 0.5 µm) was exported as a bare
// 5000 beside `micrometer`, i.e. read as 5000 µm. X and Y get Z's handling: converted, or the unit named.
import { describe, it, expect } from 'vitest'
import { imageTableCsvRows } from './imageTable'
import type { CciaImage } from '../stores/project'

const base: CciaImage = { uid: 'a', name: 'a', status: 'done', physicalSizeX: 0.5, physicalSizeY: 5000,
                          physicalSizeUnit: 'micrometer', extraMeta: { PhysicalSizeYUnit: 'angstrom' } }

describe('image table CSV X/Y unit', () => {
  it('a Y in an unconvertible unit names its unit', () => {
    expect(imageTableCsvRows([base], [])[0]['Pixel size Y']).toBe('5000 angstrom')
  })
  it('a Y in nm is converted into the shared µm', () => {
    const img = { ...base, physicalSizeY: 500, extraMeta: { PhysicalSizeYUnit: 'nm' } }
    expect(imageTableCsvRows([img], [])[0]['Pixel size Y']).toBeCloseTo(0.5)
  })
  it('an X in the shared unit is unchanged', () => {
    expect(imageTableCsvRows([base], [])[0]['Pixel size X']).toBe(0.5)
  })
})
