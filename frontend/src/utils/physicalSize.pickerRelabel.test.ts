// RESULT-REVIEW: result-6a8fc817 — relabelling the shared unit (µm -> nm, to fix a mislabelled X/Y)
// must not move a Z stored in its own unit. The form seeds Z = 2000 nm as 2 (µm); sent bare with the
// new shared "nanometer", Z became 2 nm instead of 2000 nm.
import { describe, it, expect } from 'vitest'
import { axisEditFields, axisInSharedUnit, lengthUnitUm } from './physicalSize'

const img = { physicalSizeZ: 2000, physicalSizeUnit: 'micrometer', extraMeta: { PhysicalSizeZUnit: 'nm' } }

describe('a shared-unit relabel with Z left untouched', () => {
  it('sends Z with its own unit, so it stays 2 µm', () => {
    const fields: Record<string, unknown> = {
      ...axisEditFields(img, 'Z', axisInSharedUnit(img, 'Z').value),
      PhysicalSizeUnit: 'nanometer',
    }
    // the backend's reading: an axis's own unit wins, else the shared unit
    const unit = (fields.PhysicalSizeZUnit ?? fields.PhysicalSizeUnit) as string
    expect((fields.PhysicalSizeZ as number) * lengthUnitUm(unit)!).toBeCloseTo(2)
  })
})
