// RESULT-REVIEW: result-69c49137
// The Physical size dialog's Apply: Z came in with a unit that has no µm factor (`PhysicalSizeZUnit:
// 'pixel'`), the user types Z = 2 with the shared select on µm. The value is in µm — it must be sent
// without the old override (the backend then drops it), never as 2 pixel.
import { describe, it, expect } from 'vitest'
import { withAxisUnitFields, extraMetaAfterCalibrationEdit } from './physicalSize'

const img = { physicalSizeX: 0.5, physicalSizeZ: 7, physicalSizeUnit: 'micrometer',
              extraMeta: { PhysicalSizeZUnit: 'pixel' } }

describe('Apply with an own-unit axis', () => {
  it('a typed Z is in the shared unit: sent without the override, which the store then drops', () => {
    const sent = withAxisUnitFields({ PhysicalSizeZ: 2, PhysicalSizeUnit: 'micrometer' }, img, true)
    expect(sent).toEqual({ PhysicalSizeZ: 2, PhysicalSizeUnit: 'micrometer' })
    expect(extraMetaAfterCalibrationEdit(img.extraMeta, sent)).toEqual({})
  })

  it('an untouched (seeded) Z is still in its own unit and keeps it', () => {
    expect(withAxisUnitFields({ PhysicalSizeZ: 7, PhysicalSizeUnit: 'micrometer' }, img, true))
      .toEqual({ PhysicalSizeZ: 7, PhysicalSizeUnit: 'micrometer', PhysicalSizeZUnit: 'pixel' })
  })

  it('a copy of a reference (Copy / Fill flagged) carries its stored unit as is', () => {
    expect(withAxisUnitFields({ PhysicalSizeZ: 7 }, img)).toEqual({ PhysicalSizeZ: 7, PhysicalSizeZUnit: 'pixel' })
  })
})
