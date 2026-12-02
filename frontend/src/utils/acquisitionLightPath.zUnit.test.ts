// A Z stored in its own unit (`extraMeta.PhysicalSizeZUnit`) labels the stack and depth readouts in
// that unit, not the shared X/Y one — a 2000 nm step beside X/Y in µm is not "2000 µm".
import { describe, it, expect } from 'vitest'
import { lightPathStages, type LightPathImage } from './acquisitionLightPath'

const texts = (img: LightPathImage, key: string) => lightPathStages(img).find(s => s.key === key)!.items.map(i => i.text)

describe('light path Z unit', () => {
  const img: LightPathImage = { acquisition: {}, sizeZ: 3, physicalSizeX: 0.5, physicalSizeZ: 2000,
                                physicalSizeUnit: 'micrometer', extraMeta: { PhysicalSizeZUnit: 'nm' } }
  it('the stack step uses the Z unit', () => {
    expect(texts(img, 'stack')).toContain('3 planes × 2000 nm')
  })
  it('the depth uses the Z unit', () => {
    expect(texts(img, 'sample')).toContain('4000 nm deep · 3 planes')
  })
  it('X keeps the shared unit', () => {
    expect(texts(img, 'scanner')).toContain('pixel 0.5 µm')
  })
})
