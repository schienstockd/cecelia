// The image table's 'scale' sort compares pixel sizes in µm. An X stored in its own unit
// (`extraMeta.PhysicalSizeXUnit`) is read in that unit (1 nm = 1e-3 µm), not the shared one.
import { describe, it, expect } from 'vitest'
import { imageSortValue } from './imageTable'
import type { CciaImage } from '../stores/project'

const img = (x: number, own?: string): CciaImage => ({
  uid: 'a', name: 'a', status: 'done', physicalSizeX: x, physicalSizeY: 0.5, physicalSizeZ: 1,
  physicalSizeUnit: 'micrometer', timeIncrement: 30, timeIncrementUnit: 's',
  extraMeta: own ? { PhysicalSizeXUnit: own } : {},
})

describe('image table scale sort, per-axis X unit', () => {
  it('an X of 500 nm sorts as 0.5 µm', () => {
    expect(imageSortValue(img(500, 'nm'), 'scale')).toBeCloseTo(0.5)
    expect(imageSortValue(img(0.5), 'scale')).toBeCloseTo(0.5)
  })
})
