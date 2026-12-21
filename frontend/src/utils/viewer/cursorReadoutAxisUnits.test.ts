// RESULT-REVIEW: result-d0fd4b9d
// An image with X in µm and Y in a unit with no known factor (OME `PhysicalSizeYUnit = furlong`):
// `voxelUm[1]` holds Y's stored number, so the y readout must carry Y's unit, and a ruler cannot add
// a dy in furlong to a dx in µm — it falls back to pixels.
import { describe, it, expect } from 'vitest'
import { fmtPosition, rulerLength } from './cursorReadout'

const mixed = {
  calibrated: { xy: true, z: false, t: false }, spaceUnit: 'µm', spaceUnitY: 'furlong',
  voxelUm: [0.5, 0.5, 1], nZ: 1, nT: 1,
}

describe('cursor readout and ruler on an image whose X and Y units differ', () => {
  it('names each coordinate in its own axis unit', () => {
    expect(fmtPosition({ x: 0, y: 99 }, 0, 0, mixed)).toBe('x 0.25 µm · y 49.8 furlong')
  })
  it('measures in pixels, never a µm/furlong sum', () => {
    expect(rulerLength([0, 0], [0, 100], mixed)).toEqual({ value: 100, unit: 'px' })
    expect(rulerLength([0, 0], [30, 40], mixed)).toEqual({ value: 50, unit: 'px' })
  })
  it('the same unit on both axes reads as before', () => {
    const same = { ...mixed, spaceUnitY: 'µm' }
    expect(fmtPosition({ x: 0, y: 99 }, 0, 0, same)).toBe('x 0.25 · y 49.8 µm')
    expect(rulerLength([0, 0], [0, 100], same)).toEqual({ value: 50, unit: 'µm' })
  })
})
