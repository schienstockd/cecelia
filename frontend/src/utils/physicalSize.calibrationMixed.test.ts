// The calibration dialog's "other selected images have a different X / Δt" highlight compares in µm / s:
// 1 nm = 1e-3 µm and 1 ms = 1e-3 s by definition, so 40 nm and 0.04 µm are one pixel size.
import { describe, expect, it } from 'vitest'
import { calibrationMixed, comparableCalibration } from './physicalSize'

const um = (x: number) => ({ physicalSizeX: x, physicalSizeUnit: 'µm' })
const nm = (x: number) => ({ physicalSizeX: x, physicalSizeUnit: 'nm' })

describe('calibrationMixed', () => {
  it('reads 40 nm and 0.04 µm as the same pixel size', () => {
    expect(calibrationMixed([nm(40), um(0.04)], 'physicalSizeX')).toBe(false)
    expect(calibrationMixed([um(0.04), { physicalSizeX: 0.04, physicalSizeUnit: 'micrometer' }], 'physicalSizeX')).toBe(false)
  })
  it('reads 0.6 nm and 0.6 µm as different', () => {
    expect(calibrationMixed([nm(0.6), um(0.6)], 'physicalSizeX')).toBe(true)
  })
  it('uses an axis own unit', () => {
    const zOwn = { physicalSizeZ: 2000, physicalSizeUnit: 'µm', extraMeta: { PhysicalSizeZUnit: 'nm' } }
    expect(calibrationMixed([zOwn, { physicalSizeZ: 2, physicalSizeUnit: 'µm' }], 'physicalSizeZ')).toBe(false)
  })
  it('reads 30000 ms and 30 s as the same interval', () => {
    const t = (v: number, u: string) => ({ timeIncrement: v, timeIncrementUnit: u })
    expect(calibrationMixed([t(30000, 'ms'), t(30, 's')], 'timeIncrement')).toBe(false)
    expect(calibrationMixed([t(30, 'ms'), t(30, 's')], 'timeIncrement')).toBe(true)
  })
  it('keeps rounding noise equal and a real difference mixed', () => {
    expect(calibrationMixed([um(0.5964274525755702), um(0.5960001239680258)], 'physicalSizeX')).toBe(false)
    expect(calibrationMixed([um(3.0), um(0.6)], 'physicalSizeX')).toBe(true)
  })
  it('compares an unknown unit by name, never as µm', () => {
    const furlong = { physicalSizeX: 0.04, physicalSizeUnit: 'furlong' }
    expect(comparableCalibration(furlong, 'physicalSizeX')).toEqual({ value: 0.04, unit: 'furlong' })
    expect(calibrationMixed([furlong, um(0.04)], 'physicalSizeX')).toBe(true)
  })
  it('a missing value differs from a set one', () => {
    expect(calibrationMixed([um(0.5), undefined], 'physicalSizeX')).toBe(true)
    expect(calibrationMixed([{}, {}], 'physicalSizeX')).toBe(false)
  })
})
