import { describe, it, expect } from 'vitest'
import { shortUnit, shortTimeUnit, fmtNum, formatPhysicalSize, formatTimeIncrement, calibratedPixelSizesUm } from './physicalSize'

describe('shortUnit', () => {
  it('collapses OME micron variants to µm', () => {
    // OME sometimes spells it out; the cell/modal calibration line needs a symbol that fits
    for (const u of ['micrometer', 'micrometre', 'micron', 'microns', 'MICROMETER', 'Microns']) {
      expect(shortUnit(u)).toBe('µm')
    }
  })

  it('keeps any other unit verbatim — never silently mislabels an nm image', () => {
    expect(shortUnit('nm')).toBe('nm')
    expect(shortUnit('mm')).toBe('mm')
    expect(shortUnit('px')).toBe('px')
  })

  it('defaults to µm when the unit is null/undefined/empty', () => {
    expect(shortUnit(null)).toBe('µm')
    expect(shortUnit(undefined)).toBe('µm')
    expect(shortUnit('')).toBe('µm')
  })
})

describe('fmtNum', () => {
  it('caps at 3 decimals AND strips trailing zeros', () => {
    // the whole reason this exists — the modal was printing 0.3459441507762987
    expect(fmtNum(0.3459441507762987)).toBe('0.346')
    expect(fmtNum(0.9965434999999999)).toBe('0.997')
  })

  it('reads a round number as itself, not as 1.000', () => {
    expect(fmtNum(1)).toBe('1')
    expect(fmtNum(2.5)).toBe('2.5')
    expect(fmtNum(0)).toBe('0')
  })
})

describe('formatPhysicalSize', () => {
  it('composes trimmed number + short unit', () => {
    expect(formatPhysicalSize(0.3459441507762987, 'micrometer')).toBe('0.346 µm')
    expect(formatPhysicalSize(500, 'nm')).toBe('500 nm')
  })

  it('returns the em-dash fallback for a null/undefined value', () => {
    // an image with no Z depth reports null there; the modal shows `—` not `null µm`
    expect(formatPhysicalSize(null, 'micrometer')).toBe('—')
    expect(formatPhysicalSize(undefined, 'nm')).toBe('—')
  })

  it('accepts a custom fallback (e.g. the tooltip using `?`)', () => {
    expect(formatPhysicalSize(null, 'micrometer', '?')).toBe('?')
  })
})

describe('shortTimeUnit', () => {
  it('collapses OME long forms to symbols', () => {
    expect(shortTimeUnit('second')).toBe('s')
    expect(shortTimeUnit('Seconds')).toBe('s')
    expect(shortTimeUnit('SEC')).toBe('s')
    expect(shortTimeUnit('millisecond')).toBe('ms')
    expect(shortTimeUnit('minute')).toBe('min')
    expect(shortTimeUnit('hour')).toBe('h')
  })

  it('defaults to s when the unit is null/undefined/empty', () => {
    expect(shortTimeUnit(null)).toBe('s')
    expect(shortTimeUnit(undefined)).toBe('s')
    expect(shortTimeUnit('')).toBe('s')
  })

  it('keeps unrecognised units verbatim', () => {
    expect(shortTimeUnit('frame')).toBe('frame')
  })
})

describe('formatTimeIncrement', () => {
  it('produces "<n> <shortTimeUnit>" — the readout the ImageTable cell was missing the space in', () => {
    expect(formatTimeIncrement(30.26, 'second')).toBe('30.26 s')
    expect(formatTimeIncrement(500, 'millisecond')).toBe('500 ms')
    expect(formatTimeIncrement(30, null)).toBe('30 s')
  })

  it('falls back for null/undefined', () => {
    expect(formatTimeIncrement(null, 'second')).toBe('—')
    expect(formatTimeIncrement(undefined, 'second')).toBe('—')
  })
})

describe('pixelSizeUm', () => {
  it('converts the stored unit to µm', async () => {
    const { pixelSizeUm } = await import('./physicalSize')
    expect(pixelSizeUm(0.5, 'micrometer')).toBe(0.5)
    expect(pixelSizeUm(0.5, null)).toBe(0.5)
    expect(pixelSizeUm(500, 'nm')).toBeCloseTo(0.5)
    expect(pixelSizeUm(0.0005, 'millimeter')).toBeCloseTo(0.5)
    expect(pixelSizeUm(null, 'nm')).toBeNull()
  })
})

describe('calibratedPixelSizesUm', () => {
  it('converts each image to µm/px and skips the uncalibrated', () => {
    // 41 nm = 0.041 µm; null, 0 and a missing size carry no calibration
    expect(calibratedPixelSizesUm([
      { physicalSizeX: 0.5, physicalSizeUnit: 'micrometer' },
      { physicalSizeX: 41, physicalSizeUnit: 'nm' },
      { physicalSizeX: null, physicalSizeUnit: 'micrometer' },
      { physicalSizeX: 0, physicalSizeUnit: 'micrometer' },
    ])).toEqual([0.5, 0.041])
    expect(calibratedPixelSizesUm(undefined)).toEqual([])
  })
})

describe('axisLengthUnit', () => {
  it('a non-blank per-axis unit wins over the shared one; blank or absent falls back', async () => {
    const { axisLengthUnit } = await import('./physicalSize')
    const img = { physicalSizeUnit: 'nm', extraMeta: { PhysicalSizeYUnit: 'micrometer', PhysicalSizeZUnit: '  ' } }
    expect(axisLengthUnit(img, 'X')).toBe('nm')
    expect(axisLengthUnit(img, 'Y')).toBe('micrometer')
    expect(axisLengthUnit(img, 'Z')).toBe('nm')                 // blank = absent, as tissueExtent's axisUm
    expect(axisLengthUnit({ physicalSizeUnit: null }, 'Z')).toBeNull()
  })
})

describe('calibratedPixelSizesUm — per-axis X unit', () => {
  it('converts X in its own unit when the image has one', () => {
    expect(calibratedPixelSizesUm([{ physicalSizeX: 500, physicalSizeUnit: 'micrometer',
                                     extraMeta: { PhysicalSizeXUnit: 'nm' } }])).toEqual([0.5])
  })
})

describe('extraMetaAfterCalibrationEdit', () => {
  it('drops the override of an axis entered without its own unit, as apply_calibration_edit! does', async () => {
    const { extraMetaAfterCalibrationEdit } = await import('./physicalSize')
    const meta = { PhysicalSizeZUnit: 'micrometer', PhysicalSizeYUnit: 'nm', Other: 1 }
    expect(extraMetaAfterCalibrationEdit(meta, { PhysicalSizeZ: 2 })).toEqual({ PhysicalSizeYUnit: 'nm', Other: 1 })
    expect(meta.PhysicalSizeZUnit).toBe('micrometer')                                   // not mutated
    expect(extraMetaAfterCalibrationEdit(meta, { PhysicalSizeZ: 2, PhysicalSizeZUnit: 'micrometer' })).toBeUndefined()
    // sent with its own unit (copied from a reference): the target takes that override
    expect(extraMetaAfterCalibrationEdit({ Other: 1 }, { PhysicalSizeZ: 2, PhysicalSizeZUnit: 'pixel' }))
      .toEqual({ Other: 1, PhysicalSizeZUnit: 'pixel' })
    expect(extraMetaAfterCalibrationEdit(meta, { TimeIncrement: 2 })).toBeUndefined()   // untouched axis keeps it
    expect(extraMetaAfterCalibrationEdit(undefined, { PhysicalSizeZ: 2 })).toBeUndefined()
  })
})

describe('withAxisUnitFields', () => {
  it('writes an edited axis with its own unit so the backend does not relabel it into the shared one', async () => {
    const { withAxisUnitFields, axisUnitOverride } = await import('./physicalSize')
    const ref = { physicalSizeUnit: 'nm', extraMeta: { PhysicalSizeZUnit: 'micrometer', PhysicalSizeXUnit: 'nm' } }
    expect(axisUnitOverride(ref, 'Z')).toBe('micrometer')
    expect(axisUnitOverride(ref, 'X')).toBeNull()                  // same as the shared unit: no override
    expect(withAxisUnitFields({ PhysicalSizeZ: 2, PhysicalSizeUnit: 'nm' }, ref))
      .toEqual({ PhysicalSizeZ: 2, PhysicalSizeUnit: 'nm', PhysicalSizeZUnit: 'micrometer' })
    expect(withAxisUnitFields({ PhysicalSizeX: 300 }, ref)).toEqual({ PhysicalSizeX: 300 })   // Z not edited
    expect(withAxisUnitFields({ PhysicalSizeZ: 2 }, null)).toEqual({ PhysicalSizeZ: 2 })
  })
})

describe('xyScaleText', () => {
  it('writes one unit when X and Y share it, one per axis when they differ', async () => {
    const { xyScaleText } = await import('./physicalSize')
    expect(xyScaleText({ physicalSizeX: 0.5, physicalSizeY: 0.5, physicalSizeUnit: 'micrometer' })).toBe('XY 0.5 × 0.5 µm/px')
    expect(xyScaleText({ physicalSizeX: 500, physicalSizeY: 0.5, physicalSizeUnit: 'nm',
                         extraMeta: { PhysicalSizeYUnit: 'micrometer' } })).toBe('XY 500 nm × 0.5 µm/px')
    expect(xyScaleText({ physicalSizeX: null, physicalSizeY: null })).toBe('XY ? × ? µm/px')
  })
})
