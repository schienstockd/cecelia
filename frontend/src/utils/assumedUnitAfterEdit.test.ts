// RESULT-REVIEW: result-61b0f7f9 — a calibration edit clears the import's assumed-unit mark in the
// browser too, so the task form's µm factor and the XY gate follow the edit without a reload.
// Also covers result-6e4b713c — a Z-only edit (which carries the shared unit) leaves XY assumed.
import { describe, it, expect } from 'vitest'
import { calibratedPixelSizesUm, extraMetaAfterCalibrationEdit } from './physicalSize'
import { tissueExtent } from './tissueExtent'

describe('assumed pixel unit after a calibration edit', () => {
  it('drops the mark when XY is entered, so the edited size counts', () => {
    const extraMeta = extraMetaAfterCalibrationEdit({ PhysicalSizeUnitAssumed: true },
                                                    { PhysicalSizeX: 0.2, PhysicalSizeY: 0.2 })
    expect(extraMeta.PhysicalSizeUnitAssumed).toBeUndefined()
    expect(calibratedPixelSizesUm([{ physicalSizeX: 0.2, physicalSizeUnit: 'micrometer', extraMeta }]))
      .toEqual([0.2])
  })

  it('keeps the mark on a Z-only edit, which carries the shared unit but no XY', () => {
    const extraMeta = extraMetaAfterCalibrationEdit({ PhysicalSizeUnitAssumed: true },
                                                    { PhysicalSizeZ: 2, PhysicalSizeUnit: 'micrometer' })
    expect(extraMeta.PhysicalSizeUnitAssumed).toBe(true)
    expect(calibratedPixelSizesUm([{ physicalSizeX: 1, physicalSizeUnit: 'micrometer', extraMeta }])).toEqual([])
  })

  it('keeps the mark on an edit that sets only the frame interval', () => {
    expect(extraMetaAfterCalibrationEdit({ PhysicalSizeUnitAssumed: true }, { TimeIncrement: 30 }))
      .toEqual({ PhysicalSizeUnitAssumed: true })
  })

  it('an assumed XY unit reports no µm extent (fanout-7ad24b8f)', () => {
    const e = tissueExtent({ sizeX: 100, sizeY: 100 },
      { physicalSizeX: 0.5, physicalSizeY: 0.5, physicalSizeUnit: 'micrometer',
        extraMeta: { PhysicalSizeUnitAssumed: true } })
    expect(e.um.x).toBeNull()
    expect(e.areaUm2).toBeNull()
  })
})
