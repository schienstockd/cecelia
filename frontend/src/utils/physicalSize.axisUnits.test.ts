// A calibration edit sends an axis's own unit with its value (PhysicalSizeDialog: Apply / Copy /
// Fill flagged). Sent bare, `apply_calibration_edit!` drops the per-axis unit and the number is read
// in the shared unit — a Z of 3 Å stored as 3 µm.
import { describe, it, expect } from 'vitest'
import { axisOwnUnit, axisUnitFields, extraMetaAfterEdit } from './physicalSize'

const ref = { physicalSizeUnit: 'micrometer', extraMeta: { PhysicalSizeZUnit: 'angstrom', Other: 1 } }

describe('per-axis units in a calibration edit', () => {
  it('reads an axis\'s own unit from extraMeta, null when the axis is in the shared unit', () => {
    expect(axisOwnUnit(ref, 'Z')).toBe('angstrom')
    expect(axisOwnUnit(ref, 'X')).toBeNull()
    expect(axisOwnUnit({ extraMeta: { PhysicalSizeZUnit: '  ' } }, 'Z')).toBeNull()
    expect(axisOwnUnit(null, 'Z')).toBeNull()
  })

  it('sends the Z unit with a Z value from a source that has one', () => {
    expect(axisUnitFields(ref, { PhysicalSizeZ: 3, PhysicalSizeUnit: 'micrometer' }))
      .toEqual({ PhysicalSizeZUnit: 'angstrom' })
  })

  it('sends nothing when Z is not written, or the source has no Z unit', () => {
    expect(axisUnitFields(ref, { PhysicalSizeX: 0.5, PhysicalSizeUnit: 'micrometer' })).toEqual({})
    expect(axisUnitFields({ extraMeta: {} }, { PhysicalSizeZ: 2 })).toEqual({})
  })

  it('updates a target\'s extraMeta the way the backend merge does', () => {
    // a Z sent with its unit sets it; a Z sent bare clears it; other keys and axes stay
    expect(extraMetaAfterEdit({ Other: 1 }, { PhysicalSizeZ: 3, PhysicalSizeZUnit: 'angstrom' }))
      .toEqual({ Other: 1, PhysicalSizeZUnit: 'angstrom' })
    expect(extraMetaAfterEdit({ Other: 1, PhysicalSizeZUnit: 'parsec' }, { PhysicalSizeZ: 3 }))
      .toEqual({ Other: 1 })
    expect(extraMetaAfterEdit({ PhysicalSizeZUnit: 'parsec' }, { PhysicalSizeX: 1 }))
      .toEqual({ PhysicalSizeZUnit: 'parsec' })
  })
})
