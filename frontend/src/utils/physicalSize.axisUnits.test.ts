// A calibration edit built from an image whose Z is stored in its own unit (`PhysicalSizeZUnit` in
// extraMeta). The backend's `apply_calibration_edit!` reads an edited axis with no unit beside it in
// the shared `PhysicalSizeUnit` and drops the axis's own unit — so the copied number must be restated
// in the shared unit, or carry its unit. Expected values come from the unit definitions (1 nm = 1e-3 µm).
import { describe, it, expect } from 'vitest'
import { axisInSharedUnit, axisUnit, extraMetaAfterCalibrationEdit } from './physicalSize'

describe('axisInSharedUnit', () => {
  it('restates a Z in nm into a shared µm', () => {
    const img = { physicalSizeZ: 2000, physicalSizeUnit: 'micrometer', extraMeta: { PhysicalSizeZUnit: 'nm' } }
    const r = axisInSharedUnit(img, 'Z')
    expect(r.unit).toBeNull()
    expect(r.value).toBeCloseTo(2)
  })
  it('keeps a Z in a unit it cannot convert, and names the unit', () => {
    const img = { physicalSizeZ: 20000, physicalSizeUnit: 'micrometer', extraMeta: { PhysicalSizeZUnit: 'angstrom' } }
    expect(axisInSharedUnit(img, 'Z')).toEqual({ value: 20000, unit: 'angstrom' })
  })
  it('keeps the own unit when there is no shared unit to convert into', () => {
    const img = { physicalSizeZ: 2000, physicalSizeUnit: null, extraMeta: { PhysicalSizeZUnit: 'nm' } }
    expect(axisInSharedUnit(img, 'Z')).toEqual({ value: 2000, unit: 'nm' })
  })
  it('an axis with no unit of its own is already in the shared unit', () => {
    const img = { physicalSizeX: 0.5, physicalSizeUnit: 'micrometer', extraMeta: { PhysicalSizeZUnit: 'nm' } }
    expect(axisInSharedUnit(img, 'X')).toEqual({ value: 0.5, unit: null })
    expect(axisInSharedUnit({ physicalSizeUnit: 'micrometer' }, 'Z')).toEqual({ value: null, unit: null })
  })
})

describe('extraMetaAfterCalibrationEdit', () => {
  const em = { PhysicalSizeZUnit: 'angstrom', PhysicalSizeYUnit: 'nm', other: 1 }
  it('an edited axis with no unit loses its own unit', () => {
    expect(extraMetaAfterCalibrationEdit(em, { PhysicalSizeZ: 2 }))
      .toEqual({ PhysicalSizeYUnit: 'nm', other: 1 })
  })
  it('an edited axis takes the unit sent with it', () => {
    expect(extraMetaAfterCalibrationEdit(em, { PhysicalSizeZ: 3, PhysicalSizeZUnit: 'pc' }))
      .toEqual({ PhysicalSizeZUnit: 'pc', PhysicalSizeYUnit: 'nm', other: 1 })
  })
  it('an axis the edit did not touch keeps its unit', () => {
    expect(extraMetaAfterCalibrationEdit(em, { TimeIncrement: 5 })).toEqual(em)
  })
  // a Z-only copy from an nm reference onto a µm target: the target's X/Y numbers stay µm
  it('a shared-unit change pins each axis not sent to its old unit', () => {
    const target = { physicalSizeX: 0.5, physicalSizeY: 0.5, physicalSizeZ: 3, physicalSizeUnit: 'micrometer', extraMeta: {} }
    const fields = { PhysicalSizeZ: 2000, PhysicalSizeUnit: 'nm' }
    const out = extraMetaAfterCalibrationEdit(target.extraMeta, fields, target)
    expect(out).toEqual({ PhysicalSizeXUnit: 'micrometer', PhysicalSizeYUnit: 'micrometer' })
    const after = { ...target, physicalSizeZ: 2000, physicalSizeUnit: 'nm', extraMeta: out }
    expect(axisUnit(after, 'X')).toBe('micrometer')     // 0.5 µm, not 0.5 nm
    expect(axisUnit(after, 'Z')).toBe('nm')
  })
  it('no old shared unit reads as µm; the same unit by another name pins nothing; an own unit stays', () => {
    expect(extraMetaAfterCalibrationEdit({}, { PhysicalSizeZ: 2000, PhysicalSizeUnit: 'nm' },
      { physicalSizeX: 0.5, physicalSizeUnit: null })).toEqual({ PhysicalSizeXUnit: 'micrometer' })
    expect(extraMetaAfterCalibrationEdit({}, { PhysicalSizeZ: 2, PhysicalSizeUnit: 'micrometer' },
      { physicalSizeX: 0.5, physicalSizeUnit: 'µm' })).toEqual({})
    expect(extraMetaAfterCalibrationEdit({ PhysicalSizeXUnit: 'mm' }, { PhysicalSizeZ: 2000, PhysicalSizeUnit: 'nm' },
      { physicalSizeX: 0.5, physicalSizeUnit: 'micrometer', extraMeta: { PhysicalSizeXUnit: 'mm' } }))
      .toEqual({ PhysicalSizeXUnit: 'mm' })
  })
})

describe('axisUnit', () => {
  it('an own unit wins over the shared one, else the shared one', () => {
    const img = { physicalSizeUnit: 'micrometer', extraMeta: { PhysicalSizeYUnit: 'nm' } }
    expect(axisUnit(img, 'Y')).toBe('nm')
    expect(axisUnit(img, 'X')).toBe('micrometer')
    expect(axisUnit({}, 'Z')).toBeNull()
  })
})
