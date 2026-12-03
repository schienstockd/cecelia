// RESULT-REVIEW: result-ef59f622 — a Z typed into the editor is in the form's unit picker, even when
// the image stored Z in its own (unconvertible) unit. Sending that own unit beside the typed number
// stored 2 angstrom for a typed "2 µm" (1e4x too small).
import { describe, it, expect } from 'vitest'
import { axisEditFields, axisInSharedUnit } from './physicalSize'

const img = { physicalSizeZ: 20000, physicalSizeUnit: 'micrometer', extraMeta: { PhysicalSizeZUnit: 'angstrom' } }

describe('typed Z over an unconvertible own unit', () => {
  it('is sent bare, so the backend reads it in the shared unit', () => {
    expect(axisEditFields(img, 'Z', 2)).toEqual({ PhysicalSizeZ: 2 })
  })
  it('an untouched Z still goes back exactly as stored', () => {
    expect(axisEditFields(img, 'Z', axisInSharedUnit(img, 'Z').value))
      .toEqual({ PhysicalSizeZ: 20000, PhysicalSizeZUnit: 'angstrom' })
  })
})
