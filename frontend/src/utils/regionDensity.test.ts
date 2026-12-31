import { describe, it, expect } from 'vitest'
import { regionDensityNote } from './regionDensity'

describe('regionDensityNote', () => {
  it('says nothing when every image had an outline', () => {
    expect(regionDensityNote(undefined)).toBeNull()
    expect(regionDensityNote({})).toBeNull()
  })
  it('counts the images once and says why per reason', () => {
    const n = regionDensityNote({ noShape: ['a', 'b'], frames: ['c'] })!
    expect(n.text).toBe('No density: 3 images without an outline')
    expect(n.tip.split('\n')).toHaveLength(2)
    expect(n.tip).toContain('2 · no tissue outline')
    expect(regionDensityNote({ severalOutlines: ['a'] })!.tip).toContain('1 · the plotted segmentations have different outlines')
  })
})
