// RESULT-REVIEW: result-7c7b3a48
// A crop / copy / bin / projection of a denoised version is a new image with one version, `default`,
// which holds denoised pixels (server `intensitySources = { default: '' }`, `_inherited_taint`). The
// one-version early return must not silence the intensity picker's warning there.
import { describe, expect, it } from 'vitest'
import { imageVersionAdvisory } from './paramAdvisors'

describe('intensity picker on an image made from a denoised version', () => {
  const crop = { uid: 'c', activeValueName: 'default', filepaths: { default: 'ccidCropped.ome.zarr' },
                 intensitySources: { default: '' } }

  it('warns on its only version', () => {
    const a = imageVersionAdvisory('default', [crop], true)
    expect(a).not.toBeNull()
    expect(a!.severity).toBe('warn')
    expect(a!.message).toContain('denoised intensities')
  })

  it('stays quiet on a one-version image that is not denoised, and on a plain version picker', () => {
    expect(imageVersionAdvisory('default', [{ ...crop, intensitySources: {} }], true)).toBeNull()
    expect(imageVersionAdvisory('default', [crop])).toBeNull()
  })
})
