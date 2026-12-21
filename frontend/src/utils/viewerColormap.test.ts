import { describe, it, expect } from 'vitest'
import { cvdSeparation, CVD_TARGET } from './cvd'
import { viewerColormapHex, viewerColormapForHex, CHANNEL_COLORMAP_OPTIONS, distinctChannelHexes, distinctChannelOptions, distinctChannelHexesEver } from './viewerColormap'
import { isToggleChannelHex } from './viewerProps'

describe('viewerColormapHex', () => {
  it('maps single-hue channel colormaps', () => {
    expect(viewerColormapHex('red')).toBe('#ff0000')
    expect(viewerColormapHex('green')).toBe('#00ff00')
    expect(viewerColormapHex('magenta')).toBe('#ff00ff')
    expect(viewerColormapHex('bop blue')).toBe('#1e6fff')
  })

  it('is case-insensitive', () => {
    expect(viewerColormapHex('Red')).toBe('#ff0000')
    expect(viewerColormapHex('BOP Orange')).toBe('#ff7f0e')
  })

  it('maps gray/grey to a light swatch', () => {
    expect(viewerColormapHex('gray')).toBe('#d4d4d4')
    expect(viewerColormapHex('grey')).toBe('#d4d4d4')
  })

  it('returns null for continuous maps and unknowns (not a channel tint)', () => {
    expect(viewerColormapHex('viridis')).toBeNull()
    expect(viewerColormapHex('turbo')).toBeNull()
    expect(viewerColormapHex('magma')).toBeNull()
    expect(viewerColormapHex('')).toBeNull()
    expect(viewerColormapHex(null)).toBeNull()
    expect(viewerColormapHex(undefined)).toBeNull()
  })
})

describe('viewerColormapForHex (reverse)', () => {
  it('reverses the picker palette', () => {
    expect(viewerColormapForHex('#ff0000')).toBe('red')
    expect(viewerColormapForHex('#00ff00')).toBe('green')
    expect(viewerColormapForHex('#0000ff')).toBe('blue')
  })

  it('prefers the picker canonical name when several map to one hex', () => {
    // 'gray' and 'grey' both map to #d4d4d4; the picker uses 'gray'.
    expect(viewerColormapForHex('#d4d4d4')).toBe('gray')
  })

  it('is case-insensitive on the hex', () => {
    expect(viewerColormapForHex('#FF7F0E')).toBe('bop orange')
  })

  it('returns null for a colour outside the palette', () => {
    expect(viewerColormapForHex('#123456')).toBeNull()
    expect(viewerColormapForHex('')).toBeNull()
    expect(viewerColormapForHex(null)).toBeNull()
    expect(viewerColormapForHex(undefined)).toBeNull()
  })

  it('round-trips the palette (name → hex → name)', () => {
    for (const o of CHANNEL_COLORMAP_OPTIONS) expect(viewerColormapForHex(o.hex)).toBe(o.value)
  })
})

describe('CHANNEL_COLORMAP_OPTIONS (batch-movie swatch palette)', () => {
  it('every option has a valid viewer colormap value + a real hex swatch (single source of truth)', () => {
    expect(CHANNEL_COLORMAP_OPTIONS.length).toBeGreaterThan(0)
    for (const o of CHANNEL_COLORMAP_OPTIONS) {
      expect(o.hex).toMatch(/^#[0-9a-f]{6}$/i)
      expect(o.hex).toBe(viewerColormapHex(o.value))   // derived from NAPARI_COLORMAP_HEX, not a copy
    }
  })
})

describe('distinctChannelHexes', () => {
  it('opens on green, magenta, cyan, orange: named colours, apart under red-green colour blindness', () => {
    const lead = distinctChannelHexes(4)
    expect(lead).toEqual(['green', 'magenta', 'cyan', 'bop orange'].map(n => viewerColormapHex(n)))
    // every pair a viewer may overlay is told apart on colour alone (cvd.ts: ≥ CVD_TARGET)
    for (let i = 0; i < lead.length; i++)
      for (let j = i + 1; j < lead.length; j++) expect(cvdSeparation(lead[i], lead[j])).toBeGreaterThanOrEqual(CVD_TARGET)
  })
  it('goes on in golden-angle hues past the first four', () => {
    const six = distinctChannelHexes(6)
    expect(six[4]).toMatch(/^#[0-9a-f]{6}$/)
    expect(new Set(six).size).toBe(6)
  })
  it('is per-index, so the channel count does not move a channel\'s colour', () => {
    expect(distinctChannelHexes(6).slice(0, 4)).toEqual(distinctChannelHexes(4))
  })
  it('labels them distinct 1..n for the movie picker', () => {
    expect(distinctChannelOptions(2).map(o => o.label)).toEqual(['distinct 1', 'distinct 2'])
  })
})

describe('distinctChannelHexesEver — a view saved before the CVD-safe lead still reads as the toggle', () => {
  it('recognises the former golden-angle colour and the current one, not a picked colour', () => {
    // channel 2 under the former Distinct default (golden-angle hues): #3ce26e
    expect(isToggleChannelHex('#3CE26E', undefined, distinctChannelHexesEver(1))).toBe(true)
    expect(isToggleChannelHex(viewerColormapHex('magenta')!, undefined, distinctChannelHexesEver(1))).toBe(true)
    expect(isToggleChannelHex('#123456', undefined, distinctChannelHexesEver(1))).toBe(false)
  })
})
