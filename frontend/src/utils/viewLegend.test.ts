import { describe, it, expect } from 'vitest'
import { channelLegend, viewLegendSections, stillChannelKey, rampSection } from './viewLegend'

describe('channelLegend', () => {
  it('maps visible single-hue channel layers to swatches', () => {
    const legend = channelLegend({
      gBT: { colormap: 'green', visible: true },
      SHG: { colormap: 'gray', visible: true },
    })
    expect(legend).toEqual([
      { label: 'gBT', colour: '#00ff00' },
      { label: 'SHG', colour: '#d4d4d4' },
    ])
  })

  it('skips hidden layers and non-channel (continuous / unknown) colormaps', () => {
    const legend = channelLegend({
      gBT: { colormap: 'green', visible: false },   // hidden
      heat: { colormap: 'viridis', visible: true }, // continuous → no channel colour
      lbl: { visible: true },                        // no colormap
    })
    expect(legend).toEqual([])
  })

  it('tolerates missing / empty layers', () => {
    expect(channelLegend(undefined)).toEqual([])
    expect(channelLegend(null)).toEqual([])
    expect(channelLegend({})).toEqual([])
  })
})

describe('viewLegendSections', () => {
  it('keeps non-empty sections in channel → population → colour-by order', () => {
    const secs = viewLegendSections({
      colourBy: [{ label: 'Directed', colour: '#ff1493' }],
      channels: [{ label: 'gBT', colour: '#00ff00' }],
      populations: [{ label: 'T cells', colour: '#00bfff' }],
    })
    expect(secs.map(s => s.title)).toEqual(['Channels', 'Populations', 'Colour by'])
  })

  it('drops empty groups (no bare headings)', () => {
    const secs = viewLegendSections({ channels: [{ label: 'gBT', colour: '#00ff00' }], populations: [] })
    expect(secs).toHaveLength(1)
    expect(secs[0].title).toBe('Channels')
  })
})

describe('stillChannelKey (Save image channel key)', () => {
  it('names each visible channel in its LUT colour, hidden ones left out', () => {
    const chans = [
      { name: 'nuc-GFP', visible: true, lut: [[0, 0, 0], [0, 1, 0]] },
      { name: 'SHG', visible: false, lut: [[0, 0, 0], [1, 1, 1]] },
      { name: 'mem-TOM', visible: true, lut: [[0, 0, 0], [1, 0, 1]] },
    ]
    expect(stillChannelKey(chans)).toEqual([{ title: 'Channels', items: [
      { label: 'nuc-GFP', colour: '#00ff00' }, { label: 'mem-TOM', colour: '#ff00ff' }] }])
  })
  it('is empty with nothing visible, so no bare heading is drawn', () => {
    expect(stillChannelKey([{ name: 'a', visible: false, lut: [[0, 0, 0], [1, 0, 0]] }])).toEqual([])
    expect(stillChannelKey(null)).toEqual([])
  })
})

describe('rampSection — a continuous colour-by as a colour bar', () => {
  it('spans the range with both ends labelled and no swatches', () => {
    expect(rampSection('speed', [0.12345, 18.5])).toEqual({
      title: 'speed', items: [],
      ramp: { extent: [0.12345, 18.5], ticks: [{ pos: 0.12345, label: '0.123' }, { pos: 18.5, label: '18.5' }] },
    })
  })
  it('shortens large ends and ticks a flat range once', () => {
    expect(rampSection('area', [1500, 262144])!.ramp!.ticks.map(t => t.label)).toEqual(['1.5k', '262.1k'])
    expect(rampSection('z', [3, 3])!.ramp!.ticks).toEqual([{ pos: 3, label: '3' }])
  })
  it('is nothing without a finite range', () => {
    expect(rampSection('x', null)).toBeNull()
    expect(rampSection('x', [0, Number.NaN])).toBeNull()
  })
})
