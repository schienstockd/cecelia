import { describe, it, expect } from 'vitest'
import { kvLines, blocks, dataPathText, channelsText, storesText } from './imageMetadataText'
import type { DataPathChannel } from './acquisitionDataPath'

describe('imageMetadataText', () => {
  it('puts each key and its value on one line', () => {
    expect(kvLines([{ k: 'Channels (C)', v: '4' }, { k: 'Pixel size X', v: '0.331 µm' }]))
      .toBe('Channels (C): 4\nPixel size X: 0.331 µm')
  })

  it('separates blocks with a blank line and drops empty ones', () => {
    expect(blocks('a: 1', '', null, { title: 'Tissue size', body: 'Width (X): 339 µm' }, { title: 'Empty', body: '' }))
      .toBe('a: 1\n\nTissue size\nWidth (X): 339 µm')
  })

  it('numbers channels like the chips', () => {
    expect(channelsText(['DAPI', 'CD8'])).toBe('1. DAPI\n2. CD8')
  })

  it('writes acquired data per channel', () => {
    const ch = { index: 0, name: 'DAPI', attention: [], items: [{ text: 'max 4095', source: 'file' }] } as unknown as DataPathChannel
    expect(dataPathText([{ text: '12-bit', source: 'file' } as never], [ch]))
      .toBe('12-bit\n\nDAPI\nmax 4095')
  })

  it('writes one block per stored entry', () => {
    expect(storesText('default', [
      { name: 'default', format: 'zarr v3', size: '1.2 GB', files: 'ccidImage.ome.zarr', facts: [{ k: 'codec', v: 'zstd' }, { k: 'chunk', v: '1×512×512' }] },
      { name: 'labels · default', size: '—', files: 'default.zarr, default_nuc.zarr' },
    ])).toBe(
      'Active version: default\n\n'
      + 'default · zarr v3 · 1.2 GB\nccidImage.ome.zarr\ncodec: zstd · chunk: 1×512×512\n\n'
      + 'labels · default · —\ndefault.zarr, default_nuc.zarr')
  })
})
