import { describe, it, expect } from 'vitest'
import { withScratchLayer, scratchLayerOf, scratchLayerFrame, scratchLayerForVersion, type ScratchLayers } from './scratchLayers'

const layer = (name: string, updateId = 1, valueName = 'default') => ({ name, session: 'sess', projectUid: 'P', valueName, updateId })

describe('the scratch-layer bag, by image and kind', () => {
  it('the same name on a second image leaves the first image\'s layer as it was', () => {
    let bag: ScratchLayers = {}
    bag = withScratchLayer(bag, 'A', 'labels', layer('blobs', 1))
    const a = bag.A
    bag = withScratchLayer(bag, 'B', 'labels', layer('blobs', 2))
    expect(bag.A).toBe(a)
    expect(scratchLayerOf(bag, 'A', 'labels')?.updateId).toBe(1)
    expect(scratchLayerOf(bag, 'B', 'labels')?.updateId).toBe(2)
  })
  it('a second push under the name replaces it with a new stamp; a close removes only that image\'s', () => {
    let bag = withScratchLayer({}, 'A', 'labels', layer('blobs', 1))
    bag = withScratchLayer(bag, 'B', 'labels', layer('other', 2))
    bag = withScratchLayer(bag, 'A', 'labels', layer('blobs', 3))
    expect(scratchLayerOf(bag, 'A', 'labels')).toEqual(layer('blobs', 3))
    bag = withScratchLayer(bag, 'A', 'labels', null)
    expect(scratchLayerOf(bag, 'A', 'labels')).toBeNull()
    expect('A' in bag).toBe(false)
    expect(scratchLayerOf(bag, 'B', 'labels')?.name).toBe('other')
  })
  it('reads nothing for no image or an empty bag', () => {
    expect(scratchLayerOf(null, 'A', 'labels')).toBeNull()
    expect(scratchLayerOf({ A: { labels: layer('x') } }, '', 'labels')).toBeNull()
  })
})

describe('the viewer:scratchLayer frame', () => {
  // the frame `api_viewer_scratch_layer` (api/src/marks_api.jl) broadcasts
  const frame = { type: 'viewer:scratchLayer', projectUid: 'P', imageUid: 'I', kind: 'labels', name: 'blobs',
                  session: '20261215-0930-ef56', valueName: 'default' }
  it('is a push for that image and kind', () => {
    expect(scratchLayerFrame(frame)).toEqual({ imageUid: 'I', kind: 'labels',
      layer: { name: 'blobs', session: '20261215-0930-ef56', projectUid: 'P', valueName: 'default' } })
  })
  it('without an image, a name, a session, or of a kind the viewer does not draw yet, is dropped', () => {
    for (const k of ['imageUid', 'name', 'session'] as const) expect(scratchLayerFrame({ ...frame, [k]: '' })).toBeNull()
    expect(scratchLayerFrame({ ...frame, kind: 'image' })).toBeNull()
  })
})

describe('a layer is drawn only over the version it was written on', () => {
  it('its own version, or a layer or a view that names none: drawn', () => {
    expect(scratchLayerForVersion(layer('b', 1, 'default'), 'default')?.name).toBe('b')
    expect(scratchLayerForVersion(layer('b', 1, ''), 'drift')?.name).toBe('b')
    expect(scratchLayerForVersion(layer('b', 1, 'default'), '')?.name).toBe('b')
  })
  it('another version (a padded drift-corrected one, another pyramid): not drawn, its ids would land shifted', () => {
    expect(scratchLayerForVersion(layer('b', 1, 'default'), 'drift')).toBeNull()
    expect(scratchLayerForVersion(null, 'default')).toBeNull()
  })
})
