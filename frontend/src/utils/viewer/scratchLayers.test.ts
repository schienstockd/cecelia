import { describe, it, expect } from 'vitest'
import { withScratchLayer, scratchLayerOf, scratchLayerFrame, scratchLayerForVersion, scratchImageChannel, scratchLayerOnView, scratchLayerOnT, scratchLayerOnZ, scratchSpanText, type ScratchLayers } from './scratchLayers'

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
  it('without an image, a name, a session, or of a kind the viewer does not draw, is dropped', () => {
    for (const k of ['imageUid', 'name', 'session'] as const) expect(scratchLayerFrame({ ...frame, [k]: '' })).toBeNull()
    expect(scratchLayerFrame({ ...frame, kind: 'volume' })).toBeNull()
  })
  it('an image layer carries the channel it replaces; one naming no channel is dropped', () => {
    expect(scratchLayerFrame({ ...frame, kind: 'image', channel: 1 })).toEqual({ imageUid: 'I', kind: 'image',
      layer: { name: 'blobs', session: '20261215-0930-ef56', projectUid: 'P', valueName: 'default', channel: 1 } })
    for (const channel of [undefined, -1, 1.5, '1', null])
      expect(scratchLayerFrame({ ...frame, kind: 'image', channel })).toBeNull()
  })
  it('a labels frame carries no channel even if one is sent', () => {
    expect(scratchLayerFrame({ ...frame, channel: 2 })?.layer).not.toHaveProperty('channel')
  })
})

describe('an image layer and a labels layer on one image are independent (S4)', () => {
  const img = (name: string, updateId: number, channel = 1) => ({ ...layer(name, updateId), channel })
  it('pushing, replacing and closing the image layer leaves a labels layer of the same name as it was', () => {
    let bag = withScratchLayer({}, 'A', 'labels', layer('blobs', 1))
    const labels = scratchLayerOf(bag, 'A', 'labels')
    bag = withScratchLayer(bag, 'A', 'image', img('blobs', 2))
    expect(scratchLayerOf(bag, 'A', 'labels')).toBe(labels)
    expect(scratchLayerOf(bag, 'A', 'image')?.channel).toBe(1)
    bag = withScratchLayer(bag, 'A', 'image', img('blobs', 3, 0))       // replaced in place
    expect(scratchLayerOf(bag, 'A', 'image')).toEqual(img('blobs', 3, 0))
    expect(scratchLayerOf(bag, 'A', 'labels')).toBe(labels)
    bag = withScratchLayer(bag, 'A', 'image', null)                     // the source is back
    expect(scratchLayerOf(bag, 'A', 'image')).toBeNull()
    expect(scratchLayerOf(bag, 'A', 'labels')).toBe(labels)
  })
  it('closing the labels layer leaves the image layer', () => {
    let bag = withScratchLayer({}, 'A', 'image', img('blobs', 1))
    bag = withScratchLayer(bag, 'A', 'labels', layer('blobs', 2))
    bag = withScratchLayer(bag, 'A', 'labels', null)
    expect(scratchLayerOf(bag, 'A', 'image')?.updateId).toBe(1)
  })
})

describe('which channel reads the scratch image', () => {
  const img = (channel: number | undefined, valueName = 'default') =>
    ({ name: 'dn', session: 's', projectUid: 'P', valueName, channel, updateId: 1 })
  it('its channel, over the version it was written on', () => {
    expect(scratchImageChannel(img(1), 'default', [])).toBe(1)
    expect(scratchImageChannel(img(0), '', [2])).toBe(0)
  })
  it('none over another version, for no layer, or a layer naming no channel', () => {
    expect(scratchImageChannel(img(1), 'drift', [])).toBeNull()
    expect(scratchImageChannel(null, 'default', [])).toBeNull()
    expect(scratchImageChannel(img(undefined), 'default', [])).toBeNull()
  })
  it('a task preview on that channel (the user\'s own action) wins; on another channel it does not', () => {
    expect(scratchImageChannel(img(1), 'default', [1])).toBeNull()
    expect(scratchImageChannel(img(1), 'default', new Set([0, 2]))).toBe(1)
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

describe('a layer is drawn only on the timepoints and planes it was written on', () => {
  // written at t 0, plane 6 of a movie: the store reads 0 on every other frame and plane
  const one = { ...layer('e2e'), channel: 2, t: [0, 1] as [number, number], z: [6, 7] as [number, number] }
  it('the frame carries the span; a malformed one is dropped, not the layer', () => {
    const f = scratchLayerFrame({ imageUid: 'A', name: 'e2e', session: 's', kind: 'image', channel: 2, t: [0, 1], z: [6, 7] })
    expect(f?.layer.t).toEqual([0, 1])
    expect(f?.layer.z).toEqual([6, 7])
    const bad = scratchLayerFrame({ imageUid: 'A', name: 'e2e', session: 's', kind: 'labels', t: [3, 3], z: [-1, 2] })
    expect(bad?.layer.t).toBeUndefined()
    expect(bad?.layer.z).toBeUndefined()
  })
  it('on its timepoint and a view whose planes meet its plane: drawn', () => {
    expect(scratchLayerOnView(one, { t: 0, z: [6, 6] })).toBe(true)
    expect(scratchLayerOnView(one, { t: 0, z: [4, 8] })).toBe(true)     // a ±2 window around it
  })
  it('another timepoint, or planes that miss it: not drawn', () => {
    expect(scratchLayerOnView(one, { t: 5, z: [6, 6] })).toBe(false)
    expect(scratchLayerOnView(one, { t: 0, z: [7, 9] })).toBe(false)
    expect(scratchLayerOnView(one, { t: 0, z: [0, 5] })).toBe(false)
  })
  it('t and z apart: a prefetched frame asks t alone, the planes shown ask z alone', () => {
    expect([0, 1, 5].map(t => scratchLayerOnT(one, t))).toEqual([true, false, false])
    expect([scratchLayerOnZ(one, [4, 8]), scratchLayerOnZ(one, [7, 9])]).toEqual([true, false])
    const all = { ...one, t: undefined, z: undefined }
    expect([scratchLayerOnT(all, 99), scratchLayerOnZ(all, [0, 0])]).toEqual([true, true])
  })
  it('a layer naming no span, or no view yet: drawn', () => {
    expect(scratchLayerOnView(layer('x'), { t: 99, z: [0, 0] })).toBe(true)
    expect(scratchLayerOnView(one, null)).toBe(true)
  })
  it('off its span the channel reads the source again', () => {
    expect(scratchImageChannel(one, 'default', [], { t: 0, z: [6, 6] })).toBe(2)
    expect(scratchImageChannel(one, 'default', [], { t: 5, z: [6, 6] })).toBeNull()
  })
  it('the row says where it can be seen', () => {
    expect(scratchSpanText(one)).toBe('t 0, z 6')
    expect(scratchSpanText({ ...one, t: [0, 10] })).toBe('t 0–9, z 6')
    expect(scratchSpanText(layer('x'))).toBe('')
  })
})
