import { describe, it, expect } from 'vitest'
import { mergeViewState, fitLongSide, planOverlays } from './viewerRequest'
import type { ViewerViewState } from './viewState'

const live = (): ViewerViewState => ({
  camera: { center: [5, 100, 200], zoom: 2, angles: [0, 0, 0], perspective: 0 },
  dims: { ndisplay: 2, current_step: [40, 7], point: [40, 7] },
  layers: {
    GFP: { visible: true, contrast_limits: [0, 1000], colormap: 'green' },
    CTV: { visible: false, contrast_limits: [10, 500], colormap: 'blue' },
  },
  canvas: { width: 800, height: 600 },
})

describe('mergeViewState', () => {
  it('changes only the fields the patch names', () => {
    const { view, unknown } = mergeViewState(live(), { layers: { GFP: { contrast_limits: [50, 400] } } })
    expect(view.layers.GFP).toEqual({ visible: true, contrast_limits: [50, 400], colormap: 'green' })
    expect(view.layers.CTV).toEqual(live().layers.CTV)
    expect(view.camera).toEqual(live().camera)
    expect(view.dims).toEqual(live().dims)
    expect(unknown).toEqual([])
  })

  it('switches to 3D and keeps the live z when only t is given', () => {
    const { view } = mergeViewState(live(), { dims: { ndisplay: 3, current_step: [12] } })
    expect(view.dims.ndisplay).toBe(3)
    expect(view.dims.current_step).toEqual([12, 7])
    expect(view.dims.point).toEqual([12, 7])
  })

  it('reports a layer the image has no channel of instead of applying it', () => {
    const { view, unknown } = mergeViewState(live(), { layers: { mCherry: { visible: true } } })
    expect(unknown).toEqual(['mCherry'])
    expect(Object.keys(view.layers)).toEqual(['GFP', 'CTV'])
  })

  it('leaves the live view untouched', () => {
    const base = live()
    mergeViewState(base, { camera: { zoom: 9 }, layers: { GFP: { visible: false } } })
    expect(base).toEqual(live())
  })

  it('takes a channel colormap the viewer can draw (#2946)', () => {
    const { view, errors } = mergeViewState(live(), { layers: { GFP: { colormap: 'magenta' }, CTV: { colormap: '#ff7f0e' } } })
    expect(view.layers.GFP.colormap).toBe('magenta')
    expect(view.layers.CTV.colormap).toBe('#ff7f0e')
    expect(errors).toEqual([])
  })

  it('names a colormap it cannot draw instead of dropping it silently (#2946)', () => {
    const { errors } = mergeViewState(live(), { layers: { GFP: { colormap: 'viridis', visible: false } } })
    expect(errors).toHaveLength(1)
    expect(errors[0]).toMatch(/^layers\.GFP\.colormap "viridis" is not a channel colour/)
  })

  it('treats a non-object patch as no change', () => {
    expect(mergeViewState(live(), null).view).toEqual(live())
  })
})

describe('fitLongSide', () => {
  it('scales the long side down to maxSide', () => {
    expect(fitLongSide(3200, 1600, 1600)).toEqual({ width: 1600, height: 800 })
    expect(fitLongSide(900, 1800, 1200)).toEqual({ width: 600, height: 1200 })
  })
  it('never scales up, and no maxSide keeps the size', () => {
    expect(fitLongSide(800, 600, 1600)).toEqual({ width: 800, height: 600 })
    expect(fitLongSide(3200, 1600)).toEqual({ width: 3200, height: 1600 })
  })
})

describe('planOverlays — set_viewer_view overlays as the sections\' own switches', () => {
  const row = (path: string, name: string, on: boolean, vn = 'default') => ({ vn, popType: 'flow', path, name, on })
  const report = {
    segmentation: { valueName: 'default', visible: true },
    populations: [row('/T', 'T cells', true), row('/B', 'B cells', false), row('/T', 'T cells', false, 'nuc')],
    tracks: [row('/T', 'T cells', false)],
  }

  it('switches only what changes, by path or name, every row a key matches', () => {
    const p = planOverlays({ segmentation: false, populations: { '/T': true, 'B cells': true }, tracks: { 'T cells': true } }, report)
    expect(p.errors).toEqual([])
    expect(p.segmentation).toBe(false)
    // /T is already on in `default`, so only the `nuc` row switches; B by its name
    expect(p.populations.map(x => [x.row.vn, x.row.path, x.on])).toEqual([['nuc', '/T', true], ['default', '/B', true]])
    expect(p.tracks.map(x => [x.row.path, x.on])).toEqual([['/T', true]])
  })

  it('leaves the segmentation alone when it is already as asked, and an absent patch is no change', () => {
    expect(planOverlays({ segmentation: true }, report).segmentation).toBeUndefined()
    expect(planOverlays(undefined, report)).toEqual({ populations: [], tracks: [], errors: [] })
  })

  it('names an unknown population, overlay or value instead of switching the rest', () => {
    const p = planOverlays({ populations: { '/NK': true }, outlines: true, tracks: { '/T': 'on' } }, report)
    expect(p.errors).toEqual([
      'overlays.outlines is not an overlay: use segmentation, populations or tracks',
      'overlays.populations: no population "/NK" on the viewer (there are /T, /B)',
      'overlays.tracks./T must be true or false',
    ])
    expect(planOverlays({ segmentation: true }, { ...report, segmentation: null }).errors)
      .toEqual(['overlays.segmentation: this image draws no segmentation'])
  })
})
