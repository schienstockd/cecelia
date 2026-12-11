import { describe, it, expect } from 'vitest'
import { viewerLook, timelapseKeyframes, volumeViewState, type ViewerLookInput } from './viewerLook'
import type { ViewerViewState } from './viewState'
import { buildBatchMovieConfig, batchMaskColour, BATCH_POP_EDIT } from '../batchMovie'
import { SKELETON_BY_TYPE } from '../viewerOverlays'

const base = (over: Partial<ViewerLookInput> = {}): ViewerLookInput => ({
  viewState: {
    layers: { DAPI: { visible: true, colormap: 'blue' }, GFP: { visible: false, colormap: 'green' } },
    dims: { ndisplay: 2, current_step: [3, 7], point: [3, 7] },
  },
  channelNames: ['DAPI', 'GFP'],
  version: 'corrected',
  maskValueName: 'cpSAM',
  gating: { valueName: 'flowTom', popType: 'clust' },
  popVisible: {},
  trackVisible: {},
  trackSourceColours: {},
  showGatedTracks: false,
  dimUntracked: [],
  hideUntracked: [],
  hiddenTrackPops: {},
  popEyes: {}, ribbonEyes: {},
  pointSize: 8, pointBorder: 2, labelOpacity: 0.4, pointZTol: 1, trackZTol: 3, tailWidth: 3, tailLength: 12, labelContour: 2,
  maskColour: 'id',
  trackColourMode: 'speed', colourBy: '', colourOverrides: {}, branchVisible: {}, graphVisible: {}, graphColour: '#ffffff', graphWidth: 1, graphPopsOnly: false,
  edgeVisible: {}, edgeColour: '#ffd33d', edgeWidth: 2,
  scaleBar: true, timestamp: false, scaleBarPx: 24, timestampPx: 18, steps: 384,
  ...over,
})

describe('viewerLook', () => {
  it('reads the version, mask, z and visible channels off the viewer', () => {
    const l = viewerLook(base())
    expect(l.valueNames).toEqual(['corrected'])
    expect(l.labelValueNames).toEqual(['cpSAM'])
    expect(l.labelContour).toBe(2)
    expect(l.show3D).toBe(false)
    expect(l.zSlice).toBe(7)
    expect(l.channels).toEqual({ DAPI: 'blue' })
  })

  it('no mask drawn → an explicit empty list, not absent', () => {
    expect(viewerLook(base({ maskValueName: '' })).labelValueNames).toEqual([])
  })

  it('the mask’s hidden halo / nuc files ride along; none hidden → absent (all drawn)', () => {
    expect(viewerLook(base({ labelFilesHidden: ['halo'] })).labelFilesHidden).toEqual({ cpSAM: ['halo'] })
    expect(viewerLook(base({ labelFilesHidden: [] })).labelFilesHidden).toBeUndefined()
    expect(viewerLook(base({ maskValueName: '', labelFilesHidden: ['halo'] })).labelFilesHidden).toBeUndefined()
  })

  it('3D → captures the camera + canvas for a batch', () => {
    const l = viewerLook(base({ viewState: { layers: {},
      camera: { center: [1, 2, 3], zoom: 2, angles: [30, 45, 0], perspective: 0 },
      canvas: { width: 800, height: 600 },
      dims: { ndisplay: 3, current_step: [0, 0], point: [0, 0] } } }))
    expect(l.camera3d).toEqual({ angles: [30, 45, 0], zoom: 2, width: 800, height: 600 })
    expect(viewerLook(base()).camera3d).toBeUndefined()   // 2D → no 3D camera
  })

  it('3D perspective → the batch camera carries it', () => {
    const l = viewerLook(base({ viewState: { layers: {},
      camera: { center: [1, 2, 3], zoom: 2, angles: [30, 45, 0], perspective: 1 },
      dims: { ndisplay: 3, current_step: [0, 0], point: [0, 0] } } }))
    expect(l.camera3d).toEqual({ angles: [30, 45, 0], zoom: 2, perspective: 1 })
  })

  it('3D → show3D with no z slice', () => {
    const l = viewerLook(base({ viewState: { layers: {}, dims: { ndisplay: 3, current_step: [0, 4], point: [0, 4] } } }))
    expect(l.show3D).toBe(true)
    expect(l.zSlice).toBeNull()
  })

  it('the viewer’s loaded planes → zRange: a 2D ±n window, a 3D Depth crop; null for one plane / whole stack', () => {
    const vs = (ndisplay: 2 | 3, zRange: [number, number]) =>
      ({ layers: {}, dims: { ndisplay, current_step: [0, 8], point: [0, 8], zRange } })
    expect(viewerLook(base({ viewState: vs(2, [0, 16]) })).zRange).toEqual([0, 16])
    expect(viewerLook(base({ viewState: vs(2, [8, 8]) })).zRange).toBeNull()
    expect(viewerLook(base({ viewState: vs(3, [0, 16]), nZ: 35 })).zRange).toEqual([0, 16])
    expect(viewerLook(base({ viewState: vs(3, [0, 34]), nZ: 35 })).zRange).toBeNull()
    // always present, so Fill from view clears a range an earlier fill left
    expect(viewerLook(base())).toHaveProperty('zRange', null)
  })

  it('pops on → the pop manager’s segmentation and popType', () => {
    const l = viewerLook(base({ popVisible: { clust: true } }))
    expect(l.showPopulations).toBe(true)
    expect(l.popType).toBe('clust')
    expect(l.popValueName).toBe('flowTom')
  })

  it('pops are every segmentation’s, of every cell pop type that is on', () => {
    const l = viewerLook(base({ gating: { valueName: 'flowTom', popType: 'flow' },
                                popVisible: { clust: true, region: true } }))
    expect(l.showPopulations).toBe(true)
    expect(l.popTypes).toEqual(['clust', 'region'])
    expect(l.popAllSegmentations).toBe(true)
  })

  it('tracks only → the first tracked segmentation, with its source colour', () => {
    const l = viewerLook(base({ trackVisible: { cpSAM: true, other: false },
                                trackSourceColours: { cpSAM: '#ff0000' } }))
    expect(l.showTracks).toBe(true)
    expect(l.showPopulations).toBe(false)
    expect(l.popValueName).toBe('cpSAM')
    // the hidden one is named too — a source the map leaves out would be drawn
    expect(l.trackSources?.cpSAM).toEqual({ visible: true, colour: '#ff0000' })
    expect(l.trackSources?.other?.visible).toBe(false)
    // no colour picked = the viewer's default (the palette by position), not a grey
    expect(l.trackSources?.other?.colour).toBe('')
    expect(l.trackSourceColours).toEqual({ cpSAM: '#ff0000' })
  })

  it('carries the overlay sizes, colour mode and colour-by', () => {
    const l = viewerLook(base({ colourBy: 'clusters', colourOverrides: { '1': '#00ff00' } }))
    expect([l.pointsSize, l.tailWidth, l.tailLength, l.trackColourMode]).toEqual([8, 3, 12, 'speed'])
    // the viewer's sizes are image px — the movie has to scale them with its own camera
    expect(l.overlaySizeUnit).toBe('image')
    expect([l.pointBorder, l.labelOpacity, l.pointZTol, l.trackZTol]).toEqual([2, 0.4, 1, 3])
    expect(l.colourBy).toBe('clusters')
    expect(l.colourOverrides).toEqual({ '1': '#00ff00' })
  })

  it('track clusters, hidden ribbons and the all-cells mask ride along', () => {
    const l = viewerLook(base({ popVisible: { trackclust: true },
                                hiddenTrackPops: { OTI: ['/a'], P14: [] } }))
    expect(l.showTrackclust).toBe(true)
    expect(l.hiddenTrackPops).toEqual({ OTI: ['/a'] })
    expect(l.maskAllCells).toBe(true)
    expect(viewerLook(base()).hiddenTrackPops).toBeUndefined()
  })

  it('carries the viewer\'s point and ribbon eyes, keyed by pop type + path (#1784)', () => {
    // a pop the viewer draws whose manager `show` is off has an eye `true`; the same path under two
    // pop types of one segmentation keeps two eyes — a ribbon hide of one is not the other's
    const l = viewerLook(base({
      popEyes: { OTI: { 'flow::/a': true, 'clust::/a': false }, P14: {} },
      ribbonEyes: { OTI: { 'flow::/a': false, 'clust::/a': true } },
    }))
    expect(l.popEyes).toEqual({ OTI: { 'flow::/a': true, 'clust::/a': false } })
    expect(l.ribbonEyes).toEqual({ OTI: { 'flow::/a': false, 'clust::/a': true } })
    // nothing stored → nothing sent: the renderer draws the manager's `show`
    const none = viewerLook(base())
    expect(none.popEyes).toBeUndefined()
    expect(none.ribbonEyes).toBeUndefined()
  })

  it('a batch filled from the view draws its pops and eyes; a pop pick in the batch hands back to its one layer', () => {
    const l = viewerLook(base({ popVisible: { flow: true, region: true },
                                popEyes: { OTI: { 'flow::/a': true } }, ribbonEyes: { OTI: { 'flow::/a': true } } }))
    const req = buildBatchMovieConfig(l, ['OTI'], {}) as unknown as Record<string, unknown>
    expect(req.popAllSegmentations).toBe(true)
    expect(req.popTypes).toEqual(['flow', 'region'])
    expect(req.popEyes).toEqual({ OTI: { 'flow::/a': true } })
    expect(req.ribbonEyes).toEqual({ OTI: { 'flow::/a': true } })
    const edited = buildBatchMovieConfig({ ...l, ...BATCH_POP_EDIT, popType: 'clust' }, ['OTI'], {}) as unknown as Record<string, unknown>
    for (const k of ['popAllSegmentations', 'popTypes', 'popEyes', 'ribbonEyes']) expect(edited[k]).toBeUndefined()
  })

  it('a batch filled from a view with the mask on track clusters keeps them (it dropped them before)', () => {
    const l = viewerLook(base({ maskColour: 'trackclust', popVisible: { flow: true } }))
    const req = buildBatchMovieConfig(l, ['OTI'], {})
    expect(req.maskAllCells).toBe(false)
    expect(req.maskPopTypes).toEqual(['trackclust'])
    expect(batchMaskColour(l)).toBe('trackclust')
  })

  it('track clusters with a colour-by → the movie shades their cells by it, and a batch still reads track clusters', () => {
    const l = viewerLook(base({ maskColour: 'trackclust', colourBy: 'spatial.lens.x' }))
    expect(l.maskPopTypes).toEqual(['trackclust'])
    expect(l.colourLabels).toBe(true)                      // `mask_id_colours(colour_by)` on the clusters
    expect(batchMaskColour(l)).toBe('trackclust')
    expect(batchMaskColour({ maskPopTypes: ['trackclust'], colourLabels: true })).toBe('trackclust')
    expect(buildBatchMovieConfig(l, ['OTI'], {}).colourLabels).toBe(true)
  })

  it('Colour by → every cell by the column, in the viewer’s look and the batch alike', () => {
    const l = viewerLook(base({ maskColour: 'colourBy', colourBy: 'clusters.leiden' }))
    expect(l.maskAllCells).toBe(true)
    expect(l.colourLabels).toBe(true)
    expect(batchMaskColour(l)).toBe('colourBy')
    expect(buildBatchMovieConfig(l, ['OTI'], {}).colourLabels).toBe(true)
    // no column picked → the palette, as the viewer
    expect(viewerLook(base({ maskColour: 'colourBy' })).colourLabels).toBe(false)
  })

  it('Colour on pops with pops shown → the mask is the pops’, not every cell (the viewer’s maskPopTable)', () => {
    const on = viewerLook(base({ maskColour: 'pops', popVisible: { flow: true } }))
    expect(on.maskAllCells).toBe(false)
    // the movie colours the mask by these pop types on the mask's own segmentation (`mask_pop_scope`)
    expect(on.popAllSegmentations).toBe(true)
    expect(on.popTypes).toEqual(['flow'])
    expect(on.labelValueNames).toEqual(['cpSAM'])
    // no pop type on → the viewer keeps the per-id palette, and so does the movie
    expect(viewerLook(base({ maskColour: 'pops' })).maskAllCells).toBe(true)
    expect(on.maskPopTypes).toEqual([])
    // Cell id → every cell in the palette, pops or not
    expect(viewerLook(base({ popVisible: { flow: true } })).maskAllCells).toBe(true)
  })

  it('Colour on pops with a colour-by → the pops’ cells shaded by the column, as their dots', () => {
    const l = viewerLook(base({ maskColour: 'pops', popVisible: { clust: true }, colourBy: 'flow.cell.edge_dist' }))
    expect(l.maskAllCells).toBe(false)     // only the shown pops' cells (`mask_id_colours`' gated)
    expect(l.colourLabels).toBe(true)
    // a batch filled from it still reads Populations — not Colour by, which would shade every cell
    expect(batchMaskColour(l)).toBe('pops')
    const req = buildBatchMovieConfig(l, ['OTI'], {})
    expect(req.maskAllCells).toBe(false)
    expect(req.colourLabels).toBe(true)
  })

  it('Colour on track clusters → the mask is the track clusters’, whatever pop types are on', () => {
    for (const popVisible of [{}, { flow: true }] as Record<string, boolean>[]) {
      const l = viewerLook(base({ maskColour: 'trackclust', popVisible }))
      expect(l.maskAllCells).toBe(false)
      // the movie colours the mask by these instead of `popTypes` (`mask_pop_scope`)
      expect(l.maskPopTypes).toEqual(['trackclust'])
      expect(l.popAllSegmentations).toBe(true)
    }
  })

  it('no popType published → flow', () => {
    expect(viewerLook(base({ gating: { valueName: '', popType: '' } })).popType).toBe('flow')
  })
})

describe('timelapseKeyframes', () => {
  const vs: ViewerViewState = {
    camera: { center: [5, 10, 20], zoom: 2, angles: [30, 45, 0], perspective: 0 },
    dims: { ndisplay: 3, current_step: [9, 5], point: [9, 5] },
    layers: {}, canvas: { width: 800, height: 600 },
  }

  it('sweeps t from start to end with one frame per timepoint, the view held', () => {
    const [a, b] = timelapseKeyframes(vs, 2, 10)
    expect(a.viewState.dims.current_step).toEqual([2, 5])
    expect(b.viewState.dims.current_step).toEqual([10, 5])
    expect(b.viewState.dims.point[0]).toBe(10)
    expect(b.steps).toBe(8)                        // + the first keyframe = 9 frames, t = 2..10
    expect(b.viewState.camera).toEqual(vs.camera)
  })

  it('never goes backwards and never asks for zero steps', () => {
    const [a, b] = timelapseKeyframes(vs, 4, 1)
    expect(a.viewState.dims.current_step[0]).toBe(4)
    expect(b.viewState.dims.current_step[0]).toBe(4)
    expect(b.steps).toBe(1)
  })

  it('does not mutate the live snapshot', () => {
    timelapseKeyframes(vs, 0, 3)
    expect(vs.dims.current_step).toEqual([9, 5])
  })
})

describe('volumeViewState', () => {
  it('keeps a 3D view as-is', () => {
    const vs = { camera: { center: [1, 2, 3], zoom: 2, angles: [10, 20, 0], perspective: 0 },
                 dims: { ndisplay: 3, current_step: [4, 0], point: [4, 0] }, layers: {},
                 canvas: { width: 10, height: 10 } } as ViewerViewState
    expect(volumeViewState(vs)).toBe(vs)
  })
  it('turns a 2D view into a straight-on volume with no centre, keeping channels + t', () => {
    const vs = { camera: { center: [5, 50, 60], zoom: 3, angles: [0, 0, 0], perspective: 0 },
                 dims: { ndisplay: 2, current_step: [7, 5], point: [7, 5] },
                 layers: { DAPI: { visible: true, contrast_limits: [0, 1], colormap: 'blue' } },
                 canvas: { width: 640, height: 480 } } as ViewerViewState
    const v = volumeViewState(vs)
    expect(v.dims.ndisplay).toBe(3)
    expect(v.dims.current_step).toEqual([7, 0])
    expect('zoom' in v.camera).toBe(false)   // the renderer fits the image (`_fit_zoom_3d`)
    expect('center' in v.camera).toBe(false)
    expect(v.layers).toBe(vs.layers)
    expect(v.canvas).toEqual({ width: 640, height: 480 })
    expect(v.camera.perspective).toBe(0)
    expect(volumeViewState(vs, true).camera.perspective).toBe(1)   // the 3D toggle, not 2D's ortho
  })
})

describe('viewerLook — the viewer’s scale bar / timestamp and Steps (DRAW_SPEC_PLAN Phase 3)', () => {
  it('records them, and a batch filled from the view sends them', () => {
    const l = viewerLook(base())
    expect([l.scaleBarPx, l.timestampPx, l.steps]).toEqual([24, 18, 384])
    expect([l.showScaleBar, l.showTimestamp]).toEqual([true, false])   // on / off as the viewer
    expect(l.textCanvasPx).toBeUndefined()                              // no canvas in the view state
    const withCanvas = viewerLook(base({ viewState: { ...base().viewState!, canvas: { width: 1200, height: 800 } } }))
    expect(withCanvas.textCanvasPx).toBe(800)
    const cfg = buildBatchMovieConfig(withCanvas, ['cpSAM'], {})
    expect([cfg.scaleBarPx, cfg.timestampPx, cfg.steps, cfg.textCanvasPx]).toEqual([24, 18, 384, 800])
    expect([cfg.showScaleBar, cfg.showTimestamp]).toEqual([true, false])
    expect(cfg.renderQuality).toBe('viewer')                // the Steps unless a preset overrides
  })
})

describe('viewerLook — skeletons (DRAW_SPEC_PLAN Phase 3)', () => {
  it('records the shown skeletons as lines, coloured by branch type', () => {
    const l = viewerLook(base({ branchVisible: { SHG: true, DCs: false } }))
    expect(l.skeletons).toEqual({ SHG: SKELETON_BY_TYPE })
    expect(viewerLook(base({ branchVisible: { SHG: false } })).skeletons).toBeUndefined()
  })
  it('a batch filled from the view sends them', () => {
    const cfg = buildBatchMovieConfig(viewerLook(base({ branchVisible: { SHG: true } })), ['cpSAM'], {})
    expect(cfg.skeletons).toEqual({ SHG: SKELETON_BY_TYPE })
  })
})

describe('viewerLook — neighbour graphs', () => {
  it('records the shown graphs as lines in the picked colour', () => {
    const l = viewerLook(base({ graphVisible: { net: true, other: false }, graphColour: '#ff00ff' }))
    expect(l.spatialGraphs).toEqual({ net: '#ff00ff' })
    expect(l.spatialGraphWidth).toBe(1)
    expect(l.spatialGraphPopsOnly).toBeUndefined()
    expect(viewerLook(base({ graphVisible: { net: true }, graphPopsOnly: true })).spatialGraphPopsOnly).toBe(true)
    expect(viewerLook(base({ graphVisible: { net: false } })).spatialGraphs).toBeUndefined()
  })
  it('a batch filled from the view sends them', () => {
    const cfg = buildBatchMovieConfig(viewerLook(base({ graphVisible: { net: true } })), ['cpSAM'], {})
    expect(cfg.spatialGraphs).toEqual({ net: '#ffffff' })
    expect(cfg.spatialGraphWidth).toBe(1)
    const cfg2 = buildBatchMovieConfig(viewerLook(base({ graphVisible: { net: true }, graphPopsOnly: true })), ['cpSAM'], {})
    expect(cfg2.spatialGraphPopsOnly).toBe(true)
  })
})

describe('viewerLook — region edges', () => {
  it('records the shown boundaries as lines in the picked colour and width', () => {
    const l = viewerLook(base({ edgeVisible: { tissue: true, gc: false }, edgeColour: '#00ffff', edgeWidth: 3 }))
    expect(l.regionEdges).toEqual({ tissue: '#00ffff' })
    expect(l.regionEdgeWidth).toBe(3)
    expect(viewerLook(base({ edgeVisible: { tissue: false } })).regionEdges).toBeUndefined()
  })
  it('a batch filled from the view sends them', () => {
    const cfg = buildBatchMovieConfig(viewerLook(base({ edgeVisible: { tissue: true } })), ['cpSAM'], {})
    expect(cfg.regionEdges).toEqual({ tissue: '#ffd33d' })
    expect(cfg.regionEdgeWidth).toBe(2)
  })
})
