import { describe, it, expect } from 'vitest'
// the server's source, read as text
import IMAGE_RENDER from '../../../api/src/image_render.jl?raw'
import VIEWER_WINDOW from '../modules/ViewerWindow.vue?raw'
import {
  captureViewState, applyViewState, channelHexFrom, propsUrl, restoredChannelHex, restoreChannelLook,
  type ApplyTarget, type ViewerViewState,
} from './viewerProps'
import { viewerColormapHex, SERVER_COLORMAP_NAMES, SERVER_DEFAULT_HEXES } from './viewerColormap'
import { lutFromHex, type ViewerChannel, type ViewerMeta, type OrbitCamera } from './volumeViewer'

function mkMeta(channels: ViewerChannel[]): ViewerMeta {
  return {
    nT: 3, nC: channels.length, nZ: 5, nX: 10, nY: 10,
    bytesPerVoxel: 2, slabBytes: 1000, contrastSource: 'viewer',
    voxelUm: [1, 1, 1], calibrated: { xy: true, z: true, t: true },
    spaceUnit: 'µm', frameIntervalMin: 1,
    channels,
  }
}

const CAM: OrbitCamera = { yaw: 0.1, pitch: 0.2, dist: 500, panX: 3, panY: 4 }

describe('channelHexFrom', () => {
  it('picks the last LUT stop and scales 0-1 → 0-255', () => {
    expect(channelHexFrom([[0, 0, 0], [1, 0, 0]])).toBe('#ff0000')
    expect(channelHexFrom([[0, 0, 0], [0, 1, 0]])).toBe('#00ff00')
  })
  it('empty LUT → empty string', () => {
    expect(channelHexFrom([])).toBe('')
  })
})

describe('restoredChannelHex', () => {
  it('the server default and the distinct hue are toggle colours, case-insensitive', () => {
    expect(restoredChannelHex({ hex: '#FF0000' }, 0)).toBeNull()
    expect(restoredChannelHex({ hex: '#FF00FF' }, 1)).toBeNull()   // channel 2's distinct hue
  })
  it('any other hex is a user pick', () => {
    expect(restoredChannelHex({ hex: '#ff00ff' }, 0)).toBe('#ff00ff')
    expect(restoredChannelHex({ hex: '#ff0000', notDefault: true }, 0)).toBe('#ff0000')
    expect(restoredChannelHex({ hex: '' }, 0)).toBeNull()
  })
})

describe('captureViewState', () => {
  const ch: ViewerChannel[] = [
    { name: 'DAPI', lo: 100, hi: 4000, visible: true,  lut: [[0, 0, 0], [0, 0, 1]] },
    { name: 'GFP',  lo: 50,  hi: 3000, visible: false, lut: [[0, 0, 0], [0, 1, 0]] },
  ]
  const meta = mkMeta(ch)

  it('emits both webgpu + viewer-shaped blocks', () => {
    const vs = captureViewState({
      meta, channels: ch, cam: CAM, mode: 'plane', zPlane: 12, zRange: [0, 30], t: 7, valueName: 'default',
    })
    expect(vs.webgpu?.channels).toHaveLength(2)
    expect(vs.webgpu?.channels[0]).toEqual({ hex: '#0000ff', lo: 100, hi: 4000, visible: true })
    expect(vs.webgpu?.mode).toBe('plane')
    expect(vs.webgpu?.t).toBe(7)
    expect(vs.webgpu?.zPlane).toBe(12)
    expect(vs.webgpu?.valueName).toBe('default')
    // viewer-shaped: keyed by name, contrast + colormap + visible.
    expect(vs.layers?.['DAPI']?.contrast_limits).toEqual([100, 4000])
    expect(vs.layers?.['DAPI']?.colormap).toBe('#0000ff')
    expect(vs.layers?.['GFP']?.visible).toBe(false)
    expect(vs.dims?.current_step).toEqual([7, 12])
    expect(vs.dims?.ndisplay).toBe(2)
  })

  it('mode=volume → ndisplay=3', () => {
    const vs = captureViewState({
      meta, channels: ch, cam: CAM, mode: 'volume', zPlane: 0, zRange: [0, 30], t: 0, valueName: '',
    })
    expect(vs.dims?.ndisplay).toBe(3)
  })
})

function mkTarget() {
  const calls = { channel: [] as Array<{ c: number; patch: any }>, cam: null as OrbitCamera | null,
                  mode: '' as string, z: null as any, t: -1 }
  const target: ApplyTarget = {
    applyChannel: (c, patch) => { calls.channel.push({ c, patch }) },
    applyCamera:  cam => { calls.cam = cam },
    applyMode:    m => { calls.mode = m },
    applyZ:       (zPlane, zRange) => { calls.z = { zPlane, zRange } },
    applyT:       t => { calls.t = t },
  }
  return { target, calls }
}

describe('channel lens set round-trip', () => {
  it('a channel in the lens is saved and restored; one not in it is saved without the key', () => {
    const chs: ViewerChannel[] = [
      { name: 'DAPI', lo: 0, hi: 1, visible: true, lut: [[0, 0, 0], [0, 0, 1]] },
      { name: 'CD3',  lo: 0, hi: 1, visible: false, lens: true, lut: [[0, 0, 0], [0, 1, 0]] },
    ]
    const vs = captureViewState({ meta: mkMeta(chs), channels: chs, cam: CAM, mode: 'plane',
                                  zPlane: 0, zRange: [0, 0], t: 0, valueName: '' })
    expect(vs.webgpu!.channels.map(c => c.lens)).toEqual([undefined, true])
    const { target, calls } = mkTarget()
    applyViewState(vs, mkMeta(chs), target)
    expect(calls.channel.map(c => c.patch.lens)).toEqual([false, true])
  })
})

describe('applyViewState', () => {
  const ch: ViewerChannel[] = [
    { name: 'DAPI', lo: 0, hi: 1, visible: true, lut: [[0, 0, 0], [0, 0, 1]] },
    { name: 'GFP',  lo: 0, hi: 1, visible: true, lut: [[0, 0, 0], [0, 1, 0]] },
  ]
  const meta = mkMeta(ch)

  it('prefers webgpu block over layers', () => {
    const vs: ViewerViewState = {
      webgpu: {
        channels: [{ hex: '#ff00ff', lo: 111, hi: 222, visible: false },
                   { hex: '#00ffff', lo: 333, hi: 444, visible: true }],
        cam: CAM, mode: 'volume', zPlane: 3, zRange: [0, 10], t: 5, valueName: 'v2',
      },
      layers: { DAPI: { contrast_limits: [9, 9], visible: true } },
    }
    const { target, calls } = mkTarget()
    applyViewState(vs, meta, target)
    // a snapshot from before the lens says no channel is in it
    expect(calls.channel[0]).toEqual({ c: 0, patch: { lo: 111, hi: 222, visible: false, lens: false, hex: '#ff00ff' } })
    expect(calls.channel[1].patch.hex).toBe('#00ffff')
    expect(calls.cam).toEqual(CAM)
    expect(calls.mode).toBe('volume')
    expect(calls.z).toEqual({ zPlane: 3, zRange: [0, 10] })
    expect(calls.t).toBe(5)
  })

  it('round-trips the ±n z window; an older snapshot without one leaves it alone', () => {
    const vs = captureViewState({
      meta, channels: ch, cam: CAM, mode: 'plane', zPlane: 3, zRange: [0, 4],
      zWindow: { on: true, half: 2 }, t: 0, valueName: '',
    })
    let got: [boolean, number] | null = null
    const { target } = mkTarget()
    applyViewState(vs, meta, { ...target, applyZWindow: (on, half) => { got = [on, half] } })
    expect(got).toEqual([true, 2])
    const old = captureViewState({
      meta, channels: ch, cam: CAM, mode: 'plane', zPlane: 3, zRange: [0, 4], t: 0, valueName: '',
    })
    expect(old.webgpu?.zWindow).toBeUndefined()
    got = null
    applyViewState(old, meta, { ...target, applyZWindow: (on, half) => { got = [on, half] } })
    expect(got).toBeNull()
  })

  it('round-trips a pinned lens; an unpinned one saves nothing and restores nothing', () => {
    const vs = captureViewState({
      meta, channels: ch, cam: CAM, mode: 'plane', zPlane: 0, zRange: [0, 0], t: 0, valueName: '',
      lensPin: { x: 1200.5, y: 340 },
    })
    let got: { x: number; y: number } | null = null
    const { target } = mkTarget()
    applyViewState(JSON.parse(JSON.stringify(vs)), meta, { ...target, applyLensPin: p => { got = p } })
    expect(got).toEqual({ x: 1200.5, y: 340 })
    const none = captureViewState({
      meta, channels: ch, cam: CAM, mode: 'plane', zPlane: 0, zRange: [0, 0], t: 0, valueName: '',
    })
    expect(none.webgpu?.lensPin).toBeUndefined()
    got = null
    applyViewState(none, meta, { ...target, applyLensPin: p => { got = p } })
    expect(got).toBeNull()
  })

  it('keeps the lens switch and radius with the image: saved, restored, and off where never switched on', () => {
    const base = { meta, channels: ch, cam: CAM, mode: 'plane' as const, zPlane: 0, zRange: [0, 0] as [number, number],
                   t: 0, valueName: '' }
    const seen: unknown[] = []
    const { target } = mkTarget()
    const t2 = { ...target, applyLensState: (l: unknown) => { seen.push(l) } }
    const on = captureViewState({ ...base, lens: { on: true, rUm: 30 } })
    applyViewState(JSON.parse(JSON.stringify(on)), meta, t2)
    // a snapshot from before the switch was saved: off, unless it kept a pin (only a shown lens did)
    applyViewState(captureViewState(base), meta, t2)
    applyViewState(captureViewState({ ...base, lensPin: { x: 5, y: 6 } }), meta, t2)
    expect(seen).toEqual([{ on: true, rUm: 30, allFrames: false }, { on: false, rUm: 0, allFrames: false },
                          { on: true, rUm: 0, allFrames: false }])
    seen.length = 0
    applyViewState(JSON.parse(JSON.stringify(captureViewState({ ...base, lens: { on: true, rUm: 5, allFrames: true } }))), meta, t2)
    expect(seen).toEqual([{ on: true, rUm: 5, allFrames: true }])
  })

  it('falls back to viewer layers matched by channel name', () => {
    const vs: ViewerViewState = {
      layers: {
        DAPI: { contrast_limits: [10, 100], visible: false, colormap: '#abcdef' },
        NOTFOUND: { contrast_limits: [1, 1] },
      },
      dims: { current_step: [8, 2] },
    }
    const { target, calls } = mkTarget()
    applyViewState(vs, meta, target)
    // Only DAPI matched. GFP has no entry → no call for it.
    const dapi = calls.channel.find(x => x.c === 0)!
    expect(dapi.patch.lo).toBe(10); expect(dapi.patch.hi).toBe(100)
    expect(dapi.patch.visible).toBe(false); expect(dapi.patch.hex).toBe('#abcdef')
    expect(calls.channel.find(x => x.c === 1)).toBeUndefined()   // GFP has no viewer entry — skipped
    expect(calls.t).toBe(8)
  })

  it('restores a channel colour a napari-era file saved by name', () => {
    const hexOf = (colormap: string) => {
      const { target, calls } = mkTarget()
      applyViewState({ layers: { DAPI: { contrast_limits: [1, 2], colormap } } }, meta, target)
      return calls.channel.find(x => x.c === 0)!.patch.hex
    }
    expect(hexOf('magenta')).toBe('#ff00ff')
    expect(hexOf('bop orange')).toBe('#ff7f0e')
    expect(hexOf('gray')).toBe('#d4d4d4')       // the picker's gray, not white
    expect(hexOf('viridis')).toBeUndefined()    // no single hue: the channel keeps its colour
  })

  // What the viewer puts on each channel under Distinct colours (null = the toggle's own hue).
  const four = mkMeta(['a', 'b', 'c', 'd'].map(name => ({ name, lo: 0, hi: 1, visible: true, lut: [[0, 0, 0], [1, 1, 1]] })))
  const shown = (vs: ViewerViewState) => {
    const { target, calls } = mkTarget()
    applyViewState(JSON.parse(JSON.stringify(vs)), four, target)
    return calls.channel.map(x => restoredChannelHex(x.patch, x.c))
  }
  // the file the napari bridge wrote: entries in channel order, no names, no `layers`
  const napari = (...maps: string[]): ViewerViewState => ({
    Image: maps.map(colormap => ({ opacity: 1, blending: 'additive', visible: true, gamma: 1, contrast_limits: [5, 60], colormap })),
    dims: { current_step: [42, 6, 255, 255] },
  } as ViewerViewState)
  const resave = (hexes: (string | null)[], distinct: boolean) => captureViewState({
    meta: four, distinct, cam: CAM, mode: 'plane', zPlane: 0, zRange: [0, 1], t: 0, valueName: '',
    channels: hexes.map((h, c) => ({ ...four.channels[c], lut: [[0, 0, 0], [1, 3, 5].map(i => parseInt((h ?? '#123456').slice(i, i + 2), 16) / 255)] })),
  })

  it('restores the colours of a napari file, by channel order', () => {
    expect(shown(napari('cyan', 'cyan', 'magenta', 'yellow'))).toEqual(['#00ffff', '#00ffff', '#ff00ff', '#ffff00'])
    // red / green / blue were saved colours too, not this viewer's toggle
    expect(shown(napari('red', 'green', 'blue', 'gray'))).toEqual(['#ff0000', '#00ff00', '#0000ff', '#d4d4d4'])
    // fewer entries than channels: the server ignores the list too
    expect(shown(napari('cyan', 'cyan'))).toEqual([])
  })

  it('keeps them when the viewer has saved the image and it is opened again', () => {
    for (const maps of [['cyan', 'cyan', 'magenta', 'yellow'], ['red', 'green', 'blue', 'gray']]) {
      const first = shown(napari(...maps))
      expect(shown(resave(first, true))).toEqual(first)
    }
  })

  it('leaves a colour the toggle or the server set to the toggle', () => {
    expect(shown(resave(SERVER_DEFAULT_HEXES, false))).toEqual([null, null, null, null])
    expect(shown(resave(['#00ff00', '#ff00ff', '#00ffff', '#ff7f0e'], true))).toEqual([null, null, null, null])
  })

  it('knows the colours the server gives an image without saved ones', () => {
    const names = [...IMAGE_RENDER.match(/const DEFAULT_CMAPS = \[(.*)\]/)![1].matchAll(/"(\w+)"/g)].map(m => m[1])
    expect(names.map(n => viewerColormapHex(n))).toEqual(SERVER_DEFAULT_HEXES)
  })

  // channels under Distinct (all #123456 here), opened with what the server sent for the file
  const opened = (vs: ViewerViewState, luts: number[][][], contrastSource: 'viewer' | 'sampled' = 'viewer') => {
    const m = { ...mkMeta(luts.map((_, c) => ({ name: `c${c}`, lo: 0, hi: 1, visible: true, lut: lutFromHex('#123456') }))), contrastSource }
    restoreChannelLook(vs, m, luts)
    return m.channels.map(ch => ch.lut)
  }

  it('shows a napari file in the exact colours the server resolved, not the picker’s near ones', () => {
    // CMAP_RGB (image_render.jl)
    const luts = ['#20adf8', '#f8ad20', '#ffffff', '#ff00ff'].map(lutFromHex)
    const file = napari('bop blue', 'bop orange', 'gray', 'magenta')
    expect(opened(file, luts)).toEqual(luts)
    // the server could not read the list: its LUTs are defaults, the names still say the colour
    expect(opened(file, luts, 'sampled').map(channelHexFrom)).toEqual(['#1e6fff', '#ff7f0e', '#d4d4d4', '#ff00ff'])
    // napari's own stops, however many, when they fade from black
    const saved = { Image: [{ colormap: 'bop purple', colormap_lut: [[0, 0, 0, 1], [0.29, 0.063, 0.29, 1], [0.58, 0.125, 0.58, 1]] }] }
    expect(opened(saved, [[[0, 0, 0], [0.29, 0.063, 0.29], [0.58, 0.125, 0.58]]])).toEqual([[[0, 0, 0], [0.29, 0.063, 0.29], [0.58, 0.125, 0.58]]])
  })

  it('takes the name, not the white the server sends for a name it does not know', () => {
    const white = [0, 1, 2, 3].map(() => lutFromHex('#ffffff'))
    expect(opened(napari('I Blue', 'I Red', 'I Green', 'viridis'), white).map(channelHexFrom))
      .toEqual(['#0000ff', '#ff0000', '#00ff00', '#123456'])
    const table = IMAGE_RENDER.match(/const CMAP_RGB = Dict\(([\s\S]*?)\n\)/)![1]
    expect([...table.matchAll(/"([^"]+)"\s*=>/g)].map(m => m[1])).toEqual(SERVER_COLORMAP_NAMES)
  })

  it('keeps a multi-colour ramp whole: opened, saved by the viewer, opened again', () => {
    const ramps = { viridis: [[0.27, 0, 0.33], [0.13, 0.57, 0.55], [0.99, 0.91, 0.14]], gray_r: [[1, 1, 1], [0, 0, 0]], 'I Blue': [[1, 1, 1], [0, 0, 1]] }
    const luts = Object.values(ramps)
    const file = { Image: Object.entries(ramps).map(([colormap, colormap_lut]) => ({ colormap, colormap_lut })) }
    expect(opened(file, luts)).toEqual(luts)
    const m = mkMeta(luts.map((lut, c) => ({ name: `c${c}`, lo: 0, hi: 1, visible: true, lut })))
    const saved = captureViewState({ meta: m, channels: m.channels, distinct: true, cam: CAM, mode: 'plane',
                                     zPlane: 0, zRange: [0, 0], t: 0, valueName: '' })
    expect(opened(JSON.parse(JSON.stringify(saved)), luts)).toEqual(luts)
    // the one colour it goes by elsewhere is never an invisible black
    expect(saved.webgpu!.channels.map(ch => ch.hex)).toEqual(['#fce824', '#ffffff', '#0000ff'])
    // a plain colour is saved as its hex alone
    expect(resave(['#abcdef'], true).webgpu!.channels[0]).not.toHaveProperty('lut')
  })

  it('puts the lens channels back', () => {
    const m = mkMeta([0, 1].map(c => ({ name: `c${c}`, lo: 0, hi: 1, visible: true, lut: lutFromHex('#123456') })))
    const vs = captureViewState({ meta: m, cam: CAM, mode: 'plane', zPlane: 0, zRange: [0, 0], t: 0, valueName: '',
                                  channels: [m.channels[0], { ...m.channels[1], lens: true }] })
    restoreChannelLook(vs, m, m.channels.map(ch => ch.lut))
    expect(m.channels.map(ch => !!ch.lens)).toEqual([false, true])
  })

  it('puts a picked colour back and leaves the rest to the toggle', () => {
    const vs = resave(['#abcdef', '#00ff00', '#00ffff', '#ff00ff'], false)
    const luts = ['#abcdef', '#00ff00', '#00ffff', '#ff00ff'].map(lutFromHex)
    expect(opened(vs, luts).map(channelHexFrom)).toEqual(['#abcdef', '#123456', '#123456', '#ff00ff'])
  })

  it('the viewer restores colours and lens channels before it builds a renderer, so tiled images get them too', () => {
    const load = VIEWER_WINDOW.slice(VIEWER_WINDOW.indexOf('async function loadVersion('))
    const at = load.indexOf('restoreChannelLook(')
    expect(at).toBeGreaterThan(load.indexOf('applyChannelColours(m, true)'))
    expect(at).toBeLessThan(load.indexOf('await reallocate(false)'))
  })

  it('null/undefined viewState is a no-op', () => {
    const { target, calls } = mkTarget()
    applyViewState(null, meta, target)
    applyViewState(undefined, meta, target)
    expect(calls.channel).toHaveLength(0)
    expect(calls.cam).toBeNull()
  })
})

describe('propsUrl', () => {
  it('omits valueName when empty', () => {
    expect(propsUrl({ projectUid: 'p', imageUid: 'i' })).toBe('/api/viewer/props?projectUid=p&imageUid=i')
  })
  it('includes valueName when set', () => {
    expect(propsUrl({ projectUid: 'p', imageUid: 'i', valueName: 'v' }))
      .toBe('/api/viewer/props?projectUid=p&imageUid=i&valueName=v')
  })
})
