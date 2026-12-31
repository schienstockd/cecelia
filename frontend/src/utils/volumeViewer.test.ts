import { describe, it, expect } from 'vitest'
import {
  slabUrl, metaUrl, parseSlabShape, slabShapeError, extentUm, lutTextureBytes, sampleLut, compositeRgba,
  fitCamera, carryCamera, orbitDrag, orbitZoom, contrastFromSlab, slabMax, slabView, contrastCeiling,
  slabZ, loadedPlanes, heldPlanes, canMovePlanesInPlace, zControlsForLoaded, visibleExtentUm, pickTileLevel, pickVolumeLevel, labelDimsMismatch, labelLevelsShort, shownStoresChanged, changedStores, refreshMetaInPlace, LABEL_BPV,
  shouldUseBricks, CACHE_BUDGET_BYTES,
  MAX_CHANNELS, LUT_STOPS, VIEW_HALF_ANGLE, TILE_LOD_HYST_LOG2,
  type ViewerMeta,
} from './volumeViewer'

const meta = (over: Partial<ViewerMeta> = {}): ViewerMeta => ({
  nT: 10, nC: 2, nZ: 4, nX: 5, nY: 3, bytesPerVoxel: 2, slabBytes: 5 * 3 * 4 * 2,
  contrastSource: 'sampled', voxelUm: [0.5, 0.5, 2],
  calibrated: { xy: true, z: true, t: true }, spaceUnit: null, frameIntervalMin: 2,
  channels: [
    { name: 'a', lo: 0, hi: 10, visible: true, lut: [[0, 0, 0], [1, 0, 0]] },
    { name: 'b', lo: 1, hi: 20, visible: false, lut: [[0, 0, 0], [0, 1, 0]] },
  ],
  ...over,
})

describe('compositeRgba — the overview thumbnail', () => {
  const ch = (lut: number[][], over = {}) => ({ name: 'x', lo: 0, hi: 10, visible: true, lut, ...over })
  it('draws each channel through its whole ramp and adds them', () => {
    // gray_r: white at the low end, black at the high end
    expect([...compositeRgba([[0, 10]], [ch([[1, 1, 1], [0, 0, 0]])], 2)]).toEqual([255, 255, 255, 255, 0, 0, 0, 255])
    const red = ch([[0, 0, 0], [1, 0, 0]]), green = ch([[0, 0, 0], [0, 1, 0]])
    expect([...compositeRgba([[10], [99]], [red, green], 1)]).toEqual([255, 255, 0, 255])
    expect([...compositeRgba([[10], [10]], [red, { ...red, visible: false }], 1)]).toEqual([255, 0, 0, 255])
  })
})

describe('slab + meta urls', () => {
  it('live labels: live=1 plus a per-refresh cache-buster, and preview wins over live', () => {
    const u = new URL(slabUrl({ projectUid: 'P', imageUid: 'I', t: 0, c: 0, labels: 'flowKat',
                                live: true, liveId: 7 }), 'http://x')
    expect(u.searchParams.get('live')).toBe('1')
    expect(u.searchParams.get('_lv')).toBe('7')
    expect(u.searchParams.get('liveSince')).toBeNull()
    const since = new URL(slabUrl({ projectUid: 'P', imageUid: 'I', t: 0, c: 0, labels: 'flowKat',
                                    live: true, liveSince: '2026-10-11T04:56:00.000Z' }), 'http://x')
    expect(since.searchParams.get('liveSince')).toBe('2026-10-11T04:56:00.000Z')
    const both = new URL(slabUrl({ projectUid: 'P', imageUid: 'I', t: 0, c: 0, labels: 'flowKat',
                                   preview: true, live: true, liveSince: 'x' }), 'http://x')
    expect(both.searchParams.get('live')).toBeNull()
    expect(both.searchParams.get('liveSince')).toBeNull()
    // no labels → no live flag (it is a mask-only mode)
    expect(slabUrl({ projectUid: 'P', imageUid: 'I', t: 0, c: 0, live: true })).not.toContain('live=')
  })

  it('a scratch image layer: scratch + scratchImage on an image read only; an AF preview or a mask read wins', () => {
    const base = { projectUid: 'P', imageUid: 'I', t: 0, c: 1, scratch: 'sess', scratchImage: 'dn', scratchId: 4 }
    const u = new URL(slabUrl(base), 'http://x')
    expect([u.searchParams.get('scratch'), u.searchParams.get('scratchImage'), u.searchParams.get('_sv')])
      .toEqual(['sess', 'dn', '4'])
    expect(u.searchParams.get('c')).toBe('1')       // the source channel, a no-op on the channel-less store
    const af = new URL(slabUrl({ ...base, preview_af: true, sourceChannel: 1, previewValueName: 'af' }), 'http://x')
    expect(af.searchParams.get('preview_af')).toBe('1')
    expect(af.searchParams.get('scratchImage')).toBeNull()
    const mask = new URL(slabUrl({ ...base, labels: 'cells' }), 'http://x')
    expect(mask.searchParams.get('scratchImage')).toBeNull()
  })

  it('omits valueName when the active version is wanted', () => {
    const u = slabUrl({ projectUid: 'P', imageUid: 'I', t: 3, c: 1 })
    expect(u).toContain('t=3'); expect(u).toContain('c=1')
    expect(u).not.toContain('valueName')
    // identity by default: compression is the client's call, and loopback does not want it
    expect(u).toContain('enc=identity')
  })
  it('carries an explicit version and encoding', () => {
    const u = slabUrl({ projectUid: 'P', imageUid: 'I', valueName: 'corrected', t: 0, c: 0, enc: 'zstd' })
    expect(u).toContain('valueName=corrected'); expect(u).toContain('enc=zstd')
  })
  it('escapes what it puts in the query', () => {
    expect(metaUrl({ projectUid: 'a b', imageUid: 'c&d' })).toBe(
      '/api/viewer/meta?projectUid=a+b&imageUid=c%26d')
  })
})

describe('slabShapeError — the guard against rendering the wrong thing', () => {
  const m = meta()
  const bytes = m.nX * m.nY * m.nZ * m.bytesPerVoxel
  it('accepts a slab that matches', () => {
    expect(slabShapeError('4,3,5', bytes, m)).toBeNull()
  })
  it('rejects a missing header rather than trusting the body', () => {
    expect(slabShapeError(null, bytes, m)).toMatch(/no X-Slab-Shape/)
  })
  it('rejects a TRANSPOSED slab — same byte count, wrong axes', () => {
    // 5x3x4 has exactly as many voxels as 4x3x5, so a byte-length check alone passes it. This is the
    // failure that renders a believable image of the wrong thing.
    expect(slabShapeError('5,3,4', bytes, m)).toMatch(/was asked for/)
  })
  it('checks against the depth ASKED FOR, not the image depth', () => {
    // In the 2D view one plane is requested, so a full-stack slab is the error — the guard has to know
    // which of the two was asked for, or the plane view rejects every correct response.
    const oneplane = m.nX * m.nY * 1 * m.bytesPerVoxel
    expect(slabShapeError('1,3,5', oneplane, m, 1)).toBeNull()
    expect(slabShapeError('4,3,5', bytes, m, 1)).toMatch(/1x3x5 was asked for/)
    expect(slabShapeError('1,3,5', oneplane, m)).toMatch(/4x3x5 was asked for/)
  })
  it('rejects a truncated body', () => {
    expect(slabShapeError('4,3,5', bytes - 2, m)).toMatch(/expected/)
  })
  it('rejects an unparseable or non-positive header', () => {
    expect(slabShapeError('4,3', bytes, m)).toMatch(/no X-Slab-Shape/)
    expect(slabShapeError('4,0,5', bytes, m)).toMatch(/no X-Slab-Shape/)
    expect(parseSlabShape('a,b,c')).toBeNull()
  })
})

describe('extentUm', () => {
  it('scales each axis by its own voxel size — z is the anisotropic one', () => {
    expect(extentUm(meta())).toEqual([2.5, 1.5, 8])
  })
  it('falls back to voxel counts for an uncalibrated image, so it renders isotropic', () => {
    expect(extentUm(meta({ voxelUm: [1, 1, 1] }))).toEqual([5, 3, 4])
    // a zero (or absent) size must not collapse the axis to nothing
    expect(extentUm(meta({ voxelUm: [0, 0, 0] }))).toEqual([5, 3, 4])
  })
  it('takes the depth LOADED, and never lets it reach zero', () => {
    // 2D loads one plane: the box is one voxel thick, not the whole stack.
    expect(extentUm(meta(), 1)).toEqual([2.5, 1.5, 2])
    // A zero-thickness box makes the ray's entry and exit coincide, the fragment early-outs, and the
    // frame comes back black — so the floor is one plane, not none.
    expect(extentUm(meta(), 0)).toEqual([2.5, 1.5, 2])
  })
})

describe('LUT texture', () => {
  it('lays out one row per channel and leaves the unused rows black', () => {
    const b = lutTextureBytes(meta().channels)
    expect(b.length).toBe(LUT_STOPS * MAX_CHANNELS * 4)
    // channel 0 is a black→red ramp: first stop black, last stop full red
    expect([b[0], b[1], b[2]]).toEqual([0, 0, 0])
    const last0 = (LUT_STOPS - 1) * 4
    expect([b[last0], b[last0 + 1], b[last0 + 2]]).toEqual([255, 0, 0])
    // channel 1 is black→green, on its own row
    const last1 = (LUT_STOPS + LUT_STOPS - 1) * 4
    expect([b[last1], b[last1 + 1], b[last1 + 2]]).toEqual([0, 255, 0])
    // row 2 was never given a channel — black, NOT white. White adds to all three accumulators and
    // washes the composite out, which is exactly how a missing colormap once ruined every render.
    const row2 = 2 * LUT_STOPS * 4
    expect([b[row2], b[row2 + 1], b[row2 + 2]]).toEqual([0, 0, 0])
  })
  it('leaves a channel with no stops black rather than guessing', () => {
    const b = lutTextureBytes([{ name: 'x', lo: 0, hi: 1, visible: true, lut: [] }])
    expect(Array.from(b.slice(0, 4))).toEqual([0, 0, 0, 0])
  })
  it('ignores channels past MAX_CHANNELS instead of overrunning the row budget', () => {
    const many = Array.from({ length: MAX_CHANNELS + 3 }, () =>
      ({ name: 'c', lo: 0, hi: 1, visible: true, lut: [[1, 1, 1], [1, 1, 1]] }))
    expect(lutTextureBytes(many).length).toBe(LUT_STOPS * MAX_CHANNELS * 4)
  })
  it('interpolates between stops, and a white→colour ramp keeps its zero end', () => {
    expect(sampleLut([[0, 0, 0], [1, 0, 0]], 0.5)).toEqual([0.5, 0, 0])
    // viewer's `I *` set runs white→colour; no name table could express it, so the zero end matters
    expect(sampleLut([[1, 1, 1], [0, 0, 1]], 0)).toEqual([1, 1, 1])
    // a 3-stop ramp lands ON the middle stop at the midpoint
    expect(sampleLut([[0, 0, 0], [0, 1, 0], [0, 0, 1]], 0.5)).toEqual([0, 1, 0])
    // out-of-range is clamped, not extrapolated
    expect(sampleLut([[0, 0, 0], [1, 0, 0]], 5)).toEqual([1, 0, 0])
    expect(sampleLut([], 0.5)).toEqual([0, 0, 0])
  })
})

describe('orbit camera', () => {
  const fit = fitCamera([10, 4, 20])
  // What the shader shows at a given distance — the other half of the framing convention. Asserting
  // through this rather than against a number is the point: the constant lives in one place and the
  // tests describe the PROPERTY ("does the image fit"), so retuning it cannot silently unfit the view.
  const halfHeight = (c: { dist: number }) => c.dist * VIEW_HALF_ANGLE
  const halfWidth = (c: { dist: number }, aspect: number) => halfHeight(c) * aspect

  it('opens FACE-ON, so a reset squares the image to the screen', () => {
    // Not a tilt: a tilted default reads as a demo of a renderer, and on a 2D image it renders one
    // plane as a foreshortened sheet. Straight on, the MIP is a plain z-projection.
    expect(fit.yaw).toBe(0)
    expect(fit.pitch).toBe(0)
  })

  it('FILLS the frame — snugly, not zoomed out, in 2D and 3D alike', () => {
    // The bug: fitting off `max(extent) * 1.7` left the image at ~64% of the viewport height and ~55%
    // of its width, i.e. a reset that looked zoomed out.
    for (const aspect of [1, 16 / 9, 0.6]) {
      const c = fitCamera([10, 4, 1], aspect)
      expect(halfWidth(c, aspect)).toBeGreaterThanOrEqual(5)     // the image fits…
      expect(halfHeight(c)).toBeGreaterThanOrEqual(2)
      const slack = Math.min(halfWidth(c, aspect) / 5, halfHeight(c) / 2)
      expect(slack).toBeLessThan(1.1)                            // …and only just, on one axis
    }
  })

  it('picks whichever axis is limiting', () => {
    // A tall image in a wide window is height-limited; a wide image in a tall window is width-limited.
    const wideWindow = fitCamera([4, 10, 1], 2)
    expect(halfHeight(wideWindow)).toBeCloseTo(5 * 1.02)
    const tallWindow = fitCamera([10, 4, 1], 0.5)
    expect(halfWidth(tallWindow, 0.5)).toBeCloseTo(5 * 1.02)
  })

  it('ignores z depth under ORTHOGRAPHIC, where magnification is depth-independent', () => {
    // The 3D fit used the bounding SPHERE, so a deep stack opened zoomed out. Both views fill now.
    expect(fitCamera([10, 4, 200], 1).dist).toBeCloseTo(fitCamera([10, 4, 1], 1).dist)
  })

  it('fits the NEAR face under perspective, not the middle of the volume', () => {
    // Distance is to the box centre but what is on screen is bounded by the front of it, half a depth
    // closer and so magnified. Fitting the centre let the front overflow: 3D filled the width and
    // clipped top and bottom. Asserted through the near-face half-height for the same reason as above —
    // the property, not the number.
    for (const ez of [1, 40, 200]) {
      for (const aspect of [0.5, 1, 2.2]) {
        const c = fitCamera([10, 4, ez], aspect, true)
        const nearHalfH = (c.dist - ez / 2) * VIEW_HALF_ANGLE
        expect(nearHalfH * aspect).toBeGreaterThanOrEqual(5)   // fits…
        expect(nearHalfH).toBeGreaterThanOrEqual(2)
        expect(Math.min((nearHalfH * aspect) / 5, nearHalfH / 2)).toBeLessThan(1.1)   // …only just
      }
    }
  })

  it('backs off by exactly half the depth, so the two projections frame the front face alike', () => {
    // Same framing either way at the face the user is looking at — otherwise the 2D/3D toggle jumps.
    const ortho = fitCamera([10, 4, 60], 1.4)
    const persp = fitCamera([10, 4, 60], 1.4, true)
    expect(persp.dist - ortho.dist).toBeCloseTo(30)
  })

  it('never reaches the pole, where the up vector degenerates and the frame blanks', () => {
    let c = fit
    for (let i = 0; i < 100; i++) c = orbitDrag(c, 0, 1000, 800)
    expect(c.pitch).toBeLessThan(Math.PI / 2)
    let d = fit
    for (let i = 0; i < 100; i++) d = orbitDrag(d, 0, -1000, 800)
    expect(d.pitch).toBeGreaterThan(-Math.PI / 2)
  })
  it('turns the same amount for the same drag whatever the canvas width', () => {
    expect(orbitDrag(fit, 400, 0, 800).yaw).toBeCloseTo(orbitDrag(fit, 800, 0, 1600).yaw)
    // a full canvas width is one full turn
    expect(orbitDrag(fit, 800, 0, 800).yaw - fit.yaw).toBeCloseTo(2 * Math.PI)
  })
  it('keeps zoom inside a band, so the volume cannot be lost off-screen', () => {
    let c = fit
    for (let i = 0; i < 200; i++) c = orbitZoom(c, -1000, fit.dist)
    expect(c.dist).toBeCloseTo(fit.dist * 0.15)
    let f = fit
    for (let i = 0; i < 200; i++) f = orbitZoom(f, 1000, fit.dist)
    expect(f.dist).toBeCloseTo(fit.dist * 6)
  })
  it('zooms multiplicatively, so a notch feels the same at any distance', () => {
    const near = orbitZoom({ ...fit, dist: 10 }, -100, fit.dist).dist / 10
    const far = orbitZoom({ ...fit, dist: 20 }, -100, fit.dist).dist / 20
    expect(near).toBeCloseTo(far)
  })
  it('with a cursor anchor, keeps the world point under the pointer fixed (ImageJ)', () => {
    // World point at the cursor before the zoom must equal the world point at the same cursor
    // after — the pointer should feel glued to whatever it was over. Formula matches the SHADER
    // (`shaders/tile_common.wgsl` `tileNdc`): ndcX = (wx - panX) / halfW, ndcY = -(wy + panY) / halfH, so
    //   wx = panX + ndcX*halfW,  wy = -panY - ndcY*halfH.
    // Panning both non-zero so the wrong sign would show — the first shipped version was
    // consistent with itself at panX = panY = 0 but mirrored the cursor across the origin
    const cam0 = { ...fit, dist: 100, panX: 30, panY: -20 }
    const anchor = { ndcX: -0.7, ndcY: -0.6, aspect: 16 / 9 } // bottom-left of a wide canvas
    const worldAt = (c: typeof cam0) => {
      const halfH = c.dist * VIEW_HALF_ANGLE
      return { x:  c.panX + anchor.ndcX * halfH * anchor.aspect,
               y: -c.panY - anchor.ndcY * halfH }
    }
    const w0 = worldAt(cam0)
    const zin  = orbitZoom(cam0, -200, fit.dist, { min: 0.005, max: 6 }, anchor)
    const zout = orbitZoom(cam0,  200, fit.dist, { min: 0.005, max: 6 }, anchor)
    expect(worldAt(zin).x).toBeCloseTo(w0.x)
    expect(worldAt(zin).y).toBeCloseTo(w0.y)
    expect(worldAt(zout).x).toBeCloseTo(w0.x)
    expect(worldAt(zout).y).toBeCloseTo(w0.y)
  })
  it('zoom in at a bottom-left cursor drags the camera center TOWARD it, not the mirror', () => {
    // Regression pin for "mouse bottom-left, it zooms in top-right". The
    // buggy version inverted panX AND panY. Screen center in world = (panX, -panY). A cursor at
    // screen bottom-left is NDC (-,-). Zoom in ⇒ the pointed-at world moves closer to center ⇒
    // camera center shifts toward the cursor. So panX shifts SAME SIGN as ndcX (both negative here)
    // and -panY shifts SAME SIGN as ndcY_screen = -ndcY_ndc; equivalently panY shifts SAME SIGN
    // as ndcY_ndc — bottom cursor (ndcY<0) ⇒ panY decreases.
    const cam0 = { ...fit, dist: 200, panX: 0, panY: 0 }
    const anchor = { ndcX: -0.8, ndcY: -0.8, aspect: 1 }
    const zin = orbitZoom(cam0, -200, fit.dist, { min: 0.005, max: 6 }, anchor)
    expect(zin.panX).toBeLessThan(0)
    expect(zin.panY).toBeLessThan(0)
  })
  it('without an anchor, zoom does not touch the pan (back-compat)', () => {
    const cam0 = { ...fit, dist: 100, panX: 7, panY: -3 }
    const z = orbitZoom(cam0, -200, fit.dist)
    expect(z.panX).toBe(7)
    expect(z.panY).toBe(-3)
  })
  it('at the band clamp, the anchor does not drift the pan', () => {
    // Otherwise repeated wheel notches at max zoom-out slide the image sideways.
    const cam0 = { ...fit, dist: fit.dist * 6, panX: 0, panY: 0 }
    const anchor = { ndcX: 0.8, ndcY: 0.8, aspect: 1 }
    const z = orbitZoom(cam0, 1000, fit.dist, { min: 0.15, max: 6 }, anchor)
    expect(z.dist).toBe(cam0.dist)
    expect(z.panX).toBe(0)
    expect(z.panY).toBe(0)
  })
})

describe('slabView — dtype-aware wrap around the slab ArrayBuffer', () => {
  // Fixes `RangeError: byte length of Uint16Array should be a multiple of 2` hit on 35uedD
  // (Human_Spleen_Manual_IBEX): bioformats2raw preserved the source's 8-bit dtype, so the store
  // is `|u1` and a `Uint16Array` view over an odd-byte-length response throws. `slabView` reads
  // the same `X-Slab-Bpv` / `meta.bytesPerVoxel` the server already sends and picks the right
  // typed-array constructor.
  it('picks Uint8Array for bpv=1 — a uint8 store\'s bytes are 1 per voxel', () => {
    const buf = new Uint8Array([0, 100, 255, 42]).buffer
    const v = slabView(buf, 1)
    expect(v).toBeInstanceOf(Uint8Array)
    expect(v.length).toBe(4)
    expect(v[0]).toBe(0); expect(v[1]).toBe(100); expect(v[2]).toBe(255); expect(v[3]).toBe(42)
  })
  it('picks Uint16Array for bpv=2 — the default for uint16 stores', () => {
    const src = Uint16Array.of(0, 100, 65535, 42)
    const v = slabView(src.buffer, 2)
    expect(v).toBeInstanceOf(Uint16Array)
    expect(v.length).toBe(4)
    expect(v[2]).toBe(65535)
  })
  it('accepts an odd byte length for bpv=1 — the actual bug repro', () => {
    // A 35uedD-shaped level tile with an odd row × col × 1 byte count that a Uint16 view rejects.
    const odd = new Uint8Array(12977).buffer     // 12977 is odd — the L0 nX on 35uedD
    expect(() => slabView(odd, 1)).not.toThrow()
    expect(() => new Uint16Array(odd)).toThrow()
    expect(slabView(odd, 1).length).toBe(12977)
  })
  it('bpv anything-not-1 falls back to Uint16 — pre-uint8 callers stay identical', () => {
    // Keeps the old code path byte-identical for anyone who hasn't opted in yet (bpv=2, or a stale
    // meta that didn't populate the field).
    const buf = Uint16Array.of(1, 2, 3, 4).buffer
    expect(slabView(buf, 2)).toBeInstanceOf(Uint16Array)
    expect(slabView(buf, 4)).toBeInstanceOf(Uint16Array)  // never seen in practice; kept for defence
    expect(slabView(buf, 0)).toBeInstanceOf(Uint16Array)
  })
  // contrastFromSlab / slabMax were widened to accept the union — the sampling logic doesn't care
  // about the underlying storage width, only about the numeric values.
  it('contrastFromSlab + slabMax work on a Uint8Array without a copy', () => {
    const v = new Uint8Array(4096)
    for (let i = 0; i < v.length; i++) v[i] = 10 + (i % 100)
    v[0] = 0; v[1] = 255                          // one dead pixel, one saturated
    const { lo, hi, max } = contrastFromSlab(v)
    expect(lo).toBeGreaterThanOrEqual(10)
    // Sanity: hi is inside the dtype and never below the bulk range. Under the Wide default
    // (p9999) with 4096 samples, position 4095 IS the last element (the 255), so `hi` sits at the
    // sampled max here — that's the whole point of the Wide default, keep
    // sparse bright signal visible.
    expect(hi).toBeGreaterThan(100)
    expect(hi).toBeLessThanOrEqual(255)
    expect(max).toBeLessThanOrEqual(255)
    expect(slabMax(v)).toBeLessThanOrEqual(255)
    expect(slabMax(v)).toBeGreaterThanOrEqual(10)
  })
})

describe('contrastFromSlab', () => {
  // 2026-09-03: when the middle 99.8% band is a narrow ridge next to a much wider observed range —
  // an empty-ish channel with rare bright signal (500 cells in 100k pixels, 0.5%) — the collapsed-
  // window guard opens `hi` to the sampled max. If the guard is removed, the display maps a
  // knife-edge and every cell saturates. This is the sparse-signal case the whole redesign targets.
  it('opens hi to the sampled max when signal is sparse (the collapsed-window guard)', () => {
    const v = new Uint16Array(100_000)
    for (let i = 0; i < v.length; i++) v[i] = 200                // dense background
    for (let i = 0; i < 500; i++) v[i] = 5_000 + (i * 6)         // 0.5% sparse "cells", 5k..8k
    const { lo, hi } = contrastFromSlab(v)
    expect(lo).toBeGreaterThanOrEqual(199)
    expect(hi).toBeGreaterThanOrEqual(5_000)                     // guard fires → widens to signal
  })
  it('never returns a zero-width window, which would divide by zero in the shader', () => {
    const flat = new Uint16Array(1000).fill(7)
    const { lo, hi } = contrastFromSlab(flat)
    expect(hi).toBeGreaterThan(lo)
  })
  it('subsamples a big slab rather than sorting all of it', () => {
    const big = new Uint16Array(4_000_000)
    for (let i = 0; i < big.length; i++) big[i] = i % 997
    const t0 = performance.now()
    const { hi } = contrastFromSlab(big, 1104, 20_000)
    expect(performance.now() - t0).toBeLessThan(200)
    expect(hi).toBeGreaterThan(900)
  })
  it('does not sample a lattice of COLUMNS when the stride divides the row length', () => {
    // A slab is periodic with period nX. Here only x < 4 carries signal, so a stride that is a
    // multiple of the row length samples background forever and the window comes back empty.
    const row = 200, rows = 20_000
    const v = new Uint16Array(row * rows)
    for (let r = 0; r < rows; r++) for (let x = 0; x < 4; x++) v[r * row + x] = 1000 + x
    // stride from the budget alone would be exactly 200 = the row length → column 0 only
    expect(Math.floor(v.length / 20_000)).toBe(200)
    const { hi } = contrastFromSlab(v, row, 20_000)
    expect(hi).toBeGreaterThan(1000)              // it found the signal past column 0
  })
  // 2026-10-05: a drift-corrected movie is zero-padded where the frames were shifted (~10–25% of a
  // plane on the RkJd6s copy). Counted, those zeros put `lo` at 0 and the ~100-count camera offset
  // rendered mid-ramp — every channel washed out. Fill is not signal; `percentile_spec` agrees.
  it('ignores zero fill (a drift-correction border) when picking lo', () => {
    const v = new Uint16Array(10_000)
    for (let i = 0; i < v.length; i++) v[i] = i < 2_500 ? 0 : 100 + (i % 20)
    const { lo } = contrastFromSlab(v)
    expect(lo).toBeGreaterThanOrEqual(100)
    expect(contrastFromSlab(new Uint16Array(64))).toEqual({ lo: 0, hi: 1, max: 1 })   // all fill
  })
  it('handles an empty slab without throwing', () => {
    expect(contrastFromSlab(new Uint16Array(0))).toEqual({ lo: 0, hi: 1, max: 1 })
  })
  // 2026-09-03: the `topPercent` knob shifts where `hi` lands on a dense channel — the range
  // between p99 and p999 is where the user's tuning lives (each channel picks its own sweet
  // spot). On sparse/empty channels the collapsed-window guard dominates and the knob is a no-op
  // by design. Pin the ORDERING here — this is the one control the Auto popover exposes to the
  // user, so a silent revert of the knob wiring must fail loudly.
  it('the top-percent knob orders hi on a dense channel (tight ≤ balanced ≤ wide)', () => {
    const v = new Uint16Array(20_000)
    for (let i = 0; i < v.length; i++) v[i] = 100 + (i % 10_000)   // dense: 100..10099
    const tight    = contrastFromSlab(v, 1, 200_000, 99.0).hi
    const balanced = contrastFromSlab(v, 1, 200_000, 99.8).hi
    const wide     = contrastFromSlab(v, 1, 200_000, 99.9).hi
    expect(balanced).toBeGreaterThan(tight)
    expect(wide).toBeGreaterThan(balanced)
  })
})

describe('the contrast slider follows the data, not the first frame', () => {
  // The bug: the ceiling came from timepoint 0, so on a movie that brightens you could not open the
  // window far enough to see the later frames — "you can't because it's clipped".
  it('samples the same voxels as the percentiles, so the ceiling cannot land under `hi`', () => {
    const v = new Uint16Array(4096)
    for (let i = 0; i < v.length; i++) v[i] = i % 700
    const stats = contrastFromSlab(v, 64)
    expect(slabMax(v, 64)).toBe(stats.max)
    expect(contrastCeiling(slabMax(v, 64))).toBeGreaterThan(stats.hi)
  })

  it('finds a maximum that sits between the sampled voxels of a coarse walk', () => {
    // A budget forces a stride, and the point of sharing `sampleStride` is that both samplers then
    // agree about which voxels exist at all.
    const v = new Uint16Array(1000)
    v[500] = 9000
    expect(slabMax(v, 7, 1000)).toBe(9000)          // stride 1 — every voxel
    expect(slabMax(new Uint16Array(1000), 7)).toBe(0)
  })

  it('leaves HEADROOM above the brightest voxel, so the window can be opened past saturation', () => {
    expect(contrastCeiling(100)).toBeGreaterThan(100)
    expect(contrastCeiling(545)).toBe(818)
  })

  it('never runs past what the dtype can hold, and never collapses to zero', () => {
    expect(contrastCeiling(60000)).toBe(65535)
    expect(contrastCeiling(200, 1)).toBe(255)
    expect(contrastCeiling(0)).toBe(1)              // an all-black first frame must still be draggable
  })
})

describe('the request is sized by the TEXTURE, not the view mode', () => {
  // The two came apart and the client fetched 326 MB volumes into textures shaped for 8.8 MB planes,
  // which the read-ahead then treated as cheap and queued dozens of.
  it('asks for one plane when the texture holds one plane of a stack', () => {
    expect(slabZ(1, 37, 13)).toEqual({ z: 13 })         // a scalar z drops the dim server-side
  })
  it('asks for the whole stack when the texture holds it', () => {
    expect(slabZ(37, 37, 13)).toEqual({})               // no z at all
  })
  it('asks for the whole stack on a genuinely 2D image, which has no plane to choose', () => {
    expect(slabZ(1, 1, 0)).toEqual({})
  })
  it('asks for a RANGE when the texture is shallower than the stack but deeper than a plane', () => {
    // The cropped 3D view. `zTo` is inclusive, and the count is what has to match the texture.
    expect(slabZ(8, 41, 0, 10)).toEqual({ z: 10, zTo: 17 })
    expect(slabZ(2, 41, 0, 0)).toEqual({ z: 0, zTo: 1 })
  })
  it('slides the range back rather than reading past the end of the stack', () => {
    // The slider's bound and the store's depth disagree for a moment after a version switch, and a
    // range that runs off the end would come back SHORT — a shape the texture is not holding.
    expect(slabZ(8, 41, 0, 40)).toEqual({ z: 33, zTo: 40 })
    expect(slabZ(8, 41, 0, -5)).toEqual({ z: 0, zTo: 7 })
  })
})

describe('zControlsForLoaded — restoring a view state\'s loaded planes', () => {
  it('a range that is plane ± n is the window, clipped at the stack ends like loadedPlanes', () => {
    expect(zControlsForLoaded('volume', 8, [0, 16], 35)).toEqual({ window: { on: true, half: 8 }, depth: null })
    expect(zControlsForLoaded('plane', 2, [0, 10], 35)).toEqual({ window: { on: true, half: 8 }, depth: null })
    expect(zControlsForLoaded('plane', 33, [25, 34], 35)).toEqual({ window: { on: true, half: 8 }, depth: null })
  })
  it('any other 3D range is the Depth crop; a 2D plane is no window', () => {
    expect(zControlsForLoaded('volume', 17, [0, 34], 35)).toEqual({ window: { on: false, half: 0 }, depth: [0, 34] })
    expect(zControlsForLoaded('volume', 5, [10, 20], 35)).toEqual({ window: { on: false, half: 0 }, depth: [10, 20] })
    expect(zControlsForLoaded('plane', 8, [8, 8], 35)).toEqual({ window: { on: false, half: 0 }, depth: null })
  })
  it('clamps a range captured on a deeper stack', () => {
    expect(zControlsForLoaded('volume', 17, [0, 60], 20).depth).toEqual([0, 19])
  })
})

describe('canMovePlanesInPlace — z moves without a reallocate', () => {
  it('slides the ±n window in place while its depth is unchanged', () => {
    // ±2 on a 41-plane stack: plane 14 → 15 keeps 5 planes loaded, so no atlas rebuild per step.
    const before = loadedPlanes('plane', 14, [0, 40], 2, 41)
    const after = loadedPlanes('plane', 15, [0, 40], 2, 41)
    const depth = (r: [number, number]) => r[1] - r[0] + 1
    expect(canMovePlanesInPlace(true, false, depth(after), depth(before))).toBe(true)
  })
  it('a single 2D plane moves in place', () => {
    expect(canMovePlanesInPlace(true, false, 1, 1)).toBe(true)
  })
  it('reallocates when the held depth changes', () => {
    expect(canMovePlanesInPlace(true, false, 3, 5)).toBe(false)
  })
  it('the held window keeps its depth across a stack end, so every step moves in place', () => {
    const depth = (r: [number, number]) => r[1] - r[0] + 1
    for (let z = 0; z < 41; z++) {
      expect(canMovePlanesInPlace(true, false, depth(heldPlanes('plane', z, [0, 40], 2, 41)), 5)).toBe(true)
    }
  })
  it('reallocates on the tile path, before the first allocation, or without setZPlane', () => {
    expect(canMovePlanesInPlace(true, true, 1, 1)).toBe(false)
    expect(canMovePlanesInPlace(true, false, 1, null)).toBe(false)
    expect(canMovePlanesInPlace(false, false, 1, 1)).toBe(false)
  })
})

describe('loadedPlanes — which planes the viewer loads', () => {
  it('is the single plane in 2D and the Depth range in 3D when no window is set', () => {
    expect(loadedPlanes('plane', 13, [2, 30], 0, 41)).toEqual([13, 13])
    expect(loadedPlanes('volume', 13, [2, 30], 0, 41)).toEqual([2, 30])
  })
  it('is zPlane ± n in EITHER mode when a window is set — the Depth range is ignored', () => {
    expect(loadedPlanes('plane', 13, [2, 30], 3, 41)).toEqual([10, 16])
    expect(loadedPlanes('volume', 13, [2, 30], 3, 41)).toEqual([10, 16])
  })
  it('clips the window at the stack ends rather than sliding it off the centre plane', () => {
    expect(loadedPlanes('plane', 0, [0, 40], 2, 41)).toEqual([0, 2])
    expect(loadedPlanes('volume', 40, [0, 40], 2, 41)).toEqual([38, 40])
  })
  it('clamps stale state from a deeper stack so the depth is never < 1', () => {
    expect(loadedPlanes('volume', 0, [50, 60], 0, 41)).toEqual([40, 40])
    expect(loadedPlanes('plane', 99, [0, 0], 0, 41)).toEqual([40, 40])
    expect(loadedPlanes('volume', 0, [30, 10], 0, 41)).toEqual([10, 30])
  })
})

describe('spatial audit — slab URL carries level/x/y, guard is level-aware', () => {
  it('omits level=0, x/y — a timecourse caller produces byte-identical URLs to before the tile route', () => {
    const before = slabUrl({ projectUid: 'P', imageUid: 'I', t: 3, c: 1 })
    const withZero = slabUrl({ projectUid: 'P', imageUid: 'I', t: 3, c: 1, level: 0 })
    expect(withZero).toBe(before)
    expect(before).not.toContain('level')
    expect(before).not.toContain('x=')
  })
  it('carries an explicit level when non-zero', () => {
    const u = slabUrl({ projectUid: 'P', imageUid: 'I', t: 0, c: 0, level: 2 })
    expect(u).toContain('level=2')
  })
  it('carries an XY tile — same pairing as z/zTo', () => {
    const u = slabUrl({ projectUid: 'P', imageUid: 'I', t: 0, c: 0, x: 100, xTo: 199, y: 200, yTo: 299 })
    expect(u).toContain('x=100'); expect(u).toContain('xTo=199')
    expect(u).toContain('y=200'); expect(u).toContain('yTo=299')
    // xTo without x makes no sense — the server would treat lo as 0, but the URL wouldn't say so
    const partial = slabUrl({ projectUid: 'P', imageUid: 'I', t: 0, c: 0, xTo: 199 })
    expect(partial).not.toContain('xTo')
  })
  it('checks the slab against the LEVEL dims, not L0', () => {
    // L0 is 5x3x4; the client picked L1 = 2x1 XY. A slab that matches L1 must pass, and a slab that
    // matches L0 must FAIL — otherwise the coarse-level fetch renders L1 data into an L0 texture.
    const m = meta()
    const l1nx = 2, l1ny = 1
    const okBytes = l1nx * l1ny * m.nZ * m.bytesPerVoxel
    expect(slabShapeError(`4,${l1ny},${l1nx}`, okBytes, m, m.nZ, m.bytesPerVoxel, l1nx, l1ny)).toBeNull()
    expect(slabShapeError('4,3,5', 5 * 3 * 4 * 2, m, m.nZ, m.bytesPerVoxel, l1nx, l1ny))
      .toMatch(/was asked for/)
  })
})

describe('labelLevelsShort — a mask with fewer zoom levels than the image', () => {
  const levels = [0, 1, 2].map(level => ({ level, nX: 8 >> level, nY: 8 >> level, chunkX: 8, chunkY: 8 }))
  it('names both counts when the mask is shallower', () => {
    const m = meta({ levels, labelDims: { shg: { nX: 8, nY: 8, nZ: 1, nLevels: 1 } } })
    expect(labelLevelsShort(m, 'shg')).toEqual({ nLevels: 1, imageLevels: 3 })
  })
  it('passes a mask with the image\'s levels', () => {
    const m = meta({ levels, labelDims: { shg: { nX: 8, nY: 8, nZ: 1, nLevels: 3 } } })
    expect(labelLevelsShort(m, 'shg')).toBeNull()
  })
  it('passes a single-level mask on a single-level image (empty levels)', () => {
    const m = meta({ levels: [], labelDims: { shg: { nX: 8, nY: 8, nZ: 1, nLevels: 1 } } })
    expect(labelLevelsShort(m, 'shg')).toBeNull()
  })
  it('leaves a mask unflagged when the server sent no level count', () => {
    expect(labelLevelsShort(meta({ levels, labelDims: { shg: { nX: 8, nY: 8, nZ: 1 } } }), 'shg')).toBeNull()
  })
})

describe('labelDimsMismatch — flag masks whose L0 doesn\'t fit this image version', () => {
  const m = (over: Partial<ViewerMeta> = {}) => meta({ nX: 434, nY: 418, ...over })
  it('flags a mask whose (nX, nY) differ from the image version', () => {
    const m0 = m({ labelDims: { default: { nX: 441, nY: 420, nZ: 1 } } })
    expect(labelDimsMismatch(m0, 'default')).toBe(true)
  })
  it('does not flag a mask that matches', () => {
    const m0 = m({ labelDims: { default: { nX: 434, nY: 418, nZ: 1 } } })
    expect(labelDimsMismatch(m0, 'default')).toBe(false)
  })
  it('does not flag a mask absent from labelDims (unreadable pyramid)', () => {
    // Server omits a vn whose multiscales metadata could not be read. Better to leave it unflagged
    // than to false-flag it — a broken pyramid is already broken in ways this picker can't fix.
    const m0 = m({ labelDims: {} })
    expect(labelDimsMismatch(m0, 'default')).toBe(false)
  })
  it('does not flag when labelDims is absent entirely (old server)', () => {
    // Kept graceful for a browser talking to a pre-labelDims server: if the payload lacks the
    // field, the picker just doesn't flag anything.
    const m0 = m({})
    expect(labelDimsMismatch(m0, 'default')).toBe(false)
  })
})

describe('pickTileLevel — 2D pan/zoom LOD', () => {
  const withLevels = (levels: Array<{ nX: number; nY: number }>) => meta({
    levels: levels.map((lv, i) => ({ level: i, nX: lv.nX, nY: lv.nY, chunkX: 1024, chunkY: 1024 })),
  })
  it('stays on L0 when there is no pyramid or only one level', () => {
    expect(pickTileLevel(1, meta())).toBe(0)
    expect(pickTileLevel(8, meta())).toBe(0)
    expect(pickTileLevel(8, withLevels([{ nX: 100, nY: 100 }]))).toBe(0)
  })
  it('picks the coarsest level whose native pixel is still <= one device pixel', () => {
    const m = withLevels([{ nX: 800, nY: 800 }, { nX: 400, nY: 400 }, { nX: 200, nY: 200 }])
    expect(pickTileLevel(1, m)).toBe(0)         // 1:1 — full res
    expect(pickTileLevel(1.5, m)).toBe(0)       // slightly zoomed out — still L0
    expect(pickTileLevel(2, m)).toBe(1)         // 2× zoomed out → L1 (2× downsample)
    expect(pickTileLevel(3.9, m)).toBe(1)
    expect(pickTileLevel(4, m)).toBe(2)
    expect(pickTileLevel(16, m)).toBe(2)        // capped at deepest
  })
  it('stays on L0 for zoom < 1 — magnified past 1:1, nothing finer exists', () => {
    const m = withLevels([{ nX: 800, nY: 800 }, { nX: 400, nY: 400 }])
    expect(pickTileLevel(0.5, m)).toBe(0)
    expect(pickTileLevel(0, m)).toBe(0)
  })

  // Hysteresis path — adapted from Kiln (kiln-render/src/streaming/streaming-manager.ts:747-754,
  // MIT-licensed, https://github.com/mpanknin/kiln-render). Boundary at zoom = 2, band up to
  // 2 * 2^HYST ≈ 2.859; anywhere INSIDE the band the finer level wins, OUTSIDE the coarser does.
  describe('hysteresis around integer boundaries — adapted from Kiln SSE selector', () => {
    const m3 = () => withLevels([{ nX: 800, nY: 800 }, { nX: 400, nY: 400 }, { nX: 200, nY: 200 }])
    const boundary = Math.pow(2, 1 + TILE_LOD_HYST_LOG2)  // ~= 2.857
    it('previousLevel undefined / -1 falls back to the classic floor picker', () => {
      const m = m3()
      expect(pickTileLevel(2.5, m)).toBe(1)          // classic picker: floor(log2(2.5)) = 1
      expect(pickTileLevel(2.5, m, undefined)).toBe(1)
      expect(pickTileLevel(2.5, m, -1)).toBe(1)      // sentinel: no textures resident yet
    })
    it('going finer (zoom in) commits immediately — Kiln\'s certain-split branch', () => {
      const m = m3()
      // Sitting on L2, zoom drops below the L1 boundary → commit to L1 immediately, no band.
      expect(pickTileLevel(3.9, m, 2)).toBe(1)
      expect(pickTileLevel(2, m, 2)).toBe(1)         // exactly on the boundary is already finer
      expect(pickTileLevel(1.5, m, 2)).toBe(0)       // drops past two boundaries at once
    })
    it('going coarser is delayed until zoom clears the hysteresis band past the boundary', () => {
      const m = m3()
      // Sitting on L0, wobbling around the L0/L1 boundary at zoom = 2 must NOT flip to L1.
      expect(pickTileLevel(2.0, m, 0)).toBe(0)
      expect(pickTileLevel(2.5, m, 0)).toBe(0)       // still inside the band [2, 2^(1+HYST)]
      expect(pickTileLevel(boundary - 0.001, m, 0)).toBe(0)
      expect(pickTileLevel(boundary + 0.001, m, 0)).toBe(1)  // decisive zoom-out crosses the band
    })
    it('same level in and out is a no-op — no thrash on identical picks', () => {
      const m = m3()
      expect(pickTileLevel(2.5, m, 1)).toBe(1)
      expect(pickTileLevel(1, m, 0)).toBe(0)
    })
    it('bias is asymmetric toward finer — quality regressions cost more than bandwidth wobble', () => {
      // At zoom = 2.5 the raw picker would say L1. If we're already on L0 (finer), we STAY on L0
      // because it looks better; if we're already on L1 (coarser), we stay on L1 (no thrash).
      const m = m3()
      expect(pickTileLevel(2.5, m, 0)).toBe(0)       // stick with finer
      expect(pickTileLevel(2.5, m, 1)).toBe(1)       // no thrash
    })
    it('respects the clamp — a previousLevel beyond nLevels-1 is treated as the deepest', () => {
      const m = m3()   // 3 levels → max = 2
      expect(pickTileLevel(2.5, m, 99)).toBe(1)      // clamps prev to 2, baseline is 1 → finer wins
    })
  })
})

describe('pickVolumeLevel — 3D LOD (viewer-parity: coarsest by default)', () => {
  const withLevels = (n: number) => meta({
    levels: Array.from({ length: n }, (_, i) => ({ level: i, nX: 1000 / (1 << i), nY: 1000 / (1 << i),
                                                    chunkX: 1024, chunkY: 1024 })),
  })
  it('defaults to the DEEPEST level — the answer to the maxBufferSize crash', () => {
    // The user hit "Buffer size (1278131712) exceeds max buffer size limit (268435456)" from a full-res
    // volume of `f8gzA2`. viewer also renders 3D at the coarsest level; Imaris-style octree LOD was
    // wishlisted but never shipped. Deepest by default is the always-correct floor.
    expect(pickVolumeLevel(withLevels(6))).toBe(5)
    expect(pickVolumeLevel(withLevels(1))).toBe(0)
    expect(pickVolumeLevel(meta())).toBe(0)     // no levels array at all → L0
  })
  it('honours an override and clamps it', () => {
    const m = withLevels(4)
    expect(pickVolumeLevel(m, 0)).toBe(0)
    expect(pickVolumeLevel(m, 2)).toBe(2)
    expect(pickVolumeLevel(m, 99)).toBe(3)      // clamped to deepest
    expect(pickVolumeLevel(m, -5)).toBe(0)      // clamped to L0
  })
  // yDfwP7's drift-corrected store: L0 191×163×9 and L1 96×82, 4 channels, 16-bit. Flat 3D Auto
  // used to pin L1 on it, while 2D and brick both reached L0.
  const yDfwP7 = meta({
    nC: 4, nZ: 9, nX: 191, nY: 163, bytesPerVoxel: 2,
    levels: [{ level: 0, nX: 191, nY: 163, chunkX: 191, chunkY: 163 },
             { level: 1, nX: 96, nY: 82, chunkX: 96, chunkY: 82 }],
  })
  const roomy = { maxBufferSize: 4 * 2 ** 30, maxTextureDimension3D: 16384, budgetBytes: 2 * 2 ** 30 }
  it('flat Auto (a fit given) picks the finest level that fits — L0 on a small image', () => {
    expect(pickVolumeLevel(yDfwP7, undefined, roomy)).toBe(0)
    expect(pickVolumeLevel(yDfwP7)).toBe(1)      // brick floor / no adapter yet: unchanged
    expect(pickVolumeLevel(yDfwP7, 1, roomy)).toBe(1)   // a pin still wins
  })
  it('flat Auto steps coarser when a level is over the buffer, budget or 3D-dimension limit', () => {
    const m = withLevels(4)                      // 1000², 500², 250², 125² · nZ 4 · 2 ch · 2 B
    const bytesAt = (nx: number) => nx * nx * 4 * (2 * 2 + LABEL_BPV)
    // f8gzA2's failure shape: L0 over a 256 MB-class buffer → drop until it fits.
    expect(pickVolumeLevel(m, undefined, { ...roomy, maxBufferSize: bytesAt(500) / 0.7 })).toBe(1)
    expect(pickVolumeLevel(m, undefined, { ...roomy, budgetBytes: bytesAt(250) })).toBe(2)
    expect(pickVolumeLevel(m, undefined, { ...roomy, maxTextureDimension3D: 2048 })).toBe(0)
    expect(pickVolumeLevel(m, undefined, { ...roomy, maxTextureDimension3D: 300 })).toBe(2)
    // Channels stack along z: depth × nch over the cap rules every level out → deepest.
    expect(pickVolumeLevel(m, undefined, { ...roomy, maxTextureDimension3D: 7 })).toBe(3)
    expect(pickVolumeLevel(m, undefined, { ...roomy, budgetBytes: 1 })).toBe(3)
  })
})

describe('shouldUseBricks — 3D renderer auto-select from ViewerMeta', () => {
  // Landmarks lifted straight from `~/Downloads/TMP/bench6/*.json` (2026-08-29) — the reference
  // images this predicate has to classify correctly. Update if a new store gets added.
  // Defaults to 'volume' when mode is omitted so old callers keep working.
  it('classifies every reference image the way BRICK_INTEGRATION_PLAN Decision 2 expects', () => {
    // fXgbTl: 31 t × ~47 MB = 1.4 GB total, fits flat's cache 31/31 → flat wins scrub
    expect(shouldUseBricks(meta({
      nT: 31, nC: 4, nZ: 32, nY: 420, nX: 441, bytesPerVoxel: 2,
    }))).toBe(false)
    // Dml3RG: 181 t × ~47 MB = 8.5 GB total, flat caches 4/181 → brick wins TTFF + scrub
    expect(shouldUseBricks(meta({
      nT: 181, nC: 4, nZ: 37, nY: 1039, nX: 1060, bytesPerVoxel: 2,
    }))).toBe(true)
    // f8gzA2: 17 GB per single timepoint, flat can't upload one volume → brick
    expect(shouldUseBricks(meta({
      nT: 1, nC: 25, nZ: 1, nY: 16898, nX: 20329, bytesPerVoxel: 2,
    }))).toBe(true)
    // SispLk: 57 Mpx per plane × 6 levels × movie → brick regardless of exact nT
    expect(shouldUseBricks(meta({
      nT: 50, nC: 4, nZ: 20, nY: 7293, nX: 7848, bytesPerVoxel: 2,
    }))).toBe(true)
  })
  // The 2D case: only one z-plane fetched per t, so per-t cost drops by nZ. Dml3RG in 3D is
  // 59 GB and unambiguously bricks; in 2D it's 1.6 GB and the pick depends on the runtime
  // cache budget (bench10, 2026-09-02: cache 181/181, no re-fetch, TTFF 163 ms on a 2.8 GB
  // effective budget). Explicit budget makes the test honest about what the runtime plumbs.
  it('per-view: with a realistic runtime budget, Dml3RG flips 2D→flat, 3D→brick', () => {
    const dml3rg = meta({ nT: 181, nC: 4, nZ: 37, nY: 1039, nX: 1060, bytesPerVoxel: 2 })
    const runtime = 2_500_000_000    // ~AUTO_CACHE on Chromium (maxBufferSize 4 GB × 0.7 ≈ 2.8)
    expect(shouldUseBricks(dml3rg, 'plane', runtime)).toBe(false)
    expect(shouldUseBricks(dml3rg, 'volume', runtime)).toBe(true)
    // A ±2 window loads 5 planes per t in 2D — 8 GB for the movie, so the 2D view flips to bricks.
    expect(shouldUseBricks(dml3rg, 'plane', runtime, 5)).toBe(true)
    // fXgbTl already fits in 3D → still flat in 2D (both modes are under the budget).
    const fxgbTl = meta({ nT: 31, nC: 4, nZ: 32, nY: 420, nX: 441, bytesPerVoxel: 2 })
    expect(shouldUseBricks(fxgbTl, 'plane', runtime)).toBe(false)
    expect(shouldUseBricks(fxgbTl, 'volume', runtime)).toBe(false)
    // Whole-slide movie (f8gzA2-shape reduced to a tractable nT) — even one PLANE times nT
    // blows the budget → brick both modes. Tile renderer takes over the 2D path elsewhere;
    // that's a separate route decided by `useTiles`, not this predicate.
    const wholeSlide = meta({ nT: 5, nC: 4, nZ: 1, nY: 16898, nX: 20329, bytesPerVoxel: 2 })
    expect(shouldUseBricks(wholeSlide, 'plane', runtime)).toBe(true)
    expect(shouldUseBricks(wholeSlide, 'volume', runtime)).toBe(true)
  })
  it('respects an explicit runtime budget — user Cache size setting flows through', () => {
    // Same store, three budgets, three answers. Dml3RG-2D at 1.6 GB:
    const dml3rgPlane = meta({ nT: 181, nC: 4, nZ: 37, nY: 1039, nX: 1060, bytesPerVoxel: 2 })
    expect(shouldUseBricks(dml3rgPlane, 'plane',   500_000_000)).toBe(true)   // tight → brick
    expect(shouldUseBricks(dml3rgPlane, 'plane', 1_500_000_000)).toBe(true)   // static floor → brick
    expect(shouldUseBricks(dml3rgPlane, 'plane', 2_800_000_000)).toBe(false)  // auto → flat
  })
  it('falls back to the static floor for a zero / NaN / negative budget', () => {
    // A pre-adapter call may pass 0 / NaN — treat as "unknown, use the static floor".
    const dml3rg = meta({ nT: 181, nC: 4, nZ: 37, nY: 1039, nX: 1060, bytesPerVoxel: 2 })
    expect(shouldUseBricks(dml3rg, 'plane', 0)).toBe(true)     // 1.6 GB > 1.5 GB floor
    expect(shouldUseBricks(dml3rg, 'plane', NaN)).toBe(true)
    expect(shouldUseBricks(dml3rg, 'plane', -1)).toBe(true)
  })
  it('gates on total movie bytes, not per-plane pixels', () => {
    // A big-XY image at a SINGLE small-C timepoint that still fits the cache → flat
    expect(shouldUseBricks(meta({
      nT: 1, nC: 1, nZ: 1, nY: 5000, nX: 5000, bytesPerVoxel: 2,
    }))).toBe(false)
    // A tiny-XY image but many timepoints × many channels that overflow the cache → brick
    expect(shouldUseBricks(meta({
      nT: 200, nC: 10, nZ: 40, nY: 200, nX: 200, bytesPerVoxel: 2,
    }))).toBe(true)
  })
  it('handles the threshold boundary without off-by-one', () => {
    // Exactly at the budget → brick (strict >=, so the boundary tips to brick).
    // Build meta whose bytes-per-t divides CACHE_BUDGET_BYTES cleanly.
    const bytesPerT = 1_000_000
    const nT = CACHE_BUDGET_BYTES / bytesPerT       // 1500
    expect(shouldUseBricks(meta({
      nT, nC: 1, nZ: 1, nY: 1000, nX: 500, bytesPerVoxel: 2,       // bytesPerT = 500*1000*1*1*2
    }))).toBe(true)
    expect(shouldUseBricks(meta({
      nT: nT - 1, nC: 1, nZ: 1, nY: 1000, nX: 500, bytesPerVoxel: 2,
    }))).toBe(false)
  })
  it('refuses to route degenerate meta to bricks', () => {
    // A store that hasn't reported dimensions yet must NOT get the renderer swapped under it —
    // the renderer is picked reactively and the flat path is the safer default when the
    // predicate can't decide.
    expect(shouldUseBricks(meta({ nX: 0, nY: 100 }))).toBe(false)
    expect(shouldUseBricks(meta({ nX: 100, nY: 0 }))).toBe(false)
    expect(shouldUseBricks(meta({ nX: NaN, nY: 100 }))).toBe(false)
  })
})

describe('the scale bar is drawn against what is on screen', () => {
  it('is the inverse of the fit, so a reset bar spans the image', () => {
    const extent: [number, number, number] = [400, 300, 10]
    const cam = fitCamera(extent, 4 / 3)
    const [vx, vy] = visibleExtentUm(cam.dist, 4 / 3)
    // 2% of breathing room, on whichever axis is limiting — here the height.
    expect(vy).toBeCloseTo(300 * 1.02)
    expect(vx).toBeCloseTo(300 * 1.02 * (4 / 3))
  })
  it('halves when the camera comes twice as close, so the bar tracks the zoom', () => {
    const [wide] = visibleExtentUm(1000, 1)
    const [close] = visibleExtentUm(500, 1)
    expect(close).toBeCloseTo(wide / 2)
  })
  it('is the one derivation of what is on screen: nothing else multiplies the distance by the half-angle', () => {
    // The scale bar, pan, cursor zoom, picking, the tile viewport/minimap, the LOD zoom and the brick
    // scheduler all need the visible extent. A copy of the expression drifts the day the projection changes.
    const sources = import.meta.glob(['/src/**/*.ts', '/src/**/*.vue', '!/src/**/*.test.ts'],
      { query: '?raw', import: 'default', eager: true }) as Record<string, string>
    const copies = Object.entries(sources).flatMap(([path, src]) =>
      src.split('\n').flatMap((line, i) =>
        /dist\b[^;]*\*\s*(VIEW_HALF_ANGLE|viewHalfAngle|halfAngle)\b/i.test(line) && !/^\s*(\*|\/\/)/.test(line)
          ? [`${path}:${i + 1}`] : []))
    expect(copies).toEqual([expect.stringMatching(/^\/src\/utils\/volumeViewer\.ts:\d+$/)])
  })
})

describe('carryCamera — 2D↔3D keeps the place and the zoom', () => {
  // The shaders' camera() written out literally (brick_common.wgsl / mip_common.wgsl), so the helper's
  // closed-form basis is checked against the WGSL construction rather than against itself.
  const cross = (a: number[], b: number[]) =>
    [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]]
  const centreWorld = (c: { yaw: number; pitch: number; panX: number; panY: number }) => {
    const fwd = [Math.cos(c.pitch) * Math.sin(c.yaw), Math.sin(c.pitch), Math.cos(c.pitch) * Math.cos(c.yaw)]
    const r0 = cross([0, 1, 0], fwd), n = Math.hypot(...r0)
    const right = r0.map(v => v / n), up = cross(right, fwd)
    return [0, 1].map(i => right[i] * c.panX + up[i] * c.panY)
  }
  const band = { min: 0.05, max: 6 }

  it('face-on: pan and fit-relative zoom carry over unchanged', () => {
    const from = { yaw: 0, pitch: 0, dist: 30, panX: 12, panY: -7 }
    const to = { yaw: 0, pitch: 0, dist: 200, panX: 0, panY: 0 }
    const c = carryCamera(from, 100, to, band)
    expect(c.panX).toBeCloseTo(12, 9); expect(c.panY).toBeCloseTo(-7, 9)
    expect(c.dist).toBeCloseTo(60, 9)        // 0.3× fit in → 0.3× fit out
  })

  it('rotated 3D → 2D lands on the world x/y at screen centre, face-on', () => {
    const from = { yaw: 0.7, pitch: -0.4, dist: 50, panX: 9, panY: 5 }
    const c = carryCamera(from, 50, { yaw: 0, pitch: 0, dist: 50, panX: 0, panY: 0 }, band)
    expect(c.yaw).toBe(0); expect(c.pitch).toBe(0)
    const [wx, wy] = centreWorld(from), [cx, cy] = centreWorld(c)
    expect(cx).toBeCloseTo(wx, 9); expect(cy).toBeCloseTo(wy, 9)
  })

  it('zoom is clamped into the target mode\'s wheel band', () => {
    const from = { yaw: 0, pitch: 0, dist: 1, panX: 0, panY: 0 }   // 0.01× fit — deep 2D zoom
    const c = carryCamera(from, 100, { yaw: 0, pitch: 0, dist: 100, panX: 0, panY: 0 }, band)
    expect(c.dist).toBeCloseTo(5, 9)         // 3D floor 0.05× fit
  })
})

describe('shownStoresChanged', () => {
  const revs = { image: 'i1', labels: { nuc: 'n1', cell: 'c1' } }

  it('a task that touched nothing drawn keeps the frame', () => {
    // Gating / measures / clustering on the shown image: same stores, same dims — no reload.
    expect(shownStoresChanged(meta({ storeRevs: revs }), meta({ storeRevs: revs }), 'nuc')).toBe(false)
  })

  it('a new segmentation alone is not a reload — the mask flip reloads on its own', () => {
    const next = { image: 'i1', labels: { ...revs.labels, NSfanU: 's1' } }
    expect(shownStoresChanged(meta({ storeRevs: revs }), meta({ storeRevs: next }), 'nuc')).toBe(false)
  })

  it('a rewrite of a store we draw reloads; of one we do not, does not', () => {
    const relabelled = { image: 'i1', labels: { nuc: 'n2', cell: 'c1' } }
    expect(shownStoresChanged(meta({ storeRevs: revs }), meta({ storeRevs: relabelled }), 'nuc')).toBe(true)
    expect(shownStoresChanged(meta({ storeRevs: revs }), meta({ storeRevs: relabelled }), 'cell')).toBe(false)
    expect(shownStoresChanged(meta({ storeRevs: revs }),
      meta({ storeRevs: { ...revs, image: 'i2' } }), '')).toBe(true)
  })

  it('changed dims reload even with matching fingerprints', () => {
    // Drift-correct reruns recompute the canvas — stale dims trip the slab shape guard.
    expect(shownStoresChanged(meta({ storeRevs: revs }), meta({ nZ: 5, storeRevs: revs }), '')).toBe(true)
  })

  it('missing fingerprints (older server) count as changed', () => {
    expect(shownStoresChanged(meta(), meta({ storeRevs: revs }), '')).toBe(true)
  })
})

describe('changedStores', () => {
  const revs = { image: 'i1', labels: { nuc: 'n1' } }
  it('a new segmentation shown on the open image moves the mask alone', () => {
    // The segmentation-finished case: the channels must stay on the GPU.
    const next = { image: 'i1', labels: { ...revs.labels, DAPI: 'd1' } }
    expect(changedStores(meta({ storeRevs: revs }), meta({ storeRevs: next }), 'DAPI'))
      .toEqual({ image: false, mask: true })
  })
  it('an image rewrite is the image half', () => {
    expect(changedStores(meta({ storeRevs: revs }), meta({ storeRevs: { ...revs, image: 'i2' } }), 'nuc'))
      .toEqual({ image: true, mask: false })
  })
  it('dims or unknown fingerprints reload both', () => {
    expect(changedStores(meta({ storeRevs: revs }), meta({ nX: 9, storeRevs: revs }), 'nuc'))
      .toEqual({ image: true, mask: true })
    expect(changedStores(meta(), meta({ storeRevs: revs }), ''))
      .toEqual({ image: true, mask: false })
  })
})

describe('refreshMetaInPlace', () => {
  it('a segmentation measured while the viewer is open joins the cell tables, and says so', () => {
    // Mask on disk before the measure ran, so nothing drawn changed — the in-place path. Its pops
    // only draw if the viewer re-fetches overlays against the new list.
    const prev = meta({ labelNames: ['cells', 'specks'], cellTableNames: ['cells'] })
    const next = meta({ labelNames: ['cells', 'specks'], cellTableNames: ['cells', 'specks'],
                        labelFiles: { cells: ['halo'] } })
    expect(refreshMetaInPlace(prev, next)).toBe(true)
    expect(prev.cellTableNames).toEqual(['cells', 'specks'])
    expect(prev.labelFiles).toEqual({ cells: ['halo'] })
  })

  it('a mask\'s edit position never moves back: the older reply names a picture the browser still holds', () => {
    const prev = meta({ labelEditSeqs: { a: 5, b: 1 } })
    refreshMetaInPlace(prev, meta({ labelEditSeqs: { a: 4, b: 2, c: 3 } }))
    expect(prev.labelEditSeqs).toEqual({ a: 5, b: 2, c: 3 })
  })

  it('an unchanged list is no reload', () => {
    const prev = meta({ cellTableNames: ['cells', 'specks'] })
    expect(refreshMetaInPlace(prev, meta({ cellTableNames: ['cells', 'specks'] }))).toBe(false)
  })
})

describe('heldPlanes — the planes fetched, which always contain the planes shown', () => {
  it('is loadedPlanes without a window', () => {
    expect(heldPlanes('plane', 7, [0, 40], 0, 41)).toEqual([7, 7])
    expect(heldPlanes('volume', 7, [3, 9], 0, 41)).toEqual([3, 9])
  })
  it('is the window itself away from the ends', () => {
    expect(heldPlanes('plane', 14, [0, 40], 2, 41)).toEqual([12, 16])
  })
  it('slides inwards at a stack end, where the shown window clips', () => {
    expect(loadedPlanes('plane', 1, [0, 40], 3, 41)).toEqual([0, 4])
    expect(heldPlanes('plane', 1, [0, 40], 3, 41)).toEqual([0, 6])
    expect(loadedPlanes('plane', 40, [0, 40], 3, 41)).toEqual([37, 40])
    expect(heldPlanes('plane', 40, [0, 40], 3, 41)).toEqual([34, 40])
  })
  it('never exceeds the stack, and contains the shown planes at every z', () => {
    expect(heldPlanes('plane', 2, [0, 5], 3, 6)).toEqual([0, 5])
    for (const [nZ, half] of [[41, 2], [41, 3], [6, 3], [7, 3], [2, 1]]) {
      for (let z = 0; z < nZ; z++) {
        const [hl, hh] = heldPlanes('volume', z, [0, nZ - 1], half, nZ)
        const [sl, sh] = loadedPlanes('volume', z, [0, nZ - 1], half, nZ)
        expect(hh - hl + 1).toBe(Math.min(2 * half + 1, nZ))
        expect(hl <= sl && sh <= hh && hl >= 0 && hh <= nZ - 1).toBe(true)
      }
    }
  })
})
