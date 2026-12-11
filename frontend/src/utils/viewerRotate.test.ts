// The viewer's quarter-turn Rotate (`OrbitCamera.roll`, `rotateQuarter`). Expected values come from
// what a clockwise turn of a picture IS — the image's top-left corner goes to the screen's top-right —
// not from the code's own output.
import { describe, it, expect } from 'vitest'
import {
  rotateQuarter, cameraBasis, fitCamera, orbitDrag, VIEW_HALF_ANGLE, type OrbitCamera, type ViewerMeta,
} from './volumeViewer'
import { screenToImagePx, screenToL0, l0RectToScreen, cameraViewL0 } from './viewerPick'
import { buildViewState, applyViewStateToBrowser } from './viewer/viewState'
import { imageTileGrid, screenTileIds } from './landscape'
import { cellLabel } from './gridOverlay'

const meta = (nX: number, nY: number): ViewerMeta => ({
  nT: 1, nC: 1, nZ: 1, nX, nY, bytesPerVoxel: 2, slabBytes: nX * nY * 2,
  contrastSource: 'sampled', voxelUm: [1, 1, 1],
  calibrated: { xy: true, z: false, t: false }, spaceUnit: null, frameIntervalMin: null,
  channels: [{ name: 'a', lo: 0, hi: 10, visible: true, lut: [[0, 0, 0], [1, 0, 0]] }],
})

// A 100 × 100 px canvas showing exactly 100 µm of height: 1 µm (= 1 image px) per canvas px.
const W = 100, H = 100
const oneToOne = (over: Partial<OrbitCamera> = {}): OrbitCamera =>
  ({ yaw: 0, pitch: 0, dist: 50 / VIEW_HALF_ANGLE, panX: 0, panY: 0, ...over })

const near = (a: number[], b: number[]) => a.forEach((v, i) => expect(v).toBeCloseTo(b[i], 6))

describe('a clockwise quarter turn moves the image corners round the screen clockwise', () => {
  const m = meta(100, 100)
  const cam = rotateQuarter(oneToOne(), 1)
  const at = (x: number, y: number) => {
    const s = l0RectToScreen({ x0: x, y0: y, x1: x, y1: y }, cam, m, W, H)
    return [s.x, s.y]
  }
  it('top-left → top-right, top-right → bottom-right, bottom-right → bottom-left', () => {
    near(at(0, 0), [100, 0])
    near(at(100, 0), [100, 100])
    near(at(100, 100), [0, 100])
    near(at(0, 100), [0, 0])
  })
  it('a click picks the pixel that is drawn there', () => {
    // screen top-left now shows the image's bottom-left corner
    const p = screenToImagePx(1, 1, W, H, cam, m)
    expect([p.x, p.y]).toEqual([1, 99])   // 1 px right = 1 row up from the bottom
    near(screenToL0(100, 0, cam, m, W, H), [0, 0])
  })
  it('anticlockwise is the inverse, and four turns are none', () => {
    const back = rotateQuarter(cam, -1)
    near(screenToL0(0, 0, back, m, W, H), [0, 0])
    let c = oneToOne({ panX: 7, panY: -3 })
    for (let i = 0; i < 4; i++) c = rotateQuarter(c, 1)
    near([c.panX, c.panY, c.roll ?? 0], [7, -3, 0])
  })
})

describe('the turn keeps the point at screen centre', () => {
  it('a panned view still centres on the same image pixel after turning', () => {
    const m = meta(100, 100)
    const panned = oneToOne({ panX: 20, panY: 10 })        // centre = image (70, 40)
    const before = screenToL0(W / 2, H / 2, panned, m, W, H)
    near(before, [70, 40])
    for (const q of [1, 2, 3, -1]) near(screenToL0(W / 2, H / 2, rotateQuarter(panned, q), m, W, H), before)
  })
})

describe('the visible image rectangle on its side', () => {
  it('a 200 × 100 canvas turned 90° shows 100 image columns by 200 rows', () => {
    const m = meta(400, 400)
    const cam = rotateQuarter(oneToOne(), 1)
    const v = cameraViewL0(cam, m, 200, 100)
    near([v.x1 - v.x0, v.y1 - v.y0], [100, 200])
  })
  it('fitCamera fits the image width to the canvas height when sideways', () => {
    // 200 µm wide, 50 µm tall, square canvas: unturned the width limits (half-height 100);
    // turned it is the width that must fit the height — the same 100 here, so use a wide canvas
    const ext: [number, number, number] = [200, 50, 1]
    const flat = fitCamera(ext, 4)          // canvas 4:1 — height binds at 50 → halfH 25
    const side = fitCamera(ext, 4, false, Math.PI / 2)   // 200 must fit the height → halfH 100
    expect(side.dist / flat.dist).toBeCloseTo(4, 6)
    expect(side.roll).toBeCloseTo(Math.PI / 2, 12)
  })
})

describe('cameraBasis with a roll', () => {
  it('face-on, 90° clockwise: screen right is what was screen up (world −y)', () => {
    const { right, up } = cameraBasis(0, 0, Math.PI / 2)
    near(right, [0, -1, 0])
    near(up, [-1, 0, 0])
  })
})

describe('3D drag follows the turned picture', () => {
  it('dragging right on a picture turned 90° clockwise tips it as an unturned drag UP would', () => {
    const turned = orbitDrag(rotateQuarter(oneToOne(), 1), 10, 0, 100)
    const plain = orbitDrag(oneToOne(), 0, -10, 100)
    near([turned.yaw, turned.pitch], [plain.yaw, plain.pitch])
  })
})

describe('recording: the view state carries the turn', () => {
  const m = meta(100, 80)
  it('angles[2] is the turn in degrees and centre is the image pixel at screen centre', () => {
    const cam = rotateQuarter(oneToOne({ panX: 10, panY: 0 }), 1)   // centre image (60, 40)
    const vs = buildViewState({ cam, meta: m, t: 0, zPlane: 0, zLoaded: [0, 0], ndisplay: 2,
                                canvasW: W, canvasH: H, viewHalfAngle: VIEW_HALF_ANGLE })
    expect(vs.camera.angles[2]).toBe(90)
    near([vs.camera.center[2], vs.camera.center[1]], [60, 40])
    const back = applyViewStateToBrowser({ vs, meta: m, currentCam: oneToOne(), canvasH: H,
                                           viewHalfAngle: VIEW_HALF_ANGLE }).cam
    near([back.panX, back.panY, back.roll ?? 0, back.dist], [cam.panX, cam.panY, Math.PI / 2, cam.dist])
  })
})

describe('AI landscape on a turned view: backend image tiles land on the screen tiles showing them', () => {
  it('90° clockwise, 2 × 3 screen grid: the image top-left tile is the screen top-right one', () => {
    expect(imageTileGrid(2, 3, 1)).toEqual({ rows: 3, cols: 2 })
    const m = screenTileIds(2, 3, 1)
    expect(m.get(cellLabel(0, 0))).toBe(cellLabel(0, 2))
    expect(m.get(cellLabel(2, 0))).toBe(cellLabel(0, 0))   // image bottom-left → screen top-left
  })
  it('every quarter: the image tile under each screen tile centre is the one mapped there', () => {
    const md = meta(300, 300)
    const cw = 300, ch = 200, rows = 2, cols = 3
    for (const q of [0, 1, 2, 3]) {
      const cam = rotateQuarter(oneToOne({ panX: 13, panY: -7 }), q)
      const view = cameraViewL0(cam, md, cw, ch)
      const img = imageTileGrid(rows, cols, q)
      const toScreen = screenTileIds(rows, cols, q)
      for (let r = 0; r < rows; r++) for (let c = 0; c < cols; c++) {
        const [x, y] = screenToL0((c + 0.5) * cw / cols, (r + 0.5) * ch / rows, cam, md, cw, ch)
        const ci = Math.floor((x - view.x0) / ((view.x1 - view.x0) / img.cols))
        const ri = Math.floor((y - view.y0) / ((view.y1 - view.y0) / img.rows))
        expect(toScreen.get(cellLabel(ri, ci))).toBe(cellLabel(r, c))
      }
    }
  })
})
