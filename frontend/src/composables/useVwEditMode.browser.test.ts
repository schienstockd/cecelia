// Edit bound to the viewer's view state: where a pointer lands on the mask, when a mask can't be edited,
// and which edits refetch it.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { createApp, nextTick, ref, shallowRef, type App } from 'vue'
import { createPinia, setActivePinia } from 'pinia'
import { useWsStore } from '../stores/ws'
import { extentUm, fitCamera, type OrbitCamera, type ViewerMeta } from '../utils/volumeViewer'
import { at, srv, state, useLabelEditServer } from '../test/browser/labelEditServer'
import { useVwTrackChanges } from './useVwTrackChanges'
import { useVwEditMode } from './useVwEditMode'

describe('Edit in the viewer window', () => {
  useLabelEditServer()
  let app: App, canvas: HTMLCanvasElement, heard: ((d: Record<string, unknown>) => void)[]
  beforeEach(() => {
    canvas = document.createElement('canvas')
    Object.assign(canvas.style, { position: 'fixed', left: '10px', top: '20px', width: '200px', height: '160px' })
    document.body.append(canvas)
  })
  afterEach(() => { app.unmount(); canvas.remove() })

  async function open(over: Partial<ViewerMeta> = {}) {
    const m = { nT: 1, nC: 1, nZ: 5, nX: 100, nY: 80, bytesPerVoxel: 2, slabBytes: 16000, contrastSource: 'sampled',
      voxelUm: [1, 1, 1], calibrated: { xy: true, z: false, t: false }, spaceUnit: null, frameIntervalMin: null,
      channels: [], ...over } as unknown as ViewerMeta
    const w = {
      meta: ref<ViewerMeta | null>(m), cam: ref<OrbitCamera>(fitCamera(extentUm(m, 1), 200 / 160)),
      mode: ref<'plane' | 'volume'>('plane'), zWindowActive: ref(false), on: ref(true), other: false, leave: vi.fn(),
    }
    let e!: ReturnType<typeof useVwEditMode>
    const pinia = createPinia(); setActivePinia(pinia)
    heard = []
    vi.spyOn(useWsStore(), 'on').mockImplementation((type, f) => { if (type === 'labels:edited') heard.push(f) })
    app = createApp({ setup() {
      e = useVwEditMode({
        projectUid: 'p', imageUid: 'i', on: w.on, t: ref(0), z: ref(2), shown: () => true, meta: w.meta, cam: w.cam,
        canvas: shallowRef(canvas), canvasSize: ref({ w: 200, h: 160 }), mode: w.mode, labelName: ref('Tcells'),
        zWindowActive: w.zWindowActive, otherMask: () => w.other, slabLevel: ref(0), setZ: () => {}, setT: () => {}, changes: useVwTrackChanges({ projectUid: 'p', imageUid: 'i', seqs: () => undefined }), onTracks: () => {}, renderNX: ref(100), renderNY: ref(80),
        redraw: () => {}, leave: w.leave, imageName: () => 'movie',
      })
      return () => null
    } })
    app.use(pinia).mount(document.createElement('div'))
    await vi.waitFor(() => expect(e.state.value).toBeTruthy())
    return { e, w }
  }

  it('the overlay puts the pixel under the pointer back under the pointer', async () => {
    const { e, w } = await open()
    w.cam.value = { ...w.cam.value, pan: [7, -4] } as OrbitCamera
    e.setTool('draw')
    e.down(at(10 + 60, 20 + 45))
    const [x, y] = e.stroke.value!.pts[0], [a, b, c, d, ox, oy] = e.matrix.value!
    expect(a * x + c * y + ox).toBeCloseTo(60, 3)
    expect(b * x + d * y + oy).toBeCloseTo(45, 3)
  })
  it('Alt turns the brush into an eraser until it is let go', async () => {
    const { e } = await open()
    e.setTool('paint'); e.move(at(80, 80))
    expect(e.brushAt.value).toMatchObject({ erase: false })
    e.onKey(new KeyboardEvent('keydown', { key: 'Alt', altKey: true }))
    expect(e.brushAt.value?.erase).toBe(true)
    window.dispatchEvent(new KeyboardEvent('keyup', { key: 'Alt' }))
    expect(e.brushAt.value?.erase).toBe(false)
  })
  it('says why a mask cannot be edited', async () => {
    const { e, w } = await open({ labelDims: { Tcells: { nX: 100, nY: 80, nZ: 5 } } })
    expect(e.blocked.value).toBe('')
    w.zWindowActive.value = true
    expect(e.blocked.value).toContain('±')
    w.zWindowActive.value = false
    w.meta.value = { ...w.meta.value!, labelDims: { Tcells: { nX: 90, nY: 80, nZ: 5 } } }
    expect(e.blocked.value).toContain('another image version')
    expect(e.hint.value).toBe('')
  })
  it('leaves Edit when anything switches the view to 3D', async () => {
    const { w } = await open()
    w.mode.value = 'volume'; await nextTick()
    expect(w.leave).toHaveBeenCalledOnce()
  })
  it('an edit elsewhere moves this image\'s mask forward, never back', async () => {
    const { w } = await open()
    const push = (over: object) => heard.forEach(f => f({ projectUid: 'p', imageUid: 'i', ...state(), ...over }))
    push({ seq: 9 }); expect(w.meta.value!.labelEditSeqs).toEqual({ Tcells: 9 })
    push({ seq: 6 }); expect(w.meta.value!.labelEditSeqs).toEqual({ Tcells: 9 })
    push({ seq: 20, imageUid: 'other' }); expect(w.meta.value!.labelEditSeqs).toEqual({ Tcells: 9 })
    expect(srv.sent.filter(b => b.action !== 'open')).toEqual([])
  })
})
