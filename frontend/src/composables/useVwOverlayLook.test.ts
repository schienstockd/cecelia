// The overlay look's eyes across a payload refetch (docs/todo/VIEWER_SPLIT_PLAN.md, S3). A refetch of
// the track-cluster pops must keep what the user hid hidden — on the points AND the ribbons, two
// separate bags — and must not hand a deleted pop's eye to a new pop at the same path.
import { describe, expect, it, vi } from 'vitest'
import { createPinia, setActivePinia } from 'pinia'
import { computed, ref, shallowRef } from 'vue'
const getJsonMock = vi.hoisted(() => vi.fn())
vi.mock('../utils/api', async orig => ({ ...(await orig<typeof import('../utils/api')>()), getJson: getJsonMock }))
import { useVwOverlayLook } from './useVwOverlayLook'
import { useSettingsStore } from '../stores/settings'
import { useViewerStore } from '../stores/viewer'
import { eyeKey, popEyeOn } from '../utils/viewer/popEyes'
import { buildPointBufferLayers, trackIdHex, type OverlayPayload } from '../utils/viewerOverlays'
import type { TrackChanges } from '../utils/viewer/trackEdit'
import type { ViewerMeta } from '../utils/volumeViewer'
import type { ScratchView } from '../utils/viewer/scratchLayers'

const IMG = 'img1', VN = 'B'
const payload = (pops: { path: string; uid: string }[]) =>
  ({ pops: pops.map(p => ({ ...p, show: true })) }) as unknown as OverlayPayload

function setup(set = '') {
  const m = new Map<string, string>()
  vi.stubGlobal('localStorage', { getItem: (k: string) => m.get(k) ?? null, setItem: (k: string, v: string) => { m.set(k, String(v)) },
                                  removeItem: (k: string) => { m.delete(k) }, key: () => null, length: 0 })
  // the log store and the pick selection listen for other windows' storage events
  vi.stubGlobal('window', { addEventListener: () => {}, removeEventListener: () => {} })
  setActivePinia(createPinia())
  const meta = ref<ViewerMeta | null>(null)
  const scratchView = ref<ScratchView | null>(null)
  const trackChanges = shallowRef<ReadonlyMap<string, TrackChanges>>(new Map())
  const look = useVwOverlayLook({
    projectUid: 'p', imageUid: IMG, meta, valueName: ref(''), setUid: computed(() => set),
    redraw: () => {}, rebuildOverlays: () => {}, loadOverlays: async () => {}, loadTracks: async () => {},
    applyPopEyes: () => {}, trackclustPayloadsCb: () => '', scratchView, trackChanges,
  })
  return { look, settings: useSettingsStore(), scratchView, trackChanges, meta }
}

describe('useVwOverlayLook — track-cluster eyes across a refetch', () => {
  it('keeps a hidden ribbon and a hidden point hidden when the same pops come back', () => {
    const { look, settings } = setup()
    const pops = [{ path: '/tc/a', uid: 'ua' }, { path: '/tc/b', uid: 'ub' }]
    look.reconcileTrackclustEyesFor(VN, payload(pops))
    // the user hides /tc/a's ribbon and /tc/b's points
    settings.setPopEyes(IMG, VN, { [eyeKey('trackclust', '/tc/a')]: false }, 'ribbons')
    settings.setPopEyes(IMG, VN, { [eyeKey('trackclust', '/tc/b')]: false })
    look.reconcileTrackclustEyesFor(VN, payload(pops))   // the refetch
    expect(popEyeOn(look.ribbonEyes.value, VN, 'trackclust', '/tc/a', true)).toBe(false)
    expect(popEyeOn(look.ribbonEyes.value, VN, 'trackclust', '/tc/b', true)).toBe(true)
    expect(popEyeOn(look.popEyes.value, VN, 'trackclust', '/tc/b', true)).toBe(false)
    expect(popEyeOn(look.popEyes.value, VN, 'trackclust', '/tc/a', true)).toBe(true)
  })

  it('does not give a deleted pop’s hidden eye to a new pop at the same path', () => {
    const { look, settings } = setup()
    look.reconcileTrackclustEyesFor(VN, payload([{ path: '/tc/a', uid: 'old' }]))
    settings.setPopEyes(IMG, VN, { [eyeKey('trackclust', '/tc/a')]: false }, 'ribbons')
    // /tc/a deleted and recreated: same path, new uid
    look.reconcileTrackclustEyesFor(VN, payload([{ path: '/tc/a', uid: 'new' }]))
    expect(popEyeOn(look.ribbonEyes.value, VN, 'trackclust', '/tc/a', true)).toBe(true)
  })
})

// The mask's own overlays fetches (coloured by a column, or by track clusters). The shown segmentation
// has a cell table, so a failure is the row cap or a server error: the mask keeps the per-id palette
// AND the panel says why — never a palette passing for the column's colours with no word.
describe('useVwOverlayLook — a failed mask-colour fetch is reported', () => {
  const SET = 'S'
  function maskSetup(maskColour: 'colourBy' | 'trackclust') {
    const m = new Map<string, string>()
    vi.stubGlobal('localStorage', { getItem: (k: string) => m.get(k) ?? null, setItem: (k: string, v: string) => { m.set(k, String(v)) },
                                    removeItem: (k: string) => { m.delete(k) }, key: () => null, length: 0 })
    vi.stubGlobal('window', { addEventListener: () => {}, removeEventListener: () => {} })
    setActivePinia(createPinia())
    const settings = useSettingsStore()
    settings.viewerMaskColour = maskColour
    settings.setColourBy(SET, 'area', maskColour === 'trackclust')
    useViewerStore().setPreviewLabels({ valueName: VN, imageUid: IMG, projectUid: 'p' })
    return useVwOverlayLook({
      projectUid: 'p', imageUid: IMG, meta: ref<ViewerMeta | null>(null), valueName: ref(''), setUid: computed(() => SET),
      redraw: () => {}, rebuildOverlays: () => {}, loadOverlays: async () => {}, loadTracks: async () => {},
      applyPopEyes: () => {}, trackclustPayloadsCb: () => '', scratchView: ref(null), trackChanges: ref(new Map()),
    })
  }

  it('colour by a column: a capped fetch keeps the palette and says why', async () => {
    getJsonMock.mockRejectedValue(new Error('too many rows'))
    const look = maskSetup('colourBy')
    expect(look.spec.maskColour).toBe('colourBy')
    await look.loadMaskColourBy()
    expect(look.overlaysErr.value).toBe(`Mask colour ${VN}: too many rows`)
  })

  it('colour by track clusters: a failed fetch keeps the palette and says why', async () => {
    getJsonMock.mockRejectedValue(new Error('HTTP 500'))
    const look = maskSetup('trackclust')
    expect(look.spec.maskColour).toBe('trackclust')
    await look.loadMaskTrackclust()
    expect(look.maskTrackclust.value).toBeNull()
    expect(look.overlaysErr.value).toBe(`Mask track clusters ${VN}: HTTP 500`)
  })

  it('fetchTrackclustPayload hands a failure to its caller, not a silent null', async () => {
    getJsonMock.mockRejectedValue(new Error('HTTP 404'))
    const look = maskSetup('trackclust')
    await expect(look.fetchTrackclustPayload(VN, '')).rejects.toThrow('HTTP 404')
  })
})

describe('useVwOverlayLook — a scratch labels layer holds the mask slot only where it was written', () => {
  it('on its timepoint it is the mask; on another the slot goes back to the ticked mask', async () => {
    const { look, scratchView } = setup()
    useViewerStore().setScratchLayer(IMG, 'labels', { name: 'blobs', session: 's', projectUid: 'p', valueName: '', t: [0, 1], z: [6, 7] })
    scratchView.value = { t: 0, z: [6, 6] }
    expect(look.scratchVn.value).toBe('blobs')
    scratchView.value = { t: 5, z: [6, 6] }
    expect(look.scratchVn.value).toBe('')
  })
})

// The viewer's track edits wait in a log; until they are written, everything read from the stored tracks has them.
describe('useVwOverlayLook — waiting track edits', () => {
  // cells 5 and 6 in track 1, cell 7 in none; coloured by track
  const cells = (trackStamp = 'S'): OverlayPayload => ({ nCells: 3, nDropped: 0, axes: ['x', 'y'], hasT: true, trackStamp, colourColumns: [],
    colourBy: 'track_id', valueKind: 'track', values: [1, 1, null],
    pops: [{ path: '/a', name: 'a', colour: '#ff0000', show: true, labels: [5, 7], hasTracks: true }],
    cells: { label: [5, 6, 7], t: [0, 1, 0], x: [1, 2, 3], y: [1, 1, 1], z: [], track: [1, 1, -1] } }) as unknown as OverlayPayload
  const edits = (stamp = 'S') => new Map([[VN, { seq: 2, stamp, cells: [], changes: [{ label: 5, before: 1, after: 0, source: '' }, { label: 7, before: 0, after: 2, source: '' }] }]])
  function shown() {
    const s = setup()
    s.look.storedLayers.popLayers.value = [{ vn: VN, popType: 'flow', payload: cells() }]
    s.look.storedLayers.trackPayloads.value = new Map([[VN, cells()]])
    s.look.storedLayers.trackclustPayloads.value = new Map([[VN, cells()]])
    s.look.storedLayers.maskTrackclust.value = { vn: VN, payload: cells() }
    return s
  }
  const META = { voxelUm: [1, 1, 1], nT: 2, nZ: 1 } as unknown as ViewerMeta

  it('reach the dots, the ribbons, the colours and the counts, and go when undone', () => {
    const { look, trackChanges } = shown()
    const dots = () => buildPointBufferLayers([{ payload: look.popLayers.value[0].payload, hidden: new Set(), hideUntracked: true }], META).count
    expect([dots(), look.trackDrawablePops.value[0].tracked, look.summary.value.tracked]).toEqual([1, 1, 2])
    trackChanges.value = edits()
    const all = [look.popLayers.value[0].payload, look.trackPayloads.value.get(VN)!, look.trackclustPayloads.value.get(VN)!, look.maskTrackclust.value!.payload]
    for (const p of all) expect([p.cells.track, p.values]).toEqual([[-1, 1, 2], [null, 1, 2]])
    trackChanges.value = new Map([[VN, { seq: 3, stamp: 'S', cells: [], changes: [{ label: 5, before: 1, after: 0, source: '' }] }]])
    expect([dots(), look.trackDrawablePops.value[0].tracked, look.summary.value.tracked]).toEqual([0, 0, 1])
    trackChanges.value = new Map([[VN, { seq: 4, stamp: 'S', cells: [], changes: [] }]])
    expect([dots(), look.popLayers.value[0].payload.cells.track]).toEqual([1, [1, 1, -1]])
  })
  it('a mask coloured by track takes the track the cell is in now', () => {
    const { look, trackChanges, meta, settings } = setup('SET')
    settings.viewerMaskColour = 'colourBy'
    settings.setColourBy('SET', 'track_id')
    settings.setLabelVisibility(IMG, { [VN]: true })
    meta.value = { voxelUm: [1, 1, 1], labelNames: [VN] } as unknown as ViewerMeta
    look.storedLayers.maskColourBy.value = { vn: VN, colourBy: 'track_id', payload: cells() }
    const hex = (id: number) => trackIdHex(id).toLowerCase()
    const of = (l: number) => look.maskPopLayers.value[0].payload.pops.find(p => p.labels.includes(l))?.colour
    expect([of(5), of(7)]).toEqual([hex(1), undefined])
    trackChanges.value = edits()
    expect([of(5), of(6), of(7)]).toEqual([undefined, hex(1), hex(2)])
  })
  it('tracks replaced under any one layer are found, and nothing is laid on them', () => {
    const { look, trackChanges } = shown()
    trackChanges.value = edits()
    expect(look.dropReplacedTracks()).toBe(false)
    trackChanges.value = edits('NEW')
    expect(look.popLayers.value[0].payload.cells.track).toEqual([1, 1, -1])
    look.storedLayers.trackPayloads.value = new Map([[VN, cells('NEW')]])      // the plain tracks were read again already
    look.storedLayers.trackclustPayloads.value = new Map()
    look.storedLayers.maskTrackclust.value = null
    expect(look.dropReplacedTracks()).toBe(true)                               // the population's were not
    expect([...look.storedLayers.trackPayloads.value.keys()]).toEqual([VN])
    look.storedLayers.popLayers.value = [{ vn: VN, popType: 'flow', payload: cells('NEW') }]
    expect(look.dropReplacedTracks()).toBe(false)
    look.storedLayers.trackPayloads.value = new Map([[VN, cells()]])
    expect([look.dropReplacedTracks(), look.storedLayers.trackPayloads.value.size]).toEqual([true, 0])
  })
  it('a run that ends may have moved cells of the same tracks: everything held is read again', () => {
    const { look, trackChanges } = shown()
    trackChanges.value = edits()
    expect(look.dropReplacedTracks(true)).toBe(true)
    expect(look.storedLayers.trackPayloads.value.size).toBe(0)
    expect(setup().look.dropReplacedTracks(true)).toBe(false)          // nothing held, nothing to read
  })
})
