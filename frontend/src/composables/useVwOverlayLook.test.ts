// The overlay look's eyes across a payload refetch (docs/todo/VIEWER_SPLIT_PLAN.md, S3). A refetch of
// the track-cluster pops must keep what the user hid hidden — on the points AND the ribbons, two
// separate bags — and must not hand a deleted pop's eye to a new pop at the same path.
import { describe, expect, it, vi } from 'vitest'
import { createPinia, setActivePinia } from 'pinia'
import { computed, ref } from 'vue'
const getJsonMock = vi.hoisted(() => vi.fn())
vi.mock('../utils/api', async orig => ({ ...(await orig<typeof import('../utils/api')>()), getJson: getJsonMock }))
import { useVwOverlayLook } from './useVwOverlayLook'
import { useSettingsStore } from '../stores/settings'
import { useViewerStore } from '../stores/viewer'
import { eyeKey, popEyeOn } from '../utils/viewer/popEyes'
import type { OverlayPayload } from '../utils/viewerOverlays'
import type { ViewerMeta } from '../utils/volumeViewer'
import type { ScratchView } from '../utils/viewer/scratchLayers'

const IMG = 'img1', VN = 'B'
const payload = (pops: { path: string; uid: string }[]) =>
  ({ pops: pops.map(p => ({ ...p, show: true })) }) as unknown as OverlayPayload

function setup() {
  const m = new Map<string, string>()
  vi.stubGlobal('localStorage', { getItem: (k: string) => m.get(k) ?? null, setItem: (k: string, v: string) => { m.set(k, String(v)) },
                                  removeItem: (k: string) => { m.delete(k) }, key: () => null, length: 0 })
  // the log store and the pick selection listen for other windows' storage events
  vi.stubGlobal('window', { addEventListener: () => {}, removeEventListener: () => {} })
  setActivePinia(createPinia())
  const meta = ref<ViewerMeta | null>(null)
  const scratchView = ref<ScratchView | null>(null)
  const look = useVwOverlayLook({
    projectUid: 'p', imageUid: IMG, meta, valueName: ref(''), setUid: computed(() => ''),
    redraw: () => {}, rebuildOverlays: () => {}, loadOverlays: async () => {}, loadTracks: async () => {},
    applyPopEyes: () => {}, trackclustPayloadsCb: () => '', scratchView,
  })
  return { look, settings: useSettingsStore(), scratchView }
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
      applyPopEyes: () => {}, trackclustPayloadsCb: () => '', scratchView: ref(null),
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
