// The overlay look's eyes across a payload refetch (docs/todo/VIEWER_SPLIT_PLAN.md, S3). A refetch of
// the track-cluster pops must keep what the user hid hidden — on the points AND the ribbons, two
// separate bags — and must not hand a deleted pop's eye to a new pop at the same path.
import { describe, expect, it, vi } from 'vitest'
import { createPinia, setActivePinia } from 'pinia'
import { computed, ref } from 'vue'
import { useVwOverlayLook } from './useVwOverlayLook'
import { useSettingsStore } from '../stores/settings'
import { eyeKey, popEyeOn } from '../utils/viewer/popEyes'
import type { OverlayPayload } from '../utils/viewerOverlays'
import type { ViewerMeta } from '../utils/volumeViewer'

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
  const look = useVwOverlayLook({
    projectUid: 'p', imageUid: IMG, meta, valueName: ref(''), setUid: computed(() => ''),
    redraw: () => {}, rebuildOverlays: () => {}, loadOverlays: async () => {}, loadTracks: async () => {},
    applyPopEyes: () => {}, trackclustPayloadsCb: () => '',
  })
  return { look, settings: useSettingsStore() }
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
