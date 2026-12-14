// RESULT-REVIEW: result-1e796ad9
// A legacy image stores Z unconverted (ccid 2000 under µm, store 2000 nm). An X/Y edit from an nm
// reference makes the backend convert Z to 2 µm before pinning it (`repair_axes_before_unit_edit!`), which
// the dialog's local mirror can't know. After the edit settles, the client store must hold what the
// backend saved — Z = 2 µm — not the mirror's 2000 µm, or a copy from this image writes 2000 µm onward.
import { describe, it, expect, beforeEach, vi } from 'vitest'
import { setActivePinia, createPinia } from 'pinia'

// the backend's saved image, as `/api/images/meta` returns it after the edit
const saved = vi.hoisted(() => ({
  uid: 'a', physicalSizeX: 500, physicalSizeY: 500, physicalSizeZ: 2, physicalSizeUnit: 'nm',
  extraMeta: { PhysicalSizeZUnit: 'micrometer' },
}))
vi.mock('./api', () => ({
  getJson: vi.fn(async () => ({ image: saved })),
  postJson: vi.fn(async () => ({})),
}))

import { useProjectStore } from '../stores/project'
import { axisInSharedUnit, axisUnit, extraMetaAfterCalibrationEdit, pixelSizeUm, settleCalibrationEdit } from './physicalSize'

describe('a calibration edit settles to what the backend saved', () => {
  beforeEach(() => {
    const mem = new Map<string, string>()
    vi.stubGlobal('localStorage', {
      getItem: (k: string) => mem.get(k) ?? null, setItem: (k: string, v: string) => { mem.set(k, v) },
      removeItem: (k: string) => { mem.delete(k) },
    })
    vi.stubGlobal('window', { addEventListener() {}, removeEventListener() {} })
    setActivePinia(createPinia())
  })

  it('a legacy Z the backend repaired reads 2 µm, and a copy from the image sends 2000 nm', async () => {
    const project = useProjectStore()
    project.loadFromApi([{ uid: 's', name: 's', images: [{ uid: 'a', name: 'a', physicalSizeX: 0.5, physicalSizeY: 0.5,
      physicalSizeZ: 2000, physicalSizeUnit: 'micrometer', extraMeta: {} }] }] as never, 'p')
    const fields = { PhysicalSizeX: 500, PhysicalSizeY: 500, PhysicalSizeUnit: 'nm' }
    // the dialog's local patch (`patchFor`)
    const patchFor = (u: string) => {
      const img = project.imageByUid(u) ?? undefined
      return { physicalSizeX: 500, physicalSizeY: 500, physicalSizeUnit: 'nm',
               extraMeta: extraMetaAfterCalibrationEdit(img?.extraMeta, fields, img) }
    }
    await settleCalibrationEdit(['a'], patchFor, (u, p) => project.updateImageMeta(u, p),
      u => project.refreshImageMeta('p', u))
    const img = project.imageByUid('a')!
    expect(pixelSizeUm(img.physicalSizeZ, axisUnit(img, 'Z'))).toBeCloseTo(2)
    expect(axisInSharedUnit(img, 'Z').value).toBeCloseTo(2000)       // what referenceFields would send, in nm
  })
})
