import { describe, it, expect, beforeEach, vi } from 'vitest'
import { setActivePinia, createPinia } from 'pinia'

// A project load resets `dataVersion` to {}, so an image's data revision counts from 0 again. The frame
// geometry and thumbnail caches key on that revision: re-run a version in place (same name and file, new
// extent / pixels), reopen the project, and the old store's entry must not come back under rev 0.
const server = vi.hoisted(() => ({ sizeX: 512, png: 'old' }))
vi.mock('../utils/api', () => ({
  getJson: vi.fn(async (url: string) => url === '/api/images/geometry'
    ? { sizeX: server.sizeX, sizeY: server.sizeX }
    : { png: server.png }),
  postJson: vi.fn(async () => ({})),
}))

import { useProjectStore } from './project'
import { activeGeometryOpts, frameGeometry } from '../tasks/paramAdvisors'
import { loadThumb, rowThumbKey } from '../utils/imageThumbs'

const img = { uid: 'a', name: 'a', activeValueName: 'corrected', filepath: 'ccidImage_corrected.ome.zarr' }
const sets = () => [{ uid: 's', name: 's', images: [{ ...img }] }] as never

describe('reopening a project re-reads caches keyed on the data revision', () => {
  beforeEach(() => {
    const mem = new Map<string, string>()
    vi.stubGlobal('localStorage', {
      getItem: (k: string) => mem.get(k) ?? null, setItem: (k: string, v: string) => { mem.set(k, v) },
      removeItem: (k: string) => { mem.delete(k) },
    })
    vi.stubGlobal('window', { addEventListener() {}, removeEventListener() {} })
    setActivePinia(createPinia())
    server.sizeX = 512
    server.png = 'old'
  })

  const geomNow = () => {
    const project = useProjectStore()
    return frameGeometry('p', 'a', 1, activeGeometryOpts(img, project.dataVersion.a)).then(g => g?.sizeX)
  }
  const thumbNow = () => loadThumb('p', 'a', img.filepath, useProjectStore().dataVersion.a ?? 0)

  it('frame geometry: a re-run in place, then a reopen, reads the new extent', async () => {
    const project = useProjectStore()
    project.loadFromApi(sets(), 'p')
    expect(await geomNow()).toBe(512)
    server.sizeX = 548                     // drift correction re-run in place
    project.bumpDataVersion('a')
    expect(await geomNow()).toBe(548)
    project.loadFromApi(sets(), 'p')       // close and reopen: dataVersion back to {}
    expect(await geomNow()).toBe(548)
  })

  it('thumbnail: a re-run in place, then a reopen, shows the new pixels', async () => {
    const project = useProjectStore()
    project.loadFromApi(sets(), 'p')
    expect(await thumbNow()).toBe('old')
    server.png = 'new'
    project.bumpDataVersion('a')           // the re-run (its rev-1 thumbnail is never fetched)
    project.clear()                        // close …
    project.loadFromApi(sets(), 'p')       // … and reopen
    expect(await thumbNow()).toBe('new')
  })

  // ImageTable stays mounted across a reopen of the same project (KeepAlive keyed on the project uid),
  // so its own row/preview key maps must not match a key taken before the reopen
  it("the table's row key taken before a reopen does not match after it", () => {
    const project = useProjectStore()
    project.loadFromApi(sets(), 'p')
    const rowKey = () => rowThumbKey('a', img.filepath, project.dataVersion.a ?? 0, project.dataEpoch)
    const before = rowKey()
    project.bumpDataVersion('a')
    project.loadFromApi(sets(), 'p')
    expect(rowKey()).not.toBe(before)
  })
})
