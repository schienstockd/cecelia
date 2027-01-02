// The docshots check that a ribbon shot's tracks can be drawn (scripts/docshots/orphan_tracks.mjs), against
// the reply shape of GET /api/viewer/pop-types (api/src/viewer_api.jl).
import { afterEach, describe, expect, it, vi } from 'vitest'
import { orphanTracksProblem } from '../../../scripts/docshots/orphan_tracks.mjs'

const page = { evaluate: <Q>(fn: (q: Q) => Promise<unknown>, arg: Q) => fn(arg) }
const answer = (body: unknown) => {
  const fetch = vi.fn(async (_url: string) => ({ json: async () => body }))
  vi.stubGlobal('fetch', fetch)
  return fetch
}
afterEach(() => vi.unstubAllGlobals())

describe('orphanTracksProblem', () => {
  it('names the populations that are gone and the command that relinks them', async () => {
    const fetch = answer({ popTypes: ['flow'], tracked: true, orphanTracks: [
      { valueName: 'Tcells', path: '/qc/OTI', cells: 90 }, { valueName: 'Tcells', path: null, cells: 4 }] })
    const said = await orphanTracksProblem(page, 'P', 'I')
    expect(said).toContain('Tcells /qc/OTI, Tcells (unknown population)')
    expect(said).toContain('pixi run doc-fixture')
    expect(fetch).toHaveBeenCalledWith('/api/viewer/pop-types?projectUid=P&imageUid=I')
  })

  it('passes when every track has its population', async () => {
    answer({ popTypes: ['flow'], tracked: true, orphanTracks: [] })
    expect(await orphanTracksProblem(page, 'P', 'I')).toBeNull()
  })

  it('fails the shot when the app does not answer', async () => {
    answer({ error: 'Image not found' })
    expect(await orphanTracksProblem(page, 'P', 'I')).toContain('Image not found')
  })

  // capture.mjs runs on import, so its use of the check is read from its text
  it('is asked for every shot with ribbons', () => {
    const src = import.meta.glob('../../../scripts/docshots/capture.mjs', { query: '?raw', import: 'default', eager: true }) as Record<string, string>
    expect(Object.values(src)[0]).toContain('v.ribbons ? await orphanTracksProblem(page, projectUid, imageUid)')
  })
})
