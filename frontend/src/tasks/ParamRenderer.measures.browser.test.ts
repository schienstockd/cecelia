// A measure picker without `allObs` (Cluster cells, the HMM and motif tasks) offers a cell's contacts
// and distances whether the run was over tracked cells (`live.cell.contact#…`) or not
// (`flow.cell.contact#…`). It used to test the `live.` prefix, so the same measure was offered or hidden
// depending on tracking. Real DOM, real `/api/gating/channels` path, the network answered here.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { h } from 'vue'
import ParamRenderer from './ParamRenderer.vue'
import { frames, mountInto } from '../test/browser/mount'
import type { ParamDef } from './types'
import type { CciaImage } from '../stores/project'

const OBS = ['flow.cell.contact#flow.T', 'flow.cell.edge_dist#regions.loc', 'live.cell.contact#live.T',
             'live.cell.speed', 'clusters.leiden']
beforeEach(() => {
  vi.spyOn(window, 'fetch').mockImplementation(async () =>
    new Response(JSON.stringify({ columns: ['area'], obsColumns: OBS, channelNames: [] }),
                 { status: 200, headers: { 'Content-Type': 'application/json' } }))
})
afterEach(() => { vi.restoreAllMocks() })

/** group title → how many measure chips it offers */
async function offered(allObs: boolean): Promise<Record<string, number>> {
  const param = { key: 'measures', label: 'Measures', type: 'labelPropsColsSelection', multiple: true,
                  ...(allObs ? { allObs: true } : {}) } as unknown as ParamDef
  const images = [{ uid: 'i1', name: 'i1', status: 'done', labels: { A: {} } }] as unknown as CciaImage[]
  const host = mountInto({
    render: () => h(ParamRenderer, { param, modelValue: [],
      context: { projectUid: 'p1', images, values: { valueName: 'A' } } }),
  })
  await frames(4)
  return Object.fromEntries([...host.querySelectorAll('.col-group')].map(g => [
    g.querySelector('.col-group-title')?.textContent?.trim() ?? '',
    g.querySelectorAll('.chip:not(.chip-all)').length]))
}

describe('ParamRenderer — default obs measures', () => {
  it('offers contacts and distances from tracked and untracked runs alike, not clusters', async () => {
    expect(await offered(false)).toEqual({ 'Morphology': 1, 'Behaviour': 1, 'Contacts & distances': 3 })
  })

  it('allObs still offers every obs measure', async () => {
    expect(await offered(true))
      .toEqual({ 'Morphology': 1, 'Behaviour': 1, 'Contacts & distances': 3, 'Clusters': 1 })
  })
})
