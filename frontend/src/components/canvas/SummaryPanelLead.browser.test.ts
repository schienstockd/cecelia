// RESULT-REVIEW: result-ee20307e, result-f039272e
// A lead's plot keeps the lead's measure. The panel's picker reads the first image only, which may lack what the others have.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { h, provide, reactive } from 'vue'
import { routeLocationKey } from 'vue-router'
import SummaryPanel from './SummaryPanel.vue'
import { mountInto } from '../../test/browser/mount'
import cellSpec from '../../../../app/src/plotDefinitions/cell_properties.json'
import nearSpec from '../../../../app/src/plotDefinitions/spatial_cell_properties.json'
import type { PlotSpec } from '../../plots/types'

afterEach(() => vi.unstubAllGlobals())

describe('SummaryPanel on a lead', () => {
  const lead = { entryId: 'e', leadId: 'L1' }, near = 'flow.cell.min_distance#cells/b'
  it.each([
    ['a lead on shape', cellSpec, lead, 'solidity', 'solidity'],
    ['a plain panel takes what the image has', cellSpec, undefined, 'solidity', 'area'],
    ['a lead on distance', nearSpec, lead, near, near],
  ])('%s: the measure asked for', async (_what, spec, from, saved, want) => {
    const asked: string[] = []
    vi.stubGlobal('fetch', vi.fn(async (url: string, init?: RequestInit) => {
      const u = String(url)
      if (u.includes('/api/plot_data')) asked.push(JSON.parse(String(init?.body)).measure)
      const body = u.includes('/api/gating/channels') ? { columns: ['area', 'extent'], channels: [], obsColumns: [], channelNames: [] }
        : u.includes('/api/plot_data') ? { chartType: 'boxplot', measure: want, series: [] } : {}
      return new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } })
    }))
    const ui = reactive({ chartType: 'boxplot', measure: saved, lead: from })
    mountInto({ setup() { provide(routeLocationKey, reactive({ path: '/analysis', query: {}, params: {} }) as never) },
      render: () => h('div', { style: 'width:420px;height:320px;display:flex;flex-direction:column' },
      [h(SummaryPanel, { index: 0, active: true, spec: spec as unknown as PlotSpec, projectUid: 'p', imageUid: 'A',
        series: [{ valueName: 'cells', pop: 'cells/a', popType: 'flow' }], seriesColor: () => '#888', ui: ui as never, docked: true })]) })
    await vi.waitFor(() => expect(asked.at(-1)).toBe(want))
    expect(ui.measure).toBe(want)
  })
})
