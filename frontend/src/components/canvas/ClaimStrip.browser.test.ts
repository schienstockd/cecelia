// The claim box on a plot opened from a lead (find leads): open by itself, empty, the lead beside it, and the claim
// sent with where it came from. A plot of the user's own has none of it.
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { h, reactive } from 'vue'
import { createMemoryHistory, createRouter } from 'vue-router'
import { userEvent } from 'vitest/browser'
import { frames, mountInto, unmountAll } from '../../test/browser/mount'
import type { PlotLead } from '../../utils/leadsApi'

const api = vi.hoisted(() => ({ state: vi.fn() }))
vi.mock('../../utils/claimApi', async orig => ({ ...await orig<object>(), stateClaim: api.state, checkClaim: vi.fn() }))
vi.mock('../../composables/useImageAttrs', () => ({ fetchImageAttrs: async () => [{ name: 'Date' }, { name: 'Mouse' }] }))

import ClaimStrip from './ClaimStrip.vue'
import { useLeadsStore } from '../../stores/leads'

const lead: PlotLead = { entryId: 'bb-1', leadId: 'L1', verdict: 'maybe', sentence: 'B cells are faster than T cells.', leads: 1, maybes: 2, count: 40,
  measure: 'live.cell.speed', populations: ['B/qc', 'T/qc'], groupAttrs: [], attrs: ['Date', 'Mouse'] }
const series = [{ valueName: 'T', pop: '/qc', popType: 'live' }, { valueName: 'B', pop: '/qc', popType: 'live' }]
async function mount(ui: Record<string, unknown>, claiming: { entryId: string; leadId: string } | null) {
  const router = createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)*', component: { render: () => null } }] })
  // the plot has nothing to claim about until its populations are read
  const s = reactive({ series: [] as typeof series, ui })
  mountInto({ setup() { useLeadsStore().claiming = claiming },
    render: () => h(ClaimStrip, { projectUid: 'P1', setUid: 'S1', measure: 'live.cell.speed', replicateAttrs: ['Mouse'], ...s }) }, app => app.use(router))
  await frames(3)
  expect(box()).toBeNull()
  s.series = series
  await frames(4)
  return s
}
const box = () => document.querySelector<HTMLElement>('.claim-pop')
const input = () => box()!.querySelector<HTMLInputElement>('.claim-text')!

beforeEach(() => { api.state.mockReset().mockResolvedValue({ entryId: 'bb-9', round: 1, text: '', findings: [], checks: [], categories: [], categoryLabels: {}, ran: [], skipped: {}, closed: [] }) })

describe('ClaimStrip on a lead’s plot', () => {
  it('opens once, empty, the lead beside it as what it is, and sends where the claim came from', async () => {
    await mount({ lead }, { entryId: 'bb-1', leadId: 'L1' })
    expect(useLeadsStore().claiming).toBeNull()
    await vi.waitFor(() => expect(box()).not.toBeNull())
    // by its button, not where the button was before the page had a layout
    expect(Math.abs(box()!.getBoundingClientRect().top - document.querySelector('.claim-btn')!.getBoundingClientRect().bottom)).toBeLessThan(24)
    expect(input().value).toBe('')
    expect(box()!.textContent).toContain('From a maybe: B cells are faster than T cells.')
    expect(box()!.textContent).toContain('1 lead, 2 maybes from 40 comparisons and checks')
    await userEvent.fill(input(), 'Mine')
    await userEvent.click([...box()!.querySelectorAll('button')].find(b => b.textContent!.trim() === 'Check')!)
    expect(api.state).toHaveBeenCalledWith(expect.objectContaining({ text: 'Mine', unitAttrs: ['Date', 'Mouse'], source: { kind: 'lead', entryId: 'bb-1', leadId: 'L1' } }))
  })

  it('says nothing of the lead once the plot shows something else', async () => {
    for (const other of [{ measure: 'area' }, { populations: ['B/qc'] }, { groupAttrs: ['Panel'] }]) {
      await mount({ lead: { ...lead, ...other } }, { entryId: 'bb-1', leadId: 'L1' })
      expect(box()).toBeNull()
      await userEvent.click([...document.querySelectorAll<HTMLElement>('.claim-btn')].at(-1)!)
      await vi.waitFor(() => expect(box()).not.toBeNull())
      expect(box()!.textContent).not.toContain('From a')
      unmountAll()
      await frames()
    }
  })

  it('stays shut for another lead’s plot, and on a plot of the user’s own sends no source', async () => {
    await mount({ lead: { ...lead, leadId: 'L2' } }, { entryId: 'bb-1', leadId: 'L1' })
    expect(box()).toBeNull()
    await mount({}, { entryId: 'bb-1', leadId: 'L1' })
    expect(box()).toBeNull()
    await userEvent.click([...document.querySelectorAll<HTMLElement>('.claim-btn')].at(-1)!)
    await frames(3)
    expect(box()!.textContent).not.toContain('From a')
    await userEvent.fill(input(), 'Mine')
    await userEvent.click([...box()!.querySelectorAll('button')].find(b => b.textContent!.trim() === 'Check')!)
    expect(api.state.mock.calls[0]![0]).not.toHaveProperty('source')
  })
})
