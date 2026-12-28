// The Find leads button and its popover: hidden while AI is off, what each state offers, and that Start and Stop reach
// the server and a refusal is shown.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { h, nextTick } from 'vue'
import { createMemoryHistory, createRouter } from 'vue-router'
import { userEvent } from 'vitest/browser'
import { frames, mountInto } from '../test/browser/mount'
import { leadsStatus, runningLeads } from '../test/leadsFixtures'
import type { LeadsStatus } from '../utils/leadsApi'

const api = vi.hoisted(() => ({ status: vi.fn(), start: vi.fn(), stop: vi.fn() }))
vi.mock('../utils/leadsApi', async orig => ({ ...await orig<object>(), fetchLeadsStatus: api.status, startLeads: api.start, stopLeads: api.stop }))
vi.mock('../utils/kiwiTurn', async orig => ({ ...await orig<object>(), fetchKiwiTurns: async () => ({ turns: [], running: null }) }))

import FindLeadsButton from './FindLeadsButton.vue'
import { useObserverStore } from '../stores/observer'
import { useProjectMetaStore } from '../stores/projectMeta'

const onDesign = vi.fn()
const pop = () => document.querySelector<HTMLElement>('.leads-pop')
const press = (label: string) => userEvent.click([...pop()!.querySelectorAll('button')].find(b => b.textContent!.trim() === label)!)

async function mount(st: LeadsStatus, ai = true) {
  api.status.mockResolvedValue(st)
  const router = createRouter({ history: createMemoryHistory(), routes: [{ path: '/', component: { render: () => null } }, { path: '/blackboard', component: { render: () => null } }] })
  const host = mountInto({
    setup() {
      useObserverStore().ai.enabled = ai
      useProjectMetaStore().current = { uid: 'P1', name: 'P' } as never
      return () => h(FindLeadsButton, { setUid: 'S1', onOpenDesign: onDesign })
    },
  }, app => app.use(router))
  await frames()
  const btn = host.querySelector<HTMLButtonElement>('[data-guide="set.findLeads"]')
  return { btn, router, open: async () => { await userEvent.click(btn!); await frames(3) } }
}

beforeEach(() => { api.status.mockReset(); api.start.mockReset().mockResolvedValue({}); api.stop.mockReset().mockResolvedValue({ ok: true }); onDesign.mockReset() })
afterEach(async () => { await nextTick() })

describe('Find leads button', () => {
  it('is not there while AI is off, and asks the server nothing', async () => {
    const { btn } = await mount(leadsStatus(), false)
    expect(btn).toBeNull()
    expect(api.status).not.toHaveBeenCalled()
  })

  it('ready: says what is compared and what n is, and starts with the chosen model', async () => {
    const { open } = await mount(leadsStatus({ warnings: [{ source: 'design', code: 'x', text: 'Groups on different days', action: 'Add a day', images: [] }] }))
    await open()
    expect(pop()!.textContent).toContain('Panel: A (5), B (3)')
    expect(pop()!.textContent).toContain('8 mice')
    expect(pop()!.textContent).not.toContain('Groups on different days')
    await press('1 open warning')
    expect(pop()!.textContent).toContain('Groups on different days')
    await press('Start')
    expect(api.start).toHaveBeenCalledWith('P1', 'S1', expect.any(String))
  })

  it('shows why a start was refused', async () => {
    const { open } = await mount(leadsStatus())
    api.start.mockRejectedValue(new Error('Claude is busy with another question'))
    await open(); await press('Start'); await frames()
    expect(pop()!.textContent).toContain('Claude is busy with another question')
  })

  it('blocked: the reason, and the way to the design', async () => {
    const { open } = await mount(leadsStatus({ canStart: false, reason: 'notConfirmed', message: 'Confirm the design first' }))
    await open()
    expect(pop()!.textContent).toContain('Confirm the design first')
    expect(pop()!.textContent).not.toContain('Start')
    await press('Open design'); await frames()
    expect(onDesign).toHaveBeenCalledTimes(1)
  })

  it('a failed run says why, and can be started again', async () => {
    const { open } = await mount(leadsStatus({ runs: 1, lastRun: { runId: 'r1', state: 'failed', startedAt: '', endedAt: '', count: 3, entryId: null, error: 'Usage limit reached' } }))
    await open()
    expect(pop()!.textContent).toContain('Usage limit reached')
    expect(pop()!.textContent).toContain('Look again')
  })

  it('running: the button keeps time, and Stop stops it', async () => {
    const { btn, open } = await mount(leadsStatus({ canStart: false, reason: 'running', running: runningLeads({ count: 31 }) }))
    expect(btn!.getAttribute('aria-label')).toBe('Finding leads')
    expect(btn!.textContent).toMatch(/\d/)
    await open()
    expect(pop()!.textContent).toContain('31')
    expect(pop()!.textContent).toContain('Kiwi is busy until it ends')
    await press('Stop')
    expect(api.stop).toHaveBeenCalledWith('P1')
  })

  it('a run on another set is named, and this set’s button does not claim it', async () => {
    const { btn, open } = await mount(leadsStatus({ canStart: false, reason: 'running', running: runningLeads({ setUid: 'S2', setName: 'Set 2' }) }))
    expect(btn!.getAttribute('aria-label')).toBe('Find leads')
    await open()
    expect(pop()!.textContent).toContain('Finding leads in Set 2')
  })

  it('done: the counts, how many are undecided, and the entry', async () => {
    const { open, router } = await mount(leadsStatus({ runs: 1, lastEntry: { entryId: 'bb-1', runId: 'r1', setUid: 'S1', at: '', leads: 1, maybes: 4, undecided: 5 } }))
    await open()
    expect(pop()!.textContent).toContain('1 lead, 4 maybes')
    expect(pop()!.textContent).toContain('5 to decide')
    expect(pop()!.textContent).toContain('Look again')
    await press('Open'); await vi.waitFor(() => expect(router.currentRoute.value.fullPath).toBe('/blackboard?entry=bb-1'))
  })
})
