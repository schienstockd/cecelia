import { beforeEach, describe, expect, it, vi } from 'vitest'
import { createPinia, setActivePinia } from 'pinia'
import { nextTick, reactive } from 'vue'
import { leadsStatus, runningLeads } from '../test/leadsFixtures'
import type { LeadsStatus } from '../utils/leadsApi'

type Handler = (d: Record<string, unknown>) => void
const h = vi.hoisted(() => ({ on: {} as Record<string, Handler>, status: vi.fn(), start: vi.fn(), stop: vi.fn(), ws: null as unknown, pm: null as unknown }))
vi.mock('./ws', () => ({ useWsStore: () => h.ws }))
vi.mock('./projectMeta', () => ({ useProjectMetaStore: () => h.pm }))
vi.mock('./project', () => ({ useProjectStore: () => ({ sets: [{ uid: 'S1', name: 'Set 1' }] }) }))
vi.mock('../utils/leadsApi', async orig => ({ ...await orig<object>(), fetchLeadsStatus: h.status, startLeads: h.start, stopLeads: h.stop }))

import { useLeadsStore } from './leads'

// new for every test: a store of an earlier test still watches its own
const socket = () => reactive({ status: 'connected', on: (t: string, f: Handler) => { h.on[t] = f } })
const project = () => reactive({ current: { uid: 'P1' } })
let ws = socket(), pm = project()
const entry = { entryId: 'bb-1', runId: 'r1', setUid: 'S1', at: '', leads: 1, maybes: 2, undecided: 3 }

describe('leads store', () => {
  beforeEach(() => {
    h.ws = ws = socket(); h.pm = pm = project()
    setActivePinia(createPinia())
    h.status.mockReset().mockResolvedValue(leadsStatus())
    h.start.mockReset().mockResolvedValue({}); h.stop.mockReset().mockResolvedValue({ ok: true })
  })

  it('keeps the newest answer when a slower one comes in after it', async () => {
    const s = useLeadsStore()
    let slow!: (x: LeadsStatus) => void
    h.status.mockReturnValueOnce(new Promise<LeadsStatus>(r => { slow = r })).mockResolvedValueOnce(leadsStatus({ count: 2 }))
    const first = s.load('S1')
    await s.load('S1')
    slow(leadsStatus({ count: 1 })); await first
    expect(s.statuses.S1!.count).toBe(2)
  })

  it('reloads on its own project’s run event only', async () => {
    const s = useLeadsStore()
    await s.load('S1'); h.status.mockClear()
    h.on['leads:run']!({ projectUid: 'P2', setUid: 'S1', state: 'running' })
    expect(h.status).not.toHaveBeenCalled()
    h.status.mockResolvedValue(leadsStatus({ running: runningLeads() }))
    h.on['leads:run']!({ projectUid: 'P1', setUid: 'S1', state: 'running' })
    await vi.waitFor(() => expect(s.statuses.S1!.running?.runId).toBe('r1'))
    expect(s.ended).toBeNull()
  })

  it('tells of the end with the entry’s counts, also for a set never opened here', async () => {
    const s = useLeadsStore()
    h.status.mockResolvedValue(leadsStatus({ lastEntry: entry }))
    h.on['leads:run']!({ projectUid: 'P1', setUid: 'S1', runId: 'r1', state: 'done', entryId: 'bb-1' })
    await vi.waitFor(() => expect(s.ended).toMatchObject({ state: 'done', entryId: 'bb-1', setName: 'Set 1', counts: { leads: 1, maybes: 2 } }))
  })

  it('does not put an older entry’s counts on a run that failed', async () => {
    const s = useLeadsStore()
    h.status.mockResolvedValue(leadsStatus({ lastEntry: entry }))
    h.on['leads:run']!({ projectUid: 'P1', setUid: 'S1', runId: 'r2', state: 'failed', error: 'Usage limit' })
    await vi.waitFor(() => expect(s.ended).toMatchObject({ state: 'failed', error: 'Usage limit', counts: null }))
  })

  it('follows the count on Kiwi’s steps while a popover shows a run, and not otherwise', async () => {
    vi.useFakeTimers()
    try {
      const s = useLeadsStore()
      h.status.mockResolvedValue(leadsStatus({ running: runningLeads() }))
      await s.load('S1'); h.status.mockClear()
      h.on['kiwi:step']!({ projectUid: 'P1' }); await vi.advanceTimersByTimeAsync(3000)
      expect(h.status).not.toHaveBeenCalled()
      s.openSet = 'S1'
      for (let i = 0; i < 5; i++) h.on['kiwi:step']!({ projectUid: 'P1' })
      await vi.advanceTimersByTimeAsync(3000)
      expect(h.status).toHaveBeenCalledTimes(1)
    } finally { vi.useRealTimers() }
  })

  it('reads the status again after a refused start, and passes the reason on', async () => {
    const s = useLeadsStore()
    h.start.mockRejectedValue(new Error('Claude is busy'))
    await expect(s.start('S1', 'sonnet')).rejects.toThrow('Claude is busy')
    expect(h.start).toHaveBeenCalledWith('P1', 'S1', 'sonnet')
    expect(h.status).toHaveBeenCalledTimes(1)
  })

  it('forgets a project it left, and looks again after a lost connection', async () => {
    const s = useLeadsStore()
    await s.load('S1'); h.status.mockClear()
    ws.status = 'disconnected'; await nextTick(); ws.status = 'connected'; await nextTick()
    expect(h.status).toHaveBeenCalledTimes(1)
    pm.current = { uid: 'P2' }; await nextTick()
    expect(s.statuses).toEqual({})
  })
})
