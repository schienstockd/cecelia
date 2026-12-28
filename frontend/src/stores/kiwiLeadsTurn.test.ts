import { beforeEach, describe, expect, it, vi } from 'vitest'
import { createPinia, setActivePinia } from 'pinia'

const h = vi.hoisted(() => ({ on: {} as Record<string, (d: Record<string, unknown>) => void>, fetchTurns: vi.fn() }))
vi.mock('./ws', () => ({ useWsStore: () => ({ status: 'connected', on: (t: string, f: (d: Record<string, unknown>) => void) => { h.on[t] = f } }) }))
vi.mock('./projectMeta', () => ({ useProjectMetaStore: () => ({ current: { uid: 'P1' } }) }))
vi.mock('./settings', () => ({ useSettingsStore: () => ({}) }))
vi.mock('./observer', () => ({ useObserverStore: () => ({ ai: { enabled: true } }) }))
vi.mock('../utils/kiwiTurn', async orig => ({ ...await orig<object>(), fetchKiwiTurns: h.fetchTurns }))

import { useKiwiStore } from './kiwi'

describe('kiwi store, a leads run', () => {
  beforeEach(() => {
    setActivePinia(createPinia())
    h.fetchTurns.mockReset().mockResolvedValue({ turns: [], running: { turnId: 'kt-2', steps: [] } })
  })

  it('picks up a turn the server started, for its own project only', async () => {
    const kiwi = useKiwiStore()
    await vi.waitFor(() => expect(h.on['leads:run']).toBeDefined())
    h.fetchTurns.mockClear()
    h.on['leads:run']!({ projectUid: 'P2', stage: 'checking' })
    expect(h.fetchTurns).not.toHaveBeenCalled()
    h.on['leads:run']!({ projectUid: 'P1', stage: 'checking' })
    await vi.waitFor(() => expect(kiwi.running?.turnId).toBe('kt-2'))
    expect(h.fetchTurns).toHaveBeenCalledTimes(1)
  })
})
