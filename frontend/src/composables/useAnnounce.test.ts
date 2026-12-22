// `useAnnounce`: one call puts the outcome in the log rail AND on screen as a toast, at the same
// severity. PhysicalSizeDialog's Copy to selected / Fill flagged said "Copied to 3 image(s)" and
// "Select at least one other image first" to the log rail only — the click looked like it did nothing.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'

const logged: Array<{ level: string; message: string; source?: string }> = []
vi.mock('../stores/log', () => ({
  useLogStore: () => ({
    info: (message: string, o?: { source?: string }) => logged.push({ level: 'info', message, source: o?.source }),
    warn: (message: string, o?: { source?: string }) => logged.push({ level: 'warn', message, source: o?.source }),
    error: (message: string, o?: { source?: string }) => logged.push({ level: 'error', message, source: o?.source }),
  }),
}))

import { useAnnounce } from './useAnnounce'
import { useToast } from './useToast'

beforeEach(() => { logged.length = 0 })
afterEach(() => useToast().clear())

describe('useAnnounce', () => {
  it('a refusal is a warn line AND a warn toast', () => {
    useAnnounce('metadata')('warn', 'Select at least one other image first.')
    expect(logged).toEqual([{ level: 'warn', message: 'Select at least one other image first.', source: 'metadata' }])
    expect(useToast().toasts.value.map(t => [t.severity, t.summary]))
      .toEqual([['warn', 'Select at least one other image first.']])
  })

  it('a done copy is an info line and a success toast', () => {
    useAnnounce('metadata')('success', 'Copied to 2 selected image(s).')
    expect(logged.map(l => l.level)).toEqual(['info'])
    expect(useToast().toasts.value.map(t => t.severity)).toEqual(['success'])
  })

  it('an error is an error line and an error toast; every toast goes away by itself', () => {
    useAnnounce('x')('error', 'Failed', 'why')
    expect(logged.map(l => l.level)).toEqual(['error'])
    const [t] = useToast().toasts.value
    expect([t.severity, t.detail]).toEqual(['error', 'why'])
    expect(t.life).toBeGreaterThan(0)
  })
})
