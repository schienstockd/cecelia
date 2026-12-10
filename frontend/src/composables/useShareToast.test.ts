import { describe, it, expect, vi, beforeEach, afterEach } from 'vitest'
import { useShareToast } from './useShareToast'

describe('useShareToast', () => {
  beforeEach(() => {
    vi.useFakeTimers()
    vi.stubGlobal('window', { setTimeout: globalThis.setTimeout })
  })
  afterEach(() => { vi.useRealTimers(); vi.unstubAllGlobals() })

  it('shows the outcome, then clears itself after the wait', () => {
    const t = useShareToast()
    t.showShareToast('ok', 'Copied — paste it to Claude', 7000)
    expect(t.shareToast.value).toEqual({ kind: 'ok', message: 'Copied — paste it to Claude' })
    vi.advanceTimersByTime(6999)
    expect(t.shareToast.value).not.toBeNull()
    vi.advanceTimersByTime(1)
    expect(t.shareToast.value).toBeNull()
  })

  it('a second outcome restarts the wait rather than being cleared by the first one', () => {
    const t = useShareToast()
    t.showShareToast('fail', 'first', 1000)
    vi.advanceTimersByTime(800)
    t.showShareToast('ok', 'second', 1000)
    vi.advanceTimersByTime(500)   // the first timer would have fired by now
    expect(t.shareToast.value?.message).toBe('second')
  })

  it('dismiss clears it at once; a later outcome gets its full wait', () => {
    const t = useShareToast()
    t.showShareToast('ok', 'one', 1000)
    t.dismissShareToast()
    expect(t.shareToast.value).toBeNull()
    t.showShareToast('ok', 'two', 5000)
    vi.advanceTimersByTime(1500)
    expect(t.shareToast.value?.message).toBe('two')
  })
})
