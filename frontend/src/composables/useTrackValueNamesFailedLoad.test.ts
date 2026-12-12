// RESULT-REVIEW: result-bb759b25 — TrackPathsView clears a saved colour-by the image's columns lack, but
// only once the list ANSWERS the current request: a failed load leaves it empty (or the previous image's),
// and pruning against that erased the board's saved colour-by.
import { describe, it, expect, vi, afterEach } from 'vitest'
import { effectScope, ref } from 'vue'
import { useTrackValueNames } from './useTrackValueNames'

afterEach(() => { vi.unstubAllGlobals() })

describe('useTrackValueNames, a failed load', () => {
  it('says its lists do not answer the request, so a saved pick is not pruned against them', async () => {
    let fail = true
    vi.stubGlobal('fetch', vi.fn(async (url: string) => {
      const img = new URL(url, 'http://x').searchParams.get('imageUid')
      if (fail) return new Response(JSON.stringify({ error: 'server restarting' }), { status: 503 })
      return new Response(JSON.stringify({ valueNames: ['seg'], trackedValueNames: ['seg'], valueName: 'seg',
                                           columns: [`speed${img}`] }), { headers: { 'Content-Type': 'application/json' } })
    }))
    const scope = effectScope()
    const imageUid = ref('A')
    const t = scope.run(() => useTrackValueNames(ref('P'), imageUid, ref(''), { auto: false }))!
    // the view's rule (TrackPathsView.loadColumns): prune only when the list answered
    const keeps = (saved: string) => !t.answered.value || t.columns.value.includes(saved)

    await t.reload()                                   // first load fails: nothing to prune against
    expect({ answered: t.answered.value, keepsSpeed: keeps('speed') }).toEqual({ answered: false, keepsSpeed: true })
    fail = false
    await t.reload()                                   // A answers
    expect({ answered: t.answered.value, columns: t.columns.value }).toEqual({ answered: true, columns: ['speedA'] })
    fail = true; imageUid.value = 'B'
    await t.reload()                                   // B fails: A's list must not judge B's pick
    expect({ answered: t.answered.value, keepsSpeedB: keeps('speedB') }).toEqual({ answered: false, keepsSpeedB: true })
    scope.stop()
  })
})
