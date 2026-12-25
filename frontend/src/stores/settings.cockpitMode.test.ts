import { beforeEach, describe, expect, it, vi } from 'vitest'
import { nextTick } from 'vue'
import { createPinia, setActivePinia } from 'pinia'

// Node lacks a DOM; the settings store reads localStorage at construction (as settings.popEyes.test.ts).
const _mem = new Map<string, string>()
;(globalThis as any).localStorage = {
  getItem: (k: string) => _mem.get(k) ?? null,
  setItem: (k: string, v: string) => { _mem.set(k, String(v)) },
  removeItem: (k: string) => { _mem.delete(k) },
  clear: () => { _mem.clear() },
}
vi.mock('../utils/profileStorage', async orig => ({ ...await orig<object>(), adoptLiveProfileBag: async () => false }))

import { useSettingsStore } from './settings'

// The cockpit's Labels mode is gone; a profile can still have it saved.
describe('settings.correctionCockpitMode', () => {
  beforeEach(() => { localStorage.clear(); setActivePinia(createPinia()) })

  it.each([['labels', 'tracks'], ['review', 'review']])('a profile saved in %s opens in %s', async (saved, opens) => {
    vi.stubGlobal('fetch', async () => new Response(JSON.stringify(
      { ok: true, profile: 'p', settings: { correctionCockpitMode: saved } })))
    const s = useSettingsStore()
    await s.hydrateFromProfile()
    await nextTick()
    expect(s.correctionCockpitMode).toBe(opens)
  })
})
