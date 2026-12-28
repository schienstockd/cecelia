// Esc and the maximised layout: one press does one thing, so an Esc that cancels an edit keeps it.
import { afterEach, describe, expect, it } from 'vitest'
import { createApp, ref, type App } from 'vue'
import { createPinia, setActivePinia } from 'pinia'
import { useSettingsStore } from '../stores/settings'
import { reportCanvasMaximised, usePlotFullscreen } from './usePlotFullscreen'

describe('Esc in the maximised layout', () => {
  let app: App | undefined
  const added: HTMLElement[] = []
  afterEach(() => { app?.unmount(); added.splice(0).forEach(e => e.remove()) })
  const escOn = async (el: HTMLElement) => {
    el.dispatchEvent(new KeyboardEvent('keydown', { key: 'Escape', bubbles: true }))
    await new Promise(r => setTimeout(r, 20))
  }
  const add = (tag: string) => { const e = document.createElement(tag); document.body.append(e); added.push(e); return e }

  // one test: the Esc listener is installed once, for the first store it sees
  it('stays while a name is being typed, and goes on an Esc nobody used', async () => {
    const pinia = createPinia(); setActivePinia(pinia)
    const settings = useSettingsStore()
    settings.plotsMaximised = true
    app = createApp({ setup() { usePlotFullscreen(); reportCanvasMaximised(ref(true)); return () => null } })
    app.use(pinia).mount(add('div'))
    await escOn(add('input'))
    expect(settings.plotsMaximised).toBe(true)
    await escOn(document.body)
    expect(settings.plotsMaximised).toBe(false)
  })
})
