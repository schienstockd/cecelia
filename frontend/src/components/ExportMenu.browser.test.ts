// The one export control (plots, plot canvases, the Analysis board): a compact icon that lists the
// formats, and a spinning wheel — disabled — for as long as the export it started runs.
import { describe, expect, it } from 'vitest'
import { defineComponent, h } from 'vue'
import ExportMenu from './ExportMenu.vue'
import { frames, mountInto } from '../test/browser/mount'
import { PLOT_EXPORT_OPTIONS } from '../utils/exportOptions'

function mountMenu(run: (v: string) => unknown) {
  const host = mountInto(defineComponent({ setup: () => () => h(ExportMenu, { options: PLOT_EXPORT_OPTIONS, run }) }))
  const btn = host.querySelector<HTMLButtonElement>('button')!
  const items = () => [...document.querySelectorAll<HTMLButtonElement>('.cc-actions-item')]
  return { btn, items }
}

describe('ExportMenu', () => {
  it('is an icon-sized button, not a wide select', async () => {
    const { btn } = mountMenu(() => {})
    await frames()
    expect(btn.getBoundingClientRect().width).toBeLessThan(40)
    expect(btn.querySelector('.pi-download')).not.toBeNull()
  })

  it('lists the formats, and shows a disabled spinner until the export settles', async () => {
    let finish!: () => void
    const picked: string[] = []
    const { btn, items } = mountMenu(v => { picked.push(v); return new Promise<void>(r => { finish = r }) })
    btn.click(); await frames(3)
    expect(items().map(b => b.textContent)).toEqual(['Data (CSV)', 'Image (PNG)', 'Image (SVG)'])
    items()[2].click(); await frames(4)
    expect(picked).toEqual(['svg'])
    expect(items()).toHaveLength(0)                       // the menu closed
    expect(btn.querySelector('.pi-spinner')).not.toBeNull()
    expect(btn.disabled).toBe(true)
    finish(); await frames(2)
    expect(btn.querySelector('.pi-spinner')).toBeNull()
    expect(btn.disabled).toBe(false)
  })
})
