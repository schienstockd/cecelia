// A real floating canvas (useFloatingCanvas + FloatingCanvasHost + two CanvasPanels). Minimise hides a
// plot and lists it by title in the tray above the canvas; a click on that chip puts it back exactly
// where it was. The tray is not there while nothing is minimised.
import { describe, expect, it } from 'vitest'
import { defineComponent, h } from 'vue'
import CanvasPanel from './CanvasPanel.vue'
import FloatingCanvasHost from './FloatingCanvasHost.vue'
import { useFloatingCanvas } from '../../composables/useFloatingCanvas'
import { useViewerStore } from '../../stores/viewer'
import { frames, mountInto } from '../../test/browser/mount'

function page() {
  const Host = defineComponent({
    setup() {
      const c = useFloatingCanvas('summary:test:IMGTRAY', () => ({}))
      if (!c.panels.value.length) { c.add(); c.add() }
      return () => h('div', { style: 'display:flex;flex-direction:column;width:1200px;height:800px' }, [
        h(FloatingCanvasHost, { bindCanvas: c.bindCanvas, bindZoom: c.bindZoom,
          workspaceStyle: c.workspaceStyle.value, hostStyle: c.hostStyle.value }, () =>
          c.panels.value.map((p, i) => h(CanvasPanel, { key: p.id, index: i, title: `Plot ${String.fromCharCode(65 + i)}`,
            persistKey: `summary:test:IMGTRAY:${p.id}` }, () => 'body'))),
      ])
    },
  })
  return mountInto(Host)
}

describe('canvas minimise tray', () => {
  it('the title row offers minimise and maximise, not a collapse beside them', async () => {
    const host = page()
    await frames(2)
    const [a] = [...host.querySelectorAll<HTMLElement>('.panel')]
    const btns = [...a!.querySelectorAll<HTMLElement>('.panel-head .panel-btn')].map(b => b.className.match(/panel-(minimise|maximise|collapse|remove)/)?.[1]).filter(Boolean)
    expect(btns).toEqual(['minimise', 'maximise', 'remove'])
  })

  it('minimise → hidden + chip by title; chip click → back where it was', async () => {
    const host = page()
    await frames(2)
    expect(host.querySelector('.floating-canvas-tray')).toBeNull()
    const [a] = [...host.querySelectorAll<HTMLElement>('.panel')]
    const before = [a!.offsetLeft, a!.offsetTop, a!.offsetWidth, a!.offsetHeight]

    a!.querySelector<HTMLElement>('.panel-minimise')!.click()
    await frames(2)
    expect(getComputedStyle(a!).visibility).toBe('hidden')
    const chips = [...host.querySelectorAll<HTMLElement>('.floating-canvas-tray .tray-item')]
    expect(chips.map(c => c.textContent?.trim())).toEqual(['Plot A'])
    // Kiwi's pointer anchor follows the plot into the tray
    const anchor = a!.dataset.guide === undefined && chips[0]!.dataset.guide
    expect(anchor).toMatch(/^plot:summary:test:IMGTRAY:\d+$/)

    chips[0]!.click()
    await frames(2)
    expect(getComputedStyle(a!).visibility).toBe('visible')
    expect(host.querySelector('.floating-canvas-tray')).toBeNull()
    expect([a!.offsetLeft, a!.offsetTop, a!.offsetWidth, a!.offsetHeight]).toEqual(before)
  })

  it('minimising a maximised plot brings it back at its own size', async () => {
    const host = page()
    await frames(2)
    const [a] = [...host.querySelectorAll<HTMLElement>('.panel')]
    const w = a!.offsetWidth
    a!.querySelector<HTMLElement>('.panel-maximise')!.click()
    await frames(2)
    a!.querySelector<HTMLElement>('.panel-minimise')!.click()
    await frames(2)
    host.querySelector<HTMLElement>('.floating-canvas-tray .tray-item')!.click()
    await frames(2)
    expect(a!.classList.contains('maximised')).toBe(false)
    expect(a!.offsetWidth).toBe(w)
  })

  it('a mark drawn on a minimised plot (Kiwi, MCP mark_plot) brings it back', async () => {
    const host = page()
    await frames(2)
    const [a] = [...host.querySelectorAll<HTMLElement>('.panel')]
    a!.querySelector<HTMLElement>('.panel-minimise')!.click()
    await frames(2)
    const key = host.querySelector<HTMLElement>('.tray-item')!.dataset.guide!.slice('plot:'.length)
    useViewerStore().pushPlotMark({ markerId: 'm', family: 'summary', plotId: key, u: 0.5, v: 0.5, label: '', ttlSeconds: 5 })
    await frames(2)
    expect(getComputedStyle(a!).visibility).toBe('visible')
    expect(host.querySelector('.floating-canvas-tray')).toBeNull()
  })
})
