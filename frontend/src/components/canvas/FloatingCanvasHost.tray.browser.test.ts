// A real floating canvas (useFloatingCanvas + CanvasTray + FloatingCanvasHost + CanvasPanels). Minimise
// hides a plot and lists it by title in the tray (a toolbar row, as the hosts place it); a click on that
// chip puts it back where it was, or beside the plot that has since taken its spot. × closes it, Undo
// brings it back. What doesn't fit on the row goes behind "+N". No tray while nothing is minimised.
import { describe, expect, it } from 'vitest'
import { defineComponent, h } from 'vue'
import CanvasPanel from './CanvasPanel.vue'
import FloatingCanvasHost from './FloatingCanvasHost.vue'
import CanvasTray from './CanvasTray.vue'
import { useFloatingCanvas } from '../../composables/useFloatingCanvas'
import { useViewerStore } from '../../stores/viewer'
import { frames, mountInto } from '../../test/browser/mount'

function page(n = 2, opts: { trayW?: number; claude?: number[]; key?: string } = {}) {
  const key = opts.key ?? 'summary:test:IMGTRAY'
  const Host = defineComponent({
    setup() {
      const c = useFloatingCanvas(key, () => ({}))
      if (!c.panels.value.length) for (let i = 0; i < n; i++) c.add()
      return () => h('div', { style: 'display:flex;flex-direction:column;width:1200px;height:800px' }, [
        h('div', { class: 'cc-row', style: `width:${opts.trayW ?? 1200}px` }, [h(CanvasTray)]),
        h(FloatingCanvasHost, { bindCanvas: c.bindCanvas, bindZoom: c.bindZoom,
          workspaceStyle: c.workspaceStyle.value, hostStyle: c.hostStyle.value }, () =>
          c.panels.value.map((p, i) => h(CanvasPanel, { key: p.id, index: i, arrange: p.arrange, title: `Plot ${String.fromCharCode(65 + i)}`,
            claude: opts.claude?.includes(i) ? 'Added by Claude' : undefined,
            persistKey: `${key}:${p.id}`, onRemove: () => c.remove(p.id) }, () => 'body'))),
      ])
    },
  })
  return mountInto(Host)
}
const panelsOf = (host: HTMLElement) => [...host.querySelectorAll<HTMLElement>('.panel')]
const chipsOf = (host: HTMLElement) => [...host.querySelectorAll<HTMLElement>('.canvas-tray .tray-item')]
async function dragBy(p: HTMLElement, dx: number, dy: number) {
  const r = p.querySelector<HTMLElement>('.panel-head')!.getBoundingClientRect(), x = r.left + 40, y = r.top + 5
  p.querySelector<HTMLElement>('.panel-head')!.dispatchEvent(new MouseEvent('mousedown', { bubbles: true, clientX: x, clientY: y }))
  window.dispatchEvent(new MouseEvent('mousemove', { clientX: x + dx, clientY: y + dy }))
  window.dispatchEvent(new MouseEvent('mouseup', {}))
  await frames(2)
}
async function minimise(p: HTMLElement) { p.querySelector<HTMLElement>('.panel-minimise')!.click(); await frames(2) }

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
    expect(host.querySelector('.canvas-tray')).toBeNull()
    const [a] = [...host.querySelectorAll<HTMLElement>('.panel')]
    const before = [a!.offsetLeft, a!.offsetTop, a!.offsetWidth, a!.offsetHeight]

    a!.querySelector<HTMLElement>('.panel-minimise')!.click()
    await frames(2)
    expect(getComputedStyle(a!).visibility).toBe('hidden')
    const chips = [...host.querySelectorAll<HTMLElement>('.canvas-tray .tray-item')]
    expect(chips.map(c => c.textContent?.trim())).toEqual(['Plot A'])
    // Kiwi's pointer anchor follows the plot into the tray
    const anchor = a!.dataset.guide === undefined && chips[0]!.dataset.guide
    expect(anchor).toMatch(/^plot:summary:test:IMGTRAY:\d+$/)

    chips[0]!.click()
    await frames(2)
    expect(getComputedStyle(a!).visibility).toBe('visible')
    expect(host.querySelector('.canvas-tray')).toBeNull()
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
    host.querySelector<HTMLElement>('.canvas-tray .tray-item')!.click()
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
    expect(host.querySelector('.canvas-tray')).toBeNull()
  })
  it('a plot moved onto the spot of a minimised one: the minimised one comes back beside it', async () => {
    const host = page(2, { key: 'summary:test:IMGSPOT' })
    await frames(2)
    const [a, b] = panelsOf(host)
    await dragBy(b!, 700, 0)                       // clear of A (they start cascaded, overlapping)
    await minimise(a!)
    await dragBy(b!, a!.offsetLeft - b!.offsetLeft, a!.offsetTop - b!.offsetTop)   // onto A's spot
    expect([b!.offsetLeft, b!.offsetTop]).toEqual([a!.offsetLeft, a!.offsetTop])
    chipsOf(host)[0]!.click()
    await frames(3)
    const ra = a!.getBoundingClientRect(), rb = b!.getBoundingClientRect()
    const overlap = ra.left < rb.right && rb.left < ra.right && ra.top < rb.bottom && rb.top < ra.bottom
    expect(overlap).toBe(false)
  })

  it('× closes a minimised plot; Undo brings it back, still minimised', async () => {
    const host = page(2, { key: 'summary:test:IMGUNDO' })
    await frames(2)
    await minimise(panelsOf(host)[0]!)
    chipsOf(host)[0]!.querySelector<HTMLElement>('.tray-x')!.click()
    await frames(2)
    expect(panelsOf(host)).toHaveLength(1)
    const undo = host.querySelector<HTMLElement>('.tray-undo')!
    expect(undo.textContent).toContain('Closed 1')
    undo.click()
    await frames(2)
    expect(panelsOf(host)).toHaveLength(2)
    expect(chipsOf(host).map(c => c.textContent?.trim())).toEqual(['Plot A'])
  })

  it('a narrow row: yours, then Claude’s after the ✦, the rest behind +N — searchable across all', async () => {
    const host = page(6, { trayW: 700, claude: [3, 4, 5], key: 'summary:test:IMGFIT' })
    await frames(2)
    for (const p of panelsOf(host)) await minimise(p)
    const chips = chipsOf(host)
    // room for three chips beside "+N": Claude's group keeps one
    expect(chips.map(c => c.classList.contains('tray-claude'))).toEqual([false, false, true])
    expect(chips[0]!.textContent?.trim()).toBe('Plot C')                     // minimised last → first
    expect(host.querySelector('.canvas-tray .tray-mark')).not.toBeNull()
    const more = host.querySelector<HTMLElement>('.tray-more')!
    expect(more.textContent?.trim()).toMatch(/^\+3/)
    more.click()
    await frames(2)
    const rows = () => [...document.querySelectorAll<HTMLElement>('.tray-menu .tray-row-title')].map(r => r.textContent?.trim())
    expect(rows()).toHaveLength(3)
    const input = document.querySelector<HTMLInputElement>('.tray-menu .tray-filter')!
    input.value = 'plot c'; input.dispatchEvent(new Event('input'))
    await frames(2)
    expect(rows()).toEqual(['Plot C'])                                      // on the bar, still found
  })
})
