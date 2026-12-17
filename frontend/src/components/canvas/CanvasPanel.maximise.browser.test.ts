// A real canvas panel in a browser, laid out like a module page: a page scroller holding a canvas box
// taller than the view, with a zoomed workspace inside. Maximise fills the canvas's width and the
// scroller's visible height at 1:1 (not the zoomed workspace); toggling again puts the panel back
// exactly where it was, at its old size.
import { describe, expect, it } from 'vitest'
import { defineComponent, h, provide, ref } from 'vue'
import CanvasPanel from './CanvasPanel.vue'
import { CANVAS_HOST_KEY } from '../../composables/useFloatingPanel'
import { frames, mountInto } from '../../test/browser/mount'

function page() {
  const Host = defineComponent({
    setup() {
      const box = ref<HTMLElement | null>(null)
      provide(CANVAS_HOST_KEY, box)
      return () => h('div', { class: 'scroller', style: 'height:600px;width:1000px;overflow-y:auto' }, [
        h('div', { ref: box, class: 'canvas', style: 'position:relative;height:1500px' }, [
          h('div', { style: 'position:absolute;top:0;left:0;width:2000px;height:3000px;transform:scale(0.5);transform-origin:0 0' }, [
            h(CanvasPanel, { index: 0, title: 'A', 'data-guide': 'gate.plot' }, () => 'a'),
          ]),
        ]),
      ])
    },
  })
  return mountInto(Host)
}

const rect = (el: HTMLElement) => { const r = el.getBoundingClientRect(); return [r.left, r.top, r.width, r.height].map(Math.round) }

describe('CanvasPanel maximise', () => {
  it('fills the visible canvas at 1:1, then restores to where it was', async () => {
    const host = page()
    await frames(2)
    const panel = host.querySelector<HTMLElement>('.panel')!
    const canvas = host.querySelector<HTMLElement>('.canvas')!
    expect(panel.dataset.guide).toBe('gate.plot')   // attrs still reach the box through the Teleport
    const before = rect(panel)

    host.querySelector<HTMLElement>('.panel-maximise')!.click()
    await frames(2)
    const c = canvas.getBoundingClientRect()
    expect(rect(panel)).toEqual([Math.round(c.left), Math.round(c.top), 1000, 600])
    expect(host.querySelector('.panel-edge-s')).toBeNull()     // no resizing a maximised panel

    // the page scrolls: it stays in view
    host.querySelector<HTMLElement>('.scroller')!.scrollTop = 400
    await frames(2)
    expect(rect(panel)[1]).toBe(Math.round(host.querySelector<HTMLElement>('.scroller')!.getBoundingClientRect().top))
    host.querySelector<HTMLElement>('.scroller')!.scrollTop = 0
    await frames(2)

    // double-click on the title bar = the button
    host.querySelector<HTMLElement>('.panel-title-txt')!.dispatchEvent(new MouseEvent('dblclick', { bubbles: true }))
    await frames(2)
    expect(rect(panel)).toEqual(before)
  })
})
