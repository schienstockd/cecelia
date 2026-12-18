// A Workbench figure zooms and pans in a real browser: Ctrl+wheel zooms at the cursor, a plain wheel is
// left alone (it scrolls the board), a drag pans, double-click fits, and the % chip reads 1:1 against the
// figure's own pixels. The clamping maths is in utils/imagePanZoom.test.ts.
import { describe, expect, it } from 'vitest'
import { h } from 'vue'
import ZoomableImage from './ZoomableImage.vue'
import { frames, mountInto } from '../test/browser/mount'

// a wide strip, like 16 frames side by side: 1600 × 200 drawn in a 400 × 300 box → fit is 25%
function stripPng(): string {
  const c = document.createElement('canvas')
  c.width = 1600; c.height = 200
  const g = c.getContext('2d')!
  g.fillStyle = '#c0f'; g.fillRect(0, 0, 1600, 200)
  return c.toDataURL('image/png')
}

async function mount() {
  mountInto(() => h('div', { style: 'width:400px;height:300px;display:flex' }, [h(ZoomableImage, { src: stripPng(), alt: 'strip' })]))
  const img = document.querySelector<HTMLImageElement>('.zi-img')!
  await new Promise<void>(r => img.complete ? r() : img.addEventListener('load', () => r(), { once: true }))
  await frames(3)
  return { root: document.querySelector<HTMLElement>('.zi')!, img, pct: () => document.querySelector('.zi-pct')!.textContent?.trim() }
}
const scale = (img: HTMLElement) => new DOMMatrix(getComputedStyle(img).transform).a
const wheel = (el: HTMLElement, init: WheelEventInit) => {
  const r = el.getBoundingClientRect()
  const e = new WheelEvent('wheel', { bubbles: true, cancelable: true, clientX: r.left + 100, clientY: r.top + 150, ...init })
  el.dispatchEvent(e)
  return e
}

describe('ZoomableImage', () => {
  it('starts at the fit and reads its zoom against the figure pixels', async () => {
    const { img, pct } = await mount()
    expect(scale(img)).toBeCloseTo(1)
    expect(pct()).toBe('25%')
  })

  it('a plain wheel scrolls past it; Ctrl+wheel zooms and keeps the page from zooming', async () => {
    const { root, img } = await mount()
    const plain = wheel(root, { deltaY: -200 })
    await frames()
    expect(plain.defaultPrevented).toBe(false)
    expect(scale(img)).toBeCloseTo(1)

    const ctrl = wheel(root, { deltaY: -500, ctrlKey: true })
    await frames()
    expect(ctrl.defaultPrevented).toBe(true)
    expect(scale(img)).toBeGreaterThan(2)
  })

  it('a drag pans the zoomed figure, double-click goes back to the fit', async () => {
    const { root, img } = await mount()
    wheel(root, { deltaY: -500, ctrlKey: true })
    await frames()
    const before = new DOMMatrix(getComputedStyle(img).transform).e
    const r = root.getBoundingClientRect()
    const at = (type: string, x: number) => root.dispatchEvent(new PointerEvent(type, {
      bubbles: true, pointerId: 1, button: 0, clientX: r.left + x, clientY: r.top + 150 }))
    at('pointerdown', 200); at('pointermove', 260); at('pointerup', 260)
    await frames()
    expect(new DOMMatrix(getComputedStyle(img).transform).e).toBeCloseTo(before + 60)

    root.dispatchEvent(new MouseEvent('dblclick', { bubbles: true, clientX: r.left + 100, clientY: r.top + 150 }))
    await frames()
    expect(scale(img)).toBeCloseTo(1)
  })

  it('double-click at the fit goes to 1:1', async () => {
    const { root, img, pct } = await mount()
    const r = root.getBoundingClientRect()
    root.dispatchEvent(new MouseEvent('dblclick', { bubbles: true, clientX: r.left + 200, clientY: r.top + 150 }))
    await frames()
    expect(scale(img)).toBeCloseTo(4)
    expect(pct()).toBe('100%')
  })
})
