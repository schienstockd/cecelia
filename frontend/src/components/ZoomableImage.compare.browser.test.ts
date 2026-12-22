// Compare on the Workbench (docs/todo/WORKBENCH_ROUNDS_PLAN.md → Decision 7): two still figures of
// different shapes share one zoom through ZoomableImage's `shared` view. Zooming one zooms the other to
// the same zoom over the same point of the figure; a point one figure cannot reach stops that one at its
// edge without pulling the other back; only the figure the user moves writes the shared view.
import { describe, expect, it } from 'vitest'
import { defineComponent, h, ref } from 'vue'
import ZoomableImage from './ZoomableImage.vue'
import { NORM_FIT, type NormView } from '../utils/imagePanZoom'
import { frames, mountInto } from '../test/browser/mount'

function png(w: number, hgt: number): string {
  const c = document.createElement('canvas')
  c.width = w; c.height = hgt
  const g = c.getContext('2d')!
  g.fillStyle = '#888'; g.fillRect(0, 0, w, hgt)
  return c.toDataURL('image/png')
}

function page() {
  const shared = ref<NormView>(NORM_FIT)
  const writes = ref(0)
  const Host = defineComponent({
    setup() {
      const cell = (src: string) => h('div', { style: 'width:400px;height:200px;display:flex' },
        [h(ZoomableImage, { src, shared: shared.value,
          'onUpdate:shared': (v: NormView) => { shared.value = v; writes.value++ } })])
      return () => h('div', { style: 'display:flex;gap:10px' }, [cell(png(400, 400)), cell(png(800, 200))])
    },
  })
  return { host: mountInto(Host), shared, writes }
}

const scaleOf = (img: HTMLImageElement) => {
  const m = img.style.transform.match(/translate\(([-\d.]+)px, ([-\d.]+)px\) scale\(([-\d.]+)\)/)
  return m ? { tx: +m[1]!, ty: +m[2]!, s: +m[3]! } : null
}
async function loaded(imgs: HTMLImageElement[]) {
  await Promise.all(imgs.map(i => (i.complete && i.naturalWidth ? null : new Promise(r => i.addEventListener('load', r, { once: true })))))
  await frames(2)
}

describe('ZoomableImage shared view (Compare)', () => {
  it('zooming one figure zooms the other to the same zoom; each clamps on its own', async () => {
    const { host, shared, writes } = page()
    const imgs = [...host.querySelectorAll<HTMLImageElement>('.zi-img')]
    await loaded(imgs)
    const [sq, wide] = imgs as [HTMLImageElement, HTMLImageElement]
    // ctrl+wheel at the square figure's centre, zooming in
    const r = sq.parentElement!.getBoundingClientRect()
    sq.parentElement!.dispatchEvent(new WheelEvent('wheel', { deltaY: -400, ctrlKey: true, bubbles: true, cancelable: true,
      clientX: r.left + r.width / 2, clientY: r.top + r.height / 2 }))
    await frames(3)
    const a = scaleOf(sq)!, b = scaleOf(wide)!
    expect(a.s).toBeGreaterThan(1.5)
    expect(b.s).toBeCloseTo(a.s, 5)                       // one zoom
    expect(shared.value.cx).toBeCloseTo(0.5, 3)           // over the same point
    const before = writes.value
    expect(before).toBeGreaterThan(0)
    // the follower wrote nothing back: one more frame, no further writes
    await frames(2)
    expect(writes.value).toBe(before)
  })

  it('a point the wide figure cannot reach holds it at its edge and leaves the square one there', async () => {
    const { host, shared } = page()
    const imgs = [...host.querySelectorAll<HTMLImageElement>('.zi-img')]
    await loaded(imgs)
    const [sq, wide] = imgs as [HTMLImageElement, HTMLImageElement]
    // zoom 2 with the box centre over 70% down the figure: the square one (400 px tall at zoom 2) gets
    // there, the wide one (200 px tall, the box's height) stays centred vertically
    shared.value = { s: 2, cx: 0.5, cy: 0.7 }
    await frames(3)
    const a = scaleOf(sq)!, b = scaleOf(wide)!
    expect(a.ty).toBeCloseTo(100 - 2 * 140, 1)
    expect(b.ty).toBeCloseTo((200 - 200) / 2 - 2 * 50, 1)
    expect(shared.value).toEqual({ s: 2, cx: 0.5, cy: 0.7 })   // the follower did not pull it back
  })
})
