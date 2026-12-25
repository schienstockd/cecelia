// The compared panes in a real browser: a header over its own pane, the frame copied into each mirror,
// outlines landing where the region is, and a pointer on a mirror reaching the canvas's handlers at the
// same spot.
import { describe, expect, it } from 'vitest'
import { h, ref } from 'vue'
import VwCompareBar from './VwCompareBar.vue'
import VwCompareMirrors from './VwCompareMirrors.vue'
import { frames, mountInto } from '../../test/browser/mount'
import { onCanvas, type ModelCompare } from '../../utils/modelCompare'

const paths = { same: 'M0 0L10 0L10 10L0 10Z', extra: 'M20 0L30 0L30 10L20 10Z', missing: '' }
const compare: ModelCompare = { projectUid: 'p', imageUid: 'i', region: { x0: 0, y0: 0, x1: 100, y1: 100, z: 0, t: 0 },
  panes: [{ model: 'cpsam_v2', state: 'done', cells: 14, medianDiameter: 6.3, unit: 'µm', extra: 0, missing: 0, paths },
          { model: 'cpsam', state: 'done', cells: 20, medianDiameter: 7.4, unit: 'µm', extra: 6, missing: 0, paths },
          { model: 'a-very-long-finetuned-model-name-that-must-not-push', state: 'running' }] }

describe('comparing models in the viewer', () => {
  it('each header sits over its pane, with the counts and the way to use the model', async () => {
    const used: string[] = []
    const host = mountInto({ render: () => h('div', { style: 'width:900px' }, [
      h(VwCompareBar, { compare, side: true, colours: ['orange'], layout: 'side', diff: true, onUse: (m: string) => used.push(m) })]) })
    await frames()
    const heads = [...host.querySelectorAll<HTMLElement>('.vwcb-head')]
    for (const e of heads) expect(Math.abs(e.getBoundingClientRect().width - 300)).toBeLessThan(2)   // whatever the text
    expect(heads[1].textContent).toContain('20 cells')
    expect(heads[1].textContent).toContain('6 extra, 0 missing')
    expect(heads[2].textContent).toContain('Running…')
    const buttons = [...host.querySelectorAll('button')].filter(b => b.textContent === 'Use this model')
    expect(buttons).toHaveLength(1)
    buttons[0].click()
    expect(used).toEqual(['cpsam'])
  })

  it('copies the frame, places the outlines and hands the pointer back', async () => {
    const src = document.createElement('canvas')
    src.width = 200; src.height = 100
    const g = src.getContext('2d')!
    g.fillStyle = 'rgb(10, 200, 30)'; g.fillRect(0, 0, 200, 100)
    const got: number[][] = [], mirrors = ref<InstanceType<typeof VwCompareMirrors> | null>(null)
    const host = mountInto({ render: () => h('div', { style: 'display:flex;width:400px;height:320px' }, [
      h(VwCompareMirrors, {
        ref: mirrors, panes: compare.panes.slice(1), matrix: 'matrix(2 0 0 2 5 6)', cursor: null,
        layers: [[{ key: 'same', d: paths.same }, { key: 'extra', d: paths.extra, colour: 'orange' }], []],
        onDown: (e: PointerEvent) => {
          const s = onCanvas(e, (e.currentTarget as HTMLElement).getBoundingClientRect(), new DOMRect(0, 0, 200, 320))
          got.push([s.clientX, s.clientY])
        } })]) })
    await frames()
    mirrors.value!.copyFrom(src)
    const panes = [...host.querySelectorAll<HTMLElement>('.vwcm')]
    expect(panes).toHaveLength(2)
    for (const p of panes) {
      const px = p.querySelector('canvas')!.getContext('2d')!.getImageData(100, 50, 1, 1).data
      expect([...px].slice(0, 3)).toEqual([10, 200, 30])
    }
    const box = panes[0].getBoundingClientRect()
    const line = panes[0].querySelectorAll('.vwc-line')[1].getBoundingClientRect()
    // region pixels 20–30 × 2 + 5, inside the pane's left border
    expect(line.left - box.left).toBeGreaterThan(43)
    expect(line.left - box.left).toBeLessThan(48)
    const c = panes[1].querySelector('canvas')!, r = c.getBoundingClientRect()
    c.dispatchEvent(new PointerEvent('pointerdown', { clientX: r.left + 12, clientY: r.top + 34 }))
    expect(got).toEqual([[12, 34]])
  })
})
