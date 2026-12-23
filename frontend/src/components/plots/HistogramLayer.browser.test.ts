// The 1D gate plot's histogram layer in a real browser: a staggered overlay (a ridgeline) stands on its
// own baseline above the base and is filled, and an unstaggered one sits on the axis as an outline.
// The scaling is unit-tested in plots/histGeometry.test.ts; this pins what the layer draws from it.
// docs/POPULATION.md → Overlays on a gating plot.
import { describe, expect, it } from 'vitest'
import { h, ref } from 'vue'
import HistogramLayer, { type HistData } from './HistogramLayer.vue'
import { frames, mountInto } from '../../test/browser/mount'

const H = 200                                       // px; y runs 0–200 in data units, so 1 unit = 1 px
const ext = { xMin: 0, xMax: 4, yMin: 0, yMax: 200 }

async function svgOf(hist: HistData) {
  const layer = ref<{ exportSvgContent(): string } | null>(null)
  mountInto({ render: () => h('div', { style: `position:relative;width:${H}px;height:${H}px` }, [
    h(HistogramLayer, { ref: layer, viewExtents: ext, hist, showPops: true, viewTick: 0 })]) })
  await frames()
  // one <path> per series, base first: its y px values and whether it is filled
  return [...layer.value!.exportSvgContent().matchAll(/<path[^>]*>/g)].map(m => ({
    ys: [...m[0].matchAll(/[ML][\d.-]+ ([\d.-]+)/g)].map(n => Number(n[1])),
    filled: !/fill="none"/.test(m[0]) && /fill="/.test(m[0]),
    fillOpacity: Number(/fill-opacity="([\d.]+)"/.exec(m[0])?.[1] ?? 1),
  }))
}

describe('HistogramLayer overlays', () => {
  it('a staggered overlay stands on its y0 and is filled', async () => {
    const paths = await svgOf({ lo: 0, hi: 4, base: [10, 100, 50, 0],
                                layers: [{ colour: '#1f77b4', counts: [0, 50, 100, 0], y0: 100, fill: true }] })
    expect(paths).toHaveLength(2)
    expect(Math.max(...paths[0].ys)).toBeCloseTo(H, 0)              // the base stands on the axis
    expect(Math.max(...paths[1].ys)).toBeCloseTo(H - 100, 0)        // the overlay on y0 = 100
    expect(Math.min(...paths[1].ys)).toBeCloseTo(H - 200, 0)        // and peaks at y0 + 100
    expect(paths[1].filled).toBe(true)
    // translucent in the SVG too, as on the canvas, so the ridges behind it still read
    expect(paths[1].fillOpacity).toBeLessThan(0.5)
    expect(paths[0].fillOpacity).toBeLessThan(0.5)
  })

  it('an overlaid (unstaggered) layer is an outline on the axis', async () => {
    const paths = await svgOf({ lo: 0, hi: 4, base: [10, 100, 50, 0],
                                layers: [{ colour: '#1f77b4', counts: [0, 50, 100, 0] }] })
    expect(Math.max(...paths[1].ys)).toBeCloseTo(H, 0)
    expect(paths[1].filled).toBe(false)
  })
})
