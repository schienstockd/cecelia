// The analysis board's gating-strategy view follows the population tree live: the server's
// `gating:pop-tree` push after a pop write. It loaded the tree once, so a recolour or a gate edit on the
// Gate page never reached an open board until it was reopened. A recolour repaints the outline without
// a reload; an ANCESTOR's gate edit reloads the tile's cells (its own child gates did not change).
import { describe, expect, it, vi } from 'vitest'
import { h, reactive } from 'vue'
import { createMemoryHistory, createRouter } from 'vue-router'
import GatingStrategyView from './GatingStrategyView.vue'
import { useWsStore } from '../../stores/ws'
import { frames, mountInto } from '../../test/browser/mount'

const RED = '#ff0000', BLUE = '#0000ff'
const lin = { kind: 'linear' }
const rect = (lo: number, hi: number) => ({ kind: 'rectangle', x_channel: 'a', y_channel: 'b',
  x_transform: lin, y_transform: lin, x_min: lo, x_max: hi, y_min: lo, y_max: hi })
// /A gated on (a,b), /A/B gated on (a,b) beneath it: the strategy for /A/B is one tile, A's cells + B's gate
const tree = (bColour: string, aHi = 90) => ({ value_name: 'seg', pop_type: 'flow', populations: [
  { name: 'A', colour: '#888888', show: true, gate: rect(10, aHi),
    children: [{ name: 'B', colour: bColour, show: true, gate: rect(20, 80), children: [] }] }] })

// the API layer's fetch, answered here; plotdata calls counted (a tile reloading its cells)
function stubApi() {
  const plotdata = vi.fn()
  vi.stubGlobal('fetch', vi.fn(async (url: string) => {
    const u = String(url)
    if (u.includes('/plotdata')) { plotdata(u); return new Response(new ArrayBuffer(0)) }
    const body = u.includes('/pop-tree') ? { tree: tree(RED) }
      : u.includes('/channels') ? { valueNames: ['seg'], channels: ['a', 'b'], columns: ['a', 'b'] }
      : u.includes('/plotmeta') ? { xExtent: [0, 100], yExtent: [0, 100], xTicks: [], yTicks: [],
          gates: [{ path: '/A/B', colour: RED, kind: 'rectangle', x_min: 20, x_max: 80, y_min: 20, y_max: 80 }] }
      : {}
    return new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } })
  }))
  return plotdata
}

function mount() {
  let push!: (d: Record<string, unknown>) => void
  const router = createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)*', component: { render: () => null } }] })
  const host = mountInto({
    setup() {
      const ws = useWsStore()
      const on = ws.on
      ws.on = (t, fn) => { if (t === 'gating:pop-tree') push = fn; on(t, fn) }
      const state = reactive({ imageUid: 'I', valueName: 'seg', popType: 'flow', rootPop: '/A/B' })
      return () => h('div', { style: 'width:400px;height:400px' },
        [h(GatingStrategyView, { projectUid: 'P', imageUids: ['I'], setUid: null, state })])
    },
  }, app => app.use(router))
  const send = async (t: unknown, imageUid = 'I') => { push({ imageUid, valueName: 'seg', popType: 'flow', tree: t }); await frames(3) }
  return { host, send }
}

// does the gate canvas hold a pixel of (about) this colour — the outline / its label
function paints(host: HTMLElement, hex: string): boolean {
  const c = host.querySelector<HTMLCanvasElement>('canvas.gate-overlay')
  if (!c) return false
  const want = [1, 3, 5].map(i => parseInt(hex.slice(i, i + 2), 16))
  const px = c.getContext('2d')!.getImageData(0, 0, c.width, c.height).data
  for (let i = 0; i < px.length; i += 4)
    if (px[i + 3] > 200 && want.every((v, k) => Math.abs(px[i + k] - v) < 40)) return true
  return false
}

describe('GatingStrategyView live tree', () => {
  it('a recolour push repaints the open tile’s outline, without reloading its cells', async () => {
    const plotdata = stubApi()
    const { host, send } = mount()
    await vi.waitFor(() => expect(paints(host, RED)).toBe(true))
    const loads = plotdata.mock.calls.length
    await send(tree(BLUE))
    expect(paints(host, BLUE)).toBe(true)
    expect(paints(host, RED)).toBe(false)
    expect(plotdata.mock.calls.length).toBe(loads)
    vi.unstubAllGlobals()
  })

  it('an ancestor’s gate edit reloads the tile’s cells; another image’s push is ignored', async () => {
    const plotdata = stubApi()
    const { host, send } = mount()
    await vi.waitFor(() => expect(paints(host, RED)).toBe(true))
    const loads = plotdata.mock.calls.length
    await send(tree(BLUE, 70), 'OTHER')
    expect(plotdata.mock.calls.length).toBe(loads)
    expect(paints(host, RED)).toBe(true)
    await send(tree(RED, 70))                           // /A's gate moved: /A/B's tile shows A's cells
    await vi.waitFor(() => expect(plotdata.mock.calls.length).toBeGreaterThan(loads))
    vi.unstubAllGlobals()
  })
})
