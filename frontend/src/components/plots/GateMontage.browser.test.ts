// Recolouring a population repaints its gate outline on a montage tile that is already open. The tile's
// outlines are fetched once (plotmeta) and a colour change does not refetch them, so the colour that came
// with the fetch went stale: the old colour stayed until a new plot was made. utils/childGateSig.test.ts
// pins the lookup; this pins that the tile actually paints with it.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { h, reactive, ref } from 'vue'
import GateMontage from './GateMontage.vue'
import type { PanelDef } from '../../plots/montage'
import { frames, mountInto, unmountAll } from '../../test/browser/mount'
import { slowServer, until } from '../../test/browser/slowServer'

const RED = '#ff0000', BLUE = '#0000ff'
const outline = { path: '/nuc', colour: RED, kind: 'rectangle', x_min: 20, x_max: 80, y_min: 20, y_max: 80 }

// the API layer's fetch, answered here: plotmeta gives fixed axes + the one child outline, in the colour
// it had when fetched; the points are empty; anything else (the label's stat) an empty object
function stubApi() {
  const f = vi.fn(async (url: string) => {
    const u = String(url)
    if (u.includes('/plotdata')) return new Response(new ArrayBuffer(0))
    const body = u.includes('/plotmeta')
      ? { xExtent: [0, 100], yExtent: [0, 100], xTicks: [], yTicks: [], gates: [outline] } : {}
    return new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } })
  })
  vi.stubGlobal('fetch', f)
  return f
}

const lin = { kind: 'linear' } as const
const def = (colour: string): PanelDef => ({
  key: 't', parentPath: 'root', parentName: 'root', xChan: 'a', yChan: 'b', xt: lin, yt: lin,
  children: [{ path: '/nuc', name: 'nuc', colour,
    gate: { kind: 'rectangle', x_channel: 'a', y_channel: 'b', x_transform: lin, y_transform: lin,
            x_min: 20, x_max: 80, y_min: 20, y_max: 80 } as never }],
})

// does the gate canvas hold a pixel of (about) this colour — the outline / its label
function paints(host: HTMLElement, hex: string): boolean {
  const c = host.querySelector<HTMLCanvasElement>('canvas.gate-overlay')!
  const want = [1, 3, 5].map(i => parseInt(hex.slice(i, i + 2), 16))
  const px = c.getContext('2d')!.getImageData(0, 0, c.width, c.height).data
  for (let i = 0; i < px.length; i += 4)
    if (px[i + 3] > 200 && want.every((v, k) => Math.abs(px[i + k] - v) < 40)) return true
  return false
}

describe('GateMontage gate colour', () => {
  it('a recolour repaints the open tile’s outline without a refetch', async () => {
    const fetched = stubApi()
    const colour = ref(RED)
    const host = mountInto({
      render: () => h('div', { style: 'width:300px;height:300px' }, [
        h(GateMontage, { projectUid: 'p', imageUid: 'i', valueName: 'v', popType: 'flow',
          defs: [def(colour.value)], colLabel: (c: string) => c, cols: 1 })]),
    })
    await vi.waitFor(() => expect(host.querySelector('canvas.gate-overlay')).toBeTruthy())
    await vi.waitFor(() => expect(paints(host, RED)).toBe(true))
    const calls = fetched.mock.calls.length
    colour.value = BLUE                                  // the store's recolour reaches the defs
    await frames(3)
    expect(paints(host, BLUE)).toBe(true)
    expect(paints(host, RED)).toBe(false)
    expect(fetched.mock.calls.length).toBe(calls)       // repainted, not reloaded
    vi.unstubAllGlobals()
  })
})

// Populations ⋯ → Hide gate: a hidden population's outline is not painted on an open tile, and showing
// it again brings it back — both without a refetch (filtered at paint). utils/hiddenGates.test.ts pins
// the filter; this pins that the tile paints through it.
describe('GateMontage hidden gates', () => {
  it('a hidden gate is not painted, and comes back on Show, with no reload', async () => {
    const fetched = stubApi()
    const hidden = ref<string[]>([])
    const host = mountInto({
      render: () => h('div', { style: 'width:300px;height:300px' }, [
        h(GateMontage, { projectUid: 'p', imageUid: 'i', valueName: 'v', popType: 'flow',
          defs: [def(RED)], colLabel: (c: string) => c, cols: 1, hiddenGates: hidden.value })]),
    })
    await vi.waitFor(() => expect(host.querySelector('canvas.gate-overlay')).toBeTruthy())
    await vi.waitFor(() => expect(paints(host, RED)).toBe(true))
    const calls = fetched.mock.calls.length
    hidden.value = ['/nuc']
    await frames(3)
    expect(paints(host, RED)).toBe(false)
    hidden.value = []
    await frames(3)
    expect(paints(host, RED)).toBe(true)
    expect(fetched.mock.calls.length).toBe(calls)
    vi.unstubAllGlobals()
  })
})

// One load is several requests per tile. A newer load (a gate edited, a highlight added) aborts the
// older one's requests instead of queueing behind them; closing the montage stops them too.
describe('GateMontage load', () => {
  afterEach(() => vi.unstubAllGlobals())
  const mount = (reloadKey: { n: number }) => mountInto({
    render: () => h('div', { style: 'width:300px;height:300px' }, [
      h(GateMontage, { projectUid: 'p', imageUid: 'i', valueName: 'v', popType: 'flow', reloadKey: reloadKey.n,
        defs: [def(RED)], colLabel: (c: string) => c, cols: 1 })]),
  })

  it('a newer load aborts the older one', async () => {
    const reqs = slowServer(['/api/gating/plotmeta'])
    const key = reactive({ n: 0 })
    mount(key)
    await until(() => reqs.length === 1)
    key.n++
    await until(() => reqs.length === 2)
    expect(reqs[0]!.signal?.aborted).toBe(true)
    expect(reqs[1]!.signal?.aborted).toBe(false)
  })

  it('closing the montage stops its requests', async () => {
    const reqs = slowServer(['/api/gating/plotmeta'])
    mount(reactive({ n: 0 }))
    await until(() => reqs.length === 1)
    unmountAll()
    expect(reqs[0]!.signal?.aborted).toBe(true)
  })
})
