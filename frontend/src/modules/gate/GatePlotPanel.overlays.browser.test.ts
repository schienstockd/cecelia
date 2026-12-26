// A gating plot's overlay row in a real browser, against a stubbed backend: each layer is asked for
// with the base plot's ids as the ref, a layer the server refuses (4xx + reason) is named with that
// reason under the chips, not drawn empty, and a layer it answers is drawn without a line.
// docs/POPULATION.md → Overlays on a gating plot (decision 5).
import { afterEach, describe, expect, it, vi } from 'vitest'
import { defineComponent, h, reactive } from 'vue'
import { createMemoryHistory, createRouter } from 'vue-router'
import GatePlotPanel from './GatePlotPanel.vue'
import { provideGatingStore } from '../../stores/gating'
import { frames, mountInto } from '../../test/browser/mount'
import type { GateOverlay } from '../../plots/gateOverlays'

const REFUSAL = "No population '/gone' on this tree"
const asked: URLSearchParams[] = []
function stubApi() {
  asked.length = 0
  vi.stubGlobal('fetch', vi.fn(async (url: string) => {
    const u = new URL(String(url), 'http://x')
    const json = (body: unknown, status = 200) =>
      new Response(JSON.stringify(body), { status, headers: { 'Content-Type': 'application/json' } })
    if (u.pathname === '/api/gating/plotmeta')
      return json({ xExtent: [0, 10], yExtent: [0, 10], xTicks: [], yTicks: [], usedX: 'linear', usedY: 'linear' })
    if (u.pathname === '/api/gating/plotdata') {
      if (u.searchParams.has('refImageUid')) {
        asked.push(u.searchParams)
        if (u.searchParams.get('pop') === '/gone') return json({ error: REFUSAL }, 404)
        return new Response(new Float32Array([1, 2, 3, 4]).buffer)
      }
      return new Response(new Float32Array([1, 1, 7, 2, 2, 8]).buffer)      // the base: [x, y, label] triples
    }
    return json({})
  }))
}
afterEach(() => vi.unstubAllGlobals())

const layer = (pop: string, colour: string): GateOverlay =>
  ({ imageUid: 'imgB', valueName: 'B2', popType: 'flow', pop, colour })

let store: ReturnType<typeof provideGatingStore>
function mount(overlays: GateOverlay[]) {
  const ui = reactive({ x: 'mean_intensity_0', y: 'area', xt: 'linear' as const, yt: 'linear' as const, overlays })
  const Host = defineComponent({
    setup() {
      const g = store = provideGatingStore('flow')
      g.imageUid = 'imgA'; g.valueName = 'B'
      g.channels = ['mean_intensity_0']; g.columns = ['mean_intensity_0', 'area']
      return () => h('div', { style: 'position:relative;width:520px;height:640px' }, [h(GatePlotPanel, {
        index: 0, active: true, parent: 'root', highlight: [], gateLineWidth: 1, gateLabels: true,
        axisFromZero: true, dotSize: 2, ui })])
    },
  })
  const router = createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)*', component: { render: () => null } }] })
  return mountInto(Host, app => app.use(router))
}
async function until(ok: () => boolean) {
  for (let i = 0; i < 80 && !ok(); i++) await new Promise(r => setTimeout(r, 25))
  await frames()
}
const skippedLine = () => document.querySelector<HTMLElement>('[data-testid="overlay-skipped"]')

describe('GatePlotPanel overlays', () => {
  it("a refused layer shows the server's reason under the chips; the other is drawn", async () => {
    stubApi()
    mount([layer('/cells', '#1f77b4'), layer('/gone', '#ff7f0e')])
    await until(() => asked.length === 2 && !!skippedLine())
    expect(skippedLine()!.textContent).toBe(`imgB · B2 · /gone: ${REFUSAL}`)
    // both asked on the base's columns with the base as the ref
    for (const q of asked)
      expect([q.get('x'), q.get('y'), q.get('refImageUid'), q.get('refValueName'), q.get('refPopType'), q.get('imageUid')])
        .toEqual(['mean_intensity_0', 'area', 'imgA', 'B', 'flow', 'imgB'])
    // the legend names both by population name (the full path is the chip's tooltip), in draw order
    const chips = [...document.querySelectorAll<HTMLElement>('[aria-label="Overlays, in draw order"] button')]
      .map(b => b.textContent?.trim())
    expect(chips).toEqual(['imgB · B2 · cells', 'imgB · B2 · gone'])
  })

  it("re-reads a layer of the base's tree when its pop is edited, though the plot shows root", async () => {
    stubApi()
    mount([{ imageUid: 'imgA', valueName: 'B', popType: 'flow', pop: '/A/B', colour: '#1f77b4' }])
    await until(() => asked.length === 1)
    await frames(3)
    const n = asked.length
    store.popVersion = { ...store.popVersion, '/A/B': 1 }      // a gate edit on /A/B elsewhere
    await until(() => asked.length > n)
    expect(asked.length).toBe(n + 1)
    expect(asked[n].get('pop')).toBe('/A/B')
  })

  it('no line when every layer is drawn', async () => {
    stubApi()
    mount([layer('/cells', '#1f77b4')])
    await until(() => asked.length === 1)
    await frames(3)
    expect(skippedLine()).toBeNull()
  })
})
