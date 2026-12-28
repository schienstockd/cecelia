// The gating plot's on-plot controls in a real browser: a value typed in an axis menu is kept however the
// menu is left. Clicking back on the plot unmounts the field, so its commit can't rest on blur alone.
// docs/POPULATION.md → The gating plot's controls.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { userEvent } from 'vitest/browser'
import { defineComponent, h, reactive } from 'vue'
import { createMemoryHistory, createRouter } from 'vue-router'
import GatePlotPanel from './GatePlotPanel.vue'
import { provideGatingStore } from '../../stores/gating'
import { frames, mountInto } from '../../test/browser/mount'

const asked: URLSearchParams[] = []
function stubApi() {
  asked.length = 0
  vi.stubGlobal('fetch', vi.fn(async (url: string) => {
    const u = new URL(String(url), 'http://x')
    if (u.pathname === '/api/gating/plotmeta') {
      asked.push(u.searchParams)
      return new Response(JSON.stringify({ xExtent: [0, 10], yExtent: [0, 10], xTicks: [], yTicks: [],
        usedX: 'asinh', usedY: 'asinh', xSpec: { kind: 'asinh', cofactor: 150 }, ySpec: { kind: 'asinh', cofactor: 150 } }),
        { headers: { 'Content-Type': 'application/json' } })
    }
    if (u.pathname === '/api/gating/plotdata') return new Response(new Float32Array([1, 1, 7, 2, 2, 8]).buffer)
    return new Response('{}', { headers: { 'Content-Type': 'application/json' } })
  }))
}
afterEach(() => vi.unstubAllGlobals())

type Ui = { x: string; y: string; xt: 'asinh'; yt: 'asinh'; xcof?: number; ycof?: number }
function mount() {
  const ui = reactive<Ui>({ x: 'mean_intensity_0', y: 'mean_intensity_1', xt: 'asinh', yt: 'asinh' })
  mountInto(defineComponent({
    setup() {
      const g = provideGatingStore('flow')
      g.imageUid = 'imgA'; g.valueName = 'B'
      g.channels = ['mean_intensity_0', 'mean_intensity_1']; g.columns = ['mean_intensity_0', 'mean_intensity_1']
      return () => h('div', { style: 'position:relative;width:520px;height:640px' }, [h(GatePlotPanel, {
        index: 0, active: true, parent: 'root', highlight: [], gateLineWidth: 1, gateLabels: true,
        axisFromZero: true, dotSize: 2, ui })])
    },
  }), app => app.use(createRouter({ history: createMemoryHistory(),
    routes: [{ path: '/:p(.*)*', component: { render: () => null } }] })))
  return ui
}
async function until(ok: () => boolean) {
  for (let i = 0; i < 80 && !ok(); i++) await new Promise(r => setTimeout(r, 25))
  await frames()
}
const el = (label: string) => document.querySelector<HTMLElement>(`[aria-label="${label}"]`)

describe('GatePlotPanel axis menus', () => {
  for (const [axis, key] of [['X', 'xcof'], ['Y', 'ycof']] as const) {
    it(`${axis}: a cofactor typed in the menu is used after clicking back on the plot`, async () => {
      stubApi()
      const ui = mount()
      await until(() => asked.length > 0 && !!el(`${axis} axis: measure and transform`))
      await userEvent.click(el(`${axis} axis: measure and transform`)!)
      await until(() => !!el(`${axis} asinh cofactor`))
      await userEvent.fill(el(`${axis} asinh cofactor`)!, '500')
      await userEvent.click(document.querySelector<HTMLElement>('.panel-plot')!, { position: { x: 60, y: 200 } })
      await until(() => !el(`${axis} asinh cofactor`))
      expect(el(`${axis} asinh cofactor`)).toBeNull()       // the menu closed
      expect(ui[key]).toBe(500)
    })
  }

  it('opening and closing the menu untouched leaves the cofactor automatic', async () => {
    stubApi()
    const ui = mount()
    await until(() => asked.length > 0 && !!el('X axis: measure and transform'))
    await userEvent.click(el('X axis: measure and transform')!)
    await until(() => !!el('X asinh cofactor'))
    await userEvent.click(document.querySelector<HTMLElement>('.panel-plot')!, { position: { x: 60, y: 200 } })
    await until(() => !el('X asinh cofactor'))
    expect(ui.xcof).toBeUndefined()
  })
})
