// A gating plot's full reload in a real browser: an axis switch while the plot is loading aborts the
// older chain's request (it does not wait for its reply), and closing the plot stops it too.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { defineComponent, h, reactive } from 'vue'
import { createMemoryHistory, createRouter } from 'vue-router'
import GatePlotPanel from './GatePlotPanel.vue'
import { provideGatingStore } from '../../stores/gating'
import { mountInto, unmountAll } from '../../test/browser/mount'
import { slowServer, until } from '../../test/browser/slowServer'

afterEach(() => vi.unstubAllGlobals())

function mount() {
  const ui = reactive({ x: 'mean_intensity_0', y: 'area', xt: 'linear' as const, yt: 'linear' as const, overlays: [] })
  const Host = defineComponent({
    setup() {
      const g = provideGatingStore('flow')
      g.imageUid = 'imgA'; g.valueName = 'B'
      g.channels = ['mean_intensity_0']; g.columns = ['mean_intensity_0', 'area', 'perimeter']
      return () => h('div', { style: 'position:relative;width:520px;height:640px' }, [h(GatePlotPanel, {
        index: 0, active: true, parent: 'root', highlight: [], gateLineWidth: 1, gateLabels: true,
        axisFromZero: true, dotSize: 2, ui })])
    },
  })
  const router = createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)*', component: { render: () => null } }] })
  mountInto(Host, app => app.use(router))
  return ui
}

describe('GatePlotPanel load', () => {
  it('an axis switch aborts the older load', async () => {
    const reqs = slowServer(['/api/gating/plotmeta'])
    const ui = mount()
    await until(() => reqs.length === 1)
    ui.y = 'perimeter'
    await until(() => reqs.length === 2)
    expect(reqs[0]!.signal?.aborted).toBe(true)
    expect(reqs[1]!.params.get('y')).toBe('perimeter')
  })

  it('closing the plot stops its request', async () => {
    const reqs = slowServer(['/api/gating/plotmeta'])
    mount()
    await until(() => reqs.length === 1)
    unmountAll()
    expect(reqs[0]!.signal?.aborted).toBe(true)
  })
})
