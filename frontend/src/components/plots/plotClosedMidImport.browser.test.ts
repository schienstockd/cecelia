// The plotting library is imported on a plot's first draw. A panel closed during that import must not
// draw when it lands: its host element is gone, and the draw threw into the log rail.
import { afterEach, expect, it, vi } from 'vitest'
import { h } from 'vue'
import TrackDiagnosticsView from './TrackDiagnosticsView.vue'
import TrackPathsView from './TrackPathsView.vue'
import { mountInto, unmountAll } from '../../test/browser/mount'
import { slowServer, until } from '../../test/browser/slowServer'

const gate = vi.hoisted(() => {
  let open = () => {}
  const opened = new Promise<void>(r => { open = r })
  return { opened, open: () => open(), asked: false }
})
vi.mock('@observablehq/plot', async original => { gate.asked = true; await gate.opened; return original() })

afterEach(() => vi.unstubAllGlobals())

it('a panel closed while the plot library loads draws nothing', async () => {
  const errors: string[] = []
  const onError = (e: PromiseRejectionEvent) => { errors.push(String(e.reason)); e.preventDefault() }
  window.addEventListener('unhandledrejection', onError)
  slowServer([])
  const props = { projectUid: 'p', imageUids: ['img1'], setUid: null, state: {} }
  mountInto({ render: () => h('div', { style: 'width:460px;height:420px' },
    [h(TrackDiagnosticsView, props), h(TrackPathsView, props)]) })
  await until(() => gate.asked)
  await new Promise(r => setTimeout(r, 100))      // both views are now waiting for the library
  unmountAll()
  gate.open()
  await new Promise(r => setTimeout(r, 300))
  window.removeEventListener('unhandledrejection', onError)
  expect(gate.asked).toBe(true)
  expect(errors).toEqual([])
})
