// An unrelated param write — the form rebuilds its context object on every one — must not re-ask the
// backend for a param's version strip or its advisory, nor re-run the value-name auto-pick. Each of the
// three watches used a getter returning a fresh array (the advisory one under `deep`), which fired on
// every keystroke anywhere in the form. Real DOM, real `fetch` path, the network answered here.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { h, reactive } from 'vue'
import ParamRenderer from './ParamRenderer.vue'
import { frames, mountInto } from '../test/browser/mount'
import type { ParamDef } from './types'
import { useProjectStore, type CciaImage } from '../stores/project'

const calls: string[] = []
beforeEach(() => {
  calls.length = 0
  vi.spyOn(window, 'fetch').mockImplementation(async (input: RequestInfo | URL) => {
    const url = String(input instanceof Request ? input.url : input)
    calls.push(new URL(url, location.href).pathname)
    const body = url.includes('/api/versions') ? { versions: ['v1', 'v2'] } : null
    return new Response(JSON.stringify(body), { status: 200, headers: { 'Content-Type': 'application/json' } })
  })
})
afterEach(() => { vi.restoreAllMocks() })

// past the advisory's 200 ms coalescing window
const settle = async () => { await frames(); await new Promise(r => setTimeout(r, 300)); await frames() }

describe('ParamRenderer — reloads on its own inputs only', () => {
  it('an unrelated param write refetches neither the versions nor the advisory, and re-picks nothing', async () => {
    const param = { key: 'valueName', label: 'Segmentation', type: 'valueNameSelection', field: 'labels',
                    backendAdvisory: true } as unknown as ParamDef
    const images = [{ uid: 'i1', name: 'i1', status: 'done', labels: { A: {} }, filepaths: {} }] as unknown as CciaImage[]
    const state = reactive({ values: { valueName: 'A', other: 1 } as Record<string, unknown> })
    let emits = 0
    mountInto({
      // a fresh context object per render, as TaskRunner / ChainModule's `paramContext` computed is
      render: () => h(ParamRenderer, {
        param, modelValue: 'A',
        context: { projectUid: 'p1', funName: 'segment.cellpose', images, values: { ...state.values } },
        'onUpdate:modelValue': () => { emits++ },
      }),
    })
    await settle()
    const versions = () => calls.filter(c => c === '/api/versions').length
    const validates = () => calls.filter(c => c === '/api/tasks/validate').length
    expect(versions()).toBe(1)
    expect(validates()).toBe(1)
    const emitsAtStart = emits

    state.values = { ...state.values, other: 2 }
    await settle()
    state.values = { ...state.values, other: 3 }
    await settle()

    expect({ versions: versions(), validates: validates(), emits: emits - emitsAtStart })
      .toEqual({ versions: 1, validates: 1, emits: 0 })
  })

  it('a task finishing on the image re-asks the advisory, whatever its reloadOn names', async () => {
    const param = { key: 'model', label: 'Model', type: 'string', backendAdvisory: true } as unknown as ParamDef
    const images = [{ uid: 'i1', name: 'i1', status: 'done', filepaths: {} }] as unknown as CciaImage[]
    let project!: ReturnType<typeof useProjectStore>
    mountInto({
      setup() {
        project = useProjectStore()
        return () => h(ParamRenderer, { param, modelValue: 'm',
          context: { projectUid: 'p1', funName: 'cleanupImages.denoise', images, values: { model: 'm' } } })
      },
    })
    await settle()
    const validates = () => calls.filter(c => c === '/api/tasks/validate').length
    expect(validates()).toBe(1)
    project.bumpDataVersion('i1')       // what task:done does
    await settle()
    expect(validates()).toBe(2)
  })
})
