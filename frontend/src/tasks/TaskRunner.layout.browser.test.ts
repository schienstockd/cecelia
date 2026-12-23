// A short task panel (a small window, or the Next footer under the runner) with a tall Function section
// — a long purpose and the When-to-use lists open — still shows the Run button. The params used to be
// the only section that could shrink; once they reached zero the Function section pushed Run past the
// panel's clipped bottom, with no scrollbar to reach it.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { h } from 'vue'
import { createMemoryHistory, createRouter } from 'vue-router'
import TaskRunner from './TaskRunner.vue'
import { frames, mountInto } from '../test/browser/mount'
import type { TaskDef } from './types'

beforeEach(() => {
  // the runner asks the backend for envs, drafts, run choices… — answer every one with nothing
  vi.spyOn(window, 'fetch').mockImplementation(async () =>
    new Response('null', { status: 200, headers: { 'Content-Type': 'application/json' } }))
})
afterEach(() => { vi.restoreAllMocks() })

const lines = (n: number, what: string) =>
  Array.from({ length: n }, (_, i) => `${what} ${i + 1}: a line long enough to wrap twice in a narrow side panel of the task runner`)

const def = {
  fun_name: 'demo.tall', label: 'Tall function', module: 'demo',
  purpose: 'A purpose that runs on for a while, so that it wraps over several lines in a narrow panel and '
         + 'takes real height away from everything under it in the runner.',
  useWhen: lines(6, 'Use'), notWhen: lines(6, 'Not'),
  params: [{ key: 'n', label: 'N', type: 'int', default: 1 }],
} as unknown as TaskDef

describe('TaskRunner — a short panel keeps Run in view', () => {
  it('the Run button sits inside the panel when the Function section is taller than the panel', async () => {
    const router = createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)*', component: { render: () => null } }] })
    const host = mountInto({
      render: () => h('div', { style: 'width:280px;height:360px;display:flex;flex-direction:column' }, [
        h(TaskRunner, { defs: [def], module: 'demo', selectedUids: [], selectedNames: [] }),
      ]),
    }, app => app.use(router))
    await frames()
    const toggle = host.querySelector<HTMLButtonElement>('.fn-when-toggle')!
    if (toggle.getAttribute('aria-expanded') !== 'true') toggle.click()
    await frames()

    const panel = host.querySelector('.task-runner')!.getBoundingClientRect()
    const run = host.querySelector('.run-btn')!.getBoundingClientRect()
    expect(host.querySelector('.fn-when-body')).not.toBeNull()
    expect(run.height).toBeGreaterThan(0)
    expect(run.bottom).toBeLessThanOrEqual(panel.bottom + 0.5)
  })
})

describe('TaskRunner — the Parameters heading fits the panel', () => {
  it('Reset to defaults sits inside the panel beside Copy… and the µm scale', async () => {
    const um = { ...def, params: [{ key: 'd', label: 'D', type: 'float', default: 10, min: 1, max: 100, unit: 'um' }] } as unknown as TaskDef
    const router = createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)*', component: { render: () => null } }] })
    const host = mountInto({
      render: () => h('div', { style: 'width:280px;height:700px;display:flex;flex-direction:column' }, [
        h(TaskRunner, { defs: [um], module: 'demo', selectedUids: [], selectedNames: [] }),
      ]),
    }, app => app.use(router))
    await frames()
    const row = host.querySelector('.params-section .cc-panel-heading')!
    expect(row.querySelector('.um-scale')).not.toBeNull()
    // the longest label auto picks (very fine pixels)
    row.querySelector<HTMLOptionElement>('.um-scale option')!.textContent = 'µm ×0.05 auto'
    await frames()
    const section = host.querySelector('.params-section')!, pad = parseFloat(getComputedStyle(section).paddingRight)
    expect(row.querySelector('.pi-refresh')!.closest('button')!.getBoundingClientRect().right)
      .toBeLessThanOrEqual(section.getBoundingClientRect().right - pad + 0.5)
  })
})
