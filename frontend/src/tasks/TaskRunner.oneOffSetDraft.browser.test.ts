// RESULT-REVIEW: result-da5d9339
// Edits typed with two images selected and run on one must not wait in the set's draft.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { h, reactive, ref } from 'vue'
import { createMemoryHistory, createRouter } from 'vue-router'
import TaskRunner from './TaskRunner.vue'
import { frames, mountInto } from '../test/browser/mount'
import { useProjectMetaStore } from '../stores/projectMeta'
import { useProjectStore } from '../stores/project'
import { useWsStore } from '../stores/ws'
import segmentCorrect from '../../../app/src/tasks/segment/correct.json'
import type { TaskDef } from './types'

const OLD = '[{"op":"label.remove","t":0,"labels":[3]}]'
const NEW = '[{"op":"label.remove","t":0,"labels":[8]}]'
const def = { ...segmentCorrect, module: 'segment', requires: undefined } as unknown as TaskDef

beforeEach(() => {
  vi.spyOn(window, 'fetch').mockImplementation(async (url) =>
    new Response(String(url).includes('/api/tasks/funparams?')
      ? JSON.stringify({ params: { valueName: 'B', labelOps: OLD }, matched: true }) : 'null',
    { status: 200, headers: { 'Content-Type': 'application/json' } }))
})
afterEach(() => { vi.restoreAllMocks() })

async function openForm() {
  const router = createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)*', component: { render: () => null } }] })
  const sent: Record<string, unknown>[] = []
  const defs = ref<TaskDef[]>([])
  const sel = reactive({ uids: ['I'] })
  const host = mountInto({
    setup() {
      useProjectMetaStore().current = { uid: 'P', name: 'P' } as never
      const project = useProjectStore()
      project.sets = [{ uid: 'S', name: 'S', images: [{ uid: 'I', name: 'I', labels: { B: ['B.zarr'] } }, { uid: 'J', name: 'J', labels: { B: ['B.zarr'] } }] }] as never
      project.activeSetUid = 'S'
      vi.spyOn(useWsStore(), 'send').mockImplementation((m: Record<string, unknown>) => { sent.push(m) })
      // the page's functions arrive after the form mounts, as in the app (`useTaskDefs`)
      return () => h('div', { style: 'width:320px;height:700px;display:flex;flex-direction:column' }, [
        h(TaskRunner, { defs: defs.value, module: 'segment', selectedUids: sel.uids, selectedNames: sel.uids })])
    },
  }, app => app.use(router))
  await frames()
  defs.value = [def]
  await vi.waitFor(() => expect(vi.mocked(window.fetch).mock.calls.some(c => String(c[0]).includes('/api/tasks/funparams?'))).toBe(true))
  await frames(4)
  const edits = () => host.querySelector<HTMLInputElement>('.params-section input[type="text"], .params-section textarea')!
  const run = async () => { host.querySelector<HTMLButtonElement>('.run-btn')!.click(); await frames(4) }
  const runs = () => sent.filter(m => m.type === 'task:run').map(m => m.params as Record<string, unknown>)
  return { edits, run, runs, sel, defs }
}

const type = async (el: HTMLInputElement) => {
  el.value = NEW
  el.dispatchEvent(new Event('input', { bubbles: true }))
  el.dispatchEvent(new Event('change', { bubbles: true }))
  await frames(4)
}

describe('TaskRunner — a correction run on a narrower selection than it was typed on', () => {
  it('edits typed on I and on I+J, run on I, do not come back on I+J', async () => {
    const { edits, run, runs, sel, defs } = await openForm()
    await type(edits())
    sel.uids = ['I', 'J']; await frames(6)
    await type(edits())                      // an edit while both are selected writes the set's draft
    sel.uids = ['I']; await frames(10)
    await run()
    expect(runs().map(p => p.labelOps)).toEqual([NEW])
    sel.uids = ['I', 'J']; await frames(6)
    // another function and back: the form reloads from the set's draft
    defs.value = [{ ...def, task: 'other', fun_name: 'segment.other' } as TaskDef]; await frames(6)
    defs.value = [def]; await frames(10)
    await run()
    expect(runs().slice(1).map(p => p.labelOps)).toEqual(['[]', '[]'])
  })
})
