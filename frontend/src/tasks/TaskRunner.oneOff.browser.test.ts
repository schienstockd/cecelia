// A correction's edit list is for one run (`oneOff`, tasks/paramValues.ts): the form must not open with
// the last run's edits, nor keep them once sent — either way the next Run would edit the labels twice.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { h, ref } from 'vue'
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
  const host = mountInto({
    setup() {
      useProjectMetaStore().current = { uid: 'P', name: 'P' } as never
      const project = useProjectStore()
      project.sets = [{ uid: 'S', name: 'S', images: [{ uid: 'I', name: 'I', labels: { B: ['B.zarr'] } }] }] as never
      project.activeSetUid = 'S'
      vi.spyOn(useWsStore(), 'send').mockImplementation((m: Record<string, unknown>) => { sent.push(m) })
      // the page's functions arrive after the form mounts, as in the app (`useTaskDefs`)
      return () => h('div', { style: 'width:320px;height:700px;display:flex;flex-direction:column' }, [
        h(TaskRunner, { defs: defs.value, module: 'segment', selectedUids: ['I'], selectedNames: ['I'] })])
    },
  }, app => app.use(router))
  await frames()
  defs.value = [def]
  await vi.waitFor(() => expect(vi.mocked(window.fetch).mock.calls.some(c => String(c[0]).includes('/api/tasks/funparams?'))).toBe(true))
  await frames(4)
  const edits = () => host.querySelector<HTMLInputElement>('.params-section input[type="text"], .params-section textarea')!
  const run = async () => { host.querySelector<HTMLButtonElement>('.run-btn')!.click(); await frames(4) }
  const runs = () => sent.filter(m => m.type === 'task:run').map(m => m.params as Record<string, unknown>)
  return { edits, run, runs }
}

describe('TaskRunner — a correction form', () => {
  it('opens on the last label set, without the last edits', async () => {
    const { edits, run, runs } = await openForm()
    expect(edits().value).toBe('[]')
    await run()
    expect(runs()).toEqual([{ valueName: 'B', labelOps: '[]' }])
  })

  it('sends typed edits once', async () => {
    const { edits, run, runs } = await openForm()
    edits().value = NEW
    edits().dispatchEvent(new Event('input', { bubbles: true }))
    edits().dispatchEvent(new Event('change', { bubbles: true }))
    await frames(4)
    await run()
    expect(edits().value).toBe('[]')
    await run()
    expect(runs().map(p => p.labelOps)).toEqual([NEW, '[]'])
  })
})
