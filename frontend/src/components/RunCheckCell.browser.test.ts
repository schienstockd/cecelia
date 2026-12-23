// Checking a result from the image table's Status cell, against a stand-in server that keeps the check
// as the run log does: tick, reload the page, still ticked. And the sidebar's tick beside the dots.
// The served fields are `checkable_runs`' (app/src/run_checks.jl; pinned in app/test/suite/run_checks.jl).
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { h, nextTick } from 'vue'
import { createMemoryHistory, createRouter } from 'vue-router'
import AppSidebar from './AppSidebar.vue'
import ImageTable from './ImageTable.vue'
import { useProjectStore, type CciaImage } from '../stores/project'
import { useProjectMetaStore } from '../stores/projectMeta'
import { useTaskDefsStore, type TaskDefSummary } from '../stores/taskDefs'
import { useTaskStore, type TaskEntry } from '../stores/tasks'
import type { CheckableRun, ImageChecks } from '../utils/checkedRuns'
import { frames, mountInto, unmountAll } from '../test/browser/mount'

const DRIFT = 'cleanupImages.driftCorrect', AF = 'cleanupImages.afCorrect'
const at = '2026-12-20T10:00:00'
let server: Record<string, ImageChecks>
let posts: Record<string, unknown>[]
let refuse = false

const json = (body: unknown, status = 200) =>
  new Response(JSON.stringify(body), { status, headers: { 'Content-Type': 'application/json' } })
const run = (fun: string, name: string, over: Partial<CheckableRun> = {}): CheckableRun =>
  ({ fun, name, ns: '', taskId: `t-${name}`, at, state: 'unchecked', ...over })

beforeEach(() => {
  refuse = false; posts = []
  server = { a: { runs: [run(AF, 'afCorrected'), run(DRIFT, 'driftCorrected')], ran: [AF, DRIFT] } }
  vi.stubGlobal('fetch', vi.fn(async (url: string, init?: RequestInit) => {
    if (String(url).startsWith('/api/analysis/lineage')) {
      expect(String(url)).toContain('checks=1')
      return json({ images: Object.entries(server).map(([uid, checks]) => ({ uid, name: uid, checks })) })
    }
    if (String(url) === '/api/images/handcheck') {
      const b = JSON.parse(String(init?.body)) as { imageUid: string; taskId: string; checked: boolean }
      posts.push(b)
      if (refuse) return json({ error: 'This result has changed since; reload the page' }, 409)
      const c = server[b.imageUid]
      server = { ...server, [b.imageUid]: { ...c, runs: c.runs.map(r => r.taskId !== b.taskId ? r
        : b.checked ? { ...r, state: 'checked' as const, by: 'Sam', checkedAt: '2026-12-23T11:00:00' }
        : { ...r, state: 'unchecked' as const, by: undefined, checkedAt: undefined }) } }
      return json({ ok: true, checks: server[b.imageUid] })
    }
    return json({})
  }))
})
afterEach(() => { vi.unstubAllGlobals() })

const image = (uid: string, fields: Partial<CciaImage> = {}) => ({ uid, name: uid, status: 'done' as const, sizeC: 2,
  filepaths: { default: 'x.ome.zarr' }, runLog: [{ fun: DRIFT, at }, { fun: AF, at }], ...fields }) as CciaImage

async function mountPage(images = [image('a')], tasks: Partial<TaskEntry>[] = [], module = 'cleanup') {
  let project!: ReturnType<typeof useProjectStore>
  const router = createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)*', component: { render: () => null } }] })
  const host = mountInto({
    setup() {
      project = useProjectStore()
      project.sets = [{ uid: 'set1', name: 's', images, recipe: 'intravital-timelapse' }] as typeof project.sets
      project.activeSetUid = 'set1'
      useProjectMetaStore().current = { uid: 'proj', name: 'p' } as never
      useTaskDefsStore().byFn = new Map([[DRIFT, { label: 'Drift correction' }], [AF, { label: 'AF correction' }]] as [string, TaskDefSummary][])
      useTaskStore().tasks = tasks.map((t, i) => ({ id: `q${i}`, seq: i, module, label: 'Drift correction', funName: DRIFT,
        params: {}, log: [], projectUid: 'proj', ...t })) as TaskEntry[]
      return () => h('div', { style: 'display:flex;width:1100px;height:500px' }, [
        h(AppSidebar), h('div', { style: 'flex:1;overflow:auto' }, [h(ImageTable, { setUid: 'set1', module })])])
    },
  }, app => app.use(router))
  await settle()
  return { host, selection: () => project.getImageSelection(module, 'set1') }
}
const settle = async () => { await new Promise(r => setTimeout(r)); await nextTick(); await frames(3) }

const cell = (host: HTMLElement) => host.querySelector<HTMLElement>('.check-cell')!
const text = (el: Element) => (el as HTMLElement).innerText.replace(/\s+/g, ' ').trim()
const items = () => [...document.querySelectorAll<HTMLButtonElement>('.cc-actions-menu [role=menuitemcheckbox]')]
const openList = async (host: HTMLElement) => { cell(host).querySelector('button')!.click(); await settle() }

describe('checking a result from the Status cell', () => {
  it('ticks the drift correction, and it is still ticked after a reload', async () => {
    const { host, selection } = await mountPage()
    expect(text(cell(host))).toBe('AF correction +1 more')
    await openList(host)
    expect(selection()).toEqual([])                    // opening the list is not picking the image
    expect(items().map(text)).toEqual(['AF correction Mark checked', 'Drift correction Mark checked'])
    items()[1].click()
    await settle()
    expect(posts).toEqual([{ projectUid: 'proj', imageUid: 'a', kind: 'user', checked: true, runAt: at, taskId: 't-driftCorrected' }])
    expect(items()[1].getAttribute('aria-checked')).toBe('true')      // the list stays open for the next one
    expect(text(cell(host))).toBe('AF correction 1 checked')

    unmountAll()
    const again = await mountPage()
    expect(text(cell(again.host))).toBe('AF correction 1 checked')
    await openList(again.host)
    expect(text(items()[1])).toMatch(/^Drift correction Sam, /)
    items()[0].click()
    await settle()
    expect(text(cell(again.host))).toBe('All 2 checked')
  })

  it('a refused check changes nothing on screen', async () => {
    const { host } = await mountPage()
    await openList(host)
    refuse = true
    items()[0].click()
    await settle()
    expect(text(cell(host))).toBe('AF correction +1 more')
  })

  it('an output being written again cannot be ticked, and the badge says it is running', async () => {
    server.a.runs[1].active = true
    const { host } = await mountPage(undefined, [{ imageUid: 'a', status: 'running' }])
    expect(text(cell(host))).toMatch(/^active AF correction/i)
    await openList(host)
    items()[1].click()
    await settle()
    expect(posts).toEqual([])
  })

  it('a page without checks keeps its plain badge', async () => {
    const { host } = await mountPage([image('a', { runLog: [{ fun: 'tracking.bayesian_tracking', at }] })], [], 'track')
    expect(cell(host).querySelector('button')).toBeNull()
    expect(text(cell(host))).not.toContain('correction')
  })
})

describe('the sidebar tick', () => {
  const rowOf = (host: HTMLElement, label: string) =>
    [...host.querySelectorAll<HTMLElement>('.flow-row')].find(r => text(r.querySelector('.nav-label')!) === label)!

  it('replaces the dot once every image is checked, without moving the label', async () => {
    const { host } = await mountPage()
    const x = () => rowOf(host, 'Cleanup').querySelector('.nav-label')!.getBoundingClientRect().left
    expect(rowOf(host, 'Cleanup').querySelector('.cc-dot-ok')).not.toBeNull()
    const before = x()
    await openList(host)
    for (const i of [0, 1]) { items()[i].click(); await settle() }
    expect(rowOf(host, 'Cleanup').querySelector('.flow-checked')).not.toBeNull()
    expect(rowOf(host, 'Cleanup').querySelector('.cc-dot')).toBeNull()
    expect(x()).toBe(before)
  })

  it('is the same green tick in the sidebar, the cell and every line of the list, in both colour schemes', async () => {
    server.a.runs = server.a.runs.map(r => ({ ...r, state: 'checked' as const, by: 'Sam', checkedAt: at }))
    try {
      const seen = new Set<string>()
      for (const theme of ['dark', 'light']) {
        document.documentElement.setAttribute('data-theme', theme)
        const { host } = await mountPage()
        await openList(host)
        const probe = Object.assign(document.createElement('i'), { style: 'color:var(--cc-sev-ok)' })
        document.body.append(probe)
        const green = getComputedStyle(probe).color
        probe.remove()
        const ticks = [rowOf(host, 'Cleanup').querySelector('.flow-checked')!, cell(host).querySelector('.check-tick')!,
                       ...items().map(i => i.querySelector('.check-tick')!)].map(e => getComputedStyle(e))
        expect(ticks.map(t => t.color)).toEqual([green, green, green, green])
        // an icon whose box snaps to 12px is drawn one pixel thin, which reads grey: 12.8px does on some rows
        for (const t of ticks) expect(parseFloat(t.fontSize)).toBeGreaterThanOrEqual(13)
        seen.add(green)
        unmountAll()
      }
      expect(seen.size).toBe(2)      // the schemes have their own green
    } finally { document.documentElement.removeAttribute('data-theme') }
  })
})
