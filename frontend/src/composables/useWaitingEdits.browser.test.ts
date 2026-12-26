// While edits made in the viewer wait, the timeline shows the tracks before them: it says so, and its queue can't be
// applied, which the server would refuse (`waiting_edits_refusal`).
import { afterEach, beforeEach, expect, it, vi } from 'vitest'
import { h, reactive } from 'vue'
import TrackSchemeView from '../components/plots/TrackSchemeView.vue'
import CorrectionCockpit from '../components/correction/CorrectionCockpit.vue'
import { useProjectStore } from '../stores/project'
import { useTrackOpsQueueStore, trackOpsKey } from '../stores/trackOpsQueue'
import { useWsStore } from '../stores/ws'
import { mountInto } from '../test/browser/mount'

const json = (d: unknown) => new Response(JSON.stringify(d), { headers: { 'Content-Type': 'application/json' } })
const t = [0, 1, 2]
let state: Record<string, unknown> = {}
let hold: Promise<void> | null = null
beforeEach(() => {
  state = { valueName: 'B', seq: 3, pending: 2 }; hold = null
  vi.stubGlobal('fetch', vi.fn(async (url: string) => {
    const u = String(url)
    if (u.includes('/api/labels/edits')) { const s = json(state); await hold; return s }
    if (u.includes('/api/gating/channels')) return json({ valueNames: ['B'], trackedValueNames: ['B'], valueName: 'B' })
    if (u.includes('/api/tracking/paths')) return json({ groups: [{ imageUids: ['img1'], valueName: 'B', tracked: true, total: 1, shown: 1, paths: { 1: { t, x: t, y: t } } }] })
    return json({})
  }))
})
afterEach(() => { vi.unstubAllGlobals(); vi.restoreAllMocks() })

const SAID = '2 edits wait in the viewer. Shown: tracks before them.'
function open() {
  const heard: Record<string, ((m: Record<string, unknown>) => void)[]> = {}, sent: unknown[] = []
  const imageUids = ['img1'], view = reactive({})
  let queue!: ReturnType<typeof useTrackOpsQueueStore>
  const host = mountInto({
    setup: () => {
      const ws = useWsStore(), project = useProjectStore()
      vi.spyOn(ws, 'on').mockImplementation((type, f) => { (heard[type] ??= []).push(f as never) })
      vi.spyOn(ws, 'send').mockImplementation(m => { sent.push(m); return true as never })
      project.loadedProjectUid = 'p'; project.openImageUid = 'img1'
      queue = useTrackOpsQueueStore()
      queue.set(trackOpsKey('p', 'img1', 'B'), [{ op: 'track.remove', trackIds: [1] }])
    },
    render: () => h('div', [
      h('div', { style: 'width:600px;height:400px;display:flex;flex-direction:column' }, [
        h(TrackSchemeView, { projectUid: 'p', imageUids, setUid: null, state: view })]),
      h(CorrectionCockpit)]),
  })
  const apply = () => document.querySelector<HTMLButtonElement>('[data-guide="correction.apply"]')!
  const say = (type: string, m: Record<string, unknown>) => heard[type].forEach(f => f({ projectUid: 'p', imageUid: 'img1', ...m }))
  const enter = () => host.querySelector('.tsv')!.dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true }))
  return { host, apply, say, sent, enter }
}

it('the timeline says so and Apply is off, by button and by key, until they are written', async () => {
  const { host, apply, say, sent, enter } = open()
  await vi.waitFor(() => expect(host.textContent).toContain(SAID))
  await vi.waitFor(() => expect(apply().textContent).toContain('Apply 1'))
  expect(apply().disabled).toBe(true)
  enter()
  await vi.waitFor(() => expect(host.textContent).toContain('Press Update measures or undo them in the viewer first'))
  expect(sent).toEqual([])
  state = { valueName: 'B', seq: 4, pending: 0 }
  say('task:status', { status: 'done' })
  await vi.waitFor(() => expect(apply().disabled).toBe(false))
  expect(host.textContent).not.toContain('Shown: tracks before')
  enter()
  await vi.waitFor(() => expect(sent).toHaveLength(1))
})
it('follows edits as they are made, of this segmentation only, and an older reply changes nothing', async () => {
  state = { valueName: 'B', seq: 0, pending: 0 }
  let answer = () => {}
  hold = new Promise<void>(r => { answer = r })
  const { host, apply, say } = open()
  await vi.waitFor(() => expect(vi.mocked(fetch).mock.calls.filter(c => String(c[0]).includes('/api/labels/edits'))).toHaveLength(2))
  say('labels:edited', { valueName: 'A', seq: 9, pending: 5 })
  say('labels:edited', { valueName: 'B', seq: 1, pending: 1 })
  await vi.waitFor(() => expect(host.textContent).toContain('1 edit waits in the viewer. Shown: tracks before it.'))
  answer(); await new Promise(r => setTimeout(r, 50))
  expect(host.textContent).toContain('1 edit waits')
  expect(apply().disabled).toBe(true)
  say('labels:edited', { valueName: 'B', seq: 2, pending: 0 })            // undone
  await vi.waitFor(() => expect(host.textContent).not.toContain('Shown: tracks before'))
})
