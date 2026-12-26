// A→B switch where A's reply arrives last: A's answer must not land under B. The fake server answers
// image `i1` late and `i2` at once, and ignores the abort, so what is tested is the loader's own check.
import { afterEach, beforeEach, expect, it, vi } from 'vitest'
import { computed, h, reactive, toRef } from 'vue'
import ParamRenderer from '../../tasks/ParamRenderer.vue'
import QuickMovie from '../../components/QuickMovie.vue'
import { useFlowPlanes } from '../../composables/useFlowPlanes'
import type { ParamDef } from '../../tasks/types'
import type { CciaImage } from '../../stores/project'
import { mountInto } from './mount'

const LATE_MS = 250
const wait = (ms: number) => new Promise(r => setTimeout(r, ms))
let answers: Record<string, (first: boolean) => unknown> = {}
let asked: string[] = []

beforeEach(() => {
  asked = []
  vi.stubGlobal('fetch', vi.fn(async (input: string) => {
    const u = new URL(String(input), location.origin)
    const answer = answers[u.pathname]
    if (!answer) return new Response('null', { headers: { 'Content-Type': 'application/json' } })
    const uid = u.searchParams.get('imageUid') ?? u.searchParams.get('imageUids')
    asked.push(uid!)
    if (uid === 'i1') await wait(LATE_MS)
    return new Response(JSON.stringify(answer(uid === 'i1')), { headers: { 'Content-Type': 'application/json' } })
  }))
})
afterEach(() => vi.unstubAllGlobals())

const image = (uid: string) => ({ uid, name: uid, status: 'done', labels: { A: {} }, filepaths: {} }) as unknown as CciaImage

it('the version chips are the shown image’s', async () => {
  answers = { '/api/versions': first => ({ versions: first ? ['v1', 'v2', 'v7'] : ['v1', 'v2'] }) }
  const param = { key: 'valueName', label: 'Segmentation', type: 'valueNameSelection', field: 'labels' } as unknown as ParamDef
  const s = reactive({ uid: 'i1' })
  mountInto({ render: () => h(ParamRenderer, { param, modelValue: 'A',
    context: { projectUid: 'p', funName: 'f', images: [image(s.uid)], values: { valueName: 'A' } } }) })
  await wait(50); s.uid = 'i2'
  await wait(LATE_MS + 150)
  expect(asked).toEqual(['i1', 'i2'])
  expect(document.body.textContent).toContain('v2')
  expect(document.body.textContent).not.toContain('v7')
})

it('the flow sliders end where the shown image does', async () => {
  answers = { '/api/images/geometry': first => first ? { sizeT: 90, sizeZ: 9 } : { sizeT: 5, sizeZ: 2 } }
  const s = reactive({ imageUid: 'i1' })
  let flow!: ReturnType<typeof useFlowPlanes>
  mountInto({ setup() { flow = useFlowPlanes(toRef(() => s) as never, computed(() => null)); return () => null } })
  await wait(50); s.imageUid = 'i2'
  await wait(LATE_MS + 150)
  expect(asked).toEqual(['i1', 'i2'])
  expect(flow.extent.value).toEqual({ t: 5, z: 2 })
})

it('the movie form offers ROIs only for an image that has them', async () => {
  answers = { '/api/rois': first => ({ suffix: '', labels: [], rois: first ? [{ id: 'r1', status: 'accepted' }] : [] }) }
  const s = reactive({ uid: 'i1' })
  mountInto({ render: () => h(QuickMovie, { projectUid: 'p', img: image(s.uid) } as never) })
  await wait(50); s.uid = 'i2'
  await wait(LATE_MS + 150)
  expect(asked).toEqual(['i1', 'i2'])
  expect(document.body.textContent).not.toContain('ROIs')
})
