// A pooled timeline shows several segmentations, each with its own edit log: edits waiting in any count.
import { afterEach, beforeEach, expect, it, vi } from 'vitest'
import { effectScope, ref, type EffectScope } from 'vue'
import { useWaitingEdits } from './useWaitingEdits'

const heard: Record<string, (m: Record<string, unknown>) => void> = {}
vi.mock('../stores/ws', () => ({ useWsStore: () => ({
  on: (type: string, f: (m: Record<string, unknown>) => void) => { heard[type] = f }, off: () => {} }) }))

let pending: Record<string, number> = {}
let scope: EffectScope
beforeEach(() => {
  pending = { A: 0, B: 2 }
  scope = effectScope()
  vi.stubGlobal('fetch', vi.fn(async (url: string) => {
    const vn = new URL(String(url), 'http://x').searchParams.get('valueName')!
    return new Response(JSON.stringify({ valueName: vn, seq: 3, pending: pending[vn] }))
  }))
})
afterEach(() => { scope.stop(); vi.unstubAllGlobals() })

const open = (names: string[]) => {
  const valueNames = ref(names)
  return { valueNames, ...scope.run(() => useWaitingEdits(ref('p'), ref('img1'), valueNames))! }
}
const edited = (valueName: string, seq: number, n: number) =>
  heard['labels:edited']({ projectUid: 'p', imageUid: 'img1', valueName, seq, pending: n })

it('counts the edits waiting in every segmentation shown', async () => {
  const { count, note } = open(['A', 'B'])
  await vi.waitFor(() => expect(count.value).toBe(2))
  edited('A', 1, 9)                                        // older than what A's log said
  expect(count.value).toBe(2)
  edited('A', 4, 1)
  expect(note.value).toBe('3 edits wait in the viewer. Shown: tracks before them.')
  edited('C', 9, 5)                                        // not on screen
  expect(count.value).toBe(3)
})
it('follows the segmentations shown', async () => {
  const { valueNames, count, note } = open(['A'])
  await vi.waitFor(() => expect(fetch).toHaveBeenCalledTimes(1))
  expect(note.value).toBe('')
  valueNames.value = ['A', 'B']
  await vi.waitFor(() => expect(count.value).toBe(2))
  valueNames.value = ['A']
  await vi.waitFor(() => expect(count.value).toBe(0))
})
