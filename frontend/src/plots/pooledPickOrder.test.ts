// RESULT-REVIEW: result-f43a7905
// Correct opens the viewer on the lane picked first, which is the first id stored. Rebuilding a pooled
// selection from its lanes must keep the order they were picked in, not the order the lanes came in.
import { it, expect } from 'vitest'
import { selectedLanes, storedSelection } from './trackScheme'

it('first picked lane stays first after shift-clicks on a pooled timeline', () => {
  const src = ['A', 'B'].map(v => ({ label: v, imageUid: 'u', valueName: v }))
  const keys = ['A:9', 'A:4', 'A:2', 'B:2']   // response order (an unordered Julia Dict)
  let store: Record<string, string[]> = { A: [], B: [] }
  for (const hit of ['A:2', 'A:4', 'A:9']) {
    const next = new Set(selectedLanes(keys, src, 'u', v => store[v]))
    next.add(hit)
    store = storedSelection([...next], src)
  }
  expect(store.A[0]).toBe('2')
})
