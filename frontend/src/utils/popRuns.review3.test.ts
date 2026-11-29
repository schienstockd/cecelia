// RESULT-REVIEW: result-8f925b66
// A pick is shared by every image of a project, whose runs and run stamps differ per image. It must
// mean the same on each: the picked runs by name where an image has them, else that image's newest —
// never a mix decided by one image's stamps.
import { it, expect } from 'vitest'
import { shownRuns, withShownRuns } from './popRuns'

it('a pick reads the same on every image of the project', () => {
  const img1 = [{ run: 'A', runAt: '2026-11-01T00:00:00' }, { run: 'B', runAt: '2026-11-02T00:00:00' }]
  const p = withShownRuns({}, 'cells', 'clust', img1, ['A'])
  const img2 = [{ run: 'A', runAt: '2026-11-01T00:00:00' }, { run: 'B', runAt: '2026-11-10T00:00:00' }]
  const img3 = [{ run: 'X', runAt: '2026-11-20T00:00:00' }, { run: 'Y', runAt: '2026-11-25T00:00:00' }]
  expect(shownRuns(p, 'cells', 'clust', img1)).toEqual(['A'])
  expect(shownRuns(p, 'cells', 'clust', img2)).toEqual(['A'])
  expect(shownRuns(p, 'cells', 'clust', [...img1, ...img2])).toEqual(['A'])
  expect(shownRuns(p, 'cells', 'clust', img3)).toEqual(['Y'])
})
