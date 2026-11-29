// RESULT-REVIEW: result-6f83dd25
// The run pick is shared by the viewer (one image) and the canvas picker (a set's union of runs). A run
// the pick never saw — another image's, older or newer — must not change it, or the canvas lists a
// different run than the viewer shows: a pick holds by run name.
import { it, expect } from 'vitest'
import { shownRuns, withShownRuns } from './popRuns'

const viewerPops = [{ run: 'A', runAt: '2026-11-01T00:00:00' }, { run: 'B', runAt: '2026-11-02T00:00:00' }]

it('an older run from another image keeps the pick', () => {
  const p = withShownRuns({}, 'cells', 'clust', viewerPops, ['A'])
  expect(shownRuns(p, 'cells', 'clust', viewerPops)).toEqual(['A'])
  expect(shownRuns(p, 'cells', 'clust', [...viewerPops, { run: 'C', runAt: '2026-10-01T00:00:00' }])).toEqual(['A'])
})

it('a newer run from another image does not change the pick', () => {
  const p = withShownRuns({}, 'cells', 'clust', viewerPops, ['A'])
  expect(shownRuns(p, 'cells', 'clust', [...viewerPops, { run: 'D', runAt: '2026-11-25T00:00:00' }])).toEqual(['A'])
})
