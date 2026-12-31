// RESULT-REVIEW: result-1736e423
// Two segmentations of one image in a group: track 17 of each is another cell, and the exported rows say which.
import { expect, it } from 'vitest'
import { diagnosticsCsvRows, type DiagnosticsResponse } from './trackDiagnostics'

it('a dot\'s CSV row names the segmentation and population its track is of', () => {
  const src = (valueName: string, pop: string) => ({ imageUid: 'A', valueName, pop })
  const d = { valueName: 'B', tracked: true, groups: [{
    key: 'g', label: '', imageUids: ['A'], valueName: 'B', pop: '', popType: 'live', nSources: 3, timeStep: 1, tracked: true,
    sources: [src('B', ''), src('T', ''), src('T', '/P')],
    steps: { source: [0, 1, 2], track: [17, 17, 17], t: [5, 5, 5], step: [20, 3, 3], ratio: [8, 1, 1], flagged: [true, false, false],
             shown: 3, total: 3, factor: 4, cutoffs: [6, 6, 6] },
  }] } as unknown as DiagnosticsResponse
  const ids = diagnosticsCsvRows('steps', d).map(r => `${r.image}|${r.segmentation}|${r.population}|${r.track}`)
  expect(new Set(ids).size).toBe(3)
})
