// RESULT-REVIEW: result-dcc84828
// Bout duration per partner, handed to Claude as text: it is not the plot per contact, and says what it leaves out.
import { describe, it, expect } from 'vitest'
import { plotSummaryText } from './plotSummary'
import type { PlotDataResponse } from '../plots/types'

describe('plot summary of bout durations per partner', () => {
  const curve = { unit: '', time: [1, 3, 6], survival: [5 / 6, 5 / 12, 0], atRisk: [6, 4, 1], events: [1, 2, 1], cutAt: [2, 5], median: 3, followed: 6, n: 6 }
  const r = (boutPer: 'contact' | 'partner') => ({ chartType: 'survival', measure: 'live.cell.contact#flow./T', statUnit: 'individual', boutPer,
    partnerLists: { ready: 3, untracked: 0, rerun: 2 },
    series: [{ pop: 'T/A', value_name: 'T', uID: '', group: '', n: 6, median: 3, followed: 6, nLeftOut: 4, nUnits: 1, nInRange: 50, nNoTrack: 9, boutCurves: [curve] }],
  }) as unknown as PlotDataResponse
  it('summary says partner', () => {
    expect(plotSummaryText(r('partner'))).not.toBe(plotSummaryText(r('contact')))
    expect(plotSummaryText(r('partner'))).toContain('6 partner bouts')
  })
  it('says which targets and images are missing', () => {
    expect(plotSummaryText(r('partner'))).toContain('18% of targets in range left out: not tracked; 2 images left out: run contacts again')
    expect(plotSummaryText(r('contact'))).not.toContain('not tracked')
  })
})
