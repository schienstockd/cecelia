import { describe, it, expect } from 'vitest'
import {
  issueKey, KIND_LABEL, thresholdQuery, thresholdsChanged, THRESHOLD_FIELDS, selectionSummary, selectedTracks,
  type TrackIssue,
} from './trackCorrection'

const issue = (over: Partial<TrackIssue> = {}): TrackIssue => ({
  kind: 'gap', op: { op: 'track.join', trackIds: [1, 2] },
  trackIds: [1, 2], atT: 5, centroid: [0, 0], severity: 1, reason: 'because', ...over,
})

describe('issueKey', () => {
  it('is stable across a re-rank — keyed on the OP, not severity or reason', () => {
    const a = issue({ severity: 9, reason: 'one wording' })
    const b = issue({ severity: 1, reason: 'quite another' })
    expect(issueKey(a)).toBe(issueKey(b))
  })
  it('separates different ops on the same tracks', () => {
    expect(issueKey(issue({ op: { op: 'track.join', trackIds: [1, 2] } })))
      .not.toBe(issueKey(issue({ op: { op: 'track.remove', trackIds: [1, 2] } })))
  })
  it('separates the same op at different timepoints', () => {
    const at = (t: number) => issueKey(issue({ op: { op: 'track.split', trackId: 1, atT: t } }))
    expect(at(3)).not.toBe(at(9))
  })
})

describe('KIND_LABEL', () => {
  it('covers every signature the detector emits', () => {
    for (const k of ['gap', 'touch', 'merged', 'jump', 'short', 'duplicate']) expect(KIND_LABEL[k]).toBeTruthy()
  })
})

// ── Detector thresholds (P4e) ─────────────────────────────────────────────────
describe('thresholdQuery', () => {
  const defaults = { gapFrames: 3, gapSteps: 3, jumpFactor: 4, jumpQuantile: 0.99, minLen: 5 }

  it('sends only what the user moved', () => {
    // an untouched panel must take the SERVER's defaults — duplicating them in TS is how the two
    // drift apart
    expect(thresholdQuery({ ...defaults }, defaults)).toBe('')
    expect(thresholdQuery({}, defaults)).toBe('')
    expect(thresholdQuery({ gapSteps: 5 }, defaults)).toBe('&gapSteps=5')
  })

  it('sends several, in a stable order', () => {
    expect(thresholdQuery({ minLen: 8, gapFrames: 1 }, defaults)).toBe('&gapFrames=1&minLen=8')
  })

  it('knows whether anything changed', () => {
    expect(thresholdsChanged({}, defaults)).toBe(false)
    expect(thresholdsChanged({ jumpFactor: 2 }, defaults)).toBe(true)
  })

  it('every field is settable and explained', () => {
    for (const f of THRESHOLD_FIELDS) {
      expect(f.label).toBeTruthy()
      expect(f.tip.length).toBeGreaterThan(20)
      expect(f.step).toBeGreaterThan(0)
    }
  })
})

describe('the viewer bridge', () => {
  const sel = { valueName: 'memTom', labels: [1, 2, 3, 4], nLabels: 4, nUntracked: 1,
                tracks: [{ track: 7, nCells: 2 }, { track: 9, nCells: 1 }] }

  it('says what was drawn and what it resolved to, untracked cells separately', () => {
    // "4 cells, 2 tracks" would hide that one of them belongs to no track — which is exactly the
    // cell points.add exists for
    expect(selectionSummary(sel)).toBe('4 cells · 2 tracks · 1 untracked')
    expect(selectionSummary({ ...sel, nUntracked: 0 })).toBe('4 cells · 2 tracks')
    expect(selectionSummary({ ...sel, nLabels: 1, labels: [1], tracks: [{ track: 7, nCells: 1 }],
                              nUntracked: 0 })).toBe('1 cell · 1 track')
  })

  it('is empty when nothing is drawn', () => {
    expect(selectionSummary(null)).toBe('')
    expect(selectionSummary({ ...sel, nLabels: 0, labels: [], tracks: [] })).toBe('')
  })

  it('keeps the server order — most cells inside the region first', () => {
    // so preselecting the top two makes "draw around the break, hit Join" do the obvious thing
    expect(selectedTracks(sel)).toEqual([7, 9])
    expect(selectedTracks(null)).toEqual([])
  })
})
