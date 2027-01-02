import { describe, it, expect } from 'vitest'
import {
  availableModes, resolveMode, curvePoints, msdFitLine, modeHint, referenceLine,
  axisLabels, diagnosticsSummary, cohortSummary, cohortFindings, pairCapNote,
  diagnosticsCsvRows, diagCurveRows, diagCloudRows, diagFitRows, furthFitRows, lengthRows, orderRows, DIAG_LABEL,
  type DiagnosticsResponse, type DiagGroup, type DiagMode,
  headingCells, headingSummary, headingLine, bestHeadingModel, roseWedges, headingOverlay,
  trackDots, trackJumps, stepLimits, stepNote,
  type HeadingMovie,
} from './trackDiagnostics'

const curve = (lag: number[], value: (number | null)[]) =>
  ({ lag, value, sem: lag.map(() => 0.1), n: lag.map(() => 10) })

/** One group, with the meta the server sends beside its battery. */
const group = (over: Partial<DiagGroup> = {}): DiagGroup => ({
  key: 'g1', label: '', imageUids: ['fXgbTl'], valueName: 'memTom', pop: '', popType: 'live',
  nSources: 1, timeStep: 0.25, tracked: true, nTracks: 374,
  msd: curve([1, 2, 3], [7.4, 9.97, 11.12]),
  acor: curve([0, 1, 2], [1, -0.1, 0.05]),
  plane: { distance: [1, 20], angle: [30, 45], expected: 32.7, angleNear: 30, angleFar: 45, suspect: false },
  pairs: { angle: [89, 91], distance: [5, 60], shown: 2, total: 69751, meanAngleFar: 89.2, drifting: false,
           trend: { distance: [30], angle: [90] }, source: [0, 1], track: [3, 4], other: [5, 6], t: [0, 7], flagged: [true, false] },
  sources: [{ imageUid: 'A', valueName: 'T', pop: '' }, { imageUid: 'B', valueName: 'T', pop: '' }],
  steps: { source: [0, 1, 1], track: [3, 3, 4], t: [1, 2, 9], step: [20, 1, 2], ratio: [8, 1, 0.5],
           flagged: [true, false, false], shown: 3, total: 9000, factor: 4, cutoffs: [6.25, null] },
  drift: { p: 0.31, n: 576, meanStep: [0.054, -0.019], drifting: false, stepSpacing: 10, alpha: 0.05 },
  summary: { msdSlope: 0.462, motionKind: 'confined', persistenceLag: 0.57, nDuplicatePairs: 0 },
  findings: [],
  ...over,
})

const resp = (...groups: DiagGroup[]): DiagnosticsResponse =>
  ({ valueName: 'memTom', tracked: true, dropped: 0, groups })

const full = resp(group())
const g1 = group()
const untracked: DiagnosticsResponse = { valueName: 'x', tracked: false, groups: [] }

describe('availableModes', () => {
  it('offers every mode that has data', () => {
    expect(availableModes(full)).toEqual(['msd', 'acor', 'plane', 'pairs', 'steps'])
  })

  it('drops the volume-edge mode for 2D data rather than showing an empty box', () => {
    // the plane angle is defined only in 3D, and a 2D timelapse is the common case — an absent mode
    // beats a mode that explains why it is blank
    const twoD = resp(group({ plane: { ...g1.plane!, distance: [], angle: [] } }))
    expect(availableModes(twoD)).toEqual(['msd', 'acor', 'pairs', 'steps'])
  })

  // the cohort rule: ANY group, not every one. A 2D movie pooled beside a 3D one has no plane profile,
  // and hiding the mode for the whole plot would hide the arm that CAN answer the question.
  it('offers a mode that only one group has', () => {
    const mixed = resp(group({ key: 'a', plane: { ...g1.plane!, distance: [], angle: [] } }),
                       group({ key: 'b' }))
    expect(availableModes(mixed)).toContain('plane')
  })

  it('is empty for an untracked or missing response', () => {
    expect(availableModes(null)).toEqual([])
    expect(availableModes(untracked)).toEqual([])
  })
})

describe('resolveMode', () => {
  it('keeps the persisted mode when it still has data', () => {
    expect(resolveMode(full, 'pairs')).toBe('pairs')
  })

  it('falls back rather than rendering a mode with nothing in it', () => {
    // navigating from a 3D image to a 2D one leaves `plane` persisted in the panel
    const twoD = resp(group({ plane: { ...g1.plane!, distance: [], angle: [] } }))
    expect(resolveMode(twoD, 'plane')).toBe('msd')
    expect(resolveMode(full, 'nonsense')).toBe('msd')
  })

  it('is null when there is nothing at all', () => {
    expect(resolveMode(null, 'msd')).toBeNull()
  })
})

describe('curvePoints', () => {
  it('drops a null lag instead of plotting it as zero', () => {
    // "not assessed" is null on the wire (the server maps NaN → null); drawing it at 0 would invent
    // a measurement — an MSD of zero means "nothing moved", which is a different claim
    const pts = curvePoints(curve([1, 2, 3], [5, null, 7]))
    expect(pts.map(p => p.lag)).toEqual([1, 3])
  })

  it('carries sem and n, nulling a non-finite sem', () => {
    const c = { lag: [1], value: [5], sem: [null], n: [1] }
    expect(curvePoints(c)[0]).toMatchObject({ value: 5, sem: null, n: 1 })
  })

  it('is empty for an absent curve', () => {
    expect(curvePoints(undefined)).toEqual([])
  })
})

describe('msdFitLine', () => {
  it('draws the SERVER slope, not its own fit', () => {
    // exact power law: msd = lag^2. Passing a deliberately different slope must produce a line with
    // THAT slope — the number printed beside the plot and the line drawn on it are the same claim.
    const pts = [{ lag: 1, value: 1 }, { lag: 2, value: 4 }, { lag: 4, value: 16 }]
    const line = msdFitLine(pts, 1)!
    const slope = (Math.log(line[1].value) - Math.log(line[0].value)) /
                  (Math.log(line[1].lag) - Math.log(line[0].lag))
    expect(slope).toBeCloseTo(1, 10)
  })

  it('passes through the data when the slope matches it', () => {
    const pts = [{ lag: 1, value: 1 }, { lag: 2, value: 4 }, { lag: 4, value: 16 }]
    const line = msdFitLine(pts, 2)!
    expect(line[0]).toMatchObject({ lag: 1 })
    expect(line[0].value).toBeCloseTo(1, 8)
    expect(line[1].value).toBeCloseTo(16, 8)
  })

  it('is null without a slope or without two positive points', () => {
    const pts = [{ lag: 1, value: 1 }, { lag: 2, value: 4 }]
    expect(msdFitLine(pts, null)).toBeNull()
    expect(msdFitLine(pts, NaN)).toBeNull()
    expect(msdFitLine([{ lag: 1, value: 0 }, { lag: 2, value: 0 }], 1)).toBeNull()
    expect(msdFitLine([], 1)).toBeNull()
  })
})

describe('reference lines and labels', () => {
  it('each reference is a published expectation, not a house number', () => {
    expect(referenceLine('acor', full)!.value).toBeCloseTo(Math.exp(-1), 12)
    expect(referenceLine('plane', full)!.value).toBe(32.7)     // Beltman 2009
    expect(referenceLine('pairs', full)!.value).toBe(90)
    expect(referenceLine('msd', full)).toBeNull()              // the fit line IS the reference
  })

  it('takes the plane expectation from the server when it sends one', () => {
    const d = resp(group({ plane: { ...g1.plane!, expected: 31.0 } }))
    expect(referenceLine('plane', d)!.value).toBe(31.0)
  })

  it('every mode has a label, a hint and two axis labels', () => {
    for (const m of ['msd', 'acor', 'plane', 'pairs', 'steps'] as DiagMode[]) {
      expect(DIAG_LABEL[m]).toBeTruthy()
      expect(modeHint(m).length).toBeGreaterThan(10)
      const [x, y] = axisLabels(m)
      expect(x).toBeTruthy(); expect(y).toBeTruthy()
    }
  })

  it('lag axes are in frames — no invented time unit', () => {
    expect(axisLabels('msd')[0]).toMatch(/frames/)
    expect(axisLabels('acor')[0]).toMatch(/frames/)
  })
})

describe('diagnosticsSummary', () => {
  it('reads the scalars in words', () => {
    const s = diagnosticsSummary(g1)
    expect(s).toMatch(/374 tracks/)
    expect(s).toMatch(/confined \(slope 0.46\)/)
    expect(s).toMatch(/persistence 0.6 frames/)
  })

  it('never shows a drift p without the spacing it was computed at', () => {
    // the whole celltrackR caveat: the same data is significant or not depending on the spacing
    expect(diagnosticsSummary(g1)).toMatch(/drift p 0.310 @10f/)
  })

  it('omits what was not assessed instead of printing a placeholder', () => {
    const partial = group({
      summary: { msdSlope: null, motionKind: 'unknown', persistenceLag: null, nDuplicatePairs: 0 },
      drift: { ...g1.drift!, p: null },
    })
    expect(diagnosticsSummary(partial)).toBe('374 tracks')
  })

  it('is empty when nothing is computed', () => {
    expect(diagnosticsSummary(null)).toBe('')
    expect(diagnosticsSummary(group({ summary: undefined }))).toBe('')
  })
})

// The comparison IS the readout: one line naming each arm, because "WT random walk vs MerTK confined"
// is the sentence the plot exists to support.
describe('cohortSummary', () => {
  it('names each group when there are several', () => {
    const d = resp(group({ key: 'a', label: 'WT' }),
                   group({ key: 'b', label: 'MerTK', nTracks: 210 }))
    const s = cohortSummary(d)
    expect(s).toMatch(/WT: 374 tracks/)
    expect(s).toMatch(/MerTK: 210 tracks/)
  })

  it('keeps the bare reading for a single group — no label to repeat', () => {
    expect(cohortSummary(full)).toBe(diagnosticsSummary(g1))
  })

  it('is empty with no groups', () => {
    expect(cohortSummary(untracked)).toBe('')
    expect(cohortSummary(null)).toBe('')
  })
})

describe('cohortFindings', () => {
  it('says WHICH group raised each finding — a cohort\'s arms fail differently', () => {
    const f = { code: 'tracking.field_drift', level: 'warn', short: 'field drift', long: 'the field moves' }
    const d = resp(group({ key: 'a', label: 'WT', findings: [] }),
                   group({ key: 'b', label: 'MerTK', findings: [f] }))
    expect(cohortFindings(d)).toEqual([{ ...f, group: 'MerTK' }])
  })
})

describe('plot rows are tagged by group', () => {
  const d = resp(group({ key: 'a', label: 'WT' }), group({ key: 'b', label: 'MerTK' }))

  it('curve rows carry the group key and label', () => {
    const rows = diagCurveRows(d, 'msd')
    expect(rows).toHaveLength(6)
    expect(new Set(rows.map(r => r.g))).toEqual(new Set(['a', 'b']))
    expect(rows[0].label).toBe('WT')
  })

  it('cloud rows carry the group too', () => {
    expect(diagCloudRows(d, 'plane').map(r => r.g)).toEqual(['a', 'a', 'b', 'b'])
    expect(diagCloudRows(d, 'msd')).toEqual([])          // wrong mode → no rows, not a crash
  })

  it('each group gets a fit line from its OWN slope', () => {
    const steep = resp(group({ key: 'a', summary: { ...g1.summary!, msdSlope: 2 } }),
                       group({ key: 'b', summary: { ...g1.summary!, msdSlope: 1 } }))
    const rows = diagFitRows(steep)
    const slopeOf = (k: string) => {
      const [p, q] = rows.filter(r => r.g === k)
      return (Math.log(q.value) - Math.log(p.value)) / (Math.log(q.lag) - Math.log(p.lag))
    }
    expect(slopeOf('a')).toBeCloseTo(2, 8)
    expect(slopeOf('b')).toBeCloseTo(1, 8)
  })
})

describe('a skipped pair scan is not an empty one', () => {
  const skipped = resp(group({
    pairs: { angle: [], distance: [], trend: { distance: [], angle: [] }, source: [], track: [], other: [], t: [], flagged: [], shown: 0, total: 0, meanAngleFar: null,
             drifting: false, skipped: true, maxTracks: 800 },
  }))

  it('does not offer the mode', () => {
    // an empty scatter reads as "nothing suspicious", which is the opposite of "never looked"
    expect(availableModes(skipped)).not.toContain('pairs')
  })

  it('says so rather than showing a cap note', () => {
    expect(pairCapNote(skipped)).toMatch(/not checked above 800 tracks/)
  })
})

describe('dots that open in the viewer', () => {
  it('a pair names both tracks in the movie they are in, the flagged one last (on top)', () => {
    const dots = trackDots(full, 'pairs')
    expect(dots.map(p => [p.src.imageUid, p.src.ids, p.t, p.x, p.y, p.flagged]))
      .toEqual([['B', [4, 6], 7, 60, 91, false], ['A', [3, 5], 0, 5, 89, true]])
  })
  it('a step names its track and the frame it arrives in', () => {
    const last = trackDots(full, 'steps').at(-1)!
    expect([last.src, last.t, last.x, last.y]).toEqual([{ imageUid: 'A', valueName: 'T', pop: '', ids: [3] }, 1, 8, 20])
    expect(last.title).toContain('20.0 µm, 8.0× its median step')
  })
  it('the jumps of the picked tracks: flagged steps only, of that movie and those tracks', () => {
    const d = resp(group({ steps: { ...g1.steps!, source: [0, 0, 1, 0], track: [3, 3, 3, 9], t: [1, 2, 5, 6], step: [20, 1, 21, 22],
                                    ratio: [8, 1, 8, 8], flagged: [true, false, true, true] } }))
    expect(trackJumps(d, { imageUid: 'A', valueName: 'T', ids: [3, 4] })).toEqual([[3, 1, 20]])
    expect(trackJumps(d, { imageUid: 'B', valueName: 'T', ids: [3, 4] })).toEqual([[3, 5, 21]])
    expect(trackJumps(d, { imageUid: 'A', valueName: 'U', ids: [3] })).toEqual([])
  })
  it('a jump in two groups is one jump', () => {
    expect(trackJumps(resp(group({ key: 'a' }), group({ key: 'b' })), { imageUid: 'A', valueName: 'T', ids: [3] })).toEqual([[3, 1, 20]])
  })
  it('no dots in a mode of curves', () => {
    expect(trackDots(full, 'msd')).toEqual([])
    expect(trackDots(null, 'steps')).toEqual([])
  })
  it('the limits: one for the ratio, one per movie that has one, its µm named when it is the only one', () => {
    expect(stepLimits(full)).toEqual([{ g: 'g1', x: 4, label: '4×' }, { g: 'g1', y: 6.25, label: '6.3 µm' }])
    const two = resp(group({ steps: { ...g1.steps!, cutoffs: [6, 9] } }))
    expect(stepLimits(two).map(l => l.label)).toEqual(['4×', '', ''])
  })
  it('says how many steps are not drawn', () => {
    expect(stepNote(full)).toBe('3 of 9,000 steps')
    expect(stepNote(resp(group({ steps: { ...g1.steps!, total: 3 } })))).toBe('')
  })
})

describe('pairCapNote', () => {
  it('says what the cap dropped', () => {
    expect(pairCapNote(full)).toMatch(/2 of 69,751 pairs/)
  })

  it('sums across groups — the cap is per group, the omission is one statement', () => {
    expect(pairCapNote(resp(group({ key: 'a' }), group({ key: 'b' })))).toMatch(/4 of 139,502 pairs/)
  })

  it('is empty when everything is shown', () => {
    const all = resp(group({ pairs: { ...g1.pairs!, shown: 2, total: 2 } }))
    expect(pairCapNote(all)).toBe('')
    expect(pairCapNote(null)).toBe('')
  })
})

describe('diagnosticsCsvRows', () => {
  it('exports the curve for a curve mode', () => {
    const rows = diagnosticsCsvRows('msd', full)
    expect(rows).toHaveLength(3)
    expect(rows[0]).toMatchObject({ lag: 1, value: 7.4, n: 10 })
  })

  it('exports the cloud for a scatter mode', () => {
    expect(diagnosticsCsvRows('pairs', full)).toEqual([
      { image: 'A', segmentation: 'T', population: '', track: 3, other_track: 5, frame: 0, distance: 5, angle: 89, flagged: true },
      { image: 'B', segmentation: 'T', population: '', track: 4, other_track: 6, frame: 7, distance: 60, angle: 91, flagged: false },
    ])
    expect(diagnosticsCsvRows('steps', full)[2]).toEqual(
      { image: 'B', segmentation: 'T', population: '', track: 4, frame: 9, step: 2, times_median: 0.5, flagged: false })
    expect(diagnosticsCsvRows('plane', full)[0]).toEqual({ distance: 1, angle: 30 })
  })

  // a single-group export keeps the old shape; a cohort export is useless without the arm it came from
  it('adds a group column only when there is more than one group', () => {
    expect(Object.keys(diagnosticsCsvRows('msd', full)[0])).not.toContain('group')
    const rows = diagnosticsCsvRows('msd', resp(group({ key: 'a', label: 'WT' }),
                                                group({ key: 'b', label: 'MerTK' })))
    expect(rows[0]).toMatchObject({ group: 'WT' })
    expect(rows[rows.length - 1]).toMatchObject({ group: 'MerTK' })
  })

  it('is empty with no data', () => {
    expect(diagnosticsCsvRows('msd', null)).toEqual([])
  })
})

// resolveTrackValueName is now a re-export of `utils/valueName.ts:resolveValueName`; the tests for
// its priority live in `utils/valueName.test.ts` and cover the same shape (both when eligibility
// filters and when it collapses to the FlowMetrics-style all-eligible case).

describe('Fürth, track length and alignment', () => {
  const extra = group({
    furth: { M: 0.5, P: 3, sigma: 0.4, ok: true, nDims: 2 },
    durationBias: { speed: [3, 2, 1], duration: [1, 2, 3], rho: -1, n: 3, biased: false },
    order: { t: [0, 1], phi: [0.2, 0.9], n: [12, 10], chance: [0.26, 0.28] },
    summary: { msdSlope: 1.1, motionKind: 'random walk', persistenceLag: 2, nDuplicatePairs: 0,
               furthM: 0.5, furthP: 3, furthSigma: 0.4, durationRho: -1, orderMean: 0.5 },
  })

  it('offers the two new modes only when their data came back', () => {
    expect(availableModes(resp(extra))).toEqual(['msd', 'acor', 'plane', 'pairs', 'steps', 'length', 'order'])
    expect(availableModes(full)).not.toContain('length')
  })

  it('evaluates the SERVER Fürth parameters at the MSD lags — no re-fit', () => {
    const rows = furthFitRows(resp(extra))
    expect(rows.map(r => r.lag)).toEqual([1, 2, 3])
    const τ = 2, want = 2 * 2 * 0.5 * (τ - 3 * (1 - Math.exp(-τ / 3))) + 2 * 2 * 0.4 ** 2
    expect(rows[1].value).toBeCloseTo(want, 10)
    expect(furthFitRows(resp(group({ furth: { M: null, P: null, sigma: null, ok: false, nDims: 2 } })))).toEqual([])
  })

  it('names the Fürth reading in the header only when the fit succeeded', () => {
    expect(diagnosticsSummary(extra)).toContain('Fürth P 3.0 f, noise 0.40 µm')
    expect(diagnosticsSummary(g1)).not.toContain('Fürth')
  })

  it('a P outside the fitted lags reads as a bound, never as the edge value', () => {
    const below = group({ furth: { M: 0.5, P: 0.001, sigma: 0.4, ok: true, nDims: 2, pBound: 'below' },
                          summary: { ...extra.summary!, furthP: null } })
    expect(diagnosticsSummary(below)).toContain('Fürth P <1 f, noise 0.40 µm')
    expect(furthFitRows(resp(below))).toHaveLength(3)          // M and σ still fit: the curve is drawn
    const above = group({ furth: { M: 20, P: 34, sigma: 1.2, ok: false, nDims: 2, pBound: 'above' },
                          summary: { ...extra.summary!, furthM: null, furthP: null, furthSigma: 1.2 } })
    expect(diagnosticsSummary(above)).toContain('Fürth P >3 f, noise 1.20 µm')
    expect(diagnosticsSummary(above)).not.toContain('34')
    expect(furthFitRows(resp(above))).toEqual([])
  })

  it('rows and CSV carry the per-track and per-frame points', () => {
    expect(lengthRows(resp(extra))).toHaveLength(3)
    expect(orderRows(resp(extra))[1]).toMatchObject({ t: 1, phi: 0.9, n: 10, chance: 0.28 })
    expect(diagnosticsCsvRows('length', resp(extra))[0]).toEqual({ duration: 1, speed: 3 })
    expect(diagnosticsCsvRows('order', resp(extra))[0]).toEqual({ frame: 0, phi: 0.2, n: 12, chance: 0.26 })
    // an older server sent no chance level: the row says so rather than drawing a line at 0
    const bare = group({ order: { t: [0], phi: [0.5], n: [3] } })
    expect(orderRows(resp(bare))[0].chance).toBeNull()
  })

  it('every new mode has a label, a hint and axis labels', () => {
    for (const m of ['length', 'order'] as DiagMode[]) {
      expect(DIAG_LABEL[m]).toBeTruthy()
      expect(modeHint(m)).toBeTruthy()
      expect(axisLabels(m)).toHaveLength(2)
    }
  })
})

// ── Headings (per movie; radiatR rose + critical ring) ──────────────────────────────────────────────

const movie = (over: Partial<HeadingMovie> = {}): HeadingMovie => ({
  uid: 'CKexSV', pop: '', label: 'CKexSV', theta: [0, 0.1, Math.PI, Math.PI + 0.1], n: 4,
  R: 0.05, mu: 0.05, p: 0.99, axialR: 0.12, axialAxis: 0.05, axialP: 0.0001, critR: 0.08,
  weights: { uniform: 0.01, unimodal: 0.016, axial: 0.974 },
  ...over,
})
const withHeadings = (key: string, label: string, movies: HeadingMovie[]) =>
  group({ key, label, headings: { movies, alpha: 0.05, minSteps: 3 } })

describe('heading mode', () => {
  it('is offered only when a movie has statistics', () => {
    expect(availableModes(resp(withHeadings('g1', '', [movie()])))).toContain('heading')
    // not assessed (fewer than the server's minTracks): R̄ is null and the movie is not drawn
    expect(availableModes(resp(withHeadings('g1', '', [movie({ n: 5, R: null })])))).not.toContain('heading')
    expect(availableModes(full)).not.toContain('heading')
    expect(DIAG_LABEL.heading).toBe('Heading')
    expect(axisLabels('heading')).toEqual(['', ''])
    expect(modeHint('heading')).toMatch(/ring/)
  })

  it('draws one cell per MOVIE — a pooled group splits, and names its group only in a cohort', () => {
    const one = resp(withHeadings('g1', '', [movie(), movie({ uid: 'TKufLV', label: 'TKufLV' })]))
    expect(headingCells(one).map(c => c.title)).toEqual(['CKexSV', 'TKufLV'])
    const two = resp(withHeadings('a', 'WT', [movie()]), withHeadings('b', 'KO', [movie({ label: 'X' })]))
    expect(headingCells(two).map(c => c.title)).toEqual(['WT · CKexSV', 'KO · X'])
    expect(new Set(headingCells(two).map(c => c.key)).size).toBe(2)
  })

  it('reads out the two p-values and the preferred model', () => {
    const m = movie()
    expect(bestHeadingModel(m)).toEqual({ model: 'axial', weight: 0.974 })
    expect(headingLine(m)).toBe('4 tracks · one-way p 0.990 · two-way p <0.001 · best two-way (0.97)')
    expect(bestHeadingModel(movie({ weights: { uniform: null, unimodal: null, axial: null } }))).toBeNull()
    expect(headingLine(movie({ p: null }))).toContain('one-way p —')
    expect(headingSummary(resp(withHeadings('g1', '', [movie()])))).toBe(headingLine(movie()))
    expect(headingSummary(resp(withHeadings('g1', '', [movie(), movie({ label: 'B' })]))))
      .toMatch(/^CKexSV: .* · B: /)
  })

  it('rose wedges are AREA-true: radius √(count / max)', () => {
    // 4 tracks in bin 0, 1 in bin 9 (half way round): radii 1 and √(1/4) = 0.5
    const theta = [0.01, 0.02, 0.03, 0.04, Math.PI + 0.01]
    const w = roseWedges(theta, 18, 2)
    const radius = (k: number) => Math.max(...w.filter(p => p.k === k).map(p => Math.hypot(p.x, p.y)))
    expect(radius(0)).toBeCloseTo(1)
    expect(radius(9)).toBeCloseTo(0.5)
    expect(new Set(w.map(p => p.k))).toEqual(new Set([0, 9]))   // empty bins draw nothing
    // negative angles wrap: −0.01 is the last bin, not a crash
    expect(new Set(roseWedges([-0.01], 18, 2).map(p => p.k))).toEqual(new Set([17]))
    expect(roseWedges([], 18)).toEqual([])
  })

  it('overlay: arrow, axis and ring share one zoomed scale, so past-the-ring survives the zoom', () => {
    const m = movie({ R: 0.05, mu: Math.PI / 2, axialR: 0.12, axialAxis: 0, critR: 0.08 })
    const o = headingOverlay(m)
    expect(o.scale).toBeCloseTo(0.8 / 0.12)
    const ringR = Math.hypot(o.ring[0].x, o.ring[0].y)
    expect(ringR).toBeCloseTo(0.08 * o.scale)
    // axis (two-way) is a line through the centre, longer than the ring; arrow (one-way) shorter
    expect(o.axis!.x2).toBeCloseTo(0.8)
    expect(o.axis!.x1).toBeCloseTo(-0.8)
    expect(Math.hypot(o.arrow!.x2, o.arrow!.y2)).toBeLessThan(ringR)
    expect(o.arrow!.x2).toBeCloseTo(0)
    expect(o.arrow!.y2).toBeGreaterThan(0)                    // π/2 = up
    const none = headingOverlay(movie({ R: null, mu: null, axialR: null, axialAxis: null, critR: null }))
    expect(none.arrow).toBeNull(); expect(none.axis).toBeNull(); expect(none.ring).toEqual([])
  })

  it('CSV: one row per track heading in degrees, a movie column only when there are several', () => {
    const one = resp(withHeadings('g1', '', [movie({ theta: [-Math.PI / 2, Math.PI] })]))
    expect(diagnosticsCsvRows('heading', one)).toEqual([{ heading_deg: 270 }, { heading_deg: 180 }])
    const two = resp(withHeadings('g1', '', [movie({ theta: [0] }), movie({ label: 'B', theta: [0] })]))
    expect(diagnosticsCsvRows('heading', two)).toEqual([{ movie: 'CKexSV', heading_deg: 0 },
                                                        { movie: 'B', heading_deg: 0 }])
  })
})
