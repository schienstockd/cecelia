// Pure helpers for the track-diagnostics panel (celltrackR QC battery — see docs/TRACKING.md).
//
// The response is a COHORT: one entry per (images × population) group, each carrying what the
// single-image response used to carry at its top level (`plots/trackGroups.ts` owns what a group is and
// how it was asked for). Every function here therefore reads across groups — a mode is offered if ANY
// group has data for it, the summary line names each group, and the CSV carries a `group` column. The
// alternative was a second set of "…ForGroup" helpers beside the old ones, which is how a panel ends up
// showing one arm of a two-arm comparison.
//
// The VERDICTS are not here. Whether an image drifts, whether its motion is confined, whether the
// volume edge is pulling the tracking — all of that arrives from `GET /api/tracking/diagnostics` as
// findings, computed by the same package roll-up the tracking task banks as QC. Re-deriving any of it
// from the curves in TypeScript would create a second threshold that quietly disagrees with the one in
// the QC doc. What lives here is presentation: which modes have data, the fitted line to draw over the
// MSD points, and the axis/labelling arithmetic.

import type { TrackJump } from '../utils/viewerOverlays'
import type { StalePops } from './types'
import type { TrackGroupMeta } from './trackGroups'
import type { BrushSource } from '../utils/brushSelection'

export interface DiagCurve { lag: number[]; value: (number | null)[]; sem: (number | null)[]; n: number[] }
export interface DiagCloud { distance: number[]; angle: number[] }

export interface DiagFinding { code: string; level: string; short: string; long: string; detail?: string }

/** The movies of a group: what a dot's `source` (from 0) points into. */
export interface DiagSource { imageUid: string; valueName: string; pop: string }

/** The dots of the step plot. `flagged`: the viewer's *Next* stops there; `cutoffs`: µm, one per source. */
export interface DiagSteps {
  source: number[]; track: number[]; t: number[]; step: number[]; ratio: number[]; flagged: boolean[]
  shown: number; total: number; factor: number; cutoffs: (number | null)[]
}

/** One (images × population) group's battery — the whole of the old single-image response. */
export interface DiagGroup extends TrackGroupMeta {
  nTracks?: number
  msd?: DiagCurve
  acor?: DiagCurve
  plane?: DiagCloud & { expected: number; angleNear: number | null; angleFar: number | null; suspect: boolean }
  sources?: DiagSource[]
  steps?: DiagSteps
  pairs?: { angle: number[]; distance: number[]; shown: number; total: number
            // who each dot is, `t` the frame to look at, `flagged`: *Next* calls them one cell tracked twice
            // mean angle along the distance, over every pair (the dots are a sample)
            trend: DiagCloud
            source: number[]; track: number[]; other: number[]; t: number[]; flagged: boolean[]
            meanAngleFar: number | null; drifting: boolean
            // the pair scan is O(tracks²) and is skipped above `maxTracks` — see PAIR_SCAN_MAX_TRACKS
            skipped?: boolean; maxTracks?: number }
  drift?: { p: number | null; n: number; meanStep: number[]; drifting: boolean
            stepSpacing: number; alpha: number }
  /** Fürth fit to the MSD — M µm²/frame, P frames, σ µm (localisation noise). Server-fitted.
   *  `pBound`: P outside the fitted lags — 'below' one frame (unresolved; M, σ still fitted) or
   *  'above' the longest lag (ballistic; ok = false). */
  furth?: { M: number | null; P: number | null; sigma: number | null; ok: boolean; nDims: number
            pBound?: 'below' | 'above' | null }
  /** per-track speed (µm/frame) vs duration (frames) — the track-length bias check */
  durationBias?: { speed: number[]; duration: number[]; rho: number | null; n: number; biased: boolean }
  /** order index φ per frame, with the steps it was computed over and the φ random directions reach */
  order?: { t: number[]; phi: number[]; n: number[]; chance?: number[] }
  /** per-track net headings, one entry per MOVIE (never pooled — a bearing means nothing across images) */
  headings?: { movies: HeadingMovie[]; alpha: number; minSteps: number; minTracks?: number }
  summary?: { msdSlope: number | null; motionKind: string
              persistenceLag: number | null; nDuplicatePairs: number | null
              furthM?: number | null; furthP?: number | null; furthSigma?: number | null
              durationRho?: number | null; orderMean?: number | null; orderChance?: number | null }
  findings?: DiagFinding[]
}

/**
 * One movie's headings (`app/src/tracking/track_headings.jl`): radians, 0 = right, π/2 = up on screen.
 * Every statistic is the server's — the Rayleigh p, the axial one on doubled angles, the AICc weights of
 * radiatR's uniform / one-way / two-way models, and `critR`, the R̄ either test needs for p = α.
 */
export interface HeadingMovie {
  uid: string; pop: string; label: string
  theta: number[]; n: number
  R: number | null; mu: number | null; p: number | null
  axialR: number | null; axialAxis: number | null; axialP: number | null
  critR: number | null
  weights: { uniform: number | null; unimodal: number | null; axial: number | null }
}

export interface DiagnosticsResponse {
  valueName: string
  tracked: boolean
  /** groups the server capped away — said out loud, never silently */
  dropped?: number
  groups: DiagGroup[]
  /** drawn cluster populations picked before a re-run (track_cohort.jl `track_groups_stale_pops`) */
  stalePops?: StalePops
}

/** The groups worth drawing (tracked, in server order). */
export const diagGroups = (d: DiagnosticsResponse | null): DiagGroup[] =>
  (d?.groups ?? []).filter(g => g.tracked !== false)

export type DiagMode = 'msd' | 'acor' | 'plane' | 'pairs' | 'steps' | 'length' | 'order' | 'heading'

export const DIAG_LABEL: Record<DiagMode, string> = {
  msd: 'Displacement',
  acor: 'Persistence',
  plane: 'Volume edge',
  pairs: 'Track pairs',
  steps: 'Step size',
  length: 'Track length',
  order: 'Alignment',
  heading: 'Heading',
}

/**
 * Which modes this image actually has data for.
 *
 * `plane` is 3D-only (the plane angle is defined only in 3D), and a 2D timelapse is the common case —
 * so the mode is ABSENT rather than an empty box with an explanation in it.
 */
export function availableModes(d: DiagnosticsResponse | null): DiagMode[] {
  const gs = diagGroups(d)
  if (!d?.tracked || !gs.length) return []
  const out: DiagMode[] = []
  const any = (f: (g: DiagGroup) => boolean) => gs.some(f)
  if (any(g => !!g.msd?.lag.length)) out.push('msd')
  if (any(g => !!g.acor?.lag.length)) out.push('acor')
  // ANY group, not every: a 2D movie pooled with a 3D one has no volume-edge profile, and hiding the
  // mode for the whole plot would hide the one arm that can answer the question
  if (any(g => !!g.plane?.angle.length)) out.push('plane')
  // a skipped scan has no cloud AND no verdict — offering the mode would show an empty box that
  // reads as "no pairs are suspicious"
  if (any(g => !!g.pairs?.angle.length && !g.pairs.skipped)) out.push('pairs')
  if (any(g => !!g.steps?.step.length)) out.push('steps')
  if (any(g => (g.durationBias?.speed.length ?? 0) > 2)) out.push('length')
  if (any(g => !!g.order?.t.length)) out.push('order')
  if (headingCells(d).length) out.push('heading')
  return out
}

/** The mode to show: the persisted one if it still has data, else the first that does. */
export function resolveMode(d: DiagnosticsResponse | null, wanted?: string): DiagMode | null {
  const have = availableModes(d)
  if (!have.length) return null
  return have.includes(wanted as DiagMode) ? (wanted as DiagMode) : have[0]
}

/** Points with a null value dropped — a "not assessed" lag must not be drawn as zero. */
export function curvePoints(c: DiagCurve | undefined): { lag: number; value: number; sem: number | null; n: number }[] {
  if (!c) return []
  const out: { lag: number; value: number; sem: number | null; n: number }[] = []
  for (let i = 0; i < c.lag.length; i++) {
    const v = c.value[i]
    if (v === null || v === undefined || !Number.isFinite(v)) continue
    const s = c.sem[i]
    out.push({ lag: c.lag[i], value: v, sem: s === null || s === undefined || !Number.isFinite(s) ? null : s, n: c.n[i] })
  }
  return out
}

/**
 * The power law `msd = a · lag^slope` as two endpoints, for drawing the fit the slope came from.
 *
 * The SLOPE is the server's (one least-squares fit, shared with the QC finding); only the intercept is
 * solved here, so the line cannot imply a different exponent from the number printed beside it.
 * Null when there is nothing to fit or the slope is unavailable.
 */
export function msdFitLine(
  points: { lag: number; value: number }[], slope: number | null | undefined,
): { lag: number; value: number }[] | null {
  if (slope === null || slope === undefined || !Number.isFinite(slope)) return null
  const usable = points.filter(p => p.lag > 0 && p.value > 0)
  if (usable.length < 2) return null
  const meanLogX = usable.reduce((s, p) => s + Math.log(p.lag), 0) / usable.length
  const meanLogY = usable.reduce((s, p) => s + Math.log(p.value), 0) / usable.length
  const logA = meanLogY - slope * meanLogX
  const lags = usable.map(p => p.lag)
  const lo = Math.min(...lags), hi = Math.max(...lags)
  return [lo, hi].map(lag => ({ lag, value: Math.exp(logA + slope * Math.log(lag)) }))
}

/**
 * The one-line reading of a mode — what the picture is for, in the terms of the check.
 *
 * Deliberately about the SHAPE and not the numbers: the numbers are on the axes and in the findings.
 */
export function modeHint(mode: DiagMode): string {
  switch (mode) {
    case 'msd':   return 'Slope 1 = random walk, 2 = directed, below 1 = confined'
    case 'acor':  return 'How long a cell keeps its direction — flat at 0 means none'
    case 'plane': return 'Angles dipping only near the edge = tracking artefact'
    case 'pairs': return 'Far-apart pairs should average 90° — lower means the field moves together'
    case 'steps': return 'Red = past both lines: the track probably jumps to another cell'
    case 'length': return 'A trend means speed partly measures track length'
    case 'order':  return 'Above the dashed line = cells share a direction; on it = chance'
    case 'heading': return 'Arrow (one way) or axis (two ways) past the ring = a preferred direction'
  }
}

/**
 * The reference line a mode is read against, or null.
 *
 * Every one of these is a published expectation, not a house threshold: 1/e for a decorrelation time,
 * 32.7° for unbiased 3D motion (Beltman 2009), 90° for two unrelated cells.
 */
export function referenceLine(mode: DiagMode, d: DiagnosticsResponse | null): { value: number; label: string } | null {
  switch (mode) {
    case 'acor':  return { value: Math.exp(-1), label: '1/e' }
    case 'plane': return { value: diagGroups(d).find(g => g.plane)?.plane?.expected ?? 32.7,
                           label: '32.7° unbiased' }
    case 'pairs': return { value: 90, label: '90° unrelated' }
    default:      return null
  }
}

/** Axis labels per mode — `[x, y]`. Lags are in FRAMES; nothing here invents a time unit. */
export function axisLabels(mode: DiagMode): [string, string] {
  switch (mode) {
    case 'msd':   return ['lag (frames)', 'MSD (µm²)']
    case 'acor':  return ['lag (frames)', 'autocorrelation']
    case 'plane': return ['distance to edge (µm)', 'step angle (°)']
    case 'pairs': return ['distance between tracks (µm)', 'angle between paths (°)']
    case 'steps': return ['step ÷ the track’s median step', 'step (µm)']
    case 'length': return ['track duration (frames)', 'mean speed (µm/frame)']
    case 'order':  return ['frame', 'order index φ']
    case 'heading': return ['', '']
  }
}

const fin = (v: number | null | undefined): boolean => v !== null && v !== undefined && Number.isFinite(v)

/**
 * The header line: the scalars worth reading before any curve, in words.
 *
 * Empty string when nothing has been computed, so the caller renders no header rather than a row of
 * "—" placeholders.
 */
export function diagnosticsSummary(g: DiagGroup | null): string {
  if (!g || !g.summary) return ''
  const bits: string[] = [`${g.nTracks ?? 0} tracks`]
  const s = g.summary
  if (s.msdSlope !== null && s.msdSlope !== undefined && Number.isFinite(s.msdSlope))
    bits.push(`${s.motionKind} (slope ${s.msdSlope.toFixed(2)})`)
  if (s.persistenceLag !== null && s.persistenceLag !== undefined && Number.isFinite(s.persistenceLag))
    bits.push(`persistence ${s.persistenceLag.toFixed(1)} frames`)
  // a P outside the fitted lags is a bound, not a number — say which side, never print the edge value
  const noise = fin(s.furthSigma) ? `, noise ${s.furthSigma!.toFixed(2)} µm` : ''
  if (g.furth?.pBound === 'below') bits.push(`Fürth P <1 f${noise}`)
  else if (g.furth?.pBound === 'above') bits.push(`Fürth P >${Math.max(0, ...curvePoints(g.msd).map(p => p.lag))} f${noise}`)
  else if (g.furth?.ok && fin(s.furthP) && fin(s.furthSigma))
    bits.push(`Fürth P ${s.furthP!.toFixed(1)} f${noise}`)
  // A drift p-value is only meaningful with the spacing it was computed at — celltrackR's whole point
  // about this test — so the two are never shown apart.
  if (g.drift && g.drift.p !== null && Number.isFinite(g.drift.p))
    bits.push(`drift p ${g.drift.p < 0.001 ? '<0.001' : g.drift.p.toFixed(3)} @${g.drift.stepSpacing}f`)
  return bits.join(' · ')
}

/**
 * The header line for a COHORT: each group's reading, named.
 *
 * One line rather than a stack of them, because the comparison IS the readout — "WT: random walk (1.02)
 * · MerTK: confined (0.71)" is the sentence the plot exists to support. A single group keeps the bare
 * reading (no label to repeat).
 */
export function cohortSummary(d: DiagnosticsResponse | null): string {
  const gs = diagGroups(d)
  if (!gs.length) return ''
  if (gs.length === 1) return diagnosticsSummary(gs[0])
  return gs.map(g => {
    const line = diagnosticsSummary(g)
    return g.label ? `${g.label}: ${line}` : line
  }).filter(Boolean).join(' · ')
}

/** Every group's findings, each carrying which group raised it (a cohort's arms fail differently). */
export function cohortFindings(d: DiagnosticsResponse | null): (DiagFinding & { group: string })[] {
  return diagGroups(d).flatMap(g => (g.findings ?? []).map(f => ({ ...f, group: g.label })))
}

/** Curve rows for a mode, tagged by group — one array, one mark, `g` as the colour/facet channel. */
export function diagCurveRows(
  d: DiagnosticsResponse | null, mode: DiagMode,
): { lag: number; value: number; sem: number | null; n: number; g: string; label: string }[] {
  if (mode !== 'msd' && mode !== 'acor') return []
  return diagGroups(d).flatMap(g =>
    curvePoints(mode === 'msd' ? g.msd : g.acor).map(p => ({ ...p, g: g.key, label: g.label })))
}

/** The volume-edge dots, or the line through the pair cloud, tagged by group. Same contract as `diagCurveRows`. */
export function diagCloudRows(
  d: DiagnosticsResponse | null, mode: DiagMode,
): { distance: number; angle: number; g: string; label: string }[] {
  if (mode !== 'plane' && mode !== 'pairs') return []
  return diagGroups(d).flatMap(g => {
    const c = mode === 'plane' ? g.plane : g.pairs?.trend
    const dist = c?.distance ?? []
    const ang = c?.angle ?? []
    return dist.map((distance, i) => ({ distance, angle: ang[i], g: g.key, label: g.label }))
  })
}

/** A dot that can be opened in the viewer: `x`/`y` as drawn, `src.ids` the track, or the two of a pair. */
export interface TrackDot { x: number; y: number; g: string; src: BrushSource; t: number; flagged: boolean; title: string }

/** The dots of *Track pairs* or *Step size*, the flagged ones last so they lie on top. */
export function trackDots(d: DiagnosticsResponse | null, mode: DiagMode | null): TrackDot[] {
  if (mode !== 'pairs' && mode !== 'steps') return []
  const out = diagGroups(d).flatMap(g => {
    const p = g.pairs, s = g.steps
    const c = mode === 'pairs'
      ? p && { ...p, x: p.distance, y: p.angle, ids: (i: number) => [p.track[i], p.other[i]],
               line: (i: number) => `Tracks ${p.track[i]} and ${p.other[i]}\n${p.distance[i].toFixed(1)} µm apart, ${Math.round(p.angle[i])}°` +
                                    (p.flagged[i] ? '\nProbably one cell tracked twice' : '') }
      : s && { ...s, x: s.ratio, y: s.step, ids: (i: number) => [s.track[i]],
               line: (i: number) => `Track ${s.track[i]}\n${s.step[i].toFixed(1)} µm, ${s.ratio[i].toFixed(1)}× its median step` +
                                    (s.flagged[i] ? '\nProbably jumps to another cell' : '') }
    if (!c) return []
    return c.x.flatMap((x, i): TrackDot[] => {
      const src = g.sources?.[c.source[i]]
      if (!src || !fin(x) || !fin(c.y[i])) return []
      return [{ x, y: c.y[i], g: g.key, src: { ...src, ids: c.ids(i) }, t: c.t[i], flagged: c.flagged[i],
                title: `${c.line(i)}\nFrame ${c.t[i]}` }]
    })
  })
  return [...out.filter(p => !p.flagged), ...out.filter(p => p.flagged)]
}

/** The steps of these tracks that *Next* flags, red in the viewer, whichever mode the tracks were picked in. */
export function trackJumps(d: DiagnosticsResponse | null, src: Omit<BrushSource, 'pop'>): TrackJump[] {
  const ids = new Set(src.ids), at = new Map<string, TrackJump>()
  for (const p of trackDots(d, 'steps')) {
    const [track] = p.src.ids
    if (p.flagged && p.src.imageUid === src.imageUid && p.src.valueName === src.valueName && ids.has(track))
      at.set(`${track}:${p.t}`, [track, p.t, p.y])
  }
  return [...at.values()]
}

/** The two limits a flagged step is past: `x` times the track's own median, `y` µm for each movie. Named where a
 *  group has one movie; several get a line each and no number. */
export function stepLimits(d: DiagnosticsResponse | null): { g: string; x?: number; y?: number; label: string }[] {
  return diagGroups(d).flatMap(g => {
    if (!g.steps) return []
    const ys = g.steps.cutoffs.filter((c): c is number => fin(c))
    return [{ g: g.key, x: g.steps.factor, label: `${g.steps.factor}×` },
            ...ys.map(y => ({ g: g.key, y, label: ys.length === 1 ? `${y.toFixed(1)} µm` : '' }))]
  })
}

/** The MSD fit line per group, from each group's OWN slope (the server's, never re-fitted here). */
export function diagFitRows(
  d: DiagnosticsResponse | null,
): { lag: number; value: number; g: string }[] {
  return diagGroups(d).flatMap(g => {
    const fit = msdFitLine(curvePoints(g.msd), g.summary?.msdSlope)
    return (fit ?? []).map(p => ({ ...p, g: g.key }))
  })
}

/**
 * The Fürth curve per group, evaluated at the group's own MSD lags from the SERVER's M, P, σ — never
 * re-fitted here, same rule as `diagFitRows`. Empty when the fit failed.
 */
export function furthFitRows(
  d: DiagnosticsResponse | null,
): { lag: number; value: number; g: string }[] {
  return diagGroups(d).flatMap(g => {
    const f = g.furth
    if (!f?.ok || !fin(f.M) || !fin(f.P) || !fin(f.sigma)) return []
    const M = f.M!, P = f.P!, s = f.sigma!, nDims = f.nDims
    return curvePoints(g.msd).map(p => ({
      lag: p.lag,
      value: 2 * nDims * M * (p.lag - P * (1 - Math.exp(-p.lag / P))) + 2 * nDims * s * s,
      g: g.key,
    }))
  })
}

/** Per-track speed-vs-duration points, tagged by group. */
export function lengthRows(
  d: DiagnosticsResponse | null,
): { duration: number; speed: number; g: string; label: string }[] {
  return diagGroups(d).flatMap(g => {
    const b = g.durationBias
    return (b?.duration ?? []).map((duration, i) => ({ duration, speed: b!.speed[i], g: g.key, label: g.label }))
  })
}

/** Order index per frame, tagged by group, with the frame's chance level (null when the server sent none). */
export function orderRows(
  d: DiagnosticsResponse | null,
): { t: number; phi: number; n: number; chance: number | null; g: string; label: string }[] {
  return diagGroups(d).flatMap(g =>
    (g.order?.t ?? []).map((t, i) => ({ t, phi: g.order!.phi[i], n: g.order!.n[i],
                                        chance: g.order!.chance?.[i] ?? null, g: g.key, label: g.label })))
}

// ── Headings (radiatR's rose + critical ring, per movie) ─────────────────────────────────────────────

/** One heading cell: a movie, named by its group when there is more than one group. */
export interface HeadingCell { key: string; title: string; movie: HeadingMovie }

/**
 * The movies to draw, one cell each, across every group. A heading cell is a MOVIE, not a group: the
 * server never pools bearings across images, so a pooled group contributes one cell per image.
 * A movie the server did not assess (fewer than its `minTracks` headings: R̄ is null) is left out.
 */
export function headingCells(d: DiagnosticsResponse | null): HeadingCell[] {
  const gs = diagGroups(d)
  return gs.flatMap(g => (g.headings?.movies ?? [])
    .filter(m => fin(m.R))
    .map(m => ({ key: `${g.key}#${m.label}`, movie: m,
                 title: g.label && gs.length > 1 ? `${g.label} · ${m.label}` : m.label })))
}

/** radiatR's three models, in the words the panel uses. */
export const HEADING_MODEL_LABEL = { uniform: 'none', unimodal: 'one-way', axial: 'two-way' } as const

/** The model with the largest Akaike weight, or null when none was assessed. */
export function bestHeadingModel(m: HeadingMovie): { model: keyof typeof HEADING_MODEL_LABEL; weight: number } | null {
  let best: { model: keyof typeof HEADING_MODEL_LABEL; weight: number } | null = null
  for (const k of ['uniform', 'unimodal', 'axial'] as const) {
    const w = m.weights[k]
    if (fin(w) && (!best || w! > best.weight)) best = { model: k, weight: w! }
  }
  return best
}

const fmtP = (p: number | null): string => (!fin(p) ? '—' : p! < 0.001 ? '<0.001' : p!.toFixed(3))

/** One movie's reading in words: tracks, the two p-values, and which model the data prefer. */
export function headingLine(m: HeadingMovie): string {
  const best = bestHeadingModel(m)
  const bits = [`${m.n} tracks`, `one-way p ${fmtP(m.p)}`, `two-way p ${fmtP(m.axialP)}`]
  if (best) bits.push(`best ${HEADING_MODEL_LABEL[best.model]} (${best.weight.toFixed(2)})`)
  return bits.join(' · ')
}

/** The header line in heading mode: each movie, named when there is more than one. */
export function headingSummary(d: DiagnosticsResponse | null): string {
  const cells = headingCells(d)
  if (cells.length === 1) return headingLine(cells[0].movie)
  return cells.map(c => `${c.title}: ${headingLine(c.movie)}`).join(' · ')
}

/**
 * The rose as closed wedge outlines on the unit disk, `bins` equal sectors from 0.
 *
 * AREA-TRUE: a wedge's radius is √(count / max count), so its area — what the eye reads — is
 * proportional to its count. radiatR's `add_angle_rose` scales the RADIUS with the count, which makes a
 * bin with twice the tracks look four times as big. Empty bins draw nothing.
 */
export function roseWedges(theta: number[], bins = 18, arcPts = 6): { x: number; y: number; k: number }[] {
  const w = (2 * Math.PI) / bins
  const counts = new Array<number>(bins).fill(0)
  for (const t of theta) {
    if (!Number.isFinite(t)) continue
    const a = ((t % (2 * Math.PI)) + 2 * Math.PI) % (2 * Math.PI)
    counts[Math.min(bins - 1, Math.floor(a / w))]++
  }
  const max = Math.max(0, ...counts)
  const out: { x: number; y: number; k: number }[] = []
  if (!max) return out
  counts.forEach((c, k) => {
    if (!c) return
    const r = Math.sqrt(c / max)
    out.push({ x: 0, y: 0, k })
    for (let i = 0; i <= arcPts; i++) {
      const a = k * w + (i / arcPts) * w
      out.push({ x: r * Math.cos(a), y: r * Math.sin(a), k })
    }
  })
  return out
}

/**
 * The statistics drawn over the rose, on ONE radial scale chosen so the largest of R̄, the axial R̄ and
 * the critical ring fills ~80% of the disk.
 *
 * The rose and R̄ are different quantities; drawn on the unit scale (as radiatR does) an R̄ of 0.1 — the
 * size real fields show — is a dot at the centre. Zooming changes nothing about the readout, because
 * the arrow, the axis and the ring share the scale: past the ring is past the ring at any zoom.
 * The axis is a line through the centre (two-way), the arrow a ray (one-way).
 */
export function headingOverlay(m: HeadingMovie): {
  ring: { x: number; y: number }[]
  arrow: { x1: number; y1: number; x2: number; y2: number } | null
  axis: { x1: number; y1: number; x2: number; y2: number } | null
  scale: number
} {
  const top = Math.max(0, ...[m.R, m.axialR, m.critR].filter(fin) as number[])
  const scale = top > 0 ? 0.8 / top : 1
  const ring = fin(m.critR)
    ? Array.from({ length: 73 }, (_, i) => {
        const a = (i / 72) * 2 * Math.PI
        return { x: m.critR! * scale * Math.cos(a), y: m.critR! * scale * Math.sin(a) }
      })
    : []
  const arrow = fin(m.R) && fin(m.mu)
    ? { x1: 0, y1: 0, x2: m.R! * scale * Math.cos(m.mu!), y2: m.R! * scale * Math.sin(m.mu!) }
    : null
  const axis = fin(m.axialR) && fin(m.axialAxis)
    ? (() => {
        const r = m.axialR! * scale
        const c = Math.cos(m.axialAxis!), s = Math.sin(m.axialAxis!)
        return { x1: -r * c, y1: -r * s, x2: r * c, y2: r * s }
      })()
    : null
  return { ring, arrow, axis, scale }
}

/**
 * What the pair cloud is not showing, or empty. Same rule as the track plot: never a silent cap.
 *
 * Two different absences, and conflating them would be the bug: `skipped` means the O(tracks²) scan
 * did not run at all on this image, so the pairs were never compared. A strided cloud
 * merely draws fewer points than it measured.
 */
export function pairCapNote(d: DiagnosticsResponse | null): string {
  const ps = diagGroups(d).map(g => g.pairs).filter(Boolean) as NonNullable<DiagGroup['pairs']>[]
  if (!ps.length) return ''
  const skipped = ps.find(p => p.skipped)
  if (skipped) return `not checked above ${(skipped.maxTracks ?? 0).toLocaleString()} tracks`
  const shown = ps.reduce((a, p) => a + p.shown, 0)
  const total = ps.reduce((a, p) => a + p.total, 0)
  if (total <= shown) return ''
  return `${shown.toLocaleString()} of ${total.toLocaleString()} pairs`
}

/** What the step plot shows and how much of it is red. */
export function stepNote(d: DiagnosticsResponse | null): string {
  const ss = diagGroups(d).flatMap(g => g.steps ? [g.steps] : [])
  const sum = (f: (s: DiagSteps) => number) => ss.reduce((a, s) => a + f(s), 0)
  const shown = sum(s => s.shown), total = sum(s => s.total)
  return total > shown ? `${shown.toLocaleString()} of ${total.toLocaleString()} steps` : ''
}

/** CSV rows for the shown mode — the numbers behind the picture, one row per drawn point. */
export function diagnosticsCsvRows(mode: DiagMode, d: DiagnosticsResponse | null): Record<string, unknown>[] {
  const gs = diagGroups(d)
  if (!gs.length) return []
  // a `group` column only when there IS more than one — a single-group export keeps the old shape
  const tag = (g: DiagGroup) => (gs.length > 1 ? { group: g.label || g.key } : {})
  if (mode === 'length')
    return gs.flatMap(g => (g.durationBias?.duration ?? [])
      .map((duration, i) => ({ ...tag(g), duration, speed: g.durationBias!.speed[i] })))
  if (mode === 'heading') {
    const cells = headingCells(d)
    return cells.flatMap(c => c.movie.theta.map(t => ({
      ...(cells.length > 1 ? { movie: c.title } : {}),
      heading_deg: +((((t * 180) / Math.PI) % 360 + 360) % 360).toFixed(3),
    })))
  }
  if (mode === 'order')
    return gs.flatMap(g => (g.order?.t ?? [])
      .map((t, i) => ({ ...tag(g), frame: t, phi: g.order!.phi[i], n: g.order!.n[i],
                        chance: g.order!.chance?.[i] ?? '' })))
  if (mode === 'msd' || mode === 'acor') {
    return gs.flatMap(g => curvePoints(mode === 'msd' ? g.msd : g.acor)
      .map(p => ({ ...tag(g), lag: p.lag, value: p.value, sem: p.sem ?? '', n: p.n })))
  }
  // a track number alone names a cell only within one image, segmentation and population
  const whose = (g: DiagGroup, source: number) => {
    const s = g.sources?.[source]
    return s && g.sources!.length > 1 ? { image: s.imageUid, segmentation: s.valueName, population: s.pop } : {}
  }
  if (mode === 'pairs')
    return gs.flatMap(g => (g.pairs?.distance ?? []).map((distance, i) => {
      const p = g.pairs!
      return { ...tag(g), ...whose(g, p.source[i]), track: p.track[i], other_track: p.other[i], frame: p.t[i],
               distance, angle: p.angle[i], flagged: p.flagged[i] }
    }))
  if (mode === 'steps')
    return gs.flatMap(g => (g.steps?.step ?? []).map((step, i) => {
      const s = g.steps!
      return { ...tag(g), ...whose(g, s.source[i]), track: s.track[i], frame: s.t[i], step,
               times_median: s.ratio[i], flagged: s.flagged[i] }
    }))
  return gs.flatMap(g => (g.plane?.distance ?? []).map((distance, i) => ({ ...tag(g), distance, angle: g.plane!.angle[i] })))
}

/**
 * Which segmentation a TRACK view should show, given what the image has.
 *
 * Not `'default'`, and not the active one: both are routinely untracked. On the reference image
 * (`zolIMa/1/fXgbTl`) `default` and the active `three` carry no tracks while `memTom` holds 374, so a
 * view defaulting to either reported "nothing to review" for an image with 31 correction candidates.
 * `trackedValueNames` comes from `/api/gating/channels?popType=track`.
 *
 * Order of preference: a persisted choice that is still tracked (so navigating away and back does not
 * re-point the panel), then the active segmentation if it is tracked, then the first tracked one.
 *
 * Track shim over the general helper (`src/utils/valueName.ts`) — the picker this feeds is labelled
 * "tracks", not "segmentation" (the list only ever contains TRACKED label sets), which is why the
 * parameter name reads `tracked` here. The rule is otherwise identical. Motif cards / other panels
 * with a different eligibility filter use `resolveValueName` directly.
 */
export { resolveValueName as resolveTrackValueName } from '../utils/valueName'
