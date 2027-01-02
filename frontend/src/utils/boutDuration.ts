// "Bout duration" (plot spec bout_duration, chartType 'survival'): the pure halves of the panel and the
// renderer — the steps the chart draws, the line under it and the CSV. The server estimates the curves
// (Kaplan-Meier, app/src/plotting/bout_duration.jl); nothing is estimated here.

import type { PlotDataResponse, PlotSeries } from '../plots/types'
import { sig3 } from './tissueExtent'

/** One curve: a series' pooled bouts, or one image's / replicate's. Times in minutes. */
export interface BoutCurve {
  /** '' for the pooled curve, else the image or replicate */
  unit: string
  time: number[]; survival: number[]; atRisk: number[]; events: number[]
  /** durations of bouts whose end was not seen */
  cutAt: number[]
  /** null = the curve never reaches one half */
  median: number | null
  /** the longest any bout was followed; null without bouts */
  followed: number | null
  n: number
}

/** A contact as one bout whoever is touched, or as one per target track touched. */
export type BoutPer = 'contact' | 'partner'
type BoutResponse = Pick<PlotDataResponse, 'series' | 'boutPer' | 'partnerLists'>

export interface BoutStep { series: string; group: string; curve: string; x: number; y: number }

const drawn = (s: PlotSeries): BoutCurve[] => (s.boutCurves ?? []).filter(c => c.n > 0)

/** The share still going at time `t` (after the bouts that ended at `t`). */
export function survivalAt(c: Pick<BoutCurve, 'time' | 'survival'>, t: number): number {
  let y = 1
  for (let i = 0; i < c.time.length && c.time[i]! <= t; i++) y = c.survival[i]!
  return y
}

/** Points for a step-after line: from (0, 1), a drop at each end, held to the longest time followed. */
export function boutSteps(series: readonly PlotSeries[], keyOf: (s: PlotSeries) => string): BoutStep[] {
  const rows: BoutStep[] = []
  series.forEach((s, si) => drawn(s).forEach(c => {
    const at = { series: keyOf(s), group: s.group ?? '', curve: `${si}|${c.unit}` }
    rows.push({ ...at, x: 0, y: 1 })
    c.time.forEach((t, i) => rows.push({ ...at, x: t, y: c.survival[i]! }))
    const last = c.time[c.time.length - 1] ?? 0
    if (c.followed != null && c.followed > last) rows.push({ ...at, x: c.followed, y: survivalAt(c, c.followed) })
  }))
  return rows
}

/** A tick where bouts were cut short, on their own curve. */
export function boutCuts(series: readonly PlotSeries[], keyOf: (s: PlotSeries) => string): BoutStep[] {
  return series.flatMap((s, si) => drawn(s).flatMap(c => c.cutAt.map(t =>
    ({ series: keyOf(s), group: s.group ?? '', curve: `${si}|${c.unit}`, x: t, y: survivalAt(c, t) }))))
}

const min = (x: number) => `${sig3(x)} min`

/** "median 3 min", or how far the bouts were followed when the median was not reached. */
export function boutMedianText(s: PlotSeries): string {
  if (!drawn(s).length) return 'no bout with a seen start'
  if (s.median != null) return `median ${min(s.median)}`
  return s.followed == null ? 'median not reached' : `median not reached by ${min(s.followed)}`
}

const boutWord = (n: number, per?: BoutPer) => `${per === 'partner' ? 'partner ' : ''}${n === 1 ? 'bout' : 'bouts'}`

/** One series as the line under the plot states it, with what its curve leaves out. */
export function boutSeriesText(s: PlotSeries, noun: { one: string; many: string } | null, per?: BoutPer): string {
  const n = s.n ?? 0, out = s.nLeftOut ?? 0
  const units = noun ? `, ${s.nUnits ?? 0} ${s.nUnits === 1 ? noun.one : noun.many}` : ''
  const cut = out ? `, ${out} left out: start not seen` : ''
  return `${boutMedianText(s)} (${n} ${boutWord(n, per)}${units}${cut})`
}

/** The line under the plot: every series, named when there is more than one. `noun` = the unit, null when bouts are pooled. */
export function boutNote(r: BoutResponse | null | undefined, labels: readonly string[],
                         noun: { one: string; many: string } | null): string {
  const ss = r?.series ?? []
  return ss.map((s, i) => (ss.length > 1 ? `${labels[i] ?? s.pop}: ` : '') + boutSeriesText(s, noun, r?.boutPer)).join(' · ')
}

/** How many bouts the curves rest on and how many they leave out, over all series: shown without hovering,
 *  since most can be left out where contacts outlast the tracks. */
export function boutCountText(r: BoutResponse | null | undefined): string {
  const n = total(r, s => s.n), out = total(r, s => s.nLeftOut)
  return `${n} ${boutWord(n, r?.boutPer)}${out ? ` · ${out} left out: already running when the track started` : ''}`
}

const total = (r: BoutResponse | null | undefined, of: (s: PlotSeries) => number | null | undefined) =>
  (r?.series ?? []).reduce((a, s) => a + (of(s) ?? 0), 0)

/** Per partner: what is not in the curves because nobody can say who was touched. Shown without hovering. */
export function partnerLeftOut(r: BoutResponse | null | undefined): string[] {
  if (r?.boutPer !== 'partner') return []
  const all = total(r, s => s.nInRange), lost = total(r, s => s.nNoTrack)
  const images = (k: number, why: string) => (k ? [`${k} ${k === 1 ? 'image' : 'images'} left out: ${why}`] : [])
  const pct = Math.round(100 * lost / all)
  return [...(lost ? [`${pct < 1 ? '<1' : pct > 99 && lost < all ? '>99' : pct}% of targets in range left out: not tracked`] : []),
          ...images(r.partnerLists?.rerun ?? 0, 'run contacts again'),
          ...images(r.partnerLists?.untracked ?? 0, 'target not tracked')]
}

/** The header's choice of what one bout is, for a contact. Empty = nothing to choose (no target was tracked). */
export function boutPerOptions(r: BoutResponse | null | undefined, picked: BoutPer): { value: BoutPer; label: string; disabled?: boolean }[] {
  const have = r?.partnerLists
  if (picked === 'contact' && !have?.ready && !have?.rerun) return []
  const old = picked === 'contact' && !have?.ready
  return [{ value: 'contact', label: 'each contact' },
          { value: 'partner', label: old ? 'each partner (run contacts again)' : 'each partner', disabled: old }]
}

/** Why a contact plot has no curve. */
export function boutEmptyText(r: BoutResponse | null | undefined): string {
  const have = r?.boutPer === 'partner' ? r.partnerLists : undefined
  if (have?.rerun && !have.ready) return 'Run contacts again to follow each partner.'
  if (have?.untracked && !have.ready) return 'Track the target cells, then run contacts again.'
  return ['No bout starts within these tracks', ...partnerLeftOut(r)].join('. ') + '.'
}

/** The CSV of what the chart drew: one row per curve × drop, or one with no time for a curve that has none. */
export function boutDurationCsv(r: PlotDataResponse): { header: string[]; rows: unknown[][] } {
  const partner = r.boutPer === 'partner'
  return {
    header: ['uID', 'value_name', 'pop', 'level', 'unit', 'time_min', 'share_still_going', 'at_risk', 'ended',
             'curve_median_min', 'curve_followed_min', 'curve_bouts', 'series_median_min', 'series_bouts_left_out',
             ...(partner ? ['series_targets_in_range', 'series_targets_not_tracked'] : [])],
    rows: r.series.flatMap(s => (s.boutCurves ?? []).flatMap(c => {
      const id = [s.uID ?? '', s.value_name, s.pop, s.group ?? '', c.unit]
      const tail = [c.median, c.followed, c.n, s.median ?? null, s.nLeftOut ?? 0, ...(partner ? [s.nInRange ?? 0, s.nNoTrack ?? 0] : [])]
      return c.time.length
        ? c.time.map((t, i) => [...id, t, c.survival[i], c.atRisk[i], c.events[i], ...tail])
        : [[...id, null, null, null, null, ...tail]]
    })),
  }
}
