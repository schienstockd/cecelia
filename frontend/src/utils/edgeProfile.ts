// "Measure along the edge" (plot spec edge_profile, chartType 'edge'): the pure halves of the panel and the
// renderer — the request fields, the rows the chart draws and the CSV. The server bins the cells by signed
// distance to a regionEdge run (app/src/plotting/edge_profile.jl): negative inside, positive outside.

import type { PlotDataResponse, PlotSeries } from '../plots/types'

/** One distance band of one series, as the server sends it (`edgeBands`). */
export interface EdgeBand {
  band: number; lo: number; hi: number; x: number
  n: number; nObs: number
  mean?: number; sd?: number; sem?: number; ci95?: number   // numeric measure
  fractions?: number[]                                       // categorical: aligned to `categories`
}

export type EdgeWeight = 'track' | 'cell'
export type EdgeErrorMetric = 'sd' | 'sem' | 'ci95'

/** The panel's persisted edge options (absent = the spec default). */
export interface EdgeUi { statsSuffix?: string; bandWidth?: number; maxDist?: number; edgeWeight?: EdgeWeight }

/**
 * The edge fields of the `/api/plot_data` body. `param` reads a spec default. A band width that is not
 * positive falls back to the default rather than asking the server for an error; max distance 0 = no limit.
 */
export function edgeRequestFields(ui: EdgeUi, param: (k: string, d: unknown) => unknown): Record<string, unknown> {
  const defW = Number(param('bandWidth', 10))
  const w = Number(ui.bandWidth ?? defW)
  const md = Number(ui.maxDist ?? param('maxDist', 0))
  const weight = (ui.edgeWeight ?? param('edgeWeight', 'track')) === 'cell' ? 'cell' : 'track'
  return {
    bandWidth: Number.isFinite(w) && w > 0 ? w : defW,
    ...(Number.isFinite(md) && md > 0 ? { maxDist: md } : {}),
    edgeWeight: weight,
    ...(ui.statsSuffix ? { suffix: ui.statsSuffix } : {}),
  }
}

export interface EdgeLineRow { series: string; x: number; y: number; lo: number; hi: number; n: number }
export interface EdgeShareRow { series: string; category: string; x: number; value: number; n: number }

/** Numeric: one point per band per series, with the spread `metric` as the ribbon (lo = hi = y when n < 2). */
export function edgeLineRows(series: readonly PlotSeries[], keyOf: (s: PlotSeries) => string,
                             metric: EdgeErrorMetric): EdgeLineRow[] {
  const rows: EdgeLineRow[] = []
  for (const s of series) {
    for (const b of s.edgeBands ?? []) {
      const y = b.mean
      if (y == null || !Number.isFinite(y)) continue
      const e = b[metric]
      const half = e != null && Number.isFinite(e) ? e : 0
      rows.push({ series: keyOf(s), x: b.x, y, lo: y - half, hi: y + half, n: b.n })
    }
  }
  return rows
}

/** Categorical: one row per band per category per series — every category at every band, so areas stack. */
export function edgeShareRows(series: readonly PlotSeries[], categories: readonly string[],
                              keyOf: (s: PlotSeries) => string): EdgeShareRow[] {
  const rows: EdgeShareRow[] = []
  for (const s of series) {
    for (const b of s.edgeBands ?? []) {
      categories.forEach((c, i) =>
        rows.push({ series: keyOf(s), category: c, x: b.x, value: b.fractions?.[i] ?? 0, n: b.n }))
    }
  }
  return rows
}

/** The x extent the bands cover: [min lo, max hi], or null with no bands. */
export function edgeExtent(series: readonly PlotSeries[]): [number, number] | null {
  let lo = Infinity, hi = -Infinity
  for (const s of series) for (const b of s.edgeBands ?? []) { lo = Math.min(lo, b.lo); hi = Math.max(hi, b.hi) }
  return Number.isFinite(lo) ? [lo, hi] : null
}

/** The unit line under the plot: what n counts. */
export const edgeUnitNote = (r: Pick<PlotDataResponse, 'weighting'> | null | undefined): string =>
  r?.weighting === 'track' ? 'n = tracks per band' : r?.weighting === 'cell' ? 'n = cells per band' : ''

/** The CSV of what the chart drew: one row per series × band (× category for a categorical measure). */
export function edgeProfileCsv(r: PlotDataResponse): { header: string[]; rows: unknown[][] } {
  const cats = r.categories ?? []
  const id = (s: PlotSeries) => [s.uID ?? '', s.value_name, s.pop]
  const head = ['uID', 'value_name', 'pop', 'band_lo_um', 'band_hi_um']
  if (r.measureType === 'categorical') {
    return { header: [...head, 'category', 'fraction', 'n', 'n_obs'],
             rows: r.series.flatMap(s => (s.edgeBands ?? []).flatMap(b =>
               cats.map((c, i) => [...id(s), b.lo, b.hi, c, b.fractions?.[i] ?? 0, b.n, b.nObs]))) }
  }
  return { header: [...head, 'mean', 'sd', 'sem', 'ci95', 'n', 'n_obs'],
           rows: r.series.flatMap(s => (s.edgeBands ?? []).map(b =>
             [...id(s), b.lo, b.hi, b.mean, b.sd, b.sem, b.ci95, b.n, b.nObs])) }
}
