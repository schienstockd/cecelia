// The proximity profile as a WAVE line (docs/todo/SPATIAL_WAVES_PLAN.md, Decision 2): one line per
// population along the distance axis — signed across a region edge (negative inside), or out from a
// structure. It reads the SAME response as the proximity heatmap (`_proximity_matrix`, plot_data.jl):
// each cell carries its band's `lo`/`hi` and the mean `share` beside the mean enrichment. Pure
// row-building here; the Observable Plot marks are `buildProximityWave` in plots/plot.ts.
import type { MatrixCell, PlotDataResponse } from '../plots/types'

/** What the y axis shows: each population's share of the band's cells, or its log2 enrichment. */
export type WaveValue = 'share' | 'log2Enrichment'
export const WAVE_VALUE_LABEL: Record<WaveValue, string> = { share: 'Share of band', log2Enrichment: 'log2 enrichment' }

export interface WaveRow {
  pop: string
  x: number          // the band midpoint, µm
  y: number
  band: string
  tip: string
}

/**
 * One row per (population, CLOSED band), x = the band's midpoint. An open band ("> 45 µm", "< −30 µm")
 * has no midpoint and is left out, as the wave statistics leave it out. Rows keep the response's
 * population order and sort by x within a population, so a line never doubles back.
 */
export function waveRows(r: PlotDataResponse, value: WaveValue): WaveRow[] {
  const num = (v: unknown) => (typeof v === 'number' && Number.isFinite(v) ? v : null)
  const order = new Map((r.yLabels ?? []).map((p, i) => [p, i]))
  const rows: WaveRow[] = []
  for (const c of (r.cells ?? []) as MatrixCell[]) {
    const lo = num(c.lo), hi = num(c.hi)
    const y = num(value === 'share' ? c.share : c.value)
    if (lo === null || hi === null || y === null) continue
    rows.push({ pop: c.y, x: (lo + hi) / 2, y, band: c.x,
                tip: `${c.y} · ${c.x}\n${WAVE_VALUE_LABEL[value]}: ${y.toFixed(3)}` +
                     (c.count != null ? `\ncells ${c.count}` : '') })
  }
  return rows.sort((a, b) => ((order.get(a.pop) ?? 0) - (order.get(b.pop) ?? 0)) || a.x - b.x)
}

/** The inside of a region (x < 0) to shade: from the leftmost closed band to the edge, or none. */
export function insideExtent(rows: WaveRow[], r: PlotDataResponse): [number, number] | null {
  if (!r.signed) return null
  const lows = (r.bandLo ?? []).filter((v): v is number => typeof v === 'number' && Number.isFinite(v))
  const xmin = Math.min(...lows, ...rows.map(p => p.x))
  return Number.isFinite(xmin) && xmin < 0 ? [xmin, 0] : null
}
