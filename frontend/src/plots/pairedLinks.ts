// Paired comparison (stats.jl `run_stats_paired`): each unit — an image, or the design's replicate — is
// one dot in every compared series, and the test runs within it. The plot shows the pairing as a line
// through each unit's dots, left to right, so the within-unit change reads at a glance. The server says
// whether the test ran paired (`comparisons.paired`) and which unit each dot is (`pointUnits`); this file
// only orders the dots into lines.
import type { PlotDataResponse } from './types'

export interface LinkDot { unit: string; xi: number; xj: number; value: number }

/** Is the paired line layer drawn? Stats on, Paired on, and the server ran the paired test (it falls
 *  back to unpaired where the dots don't pair). Not across facets: a line can't cross panels. */
export const pairedLinksOn = (r: PlotDataResponse,
                              o: { statsEnabled?: boolean; statsPaired?: boolean; facetBy?: string }): boolean =>
  !!o.statsEnabled && !!o.statsPaired && !!r.comparisons?.paired && (o.facetBy ?? 'none') === 'none'

/** The dots keyed by what the test pairs: a unit, or a unit within its population where each population was
 *  tested on its own (`lettersScope`), so no line runs from one population to the next. */
export function linkDots<T extends LinkDot>(r: PlotDataResponse, dots: readonly T[]): T[] {
  if (r.comparisons?.lettersScope !== 'population') return [...dots]
  return dots.map(d => { const s = r.series[d.xi]; return d.unit && s ? { ...d, unit: `${s.value_name}|${s.pop}|${d.unit}` } : d })
}

/** The dots as line rows: per unit, in series order, only units with a dot in two or more series (a
 *  lone dot has nothing to link to). Plot draws one line per `unit` (its `z`) in row order. */
export function pairedLinkRows<T extends LinkDot>(dots: readonly T[]): T[] {
  const byUnit = new Map<string, T[]>()
  for (const d of dots) {
    if (!d.unit) continue
    const list = byUnit.get(d.unit)
    if (list) list.push(d); else byUnit.set(d.unit, [d])
  }
  const out: T[] = []
  for (const list of byUnit.values()) {
    if (new Set(list.map(d => d.xi)).size < 2) continue
    out.push(...[...list].sort((a, b) => a.xi - b.xi))
  }
  return out
}
