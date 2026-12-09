// PER ANOTHER POPULATION — "specks in contact per nucleus", "their area per nucleus". One of the plot's own
// picked populations becomes the denominator: it is not drawn, and every image's value of the others is
// divided by its count in that image (the server's `_per_population_frame`, docs/PLOTS.md → *Per another
// population*). Picking it in the canvas's population picker is how it gets on the list — no second picker.
import type { SeriesTarget } from '../plots/types'
import { STAT_UNIT_CHARTS, type ImageAgg, type StatUnit } from './statUnitState'

/** A population's key as the picker and the board store it: `nuclei/nuc`. */
export const perKey = (t: { valueName: string; pop: string }): string => `${t.valueName}${t.pop}`

/**
 * Whether each point is an image's COUNT or TOTAL — the only values that add up over an image, so the
 * only ones a "per nucleus" ratio means something for (a mean area per nucleus does not). Mirrors the
 * API's refusal (`api/src/plotting_api.jl`, `perPop`), so the option is never offered where it would 400.
 */
export function canDividePerPopulation(o: {
  hasMeasure: boolean; chartType: string; normalize: boolean
  canStatUnit: boolean; statUnit: StatUnit; imageAgg: ImageAgg; nTargets: number
  nPopTypes: number   // one request per population family, and the server counts the denominator in its request's family
}): boolean {
  if (o.nTargets < 2 || o.nPopTypes !== 1) return false
  if (!o.hasMeasure) return (STAT_UNIT_CHARTS as readonly string[]).includes(o.chartType) && !o.normalize
  return o.canStatUnit && o.statUnit !== 'individual' && o.imageAgg === 'sum'
    && ['boxplot', 'strip', 'bar'].includes(o.chartType)
}

/** The picked populations split into the ones drawn and the denominator (`null` when none applies). */
export function splitPerTarget<T extends SeriesTarget>(series: T[], perPop: string | undefined,
                                                       active: boolean): { plotted: T[]; per: T | null } {
  const per = active && perPop ? series.find(t => perKey(t) === perPop) ?? null : null
  return { plotted: per ? series.filter(t => t !== per) : series, per }
}
