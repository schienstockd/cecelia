// Which rows of a per-image metric run a plot draws, and the header controls that pick them
// (docs/PLOTS.md → "When the data is one number per image from a run").
//
// - `pickPops`  the population picker chooses (spatial pattern)
// - `one`       one row at a time from a header dropdown (interaction pairs)
// - `all`       every row side by side on x (proximity peak and order: one row per population)
// - `slice`     a run with a SECOND dimension (proximity: population × band). One value of it is held in
//               the header dropdown and the other dimension is compared on x; "Compare" swaps which is
//               which (populations at one band, or one population's bands in axis order).

export type MetricLayout = 'pickPops' | 'one' | 'all' | 'slice'
export type MetricCompare = 'pops' | 'slices'

// A plot spec's `dataSource.imageMetric` (plots/types.ts) — `task` there is required.
export interface ImageMetricSpec {
  source: string
  task?: string
  pickPops?: boolean
  allPops?: boolean
  // the second dimension's name ("band") and the rows' own ("population"), for the header controls
  slice?: { label: string; popLabel?: string }
}

export interface MetricUi {
  metricPop?: string        // `one`: the row plotted
  metricAt?: string         // `slice`: the held value of the dimension NOT on x
  metricCompare?: MetricCompare
}

export function imageMetricLayout(im: ImageMetricSpec | undefined): MetricLayout | null {
  if (!im) return null
  if (im.pickPops) return 'pickPops'
  if (im.slice) return 'slice'
  return im.allPops ? 'all' : 'one'
}

const cap = (s: string) => s.charAt(0).toUpperCase() + s.slice(1)

/** "Compare" options for a sliced metric: what goes on x. */
export function compareOptions(im: ImageMetricSpec): { value: MetricCompare; label: string }[] {
  const pop = im.slice?.popLabel ?? 'population'
  const sl = im.slice?.label ?? 'slice'
  return [{ value: 'pops', label: `${cap(pop)}s at one ${sl}` },
          { value: 'slices', label: `${cap(sl)}s of one ${pop}` }]
}

/** Tooltip for the held-value dropdown: which dimension it holds. */
export function atTooltip(im: ImageMetricSpec, compare: MetricCompare): string {
  return compare === 'slices' ? cap(im.slice?.popLabel ?? 'population') : cap(im.slice?.label ?? 'slice')
}

/**
 * The held value to send. A board saved when the proximity plot listed "population · band" rows kept
 * that row in `metricPop`; read its band as the held value until the user picks one.
 */
export function metricAt(ui: MetricUi): string {
  if (ui.metricAt !== undefined) return ui.metricAt
  const legacy = ui.metricPop ?? ''
  const i = legacy.lastIndexOf(' · ')
  return i >= 0 && (ui.metricCompare ?? 'pops') === 'pops' ? legacy.slice(i + 3) : ''
}

/** The row-selection fields of the `/api/plot_data` body (`pickPops` adds its own `pops`). */
export function metricSelectionBody(layout: MetricLayout | null, ui: MetricUi): Record<string, string> {
  if (layout === 'one') return ui.metricPop ? { pop: ui.metricPop } : {}
  if (layout === 'slice') {
    const at = metricAt(ui)
    return { compare: ui.metricCompare ?? 'pops', ...(at ? { at } : {}) }
  }
  return {}
}
