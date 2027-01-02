// Observable Plot builders for the summary canvas. ONE place that turns a server-aggregated
// PlotDataResponse into an Observable Plot options object (the argument to `Plot.plot()`), per
// chart type, so SummaryPanel stays an orchestrator (state + fetch + controls) and PlotChart.vue
// stays a thin renderer (lazy-import Plot, inject width/height, resize, export). See docs/PLOTS.md
// for the design (chart × data source × measure type).
//
// Why Observable Plot (not Vega-Lite): the look target is ggplot theme_classic, and Plot's defaults
// already match it (clean, minimal, no chartjunk). Jitter is a real transform here (we position
// points on an explicit linear x scale → they sit ON the box, never beside it), and resize is just
// "re-call Plot.plot with a new width/height" — both were structural pain points in Vega-Lite.
//
// SERIES KEY: every series is labelled by the dimensions that VARY across the displayed set —
// image (cross-image per_image) · segmentation · population — so e.g. `/_tracked` from segmentations
// A/B/C stays three distinct groups.
//
// buildPlotOptions takes the Plot module as a parameter so this module carries no eager dependency
// on @observablehq/plot (PlotChart.vue lazy-imports it and passes it in).
import { replicateOf, superplotCellTop, superplotColours, superplotOn } from './superplot'
import { linkDots, pairedLinkRows, pairedLinksOn } from './pairedLinks'
import { pointOffsets, sinaOffsets, type PointLayout } from './pointLayout'
import type { PlotDataResponse, PlotSeries, ChartType, MatrixCell, ComparisonsResult, StatsComparisonPair, RawRow } from './types'
import { isRunMatrixMode } from './types'
import { rescaleRows01 } from '../utils/heatmapScale'
import { elbowRows, ELBOW_METRIC_LABEL, type ElbowMetric } from '../utils/hmmElbow'
import { waveRows, insideExtent, waveValueLabel, waveValues, type WaveValue } from '../utils/proximityWave'
import { contactEventsCsv } from '../utils/contactEvents'
import { boutSteps, boutCuts, boutSeriesText, boutDurationCsv } from '../utils/boutDuration'
import { edgeLineRows, edgeShareRows, edgeExtent, edgeProfileCsv } from '../utils/edgeProfile'
import { frameAxisLabel, timeAxisUnit } from '../utils/timeAxis'
import { attrCsvHeaders, attrKeysOf } from '../utils/attrFilter'
import { needsXRotation } from './autoOverride'
import { rotatedXLayout, fitTickLabels, facetHeaderMaxPx, FACET_PADDING_INNER, AXIS_TITLE_STYLE, TICK_PAD_PX, yTitleRoomPx } from './axisLabelFit'
import { plotTheme, PLOT_INK_DARK } from './overlays'
import { stampCircles } from './dotGestures'
import { categoryColours } from './categoryColours'
import { seriesPopLabels } from '../utils/popName'

// charts valid for each measure type (panel intersects with the spec's allowed `chartTypes`)
// charts whose series composite into a single frame — a `Facet by` request cannot be honoured on
// these, so the rail doesn't offer it there (plots/plotControls.ts) and the builder ignores a stale one
const NON_FACETING_CHARTS = new Set<string>(['histogram', 'frequency', 'stacked', 'stacked100', 'heatmap'])
/**
 * Charts whose series have NO position label — every series is composited into one frame (histogram)
 * or sits in a facet with its x axis hidden (grouped frequency) — so the fill colour plus the legend is
 * the only way to tell series apart. Under the 'standard' palette two series of one population share its
 * colour; on these charts that has to be resolved to distinct hues (a box/bar chart labels each series
 * on its axis and keeps the population colour). The stacked charts are not here: each series is its own
 * bar on the axis, and their colour is the CATEGORY (see STACKED_CHARTS).
 */
export const COLOUR_IS_IDENTITY = new Set<string>(['histogram', 'frequency'])
/**
 * The composition charts — one bar per series, split into its categories (docs/PLOTS.md → Categorical:
 * "what fraction of each pop is in state 1/2/3"). Their fill is the category, so their colour scale and
 * legend are the categories', not the series'.
 */
export const STACKED_CHARTS = new Set<string>(['stacked', 'stacked100'])
/** True when two series keys of a colour scale share one colour. */
export function coloursCollide(color: { domain: string[]; range: string[] }): boolean {
  return new Set(color.range).size < color.domain.length
}
export const NUMERIC_CHARTS: ChartType[] = ['histogram', 'boxplot', 'violin', 'bar', 'strip']
export const CATEGORICAL_CHARTS: ChartType[] = ['frequency', 'stacked', 'stacked100']
/**
 * A categorical measure on a distribution chart is its per-image COMPOSITION: one box per
 * (population, category), each point an image's fraction in that category (plot_data.jl
 * `_composition_frame`) — the by-image, by-attribute, tested twin of the 100%-stacked bar. Offered only
 * where a spec opts in (`dataSource.composition`, track_cluster_frequency.json) — never inferred.
 */
export const COMPOSITION_CHARTS: ChartType[] = ['boxplot', 'strip', 'violin', 'bar']
// A 0/1 measure is numeric, but its useful readout is the FRACTION positive — "% of B cells in contact
// with a T cell", "% of T cells clustered". Offered only when the server reports the measure boolean
// (`measureBoolean`), i.e. from the DATA, so no column-name list has to be kept in sync.
export const chartsForMeasure = (t: string | undefined, isBoolean = false): ChartType[] =>
  t === 'categorical' ? CATEGORICAL_CHARTS
                      : (isBoolean ? [...NUMERIC_CHARTS, 'percent'] : NUMERIC_CHARTS)

/**
 * The Proportion toggle's value when the user has not set it. A spec that declares a `normalize` param
 * decides (the frequency/summary families default to a proportion). Otherwise a COUNT chart shows the
 * count: defaulting it to a fraction made a "cells per frame" trend read 0…0.03 ("fraction (loess)") and
 * an unsplit count chart draw every bar at exactly 1 — each series' share of itself.
 */
export function defaultNormalize(chartType: ChartType, specDefault: unknown): boolean {
  if (specDefault !== undefined && specDefault !== null) return Boolean(specDefault)
  return chartType !== 'count'
}

// frontend chart type → the backend aggregation it needs (several charts share one server shape)
export function backendChart(c: ChartType): { chartType: string; rawPoints?: boolean; normalize?: boolean } {
  switch (c) {
    case 'violin': case 'strip': return { chartType: 'points' }
    case 'boxplot':              return { chartType: 'boxplot', rawPoints: true }   // + jitter overlay
    case 'stacked': case 'stacked100': return { chartType: 'frequency', normalize: false }
    case 'heatmap':              return { chartType: 'matrix' }                     // profile / crosstab grid
    case 'count':                return { chartType: 'count' }                     // row count per series (no measure)
    default:                     return { chartType: c }
  }
}

// Colour palettes ported from the old R version (plotHelpers.R `adjustColors`). Okabe & Ito (CUD,
// colourblind-safe) and Paul Tol's qualitative schemes. 'standard' = the population manager colours
// (per-pop `colorOf`); the others assign by series order; 'user' = a comma-separated custom list.
// The list lives in `palettes.json` — same file the Julia offline renderer reads for
// `CECELIA_TRACK_PALETTE`, so a movie's tracks share colours with a look's tracks by construction
// rather than a code comment. The four leads of `cecelia` are the behaviourDTx.Rmd `colPal` cluster
// colours (yellow / steel-blue / berry / grey, matching the published UMAPs) + a dark slate accent;
// the rest are muted, distinct hues chosen AROUND that theme so a larger domain stays on-brand.
import palettesJson from './palettes.json'
import { PAPER, PAPER_INK, NEUTRAL, WHITE } from './fixedColours'
export const PALETTES: Record<string, string[]> = palettesJson.palettes
/** THE default colours for new populations (gates, cluster / filter / boolean pops) and for unnamed
 *  categories — 12, colour-blind safe to 8 (utils/cvd.test.ts), the Julia `POPULATION_PALETTE`. */
export const POPULATION_PALETTE: readonly string[] = PALETTES.population

/** `n` categorical colours: the population palette while it lasts, generated hues past it. */
export function categoricalColours(n: number): string[] {
  return n <= POPULATION_PALETTE.length ? POPULATION_PALETTE.slice(0, n) : distinctColors(n)
}
export type PaletteName = 'standard' | 'distinct' | 'population' | 'cecelia' | 'okabe-ito' | 'tol-bright' | 'tol-muted' | 'tol-light' | 'user'

// N visually-distinct colours by even HCL-ish hue spacing (port of R randomcoloR::distinctColorPalette
// intent — deterministic here so it's stable across renders). Golden-angle hue rotation, fixed S/L.
export function distinctColors(n: number): string[] {
  const out: string[] = []
  for (let i = 0; i < n; i++) {
    const h = (i * 137.508) % 360                 // golden angle → well-separated hues
    const s = 62 + (i % 2) * 12, l = 50 + (i % 3) * 6
    out.push(`hsl(${h.toFixed(0)} ${s}% ${l}%)`)   // COLOUR-OK: generated hues past the palette
  }
  return out
}

// user-adjustable visual properties (governed by the canvas global/local scope, like gating).
// Ported from the old R plotCharts adjustments (plotHelpers.R) — grouped in the SeriesPicker Options.
export interface VisProps {
  // points / data
  jitter: PointLayout                        // data offset (plots/pointLayout.ts; a saved 'beeswarm' reads as sina)
  pointSize: number                          // raw-point radius (strip / box overlay)
  pointOpacity: number                       // raw-point opacity (R alphaInput)
  colorData: boolean                         // colour points by series (else single grey) (R colorData)
  superplot?: boolean                        // draw the cells under replicate means (plots/superplot.ts); absent = on
  subsample?: boolean                        // box/strip: draw ≤ SUBSAMPLE_POINTS per series (`maxPointsFor`); absent = on
  // statistics / legend
  legend: boolean                            // show the colour legend
  // OUTER width PlotChart renders at, in px. Needed to decide whether the x tick labels fit their
  // bands (see needsXRotation) — the builder is otherwise width-blind, since width is injected at
  // Plot.plot() time. Absent → no auto-rotation (better one un-rotated frame than rotating a chart
  // that had room).
  plotWidth?: number
  // OUTER height PlotChart renders at, in px — caps how much of the panel rotated x labels may take
  // (plots/axisLabelFit.ts). Absent → a fixed cap.
  plotHeight?: number
  // MEASURED height of the rendered legend overlay, in px. The overlay is HTML, so its wrapped height
  // depends on the label texts and the panel width — things this module cannot see. PlotChart measures
  // the node and re-renders once with the real number; until then `legendTopPad` falls back to an
  // estimate. See legendTopPad.
  legendHeight?: number
  // MEASURED width of the widest y tick label, in px (`yTickLabelPx`, plots/overlays.ts) — the y title
  // sits left of the tick labels, so the left margin is sized from it. Same two-pass policy as
  // `legendHeight`; absent → the chart's own margin is taken as the tick labels' room. See fitAxisTitles.
  yTickPx?: number
  // layout / scale
  logScale: boolean                          // log measure axis (R scaleLog10)
  grid: boolean                              // show gridlines (R noGrid inverted; default off = classic)
  rotateXLabel: boolean                      // rotate x tick labels (R rotateXLabel); angle = rotateXAngle
  rotateXAngle?: number                       // x tick-label rotation angle in degrees (default 45)
  rotate: boolean                            // flip plot 90° — measure on X, series on Y (R coord_flip)
  // Small multiples (R faceting). WHAT a panel is one OF is the choice:
  //   'series' — one panel per plotted series (image·segmentation·population), the original behaviour
  //   'image'  — one panel per IMAGE, with the remaining dimensions overlaid INSIDE each panel. This
  //              is the cross-image comparison: 5 movies × 2 segmentations reads as 5 panels of 2
  //              curves, not 10 single-curve panels where you compare by scanning titles.
  facetBy?: 'none' | 'series' | 'image'
  /** @deprecated legacy boolean — `true` meant today's 'series'. Read via `facetMode`, never directly. */
  facet?: boolean
  yMin: string                               // measure-axis range override min (R range; blank → 0)
  yMax: string                               // measure-axis range override max (blank → auto)
  // colours
  palette: PaletteName                       // colour palette (R adjustColors)
  userColors: string                         // comma-separated colours when palette='user' (R userColorList)
  // labels / captions
  title: string                              // plot title (R addTitle/title)
  labX: string                               // x-axis label override (R labX)
  labY: string                               // y-axis label override (R labY)
  fontSize: number                           // base font size px (R adjFontSize; one knob, see note)
  // heatmap (profile) look — ports the old R heat plots (behaviourDTx.Rmd / plotHeatmaps.R)
  elbowMetric?: ElbowMetric                  // HMM state-count elbow: y = log-likelihood (default) or BIC
  waveValue?: WaveValue                      // proximity wave line: y = share of band (default), log2 enrichment or density
  heatmapScale?: 'minmax' | 'zscore'         // per-feature min-max→[0,1] (viridis, R default) vs z-score (diverging)
  heatmapValues?: boolean                    // print the value in each cell (default off for profile, matches R)
  // Between-group hypothesis test — one setting shared by every plot (governed by the pop-manager
  // scope, like the other VisProps). Only takes effect on bar/boxplot/violin/strip (see canCompareGroups).
  statsEnabled?: boolean                     // default false — off unless the user opts in
  statsTest?: 'auto' | 'ttest' | 'mannwhitney' | 'anova' | 'kruskal'   // default 'auto'
  statsShowNs?: boolean                      // default false — non-significant brackets are noise; opt in to show them
  statsUseStars?: boolean                    // default false — swap `p = 0.003` for the star ladder when true
  statsUseLetters?: boolean                  // default false — render Compact Letter Display (one letter per group) INSTEAD of pairwise brackets
  statsPaired?: boolean                      // default false — test within each image/replicate and link its dots (plots/pairedLinks.ts)
}
// Colour range for a categorical axis of `n` levels from the chosen palette (R adjustColors). Returns
// an explicit colour list, or `null` for 'standard' — meaning "no palette override, use your default
// scheme" (population colours aren't meaningful for e.g. HMM-state levels). Shared by the bespoke
// cluster HMM panels so they honour the same palette knob as the generic charts.
/**
 * Top margin to reserve for the overlay legend and/or title, in px. ONE rule for every chart.
 *
 * The legend is absolutely-positioned HTML (not part of the SVG), so it consumes no layout height —
 * which is why the plot has to leave it room explicitly. The old estimate assumed **three entries per
 * row** and capped at three rows, and that is what made the result look arbitrary: three long labels
 * wrap to two rows, `ceil(3/3)` reserved one, and the second row sat on the frame with nowhere to go.
 * How many rows a legend takes depends on the label texts and the panel width, neither of which this
 * module can see.
 *
 * So the estimate is only the FIRST pass. `o.legendHeight` is the measured height of the rendered
 * node, which PlotChart supplies on a second render — exact, no assumption about entries per row. The
 * estimate stays deliberately generous (a little empty headroom beats a clipped legend) and is only
 * ever visible for one frame.
 */
export const LEGEND_GAP = 6            // breathing room between the legend and the plot frame
export const LEGEND_ROW = 18           // one row of swatch + label at the default font size
export const TITLE_PAD  = 34           // a title is always one line (it ellipsises)

/**
 * Which heatmap controls actually DO something, per matrix mode.
 *
 * The options panel decided this with a scatter of ad-hoc `v-if`s, and they were wrong for the newest
 * mode: **Category** rendered for the interaction matrix (whose rows/columns come from a
 * `neighbourStats` run, so the request sends `category: ''`) and the **Normalize** select rendered too,
 * because it sat in the `v-else` of a `matrixMode === 'profile'` test — so a mode that is neither
 * profile nor crosstab silently got crosstab's control. Both were inert: turning them changed nothing.
 *
 * One table, so adding a mode means answering the question once instead of auditing every `v-if`.
 */
export interface HeatmapControls {
  mode: boolean          // profile ⇄ crosstab switch (only for a spec that pins no mode)
  category: boolean      // which categorical column builds the grid
  zscore: boolean        // profile: per-row 0–1 vs z-score display
  normalize: boolean     // crosstab: row / col / total / counts
  cellValues: boolean    // print the number in each cell
}

export function heatmapControls(mode: string | undefined): HeatmapControls {
  const m = mode ?? 'profile'
  // A run-backed matrix (interaction, proximity) is PRECOMPUTED (see isPrecomputedSpec): the grid, its
  // axes and its values all come from the run, so the only thing left to choose is whether the numbers
  // are printed.
  if (isRunMatrixMode(m)) {
    return { mode: false, category: false, zscore: false, normalize: false, cellValues: true }
  }
  // a composition's category is the plot's measure (the region run), so it has no Category control
  if (m === 'composition') {
    return { mode: false, category: false, zscore: false, normalize: true, cellValues: true }
  }
  return { mode: true, category: true, zscore: m === 'profile', normalize: m === 'crosstab',
           cellValues: true }
}

export function legendTopPad(
  legendN: number,
  o: { legend?: boolean; title?: string; legendHeight?: number },
): number {
  let pad = 12
  if (o.legend && legendN > 1) {
    pad = o.legendHeight && o.legendHeight > 0
      ? Math.ceil(o.legendHeight) + LEGEND_GAP                       // measured — no guessing
      : 8 + Math.min(3, Math.ceil(legendN / 3)) * LEGEND_ROW + LEGEND_GAP   // first-pass estimate
  }
  if (o.title) pad = Math.max(pad, TITLE_PAD)
  return pad
}

export function paletteRange(vis: Pick<VisProps, 'palette' | 'userColors'>, n: number): string[] | null {
  if (vis.palette === 'user') {
    const pal = vis.userColors.split(',').map(s => s.trim()).filter(Boolean)
    return Array.from({ length: n }, (_, i) => pal.length ? pal[i % pal.length] : NEUTRAL)
  }
  if (vis.palette === 'distinct') return distinctColors(n)
  const pal = PALETTES[vis.palette]
  return pal ? Array.from({ length: n }, (_, i) => pal[i % pal.length]) : null
}
// x tick-label rotation: the angle (negative = tilt down-right, ggplot-style). CATEGORY labels get
// margins sized from their length (`rotatedXMargins`); `xRotMargin` is the trend line's fixed one —
// its x ticks are short numbers — scaled with the angle (0.5×base at 0° → 1×base at 45° → 1.5× at 90°).
const xTickRotate = (o: { rotateXAngle?: number }) => -(o.rotateXAngle ?? 45)

/**
 * Should this chart rotate its x tick labels — the user's setting, OR because they wouldn't fit?
 *
 * Long category labels ("B · Meandering") overlap into an unreadable smear at the default horizontal
 * angle. Rotating is the fix, but it changes a setting the user owns (`rotateXLabel`), so the caller
 * ALSO reports it: `_autoRotatedX` on the returned options → PlotChart → the panel's notice. Silently
 * overriding a control is the thing this avoids; see plots/autoOverride.ts.
 */
function resolveXRotation(labels: string[], o: BuildOpts): { rotate: boolean; auto: boolean } {
  if (o.rotateXLabel) return { rotate: true, auto: false }
  if (o.rotate) return { rotate: false, auto: false }        // flipped: categories are on Y, not X
  const auto = needsXRotation(labels, o.plotWidth ?? 0, s => textWidth(s, o.fontSize || 11))
  return { rotate: auto, auto }
}
const xRotMargin = (base: number, o: { rotateXAngle?: number }) =>
  Math.round(base * (0.5 + 0.5 * Math.abs(o.rotateXAngle ?? 45) / 45))

/**
 * The facet mode of a saved vis, migrating the legacy boolean.
 *
 * `facet` was a toggle whose `true` meant "one panel per series". Canvases persisted before the
 * mode existed still carry it, and a saved plot that silently un-facets on upgrade is exactly the
 * kind of regression nobody reports — so read the mode through here, never `vis.facetBy` directly.
 */
export function facetMode(v: Pick<VisProps, 'facetBy' | 'facet'> | null | undefined): 'none' | 'series' | 'image' {
  if (!v) return 'none'
  if (v.facetBy) return v.facetBy
  return v.facet ? 'series' : 'none'
}
/** Is there a facet channel at all? */
const faceted = (v: Pick<VisProps, 'facetBy' | 'facet'>) => facetMode(v) !== 'none'
/**
 * Does each panel hold exactly ONE series? True only when faceting BY SERIES — that is what lets the
 * position axis collapse to a single slot per panel. Faceting BY IMAGE puts several series in each
 * panel, so they still need distinct positions (and a real band scale) inside it; conflating the two
 * would stack every segmentation on top of itself at x=0.
 */
const facetSingle = (v: Pick<VisProps, 'facetBy' | 'facet'>) => facetMode(v) === 'series'
/** The value a mark's facet panel is keyed by, given the series key it already computed. */
const facetKeyOf = (v: Pick<VisProps, 'facetBy' | 'facet'>, s: PlotSeries, seriesKey: string) =>
  facetMode(v) === 'image' ? (s.uID ?? '') : seriesKey

/** The charts that draw a dot per value (and the cells under a SuperPlot's means). */
export const POINT_CHARTS: ReadonlySet<string> = new Set<ChartType>(['boxplot', 'strip'])

/** Raw points per series the box/strip charts draw while Subsample is on. The server strides them
 *  evenly over the sorted values (plot_data.jl `_downsample`), so the cloud keeps the distribution's
 *  shape; box stats, n and the group tests always use every cell. Drawing is ~8 µs a dot (SVG). */
export const SUBSAMPLE_POINTS = 500
/** The `maxPoints` a plot_data request sends: box/strip follow Subsample (0 = every point); any other
 *  chart sends none and keeps the server's default cap. */
export const maxPointsFor = (c: ChartType, v: Pick<VisProps, 'subsample'>): number | undefined =>
  POINT_CHARTS.has(c) ? (v.subsample === false ? 0 : SUBSAMPLE_POINTS) : undefined

export const defaultVis = (): VisProps => ({
  jitter: 'sina', pointSize: 2, pointOpacity: 0.5, colorData: true, superplot: true,
  legend: true, logScale: false, grid: false, rotateXLabel: false, rotateXAngle: 45, rotate: false, facetBy: 'none',
  yMin: '', yMax: '', palette: 'standard', userColors: '', title: '', labX: '', labY: '', fontSize: 11,
  heatmapScale: 'minmax', heatmapValues: false,
  statsEnabled: false, statsTest: 'auto', statsShowNs: false, statsUseStars: false, statsUseLetters: false,
  statsPaired: false,
})

/**
 * The SHARED fallback for a panel that has no vis of its own — `state.vis ?? DEFAULT_VIS`.
 *
 * Identity, not convenience. `defaultVis()` mints a new object per call, so a template-side
 * `st(c).vis ?? defaultVis()` handed a fresh `vis` prop to every panel on EVERY parent render. That
 * made the panel's `buildOpts` recompute, PlotChart re-render the whole SVG, and — because the render
 * reports its auto-overrides back up — the board write the readout, re-render, and start again:
 * "Maximum recursive updates exceeded". A slot only lacks `vis` when something other than the GUI
 * wrote it (`add_analysis_board` deliberately omits the bag — see app/src/analysis_board_spec.jl), so
 * the loop hit exactly the boards Claude authored.
 *
 * Frozen because it is shared: every write path already REPLACES the bag (`{...vis, ...patch}`), so
 * nothing mutates it in place, and freezing keeps it that way.
 *
 * Use this wherever the fallback is READ. Keep `defaultVis()` where a panel needs its OWN bag to
 * write into (new slot state, a spread base).
 */
export const DEFAULT_VIS: VisProps = Object.freeze(defaultVis())

export interface BuildOpts extends VisProps {
  darkTheme?: boolean                    // render-time: the app scheme on screen, false for every export
  chartType: ChartType
  byImage: boolean                       // cross-image per_image scope
  trackFamily?: boolean                  // the series are a track family's pops (`isTrackFamily`)
  normalize: boolean                     // frequency: proportion vs count
  errorMetric: 'sd' | 'sem' | 'ci95'     // bar error bars
  colorOf: (s: PlotSeries) => string     // series colour from the host
  nonNegative?: boolean                  // floor numeric error bars / whiskers at 0
  zeroLine?: boolean                     // a line at 0 on the measure axis, for a difference
  smooth?: number                        // trend line: rolling-mean window (1 = raw)
  trend?: boolean                        // render as a geom_smooth line over an ordered X (time series)
  interval?: boolean                     // trend line: draw the ±95% confidence ribbon
  // trend line: seconds-per-frame PER IMAGE, so the frame-index group levels are drawn as real
  // elapsed time. Per image because two movies can have different intervals. Undefined = leave the
  // axis in frames — set only when EVERY plotted image has a known interval (see utils/timeAxis.ts);
  // an unknown interval must not be silently rendered as 1 s/frame.
  timeScale?: Record<string, number>
  // Linked brushing subscribe-side (LINKED_BRUSHING_PLAN.md Option B, read side). Two shapes:
  //   • `Set<number>` — flat id match, used when the producer didn't know which source each id
  //     came from (Show button, MCP mark_*).
  //   • `Map<sourceKey, Set<number>>` — per-(uid, vn) match, used when the producer swept
  //     per-source groups (a brush on a pooled boxplot). Renderer keys on
  //     `${pointUid}|${pointVn} + pointId` so track_id=5 in segmentation B doesn't also
  //     light up track_id=5 in segmentation T (they're per-(image, segmentation) numeric spaces).
  // `null` / absent → idle state, no dimming (base opacity throughout). Sourced from the shared
  // `linkedSelection` store scope-matched against the response's `pointIdKind`.
  brushActiveIds?: Set<number> | Map<string, Set<number>> | null
  // Fallback imageUid for per-dot source tagging. Server-side, a plot that doesn't group by
  // image emits series with empty `uID` — every dot then carries pointUid="" and the per-source
  // key collapses to `|vn` (loses the image discriminator). For a single-image panel the panel
  // KNOWS the imageUid; passing it here lets the renderer stamp it on each dot so the (uid, vn)
  // key round-trips correctly with the bag's `perSource` written by the brush/click. Absent for
  // cross-image pooled plots — those need per-dot uids from the server, tracked separately.
  defaultImageUid?: string | null
}

// ── theme_classic look (ggplot) — applied as Plot top-level options ───────────────
const FONT = 'Helvetica, Arial, sans-serif'

// Measure rendered text width (memoised canvas) so margins fit labels exactly instead of guessing by
// char count (which over-reserved and left a gap). Falls back to a rough estimate outside the browser.
let _measCtx: CanvasRenderingContext2D | null = null
function textWidth(text: string, fontPx: number): number {
  if (typeof document === 'undefined') return text.length * fontPx * 0.55
  if (!_measCtx) _measCtx = document.createElement('canvas').getContext('2d')
  if (!_measCtx) return text.length * fontPx * 0.55
  _measCtx.font = `${fontPx}px ${FONT}`
  return _measCtx.measureText(text).width
}
/**
 * Left margin that fits the longest Y tick label exactly, in px.
 *
 * Used wherever CATEGORY labels sit on the Y axis: the heatmap (feature names) and any chart flipped
 * 90° (`vis.rotate`), where the series labels move from X to Y. Both used to guess — the heatmap at a
 * fixed 120 (which CLIPPED long feature names) and the flipped charts at a fixed 104 (which left a
 * wide empty gap for short ones like "T · 1"). Measuring is the fix for both directions, so it is one
 * helper rather than two constants. `+12` covers the tick mark and its gap; the clamp keeps a very
 * long label from eating the plot.
 */
export const Y_LABEL_MARGIN_MAX = 240
export function yLabelMargin(labels: readonly unknown[], fontPx: number): number {
  return Math.round(Math.min(Y_LABEL_MARGIN_MAX, Math.max(40, longestLabelPx(labels, fontPx) + 12)))
}
const longestLabelPx = (labels: readonly unknown[], fontPx: number) =>
  labels.reduce<number>((m, s) => Math.max(m, textWidth(String(s), fontPx)), 0)

/**
 * Margins for ROTATED x category labels, sized from the longest one (`rotatedXLayout`,
 * plots/axisLabelFit.ts) — the fixed per-chart bottom margin clipped long population paths. `minBottom`
 * is the chart's margin without labels to fit; `firstTickFrac` where its first category tick sits.
 */
export function rotatedXMargins(labels: readonly unknown[], o: Pick<BuildOpts, 'rotateXAngle' | 'fontSize' | 'plotWidth' | 'plotHeight' | 'labX'>,
                                minBottom: number, firstTickFrac: number) {
  const fs = o.fontSize || 11
  return rotatedXLayout(longestLabelPx(labels, fs), {
    angleDeg: o.rotateXAngle ?? 45, fontPx: fs, minBottom, minLeft: THEME.marginLeft,
    plotWidth: o.plotWidth, plotHeight: o.plotHeight, firstTickFrac, axisTitle: !!o.labX,
  })
}

/**
 * Shorten an axis's category tick labels past `maxPx` (middle ellipsis) and record the full ones on
 * `_tickTitles[axis]`, which PlotChart turns into a hover title on each shortened tick. The axis's own
 * `tickFormat` (a band axis maps index → label) runs first. No-op when everything fits.
 */
function fitAxisLabels(opts: Record<string, unknown>, axis: 'x' | 'y' | 'fx', labels: readonly unknown[],
                       maxPx: number, fontPx: number) {
  const fit = fitTickLabels(labels, maxPx, s => textWidth(s, fontPx))
  if (!fit.titles) return
  const ax = (opts[axis] ?? {}) as Record<string, unknown>
  const prev = ax.tickFormat
  opts[axis] = { ...ax, tickFormat: (d: unknown) =>
    fit.format(String(typeof prev === 'function' ? (prev as (d: unknown) => unknown)(d) : d)) }
  opts._tickTitles = { ...(opts._tickTitles as object ?? {}), [axis]: fit.titles }
}

/**
 * Facet (`fx`) headers through the SAME fit as the category ticks (#1770): each header is shortened to
 * its panel's band (`facetHeaderMaxPx`), full name on hover via `_tickTitles.fx`. Runs after every
 * margin is settled, since the band width depends on them. No-op when not faceted.
 */
export function fitFacetHeaders(opts: Record<string, unknown>, labels: readonly unknown[],
                                o: Pick<BuildOpts, 'plotWidth' | 'fontSize'>) {
  if (!opts.fx || !labels.length) return
  const fs = o.fontSize || 11
  // The headers are an axis IN the top margin, but the margin was sized for the legend/title overlay
  // only (12 px with neither) — so the header text was cut off at the top. Give it its own row below.
  opts.marginTop = Number(opts.marginTop ?? THEME.marginTop) + yTitleRoomPx(fs)   // one line + its gap
  const inner = (o.plotWidth ?? 0) - Number(opts.marginLeft ?? THEME.marginLeft)
                                   - Number(opts.marginRight ?? THEME.marginRight)
  fitAxisLabels(opts, 'fx', labels, facetHeaderMaxPx(inner, labels.length, fs), fs)
}
/**
 * Titles drawn INSIDE grid-facet cells (the track plots: a facet header is per column and can't name a
 * cell, so the title is a `Plot.text` mark at the cell's top-left, `dx` in). Same fit as a facet header:
 * `t` shortened to one cell, the full name kept on `full` for the mark's `title` (hover) channel.
 */
export function fitCellTitles<T extends { t: string }>(rows: readonly T[], innerWidth: number, cols: number,
                                                     fontPx: number, dx = 4): (T & { full: string })[] {
  const fit = fitTickLabels(rows.map(r => r.t), facetHeaderMaxPx(innerWidth, cols, fontPx) - dx,
                            s => textWidth(s, fontPx))
  return rows.map(r => ({ ...r, t: fit.format(r.t), full: r.t }))
}
/** The distinct facet-panel keys, in first-seen order (what Plot's `fx` domain holds). */
const facetLabels = (r: PlotDataResponse, o: BuildOpts, keyOf: (s: PlotSeries) => string) =>
  [...new Set(r.series.map(s => facetKeyOf(o, s, keyOf(s))))]

/**
 * Axis titles in Prism's layout (`AXIS_TITLE_STYLE`): the y title rotated, centred on the frame, LEFT
 * of the tick labels; the x title centred under the axis; no direction arrows. Plot's default put the
 * y title horizontally in the top margin ("↑ speed"), where wide tick labels ran into it and the legend
 * overlay sits, and it read differently from the x title.
 *
 * The left margin is the tick labels + their tick and padding + the title's room. The tick labels'
 * width is measured on the previous render (`o.yTickPx`); on the first pass the chart's own margin —
 * sized for its tick labels alone — stands in for it.
 */
export function fitAxisTitles<T extends Record<string, unknown> | null>(opts: T, o: { fontSize?: number; yTickPx?: number }): T {
  if (!opts) return opts
  const o2 = opts as Record<string, unknown>
  for (const k of ['x', 'y'] as const) o2[k] = { ...(o2[k] ?? {}) as object, ...AXIS_TITLE_STYLE }
  const y = o2.y as Record<string, unknown>
  if (y.axis === null || y.label === null || y.label === '') return opts
  const base = Number(o2.marginLeft ?? THEME.marginLeft)
  const tickRoom = o.yTickPx != null && o.yTickPx > 0 ? 3 + o.yTickPx + TICK_PAD_PX : base
  o2.marginLeft = Math.max(base, tickRoom + yTitleRoomPx(o.fontSize || 11))
  return opts
}

const THEME = {
  style: { background: PAPER, color: PAPER_INK, fontFamily: FONT, fontSize: '11px' },
  marginLeft: 56, marginBottom: 44, marginTop: 12, marginRight: 12,
}

// ── series key (which dimensions vary → label + colour grouping) ─────────────────
const pathOf = (s: PlotSeries) =>
  s.value_name && s.pop.startsWith(s.value_name + '/') ? s.pop.slice(s.value_name.length + 1) : s.pop

// Labels are population names, not gate paths: "gBT", not "qc/non-OTI/gBT" (`seriesPopLabels`,
// utils/popName.ts). `tracks` (a track plot, or a track family's pops): a `_tracked` series is labelled
// by the population it tracks.
function dimsOf(series: PlotSeries[], byImage: boolean, tracks = false) {
  const lp = seriesPopLabels(series.map(pathOf), tracks)
  return {
    label: (s: PlotSeries) => lp(pathOf(s)),
    img:  byImage && new Set(series.map(s => s.uID)).size > 1,
    seg:  new Set(series.map(s => s.value_name)).size > 1,
    path: new Set(series.map(s => pathOf(s))).size > 1,
    grp:  new Set(series.map(s => s.group ?? '')).size > 1,   // groupBy sub-axis (e.g. HMM state)
  }
}
function keyFor(s: PlotSeries, d: { img: boolean; seg: boolean; path: boolean; grp: boolean;
                                    label: (s: PlotSeries) => string }): string {
  const parts: string[] = []
  if (d.img) parts.push(s.uID ?? '')
  if (d.seg) parts.push(s.value_name)
  if (d.path) parts.push(d.label(s))
  if (d.grp) parts.push(s.group ?? '')
  return parts.length ? parts.join(' · ') : (d.label(s) || s.pop)
}

// colour scale {domain, range} from the series keys in first-appearance order. NB: no `legend` key —
// we never use Plot's inline legend (it wraps the svg in a <figure> whose swatch div eats height and
// clips the bottom axis in our fixed-height panels). PlotChart draws the legend as an absolute
// overlay instead, reading this scale's domain/range. See docs/PLOTS.md §0.
function colourScale(series: PlotSeries[], keyOf: (s: PlotSeries) => string,
                     colorOf: (s: PlotSeries) => string) {
  const seen = new Map<string, string>()
  for (const s of series) if (!seen.has(keyOf(s))) seen.set(keyOf(s), colorOf(s))
  return { domain: [...seen.keys()], range: [...seen.values()] }
}

// Legend that reflects the DISTINCT colours actually drawn. Series keys join the varying dims with
// " · " (image · segmentation · population); when several keys share one colour (e.g. the same
// population across images under the 'standard' palette), we collapse them to ONE entry labelled by
// the key parts COMMON to the group (so "img1 · _tracked / img2 · _tracked / …" → just "_tracked").
function dedupLegend(color: { domain: string[]; range: string[] }) {
  const groups = new Map<string, string[]>()                       // colour → member keys
  color.domain.forEach((k, i) => (groups.get(color.range[i]) ?? groups.set(color.range[i], []).get(color.range[i])!).push(k))
  const domain: string[] = [], range: string[] = []
  for (const [col, keys] of groups) {
    const parts = keys.map(k => k.split(' · '))
    const common = parts[0].filter(p => parts.every(ps => ps.includes(p)))
    domain.push(common.length ? common.join(' · ') : keys[0]); range.push(col)
  }
  return { domain, range }
}

// ── Gaussian KDE for the violin (downsampled raw points → smooth density curve) ───
// Silverman's rule-of-thumb bandwidth. Reference: Silverman, B.W. (1986) Density Estimation
// for Statistics and Data Analysis, eq. 3.31. Evaluated on a uniform grid over [min,max].
function kde(values: number[], gridN = 64): { v: number; d: number }[] {
  const xs = values.filter(v => Number.isFinite(v))
  const n = xs.length
  if (n < 2) return []
  const mean = xs.reduce((a, b) => a + b, 0) / n
  const sd = Math.sqrt(xs.reduce((a, b) => a + (b - mean) ** 2, 0) / (n - 1)) || 1e-9
  const sorted = [...xs].sort((a, b) => a - b)
  const iqr = sorted[Math.floor(0.75 * (n - 1))] - sorted[Math.floor(0.25 * (n - 1))]
  const h = 0.9 * Math.min(sd, (iqr || sd) / 1.349) * Math.pow(n, -1 / 5) || 1e-9
  const lo = sorted[0], hi = sorted[n - 1]
  const out: { v: number; d: number }[] = []
  for (let i = 0; i < gridN; i++) {
    const v = lo + (hi - lo) * (i / (gridN - 1))
    let s = 0
    for (const x of xs) { const u = (v - x) / h; s += Math.exp(-0.5 * u * u) }
    out.push({ v, d: s / (n * h * Math.sqrt(2 * Math.PI)) })
  }
  return out
}

// numeric formatter for tooltips
const fmt = (x: unknown) => (typeof x === 'number' && Number.isFinite(x)) ? (Math.abs(x) >= 1000 || (x !== 0 && Math.abs(x) < 0.01) ? x.toExponential(2) : x.toPrecision(4).replace(/\.?0+$/, '')) : ''

// A COUNT is not a measurement: `fmt` switches to exponential at 1000, so "59190 observed contacts"
// read as "5.92e+4" — precision notation for a number that is exact. Grouped integers instead.
export const fmtCount = (x: unknown) =>
  (typeof x === 'number' && Number.isFinite(x)) ? Math.round(x).toLocaleString('en-US') : ''

// PlotModule is the @observablehq/plot namespace (typed loosely to avoid pulling its types in).
type PlotModule = any   // eslint-disable-line @typescript-eslint/no-explicit-any

/**
 * Build an Observable Plot options object from the aggregated response. Returns null when there's
 * nothing to draw. The caller spreads in `width`/`height` and calls `Plot.plot(options)`.
 */
export function buildPlotOptions(Plot: PlotModule, r: PlotDataResponse, o: BuildOpts): object | null {
  if (!r) return null
  // matrix/heatmap is a pooled grid (cells, not series) — its own builder + theme, returned early so
  // none of the per-series colour-scale / measure-axis post-processing below applies.
  if (o.chartType === 'heatmap') return fitAxisTitles(buildHeatmap(Plot, r, o), o)
  // the HMM state-count comparison: curves of fit against K from the runs' fit records, no series
  if (o.chartType === 'elbow') return fitAxisTitles(buildHmmElbow(Plot, r, o), o)
  // the proximity profile as lines along the distance axis — reads the proximity matrix response
  if (o.chartType === 'wave') return fitAxisTitles(buildProximityWave(Plot, r, o), o)
  // a measure along the signed distance to a region edge: bands, not series positions
  if (o.chartType === 'edge') return buildEdgeProfile(Plot, r, o)   // fits its own titles + headers
  // how long bouts last: survival curves, not series positions
  if (o.chartType === 'survival') return buildBoutDuration(Plot, r, o)
  // time series (measure/count over an ordered column, e.g. t) → a geom_smooth line, not thousands
  // of bars/boxes.
  if (o.trend && r.groupBy) return fitAxisTitles(buildTrendLine(Plot, r, o), o)
  if (!r.series.length) return null
  // Faceting BY IMAGE moves the image out of the series key and onto the panel header, so what is
  // left — segmentation / population / group — becomes the colour and position INSIDE each panel.
  // Leaving `img` in would repeat it in every legend entry and give each panel a single series.
  const d = { ...dimsOf(r.series, o.byImage, r.granularity === 'track' || !!o.trackFamily),
              ...(facetMode(o) === 'image' ? { img: false } : {}) }
  const keyOf = (s: PlotSeries) => keyFor(s, d)
  let color = colourScale(r.series, keyOf, o.colorOf)
  // When sub-split by a groupBy column (e.g. HMM state) the levels have no population-manager colour,
  // so 'standard' would paint every level the same pop colour — fall back to distinct hues instead.
  // Gate on the series ACTUALLY varying by group (d.grp), not merely on r.groupBy being present: a
  // groupBy that yields one level per series (e.g. track measures come back with a groupBy set but
  // `group=""`) must keep the population colours, not get distinct hues (the "track measures show
  // red/green instead of the pop colours" bug).
  const groupColouring = d.grp && o.palette === 'standard'
  // …and when colour is the ONLY thing that says which bar is which (see COLOUR_IS_IDENTITY), two series
  // sharing a population colour are indistinguishable — the same pop across three images drew three
  // identical bars, and the deduped legend collapsed to one entry, so it was not drawn at all.
  const identityColouring = o.palette === 'standard' && COLOUR_IS_IDENTITY.has(o.chartType) && coloursCollide(color)
  // palette override (R adjustColors): assign palette/user/distinct colours by series order;
  // 'standard' keeps the population-manager colours from colorOf (consistent across images).
  if (groupColouring) {
    // split by a category: a LEVEL keeps one colour across populations (Directed is Directed in every
    // box) — its palette slot by the category rule. Position already says which population.
    const grpOf = new Map(r.series.map(s => [keyOf(s), s.group ?? '']))
    const cmap = categoryColours([...new Set(grpOf.values())], POPULATION_PALETTE)
    color = { ...color, range: color.domain.map(k => cmap.get(grpOf.get(k) ?? '') ?? NEUTRAL) }
  } else if (o.palette === 'user') {
    // user list, cycled by series order; an EMPTY list → everything grey (not the population colours)
    const pal = o.userColors.split(',').map(s => s.trim()).filter(Boolean)
    color = { ...color, range: color.domain.map((_, i) => pal.length ? pal[i % pal.length] : NEUTRAL) }
  } else if (identityColouring || (o.palette && o.palette !== 'standard')) {
    const pal = o.palette === 'distinct' ? distinctColors(color.domain.length)
      : identityColouring ? categoricalColours(color.domain.length)
      : (PALETTES[o.palette] ?? [])
    if (pal.length) color = { ...color, range: color.domain.map((_, i) => pal[i % pal.length]) }
  }
  const logY = o.logScale ? { type: 'log' as const } : {}

  let opts: Record<string, unknown> | null
  switch (o.chartType) {
    case 'histogram':  opts = histogram(Plot, r, o, keyOf, color); break
    case 'frequency':  opts = frequency(Plot, r, o, keyOf, color, 'group'); break
    case 'stacked':    opts = frequency(Plot, r, o, keyOf, color, 'stack'); break
    case 'stacked100': opts = frequency(Plot, r, o, keyOf, color, 'stack100'); break
    case 'bar':        opts = barChart(Plot, r, o, keyOf, color, logY); break
    case 'count':      opts = barChart(Plot, r, o, keyOf, color, logY); break   // # objects per series, drawn as bars
    case 'percent':    opts = barChart(Plot, r, o, keyOf, color, logY); break   // % positive of a 0/1 measure
    case 'boxplot':    opts = boxplot(Plot, r, o, keyOf, color, logY); break
    case 'violin':     opts = violin(Plot, r, o, keyOf, color, logY); break
    case 'strip':      opts = strip(Plot, r, o, keyOf, color, logY); break
    default:           opts = null
  }
  if (!opts) return null

  // theme_classic L-shaped axis lines (Observable Plot draws ticks/labels but no domain line) —
  // a single frame stroke on the left + bottom. `currentColor` picks up the theme ink. When FACETING
  // (small multiples), Plot repeats each frame PER facet, so the left anchor becomes a vertical divider
  // at every facet boundary — drop it and keep only the shared bottom baseline (the y-axis ticks still
  // render on the leftmost facet).
  if (Array.isArray(opts.marks)) {
    if (o.zeroLine) {
      const line = { stroke: 'currentColor', strokeOpacity: 0.5, strokeDasharray: '3,3' }
      ;(opts.marks as unknown[]).unshift(o.rotate ? Plot.ruleX([0], line) : Plot.ruleY([0], line))
    }
    (opts.marks as unknown[]).push(Plot.frame({ anchor: 'bottom', stroke: 'currentColor', strokeWidth: 1 }))
    // (a facet request on a chart that cannot facet draws one frame — it keeps its left axis line)
    if (!faceted(o) || NON_FACETING_CHARTS.has(o.chartType))
      (opts.marks as unknown[]).push(Plot.frame({ anchor: 'left', stroke: 'currentColor', strokeWidth: 1 }))
  }

  // ── generic post-process: layout / label / font knobs (R plotHelpers adjustments) ──
  // applied to the built scales so we don't thread them through every builder. The MEASURE axis is Y
  // for the distribution charts (X when rotated — coord_flip); the POSITION (series) axis is the
  // other. range/label(labY) target the measure axis; labX/rotate-X-labels target the position axis.
  const isDist = new Set<ChartType>(['boxplot', 'violin', 'strip', 'bar', 'count', 'percent']).has(o.chartType)
  // only the distribution charts flip: on any other chart `rotate` is a setting the rail does not offer
  // (plots/plotControls.ts), and a stale one left over from another plot must change nothing
  const flip = isDist && !!o.rotate
  const measAxis = flip ? 'x' : 'y'
  const posAxis = measAxis === 'y' ? 'x' : 'y'

  // measure-axis range: default INCLUDE 0 (R expand_limits(y=0)) for non-negative, non-log charts;
  // a blank bound is filled from the data extent (so min-only or max-only works); +5% headroom on top.
  const ext = drawnExtent(r, o)
  const uMin = parseFloat(o.yMin), uMax = parseFloat(o.yMax)
  const hasUser = hasUserRange(o)
  let measDomain: number[] | null = null
  if (ext && isDist) {
    measDomain = distDomain(ext, o)
  } else if (hasUser) {
    // count/proportion charts (frequency, histogram, …) auto-scale their Y — but still HONOUR an explicit
    // yMin/yMax. The extent fills only a blank side (both sides given → used verbatim), and it is what
    // these charts DRAW — bin counts, category values, stack totals — not the series `value` they do not
    // carry: reading `value` left the range ignored on every real histogram / frequency / stacked chart.
    const bext = binnedExtent(r, o) ?? ext
    const lo = Number.isFinite(uMin) ? uMin : (o.nonNegative || !bext ? 0 : bext.min)
    const hi = Number.isFinite(uMax) ? uMax : (bext ? bext.max * 1.05 : NaN)
    if (hi > lo) measDomain = [lo, hi]
  }
  opts[measAxis] = { ...(opts[measAxis] as object ?? {}), grid: o.grid,
                     ...(o.labY ? { label: o.labY } : {}), ...(measDomain ? { domain: measDomain } : {}) }
  // the position axis carries the SERIES labels — long ones overlap unless rotated. `resolveXRotation`
  // honours the user's setting first and otherwise rotates only when they genuinely don't fit, reporting
  // it on `_autoRotatedX` so the panel can say a setting was adjusted (see plots/autoOverride.ts).
  const posLabels = seriesIndex(r, keyOf).labels
  const xrot = resolveXRotation(posLabels, flip === !!o.rotate ? o : { ...o, rotate: flip })
  ;(opts as Record<string, unknown>)._autoRotatedX = xrot.auto
  opts[posAxis] = { ...(opts[posAxis] as object ?? {}), grid: o.grid,
                    ...(o.labX ? { label: o.labX } : {}),
                    ...(xrot.rotate ? { tickRotate: xTickRotate(o) } : {}) }
  // room for rotated x labels (else clipped by the panel border); room for series labels on Y when flipped
  // sized from the longest label and capped; past the cap the labels are shortened (full on hover).
  // A series-faceted chart has no position axis (the labels are the facet headers).
  if (xrot.rotate) {
    const lay = rotatedXMargins(posLabels, o, THEME.marginBottom, 0.6 / (posLabels.length + 0.2))
    opts.marginBottom = lay.marginBottom
    opts.marginLeft = Math.max(Number(opts.marginLeft ?? THEME.marginLeft), lay.marginLeft)
    if (!facetSingle(o)) fitAxisLabels(opts, posAxis, posLabels, lay.maxLabelPx, o.fontSize || 11)
  }
  // flipped: the SERIES labels move to Y, so fit the margin to them instead of reserving a fixed 104px
  // (short labels like "T · 1" left a wide empty gap on the left) — same helper as the heatmap. Past
  // its cap they are shortened, not clipped.
  if (flip) {
    opts.marginLeft = yLabelMargin(posLabels, o.fontSize || 11)
    if (!facetSingle(o)) fitAxisLabels(opts, posAxis, posLabels, Y_LABEL_MARGIN_MAX - 12, o.fontSize || 11)
  }
  // NB: the title is drawn by PlotChart as an overlay (NOT `opts.title`) — Plot's title forces an
  // HTML <figure> wrapper that re-clips the bottom axis and inherits the app's text colour.
  // dark theme: flip the ground + ink. All builder ink is `currentColor`, so setting style.color
  // carries the axes/box/median/mean/whiskers; box fills come from the (palette) colour scale.
  const { ink: fg, ground: bg } = plotTheme(!!o.darkTheme)
  opts.style = { ...(opts.style as object ?? {}), fontSize: `${o.fontSize || 11}px`, color: fg, background: bg }

  // the y title's room on the left — before anything below reads the margins (facet headers, stats band)
  fitAxisTitles(opts, o)

  // legend reflects the DISTINCT colours drawn (deduped) — PlotChart reads `_legend` for the overlay.
  // A stacked chart's fill is the CATEGORY, so its legend is the category scale the builder set.
  const legend = STACKED_CHARTS.has(o.chartType) ? (opts.color as { domain: string[]; range: string[] })
    : dedupLegend(color)
  ;(opts as Record<string, unknown>)._legend = legend
  const legendN = legend.domain.length

  // Reserve top headroom for the overlay legend (top-right) and/or title (top-left) so they float
  // above the data instead of covering it — the plot area starts below them.
  opts.marginTop = legendTopPad(legendN, o)
  // grouped frequency facets by CATEGORY whatever the facet mode; the others by `fkey`
  fitFacetHeaders(opts, o.chartType === 'frequency' ? (r.categories ?? [])
    : faceted(o) && !NON_FACETING_CHARTS.has(o.chartType) ? facetLabels(r, o, keyOf) : [], o)

  // Reserve the stats annotations' pixel band above the data, now that the margins — and so the measure
  // axis's length in pixels — are final. An explicit user maximum is honoured as given.
  const band = isDist ? statsBandPx(r, o) : 0
  if (band > 0 && ext && measDomain && !Number.isFinite(uMax)) {
    const num = (k: string, d: number) => Number(opts![k] ?? d)
    let axisPx = o.rotate
      ? (o.plotWidth || 400) - num('marginLeft', THEME.marginLeft) - num('marginRight', THEME.marginRight)
      : (o.plotHeight || 300) - num('marginTop', THEME.marginTop) - num('marginBottom', THEME.marginBottom)
    // side-by-side facets split the width, so a rotated chart's measure axis is one panel: a band
    // `step` wide less Plot's inner facet padding (the same band arithmetic as facetHeaderMaxPx)
    if (o.rotate && faceted(o)) {
      const n = Math.max(1, facetLabels(r, o, keyOf).length)
      axisPx = axisPx / Math.max(1, n - FACET_PADDING_INNER) * (n > 1 ? 1 - FACET_PADDING_INNER : 1)
    }
    const dom = reserveStatsBand(measDomain, ext.max, band, axisPx, !!o.logScale)
    opts[measAxis] = { ...(opts[measAxis] as object), domain: dom }
  }
  return Object.assign(opts, userRangeClip(o))
}

/** Y min / Y max cut the measure axis, and Plot does not clip marks to it: a bar, box, whisker or area
 *  past the range drew on over the margin, the tick labels and the legend. With a user range set every
 *  data mark clips to the frame — Plot's plot-level default, which its axes and frames opt out of. */
export const userRangeClip = (o: Pick<BuildOpts, 'yMin' | 'yMax'>): { clip?: true } =>
  hasUserRange(o) ? { clip: true } : {}
const hasUserRange = (o: Pick<BuildOpts, 'yMin' | 'yMax'>) =>
  Number.isFinite(parseFloat(o.yMin)) || Number.isFinite(parseFloat(o.yMax))

// what the binned / categorical charts draw on the measure axis: histogram bin counts, a category's
// value (count or share), a stacked bar's total; a 100%-stacked bar always runs 0…1
function binnedExtent(r: PlotDataResponse, o: Pick<BuildOpts, 'chartType'>): { min: number; max: number } | null {
  if (o.chartType === 'stacked100') return { min: 0, max: 1 }
  if (!STACKED_CHARTS.has(o.chartType) && o.chartType !== 'histogram' && o.chartType !== 'frequency') return null
  let lo = Infinity, hi = -Infinity
  const upd = (v: number) => { if (Number.isFinite(v)) { if (v < lo) lo = v; if (v > hi) hi = v } }
  for (const s of r.series) {
    const vs = (o.chartType === 'histogram' ? s.counts : (s.values ?? s.counts)) ?? []
    if (STACKED_CHARTS.has(o.chartType)) upd(vs.reduce((a, v) => a + (Number.isFinite(v) ? v : 0), 0))
    else vs.forEach(upd)
  }
  return Number.isFinite(lo) ? { min: Math.min(0, lo), max: hi } : null
}

// ── matrix / heatmap (Plot.cell) ──────────────────────────────────────────────────
// One pooled grid: xLabels × yLabels. PROFILE (measures × category) ports the old R heat plots
// (behaviourDTx.Rmd / plotHeatmaps.R): each FEATURE (row) is min-max rescaled to [0,1] and shown on a
// sequential viridis scale (`heatmapScale='minmax'`, the default) — a clean per-feature "low→high
// across clusters" readout with a 0–1 colourbar. `heatmapScale='zscore'` instead keeps the raw
// (server-standardised) values on a diverging RdBu pivoted at 0 ("above/below the row mean"). NB the
// two agree on ordering — z-score is a positive affine per-row transform, so rescaling z-scores per
// row gives the same [0,1] as rescaling the raw means; minmax works regardless of the fetch's zscore
// flag. CROSSTAB (transition matrix) keeps viridis over the data range.
// In-cell value text is off by default for profile (matches R) and on for crosstab; `heatmapValues`
// overrides. The continuous colour legend is stashed in `_colorLegend` for PlotChart to draw.
function buildHeatmap(Plot: PlotModule, r: PlotDataResponse, o: BuildOpts): Record<string, unknown> | null {
  const cells = (r.cells ?? []).filter(c => Number.isFinite(c.value))
  if (!cells.length) return null
  const { ink: fg, ground: bg } = plotTheme(!!o.darkTheme)
  // THREE modes, not two. `interaction` was falling into the profile branch (`!== 'crosstab'`), which
  // per-row min-max rescales every row to [0,1] on viridis — and that destroys a LOG-ODDS matrix: the
  // sign disappears, so association (+) and avoidance (−) get colours that only say "biggest/smallest
  // in this row". A signed effect size has to be DIVERGING and pivoted at 0, with a symmetric domain so
  // +0.6 and −0.6 read equally strongly. Rescaling is right for a profile (differently-scaled features
  // per row); it is wrong for anything already on a common, signed scale.
  // a run-backed grid (interaction log-odds, proximity log2 enrichment) is a signed effect size
  const interaction = isRunMatrixMode(r.matrixMode)
  // a composition's log2 enrichment is signed like a log-odds: diverging, symmetric about 0
  const enrichment = r.matrixMode === 'composition' && r.normalize === 'enrichment'
  const signed = interaction || enrichment
  const profile = !signed && r.matrixMode !== 'crosstab' && r.matrixMode !== 'composition'
  const useMinmax = profile && (o.heatmapScale ?? 'minmax') === 'minmax'
  const diverging = signed || (profile && !useMinmax)   // log-odds / enrichment / z-score → diverging RdBu
  const valLabel = r.valueLabel ?? 'value'
  // per-feature (row) min-max → [0,1] (rescaleRows01, tested in utils); attach as `norm` on a COPY so
  // the fill uses it while the tooltip/label still read the original value, and r.cells is untouched.
  const drawCells: (MatrixCell & { norm?: number })[] = useMinmax
    ? rescaleRows01(cells).map((norm, i) => ({ ...cells[i], norm }))
    : cells
  const fillCh = useMinmax ? 'norm' : 'value'
  // colour scale: minmax → viridis over a fixed [0,1] (no legend title, like the R heat plots);
  // z-score → diverging RdBu pivoted at 0; crosstab → sequential viridis over the data range.
  const vals = cells.map(c => c.value)
  // symmetric about 0 so equal magnitudes of association / avoidance are equally saturated. Explicit
  // rather than relying on Plot's diverging default, and floored so an all-zero matrix still renders.
  const absMax = Math.max(1e-9, ...vals.map(v => Math.abs(v)))
  const colorScale: Record<string, unknown> = useMinmax
    ? { scheme: 'viridis', domain: [0, 1] }
    : diverging
      ? { scheme: 'rdbu', pivot: 0, reverse: true, label: valLabel,
          ...(signed ? { domain: [-absMax, absMax] } : {}) }
      : { scheme: 'viridis', label: valLabel, domain: [Math.min(...vals), Math.max(...vals)] }
  // contrast ink for the value text: for viridis, light cells (high end) get dark text. Cheap split
  // at the scale midpoint (good enough — the labels are a readout, not a precise encoding).
  const lo = Math.min(...vals), hi = Math.max(...vals), mid = (lo + hi) / 2
  const textInk = (c: { value: number; norm?: number }) =>
    diverging ? PAPER_INK : useMinmax ? ((c.norm ?? 0) > 0.5 ? PAPER_INK : PLOT_INK_DARK) : (c.value > mid ? PAPER_INK : PLOT_INK_DARK)
  // Rotate 90° transposes the grid: the rows (features / `from`) run along X, the columns along Y. Only
  // the channels and domains swap — the cells, the per-row rescale and the tooltips stay keyed by the
  // data's own x/y. The flipped column order is the unflipped top→bottom order, read left→right.
  const flip = !!o.rotate
  const cx = flip ? 'y' : 'x', cy = flip ? 'x' : 'y'
  const colLabels = flip ? [...(r.yLabels ?? [])].reverse() : (r.xLabels ?? [])
  const rowLabels = flip ? (r.xLabels ?? []) : [...(r.yLabels ?? [])].reverse()   // first row at the top
  // profile heatmaps blank the category axis title (R uses xlab("")/ylab("")); crosstab keeps to/from.
  const xLab = r.matrixMode === 'crosstab' ? (flip ? 'from' : 'to') : null
  const yLab = r.matrixMode === 'crosstab' ? (flip ? 'to' : 'from') : null
  // on by default wherever the NUMBER is the readout: a transition rate, and a log-odds (a 2×2 or 3×3
  // interaction matrix has room, and the effect size is what the user came for)
  const showValues = o.heatmapValues ?? (r.matrixMode === 'crosstab' || r.matrixMode === 'composition' || interaction)
  // tile border: white (R's geom_tile colour="white") — a thin gap that reads on both the dark ground
  // and the white export; never black (that framed every cell too heavily).
  const tileStroke = WHITE
  // the star ladder comes from the server (one ladder, shared with the hypothesis tests)
  const valFmt = (c: MatrixCell) =>
    interaction && c.significance ? `${fmt(c.value)} ${c.significance}` : fmt(c.value)
  const tip = (c: MatrixCell) =>
    `${r.matrixMode === 'crosstab' ? `${c.y} → ${c.x}` : `${c.y} · ${c.x}`}\n${valLabel}: ${fmt(c.value)}` +
    (c.count != null ? `\n${r.matrixMode === 'proximity' || r.matrixMode === 'composition' ? 'cells' : 'observed'} ${fmtCount(c.count)}`
      : c.n != null ? `\nn ${fmtCount(c.n)}` : '') +
    (c.nImages != null ? `\nmean of ${c.nImages} image${c.nImages === 1 ? '' : 's'}` : '') +
    // z and p were already on the wire and shown NOWHERE — the permutation test is the reason to
    // trust the effect size, so it belongs next to it
    (c.zScore != null ? `\nz ${fmt(c.zScore)}` : '') +
    (c.pValue != null ? `\n${formatPValue(c.pValue)}${c.significance ? ` ${c.significance}` : ''}` : '')
  // reserve a top band for the colour-ramp legend (drawn top-right as an overlay) so it never covers
  // the top row of cells — and a touch more when a title (top-left) shares the band. The estimate
  // (~30 px) was hard-coded and drifted below the actual rendered legend once its tick labels wrap
  // or the font ticked up, at which point the ramp overlaid the top row (asphericity in the report).
  // PlotChart measures the legend post-render and passes `legendHeight` back for a corrective pass —
  // use it when present, same policy as `legendTopPad`.
  const measuredLeg = o.legend && o.legendHeight && o.legendHeight > 0
    ? Math.ceil(o.legendHeight) + LEGEND_GAP : 0
  const legendPad = o.legend ? Math.max(measuredLeg, 38) : 8
  const topPad = o.title ? Math.max(legendPad, TITLE_PAD + 10) : legendPad
  // left margin fits the longest y tick label (feature names like "live.track.meanTurningAngle" were
  // clipped at a fixed 120). MEASURE the rendered width so it fits exactly (a char-count estimate
  // over-reserved → a big left gap); +12 for the tick mark + gap, clamped so it never eats the plot.
  const marginLeft = yLabelMargin(rowLabels, o.fontSize || 11)
  // the column labels are population / category names — same overlap problem, same resolver. The bands
  // start after marginLeft, so that is what's reserved. `rotate` here transposes the grid (above); it
  // must not reach the resolver, where it would switch the column-label auto-rotation off.
  const xrot = resolveXRotation(colLabels.map(String),
                                { ...o, rotate: false, plotWidth: Math.max(0, (o.plotWidth ?? 0) - marginLeft + 60) })
  const opts: Record<string, unknown> = {
    // tight margins (R heat plots are compact — fig.height 2 × width 4)
    ...THEME, marginLeft, marginBottom: 48, marginTop: topPad, marginRight: 8,
    style: { background: bg, color: fg, fontFamily: FONT, fontSize: `${o.fontSize || 11}px` },
    x: { domain: colLabels, label: o.labX || xLab, tickRotate: xrot.rotate ? xTickRotate(o) : 0 },
    y: { domain: rowLabels, label: o.labY || yLab },
    color: colorScale,
    marks: [
      Plot.cell(drawCells, { x: cx, y: cy, fill: fillCh, inset: 0.5, stroke: tileStroke, strokeWidth: 0.5,
                         title: tip, tip: true }),
      ...(showValues
        ? [Plot.text(drawCells, { x: cx, y: cy, text: valFmt, fill: textInk, fontSize: Math.max(8, (o.fontSize || 11) - 2) })]
        : []),
      // theme_classic L-shaped axis: a black (theme-ink) line on the left + bottom, matching the other
      // charts (Observable Plot draws ticks/labels but no domain line for band scales).
      Plot.frame({ anchor: 'bottom', stroke: 'currentColor', strokeWidth: 1 }),
      Plot.frame({ anchor: 'left', stroke: 'currentColor', strokeWidth: 1 }),
    ],
  }
  // the column bands are equal (Plot's default 0.1 padding), so the first tick sits ~half a band in
  const xLabels = colLabels
  if (xrot.rotate) {
    const lay = rotatedXMargins(xLabels, { ...o, plotWidth: Math.max(0, (o.plotWidth ?? 0) - marginLeft + THEME.marginLeft) },
                                48, xLabels.length ? 0.5 / xLabels.length : 0)
    opts.marginBottom = lay.marginBottom
    opts.marginLeft = Math.max(marginLeft, lay.marginLeft)
    fitAxisLabels(opts, 'x', xLabels, lay.maxLabelPx, o.fontSize || 11)
  }
  fitAxisLabels(opts, 'y', rowLabels, Y_LABEL_MARGIN_MAX - 12, o.fontSize || 11)
  ;(opts as Record<string, unknown>)._autoRotatedX = xrot.auto
  // a region-edge proximity run: mark the edge (0) between the last inside and the first outside column.
  // A band scale has no position between bands, so the rule sits on the first outside column, shifted
  // half a step left (Plot's default band padding 0.1: step = width / (n + 0.1)).
  const firstOut = (r.bandLo ?? []).findIndex(v => typeof v === 'number' && v >= 0)
  if (r.signed && !flip && firstOut > 0 && o.plotWidth) {
    const w = o.plotWidth - (opts.marginLeft as number) - (opts.marginRight as number)
    const step = w / (colLabels.length + 0.1)
    ;(opts.marks as unknown[]).push(Plot.ruleX([colLabels[firstOut]], { dx: -step / 2, stroke: 'currentColor', strokeWidth: 1.5 }))
  }
  // continuous legend (PlotChart draws it as an overlay, reading `_colorLegend`)
  ;(opts as Record<string, unknown>)._colorLegend = { color: colorScale }
  return opts
}

// LOESS (local linear regression, degree 1, tricube weights) — the smoother ggplot's geom_smooth uses
// by default. Evaluated at `grid` x's over data (xs, ys); returns the fitted value AND the standard
// error of the fit at each grid point (from the local "hat" weights l: se = σ·‖l‖, with σ² a lag-1
// first-difference noise estimate — no O(n²) refit). `span` ∈ (0,1] is the fraction of points in each
// local window. The se widens where data is sparse (window edges) — the geom_smooth ribbon shape.
function loess(xs: number[], ys: number[], grid: number[], span: number): { y: number; se: number }[] {
  const n = xs.length
  const q = Math.max(2, Math.min(n, Math.ceil(span * n)))
  let dsum = 0, dn = 0
  for (let i = 1; i < n; i++) { const dd = ys[i] - ys[i - 1]; dsum += dd * dd; dn++ }
  const sigma2 = dn ? dsum / (2 * dn) : 0                 // Var(lag-1 diff)/2 ≈ residual variance
  return grid.map(x0 => {
    const dist = xs.map(x => Math.abs(x - x0))
    const dmax = [...dist].sort((a, b) => a - b)[Math.min(q - 1, n - 1)] || 1e-9
    let Sw = 0, Swx = 0, Swxx = 0, Swy = 0, Swxy = 0
    const wv = new Array<number>(n)
    for (let i = 0; i < n; i++) {
      const u = dist[i] / dmax, w = u < 1 ? (1 - u * u * u) ** 3 : 0
      wv[i] = w
      if (!w) continue
      Sw += w; Swx += w * xs[i]; Swxx += w * xs[i] * xs[i]; Swy += w * ys[i]; Swxy += w * xs[i] * ys[i]
    }
    const det = Sw * Swxx - Swx * Swx
    let y0: number, l2 = 0
    if (Sw === 0) { y0 = NaN }
    else if (Math.abs(det) < 1e-12) {                    // degenerate (all x equal in window) → weighted mean
      y0 = Swy / Sw
      for (let i = 0; i < n; i++) if (wv[i]) { const li = wv[i] / Sw; l2 += li * li }
    } else {
      const b = (Sw * Swxy - Swx * Swy) / det, a = (Swy - b * Swx) / Sw
      y0 = a + b * x0
      const c1 = Swxx - x0 * Swx, c2 = x0 * Sw - Swx
      for (let i = 0; i < n; i++) if (wv[i]) { const li = wv[i] * (c1 + xs[i] * c2) / det; l2 += li * li }
    }
    return { y: y0, se: Math.sqrt(sigma2 * l2) }
  })
}

// ── time-series trend line, geom_smooth-style (Plot.line + optional Plot.areaY) ──────
// A measure (mean per group) or count grouped by an ORDERED column (t) → ONE line per series
// (image·segmentation·population), so a timecourse with thousands of frames reads as a curve, not
// thousands of bars/boxes. The group level is the X axis; `s.value` is the per-group aggregate
// (count, or the mean from the `bar` aggregation).
//
// Like ggplot's geom_smooth (method "loess"), each series is fitted with LOESS and drawn as the fitted
// CURVE plus — when `o.interval` — a shaded ±95% confidence ribbon of the FIT (ŷ ± 1.96·se). The line
// is the model, not the raw values. `o.smooth` is the span as a percentage of points (geom_smooth's
// `span`). One line per image/segmentation, coloured distinctly so per-image series are separable
// (population colours collide when the same pop spans several images).
function buildTrendLine(Plot: PlotModule, r: PlotDataResponse, o: BuildOpts): Record<string, unknown> | null {
  if (!r.series.length) return null
  // group level → X axis, not a series. Faceting BY IMAGE additionally lifts the image onto the panel
  // header, so each panel holds that movie's curves (one per segmentation/population) — which is the
  // point: five movies × two segmentations is ten overlaid LOESS curves on one axis otherwise.
  const d = { ...dimsOf(r.series, o.byImage, r.granularity === 'track' || !!o.trackFamily), grp: false,
              ...(facetMode(o) === 'image' ? { img: false } : {}) }
  const keyOf = (s: PlotSeries) => keyFor(s, d)
  let color = colourScale(r.series, keyOf, o.colorOf)
  // distinguish lines: if population colours collide (same pop across images) or a non-standard palette
  // is picked, assign distinct hues per line key.
  const collide = coloursCollide(color)
  if (o.palette === 'user') {
    const pal = o.userColors.split(',').map(s => s.trim()).filter(Boolean)
    color = { ...color, range: color.domain.map((_, i) => pal.length ? pal[i % pal.length] : NEUTRAL) }
  } else if (collide || (o.palette && o.palette !== 'standard')) {
    const pal = (o.palette && o.palette !== 'standard' && o.palette !== 'distinct') ? (PALETTES[o.palette] ?? []) : []
    const hues = pal.length ? color.domain.map((_, i) => pal[i % pal.length])
      : o.palette === 'distinct' ? distinctColors(color.domain.length) : categoricalColours(color.domain.length)
    color = { ...color, range: hues }
  }
  // keyed by SERIES; each entry remembers its facet panel too, since the map key alone can't say
  // which image a series came from once the image is out of the key (facet-by-image).
  const lines = new Map<string, { fkey: string; pts: { x: number; y: number }[] }>()
  for (const s of r.series) {
    // the group level is a FRAME INDEX; `timeScale` (when every image's interval is known) turns it
    // into elapsed SECONDS, per image — two movies at different intervals must not share one factor
    const perFrame = o.timeScale ? (o.timeScale[s.uID ?? ''] ?? NaN) : 1
    const x = Number(s.group) * perFrame, y = Number(s.value)
    if (!Number.isFinite(x) || !Number.isFinite(y)) continue
    const k = keyOf(s)
    const e = lines.get(k) ?? lines.set(k, { fkey: facetKeyOf(o, s, k), pts: [] }).get(k)!
    e.pts.push({ x, y })
  }
  // seconds → the unit that reads (min for a 45-min movie): rescaled BEFORE the fit, which is
  // unaffected — LOESS neighbourhoods are a fraction of the points, not a width in x
  let xMax = 0
  for (const e of lines.values()) for (const p of e.pts) if (p.x > xMax) xMax = p.x
  const tu = timeAxisUnit(o.timeScale ? xMax : 0)
  if (o.timeScale && tu.perUnit !== 1) for (const e of lines.values()) for (const p of e.pts) p.x /= tu.perUnit
  const span = Math.min(1, Math.max(0.05, (o.smooth ?? 30) / 100)), floor = o.nonNegative && !o.logScale
  const fit: { series: string; fkey: string; x: number; y: number; lo: number; hi: number }[] = []
  let hi = 0
  for (const [k, { fkey, pts }] of lines) {
    pts.sort((a, b) => a.x - b.x)
    const xs = pts.map(p => p.x), ys = pts.map(p => p.y)
    const x0 = xs[0], x1 = xs[xs.length - 1]
    // evaluate the fit on a grid across the x-range (≤120 points — a smooth curve, cheap to render)
    const m = Math.max(2, Math.min(120, xs.length))
    const grid = xs.length <= m ? xs.slice() : Array.from({ length: m }, (_, i) => x0 + (x1 - x0) * i / (m - 1))
    loess(xs, ys, grid, span).forEach((p, i) => {
      if (!Number.isFinite(p.y)) return
      // The LINE here is a FITTED value, not a measured one — unlike every other chart on this canvas,
      // where the point estimate comes straight from the aggregator and only the error BAR can run
      // past zero (hence the `floor` on `lo` alone). Local-linear LOESS overshoots at a cliff: a count
      // crashing to 0 gives the local window a steep negative slope and the fit extrapolates straight
      // through it, so a COUNT was drawn NEGATIVE — then clipped by the y scale's 0 floor, which reads
      // as the line mysteriously leaving the plot and coming back. Floor the fit itself, and centre the
      // ribbon on what is actually drawn (flooring only `lo` left the band and the line disagreeing).
      const y = floor ? Math.max(0, p.y) : p.y
      const lo = floor ? Math.max(0, y - 1.96 * p.se) : y - 1.96 * p.se, up = y + 1.96 * p.se
      if ((o.interval ? up : y) > hi) hi = o.interval ? up : y
      fit.push({ series: k, fkey, x: grid[i], y, lo, hi: up })
    })
  }
  if (!fit.length) return null
  const { ink: fg, ground: bg } = plotTheme(!!o.darkTheme)
  const yhi = o.logScale ? hi : hi * 1.05
  // auto: 0 (1 on log) … the curve's top; Y min / Y max replace either side — the measure-axis rule the
  // distribution charts use, so a fraction can be read on 0…1 rather than 0…0.65
  const autoLo = o.logScale ? 1 : 0
  const yDomain = distDomain({ min: autoLo, max: hi }, { ...o, nonNegative: true }) ?? [autoLo, yhi > 0 ? yhi : 1]
  const legend = dedupLegend(color)
  const legendN = legend.domain.length
  const topPad = legendTopPad(legendN, o)
  // with Fraction on, the count aggregation returns each bucket's SHARE of its series' total — so the
  // axis runs 0…~0.03, and calling that "count" reads as a broken count rather than a proportion
  const base = r.chartType === 'count'
    ? (r.normalize && r.normalize !== 'none' ? 'fraction' : 'count')
    : (r.measure ?? 'value')
  const f = fxCh(o)                       // facet channel (rows carry `fkey`); {} when not faceting
  const marks: unknown[] = []
  if (o.interval) marks.push(
    Plot.areaY(fit, { x: 'x', y1: 'lo', y2: 'hi', fill: 'series', z: 'series', fillOpacity: 0.15, ...f }))
  marks.push(
    Plot.line(fit, { x: 'x', y: 'y', stroke: 'series', z: 'series', strokeWidth: 2, ...f }),
    // Plot repeats a frame per facet, so the left anchor becomes a divider at every panel boundary
    // (same reason the distribution charts drop it) — keep only the shared bottom baseline.
    ...(faceted(o) ? [] : [Plot.frame({ anchor: 'left', stroke: 'currentColor', strokeWidth: 1 })]),
    Plot.frame({ anchor: 'bottom', stroke: 'currentColor', strokeWidth: 1 }),
  )
  const opts: Record<string, unknown> = {
    // a user Y range clips the line/ribbon to the frame — the same plot-level clip every other chart uses
    ...THEME, color, marginTop: topPad, ...userRangeClip(o),
    style: { background: bg, color: fg, fontFamily: FONT, fontSize: `${o.fontSize || 11}px` },
    // "Time (<unit>)" only when the frames were actually converted — otherwise the axis IS the frame
    // index and must keep saying so rather than implying a unit it doesn't have
    x: { label: o.labX || (o.timeScale ? `Time (${tu.unit})` : frameAxisLabel(r.groupBy)), grid: o.grid,
         ...(o.rotateXLabel ? { tickRotate: xTickRotate(o) } : {}) },
    y: { label: o.labY || `${base} (loess)`, grid: o.grid,
         ...(o.logScale ? { type: 'log' } : {}), domain: yDomain },
    ...fxScale(o),
    marks,
  }
  if (o.rotateXLabel) opts.marginBottom = xRotMargin(64, o)
  ;(opts as Record<string, unknown>)._legend = legend
  fitFacetHeaders(opts, [...new Set(fit.map(p => p.fkey))], o)
  return opts
}

// ── Proximity wave (docs/todo/SPATIAL_WAVES_PLAN.md, Decision 2) ─────────────────
// One line + dots per population along the distance axis, the values as the run recorded them (no
// smoothing: a fitted curve would move the peak the wave statistics report). On a region-edge run the
// inside (x < 0) is shaded and the edge drawn at 0. Rows: utils/proximityWave.ts.
function buildProximityWave(Plot: PlotModule, r: PlotDataResponse, o: BuildOpts): Record<string, unknown> | null {
  // a board saved on density, now drawing a run with no band areas, falls back to share
  const want: WaveValue = o.waveValue ?? 'share'
  const value: WaveValue = waveValues(r).includes(want) ? want : 'share'
  const rows = waveRows(r, value)
  if (!rows.length) return null
  const { ink: fg, ground: bg } = plotTheme(!!o.darkTheme)
  const domain = [...new Set(rows.map(p => p.pop))]
  // the run's populations are not picker series (a proximity row is a run's population name), so
  // they take distinct hues in the run's order
  const color = { domain, range: categoricalColours(domain.length) }
  const inside = insideExtent(rows, r)
  const marks: unknown[] = []
  if (inside) marks.push(Plot.rectX([{ x1: inside[0], x2: inside[1] }], { x1: 'x1', x2: 'x2', fill: 'currentColor', fillOpacity: 0.07 }))
  if (r.signed) marks.push(Plot.ruleX([0], { stroke: 'currentColor', strokeWidth: 1, strokeDasharray: '3,3' }))
  if (value === 'log2Enrichment') marks.push(Plot.ruleY([0], { stroke: 'currentColor', strokeOpacity: 0.4 }))
  marks.push(
    Plot.line(rows, { x: 'x', y: 'y', z: 'pop', stroke: 'pop', strokeWidth: 2 }),
    Plot.dot(rows, { x: 'x', y: 'y', fill: 'pop', r: 3, title: 'tip', tip: true }),
    Plot.frame({ anchor: 'left', stroke: 'currentColor', strokeWidth: 1 }),
    Plot.frame({ anchor: 'bottom', stroke: 'currentColor', strokeWidth: 1 }),
  )
  const uMin = parseFloat(o.yMin), uMax = parseFloat(o.yMax)
  const opts: Record<string, unknown> = {
    ...THEME, color, marginTop: Math.max(legendTopPad(domain.length, o), 26), ...userRangeClip(o),
    style: { background: bg, color: fg, fontFamily: FONT, fontSize: `${o.fontSize || 11}px` },
    x: { label: o.labX || (r.signed ? `Distance to ${r.edgeName || 'edge'} (µm, − inside)` : 'Distance to structure (µm)'),
         grid: o.grid },
    y: { label: o.labY || waveValueLabel(value, r), grid: o.grid, nice: true,
         ...(Number.isFinite(uMin) || Number.isFinite(uMax)
           ? { domain: [Number.isFinite(uMin) ? uMin : Math.min(0, ...rows.map(p => p.y)),
                        Number.isFinite(uMax) ? uMax : Math.max(...rows.map(p => p.y))] } : {}) },
    marks,
  }
  ;(opts as Record<string, unknown>)._legend = color
  return opts
}

// ── measure along the edge (utils/edgeProfile.ts; app/src/plotting/edge_profile.jl) ─────────────
// x = signed distance to the region edge in µm (negative inside), 0 ruled and the inside shaded. A numeric
// measure is a line per series with its spread (`errorMetric`) as a ribbon; a categorical one is the
// category shares stacked per band, one panel per series. Nothing is smoothed: each point is a band.
function buildEdgeProfile(Plot: PlotModule, r: PlotDataResponse, o: BuildOpts): Record<string, unknown> | null {
  const ext = edgeExtent(r.series)
  if (!ext) return null
  const categorical = r.measureType === 'categorical'
  const d = { ...dimsOf(r.series, o.byImage, !!o.trackFamily), grp: false }
  const keyOf = (s: PlotSeries) => keyFor(s, d)
  const pal = paletteRange(o, categorical ? (r.categories ?? []).length : new Set(r.series.map(keyOf)).size)
  let color: { domain: string[]; range: string[] }
  if (categorical) {
    const cats = r.categories ?? []
    const cmap = categoryColours(cats, POPULATION_PALETTE)
    color = { domain: cats, range: pal ?? cats.map(c => cmap.get(c) ?? NEUTRAL) }
  } else {
    color = colourScale(r.series, keyOf, o.colorOf)
    if (pal) color = { ...color, range: pal }
    else if (coloursCollide(color)) color = { ...color, range: categoricalColours(color.domain.length) }
  }
  const { ink: fg, ground: bg } = plotTheme(!!o.darkTheme)
  const legend = categorical ? color : dedupLegend(color)
  const panels = categorical && new Set(r.series.map(keyOf)).size > 1
  const f = panels ? { fx: 'series' } : {}
  const marks: unknown[] = [
    Plot.rect([{ x1: ext[0], x2: 0 }], { x1: 'x1', x2: 'x2', fill: 'currentColor', fillOpacity: 0.06 }),
  ]
  let yDomain: number[]
  let yLabel: string
  if (categorical) {
    const rows = edgeShareRows(r.series, r.categories ?? [], keyOf)
    marks.push(Plot.areaY(rows, { x: 'x', y: 'value', fill: 'category', z: 'category', order: r.categories, ...f,
                                  tip: true, title: (p: { category: string; value: number; n: number }) =>
                                    `${p.category}: ${fmt(p.value)} (n ${fmtCount(p.n)})` }))
    yDomain = distDomain({ min: 0, max: 1 }, { ...o, logScale: false, nonNegative: true }) ?? [0, 1]
    yLabel = 'fraction'
  } else {
    const rows = edgeLineRows(r.series, keyOf, o.errorMetric)
    let lo = Infinity, hi = -Infinity
    for (const p of rows) { lo = Math.min(lo, p.lo); hi = Math.max(hi, p.hi) }
    marks.push(
      Plot.areaY(rows, { x: 'x', y1: 'lo', y2: 'hi', fill: 'series', z: 'series', fillOpacity: 0.15 }),
      Plot.line(rows, { x: 'x', y: 'y', stroke: 'series', z: 'series', strokeWidth: 2 }),
      Plot.dot(rows, { x: 'x', y: 'y', fill: 'series', r: 2.5, tip: true,
                       title: (p: { series: string; y: number; n: number }) => `${p.series}: ${fmt(p.y)} (n ${fmtCount(p.n)})` }),
    )
    const pad = (hi - lo) * 0.05 || 1
    yDomain = distDomain({ min: lo, max: hi }, { ...o, logScale: false, nonNegative: false }) ??
      (Number.isFinite(lo) ? [lo - pad, hi + pad] : [0, 1])
    yLabel = r.measure ?? 'value'
  }
  marks.push(Plot.ruleX([0], { stroke: 'currentColor', strokeWidth: 1.5 }),
             Plot.frame({ anchor: 'bottom', stroke: 'currentColor', strokeWidth: 1 }))
  const opts: Record<string, unknown> = {
    ...THEME, color, marginTop: legendTopPad(legend.domain.length, o), ...userRangeClip(o),
    style: { background: bg, color: fg, fontFamily: FONT, fontSize: `${o.fontSize || 11}px` },
    x: { label: o.labX || 'Distance to edge (µm) · inside < 0', grid: o.grid, domain: ext },
    y: { label: o.labY || yLabel, grid: o.grid, domain: yDomain },
    ...(panels ? { fx: { label: null } } : {}),
    marks, _legend: legend,
  }
  // the y title's room first: the headers' band width reads the final left margin
  fitAxisTitles(opts, o)
  fitFacetHeaders(opts, panels ? [...new Set(r.series.map(keyOf))] : [], o)
  return opts
}

// ── bout duration (utils/boutDuration.ts; app/src/plotting/bout_duration.jl) ───────────────────
// The share of bouts still going against minutes, stepping down where bouts ended, with a tick where one was
// cut short. One panel per state. With images or replicates as the unit each has a thin curve of its
// own and the dot is the median of their medians; it sits on the one-half line, and is absent when not reached.
function buildBoutDuration(Plot: PlotModule, r: PlotDataResponse, o: BuildOpts): Record<string, unknown> | null {
  const dims = dimsOf(r.series, o.byImage, !!o.trackFamily)
  const panels = dims.grp
  const keyOf = (s: PlotSeries) => keyFor(s, { ...dims, grp: false })
  const steps = boutSteps(r.series, keyOf)
  if (!steps.length) return null
  const pal = paletteRange(o, new Set(r.series.map(keyOf)).size)
  let color = colourScale(r.series, keyOf, o.colorOf)
  if (pal) color = { ...color, range: pal }
  else if (coloursCollide(color)) color = { ...color, range: categoricalColours(color.domain.length) }
  const { ink: fg, ground: bg } = plotTheme(!!o.darkTheme)
  const legend = dedupLegend(color)
  const thin = r.statUnit === 'image'
  const f = panels ? { fx: 'group' } : {}
  const medians = r.series.filter(s => (s.n ?? 0) > 0 && s.median != null)
    .map(s => ({ series: keyOf(s), group: s.group ?? '', x: s.median as number, y: 0.5,
                 tip: `${keyOf(s)}: ${boutSeriesText(s, null, r.boutPer)}` }))
  const opts: Record<string, unknown> = {
    ...THEME, color, marginTop: legendTopPad(legend.domain.length, o), ...userRangeClip(o),
    style: { background: bg, color: fg, fontFamily: FONT, fontSize: `${o.fontSize || 11}px` },
    x: { label: o.labX || 'Time since start (min)', grid: o.grid, domain: [0, Math.max(...steps.map(p => p.x)) || 1] },
    y: { label: o.labY || 'share still going', grid: o.grid,
         domain: distDomain({ min: 0, max: 1 }, { ...o, logScale: false, nonNegative: true }) ?? [0, 1] },
    ...(panels ? { fx: { label: null } } : {}),
    marks: [
      Plot.ruleY([0.5], { stroke: 'currentColor', strokeOpacity: 0.4, strokeDasharray: '3 3' }),
      Plot.line(steps, { x: 'x', y: 'y', z: 'curve', stroke: 'series', curve: 'step-after', ...f,
                         strokeWidth: thin ? 1.25 : 2, strokeOpacity: thin ? 0.6 : 1 }),
      Plot.dot(boutCuts(r.series, keyOf), { x: 'x', y: 'y', stroke: 'series', symbol: 'plus', r: 3, ...f }),
      Plot.dot(medians, { x: 'x', y: 'y', fill: 'series', stroke: bg, r: 4, ...f, tip: true, title: 'tip' }),
      Plot.frame({ anchor: 'left', stroke: 'currentColor', strokeWidth: 1 }),
      Plot.frame({ anchor: 'bottom', stroke: 'currentColor', strokeWidth: 1 }),
    ],
    _legend: legend,
  }
  fitAxisTitles(opts, o)
  fitFacetHeaders(opts, panels ? [...new Set(r.series.map(s => s.group ?? ''))] : [], o)
  return opts
}

/** Each series' name as the legend builds it, its state included — for the line under the plot. */
export function seriesNames(r: Pick<PlotDataResponse, 'series'>, byImage: boolean, tracks = false): string[] {
  const dims = dimsOf(r.series, byImage, tracks)
  return r.series.map(s => keyFor(s, dims))
}

// ── HMM state-count elbow (docs/todo/HMM_FIT_QUALITY_PLAN.md, P3) ───────────────
// One line + dots per family of runs that differ only in K. The values are what the fits recorded —
// nothing is smoothed (cf. the trend line): with 3–5 points a fitted curve would invent the elbow. A
// run that did not converge is drawn HOLLOW, since its value is where the optimiser stopped, not a
// maximum. The x axis is integer state counts only.
function buildHmmElbow(Plot: PlotModule, r: PlotDataResponse, o: BuildOpts): Record<string, unknown> | null {
  const metric: ElbowMetric = o.elbowMetric ?? 'logLik'
  const rows = elbowRows(r.curves, metric)
  if (!rows.length) return null
  const { ink: fg, ground: bg } = plotTheme(!!o.darkTheme)
  const domain = [...new Set(rows.map(p => p.curve))]
  const color = { domain, range: categoricalColours(domain.length) }
  const ks = [...new Set(rows.map(p => p.k))].sort((a, b) => a - b)
  const opts: Record<string, unknown> = {
    // `nice` puts a tick on the top edge, where the y label sits — leave the label its own row
    ...THEME, color, marginTop: Math.max(legendTopPad(domain.length, o), 26),
    style: { background: bg, color: fg, fontFamily: FONT, fontSize: `${o.fontSize || 11}px` },
    x: { label: o.labX || 'Number of states', ticks: ks, tickFormat: 'd', grid: o.grid,
         domain: [ks[0] - 0.3, ks[ks.length - 1] + 0.3] },
    y: { label: o.labY || ELBOW_METRIC_LABEL[metric], grid: o.grid, nice: true },
    marks: [
      Plot.line(rows, { x: 'k', y: 'y', z: 'curve', stroke: 'curve', strokeWidth: 2 }),
      Plot.dot(rows.filter(p => p.converged), { x: 'k', y: 'y', fill: 'curve', r: 4, title: 'tip' }),
      Plot.dot(rows.filter(p => !p.converged), { x: 'k', y: 'y', stroke: 'curve', fill: bg, r: 4, strokeWidth: 2, title: 'tip' }),
      Plot.frame({ anchor: 'left', stroke: 'currentColor', strokeWidth: 1 }),
      Plot.frame({ anchor: 'bottom', stroke: 'currentColor', strokeWidth: 1 }),
    ],
  }
  ;(opts as Record<string, unknown>)._legend = color
  return opts
}

// data extent of the MEASURE for the distribution charts (box/violin/strip/bar) — used to fill a
// blank y-range bound and to expand the axis to include 0 by default.
function measureExtent(r: PlotDataResponse): { min: number; max: number } | null {
  let lo = Infinity, hi = -Infinity
  const upd = (v: unknown) => { if (typeof v === 'number' && Number.isFinite(v)) { if (v < lo) lo = v; if (v > hi) hi = v } }
  for (const s of r.series) {
    upd(s.lower); upd(s.upper); upd(s.q1); upd(s.q3); upd(s.median); upd(s.mean); upd(s.value)
    if (typeof s.value === 'number') upd(s.value + (s.sd ?? s.ci95 ?? s.sem ?? 0))   // bar error headroom
    for (const v of (s.points ?? [])) upd(v)
  }
  return Number.isFinite(lo) && Number.isFinite(hi) ? { min: lo, max: hi } : null
}
// distribution charts (box/violin/strip/bar): the measure lives on the value axis, so we manage its
// full domain — include 0, +5% headroom, blank bound filled from the data extent. The stats annotations'
// band is reserved later, once the margins (hence the axis length in pixels) are final — reserveStatsBand.
function distDomain(ext: { min: number; max: number }, o: Pick<BuildOpts, 'yMin' | 'yMax' | 'logScale' | 'nonNegative' | 'zeroLine'>): number[] | null {
  const uMin = parseFloat(o.yMin), uMax = parseFloat(o.yMax)
  if (o.logScale) {
    const lo = Number.isFinite(uMin) && uMin > 0 ? uMin : ext.min
    const hi = Number.isFinite(uMax) ? uMax : ext.max
    return hi > lo ? [lo, hi] : null
  }
  const lo = Number.isFinite(uMin) ? uMin : (o.nonNegative ? 0 : Math.min(0, ext.min))
  const hi = Number.isFinite(uMax) ? uMax : Math.max(ext.max + (ext.max - lo) * 0.05, o.zeroLine ? 0 : -Infinity)
  return hi > lo ? [lo, hi] : null
}

type CellAxisOpts = Pick<BuildOpts, 'chartType' | 'superplot' | 'yMin' | 'yMax' | 'logScale' | 'nonNegative' | 'zeroLine'>
const cellsDrawn = (r: PlotDataResponse, o: CellAxisOpts) => POINT_CHARTS.has(o.chartType) && superplotOn(r.series, o.superplot)

/** Are SuperPlot cells cut off by the auto axis top? Only when the cells set the top (not a box above
 *  them, not the user's Y max) and some lie past it — the panel's notice (`superplotClipNote`). */
export function superplotCellsCut(r: PlotDataResponse, o: CellAxisOpts): boolean {
  if (!cellsDrawn(r, o) || Number.isFinite(parseFloat(o.yMax))) return false
  const ext = drawnExtent(r, o), means = measureExtent(r)
  if (!ext || !means || ext.max <= means.max) return false
  const top = distDomain(ext, o)?.[1]
  return top != null && r.series.some(s => (s.cellPoints ?? []).some(v => v > top))
}

// the extent the chart draws: a SuperPlot's auto top covers most of its cells, not just the means
// (plots/superplot.ts → superplotCellTop), and the stats brackets sit above that, not inside the cloud.
// Around a contact the small points are a few image means, so all are on the axis; a difference also has
// room for the error bar below its bar
function drawnExtent(r: PlotDataResponse, o: CellAxisOpts): { min: number; max: number } | null {
  const ext = measureExtent(r)
  if (ext && r.eventView) {
    const low = o.zeroLine ? r.series.flatMap(s => (typeof s.value === 'number' ? [s.value - (s.sd ?? s.ci95 ?? s.sem ?? 0)] : [])) : []
    const v = [ext.min, ext.max, ...low, ...(cellsDrawn(r, o) ? r.series.flatMap(s => s.cellPoints ?? []) : [])].filter(Number.isFinite)
    return { min: Math.min(...v), max: Math.max(...v) }
  }
  if (!ext || !cellsDrawn(r, o) || Number.isFinite(parseFloat(o.yMax))) return ext
  const top = superplotCellTop(r.series)
  return top != null && top > ext.max ? { ...ext, max: top } : ext
}

// distinct series keys in first-appearance order → x positions for distribution charts. In FACET
// mode every series centres at index 0 (its own small-multiple panel via `fx`); otherwise each gets
// its own integer index on a shared linear x scale.
function seriesIndex(r: PlotDataResponse, keyOf: (s: PlotSeries) => string, facet = false) {
  const labels: string[] = []
  const idx = new Map<string, number>()
  for (const s of r.series) { const k = keyOf(s); if (!idx.has(k)) { idx.set(k, facet ? 0 : labels.length); labels.push(k) } }
  return { labels, idx }
}

// ── Stats annotations (docs/todo/STATS_ANNOTATIONS_PLAN.md → S0) ─────────────────
//
// Prism-parity brackets + `p = 0.003` labels above data. Server ships `r.comparisons`; we
// map each server label → chart X position via the same series → key derivation the server
// used (grp || sid || uid) and produce a stack of horizontal-rule + text marks.
// Rotated (horizontal) charts are not yet supported — brackets skip in that mode.

// The annotations are anchored at the data maximum and laid out in PIXELS from there. They used to be
// spaced in data units (5% of the extent per row), which is only as tall as the panel makes it: on a
// small canvas card a row came out ~10 px apart, less than the 12 px label, so every p-value sat on the
// bracket above it. Text is a fixed pixel size, so its spacing must be too.
const STATS_TEXT_SIZE = 12
const STATS_GAP_PX    = 8      // data maximum → first bracket line
const STATS_TEXT_PAD  = 3      // bracket line → bottom of its label
const STATS_ROW_PX    = STATS_TEXT_SIZE + STATS_TEXT_PAD + 4   // one stacked row: label + pad + air
const STATS_TOP_PX    = STATS_TEXT_SIZE + STATS_TEXT_PAD + 3   // above the last line: its label

/**
 * Server-side stats labels for a full series set — mirrors `_stats_labels` in plot_data.jl.
 * Joins only the dims that vary (uid / seg / path / grp) with " · ", matching frontend keyFor.
 * Must be computed over the whole series set (not per-series in isolation) because "which dims
 * vary" is a set-level property.
 *
 * `label` is a series' display path: raw `pathOf` for the stats brackets (they match the server's
 * `cmp.groups`, which keep the `_tracked` leaf); `emptySeriesLabels` passes the legend's track fold.
 */
function serverStatsLabels(series: PlotSeries[],
                           label: (s: PlotSeries) => string = pathOf): Map<PlotSeries, string> {
  const out = new Map<PlotSeries, string>()
  if (series.length === 0) return out
  const uids  = new Set(series.map(s => String(s.uID ?? '')))
  const vns   = new Set(series.map(s => String(s.value_name ?? '')))
  const paths = new Set(series.map(s => pathOf(s)))
  const grps  = new Set(series.map(s => String(s.group ?? '')))
  const dUid  = uids.size > 1
  const dSeg  = vns.size > 1
  const dPath = paths.size > 1
  const dGrp  = grps.size > 1
  for (const s of series) {
    const parts: string[] = []
    if (dUid)  parts.push(String(s.uID ?? ''))
    if (dSeg)  parts.push(String(s.value_name ?? ''))
    if (dPath) parts.push(label(s))
    if (dGrp)  parts.push(String(s.group ?? ''))
    if (parts.length > 0) { out.set(s, parts.join(' · ')); continue }
    // No dims varied: fall back to server's sid convention (`vn * pop` when pop starts with '/').
    const pop = String(s.pop ?? '')
    const sid = (s.value_name && pop.startsWith('/')) ? `${s.value_name}${pop}` : pop
    out.set(s, sid || String(s.uID ?? ''))
  }
  return out
}

/** Format a p-value for the bracket label. GP-style, three sig figs; `p < 0.001` when smaller. */
function formatPValue(p: number): string {
  if (!Number.isFinite(p)) return ''
  if (p < 0.001) return 'p < 0.001'
  const s = p.toPrecision(3).replace(/\.?0+$/, '')
  return `p = ${s}`
}

/**
 * How far beyond the data maximum the stats annotations reach, in PIXELS along the measure axis — 0
 * when none are drawn. Mirrors the placement in `statsBracketMarks`: a Compact Letter Display is ONE
 * row; a bracket stack is one `STATS_ROW_PX` row per shown pair, plus the top label.
 *
 * The measure-axis domain reserves exactly this many pixels above the data (`reserveStatsBand`), so the
 * annotations sit inside the frame at any panel size — on the canvas card and in the export alike.
 *
 * Deliberately counts pairs WITHOUT the position filter `statsBracketMarks` applies (a pair whose group
 * is absent from the series is dropped there): over-reserving leaves a little empty headroom, while
 * under-reserving clips the annotation, so the generous side is the right error.
 */
export function statsBandPx(
  r: { comparisons?: ComparisonsResult },
  o: { statsEnabled?: boolean; statsUseLetters?: boolean; statsShowNs?: boolean; rotate?: boolean },
): number {
  if (!o.statsEnabled) return 0
  const cmp = r.comparisons
  if (!cmp) return 0
  if (o.statsUseLetters && cmp.letters && cmp.letters.some(l => (l ?? '').length > 0)) {
    // rotated, the letters run ALONG the measure axis (horizontal text right of the data), so their
    // width is what has to fit; upright, it is one line of text
    const along = o.rotate ? Math.max(...cmp.letters.map(l => textWidth(l ?? '', STATS_TEXT_SIZE))) : STATS_TEXT_SIZE
    return STATS_GAP_PX + along + STATS_TEXT_PAD
  }
  const rows = pairsFor(cmp).filter(p => o.statsShowNs || p.significance !== 'ns').length
  return rows > 0 ? STATS_GAP_PX + (rows - 1) * STATS_ROW_PX + STATS_TOP_PX : 0
}

/**
 * Grow the measure-axis domain so `band` pixels above the data maximum fall inside the frame. Solved in
 * the axis's own space (log10 for a log axis), so the reservation is exact either way: with `a` the data
 * maximum, `b` the domain floor and `L` the axis length in pixels, the top must satisfy
 * (top − a)·L = band·(top − b). Never shrinks the domain, and leaves an explicit user maximum alone.
 */
export function reserveStatsBand(domain: number[], dataMax: number, band: number, axisPx: number,
                                 log: boolean): number[] {
  if (!(band > 0) || !(axisPx > 0) || domain.length !== 2) return domain
  const t = log ? Math.log10 : (v: number) => v
  const inv = log ? (v: number) => 10 ** v : (v: number) => v
  const [lo, hi] = domain
  if (log && !(lo > 0 && dataMax > 0)) return domain
  // a tiny panel cannot give the band all it asks for — cap it so the data keeps most of the axis
  const px = Math.min(band, axisPx * 0.6)
  const a = t(dataMax), b = t(lo)
  const top = (a * axisPx - px * b) / (axisPx - px)
  return top > t(hi) ? [lo, inv(top)] : domain
}

/**
 * Series the server returned with NOTHING to draw, by display label.
 *
 * A measure can be present on one segmentation and absent from another — that is the normal shape of
 * the spatial readouts, whose names embed their target (`…min_distance#live.T_qc_tracked` exists on B's
 * h5ad, not on T's). Plotting both populations then draws B's box and leaves T's row blank, which reads
 * as "T isn't shown" rather than "T has no value for this measure". Naming the empty series is the
 * difference between a bug report and an explanation.
 *
 * Reuses `serverStatsLabels` so the note names a series exactly the way the chart and the stats
 * brackets do — one label derivation, not a third. `tracks` is the legend's track fold (a track
 * family's pops; a track-grained response folds anyway, as `dimsOf` does): a `_tracked` series is
 * then named "OTI", as in the legend.
 */
export function emptySeriesLabels(r: Pick<PlotDataResponse, 'series'> & { granularity?: string }, tracks = false): string[] {
  const labels = serverStatsLabels(r.series, dimsOf(r.series, false, r.granularity === 'track' || tracks).label)
  const out: string[] = []
  for (const s of r.series) {
    const hasArray = (s.counts?.length ?? 0) > 0 || (s.values?.length ?? 0) > 0 || (s.points?.length ?? 0) > 0
    // `n` is the sample size behind a summary (bar/box); a summary with n>0 has something to draw even
    // if this chart type shows no raw points.
    const hasSummary = (s.n ?? 0) > 0
    if (hasArray || hasSummary) continue
    const l = labels.get(s) ?? String(s.pop ?? '')
    if (l && !out.includes(l)) out.push(l)
  }
  return out
}

/** Pairs to show — expand a 2-group omnibus into a single implicit pair when the server didn't. */
function pairsFor(cmp: ComparisonsResult): StatsComparisonPair[] {
  if (cmp.comparisonPairs && cmp.comparisonPairs.length > 0) return cmp.comparisonPairs
  if (cmp.groups && cmp.groups.length === 2) {
    return [{ a: cmp.groups[0], b: cmp.groups[1], pAdj: cmp.pValue, significance: cmp.significance }]
  }
  return []
}

/**
 * Build Plot marks for the statistical brackets. Renders horizontally (bracket over the measure-Y
 * axis) by default and vertically (bracket over the measure-X axis) when `o.rotate` is on. When
 * `opts.useLetters` is set, renders a Compact Letter Display (ONE letter per group, near the
 * measure-axis edge) INSTEAD of the pairwise-bracket stack — replaces the O(N²) stack that gets
 * unreadable past ~4 groups. Returns [] when no marks would render or when server labels don't
 * map to chart positions.
 */
function statsBracketMarks(
  Plot: PlotModule,
  r: PlotDataResponse,
  keyOf: (s: PlotSeries) => string,
  o: BuildOpts,
  opts: { showNs: boolean; useStars: boolean; useLetters: boolean; color: object },
): unknown[] {
  const cmp = r.comparisons
  if (!cmp) return []
  const extent = drawnExtent(r, o)
  if (!extent) return []
  const { idx } = seriesIndex(r, keyOf, facetSingle(o))
  const labelBySeries = serverStatsLabels(r.series)
  const posByLabel = new Map<string, number>()
  const keyByLabel = new Map<string, string>()
  // Faceted, each group sits at its position INSIDE its own panel: a mark with no facet channel is
  // drawn in every panel, so two panels' letters at the same position landed on top of each other
  // (MERTK "a" over WT "b"). Every stats mark carries its group's panel key.
  const facetByLabel = new Map<string, string>()
  for (const label of cmp.groups) {
    const s = r.series.find(ss => labelBySeries.get(ss) === label)
    if (!s) continue
    keyByLabel.set(label, keyOf(s))
    facetByLabel.set(label, facetKeyOf(o, s, keyOf(s)))
    const p = idx.get(keyOf(s))
    if (p !== undefined) posByLabel.set(label, p)
  }
  const { ink } = plotTheme(!!o.darkTheme)
  const isFaceted = faceted(o)
  const fxOf = (label: string) => isFaceted ? { fx: facetByLabel.get(label) } : {}
  const fxOpt = isFaceted ? { fx: 'fx' } : {}

  // ── Compact Letter Display branch ───────────────────────────────────────────
  // One letter (or letter cluster) per group at the measure-axis edge. Group N's letters come from
  // `cmp.letters[N]` — a set of 2-group brackets simply drops through to the bracket branch below
  // when letters are empty (the omnibus already IS the answer for 2 groups).
  // `lettersScope: 'population'`: each population has its own letters, so each letter takes its box's
  // series colour — "a" in one population and "a" in another must not read as a match.
  if (opts.useLetters && cmp.letters && cmp.letters.some(l => l.length > 0)) {
    const m = extent.max
    const marks: unknown[] = []
    const scale = opts.color as { domain?: string[]; range?: string[] }   // the chart's colour scale
    const colourOf = (label: string) => {
      const i = scale.domain?.indexOf(keyByLabel.get(label) ?? '') ?? -1
      return (i >= 0 && scale.range?.[i]) || ink
    }
    cmp.groups.forEach((label, k) => {
      const pos = posByLabel.get(label)
      const letter = cmp.letters![k] ?? ''
      if (pos === undefined || letter === '') return
      const fill = cmp.lettersScope === 'population' ? colourOf(label) : ink
      if (o.rotate) {
        marks.push(Plot.text([{ x: m, y: pos, label: letter, ...fxOf(label) }],
                             { x: 'x', y: 'y', text: 'label', textAnchor: 'start', dx: STATS_GAP_PX,
                               fontSize: STATS_TEXT_SIZE, fontWeight: 700, fill, ...fxOpt }))
      } else {
        marks.push(Plot.text([{ x: pos, y: m, label: letter, ...fxOf(label) }],
                             { x: 'x', y: 'y', text: 'label', textAnchor: 'middle', lineAnchor: 'bottom',
                               dy: -STATS_GAP_PX, fontSize: STATS_TEXT_SIZE, fontWeight: 700, fill, ...fxOpt }))
      }
    })
    return marks
  }

  const shown = pairsFor(cmp)
    .filter(p => posByLabel.has(p.a) && posByLabel.has(p.b))
    .filter(p => opts.showNs || p.significance !== 'ns')
    // a bracket joins two boxes in ONE panel; a pair split across panels has no line to draw (its
    // answer still shows in the letters view)
    .filter(p => !isFaceted || facetByLabel.get(p.a) === facetByLabel.get(p.b))
    // closest pairs at the bottom of the stack; wider spans stack above
    .sort((a, b) =>
      Math.abs(posByLabel.get(a.a)! - posByLabel.get(a.b)!) -
      Math.abs(posByLabel.get(b.a)! - posByLabel.get(b.b)!))
  if (shown.length === 0) return []

  // every row is anchored at the data maximum and pushed out by a PIXEL offset (see STATS_ROW_PX)
  const m = extent.max
  const marks: unknown[] = []
  // rows stack per panel: each panel's closest pair sits on its own data maximum
  const rowInPanel = new Map<string, number>()
  shown.forEach(p => {
    const panel = isFaceted ? facetByLabel.get(p.a) ?? '' : ''
    const i = rowInPanel.get(panel) ?? 0
    rowInPanel.set(panel, i + 1)
    const fx = fxOf(p.a)
    const [lo, hi] = [posByLabel.get(p.a)!, posByLabel.get(p.b)!]
    const [p1, p2] = lo < hi ? [lo, hi] : [hi, lo]
    const off = STATS_GAP_PX + i * STATS_ROW_PX   // this row's line, in px beyond the data maximum
    const label = opts.useStars ? p.significance : formatPValue(p.pAdj)
    if (o.rotate) {
      // rotated (horizontal chart): pos=Y, meas=X → bracket is a VERTICAL rule spanning y=[p1,p2]. A
      // -90° label's glyph tops face -x, so a TOP line-anchor puts it just beyond (right of) its line.
      marks.push(Plot.ruleX([{ x: m, ...fx }], { x: 'x', y1: p1, y2: p2, dx: off, stroke: ink, strokeWidth: 1, ...fxOpt }))
      marks.push(Plot.text([{ x: m, y: (p1 + p2) / 2, label, ...fx }],
                           { x: 'x', y: 'y', text: 'label',
                             textAnchor: 'middle', lineAnchor: 'top', dx: off + STATS_TEXT_PAD,
                             fontSize: STATS_TEXT_SIZE, fontWeight: 700, fill: ink, rotate: -90, ...fxOpt }))
    } else {
      marks.push(Plot.ruleY([{ y: m, ...fx }], { y: 'y', x1: p1, x2: p2, dy: -off, stroke: ink, strokeWidth: 1, ...fxOpt }))
      marks.push(Plot.text([{ x: (p1 + p2) / 2, y: m, label, ...fx }],
                           { x: 'x', y: 'y', text: 'label',
                             textAnchor: 'middle', lineAnchor: 'bottom', dy: -(off + STATS_TEXT_PAD),
                             fontSize: STATS_TEXT_SIZE, fontWeight: 700, fill: ink, ...fxOpt }))
    }
  })
  return marks
}

// shared x-axis config for distribution charts: a linear scale with one tick per series, labelled by
// the series key (horizontal labels — no diagonal text). In FACET mode x is hidden + centred (the
// series label becomes the facet (`fx`) header instead).
function bandX(labels: string[]) {
  return {
    domain: [-0.6, labels.length - 0.4],
    ticks: labels.map((_, i) => i),
    tickFormat: (i: number) => labels[i] ?? '',
    label: null as null,
  }
}
const xScale = (labels: string[], o: BuildOpts) =>
  facetSingle(o) ? { axis: null, domain: [-0.6, 0.6] } : bandX(labels)
const fxScale = (o: BuildOpts) => faceted(o) ? { fx: { label: null as null } } : {}
// per-mark facet channel. Rows carry `fkey` — the series key when faceting BY SERIES, the source
// image when faceting BY IMAGE — so one channel name serves both modes.
const fxCh = (o: BuildOpts) => faceted(o) ? { fx: 'fkey' } : {}

// ── SuperPlot layer (plots/superplot.ts): the cells under each replicate mean ─────────────────────
const SP_MEAN_SCALE = 1.6        // a replicate mean reads as the bigger dot over its cells
type SpCellRow = { series: string; fkey: string; xj: number; value: number; fill: string }
function superplotCellRows(series: readonly PlotSeries[], keyOf: (s: PlotSeries) => string, idx: Map<string, number>,
                           o: BuildOpts, colours: Map<string, string>, halfWidth: number): SpCellRow[] {
  const rows: SpCellRow[] = []
  for (const s of series) {
    const i = idx.get(keyOf(s))
    const vals = s.cellPoints ?? []
    if (i === undefined || !vals.length) continue
    const units = s.cellUnits ?? []
    const off = sinaOffsets(vals, halfWidth)                  // always a cloud, whatever the point offset
    vals.forEach((v, k) => rows.push({ series: keyOf(s), fkey: facetKeyOf(o, s, keyOf(s)), xj: i + off[k], value: v,
                                       fill: colours.get(replicateOf(units[k] ?? '')) ?? 'currentColor' }))
  }
  return rows
}
// small, faint, no outline: the spread between cells, under the means that carry the test. Clipped to
// the frame: the axis covers most cells (superplotCellTop), so the fastest few are cut, not drawn over
// the legend; the panel says so (superplotClipNote) and Y max shows them.
function superplotCellMarks(Plot: PlotModule, cells: SpCellRow[], o: BuildOpts, a: ReturnType<typeof axM>, f: object) {
  return cells.length ? [Plot.dot(cells, { [a.pos]: 'xj', [a.meas]: 'value', r: Math.max(0.8, o.pointSize * 0.5),
                                           fill: 'fill', fillOpacity: Math.min(0.3, o.pointOpacity), clip: true, ...f })] : []
}

// Paired stats: a line through each unit's dots across the series (plots/pairedLinks.ts), under the dots,
// in the unit's SuperPlot colour when the cells are drawn
type LinkRow = { unit: string; xi: number; xj: number; value: number; unitFill?: string }
function pairedLinkMarks(Plot: PlotModule, r: PlotDataResponse, o: BuildOpts, dots: LinkRow[], a: ReturnType<typeof axM>) {
  const links = pairedLinksOn(r, o) ? pairedLinkRows(linkDots(r, dots)) : []
  return links.length ? [Plot.line(links, { [a.pos]: 'xj', [a.meas]: 'value', z: 'unit',
                                            stroke: (d: LinkRow) => d.unitFill ?? 'currentColor',
                                            strokeOpacity: 0.5, strokeWidth: 1 })] : []
}

// coord_flip (R): when rotated, the series (position) axis is Y and the MEASURE axis is X; otherwise
// position=X, measure=Y. `posLo/posHi`/`measLo/measHi` are the range-channel names (x1/x2 vs y1/y2).
// Builders read these so each has ONE code path that works both ways.
function axM(o: BuildOpts) {
  return o.rotate
    ? { pos: 'y', meas: 'x', posLo: 'y1', posHi: 'y2', measLo: 'x1', measHi: 'x2' as const }
    : { pos: 'x', meas: 'y', posLo: 'x1', posHi: 'x2', measLo: 'y1', measHi: 'y2' as const }
}

// ── numeric: histogram (overlaid, translucent, shared bin edges) ──────────────────
function histogram(Plot: PlotModule, r: PlotDataResponse, o: BuildOpts,
                   keyOf: (s: PlotSeries) => string, color: object) {
  if (!r.binEdges) return null
  const e = r.binEdges, rows: object[] = []
  for (const s of r.series) (s.counts ?? []).forEach((c, i) =>
    rows.push({ x0: e[i], x1: e[i + 1], count: c, series: keyOf(s) }))
  return {
    ...THEME, color,
    x: { label: r.measure, ...(o.logScale ? { type: 'log' } : {}) },
    y: { label: 'count', grid: false },
    marks: [
      Plot.rectY(rows, { x1: 'x0', x2: 'x1', y: 'count', fill: 'series', fillOpacity: 0.5, tip: true }),
      Plot.ruleY([0], { stroke: 'currentColor' }),
    ],
  }
}

// ── categorical: frequency (grouped via facet / stacked / 100%-stacked) ───────────
function frequency(Plot: PlotModule, r: PlotDataResponse, o: BuildOpts,
                   keyOf: (s: PlotSeries) => string, color: object,
                   mode: 'group' | 'stack' | 'stack100') {
  const rows: object[] = []
  for (const s of r.series) (r.categories ?? []).forEach((c, i) =>
    rows.push({ category: c, value: (s.values ?? s.counts ?? [])[i], series: keyOf(s) }))
  const yLabel = mode === 'stack100' ? 'proportion' : (o.normalize ? 'proportion' : 'count')
  if (mode === 'group') {
    // grouped bars: facet columns per category, one bar per series within
    return {
      ...THEME, color,
      fx: { label: r.measure },
      x: { axis: null, type: 'band' },   // same reason as the stacked branch below
      y: { label: yLabel, grid: false },
      marks: [
        Plot.barY(rows, { fx: 'category', x: 'series', y: 'value', fill: 'series', tip: true }),
        Plot.ruleY([0], { stroke: 'currentColor' }),
      ],
    }
  }
  // stacked / 100%-stacked: ONE BAR PER SERIES, split into its categories — the composition of each
  // population ("what fraction of the OTI tracks is Directed?"). It used to be the transpose (a bar per
  // category split by population), which answers "which population makes up cluster 3?" — a different
  // question, and not the one docs/PLOTS.md names. The fill is the category, in its palette slot by the
  // category rule.
  const cats = r.categories ?? []
  const cmap = stackedCategoryColours(cats, o)
  const { labels } = seriesIndex(r, keyOf)
  return {
    ...THEME,
    color: { domain: cats, range: cats.map(c => cmap.get(c) ?? NEUTRAL) },
    // `type: 'band'` is not cosmetic: series keys that LOOK numeric make Plot infer an ordinal scale
    // from strings-that-are-numbers and emit its own ⚠️ glyph into the SVG ("Please check the
    // console"). Saying band explicitly is the documented way to state the intent.
    x: { label: null, type: 'band', domain: labels },
    y: { label: yLabel, grid: false },
    marks: [
      Plot.barY(rows, { x: 'series', y: 'value', fill: 'category',
                        ...(mode === 'stack100' ? { offset: 'normalize' } : {}), tip: true }),
      Plot.ruleY(mode === 'stack100' ? [0, 1] : [0], { stroke: 'currentColor' }),
    ],
  }
}

/** A stacked chart's category colours: the category rule (palette slot by sorted category) under the
 *  'standard' palette, otherwise the chosen palette by category order. */
export function stackedCategoryColours(cats: string[],
                                       o: Pick<BuildOpts, 'palette' | 'userColors'>): Map<string, string> {
  const pal = !o.palette || o.palette === 'standard' ? null : paletteRange(o, cats.length)
  if (!pal) return categoryColours(cats, POPULATION_PALETTE)
  return new Map(cats.map((c, i) => [c, pal[i]]))
}

// ── numeric: bar (mean ± chosen error) ────────────────────────────────────────────
function barChart(Plot: PlotModule, r: PlotDataResponse, o: BuildOpts,
                  keyOf: (s: PlotSeries) => string, color: object, logY: object) {
  const { labels, idx } = seriesIndex(r, keyOf, facetSingle(o))
  // a percentage has ONE error interval (the Wilson binomial CI) — the sd/sem/ci95 selector doesn't
  // apply to it, and its bounds are asymmetric about the point estimate, so use them as sent
  const isPct = o.chartType === 'percent'
  const errOf = (s: PlotSeries) => o.errorMetric === 'sd' ? s.sd : o.errorMetric === 'sem' ? s.sem : s.ci95
  const floor = o.nonNegative && !o.logScale
  const rows = r.series.filter(s => Number.isFinite(s.value)).map(s => {
    const k = keyOf(s), i = idx.get(k)!, e = Number.isFinite(errOf(s) as number) ? (errOf(s) as number) : 0
    const asym = isPct && Number.isFinite(s.lower) && Number.isFinite(s.upper)
    const lo = asym ? (s.lower as number) : (s.value ?? 0) - e
    const hi = asym ? (s.upper as number) : (s.value ?? 0) + e
    return { series: k, fkey: facetKeyOf(o, s, k), xi: i, xlo: i - 0.32, xhi: i + 0.32, value: s.value,
             lo: floor ? Math.max(0, lo) : lo, hi, n: s.n,
             tip: o.chartType === 'count' ? `${k}\ncount ${fmtCount(s.value)}`
                : isPct ? `${k}\n${fmt(s.value)}% positive\n95% CI ${fmt(lo)}–${fmt(hi)}\nn ${s.n}`
                : `${k}\nmean ${fmt(s.value)}\n${o.errorMetric} ±${fmt(e)}\nn ${s.n}` }
  })
  const f = fxCh(o), a = axM(o)
  const RuleMeas = o.rotate ? Plot.ruleY : Plot.ruleX   // spans the measure axis (error bar)
  const RulePos = o.rotate ? Plot.ruleX : Plot.ruleY    // spans the position axis (caps, baseline)
  const statsMarks = statsBracketMarks(Plot, r, keyOf, o,
    { showNs: !!o.statsShowNs, useStars: !!o.statsUseStars, useLetters: !!o.statsUseLetters, color })
  return {
    ...THEME, color,
    [a.pos]: xScale(labels, o), ...fxScale(o),
    [a.meas]: { label: o.chartType === 'count' ? 'count'
                     : isPct ? `% ${r.measure}` : `mean ${r.measure}`, grid: false, ...logY },
    marks: [
      Plot.rect(rows, { [a.posLo]: 'xlo', [a.posHi]: 'xhi', [a.measLo]: 0, [a.measHi]: 'value', fill: 'series', title: 'tip', tip: true, ...f }),
      RuleMeas(rows, { [a.pos]: 'xi', [a.measLo]: 'lo', [a.measHi]: 'hi', stroke: 'currentColor', ...f }),   // error bar
      RulePos(rows, { [a.posLo]: 'xlo', [a.posHi]: 'xhi', [a.meas]: 'lo', stroke: 'currentColor', ...f }),   // lower cap
      RulePos(rows, { [a.posLo]: 'xlo', [a.posHi]: 'xhi', [a.meas]: 'hi', stroke: 'currentColor', ...f }),   // upper cap
      RulePos([0], { stroke: 'currentColor' }),
      ...statsMarks,
    ],
  }
}

// Stamps identity (pointId / pointUid / pointVn / pointPop) onto each rendered <circle> as data-* attributes,
// for `PlotChart`'s click and lasso (`dotGestures.ts` says why not `__data__`).
//
// `pointPop` gets its own attr because `(uid, vn)` alone doesn't discriminate two populations
// under the same segmentation — a lasso on pop B would light every T dot that happens to share
// a numeric track_id. The brush emit reads it back off the circle so the perSource key
// includes pop; the renderer's `matches()` prefers the specific `(uid, vn, pop)` key and only
// falls back to `(uid, vn)` for writers that don't know the pop (Show button, MCP mark_*).
const stampBrushIds = (rows: { pointId: number | null; pointUid: string; pointVn: string; pointPop: string }[]) =>
  stampCircles((c, i) => {
    const row = rows[i]
    if (!row) return
    if (row.pointId != null) c.setAttribute('data-pid', String(row.pointId))
    c.setAttribute('data-uid', row.pointUid ?? '')
    c.setAttribute('data-vn',  row.pointVn  ?? '')
    c.setAttribute('data-pop', row.pointPop ?? '')
  })

// ── numeric: boxplot (Tukey, precomputed) + jittered raw-point overlay ────────────
function boxplot(Plot: PlotModule, r: PlotDataResponse, o: BuildOpts,
                 keyOf: (s: PlotSeries) => string, color: object, logY: object) {
  const { labels, idx } = seriesIndex(r, keyOf, facetSingle(o))
  const floor = o.nonNegative && !o.logScale
  const stat = r.series.filter(s => Number.isFinite(s.median)).map(s => {
    const k = keyOf(s), i = idx.get(k)!
    return { series: k, fkey: facetKeyOf(o, s, k), xi: i, xlo: i - 0.28, xhi: i + 0.28,
             q1: s.q1, median: s.median, q3: s.q3,
             lower: floor ? Math.max(0, s.lower as number) : s.lower, upper: s.upper, mean: s.mean, n: s.n,
             tip: `${k}\nmedian ${fmt(s.median)}\nq1 ${fmt(s.q1)}  q3 ${fmt(s.q3)}\nn ${s.n}` }
  })
  // raw points overlaid around the series index (sit ON the box, not beside it) — plots/pointLayout.ts
  const activeIds = o.brushActiveIds ?? null
  const pts: Array<{ series: string; fkey: string; xi: number; xj: number; value: number; unit: string; unitFill?: string;
                     pointId: number | null; pointUid: string; pointVn: string; pointPop: string }> = []
  // SuperPlot: the dots are replicate means, coloured by replicate, with their cells underneath
  const sp = superplotOn(r.series, o.superplot) ? superplotColours(r.series, POPULATION_PALETTE) : null
  const cells = sp ? superplotCellRows(r.series, keyOf, idx, o, sp, 0.26) : []
  for (const s of r.series) {
    const i = idx.get(keyOf(s))!
    const vals = (s.points ?? []) as number[]
    const pids = (s.pointIds ?? []) as number[]
    const puids = (s.pointUids ?? []) as string[]
    const units = (s.pointUnits ?? []) as string[]
    const off = pointOffsets(o.jitter, vals, 0.26)                     // ≈ box half-width, points sit over the box
    vals.forEach((v, k) => pts.push({
      series: keyOf(s), fkey: facetKeyOf(o, s, keyOf(s)), xi: i, xj: i + off[k], value: v, unit: units[k] ?? '',
      unitFill: sp ? sp.get(replicateOf(units[k] ?? '')) : undefined,
      // pointId + uID ride along in the SOURCE row so the render hook can stamp them onto each
      // <circle> as data-* attrs (see `stampBrushIds` below). Observable Plot binds ROW INDEX
      // to `circle.__data__`, not the row object, so reading `d.pointId` off `__data__` returns
      // undefined for every dot — the click/brush delegate reads the attrs instead. `null` when
      // the response didn't carry ids; empty string uID for a single-image plot.
      pointId: pids[k] ?? null,
      // Precedence for the per-dot uid:
      //   1. `puids[k]` — set by the server ONLY for POOLED cross-image responses (the sub
      //      pools rows from many images under one series with `s.uID == ""`). Without this,
      //      every dot would collapse to the same fallback below and a lasso would match every
      //      other-image track that happens to share a numeric track_id.
      //   2. `s.uID` — the per-series uid the server sends for per-image plots (each series
      //      already IS one image).
      //   3. `o.defaultImageUid` — the panel's own imageUid (single-image panels: the server
      //      strips per-series uID because everything's from that one image).
      //   4. `''` — cross-image pooled with no per-dot uid AND no panel uid: match falls back
      //      to `(uid='', vn, pop)` — same across the pool, but that's the failure mode we've
      //      accepted when the server can't distinguish.
      pointUid: puids[k] ?? (s.uID || o.defaultImageUid || ''),
      pointVn: s.value_name,
      // pop discriminates two boxes that sit under the SAME value_name — the case (uid, vn)
      // alone can't resolve (a track with cells in both pops would appear twice, and lassoing
      // one would light both without this). `s.pop` is the raw pop path, same string the
      // response carries; matches the writer's `p.pop` on the emit side.
      pointPop: s.pop ?? '',
    }))
  }
  const f = fxCh(o), a = axM(o)
  const ptFill = sp ? ((d: { unitFill?: string }) => d.unitFill ?? 'currentColor') : o.colorData ? 'series' : 'currentColor'
  const { ptFillOpacity, ptStrokeWidth, ptStrokeOpacity } = rawPointStyle(o, activeIds, !!sp)
  const RuleMeas = o.rotate ? Plot.ruleY : Plot.ruleX   // whisker spans the measure axis
  const RulePos = o.rotate ? Plot.ruleX : Plot.ruleY    // median tick spans the position axis
  const statsMarks = statsBracketMarks(Plot, r, keyOf, o,
    { showNs: !!o.statsShowNs, useStars: !!o.statsUseStars, useLetters: !!o.statsUseLetters, color })
  return {
    ...THEME, color,
    [a.pos]: xScale(labels, o), ...fxScale(o),
    [a.meas]: { label: r.measure, grid: false, ...logY },
    marks: [
      RuleMeas(stat, { [a.pos]: 'xi', [a.measLo]: 'lower', [a.measHi]: 'upper', stroke: 'currentColor', ...f }),  // whisker
      Plot.rect(stat, { [a.posLo]: 'xlo', [a.posHi]: 'xhi', [a.measLo]: 'q1', [a.measHi]: 'q3', fill: 'series',
                        fillOpacity: 0.55, stroke: 'currentColor', strokeWidth: 0.8, title: 'tip', tip: true, ...f }), // box
      RulePos(stat, { [a.posLo]: 'xlo', [a.posHi]: 'xhi', [a.meas]: 'median', stroke: 'currentColor', strokeWidth: 1.6, ...f }), // median
      ...superplotCellMarks(Plot, cells, o, a, f),
      ...pairedLinkMarks(Plot, r, o, pts, a),
      ...(pts.length ? [Plot.dot(pts, { [a.pos]: 'xj', [a.meas]: 'value', r: sp ? o.pointSize * SP_MEAN_SCALE : o.pointSize, fill: ptFill,
                                        // themed outline so a whitish series colour still reads on the
                                        // white PDF / light ground (currentColor = dark there). Stroke
                                        // width/opacity are per-point functions when a selection is active
                                        // so the selected dots get a bold ring — see ptStroke* above.
                                        stroke: 'currentColor',
                                        strokeWidth: ptStrokeWidth, strokeOpacity: ptStrokeOpacity,
                                        fillOpacity: ptFillOpacity,
                                        // A stable CSS class the PlotChart click delegate finds — `.cc-brush-dot`
                                        // — so we don't have to walk every `circle` in the SVG.
                                        className: 'cc-brush-dot',
                                        // Stamp identity onto each rendered <circle> as data-* attrs. Plot
                                        // binds ROW INDEX to `__data__`, so `d.pointId` off the circle is
                                        // always undefined — the delegate reads the attrs instead. `index`
                                        // is the mark's per-facet indices into the original `pts` array,
                                        // so `pts[index[i]]` maps back to the source row for the i-th
                                        // rendered circle. We compose ON TOP of the default render (call
                                        // `next` first, then stamp).
                                        render: stampBrushIds(pts),
                                        ...f })] : []),
      Plot.dot(stat, { [a.pos]: 'xi', [a.meas]: 'mean', symbol: 'diamond', fill: 'currentColor', r: 3.2, ...f }),  // mean
      ...statsMarks,
    ],
  }
}

// ── numeric: violin (mirrored Gaussian KDE from downsampled raw points) ───────────
// Brushing is inert here BY DESIGN — a KDE ribbon has no per-point mark to click. The server's
// `points` branch does emit `pointIds`/`pointUids` (shared with strip), so if we ever want to
// overlay a boxplot-style jitter for click-through, the data channel is already live: mirror the
// `strip()` dot mark on top of the Area/Line marks below. Left off today to keep violin the
// clean "shape only" chart — strip is the raw-points chart for brushing.
function violin(Plot: PlotModule, r: PlotDataResponse, o: BuildOpts,
                keyOf: (s: PlotSeries) => string, color: object, logY: object) {
  const { labels, idx } = seriesIndex(r, keyOf, facetSingle(o))
  // per-series density, scaled so the widest series fills ~0.42 of a band half-width
  const perSeries = r.series.map(s => ({ s, i: idx.get(keyOf(s))!, dens: kde((s.points ?? []) as number[]) }))
  const maxD = Math.max(1e-9, ...perSeries.flatMap(p => p.dens.map(g => g.d)))
  const W = 0.42 / maxD
  const rows: object[] = []
  for (const p of perSeries) for (const g of p.dens)
    rows.push({ series: keyOf(p.s), fkey: facetKeyOf(o, p.s, keyOf(p.s)), value: g.v, xlo: p.i - g.d * W, xhi: p.i + g.d * W })
  if (!rows.length) return null
  const f = fxCh(o), a = axM(o)
  // density ribbon runs ACROSS the position axis at each measure value; rotate swaps area/line family.
  const Area = o.rotate ? Plot.areaY : Plot.areaX
  const Line = o.rotate ? Plot.lineY : Plot.lineX
  const statsMarks = statsBracketMarks(Plot, r, keyOf, o,
    { showNs: !!o.statsShowNs, useStars: !!o.statsUseStars, useLetters: !!o.statsUseLetters, color })
  return {
    ...THEME, color,
    [a.pos]: xScale(labels, o), ...fxScale(o),
    [a.meas]: { label: r.measure, grid: false, ...logY },
    marks: [
      Area(rows, { [a.meas]: 'value', [a.posLo]: 'xlo', [a.posHi]: 'xhi', fill: 'series', fillOpacity: 0.85,
                   z: 'series', curve: 'basis', ...f }),
      Line(rows, { [a.meas]: 'value', [a.pos]: 'xlo', z: 'series', stroke: 'currentColor', strokeWidth: 0.6, curve: 'basis', ...f }),
      Line(rows, { [a.meas]: 'value', [a.pos]: 'xhi', z: 'series', stroke: 'currentColor', strokeWidth: 0.6, curve: 'basis', ...f }),
      ...statsMarks,
    ],
  }
}

// ── raw-point styling, shared by the box overlay and the strip chart ─────────────────
// Subscribe-side highlight (LINKED_BRUSHING_PLAN.md Option B — read side). When a selection is
// active AND this dot carries an id: selected dots pop with a full-opacity fill AND a bold
// outline (thick stroke, full stroke opacity); non-selected dots hard-dim to ~0.08 fill and
// drop their stroke entirely. Idle → base opacity + thin stroke throughout. A pure opacity
// delta was too subtle at swarm density — the ring is what actually pops.
//
// The outline fades with Point opacity, like the fill: a fixed outline stayed drawn when the user
// faded the points, so a dense cloud never thinned out. A SuperPlot replicate mean keeps its fixed
// fill/outline — it must read over its cells, and Point opacity is the cells' knob.
//
// MATCH MODE: a plain Set is flat-id (legacy Show button / MCP mark_*). A Map is per-source
// — the dot's identity selects that source's id set, and only ids from THAT source match.
// Fixes two ambiguities in one:
//   • track_id=5 exists in every (image, segmentation) numeric space, so a lasso on
//     segmentation B was lighting up segmentation T's dots too. `(uid, vn)` fixes that.
//   • two POPULATIONS under the same (uid, vn) share the numeric space too — a track with
//     cells in both B and T appears once per box, and lassoing one lit both. The specific
//     `(uid, vn, pop)` key fixes that. The renderer tries the specific key FIRST and only
//     falls back to `(uid, vn)` for writers that don't know pop (Show button, MCP mark_*):
//     those genuinely want to highlight the track wherever it appears on that (uid, vn).
// If the dot has no id (server didn't emit pointIds), it stays at base — a dim on a
// not-brushable dot would look like a broken renderer.
type BrushRow = { pointId: number | null; pointUid: string; pointVn: string; pointPop: string }
function rawPointStyle(o: BuildOpts, activeIds: BuildOpts['brushActiveIds'], superplotMeans: boolean) {
  const fill = superplotMeans ? 0.9 : o.pointOpacity
  const stroke = superplotMeans ? 0.55 : o.pointOpacity
  if (!activeIds) return { ptFillOpacity: fill, ptStrokeWidth: 0.5, ptStrokeOpacity: stroke }
  const dimOpacity = 0.08
  const ids = activeIds
  const matches = (d: BrushRow): boolean => {
    if (d.pointId == null) return false
    if (ids instanceof Map) {
      if (ids.get(`${d.pointUid}|${d.pointVn}|${d.pointPop}`)?.has(d.pointId)) return true
      return ids.get(`${d.pointUid}|${d.pointVn}`)?.has(d.pointId) ?? false   // (uid, vn)-only writer
    }
    return ids.has(d.pointId)
  }
  return {
    ptFillOpacity: (d: BrushRow) => matches(d) ? 1 : d.pointId != null ? dimOpacity : fill,
    ptStrokeWidth: (d: BrushRow) => matches(d) ? 1.8 : d.pointId != null ? 0 : 0.5,
    ptStrokeOpacity: (d: BrushRow) => matches(d) ? 1 : d.pointId != null ? 0 : stroke,
  }
}

// ── numeric: strip / jitter (raw points, downsampled) ─────────────────────────────
// Point-source brushing is wired the same way as the boxplot jitter — server emits `pointIds`
// (and `pointUids` for pooled cross-image) on the shared /api/plot_data points branch, the dot
// mark carries `.cc-brush-dot` + data-* attrs via `stampBrushIds`, and the PlotChart delegate
// finds them by class regardless of chart type. See `boxplot()` above for the full rationale on
// the (uid, vn, pop) key and the pointUid precedence.
function strip(Plot: PlotModule, r: PlotDataResponse, o: BuildOpts,
               keyOf: (s: PlotSeries) => string, color: object, logY: object) {
  const { labels, idx } = seriesIndex(r, keyOf, facetSingle(o))
  const activeIds = o.brushActiveIds ?? null
  type PtRow = { series: string; fkey: string; xi: number; xj: number; value: number; unit: string; unitFill?: string;
                 pointId: number | null; pointUid: string; pointVn: string; pointPop: string }
  const rows: PtRow[] = []
  const sp = superplotOn(r.series, o.superplot) ? superplotColours(r.series, POPULATION_PALETTE) : null  // SuperPlot: means over their cells
  const cells = sp ? superplotCellRows(r.series, keyOf, idx, o, sp, 0.42) : []
  for (const s of r.series) {
    const i = idx.get(keyOf(s))!
    const vals = (s.points ?? []) as number[]
    const pids = (s.pointIds ?? []) as number[]
    const puids = (s.pointUids ?? []) as string[]
    const units = (s.pointUnits ?? []) as string[]
    const off = pointOffsets(o.jitter, vals, 0.42)            // wider cloud (no box to overlay)
    vals.forEach((v, k) => rows.push({
      series: keyOf(s), fkey: facetKeyOf(o, s, keyOf(s)), xi: i, xj: i + off[k], value: v, unit: units[k] ?? '',
      unitFill: sp ? sp.get(replicateOf(units[k] ?? '')) : undefined,
      pointId: pids[k] ?? null,
      pointUid: puids[k] ?? (s.uID || o.defaultImageUid || ''),
      pointVn: s.value_name,
      pointPop: s.pop ?? '',
    }))
  }
  if (!rows.length) return null
  const a = axM(o)
  const ptFill = sp ? ((d: PtRow) => d.unitFill ?? 'currentColor') : o.colorData ? 'series' : 'currentColor'
  const { ptFillOpacity, ptStrokeWidth, ptStrokeOpacity } = rawPointStyle(o, activeIds, !!sp)
  const statsMarks = statsBracketMarks(Plot, r, keyOf, o,
    { showNs: !!o.statsShowNs, useStars: !!o.statsUseStars, useLetters: !!o.statsUseLetters, color })
  return {
    ...THEME, color,
    [a.pos]: xScale(labels, o), ...fxScale(o),
    [a.meas]: { label: r.measure, grid: false, ...logY },
    marks: [
      ...superplotCellMarks(Plot, cells, o, a, fxCh(o)),
      ...pairedLinkMarks(Plot, r, o, rows, a),
      Plot.dot(rows, { [a.pos]: 'xj', [a.meas]: 'value', r: sp ? o.pointSize * SP_MEAN_SCALE : o.pointSize, fill: ptFill,
                       // themed outline so whitish series colours read on the white PDF / light ground
                       stroke: 'currentColor',
                       strokeWidth: ptStrokeWidth, strokeOpacity: ptStrokeOpacity,
                       fillOpacity: ptFillOpacity,
                       className: 'cc-brush-dot',
                       render: stampBrushIds(rows),
                       ...fxCh(o) }),
      ...statsMarks,
    ],
  }
}

// Image metadata a plot CSV can carry next to each row's uID — the image's name and its attributes, so
// a row says WHICH condition it is (a uID alone doesn't). `defaultUid` stands in for rows with no uID
// (a single-image plot sends none).
export type CsvImageMeta = {
  lookup: (uid: string) => { name?: string; attr?: Record<string, string> } | null | undefined
  defaultUid?: string | null
}

// The `image` + one-column-per-attribute block for each row's images: the attribute keys across the
// resolved images (`attrKeysOf` — the attribute filter's sorted union), headed by `attrCsvHeaders` —
// the rule every CSV export shares (bare name, `attr_` on a case-insensitive clash). Empty when no uID resolves to a known image (dead columns).
// A row normally has one image (`[uid]`); a replicate row pools several — its names and each attribute's
// distinct values are joined with "; ", so an attribute the replicate's images share reads as one value.
function csvImageCols(rowUids: string[][], meta: CsvImageMeta | undefined, taken: string[]):
    { header: string[]; cells: (uids: string[]) => unknown[] } {
  const none = { header: [], cells: () => [] }
  if (!meta) return none
  const resolve = (uid: string) => meta.lookup(uid || meta.defaultUid || '') ?? null
  const found = [...new Set(rowUids.flat())].map(resolve).filter(im => im != null)
  if (!found.length) return none
  const attrs = attrKeysOf(found)
  const header = ['image', ...attrCsvHeaders(attrs, [...taken, 'image'])]
  const joined = (vals: (string | undefined)[]) => [...new Set(vals.map(v => v ?? ''))].join('; ')
  return {
    header,
    cells: uids => {
      const ims = uids.map(resolve)
      return [joined(ims.map(im => im?.name)), ...attrs.map(k => joined(ims.map(im => im?.attr?.[k])))]
    },
  }
}

// ── export the SHOWN data as CSV (one tidy table per chart type) ──────────────────
// Value columns per aggregate chart type, in the order `plotDataToCsv` writes them (`matrix` and `raw`
// build their own headers).
const CSV_VALUE_COLUMNS: Record<string, string[]> = {
  histogram: ['x0', 'x1', 'count'],
  frequency: ['category', 'count', 'value'],
  bar: ['mean', 'sd', 'sem', 'ci95', 'n'],
  count: ['count'],
  percent: ['percent', 'ci95_lower', 'ci95_upper', 'n_positive', 'n'],
  boxplot: ['q1', 'median', 'q3', 'lower', 'upper', 'mean', 'n'],
  points: ['value'],
}

// `meta` (optional) adds each row's image name + attributes after `uID`; see `CsvImageMeta`.
export function plotDataToCsv(r: PlotDataResponse, meta?: CsvImageMeta): string {
  const esc = (v: unknown) => { const s = v == null ? '' : String(v); return /[",\n]/.test(s) ? `"${s.replace(/"/g, '""')}"` : s }
  const tbl = (header: string[], body: unknown[][]) => [header, ...body].map(row => row.map(esc).join(',')).join('\n')
  // Each aggregate table's value columns — ONE list per chart, used for its header AND as the clash
  // set for attribute headers, so an attribute named `count` / `mean` / `value` can't duplicate one.
  const tail = CSV_VALUE_COLUMNS[r.chartType] ?? []
  // `?? []`: a raw export response (`raw: true`) from a backend predating its empty `series` has none
  const img = csvImageCols((r.series ?? []).map(s => [s.uID ?? '']), meta, ['uID', 'value_name', 'pop', ...tail])
  const id = (s: PlotSeries): unknown[] => [s.uID ?? '', ...img.cells([s.uID ?? '']), s.value_name, s.pop]
  const idH = ['uID', ...img.header, 'value_name', 'pop', ...tail]
  switch (r.chartType) {
    case 'edge': {
      const e = edgeProfileCsv(r)
      return tbl(e.header, e.rows)
    }
    case 'survival': {
      const b = boutDurationCsv(r)
      return tbl(b.header, b.rows)
    }
    case 'elbow':
      // one row per recorded run: the family it belongs to, its K and every fit number. `mixed` says the
      // run name holds more than one fit of the family (its rows share `run` and carry no gain), as
      // the tooltip does — a blank gain there is not a first K.
      return tbl(['family', 'pops', 'modelMeasurements', 'run', 'numStates', 'logLik', 'aic', 'bic',
                  'gainOverPrevK', 'converged', 'nObs', 'mixed'],
        (r.curves ?? []).flatMap(c => c.points.map(p => [c.label, (c.pops ?? []).join(' '),
          (c.modelMeasurements ?? []).join(' '), p.run, p.k, p.logLik, p.aic, p.bic, p.gain, p.converged, p.nObs,
          p.mixed === true])))
    case 'histogram': {
      const e = r.binEdges ?? [], body: unknown[][] = []
      for (const s of r.series) (s.counts ?? []).forEach((c, i) => body.push([...id(s), e[i], e[i + 1], c]))
      return tbl(idH, body)
    }
    case 'frequency': {
      const cats = r.categories ?? [], body: unknown[][] = []
      for (const s of r.series) cats.forEach((c, i) => body.push([...id(s), c, (s.counts ?? [])[i], (s.values ?? [])[i]]))
      return tbl(idH, body)
    }
    case 'bar':
      return tbl(idH, r.series.map(s => [...id(s), s.value, s.sd, s.sem, s.ci95, s.n]))
    case 'count':
      return tbl(idH, r.series.map(s => [...id(s), s.value]))
    case 'percent':
      // both Wilson bounds, not just the half-width — they are asymmetric about the estimate
      return tbl(idH, r.series.map(s => [...id(s), s.value, s.lower, s.upper, s.nPositive, s.n]))
    case 'boxplot':
      return tbl(idH, r.series.map(s => [...id(s), s.q1, s.median, s.q3, s.lower, s.upper, s.mean, s.n]))
    case 'points': {
      const body: unknown[][] = []
      for (const s of r.series) for (const v of (s.points ?? [])) body.push([...id(s), v])
      return tbl(idH, body)
    }
    case 'matrix': {
      const cells = r.cells ?? []
      const xH = r.matrixMode === 'crosstab' ? 'to' : 'x'
      const yH = r.matrixMode === 'crosstab' ? 'from' : 'y'
      // an interaction matrix's effect size is only interpretable WITH its permutation test — exporting
      // the log-odds alone would strip the reason to believe it
      if (r.matrixMode === 'interaction') {
        return tbl([yH, xH, r.valueLabel ?? 'value', 'observed', 'z', 'p', 'significance'],
                   cells.map(c => [c.y, c.x, c.value, c.count ?? c.n, c.zScore, c.pValue, c.significance]))
      }
      // composition: the value AND the count behind it (a fraction without its n hides a 2-cell region)
      if (r.matrixMode === 'composition') {
        return tbl(['population', r.category ?? 'category', r.valueLabel ?? 'value', 'cells'],
                   cells.map(c => [c.y, c.x, c.value, c.count]))
      }
      // proximity: the mean enrichment, the cells behind it, and how many images it averages
      if (r.matrixMode === 'proximity') {
        // the tidy per-band table: band edges (signed µm on a region-edge run) and the share beside it
        return tbl(['population', 'band', 'lo', 'hi', r.valueLabel ?? 'value', 'share', 'cells', 'images'],
                   cells.map(c => [c.y, c.x, c.lo, c.hi, c.value, c.share, c.count ?? c.n, c.nImages]))
      }
      return tbl([yH, xH, r.valueLabel ?? 'value', 'n'],
                 cells.map(c => [c.y, c.x, c.value, c.count ?? c.n]))
    }
    case 'raw': {
      if (r.eventRows) {
        const e = contactEventsCsv(r), ev = csvImageCols(e.uids.map(u => [u]), meta, e.header)
        return tbl([e.header[0]!, ...ev.header, ...e.header.slice(1)], e.rows.map((x, i) => [x[0], ...ev.cells([e.uids[i]!]), ...x.slice(1)]))
      }
      // one row per datapoint (cell/track) with the identity needed to re-plot elsewhere. We keep ONLY
      // columns that actually carry data — an identity column that's empty for every row (single-image
      // uID, a population summary's label, a groupBy that wasn't applied) is dropped so the CSV holds no
      // dead columns. The value column (always kept) is named after the measure (or count/proportion).
      const rows = r.rows ?? []
      const gb = r.groupBy || ''
      // a replicate row (statUnit "replicate") has no uID: it names its replicate and the images it pools
      const candidates: { key: 'uID' | 'replicate' | 'n_images' | 'label' | 'track_id' | 'value_name' | 'pop' | 'slice' | 'group'; header: string }[] = [
        { key: 'uID', header: 'uID' }, { key: 'replicate', header: 'replicate' }, { key: 'n_images', header: 'n_images' },
        { key: 'label', header: 'label' }, { key: 'track_id', header: 'track_id' },
        { key: 'value_name', header: 'value_name' }, { key: 'pop', header: 'pop' },
        // a per-image metric's second dimension — today only a proximity run's band
        { key: 'slice', header: 'band' },
      ]
      if (gb) candidates.push({ key: 'group', header: gb })
      const idCols = candidates.filter(c => rows.some(x => { const v = x[c.key]; return v != null && v !== '' }))
      const imagesOf = (x: RawRow) => x.imageUids?.length ? x.imageUids : [x.uID ?? '']
      const rawImg = csvImageCols(rows.map(imagesOf), meta,
                                  [...candidates.map(c => c.header), r.measure || 'value'])
      // the image block sits right after the unit's identity — uID / replicate / n_images (or first,
      // when a single-image plot dropped uID)
      const lead = new Set(['uID', 'replicate', 'n_images'])
      let at = 0
      while (at < idCols.length && lead.has(idCols[at].key)) at++
      const header = [...idCols.slice(0, at).map(c => c.header), ...rawImg.header,
                      ...idCols.slice(at).map(c => c.header), r.measure || 'value']
      return tbl(header, rows.map(x => [...idCols.slice(0, at).map(c => x[c.key] ?? ''), ...rawImg.cells(imagesOf(x)),
                                        ...idCols.slice(at).map(c => x[c.key] ?? ''), x.value]))
    }
    default: return ''
  }
}

// ── stats CSV: separate sidecar per plot (docs/todo/STATS_ANNOTATIONS_PLAN.md → S7) ─────
//
// A companion to `plotDataToCsv`, NOT a replacement — the raw-datapoint CSV stays Prism-clean.
// This one carries what you'd write into a figure legend / methods section: the test, the per-
// group summary, the omnibus outcome, and the Bonferroni-adjusted pairwise pairs.
//
// Structure: three CSV blocks with self-contained headers, separated by blank lines and
// `# <block name>` comments. Any spreadsheet opens it; any CSV parser with `comment='#'`
// (pandas.read_csv, R's read.csv skip=…) reads each block cleanly.
export function plotStatsToCsv(r: PlotDataResponse): string {
  const cmp = r.comparisons
  if (!cmp) return ''
  const esc = (v: unknown) => { const s = v == null ? '' : String(v); return /[",\n]/.test(s) ? `"${s.replace(/"/g, '""')}"` : s }
  const num = (n: number | undefined | null): string =>
    (n == null || !Number.isFinite(n)) ? '' : String(n)
  const row = (cols: unknown[]) => cols.map(esc).join(',')
  const lines: string[] = []
  lines.push('# Cecelia — between-group hypothesis test')
  lines.push(`# Chart: ${r.chartType}${r.measure ? ` / ${r.measure}` : ''}`)
  // a sliced per-image metric tests one held value of its other dimension (proximity: a band, or a
  // population when the bands are on x) — the same value the raw CSV's `band` column carries
  if (r.at) lines.push(`# Held ${r.compare === 'slices' ? 'population' : 'band'}: ${r.at}`)
  lines.push(`# Test: ${cmp.methodNote || cmp.test}`)
  lines.push(`# Groups: ${cmp.groups?.length ?? 0}`)
  lines.push('')
  // block 1 — per-group summary (+ CLD letter when the server produced one)
  const hasLetters = !!cmp.letters && cmp.letters.some(l => (l ?? '').length > 0)
  // per-population letters (`lettersScope`) carry no colour here, so the header says their scope:
  // "a" in one population and "a" in another are separate displays
  const perPop = hasLetters && cmp.lettersScope === 'population'
  lines.push('# Group summary')
  if (perPop) lines.push('# Letters compare groups within each population only')
  lines.push(hasLetters ? `name,n,mean,median,${perPop ? 'letter_within_population' : 'letter'}` : 'name,n,mean,median')
  for (let i = 0; i < cmp.groups.length; i++) {
    const cols: unknown[] = [cmp.groups[i], cmp.n?.[i] ?? '', num(cmp.means?.[i]), num(cmp.medians?.[i])]
    if (hasLetters) cols.push(cmp.letters?.[i] ?? '')
    lines.push(row(cols))
  }
  lines.push('')
  // block 2 — omnibus outcome (statistic, p, significance ladder)
  lines.push('# Omnibus')
  lines.push('statistic,p_value,significance')
  lines.push(row([num(cmp.statistic), num(cmp.pValue), cmp.significance ?? '']))
  // block 3 — pairwise (only when the omnibus split into pairs; 2-group tests skip this block)
  if (cmp.comparisonPairs && cmp.comparisonPairs.length > 0) {
    lines.push('')
    lines.push('# Pairwise (Bonferroni-adjusted)')
    lines.push('a,b,p_adj,significance')
    for (const p of cmp.comparisonPairs) {
      lines.push(row([p.a, p.b, num(p.pAdj), p.significance ?? '']))
    }
  }
  return lines.join('\n')
}
