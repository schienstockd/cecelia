// Plot-spec registry types (served by GET /api/plots/definitions from app/src/plotDefinitions/)
// and the /api/plot_data aggregation response. Mirrors the JSON shapes — see docs/API.md.
import type { HmmFitSummary } from '../utils/hmmFitNote'
import type { HmmFitCurve } from '../utils/hmmElbow'
import type { QcFinding } from '../lib/qc'
import type { EdgeBand } from '../utils/edgeProfile'
import type { BoutCurve, BoutPer } from '../utils/boutDuration'
import type { EventCount, EventReadout, EventRow, EventView } from '../utils/contactEvents'
import type { ImageMetricSpec } from '../utils/imageMetricView'

/**
 * The heatmap's matrix modes. `profile`/`crosstab` aggregate the ticked populations; the RUN-BACKED ones
 * read a task's sidecar instead — `interaction` (neighbourStats: population × population log-odds) and
 * `proximity` (proximityProfile: population × distance band, log2 enrichment). A run-backed grid is fixed
 * by its run, carries a signed effect size (diverging colours pivoted at 0), and needs a run picker.
 */
export type MatrixMode = 'profile' | 'crosstab' | 'composition' | 'interaction' | 'proximity'
// a heatmap's normalisation: crosstab uses none|row|col|total; composition adds log2 enrichment
export type MatrixNormalize = 'none' | 'row' | 'col' | 'total' | 'enrichment' | 'density'
export const RUN_MATRIX_MODES: readonly MatrixMode[] = ['interaction', 'proximity']
export const isRunMatrixMode = (m: string | undefined | null): boolean =>
  !!m && (RUN_MATRIX_MODES as readonly string[]).includes(m)

export interface PlotParam {
  key: string
  label: string
  type: 'int' | 'float' | 'bool' | 'text' | 'select'
  default?: unknown
  min?: number
  max?: number
  step?: number
  options?: { label: string; value: unknown }[]
}

export type ChartType =
  | 'histogram' | 'bar' | 'boxplot' | 'violin' | 'strip'   // numeric
  | 'percent'                                              // % positive of a BOOLEAN (0/1) measure — Wilson CI
  | 'frequency' | 'stacked' | 'stacked100'                 // categorical
  | 'heatmap'                                              // matrix (profile / crosstab) — measure-type independent
  | 'count'                                                // # objects per series (row count) — measure-independent; the segmentation-integrity headline
  | 'trend'                                                // time series: measure mean per timepoint, geom_smooth (LOESS) line over t
  | 'elbow'                                                // HMM state-count comparison: fit vs number of states, from the runs' fit records
  | 'wave'                                                 // proximity profile as one line per population along the distance axis (utils/proximityWave.ts)
  | 'edge'                                                 // a measure along the signed distance to a region edge (utils/edgeProfile.ts)
  | 'survival'                                             // how long bouts last: Kaplan-Meier curves (utils/boutDuration.ts)

export interface PlotSpec {
  id: string
  label: string
  answers?: string   // the question it answers — the picker card's subtitle (required on built-ins, see docs/PLOTS.md)
  // Where the plot is offered. Either a single page (`module`) or several, each with its own subset of
  // `dataSource.popTypes` (`modules`) — the server narrows the list per page, so by the time a spec
  // reaches here `popTypes` already holds only what this page offers. See docs/PLOTS.md.
  module?: string
  modules?: Record<string, string[]>
  // The pages whose plot canvas starts with this plot (docs/todo/GUI_LAYOUT_PLAN.md, M6): placed once,
  // when that page's canvas is first seen empty, and never again — a removed default stays removed.
  // A page named here must be one the spec is offered on (`module`/`modules`).
  defaultOn?: string[]
  // The "+ Plot…" picker's group and schematic (plots/plotPicker.ts). `category` is set on every
  // built-in spec; a plugin's may omit it (→ "Other"). `sketch` overrides the one drawn from the
  // default chart, for a chart type whose shape depends on the spec (a count over frames is a line).
  category?: string
  sketch?: string
  family: 'summary' | 'interactive'
  // the chart types valid for this data source's measures (the panel lets the user switch among
  // them); chart type is INDEPENDENT of the data source (single image vs cross-image set).
  chartTypes: ChartType[]
  whiteboardCompatible?: boolean
  dataSource: {
    // Legacy single-family form. A spec offering a CHOICE uses `popTypes` instead; read both through
    // `plots/popTypes.ts` (popTypeOptions / granularityFor / resolvePopType) rather than branching here.
    popType?: string
    granularity?: 'cell' | 'track'
    // Several population families for ONE plot, each with its OWN granularity (flow/clust/region are
    // cell-grained, live/trackclust track-grained). One pop type per plot at a time — the user picks,
    // and the population manager follows the active plot.
    popTypes?: { popType: string; granularity: 'cell' | 'track'; label?: string }[]
    // The default measure. OPTIONAL: a population summary has none (it counts populations), and a spec
    // using `obsMeasurePatterns` cannot name one ahead of time — both fall back to the discovered list.
    measure?: string
    measureOptions?: string[]
    // when true, the measure list is ALL numeric measurements actually present on the image (the var
    // columns), not the static `measureOptions` — e.g. segmentation QC offers every regionprops/
    // intensity measure the segmentation has. `measure` stays the default (shown first if present).
    measuresFromData?: boolean
    // a per-cell measure plot: offer the image's MARKERS (by channel name) and shape measures beside
    // `measureOptions`, grouped and searchable (utils/measureGroups.ts → summaryMeasurePicks)
    channelMeasures?: boolean
    // measures discovered from the OBS columns by substring, for readouts whose names embed the run and
    // so can't be listed here: the spatial ones (`…cell.min_distance#<target>`, `…cell.contact#<target>`,
    // `…cell.is.aggregate`, `spatial.comp.<basis>.<suffix>`). Complements `measuresFromData`, which
    // discovers from the VAR columns (morphology). See plots/obsMeasures.ts.
    obsMeasurePatterns?: { match: string; label?: string }[]
    // a categorical measure on box/beeswarm/violin/bar plots its per-image category fractions (plot.ts
    // COMPOSITION_CHARTS → request `composition`); opt-in, never inferred from the column
    composition?: boolean
    // optional categorical columns the user may split a measure by (the generic groupBy sub-axis,
    // e.g. an HMM state); '' / absent → no split. Reusable for any categorical obs column.
    groupByOptions?: string[]
    // the split a fresh panel starts with (one of groupByOptions) — `centroid_t` makes a plot a time
    // series by default (populations over time); the user can still clear it.
    defaultGroupBy?: string
    // heatmap (matrix) defaults — `mode` seeds the panel's matrix mode (profile = measures×category
    // signature; crosstab = a "from_to" categorical → transition matrix). `category` optionally pins
    // the default category column (used if present in the discovered obs columns); otherwise the panel
    // picks a sensible one (an HMM-state column for profile, a transitions column for crosstab).
    matrix?: { mode?: MatrixMode; category?: string }
    // A PER-IMAGE METRIC read from an analysis run's sidecars (SPATIAL_PATTERN_PLAN Decision 8): one dot
    // per image, the populations (or interaction pairs) fixed by the run, grouped by image attribute. `source` is a key of the
    // backend's IMAGE_METRIC_SOURCES; `task` names the task that produces it, for the empty state.
    // `pickPops`: the run is keyed by picker populations (`<value_name><path>`), so the population picker
    // selects which to plot instead of the run fixing them (popTypes.ts imageMetricPicksPops)
    // `allPops` plots every row side by side; `slice` names a run's second dimension (proximity bands),
    // held at one value while the other is compared (utils/imageMetricView.ts)
    imageMetric?: ImageMetricSpec & { task: string }
    // display names for the spec's own measure keys (e.g. `nnRatio` → "NN ratio")
    measureLabels?: Record<string, string>
    // a readout fixed by analysis runs rather than the population selection (see isPrecomputedSpec):
    // 'hmmFit' = the HMM state-count elbow from the runs' fit records
    precomputed?: 'hmmFit'
    // offer the discovered categorical obs columns (HMM states, cluster labels) as measures too
    categoricalMeasures?: boolean
    // the plot reads a `spatialAnalysis.regionEdge` run (by name, the header's run picker); `task` names it
    // for the empty state
    edgeRun?: { task: string }
    // a measure before, during and after a contact (utils/contactEvents.ts): the panel adds the contact, the phase
    // and the minutes around it to the request
    contactEvents?: boolean
  }
  scopeModes?: ('per_image' | 'summarised')[]
  params?: PlotParam[]
}

export interface PlotSeries {
  pop: string          // manager-form id (value_name + path), used to match the population colour
  value_name: string
  uID?: string         // source image (cross-image / set-level pooling); '' for single-image
  group?: string       // groupBy sub-axis level (e.g. an HMM state) — '' when not group-splitting
  counts?: number[]
  values?: number[]    // frequency: per-category proportions/counts to plot
  value?: number       // bar: the per-series mean
  sd?: number          // bar: standard deviation
  sem?: number         // bar: standard error of the mean (sd/√n)
  ci95?: number        // bar: half-width of the 95% CI of the mean (≈1.96·sem)
  // boxplot (Tukey): box q1..q3, whiskers lower..upper, plus mean + sample size
  q1?: number; median?: number | null; q3?: number; lower?: number; upper?: number; mean?: number
  n?: number
  // percent: `value` is the observed % positive; lower/upper are the Wilson bounds (asymmetric about
  // it), ci95 the wider half-width for renderers/exports that want one symmetric number
  nPositive?: number
  points?: number[]    // downsampled raw values (boxplot overlay / strip / violin)
  // Parallel to `points`. Per-point identity (track_id for per-track granularity, label for
  // per-cell) — enables point-source linked brushing (LINKED_BRUSHING_PLAN.md Option B): click
  // a dot → write the id into the shared bag. Emitted by the boxplot branch of plot_data.jl
  // when the group's frame carries the identity column; empty when it doesn't (interaction is
  // then inert). Scope for the whole response is on `PlotDataResponse.pointIdKind`.
  pointIds?: number[]
  // Parallel to `points`. Per-point image uID — only emitted for POOLED cross-image responses
  // (`g.uid == ""` on the server-side group + `:uID` on the sub-frame). track_id/label are
  // per-(image, vn) numeric spaces, so without this the frontend collapses every pooled dot to
  // one panel-level `defaultImageUid` fallback and the brush picks up numeric collisions from
  // every image. Absent when the series already carries a single uid (per-image plots).
  pointUids?: string[]
  // The SuperPlot layer (replicate as the unit; plot_data.jl `_superplot!`): each point's replicate
  // (parallel to `points`, which are then the replicate means), and the cells under them with theirs.
  pointUnits?: string[]
  cellPoints?: number[]
  cellUnits?: string[]
  // When each point is an image, a design unit or a replicate (plot_data.jl `_unit_keys!`): the keys of
  // the units behind the series, sorted — NOT parallel to `points`. Read to count their replicates.
  unitKeys?: string[]
  // chartType 'edge': the series' distance bands (app/src/plotting/edge_profile.jl)
  edgeBands?: EdgeBand[]
  // chartType 'survival' (app/src/plotting/bout_duration.jl): one curve, or one per image / replicate. The series'
  // `median` is null when not reached, `n` counts the bouts in the curves, `nLeftOut` those whose start was not seen
  boutCurves?: BoutCurve[]
  followed?: number | null
  nLeftOut?: number
  nUnits?: number
  nTracks?: number
  // per partner: the targets in range over all the tracks' cells, and those of them without a track
  nInRange?: number
  nNoTrack?: number
}

// A series target = a population on a specific segmentation, plus the pop_type it's fetched under.
// Plotting several lets the user overlay populations from DIFFERENT segmentations (value_names) AND
// different pop_types (e.g. a track plot mixes `live` /_tracked with `track` gates) on one plot. The
// panel groups targets by popType and fetches once per group. Sent to POST /api/plot_data as
// `series: [{valueName, pop}]` (one request per popType).
export interface SeriesTarget { valueName: string; pop: string; popType: string }

// GET /api/plots/populations response — populations available across the selected images, grouped
// by segmentation (the read-only series picker for the summary canvas). Each population carries the
// `popType` it must be fetched under (live | track | …).
export interface SegmentationPops {
  valueName: string
  // `uid` is the population's stable gating-map identity (see `PopulationTree._fresh_pop_uid`).
  // Empty for synthetic pops that don't live in the map (`/labels`, the "all cells" root, derived
  // `_tracked` sets); callers fall back to `(popType, path)` matching in that case. Used by
  // `plots/reresolvePops` to keep a plot capture's populations selectable across a pop rename.
  // `granularity` is what ONE row of this pop is on a plot (server `is_track_pop`): `track` for a
  // track-gated pop and a derived `_tracked` set, `cell` for a plain gate.
  // `run` is the clustering run a cluster pop picks from ("" for a gate) — the picker's run filter
  // (`utils/popRuns.ts`).
  populations: { path: string; name: string; colour: string; popType: string; uid: string
                 granularity?: 'cell' | 'track'; run?: string; runAt?: string }[]
}

// one heatmap cell — value is the mean (profile) / count|rate (crosstab); n/count carry the sample size
export interface MatrixCell {
  x: string; y: string; value: number; n?: number; count?: number
  // interaction matrix only: the permutation-test result for this population PAIR. These ride along on
  // the cell so significance needs no second request — see plot_data.jl `_interaction_matrix`.
  zScore?: number; pValue?: number; significance?: string
  // proximity matrix only: how many images the mean enrichment averages (plot_data.jl `_proximity_matrix`),
  // the band's place on the distance axis (signed µm for a region-edge run; null = an open band) and
  // the mean share of the band's cells — what the wave line draws
  nImages?: number
  lo?: number | null; hi?: number | null; share?: number | null
  // the mean density in the band (cells per mm², mm³ on a stack) — a region-edge run with band areas only
  density?: number | null
  nDensityImages?: number   // how many of the `nImages` the density averages (those with band areas)
}

// one raw datapoint row (chartType "raw") — the per-cell/track value behind a plot, with the identity
// needed to reproduce it externally (Prism etc): source image, label/track id, segmentation, pop, and
// the optional groupBy level. `value` is numeric for a continuous measure, a category string otherwise.
export interface RawRow {
  uID: string; value_name: string; pop: string
  label?: string; track_id?: string; group?: string   // only present where meaningful (label = cell id)
  slice?: string   // a per-image metric's second dimension: a proximity run's band
  // a replicate row (statUnit "replicate"): uID is empty, the row is one replicate's mean over these images
  replicate?: string; imageUids?: string[]; n_images?: number
  value: number | string
}

// Server-side between-group hypothesis test result — see docs/todo/STATS_ANNOTATIONS_PLAN.md.
// Present on the response only when the request carried `stats: { enabled: true }` AND the
// chart type is bar/boxplot/points/violin/strip AND at least two series had ≥2 finite values.
export interface StatsComparisonPair {
  a: string
  b: string
  pAdj: number
  significance: string   // 'ns' | '*' | '**' | '***' | '****'
}
export interface ComparisonsResult {
  test: string           // 'ttest' | 'mannwhitney' | 'anova' | 'kruskal'; paired: 'signedrank' | 'pairedttest' | 'friedman' | 'rmanova'
  groups: string[]       // server labels — match the `grp || sid || uid` derivation of each series
  n: number[]
  means: number[]
  medians: number[]
  statistic: number      // NaN if the test type didn't expose a statistic field
  pValue: number
  significance: string
  methodNote: string     // e.g. "Mann-Whitney U (two-sided)"
  // Why `auto` chose this test, stated by the side that decides (stats.jl `_auto_reason`) — e.g.
  // "2 groups → Mann-Whitney U (rank-based)". Empty when the user named the test. Never re-derive it in
  // the frontend: that forks the rule, and the tooltip would go on claiming a basis that changed.
  autoReason?: string
  comparisonPairs: StatsComparisonPair[]   // Bonferroni-adjusted; empty for 2-group tests (the omnibus IS the pair)
  letters?: string[]      // Compact Letter Display, per group (parallel to `groups`); groups sharing a letter don't differ
  // 'population': letters are per population (attribute groups tested within each population), so they
  // compare within one population only; the renderer draws each in its box's series colour. Absent = one family.
  lettersScope?: 'population'
  // QC on the comparison itself (stats.jl `stats_qc_findings`): cells counted as replicates, too few
  // images for any test to reach p < 0.05. Catalog text, same shape as a per-image QC finding.
  findings?: QcFinding[]
  // How the dots' units (images / replicates) sit across the compared series (`replicate_pairing`):
  // the panel offers "Paired" only for 'paired' / 'partial'. `paired` = the test ran within units.
  pairing?: 'paired' | 'partial' | 'unpaired' | 'none'
  paired?: boolean
}

export interface UnevenImages { images: string[]; leftOut: boolean }
/** Plotted cluster populations picked before their clustering was re-run, and the images where that holds. */
export interface StalePops { pops: string[]; images: string[] }

export interface PlotDataResponse {
  chartType: ChartType | 'points' | 'matrix' | 'raw'
  measure: string
  measureType?: 'numeric' | 'categorical'   // auto-detected; drives which charts the panel offers
  // Scope for `PlotSeries.pointIds` — 'track' → linkedSelection scope 'tracks',
  // 'cell' → 'cells'. Absent when the response carries no point ids (older payloads, or a
  // chart type that doesn't emit raw points).
  pointIdKind?: 'track' | 'cell'
  // the measure is 0/1 throughout — the panel then also offers the `percent` ("% positive") chart. A
  // data property, not a column-name list, so a new boolean measure needs no registration.
  measureBoolean?: boolean
  granularity: string
  scope?: 'per_image' | 'summarised'
  groupBy?: string | null  // categorical column the series were sub-split by (null when none)
  binEdges?: number[]      // histogram
  categories?: string[]    // frequency
  // frequency over a NAMED cluster column (plot_data.jl `_attach_cluster_names!`): per `"{uID}|{valueName}"` (uID "" on a single-image plot), name → the raw cluster IDs pooled
  // under it there, so a linked-brush chip selects its cells by the TARGET image's own names
  categoryMembers?: Record<string, Record<string, string[]>>
  series: PlotSeries[]
  // matrix/heatmap (chartType "matrix"): a pooled grid — xLabels × yLabels with flat `cells`.
  matrixMode?: MatrixMode
  xLabels?: string[]
  yLabels?: string[]
  cells?: MatrixCell[]
  rows?: RawRow[]          // chartType "raw": per-datapoint export rows (identity + value)
  valueLabel?: string      // colour-scale label ("mean" / "z-score" / "count" / "P(to|from)" …)
  zscore?: boolean         // profile: rows standardised → diverging colour scale
  normalize?: string       // crosstab/composition normalisation (none|row|col|total|enrichment)
  category?: string        // the categorical column the matrix was built from
  curves?: HmmFitCurve[]   // chartType "elbow": one curve per family of HMM runs differing only in K
  fit?: HmmFitSummary      // profile over an HMM state column: the run's fit record (rows = its modelled measures first)
  fitMixed?: boolean       // ...whose plotted images hold different runs: no `fit`, rows as requested
  // images that hold only some of a replicate's populations (or "Split by" levels): drawn all the same, or left out (`sharedImages`)
  unevenImages?: UnevenImages
  stalePops?: StalePops   // their cluster numbers may now be other groups (plot_data.jl `_attach_stale_pops!`)
  comparisons?: ComparisonsResult   // between-group stats, present only when requested + applicable
  // per-image metric (imageMetric): the run plotted, every run on the images, and the run's populations
  suffix?: string
  suffixes?: string[]
  pops?: string[]
  // a sliced per-image metric (proximity bands): what is on x, the held dimension's values and the one drawn
  compare?: 'pops' | 'slices'
  atOptions?: string[]
  at?: string
  // images left out of the plot: their same-named run measured something else (structure, populations,
  // bands or null) — every per-image metric source and the proximity matrix (`matching_run_images`,
  // image_metrics.jl, plot_data.jl) — or they lack the run (edge profile, edge_profile.jl) or
  // the measure (bout duration, bout_duration.jl; around a contact, contact_events.jl)
  nSkipped?: number
  // chartType 'survival' of a contact: what one bout is, and how many images can be followed per partner, have an
  // untracked target, or need their contacts run again first
  boutPer?: BoutPer
  partnerLists?: { ready: number; untracked: number; rerun: number }
  popFractionsChanged?: boolean   // a track run's share rows: today's gates give other shares than it clustered on
  // proximity from a region edge: the axis is signed (negative inside, 0 = the edge), per-column band
  // edges aligned with `xLabels` (null = open)
  signed?: boolean
  edgeName?: string
  // the unit of each cell's `density` ("cells/mm²" | "cells/mm³"); null = the run measured no band area
  // composition per area (`matrixNormalize: 'density'`, region_area.jl): the tissue outline used, the
  // region-edge runs every image has (the picker's options), each column's area (mm² / mm³) and, when
  // there is no density, which images lacked an outline and why
  tissueEdge?: string
  tissueEdges?: string[]
  xAreas?: (number | null)[]
  densityProblems?: Record<string, string[]>
  densityUnit?: string | null
  bandLo?: (number | null)[]
  bandHi?: (number | null)[]
  // chartType 'edge': the band width and per-side limit (µm) and the unit actually applied — `track` falls
  // back to `cell` on data without tracks
  bandWidth?: number
  maxDist?: number | null
  weighting?: 'track' | 'cell'
  // chartType 'survival': one pooled curve per series ('individual') or one per image / replicate ('image')
  statUnit?: 'individual' | 'image'
  // around a contact (app/src/plotting/contact_events.jl): the phase(s) and readout drawn, what stands behind each
  // series and what is left out, the shortest and longest window measured (min), and with `raw` every contact
  eventView?: EventView
  eventReadout?: EventReadout
  eventFlag?: string
  eventCounts?: EventCount[]
  spans?: number[]
  eventRows?: EventRow[]
  // how the images' tracks are read, for a movement measure: in the plane or in 3D
  nInPlane?: number
  nIn3D?: number
  // which null the run's p-values came from, in words — "" / absent = the plain whole-tissue shuffle;
  // set for a stratified ("Keep position along") Interaction matrix or Spatial pattern run
  // (`null_model_note`, app/src/ai/spatial.jl)
  nullNote?: string
}
