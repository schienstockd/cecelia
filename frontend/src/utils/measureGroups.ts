// THE grouping of measure columns for every picker that offers them — the gate axis selects, the
// pairs-matrix channel picker, the population manager's filter conditions and the clustering feature
// picker. Pure (name + provenance based), so it is unit-testable and every picker groups identically.
//
// WHY this exists. `/api/gating/channels` hands back one `columns` array holding BOTH the shape
// descriptors and the per-channel intensities, and every picker rendered it verbatim — so `area`,
// `ellipticity_prolate`, `SHG` and `CD169-Kat` sat in one undifferentiated run and you had to know the
// panel to tell a morphology measure from a marker. Only the centroid axes were grouped
// ("Spatial / Time"), because they arrive on a separate key. This applies the same treatment to the
// rest: the split already exists in the data (`channels` names the intensity columns), it just never
// reached the UI.
//
// DISPLAY ONLY. Groups carry the RAW column names; the caller still maps each through its own label
// function (`colLabel` / `channelLabel`), so nothing downstream — a stored gate, a CSV, the REPL —
// can be desynchronised by a heading.

import { isCentroidAxis } from './gatingAxes'
import { popTypeInfo } from '../plots/popTypeRegistry'
import { channelColumnName } from './channelNames'
import { measurePickGroups, type SearchGroup } from './searchSelect'
import { cellMeasureKind, cellMeasureLabel, parseCellMeasure, rawNameTip } from './cellMeasureLabel'

/** One titled block of a picker: an `<optgroup>`, or a titled chip/checkbox list. */
export interface MeasureGroup {
  title: string
  cols: string[]
}

export interface MeasureGroupsInput {
  /** cell var columns in the order the server lists them (morphology + intensity). */
  columns?: string[]
  /** whole-track motility columns — a family of their own, never morphology. */
  trackColumns?: string[]
  /** the intensity columns specifically, when the endpoint names them (`channels`). */
  channels?: string[]
  /** obsm centroid axes — `centroid_x`/`_y`/`_z` + `centroid_t`. */
  spatialAxes?: string[]
  /** per-cell obs measures (`live.*`, `clusters.*`, `regions.*`, `track_id`, …). */
  obsColumns?: string[]
  /** 'track'/'trackclust' → the endpoint's `columns` IS the motility table (see below). */
  popType?: string
}

// An intensity var column. Mirrors Julia `channel_columns` (`label_props.jl`), which filters vars on
// `(^|_)<measure>_intensity_\d+$` — so `mean_intensity_0` and `nuc_median_intensity_2` both match.
// Used as a FALLBACK for the callers whose endpoint branch returns no `channels` key (track gating
// returns `cellMeasures` + `channelNames` only), and as belt-and-braces before the lists have loaded.
const INTENSITY_COL = /(^|_)(?:mean|median)_intensity_\d+$/
export const isIntensityColumn = (col: string): boolean => INTENSITY_COL.test(col)
// A per-cell autofluorescence-corrected copy of an intensity column (`segment.afCells` writes
// `af_<measure>_intensity_<i>`, shown as `af_<channel>`) — offered under its own heading so a picker
// never mixes a corrected marker into the measured ones unnoticed.
const AF_COL = /^af_(?:mean|median)_intensity_\d+$/
export const isAfColumn = (col: string): boolean => AF_COL.test(col)

// For track gating/clustering the endpoint's `columns` IS the per-track motility table
// (`live.track.speed`, `…straightness`) — not morphology. A caller that knows only the popType (the
// gate axis picker) gets that routing for free; one that receives BOTH lists (the clustering feature
// picker: motility on `columns`, cell vars on `cellMeasures`) names them explicitly instead.
// Track-grained = the registry's `grain: 'track'` (track, trackclust).
export const isTrackPopType = (popType?: string): boolean => popTypeInfo(popType)?.grain === 'track'

/** A motility column without its `live.track.` family (`live.track.speed` → `speed`); other names pass
 *  through. Display-only; a stat row, card footer or axis title goes through `cardStatLabel`, which uses it. */
export const shortTrackMeasure = (name: string): string => name.replace(/^live\.track\./, '')

/** A behaviour card's stat name (footer row, stat box, cell-card detail): a per-cell measure in words
 *  (`live.cell.speed` → `Speed`, `cellMeasureLabel`), else without its `live.track.` / `live.cell.`
 *  family; anything else (`motif.distance`) as served. Display-only. */
export const cardStatLabel = (name: string): string =>
  parseCellMeasure(name)?.label ?? shortTrackMeasure(name).replace(/^live\.cell\./, '')

// obs families, in the order a picker shows them; first match wins. Grouped by measure KIND, not by the
// `live.` prefix: that prefix only says the run was over tracked cells (`pop_namespace`), so a contact or
// edge-distance run over tracked cells is still a spatial readout (`cellMeasureKind`), and the
// behaviour group keeps speed, HMM states and the other tracked-motion columns.
const OBS_FAMILIES: { title: string; test: (c: string) => boolean }[] = [
  { title: 'Behaviour', test: c => /^live\./.test(c) && cellMeasureKind(c) !== 'spatial' },
  { title: 'Contacts & distances',test: c => cellMeasureKind(c) === 'spatial' },
  { title: 'Clusters',  test: c => /^clusters\./.test(c) },
  { title: 'Regions',   test: c => /^(?:regions|spatial)\./.test(c) },
]
/** The obs measures a measure picker offers by default (a task spec's `allObs` offers every one): the
 *  tracked-cell behaviour (`live.*`) and the per-cell spatial readouts — contacts and distances —
 *  whichever namespace they were banked under. Chosen by measure KIND, like the families above: the
 *  `live.`/`flow.` prefix only says whether the run was over tracked cells, so a prefix test offered a
 *  tracked run's contacts and hid an untracked run's. */
export const isDefaultObsMeasure = (c: string): boolean =>
  /^live\./.test(c) || cellMeasureKind(c) === 'spatial'
// track ids, cell_id, track_state/generation — filterable, but not a measure family of their own.
const OBS_REST_TITLE = 'Other measures'

/**
 * Split the offered measure columns into titled groups.
 *
 * Order is fixed (track → morphology → channels → AF-corrected channels → spatial → obs families) so two pickers fed
 * different subsets still agree on where a heading sits. Empty groups are dropped, and a column is
 * emitted ONCE even if it arrives on two keys (legacy data lists centroids as ordinary vars *and* on
 * `spatialColumns`, which is why the gate select used to offer `centroid_x` twice).
 *
 * Within a group the caller's order is preserved — pass a sorted list to get sorted options.
 */
export function measureGroups(input: MeasureGroupsInput): MeasureGroup[] {
  // popType-only callers hand the motility table over as `columns`; re-route it rather than titling
  // `live.track.speed` "Morphology". A caller that named `trackColumns` meant what it said.
  const routeTrack = isTrackPopType(input.popType) && !input.trackColumns
  const columns = routeTrack ? [] : (input.columns ?? [])
  const track   = routeTrack ? (input.columns ?? []) : (input.trackColumns ?? [])
  const spatial = input.spatialAxes ?? []
  const obs     = input.obsColumns ?? []
  const declared   = new Set(input.channels ?? [])
  const spatialSet = new Set(spatial)

  const seen = new Set<string>()
  const groups: MeasureGroup[] = []
  const push = (title: string, cols: string[]) => {
    const fresh = cols.filter(c => !seen.has(c) && (seen.add(c), true))
    if (fresh.length) groups.push({ title, cols: fresh })
  }

  const isChannel = (c: string) => declared.has(c) || isIntensityColumn(c)
  const isSpatial = (c: string) => spatialSet.has(c) || isCentroidAxis(c)

  push('Track measures', track.filter(c => !isSpatial(c)))
  push('Morphology', columns.filter(c => !isChannel(c) && !isSpatial(c)))
  push('Channels', columns.filter(c => isChannel(c) && !isAfColumn(c)))
  push('AF-corrected channels', columns.filter(isAfColumn))
  // declared obsm axes first, then any centroid column the data surfaces as an ordinary var
  push('Spatial / Time', [...spatial, ...columns.filter(isSpatial), ...track.filter(isSpatial)])
  for (const f of OBS_FAMILIES) push(f.title, obs.filter(f.test))
  push(OBS_REST_TITLE, obs)

  return groups
}

/** Every column the groups offer, flattened back into one list (validity checks / select-all). */
export const groupedCols = (groups: MeasureGroup[]): string[] => groups.flatMap(g => g.cols)

// Regionprops that are bookkeeping, not measurements: the label index, the bounding box, the centroid,
// the raw inertia tensor. Hidden from every "plot a measure" list (new measurements no longer save bbox,
// existing tables still carry `bbox-*`).
export const STRUCTURAL_COL = /^(label$|bbox[-_]|centroid[-_]|inertia_tensor)/

/** What a per-cell summary plot can offer as its measure, for one (image, segmentation) set. */
export interface SummaryMeasureInput {
  /** var columns (morphology + intensity), as `/api/gating/channels` lists them. */
  columns: readonly string[]
  /** the intensity subset of `columns`. */
  channels: readonly string[]
  /** obs columns present — only the spec's own `options` are taken from these. */
  obsColumns: readonly string[]
  /** display names by channel index (`channelNames`). */
  channelNames: readonly string[]
  /** the spec's static measures (`measureOptions`), offered when the data has them. */
  options: readonly string[]
}

/**
 * The measure picker of a per-cell summary plot — markers, shape and the spec's own measures — as
 * titled groups for `SearchSelect` (a 40-channel panel is unreadable as one flat list).
 *
 * A channel's VALUE is its stored name (`channelColumnName`: `CD4`, `nuc_CD4`), so a saved panel and a
 * multi-image plot ask every image for the same marker whatever its channel order; the backend names a
 * raw request the same way (plot_data.jl `_named_measure`). Morphology is alphabetical, channels keep
 * channel order. Grouping is `measureGroups`, so this reads like every other measure picker.
 */
export function summaryMeasurePicks(input: SummaryMeasureInput): SearchGroup[] {
  const names = [...input.channelNames]
  const shadow = [...input.columns, ...input.obsColumns]
  const chans = new Set(input.channels)
  const isChan = (c: string) => chans.has(c) || isIntensityColumn(c)
  const vars = input.columns.filter(c => !STRUCTURAL_COL.test(c))
  const morph = vars.filter(c => !isChan(c)).sort((a, b) => a.localeCompare(b))
  const present = new Set(shadow)
  const groups = measureGroups({
    columns: [...morph, ...vars.filter(isChan)], channels: [...input.channels],
    obsColumns: input.options.filter(o => present.has(o)),
  })
  // a marker's stored value IS its name, so the value doubles as the label; a per-cell obs measure reads
  // in words with its stored name on hover (`cellMeasureLabel` leaves a marker name as it is)
  const named = groups.map(g => ({ title: g.title, cols: g.cols.map(c => isChan(c) ? channelColumnName(c, names, shadow) : c) }))
  return measurePickGroups(named, cellMeasureLabel, [], c => rawNameTip(c, cellMeasureLabel(c)))
}
