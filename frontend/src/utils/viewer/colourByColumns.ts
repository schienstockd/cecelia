import { getJson, tryApi } from '../api'
import { measurePickGroups, type SearchGroup } from '../searchSelect'
import { lensLabel } from './lensQuery'
import { isAfColumn, measureGroups } from '../measureGroups'
import { cellMeasureLabel } from '../cellMeasureLabel'
import { clusterRunOf } from '../clusterMeasure'

/**
 * The columns a viewer can colour tracks and labels by, from `/api/gating/channels`:
 * - `cells`: the segmentation's cell obs columns;
 * - `trackClusters`: the track table's `clusters.*` runs not already a cell column (colour-by broadcasts a
 *   track column to its cells) — the viewer's *Track clusters* pick, the one way to paint points, mask and
 *   ribbons by a track clustering;
 * - `markers` / `afMarkers`: the intensity columns by channel NAME (`CD4`, `nuc_CD4` / `af_CD4`), split on
 *   the raw column (`isAfColumn`, the pickers' *AF-corrected channels* rule) — `markerColumns` is aligned
 *   with the route's raw `channels`.
 * Every colour-by reader on the server accepts any of them (`selectable_cols` resolves the name).
 */
export interface ColourByColumns { cells: string[]; trackClusters: string[]; markers: string[]; afMarkers: string[] }

export const NO_COLOUR_BY: ColourByColumns = { cells: [], trackClusters: [], markers: [], afMarkers: [] }

export function colourByColumns(j: { obsColumns?: string[]; trackColourColumns?: string[];
                                     markerColumns?: string[]; channels?: string[] }): ColourByColumns {
  const cells = [...new Set(j.obsColumns ?? [])]
  const trackClusters = [...new Set(j.trackColourColumns ?? [])].filter(c => !cells.includes(c))
  const seen = new Set([...cells, ...trackClusters])
  const markers: string[] = [], afMarkers: string[] = []
  ;(j.markerColumns ?? []).forEach((name, i) => {
    if (seen.has(name)) return
    seen.add(name)
    ;(isAfColumn(j.channels?.[i] ?? '') ? afMarkers : markers).push(name)
  })
  return { cells, trackClusters, markers, afMarkers }
}

/** every column the picker offers, track clusters first */
export const allColourBy = (c: ColourByColumns): string[] => [...c.trackClusters, ...c.cells, ...c.markers, ...c.afMarkers]

/** [] on any failure — an empty picker hides itself */
export async function fetchColourByColumns(projectUid: string, imageUid: string, valueName: string,
                                           signal?: AbortSignal): Promise<ColourByColumns> {
  if (!projectUid || !imageUid || !valueName) return NO_COLOUR_BY
  // an abort is rethrown by `tryApi`, not folded into NO_COLOUR_BY — the caller's scheduler owns it
  const r = await tryApi(getJson<Parameters<typeof colourByColumns>[0] | null>(
    '/api/gating/channels', { query: { projectUid, imageUid, valueName }, signal }))
  return r.ok && r.data ? colourByColumns(r.data) : NO_COLOUR_BY
}

/** The images a region run on `valueName` was made over (its `partOf`, the route's `clusterMembers` — the
 *  cluster pages' read), [] on any failure. A lens query writes its score column on every one of them. */
export async function fetchRegionRunMembers(projectUid: string, imageUid: string, valueName: string,
                                            suffix: string): Promise<string[]> {
  if (!projectUid || !imageUid || !valueName) return []
  const r = await tryApi(getJson<{ clusterMembers?: Record<string, string[]> } | null>(
    '/api/gating/channels', { query: { projectUid, imageUid, valueName, popType: 'region' } }))
  return (r.ok && r.data?.clusterMembers?.[suffix]) || []
}

/** How a colour-by column reads: a lens by its name, a per-cell measure in words (`cellMeasureLabel`),
 *  a marker / anything else as is. */
export const colourByLabel = (col: string, lensNames: Record<string, string> = {}): string =>
  col.startsWith('spatial.lens.') ? lensLabel(col, lensNames) : cellMeasureLabel(col)

/** A cell column's region run: `regions.<run>` and its composition columns `spatial.comp.<pop>.<run>`
 *  (`_comp_col`, app/src/spatial.jl) — the longest known run the name ends with; null otherwise. */
function regionRunOf(col: string, runs: readonly string[]): string | null {
  if (col.startsWith('regions.')) return col.slice('regions.'.length)
  if (!col.startsWith('spatial.comp.')) return null
  return runs.filter(r => col.endsWith(`.${r}`) && col.length > `spatial.comp..${r}`.length)
    .sort((a, b) => b.length - a.length)[0] ?? null
}

/** The colour-by picker's groups, after the default: the track clusterings (by run name), the lens scores
 *  (Find similar's score maps), the cell columns in the measure pickers' families (`measureGroups` —
 *  behaviour, contacts & distances, clusters, other) with the regions split ONE GROUP PER RUN (the region,
 *  then each population's share nearby), then the markers and the AF-corrected ones. '' = the default
 *  colouring, labelled `none`. A label that is not the stored name shows that name on hover. */
export function colourByGroups(c: ColourByColumns, lensNames: Record<string, string> = {},
                               none = 'Populations'): SearchGroup[] {
  const lens = c.cells.filter(x => x.startsWith('spatial.lens.'))
  const rest = c.cells.filter(x => !x.startsWith('spatial.lens.'))
  const runs = rest.filter(x => x.startsWith('regions.')).map(x => x.slice('regions.'.length))
  const runOf = new Map(rest.map(x => [x, regionRunOf(x, runs)] as const))
  const families = measureGroups({ obsColumns: rest.filter(x => runOf.get(x) === null) })
  const regionGroups = runs.map(r => ({ title: `Regions · ${r}`,
    cols: [`regions.${r}`, ...rest.filter(x => x !== `regions.${r}` && runOf.get(x) === r)] }))
  const track = new Set(c.trackClusters)
  const label = (x: string): string => {
    if (track.has(x)) return clusterRunOf('trackclust', x) || x
    const r = runOf.get(x)
    if (r != null) return x.startsWith('regions.') ? 'Region' : `${x.slice('spatial.comp.'.length, -(r.length + 1))} nearby`
    return colourByLabel(x, lensNames)
  }
  // the run groups sit where the Regions family would; region columns of no run, and the rest, follow them
  const tail = new Set(['Regions', 'Other measures'])
  const after = families.filter(g => tail.has(g.title))
  return measurePickGroups([{ title: 'Track clusters', cols: c.trackClusters },
                            { title: 'Lens scores', cols: lens },
                            ...families.filter(g => !tail.has(g.title)), ...regionGroups, ...after,
                            { title: 'Markers', cols: c.markers },
                            { title: 'AF-corrected markers', cols: c.afMarkers }].filter(g => g.cols.length),
                           label, [{ value: '', label: none }],
                           x => (x.startsWith('spatial.lens.') ? '' : label(x) !== x ? x : ''))
}
