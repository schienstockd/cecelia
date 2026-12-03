import { channelColumnName } from './channelNames'
// Which heatmap features (rows) a cluster heatmap offers and requests. Extracted from
// useClusterContext / ClusterHeatmapPanel so the run-switch rules are unit-testable (docs/DEV.md).
//
// A host can change the clustering run under a mounted heatmap — the Analysis board's popType select
// (cells ↔ tracks) and both hosts' suffix select. Cell runs cluster on cell columns, track runs on
// track columns, so a feature list from one run is meaningless for the other: requesting it makes the
// backend answer "matrix profile needs at least one measure column present in the data".

/**
 * The feature options for the run being shown, or `[]` while the metadata on hand belongs to another
 * popType (the channels request for the new one is still in flight). `[]` means "not known yet": the
 * heatmap neither requests nor reconciles its pick against it.
 */
export function clusterFeatureOptions(i: {
  clusterFeatures: Record<string, string[]>
  fallback: string[]
  suffix: string
  loadedPopType: string | null
  popType: string
  exclude?: RegExp
}): string[] {
  if (i.loadedPopType !== i.popType) return []
  const all = i.clusterFeatures[i.suffix] ?? i.fallback
  return i.exclude ? all.filter(f => !i.exclude!.test(f)) : all
}

/**
 * Reconcile a persisted feature pick with the current run's options (`opts` non-empty):
 *  - never picked (`undefined`) → every option (the out-of-the-box default);
 *  - an explicit empty pick → stays empty (the user unticked everything);
 *  - a pick sharing NOTHING with the options → it came from another run → every option;
 *  - otherwise → the pick minus the columns this run doesn't have, PLUS the options that are new since
 *    `seen` (the options the pick was last reconciled against). A re-run with another basis renames its
 *    columns: without the second half only the columns whose name survived (a region run's
 *    `cells_per_window`) stayed ticked and the new populations never showed. An option in `seen` but
 *    not in the pick was unticked by the user and stays unticked. `seen` unknown (a pick saved before
 *    it was recorded) → nothing is added.
 * A raw intensity column in the pick (`mean_intensity_0`, saved before features were channel names) is
 * first named with `channelNames` (`channelColumnName`).
 */
export function reconcileHeatmapFeatures(picked: string[] | undefined, opts: string[],
                                         channelNames: string[] = [], seen?: string[]): string[] {
  if (picked === undefined) return [...opts]
  if (!picked.length) return []
  // a pick saved before features were channel names holds raw columns — name them first
  const keep = [...new Set(picked.map(f => channelColumnName(f, channelNames)))].filter(f => opts.includes(f))
  if (!keep.length) return [...opts]
  const added = seen ? opts.filter(f => !seen.includes(f) && !keep.includes(f)) : []
  return [...keep, ...added]
}

/** The features to REQUEST: the pick restricted to the run's options (never a column it lacks). */
export function heatmapRequestFeatures(picked: string[], opts: string[]): string[] {
  return picked.filter(f => opts.includes(f))
}
