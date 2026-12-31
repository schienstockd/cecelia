// The HMM states / transitions panels' shared fetch: one `frequency` aggregation over the HMM column
// (POST /api/plot_data, popType=trackclust, granularity=cell, scope=summarised), one series per shown
// population — or per cluster when none is shown (groupBy=clusters.<suffix> + collapseSeries).
//
// Extracted so the latest-request rule is unit-testable. The panels are reused across a clustering-run
// switch (no :key on the suffix), so a slower response for the PREVIOUS run can resolve after the
// current one: `isCurrent()` (from `debouncedLatest`) is checked after the await and a superseded reply
// returns `null`, never rows. Group labels are resolved from the pops captured with the request, not
// whatever the panel shows by the time the reply lands.
import { postJson, tryApi } from './api'
import { popRowLabels } from './popName'
import { clusterMeasure } from './clusterMeasure'
import type { PlotDataResponse, PlotSeries, StalePops } from '../plots/types'

export interface HmmPop { path: string; name: string }

export interface HmmFrequencyArgs {
  projectUid: string
  setUid: string | null
  imageUids: string[]
  suffix: string                 // clustering run — the per-cluster groupBy column
  measure: string                // live.cell.hmm.<state|transitions>.<measure>
  shownPops: readonly HmmPop[]   // highlighted pops → per-population; [] → per-cluster
}

export type HmmFrequencyResult =
  | { ok: false; error: string }
  | { ok: true; categories: string[]; groups: { group: string; values: number[] }[]
      stalePops?: StalePops }   // shown populations picked before a re-run, absent when none is

export function hmmFrequencyBody(a: HmmFrequencyArgs): Record<string, unknown> {
  const popMode = a.shownPops.length > 0
  const popType = 'trackclust'
  const body: Record<string, unknown> = {
    projectUid: a.projectUid, popType, granularity: 'cell',
    chartType: 'frequency', measure: a.measure, normalize: true, scope: 'summarised',
    pops: popMode ? a.shownPops.map(p => p.path) : ['root'],
    ...(popMode ? {} : { groupBy: clusterMeasure(popType, a.suffix), collapseSeries: true }),
  }
  if (a.setUid) { body.setUid = a.setUid; if (a.imageUids.length) body.imageUids = a.imageUids }
  else if (a.imageUids[0]) body.imageUid = a.imageUids[0]
  return body
}

/** Fetch and label the series; `null` when superseded (a newer request exists) — apply nothing.
 *  `signal` (the scheduler's) stops the request itself; its abort rejects past `tryApi`. */
export async function fetchHmmFrequency(a: HmmFrequencyArgs, isCurrent: () => boolean,
                                        signal?: AbortSignal): Promise<HmmFrequencyResult | null> {
  const pops = [...a.shownPops]
  const popMode = pops.length > 0
  const res = await tryApi(postJson<Partial<PlotDataResponse>>('/api/plot_data', hmmFrequencyBody(a), { signal }))
  if (!isCurrent()) return null
  if (!res.ok) return { ok: false, error: res.error }
  const r = res.data ?? {}
  // pop series come back as "value_name + path"; match to the shown pop for a clean label.
  // two pops sharing a name would merge into one group: name each by as much path as tells it apart
  const popNames = popRowLabels(pops)
  const labelOf = (s: Partial<PlotSeries>) => popMode
    ? (popNames[pops.findIndex(p => String(s.pop) === (String(s.value_name ?? '') + p.path) || String(s.pop) === p.path)] ?? String(s.pop))
    : `cluster ${s.group}`
  return {
    ok: true,
    categories: (r.categories ?? []).map(c => `${c}`),
    groups: (r.series ?? []).map(s => ({ group: labelOf(s), values: s.values ?? [] })),
    ...(r.stalePops ? { stalePops: r.stalePops } : {}),
  }
}
