// Grouped population picker (SPATIAL_REGIONS_PLAN.md Decision 14, BRANCHING_PLAN.md Decision 2).
// The backend `/api/plots/populations` tags every population with `granularity`
// ("cell" | "track" | "branch") and `category` ("gated" | "clustered" | "region" | "tracked" |
// "aggregated") — derived once, server-side, from (popType, path). This helper turns the
// per-segmentation groups into ordered, labelled chip groups (*"Cells · Gated"*, …) so the user
// sees WHAT they are choosing (cells vs tracks vs branches; gated vs clustered vs region) instead
// of one flat undifferentiated strip. Pure/presentational — selection stays keyed on `value`.

import type { ParamDef } from '../tasks/types'
import { popRuns, runGroupKey, runListed, shownRuns, type RunPicks, type RunPop } from './popRuns'

export interface PopOption {
  label: string; value: string; colour?: string; path?: string[]
  /** segmentation, pop type, clustering run + when it ran — what the run filter reads (`popRuns.ts`) */
  vn?: string; popType?: string; run?: string; runAt?: string
}
/** One segmentation × pop type of a group whose pops come from two or more clustering runs. */
export interface PopRunRow { vn: string; popType: string; pops: RunPop[]; all: string[]; shown: string[] }
export interface PopGroupDef { title: string; opts: PopOption[]; runs?: PopRunRow[] }

export interface RawPop {
  path: string; name: string; colour?: string
  popType?: string; granularity?: string; category?: string; run?: string; runAt?: string
}
export interface RawGroup { valueName: string; populations: RawPop[] }

const GRAN_LABEL: Record<string, string> = { cell: 'Cells', track: 'Tracks', branch: 'Branches' }
const CAT_LABEL: Record<string, string> = {
  gated: 'Gated', clustered: 'Clustered', region: 'Regions', tracked: 'Tracked', aggregated: 'Aggregated',
}
// header order: cells before tracks before branches; within each, gated → clustered → region → tracked → aggregated
const ORDER = [
  'cell:gated', 'cell:clustered', 'cell:region', 'cell:aggregated',
  'track:gated', 'track:tracked', 'track:clustered', 'track:aggregated',
  'branch:gated',
]

function optOf(g: RawGroup, p: RawPop): PopOption {
  const value = `${g.valueName}${p.path}`              // "A" + "/_tracked" → "A/_tracked"
  const label = p.path === '/' ? `${g.valueName} · all` : value   // backend all-cells root
  // `path` lets ChipSelect draw the gating tree, each chip showing only its own name.
  return { label, value, colour: p.colour, path: [g.valueName, ...p.path.split('/').filter(Boolean)],
           vn: g.valueName, popType: p.popType, run: p.run, runAt: p.runAt }
}

/**
 * Group tagged populations under "<granularity> · <category>" headers, in a stable order.
 * Unknown/untagged pops default to cell·gated; any unexpected combination is appended after the
 * known ones (never silently dropped). Empty groups are omitted.
 */
export function groupPopulations(groups: RawGroup[]): PopGroupDef[] {
  const byKey = new Map<string, PopOption[]>()
  for (const g of groups) {
    for (const p of g.populations) {
      const key = `${p.granularity ?? 'cell'}:${p.category ?? 'gated'}`
      if (!byKey.has(key)) byKey.set(key, [])
      byKey.get(key)!.push(optOf(g, p))
    }
  }
  const out: PopGroupDef[] = []
  const seen = new Set<string>()
  const emit = (key: string) => {
    const opts = byKey.get(key)
    if (!opts || opts.length === 0) return
    const [gran, cat] = key.split(':')
    out.push({ title: `${GRAN_LABEL[gran] ?? gran} · ${CAT_LABEL[cat] ?? cat}`, opts })
    seen.add(key)
  }
  for (const k of ORDER) emit(k)
  for (const k of byKey.keys()) if (!seen.has(k)) emit(k)   // any unforeseen combo, appended
  return out
}

/** The popSelection fields that decide which populations a picker offers. */
export type PopPickerSpec = Pick<ParamDef, 'accepts' | 'popScope' | 'popType'>

/**
 * The pop_type a SINGLE-segmentation popSelection lists (`/api/gating/pop-tree?popType=`). Single mode
 * reads ONE map, so it takes ONE `accepts` token (`live`/`flow` → the flow gate map); built-ins are
 * pinned to exactly one by `app/test/suite/task_spec_ratchets.jl`. An explicit `popType` wins; the
 * legacy `popScope` (custom modules) maps `cells` → `flow`, `tracks` → `live`. Default `flow`.
 */
export function singlePopType(p: PopPickerSpec): string {
  if (p.popType) return p.popType
  const tok = p.accepts?.[0]
  if (tok) return tok === 'live' ? 'flow' : tok
  if (p.popScope === 'tracks') return 'live'
  return 'flow'
}

/**
 * Each group listing only the clustering runs shown (`shownRuns` — the newest until one is picked; the
 * picks are the viewer's and the canvas picker's, per project), plus a `runs` row per segmentation ×
 * pop type with two or more runs, for its run chips. A pop already `selected` stays listed whatever its
 * run, so a task's chosen population never silently drops out of view.
 */
export function filterGroupRuns(groups: readonly PopGroupDef[], picks: RunPicks,
                                selected: readonly string[]): PopGroupDef[] {
  return groups.map(g => {
    const rows = new Map<string, PopRunRow>()
    for (const o of g.opts) {
      if (!o.run || !o.vn) continue
      const k = runGroupKey(o.vn, o.popType ?? '')
      if (!rows.has(k)) rows.set(k, { vn: o.vn, popType: o.popType ?? '', pops: [], all: [], shown: [] })
      rows.get(k)!.pops.push(o)
    }
    for (const r of rows.values()) { r.all = popRuns(r.pops); r.shown = shownRuns(picks, r.vn, r.popType, r.pops) }
    const opts = g.opts.filter(o => selected.includes(o.value) || !o.vn
      || runListed(rows.get(runGroupKey(o.vn, o.popType ?? ''))?.shown ?? [], o.run))
    const runs = [...rows.values()].filter(r => r.all.length > 1)
    return runs.length ? { ...g, opts, runs } : { ...g, opts }
  })
}
