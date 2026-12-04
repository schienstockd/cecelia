// The release sweep's table (docs/RELEASING.md step 4, docs/todo/FEATURE_MATURITY_PLAN.md → *Hand
// checks*): per feature, its tier, how much of its checklist is met, the newest hand check recorded on
// a run of it, and what that suggests. Computed from the records and the run logs, so the sweep reads a
// list instead of researching one; the maintainer still makes every call. Pure — the runner is
// `scripts/maturity_sweep.mjs`, which reads the projects and the task specs and prints `sweepMarkdown`.
import { owners, taskMaturity, type TaskSpecLite } from './maturity'

/** One `handChecked` found on a run-log entry, with where it was found. */
export interface SeenCheck {
  fun: string
  by: string
  at: string               // when the check was made (`handChecked.at`)
  version: string          // `ceceliaVersion` of the run that was checked; '' when not recorded
  project: string
  image: string
}

export interface SweepRow {
  id: string
  title: string
  tier: string
  checklist: { met: number; total: number }
  evidence: number
  last: SeenCheck | null
  suggests: string
}

/** '0.2.14' → [0, 2, 14]; anything unparsable sorts first. */
const ver = (v: string) => (v.match(/^v?(\d+)\.(\d+)\.(\d+)/)?.slice(1).map(Number) ?? [-1, -1, -1])
const cmp = (p: number[], q: number[]) => p[0] - q[0] || p[1] - q[1] || p[2] - q[2]
/** How many releases `v` is behind `current`: the releases (git tags) after `v` up to `current`, so a
 *  new minor counts as one step like a patch. Without the tag list, patch steps within one minor
 *  series, and Infinity across series. An unparsable `v` is Infinity (it can't be dated). */
export function releasesBehind(v: string, current: string, releases: string[] = []): number {
  const pv = ver(v), pc = ver(current)
  if (pv[0] < 0) return Infinity
  if (releases.length) return new Set(releases.map(ver).filter(r => r[0] >= 0 && cmp(r, pv) > 0 && cmp(r, pc) <= 0)
    .map(r => r.join('.'))).size
  return pv[0] === pc[0] && pv[1] === pc[1] ? Math.max(0, pc[2] - pv[2]) : Infinity
}

/** A check older than this many releases (`releasesBehind`) no longer stands for the code that ships. */
export const STALE_AFTER = 3

/** What a row suggests — exported for its tests; the sweep calls it per feature. */
export function suggest(tier: string, met: number, total: number, evidence: number, last: SeenCheck | null,
                 current: string, releases: string[]): string {
  const complete = met === total
  const behind = last ? releasesBehind(last.version, current, releases) : Infinity
  if (tier === 'experimental') {
    if (!complete) return `checklist ${met}/${total}`
    return last ? '→ Beta' : 'needs a hand check'
  }
  if (tier === 'beta') {
    // Tested is earned by tests (a test fails when the result is wrong), so it does not wait on the check
    if (complete && evidence > 0) return '→ Tested?'
    if (!last) return 'no dated hand check'
    if (behind > STALE_AFTER) return `check is from ${last.version || 'an unknown version'}`
    return complete ? 'needs evidence for Tested' : `checklist ${met}/${total}`
  }
  return ''
}

/** Every tiered feature (exempt ones have nothing to promote), with the newest check on any task it covers. */
export function sweepRows(tasks: TaskSpecLite[], checks: SeenCheck[], current: string,
                          releases: string[] = []): SweepRow[] {
  const byRow = new Map<string, SeenCheck>()
  for (const c of checks) {
    const t = tasks.find(x => x.fun_name === c.fun) ?? { fun_name: c.fun }
    const ref = taskMaturity(t, tasks)
    if (!ref) continue
    const prev = byRow.get(ref.rowId)
    if (!prev || c.at > prev.at) byRow.set(ref.rowId, c)
  }
  return owners().filter(o => o.maturity.tier !== 'exempt').map(o => {
    const next = o.maturity.next ?? []
    const met = next.filter(n => n.done).length
    const evidence = o.maturity.evidence?.length ?? 0
    // a run-log check, else the record's own attestation (written by hand before checks were stamped)
    const cb = o.maturity.checkedBy
    const last = byRow.get(`${o.kind}:${o.id}`)
      ?? (cb ? { fun: '', by: cb.who, at: cb.when, version: cb.version ?? '', project: 'record', image: cb.data } : null)
    return { id: o.id, title: o.title, tier: o.maturity.tier, checklist: { met, total: next.length },
             evidence, last, suggests: suggest(o.maturity.tier, met, next.length, evidence, last, current, releases) }
  })
}

/** The table for the release PR body: rows that suggest something first, then the rest. */
export function sweepMarkdown(rows: SweepRow[]): string {
  const order = (r: SweepRow) => (r.suggests.startsWith('→') ? 0 : r.suggests ? 1 : 2)
  const sorted = [...rows].sort((a, b) => order(a) - order(b) || a.title.localeCompare(b.title))
  const cell = (s: string) => s.replace(/\|/g, '\\|')
  const lines = ['| Feature | Tier | Checklist | Last hand check | Suggests |', '|---|---|---|---|---|']
  for (const r of sorted) {
    const last = r.last ? `${r.last.version || '?'} · ${r.last.by} · ${r.last.project}/${r.last.image} · ${r.last.at.slice(0, 10)}` : '—'
    const list = r.checklist.total ? `${r.checklist.met}/${r.checklist.total}` : '—'
    lines.push(`| ${cell(r.title)} | ${r.tier} | ${list} | ${cell(last)} | ${r.suggests} |`)
  }
  return lines.join('\n')
}
