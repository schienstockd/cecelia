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

/** A "Something wrong?" report (`problemReportUrl`): an issue whose body names the feature on a
 *  `Feature: <title> (<tier>)` line. Not every one is a wrong result, so the sweep lists them to read. */
export interface Report {
  number: number
  feature: string          // the title on the `Feature:` line
  open: boolean
  createdAt: string
}

/** `Feature: Cell tracking (Beta)` → 'Cell tracking'; null when the body has no such line. */
export function reportFeature(body: string): string | null {
  return body.match(/^Feature: (.+) \((\w+)\)\s*$/m)?.[1] ?? null
}

export interface SweepRow {
  id: string
  title: string
  tier: string
  checklist: { met: number; total: number }
  evidence: number
  last: SeenCheck | null
  /** reports on it still open, or made after its last check — what a check no longer vouches for */
  reports: number[]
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
                 current: string, releases: string[], reports: number[] = []): string {
  const complete = met === total
  const behind = last ? releasesBehind(last.version, current, releases) : Infinity
  const refs = reports.map(n => `#${n}`).join(' ')
  // an unanswered report comes before any promotion: read it first; on Tested or Stable, maybe demote
  if (reports.length && (tier === 'tested' || tier === 'stable')) return `read ${refs} — demote?`
  if (reports.length && (tier === 'experimental' || tier === 'beta')) return `read ${refs} first`
  if (tier === 'experimental') {
    if (!complete) return `checklist ${met}/${total}`
    return last ? '→ Beta' : 'needs a hand check'
  }
  if (tier === 'beta') {
    // Tested is earned by tests (a test fails when the result is wrong), so it does not wait on the check
    if (complete && evidence > 0) return '→ Tested?'
    if (!last) return 'no dated hand check'
    // a record's hand-written check with no version can't be dated: one stamped run replaces it
    if (!last.version) return 'check has no version — stamp a run'
    if (behind > STALE_AFTER) return `check is from ${last.version}`
    return complete ? 'needs evidence for Tested' : `checklist ${met}/${total}`
  }
  return ''
}

/** Every tiered feature (exempt ones have nothing to promote), with the newest check on any task it covers. */
export function sweepRows(tasks: TaskSpecLite[], checks: SeenCheck[], current: string,
                          releases: string[] = [], allReports: Report[] = []): SweepRow[] {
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
    // compare instants, not strings: a stamp's `at` is local time with no zone (`_run_log_now`), parsed
    // here as local; GitHub's `createdAt` is UTC. A check whose time can't be read counts nothing as answered.
    const checkedAt = last ? Date.parse(last.at) : NaN
    const reports = allReports.filter(r => r.feature === o.title &&
                                           (r.open || isNaN(checkedAt) || Date.parse(r.createdAt) > checkedAt))
      .map(r => r.number).sort((a, b) => a - b)
    return { id: o.id, title: o.title, tier: o.maturity.tier, checklist: { met, total: next.length },
             evidence, last, reports,
             suggests: suggest(o.maturity.tier, met, next.length, evidence, last, current, releases, reports) }
  })
}

/** Reports whose `Feature:` title names no row — the feature was renamed since, or is exempt — so the
 *  runner can list them under the table instead of letting them drop out of the Reports column unseen. */
export function unmatchedReports(rows: SweepRow[], reports: Report[]): number[] {
  const titles = new Set(rows.map(r => r.title))
  return reports.filter(r => !titles.has(r.feature)).map(r => r.number).sort((a, b) => a - b)
}

/** The table for the release PR body: rows that suggest something first, then the rest. */
export function sweepMarkdown(rows: SweepRow[]): string {
  const order = (r: SweepRow) => (r.suggests.startsWith('→') || r.suggests.startsWith('read') ? 0 : r.suggests ? 1 : 2)
  const sorted = [...rows].sort((a, b) => order(a) - order(b) || a.title.localeCompare(b.title))
  // backslash first, so a title ending in `\` can't swallow the escape of the `|` after it
  const cell = (s: string) => s.replace(/\\/g, '\\\\').replace(/\|/g, '\\|')
  const lines = ['| Feature | Tier | Checklist | Last hand check | Reports | Suggests |', '|---|---|---|---|---|---|']
  for (const r of sorted) {
    const last = r.last ? `${r.last.version || '?'} · ${r.last.by} · ${r.last.project}/${r.last.image} · ${r.last.at.slice(0, 10)}` : '—'
    const list = r.checklist.total ? `${r.checklist.met}/${r.checklist.total}` : '—'
    const reps = r.reports.length ? r.reports.map(n => `#${n}`).join(' ') : '—'
    lines.push(`| ${cell(r.title)} | ${r.tier} | ${list} | ${cell(last)} | ${reps} | ${r.suggests} |`)
  }
  return lines.join('\n')
}
