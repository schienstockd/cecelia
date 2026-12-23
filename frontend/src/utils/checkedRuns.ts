// "I've checked this": what the Status cell and the sidebar say about an image's checked results
// (docs/todo/CHECKED_TICK_PLAN.md). Which run each output's line is, and whether its tick still stands,
// is the backend's (`checkable_runs`, app/src/run_checks.jl); this only picks a page's lines and words them.
import { TASK_PAGES, taskPageScope } from './kiwiTurn'

/** Julia twin: `RunCheckState`. The last two are unchecked too, and say why. */
export type RunCheckState = 'checked' | 'unchecked' | 'inputChanged' | 'laterStopped'

/** One output on an image: the newest run that wrote its pixels. */
export interface CheckableRun {
  fun: string
  name: string            // the image version or label set it wrote
  ns: string              // '' = image version, 'labels' = label set
  taskId: string          // '' on a run logged before runs had ids. A restart keeps it: `at` tells them apart
  at: string
  finishedAt?: string
  state: RunCheckState
  active?: boolean        // being written again right now: can't be ticked
  by?: string             // who checked it, and when: only on a `checked` one
  checkedAt?: string
}

/** One image: its outputs, newest first, and every function that has finished on it. */
export interface ImageChecks { runs: CheckableRun[]; ran: string[] }

/** The pages whose results can be ticked: those where the log says whose result is on the image now. */
const CHECK_SCOPES: readonly string[] = ['cleanup', 'segment']
export const hasChecks = (scope: string | undefined): boolean => !!scope && CHECK_SCOPES.includes(scope)

/** The check scope of a sidebar route ('/cleanup' → 'cleanup'), or null when its page has none. */
export function checkScopeOf(route: string): string | null {
  const p = Object.values(TASK_PAGES).find(x => x.path === route)
  const scope = p && (p.scope ?? p.module)
  return scope && hasChecks(scope) ? scope : null
}

/** The lines of one page's cell, newest first. */
export function pageRuns(checks: ImageChecks | undefined, scope: string): CheckableRun[] {
  return hasChecks(scope) ? (checks?.runs ?? []).filter(r => taskPageScope(r.fun) === scope) : []
}

/** Is there something to tick on this image's page, and is all of it ticked? */
export function pageFullyChecked(checks: ImageChecks | undefined, scope: string): boolean {
  const runs = pageRuns(checks, scope)
  return runs.length > 0 && runs.every(r => r.state === 'checked')
}

export interface CellLine { checked: boolean; text: string; more?: string }

/**
 * What the Status cell says: up to two `lines` (what is left, then how many are checked), or `ran` = the
 * page's functions finished here but left nothing to tick, or `none`.
 */
export type CheckCell = { kind: 'lines'; lines: CellLine[] } | { kind: 'ran' } | { kind: 'none' }

export function checkCell(checks: ImageChecks | undefined, scope: string, labelFor: (fun: string) => string): CheckCell {
  const runs = pageRuns(checks, scope)
  if (!runs.length)
    return { kind: hasChecks(scope) && checks?.ran.some(f => taskPageScope(f) === scope) ? 'ran' : 'none' }
  const left = runs.filter(r => r.state !== 'checked')
  const n = runs.length - left.length
  if (!left.length)
    return { kind: 'lines', lines: [{ checked: true, text: n === 1 ? labelFor(runs[0].fun) : `All ${n} checked` }] }
  const lines: CellLine[] = [{ checked: false, text: labelFor(left[0].fun),
                               ...(left.length > 1 ? { more: `+${left.length - 1} more` } : {}) }]
  if (n) lines.push({ checked: true, text: `${n} checked` })
  return { kind: 'lines', lines }
}

export interface CheckItem {
  run: CheckableRun
  label: string
  output: string          // the output's name, only when two lines share a function
  note: string            // who and when, or what a click does
  tip: string
}

/** The list the cell opens. `when` formats a check's date. */
export function checkItems(runs: readonly CheckableRun[], labelFor: (fun: string) => string,
                           when: (iso: string) => string): CheckItem[] {
  return runs.map(run => {
    const shared = runs.filter(r => r.fun === run.fun).length > 1
    const who = [run.by, run.checkedAt && when(run.checkedAt)].filter(Boolean).join(', ')
    const [note, tip] = run.active ? ['Running', 'Wait for the run that is writing it']
      : run.state === 'checked' ? [who, `Checked by ${who}. Click to undo`]
      : run.state === 'inputChanged' ? ['Input changed', 'Made from something that was re-run since. Click to mark checked']
      : run.state === 'laterStopped' ? ['Later run stopped', 'A stopped run may have changed it. Click to mark checked']
      : ['Mark checked', 'Record that you have looked at this result']
    return { run, label: labelFor(run.fun), output: shared ? run.name : '', note, tip }
  })
}
