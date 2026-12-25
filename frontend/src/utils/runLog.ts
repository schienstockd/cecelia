// Pure helpers over an image's automatic run log (the per-image provenance trail shipped from the
// backend as `CciaImage.runLog`, one entry per finished task — see app/src/run_log.jl). The run log
// is the single source of truth for "what has been done to this image": we DERIVE the last-run
// display and the "processed with" filter from it rather than persisting a separate mutable status
// attribute (which would drift out of sync). Entries arrive oldest→newest.

import { taskPageLabel } from './kiwiTurn'

// One run-log entry. `status`/`params` are absent on legacy entries (readers treat a missing status
// as "done" — see runStatus). `at` is a local `yyyy-mm-ddTHH:MM:SS` timestamp, chosen so that
// lexicographic order == chronological order (matches the backend sort in api/src/routes.jl).
export interface RunLogEntry {
  fun: string
  valueName?: string
  // An OPEN set: "done" | "failed" | "cancelled" | "interrupted" (a run whose process died, stamped by
  // `reap_run_log!` on project load) | "running" (live right now) | "skipped" (asked for, never
  // dispatched — `skip_run_log!`; see `reason`). Missing ⇒ done, on legacy entries.
  status?: string
  // Why a "skipped" entry was left out (the image is excluded; a set-scope run found nothing to work
  // on there — `run_skipped`). Absent on every other status.
  reason?: string
  params?: Record<string, unknown>
  at: string
  // Both written by the modern open/close pair (`open_run_log!` + `close_run_log!`) and ABSENT on an
  // entry appended in one shot (`append_run_log!` — the REPL, older versions), so a reader must treat
  // either as unknown rather than assuming every entry has them. `utils/taskHistoryRows.ts` is what
  // needs them: `finishedAt` is the only way a history row can show an elapsed, and `taskId` is what
  // matches the row against the live one for the same run.
  finishedAt?: string
  taskId?: string
  // The resource pool the run was queued in (`open_run_log!`). Absent on entries written before the
  // pool was recorded, which a reader shows as blank, never as a guessed `cpu`.
  pool?: string
  // The profile that launched it. Absent on entries written before launchers were recorded.
  by?: string
  // The version name this run WROTE (as opposed to `valueName`, which is the one it READ). Derived
  // server-side from `(fun, params)` via `task_output_name` (see `_enriched_run_log` in
  // `api/src/routes.jl`) so a spec-driven lookup stays in one place. Absent for entries that name no
  // output of their own — an import, a plot, a measurement onto an existing set — which the
  // provenance graph treats as terminal (no outgoing edge), and for entries whose task is no longer
  // registered.
  outputValueName?: string
  // Someone looked at this run's result on this image and found it right (`set_hand_check!`, the
  // "Looks right" on a module page's result line). Only ever on a `done` entry; absent = not recorded.
  handChecked?: { by: string; at: string }
  // The label set this run wrote was deleted and another now has its name (`_rename_run_log!`).
  outputGone?: boolean
}

export type ProcMode = 'ever' | 'last'

// Per-run outcome, treating a legacy entry with no status as a success ("done").
export function runStatus(e: RunLogEntry): string {
  return e.status && e.status.length ? e.status : 'done'
}

// A "skipped" entry records that a run was asked for and never dispatched — no run happened, so
// every "what was done to this image" helper below passes over it.
function ran(e: RunLogEntry): boolean {
  return runStatus(e) !== 'skipped'
}

// The most recent run-log entry that is a real run (the log is stored oldest→newest), or undefined.
export function lastRun(runLog?: RunLogEntry[] | null): RunLogEntry | undefined {
  if (!runLog) return undefined
  for (let i = runLog.length - 1; i >= 0; i--) if (ran(runLog[i])) return runLog[i]
  return undefined
}

// The most recent SUCCESSFUL run-log entry (status not "failed"), or undefined when none succeeded.
// This is what the UI surfaces as "what has actually been done to this image" — a failed run left no
// output, so it shouldn't be presented as the image's state.
export function lastSuccessfulRun(runLog?: RunLogEntry[] | null): RunLogEntry | undefined {
  if (!runLog) return undefined
  for (let i = runLog.length - 1; i >= 0; i--) {
    if (ran(runLog[i]) && runStatus(runLog[i]) !== 'failed') return runLog[i]
  }
  return undefined
}

// The set of fun_names this image has been processed with. `succeededOnly` (default) drops runs that
// ended in failure — "processed" means the output actually landed, not merely that a run was attempted.
export function funsRun(runLog?: RunLogEntry[] | null, succeededOnly = true): Set<string> {
  const out = new Set<string>()
  for (const e of runLog ?? []) {
    if (!e.fun || !ran(e)) continue
    if (succeededOnly && runStatus(e) === 'failed') continue
    out.add(e.fun)
  }
  return out
}

// The union of fun_names across a set of images' run logs, sorted — the candidate list for the
// "processed with" filter (only funs that have actually been run are offered).
export function funsRunAcross(runLogs: (RunLogEntry[] | null | undefined)[], succeededOnly = true): string[] {
  const out = new Set<string>()
  for (const rl of runLogs) for (const f of funsRun(rl, succeededOnly)) out.add(f)
  return [...out].sort()
}

// Was this image processed with `fun`? `mode` 'ever' = any (non-failed, when succeededOnly) run of it;
// 'last' = the most recent run was that fun (and did not fail, when succeededOnly).
export function wasProcessedWith(
  runLog: RunLogEntry[] | null | undefined,
  fun: string,
  mode: ProcMode,
  succeededOnly = true,
): boolean {
  if (!fun) return false
  if (mode === 'last') {
    const e = lastRun(runLog)
    if (!e || e.fun !== fun) return false
    return !(succeededOnly && runStatus(e) === 'failed')
  }
  return funsRun(runLog, succeededOnly).has(fun)
}

// The module (task category) part of a fun_name: 'cleanupImages.smooth' → 'cleanupImages'.
export function funCategory(fun: string): string {
  return (fun ?? '').split('.')[0] ?? ''
}

// A fun_name's page as the sidebar names it ('opticalFlow.trainSupportDenoise' → 'Model training'),
// via taskPageLabel so a pill never shows an internal module key. Custom modules get their custom
// page's name ('myLabTools' → 'My Lab Tools').
export function funModuleLabel(fun: string): string {
  const cat = funCategory(fun)
  return cat ? taskPageLabel(cat).label : ''
}

/** The runs of `fun` a hand check can go on, newest first: per output (`outputValueName`, else
 *  `valueName`), its newest `done` run, since an older run of the same output was overwritten and its
 *  result is no longer there to look at. One entry = nothing to pick; several = the user says which
 *  output they checked (`set_hand_check!` takes its `taskId`). */
export function handCheckRuns(runLog: RunLogEntry[] | null | undefined, fun: string): RunLogEntry[] {
  const seen = new Set<string>()
  const out: RunLogEntry[] = []
  for (let i = (runLog?.length ?? 0) - 1; i >= 0; i--) {
    const e = runLog![i]
    if (e.fun !== fun || runStatus(e) !== 'done' || e.outputGone) continue
    const key = e.outputValueName ?? e.valueName ?? ''
    if (seen.has(key)) continue
    seen.add(key)
    out.push(e)
  }
  return out
}
