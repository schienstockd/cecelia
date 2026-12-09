// The project's DURABLE task history as task-list rows.
//
// The task store is built from WS frames this tab received, plus the backend's in-flight snapshot on
// connect (`runningTasks.ts`). Both are about NOW: nothing in either survives the run finishing and
// the tab reloading, so the Task Manager showed "what happened while this tab was open" and called it
// the task list. That reads as empty in a window opened five minutes ago — the pop-out window
// (`modules/TasksView.vue`) is where it became impossible to ignore, but a reload of the main window
// has always had the same hole.
//
// The history itself was never missing. Every run opens and closes an entry in its image's run log
// (`app/src/run_log.jl` → `CciaImage.runLog`), which ships to the frontend WITH the project — already
// in the project store, already the source of truth for the image table's run tag and its per-image
// history popover (`utils/runLog.ts`). This turns those entries into the same `TaskEntry` rows the
// live half produces, so one list, one row mapper (`taskRows.ts`) and one log pane serve both.
//
// **What a history row deliberately is NOT: a handle on the run.** It is a record. Re-run is withheld
// on all of them (`taskRerun.ts`), for a reason worth stating because the field tempts you: only the
// entries written by the modern open/close pair carry the `taskId` re-run needs, and across this
// developer's own projects that is ~16% of them — a button that appears on one row in six, for no
// reason the user can see, is worse than one that never appears. Same for Dismiss: the row is on
// disk, so "dismissing" it would put it back on the next hydrate.
//
// Two fields are likewise sparse and must degrade, not lie:
//  - **`finishedAt`** — only on entries closed by `close_run_log!` (~12%). Without it there is no
//    elapsed, and `taskRow` already renders a blank Time and sorts blanks last, which is the honest
//    reading: "not recorded", never a duration of zero.
//  - **`taskId`** — the dedup key against a live row. It is sparse overall but present on exactly the
//    runs that CAN collide (a run finishing in this session is written by the same modern path), so
//    the dedup is exact where it matters and vacuous where it cannot apply.
import type { TaskEntry, TaskStatus } from '../stores/tasks'
import type { RunLogEntry } from './runLog'
import { moduleKeyFromFun } from './taskModule'

/** What this needs of an image — structurally satisfied by the project store's `CciaImage`. */
export interface HistoryImage {
  uid: string
  name: string
  runLog?: RunLogEntry[] | null
}

export interface HistoryContext {
  projectUid: string
  /** fun_name → human label, from the task-defs store (falls back to the fun's last segment) */
  labelFor?: (fun: string) => string
  /** does the store already hold a row under this id? — a live row always wins over its own record */
  hasId?: (id: string) => boolean
}

/**
 * Run-log status → the five-state rail status.
 *
 * `interrupted` is the one that needs a decision: it means the run's PROCESS died (a Ctrl-C, a crash
 * — `reap_run_log!` stamps it when the project loads), so the output is missing and there is nothing
 * to collect. `failed` over `cancelled` because the two neutral states both read as "someone meant
 * this": a crashed run is news, and the whole point of the row is that you can go and look at its log.
 * `skipped` (asked for, never dispatched — the image was excluded) reads as `cancelled`: a decision,
 * not news, and no output. A missing status is a legacy entry and means success, matching
 * `runLog.runStatus`.
 */
const RUN_STATUS: Record<string, TaskStatus> = {
  done: 'done', failed: 'failed', cancelled: 'cancelled', interrupted: 'failed', running: 'running',
  skipped: 'cancelled',
}

/** A local `yyyy-mm-ddTHH:MM:SS` run-log stamp → Date, or undefined when absent/unparseable.
 *  No timezone suffix is intentional: it is the SERVER's local wall clock, and `new Date()` reads a
 *  bare datetime as local — which is the same clock, since the server is this machine. */
function runLogDate(s?: string): Date | undefined {
  if (!s) return undefined
  const d = new Date(s)
  return Number.isNaN(d.getTime()) ? undefined : d
}

/** The fun's last segment, the same fallback `adoptableTasks` uses when the task defs haven't loaded. */
const funFallback = (fun: string) => fun.split('.').pop() ?? fun

/**
 * For each entry index in a single image's run log, the `startedAt` of the next entry with the same
 * `fun` (ordered by `at` ascending). Entries with an unparseable / missing `at` are ignored — they
 * can neither be positioned nor serve as a bound. Absent from the map when no successor exists.
 */
export function computeNextSameFunStart(log: RunLogEntry[]): Map<number, Date> {
  type Row = { i: number; fun: string; at: Date }
  const rows: Row[] = []
  for (let i = 0; i < log.length; i++) {
    const e = log[i]
    const fun = String(e?.fun ?? '')
    if (!fun) continue
    const at = runLogDate(e?.at)
    if (!at) continue
    rows.push({ i, fun, at })
  }
  rows.sort((a, b) => a.at.getTime() - b.at.getTime())
  const out = new Map<number, Date>()
  const lastIdxByFun = new Map<string, number>()  // fun → index of the most recent row seen
  for (const r of rows) {
    const prev = lastIdxByFun.get(r.fun)
    if (prev !== undefined) out.set(prev, r.at)
    lastIdxByFun.set(r.fun, r.i)
  }
  return out
}

/** The scheduler ids of the store's LIVE rows — what a history row is deduped against (`hasId`). A
 *  chain row carries its scheduler id on `backendTaskId`, not `id` (same rule as `taskReconcile.ts`). */
export function liveSchedulerIds(tasks: readonly Pick<TaskEntry, 'id' | 'backendTaskId' | 'history'>[]): Set<string> {
  return new Set(tasks.filter(t => !t.history).map(t => t.backendTaskId || t.id))
}

/**
 * Every image's run log → task rows, newest first.
 *
 * Skipped, each for a reason:
 * - **an entry with no `fun`** — there is no module, no label and no log file to open; the row would
 *   be a blank line.
 * - **an entry whose run already has a live row** (`ctx.hasId`) — that row is richer (live log lines,
 *   a real `seq`, its own progress), and it is the same run, not a second one.
 */
export function taskHistoryEntries(images: HistoryImage[], ctx: HistoryContext): TaskEntry[] {
  const out: TaskEntry[] = []
  const seen = new Set<string>()             // row ids handed out so far — see the id below
  for (const img of images) {
    const log = img.runLog ?? []
    // `nextByIndex[i]` = the `startedAt` of the NEXT same-fun run after entry `i` in this image's
    // log, if one exists. Sent to the backend as `until=` when the row's log is fetched, so an older
    // history row is clipped at the next run's start instead of running through to EOF and dragging
    // every subsequent run's output into it (`{img}/logs/{fun}.log` is cumulative — appended by every
    // run of `fun` on this image). Computed over ALL entries, including ones about to be skipped
    // below (a live row is skipped for dedup, but its `startedAt` is still the correct upper bound
    // for the older history row of the same fun).
    const nextByIndex = computeNextSameFunStart(log)
    for (let i = 0; i < log.length; i++) {
      const e = log[i]
      const fun = String(e?.fun ?? '')
      if (!fun) continue
      // The run's own id when it has one — which also makes the row dedup against, and be updated by,
      // the live row for the same run. The synthetic fallback only has to be unique and stable.
      //
      // A `taskId` is NOT unique across run-log entries: a set-level run writes its one id into every
      // image it touched (zolIMa: 24 ids on up to 12 images each), and a few repeat within one image.
      // The id is the table's row KEY, and duplicate keys made Vue mis-patch the list — rows cloned on
      // every re-sort and survived the History toggle going off. So only the first claimant keeps the
      // scheduler id; every repeat takes the synthetic one.
      if (e.taskId && ctx.hasId?.(e.taskId)) continue
      const id = e.taskId && !seen.has(e.taskId) ? e.taskId : `history::${img.uid}::${i}::${fun}`
      seen.add(id)
      out.push({
        id,
        seq:         0,              // not a session task — the `#N` counter is hidden for these
        module:      moduleKeyFromFun(fun),
        label:       ctx.labelFor?.(fun) || funFallback(fun),
        imageUid:    img.uid,
        imageName:   img.name,
        status:      RUN_STATUS[String(e.status ?? '')] ?? 'done',
        startedAt:   runLogDate(e.at),
        finishedAt:  runLogDate(e.finishedAt),
        log:         [],
        taskName:    funFallback(fun),
        funName:     fun,
        params:      e.params ?? {},
        projectUid:  ctx.projectUid,
        ...(e.pool ? { pool: e.pool } : {}),
        ...(e.by ? { by: e.by } : {}),
        // `adopted` is what makes clicking the row fetch its real output from `{img}/logs/{fun}.log`
        // (TasksModule.select → fetchLogBackfill, sliced server-side by `startedAt`..`logSliceUntil`).
        // That machinery is the whole reason a history row is worth having, and it already exists.
        adopted:       true,
        history:       true,
        logSliceUntil: nextByIndex.get(i),
      })
    }
  }
  // Newest first, by the only timestamp every entry has. Rows with no `at` at all sort last rather
  // than to the top, where an unparseable stamp would otherwise outrank today's work.
  out.sort((a, b) => (b.startedAt?.getTime() ?? -Infinity) - (a.startedAt?.getTime() ?? -Infinity))
  return out
}
