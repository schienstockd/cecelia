// The result line under a module page's set row (docs/todo/GUI_LAYOUT_PLAN.md, M3; mock frame 1):
// "✓ Cellpose segment finished on 3 images · 4m". It answers "did my last run on this page work?"
// without opening the Tasks page. DERIVED from the images' run logs (utils/runLog.ts, the single
// source of truth), never stored.
import { runStatus, type RunLogEntry } from './runLog'
import type { TaskStatus } from '../stores/tasks'

/** The outcome as a task status, so the line draws through `TASK_STATUS` (lib/taskStatus.ts). */
export type ResultStatus = Extract<TaskStatus, 'done' | 'failed' | 'running'>
export interface ResultLine {
  fun: string
  status: ResultStatus
  /** images whose latest run on this page is `fun` with the same outcome */
  n: number
  /** the newest of those runs (local `yyyy-mm-ddTHH:MM:SS`) */
  at: string
  /** images the SAME run left out (a set-scope run with nothing to work on there), and why */
  skipped?: { n: number; reason: string }
}

const statusOf = (e: RunLogEntry): ResultStatus | null => {
  const s = runStatus(e)
  if (s === 'running' || s === 'done') return s
  if (s === 'failed' || s === 'interrupted') return 'failed'
  return null                     // cancelled / skipped: the user's own choice, not a result
}

/** The newest run on this page across `images`, and how many images share its function and outcome.
 *  `belongs(fun)` says whether a function is this page's. `null` ⇒ nothing has run here yet. */
export function resultLine(images: readonly { runLog?: RunLogEntry[] | null }[],
                           belongs: (fun: string) => boolean): ResultLine | null {
  // each image's latest run of this page (the log is oldest → newest)
  const latest: { fun: string; status: ResultStatus; at: string; taskId?: string }[] = []
  const skips: { taskId: string; reason: string }[] = []   // images whose latest run here left them out
  for (const img of images) {
    const log = img.runLog ?? []
    let skip: { taskId: string; reason: string } | null = null
    for (let i = log.length - 1; i >= 0; i--) {
      const e = log[i]
      if (!belongs(e.fun)) continue
      // a run that left this image out is its latest word here: its older result is not this run's
      // (a chain reuse is skipped too, but with no task id — the run it reused stays the result)
      if (runStatus(e) === 'skipped' && e.taskId) { skip = { taskId: e.taskId, reason: e.reason ?? '' }; break }
      const status = statusOf(e)
      if (status) { latest.push({ fun: e.fun, status, at: e.at, taskId: e.taskId }); break }
    }
    if (skip) skips.push(skip)
  }
  if (!latest.length) return null
  const top = latest.reduce((a, b) => (b.at > a.at ? b : a))
  // the images that same run left out (one task id across the set) — "· 9 skipped"
  const left = top.taskId ? skips.filter(s => s.taskId === top.taskId) : []
  // a run that left images out is one set-scope run: count only ITS images, never an unselected image's
  // older result of the same function (per-image runs each have their own task id, so they count by fun)
  const n = left.length
    ? latest.filter(l => l.taskId === top.taskId && l.status === top.status).length
    : latest.filter(l => l.fun === top.fun && l.status === top.status).length
  const line: ResultLine = { fun: top.fun, status: top.status, n, at: top.at }
  if (left.length) line.skipped = { n: left.length, reason: left[0].reason }
  return line
}

/** "finished on 3 images" / "failed on 1 image" / "running on 2 images" */
export function resultVerb(r: ResultLine): string {
  const what = r.status === 'done' ? 'finished' : r.status === 'failed' ? 'failed' : 'running'
  return `${what} on ${r.n} image${r.n === 1 ? '' : 's'}`
}

/** "9 skipped" — the images the same run left out — or '' */
export function resultSkipped(r: ResultLine): string {
  return r.skipped ? `${r.skipped.n} skipped` : ''
}
