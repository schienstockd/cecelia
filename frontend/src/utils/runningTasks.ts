// `GET /api/tasks` — the scheduler's live in-flight set, and the ONE place the frontend asks for it.
//
// It answers two questions, which is why they share a module: *how many* tasks are running (before a
// destructive action) and *which* ones (so this tab can show work it didn't launch). Endpoint ownership is
// a rule, not a habit — `taskReconcile.ts` owns `/api/tasks/recent`, this owns `/api/tasks`, and a third
// asker is how two callers start disagreeing about what's in flight (docs/UI.md).
//
// **Why a tab has to ask at all.** The `tasks` store is built purely from WS events received by *this*
// tab. Nothing ever fetched the current set, so a page reload — or a second tab, or the app opened on
// another machine mid-run — showed an EMPTY task list while the backend segmented 20 images, and the
// terminal frames then landed on rows that didn't exist (`setStatus` matches by id and returns early), so
// the tasks never appeared even as they finished. Meanwhile the plots refreshed, because
// `bumpDataVersion` keys off the frame's `imageUid` rather than a row. Adopting the snapshot on connect
// is what closes that.
//
// **This is the browser half of what the task console does in Julia** (`_reconcile_snapshot!` in
// `api/task_console.jl`) — same route, same fields, same purpose, mirrored because the two clients share
// no runtime. Keep them recognisable as twins. One rule deliberately does NOT cross over: the console
// retires rows that vanish from the snapshot and tallies them "ended", because it may never see the
// terminal frame; the browser has the outcome poll (`taskReconcile.ts`) and recovers the REAL outcome
// instead of guessing, so it must not copy the retire half.
//
// Chain nodes are adopted too, keyed the way the chain frames key them so the two can't double up. The
// chain BOARD doesn't need this — it rebuilds a reloaded run from the run's own persisted state
// (`/api/chains/run`), which has the whole graph rather than just what is in flight. This is the task
// list's copy of the same work.

import { moduleKeyFromFun } from './taskModule'
import { getJson, tryApi } from './api'

/** One row of `GET /api/tasks` (snake_case, like `/api/tasks/recent`). Shaped by `list_tasks()`. */
export interface InFlightTaskRow {
  id: string
  fun_name?: string
  pool_name?: string
  /** a cluster run's stage and job id (`list_tasks` hpc_stage / hpc_job); '' for a local run */
  hpc_stage?: string
  hpc_job?: string
  image_uid?: string
  /** every image the run covers — a set run's members (`image_uid` is its representative); absent from
   *  an older backend */
  image_uids?: string[]
  /** which project `image_uid` belongs to — one server runs every project's tasks */
  project_uid?: string
  chain_run_id?: string
  /** which node of that run — needed to rebuild the store's `runId::nodeId::imageUid` key */
  chain_node_id?: string
  status?: string
  /** ISO-8601 UTC; `started_at` is `''` until a pool slot admits the task */
  queued_at?: string
  started_at?: string
  /**
   * What the task was submitted with — what makes Re-run possible on a row this tab didn't launch.
   * ABSENT (not `{}`) from a backend that predates it, and the two must not be conflated: a task whose
   * spec has no params legitimately reports `{}`, so only `undefined` means "unknown".
   */
  params?: Record<string, unknown>
  /** the profile that launched it; absent from an older backend */
  by?: string
}

/** What a row needs from the app to become a task-list entry. */
export interface AdoptContext {
  /** the loaded project — a row for an image outside it can't be named, so it is skipped */
  projectUid: string
  /** imageUid → display name, from the project store */
  imageNames: Record<string, string>
  /** fun_name → human label, from the task-defs store (falls back to the fun's last segment) */
  labelFor?: (fun: string) => string
}

/** A task-list entry rebuilt from the snapshot. Deliberately a plain object — the store owns `TaskEntry`. */
export interface AdoptedTask {
  id: string
  module: string
  label: string
  funName: string
  taskName: string
  imageUid: string
  imageName: string
  /** a set run's members, when the snapshot names more than the representative */
  imageUids?: string[]
  projectUid: string
  status: 'queued' | 'running'
  startedAt?: Date
  /** the pool the scheduler queued it in; absent when the snapshot named none */
  pool?: string
  /** the profile that launched it, when the snapshot named one */
  by?: string
  chainRunId?: string
  chainNodeId?: string
  /** the scheduler's id — how a later frame or a recovered outcome matches this row */
  backendTaskId: string
  /** the submitted params, or `undefined` when the snapshot didn't carry them (older backend) */
  params?: Record<string, unknown>
}

const ACTIVE = new Set(['queued', 'running'])

/**
 * Which module page a `fun_name` belongs to — `'importImages.omezarr'` → `'manageImages'`.
 *
 * The shared derivation (`utils/taskModule`), which `addFromChainEvent` also uses: both answer the
 * same question about the same string, and used to answer it with their own copy of the rule.
 */
const moduleFromFun = moduleKeyFromFun

/**
 * Does a live `task:status` frame name a task this tab has no row for, so the in-flight snapshot should
 * be pulled now (`adoptInFlight`)? A task started from ANOTHER socket — Claude's autonomous server in the
 * user's session, a second tab — sends its frames to every socket, but `setStatus` ignores an unknown
 * id, so the run was invisible (and could not be cancelled) here until a reconnect.
 * Only a live status: a run that ended before this tab saw it is the outcome poll's business. Not a
 * backend job (`pool: 'job'`): `adoptsRailJob` makes that row from the frame itself.
 * `known` is matched on the SCHEDULER id (a chain row keeps it on `backendTaskId`).
 * docs/todo/AGENT_GUI_RUNS_PLAN.md D4.
 */
export function adoptsForeignTask(f: { taskId: string; status: string; pool?: string },
                                  known: (id: string) => boolean): boolean {
  return !!f.taskId && ACTIVE.has(f.status) && f.pool !== 'job' && !known(f.taskId)
}

/**
 * Snapshot rows → task-list entries, dropping what this tab can't or shouldn't show.
 *
 * Skipped, each for a reason:
 * - **a terminal row** — the snapshot only ever lists in-flight work, but a row that has just flipped is
 *   the outcome poll's business, not ours.
 * - **an image the loaded project doesn't have** — a row we can't resolve to a name in THIS project may
 *   belong to another one entirely; showing it here would attribute someone else's run to the wrong
 *   place. (The snapshot does carry `project_uid` now — added for the task console, which watches every
 *   project at once. Resolving the image name is the stricter test of the two, so it stays the filter.)
 * - **a row this tab already has** — it launched it, so its entry is richer (params, log, seq). Matched on
 *   the SCHEDULER id, which for a chain row lives on `backendTaskId` rather than `id`.
 * - **a chain node with no `chain_node_id`** — a set-scope node (it bypasses `run_task`, so it has no
 *   record to report one) or a backend too old to send it. Without the node id the row can't take the
 *   store's `runId::nodeId::imageUid` key, and adopting it under its scheduler id would leave a SECOND row
 *   behind as soon as the next `chain:node:*` frame arrived.
 *
 * A chain node WITH its node id is adopted under exactly that key, so the next chain frame updates this
 * row instead of adding one. (The chain *board* recovers a reloaded run separately and more completely,
 * from the run's own persisted state — `/api/chains/run`. This is only about the task list.)
 */
export function adoptableTasks(
  rows: InFlightTaskRow[],
  ctx: AdoptContext,
  known: (id: string) => boolean,
): AdoptedTask[] {
  if (!Array.isArray(rows) || !ctx.projectUid) return []
  const out: AdoptedTask[] = []
  for (const r of rows) {
    const id = String(r?.id ?? '')
    const status = String(r?.status ?? '')
    const fun = String(r?.fun_name ?? '')
    const imageUid = String(r?.image_uid ?? '')
    const runId  = String(r?.chain_run_id ?? '')
    const nodeId = String(r?.chain_node_id ?? '')
    if (!id || !fun || !ACTIVE.has(status) || known(id)) continue
    if (runId && !nodeId) continue
    const imageName = ctx.imageNames[imageUid]
    if (!imageName) continue
    const members = Array.isArray(r.image_uids) ? r.image_uids.map(String) : []
    out.push({
      // a chain row is addressed by the synthetic key the chain frames will use, so the next one updates
      // THIS row; a plain task is addressed by the scheduler id it was launched with
      id:         runId ? `${runId}::${nodeId}::${imageUid}` : id,
      backendTaskId: id,
      ...(runId ? { chainRunId: runId, chainNodeId: nodeId } : {}),
      module:     moduleFromFun(fun),
      label:      ctx.labelFor?.(fun) || fun.split('.').pop() || fun,
      funName:    fun,
      taskName:   fun,
      imageUid,
      imageName,
      // A set run is live on every member, not just the representative its row is keyed by — Queue
      // after waits for it on each (`queueAfter.ts` → `liveGroups`).
      ...(members.length > 1 ? { imageUids: members } : {}),
      projectUid: ctx.projectUid,
      status:     status as 'queued' | 'running',
      // The scheduler's own start, so the elapsed is right from the first render rather than counting
      // from when this tab noticed. `''`/absent = queued, or a backend too old to send it.
      startedAt:  r.started_at ? new Date(r.started_at) : undefined,
      ...(r.pool_name ? { pool: String(r.pool_name) } : {}),
      ...(r.hpc_stage ? { hpcStage: String(r.hpc_stage), hpcJob: String(r.hpc_job ?? '') || undefined } : {}),
      ...(r.by ? { by: String(r.by) } : {}),
      // Only a real object counts. Left `undefined` otherwise, which is what withholds Re-run — an
      // older backend sends nothing, and defaulting to `{}` would present "no params" as the answer.
      ...(r.params && typeof r.params === 'object' && !Array.isArray(r.params)
          ? { params: r.params as Record<string, unknown> } : {}),
    })
  }
  return out
}

/** A status the store got wrong and the snapshot can put right. `id` is the STORE row's id. */
export interface StatusRepair {
  id: string
  status: 'running'
  /** the scheduler's own start — the row has none, since it never saw the transition */
  startedAt?: Date
  /** the EFFECTIVE pool — replaces the requested one the dispatch stamped, which no frame corrected */
  pool?: string
}

/**
 * Rows the tab ALREADY has, whose status it missed — the other half of adoption.
 *
 * `adoptableTasks` skips a known row because its entry is richer (params, log, seq). Richer, but not
 * necessarily current: a task admitted to a pool slot while the socket was down never delivered its
 * `queued → running` frame, and nothing else ever revisits it. The row then sits at Queued for the
 * whole run — visibly wrong next to a sibling that happened to be adopted fresh, and the reason the
 * image table read "some active, some queued" after a backend restart with nothing actually queued.
 *
 * Deliberately ONE transition, `queued → running`. Everything else the snapshot could disagree about
 * belongs to someone else: a row that ended is the outcome poll's (`taskReconcile.ts`), and a row the
 * user cancelled is sticky by design (`setStatus`). Repairing only the transition that has no other
 * owner keeps this from becoming a second, competing source of truth.
 *
 * `resolve` maps a SCHEDULER id to the store row wearing it — for a chain row that is `backendTaskId`,
 * not `id`, which is why the caller owns the lookup.
 */
export function staleInFlightStatuses(
  rows: InFlightTaskRow[],
  resolve: (schedulerId: string) => { id: string; status: string } | undefined,
): StatusRepair[] {
  if (!Array.isArray(rows)) return []
  const out: StatusRepair[] = []
  for (const r of rows) {
    const id = String(r?.id ?? '')
    if (!id || String(r?.status ?? '') !== 'running') continue
    const row = resolve(id)
    if (!row || row.status !== 'queued') continue
    out.push({ id: row.id, status: 'running',
               ...(r.started_at ? { startedAt: new Date(r.started_at) } : {}),
               ...(r.pool_name ? { pool: String(r.pool_name) } : {}) })
  }
  return out
}

/** How long a sent cancel may go unanswered before the row stops waiting (`expiredCancels`). */
export const CANCEL_ACK_TIMEOUT_MS = 10_000

/** A pending cancel that timed out. `id` is the STORE row; `live` is set if the snapshot still lists it. */
export interface CancelTimeout {
  id: string
  live?: { status: 'queued' | 'running'; startedAt?: Date; pool?: string }
}

/**
 * Rows whose cancel has waited longer than `timeoutMs` with neither an ack nor a terminal frame — the
 * backstop for a dropped `task:cancel:ack`, which otherwise left the row at "Cancelling…" with no
 * button until reload. Each is re-derived from the in-flight snapshot: still listed → its live status
 * (the Cancel button returns); not listed → no status, and the outcome poll recovers how it ended if
 * the backend banked it. Rows are matched by SCHEDULER id (`backendTaskId || id`), as in adoption.
 */
export function expiredCancels(
  tasks: Array<{ id: string; backendTaskId?: string; cancelling?: boolean; cancelSentAt?: number }>,
  rows: InFlightTaskRow[],
  now: number,
  timeoutMs: number = CANCEL_ACK_TIMEOUT_MS,
): CancelTimeout[] {
  const live = new Map((Array.isArray(rows) ? rows : []).map(r => [String(r?.id ?? ''), r]))
  const out: CancelTimeout[] = []
  for (const t of tasks) {
    if (!t.cancelling || t.cancelSentAt === undefined || now - t.cancelSentAt < timeoutMs) continue
    const r = live.get(t.backendTaskId || t.id)
    const status = String(r?.status ?? '')
    out.push(r && (status === 'queued' || status === 'running')
      ? { id: t.id, live: { status,
                            ...(r.started_at ? { startedAt: new Date(r.started_at) } : {}),
                            ...(r.pool_name ? { pool: String(r.pool_name) } : {}) } }
      : { id: t.id })
  }
  return out
}

/**
 * The raw snapshot, or `[]` if the check fails.
 *
 * Fails CLOSED to an empty list for the same reason `fetchRecentOutcomes` does: this feeds a display
 * backstop, so a transient error must mean "learned nothing", never an exception in the connect path.
 */
export async function fetchInFlightTasks(signal?: AbortSignal): Promise<InFlightTaskRow[]> {
  // quiet: a background backstop (every ws connect), so a restarting backend doesn't flood the rail
  const r = await tryApi(getJson<unknown>('/api/tasks', { quiet: true, signal }))
  return r.ok && Array.isArray(r.data) ? r.data as InFlightTaskRow[] : []
}

/**
 * Count of in-flight scheduler tasks, or `0` if the check fails.
 *
 * Failing OPEN (0 = idle) is deliberate: the count gates a *warning*, not the action itself, so a
 * transient fetch error must not block a user from quitting or exporting. The cost of a missed
 * warning is lower than the cost of an unusable button.
 *
 * Counts the WHOLE snapshot, including the rows `adoptableTasks` drops — "is the backend busy?" is a
 * different question from "what can this tab show?", and a chain node still writing to disk is exactly
 * the kind of work a quit must warn about.
 */
export async function runningTaskCount(): Promise<number> {
  return (await fetchInFlightTasks()).length
}

/**
 * How many in-flight tasks a plain backend restart (or dev worktree switch) would kill — `0` when the
 * detached task runner is up, since it holds the work and outlives the restart (docs/RUNNER.md).
 * Otherwise tasks run in-process and die with the server, so it is `runningTaskCount()`. A failed
 * runner probe counts as "no runner": the cautious answer, unlike the count's own fail-open.
 */
export async function tasksLostOnRestart(): Promise<number> {
  // can't ask → assume in-process
  const r = await tryApi(getJson<{ enabled?: boolean; running?: boolean } | null>('/api/runner/status', { quiet: true }))
  if (r.ok && r.data?.enabled === true && r.data?.running === true) return 0
  return runningTaskCount()
}
