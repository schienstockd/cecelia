// Why a queued task is still queued — the run(s) holding its pool's slots.
//
// The scheduler is one queue per pool for the whole server: every project, every profile. So a task can
// sit at Queued behind work this tab never sees — another profile's GPU segmentation, in a project that
// isn't open. The task list only shows the open project's rows, so before this the user saw "Queued"
// and nothing else. The answer was already in `GET /api/tasks` (pool, launcher, project for every
// in-flight task); this reads it off the WHOLE snapshot, not the per-project slice `adoptableTasks`
// keeps.
//
// Pure: the snapshot and every name lookup come in through the arguments (`composables/useQueueReasons`
// supplies them from the stores).
import type { InFlightTaskRow } from './runningTasks'
import type { TaskEntry } from '../stores/tasks'
import { taskElapsed } from './taskElapsed'
import { profileNameLabel } from './profileApi'

export interface QueueReason {
  /** one short line under the row: `gpu busy: Segment (alice) · 2 ahead` */
  short: string
  /** the detail: each running function, how many, whose, for how long */
  tip: string
}

export interface QueueReasonContext {
  /** the profile this tab runs as — its own runs read "you" */
  selfProfile?: string
  currentProjectUid?: string
  projectName: (uid: string) => string | undefined
  labelFor: (fun: string) => string
  now: number
}

/** Who launched a run, as the reason names them. `''` when the snapshot didn't say. */
function who(by: string | undefined, self: string | undefined): string {
  if (!by) return ''
  if (by === self) return 'you'
  return profileNameLabel(by)
}

/** Another project's name when every run is in the same other project; `''` for the open project. */
function elsewhere(rs: InFlightTaskRow[], ctx: QueueReasonContext): string {
  const ps = new Set(rs.map(r => r.project_uid || ctx.currentProjectUid))
  if (ps.size !== 1) return ''
  const p = [...ps][0]
  if (!p || p === ctx.currentProjectUid) return ''
  return ctx.projectName(p) ?? 'another project'
}

/** How many running groups the tip names before "+N more". */
const TIP_GROUPS = 3

/**
 * The reason, or `null` when there's nothing to say: not queued, a cluster run (its queue is the
 * cluster's, shown by the HPC stage), no pool known, or nothing in the snapshot holding the pool (it
 * hasn't been fetched yet, or the slot is just freeing up).
 */
export function queueReason(
  t: Pick<TaskEntry, 'id' | 'status' | 'pool' | 'backendTaskId' | 'hpcStage'>,
  snapshot: InFlightTaskRow[],
  ctx: QueueReasonContext,
): QueueReason | null {
  if (t.status !== 'queued' || t.hpcStage) return null
  const selfId = t.backendTaskId || t.id
  const self = snapshot.find(r => r.id === selfId)
  const pool = self?.pool_name || t.pool
  if (!pool) return null

  const inPool = snapshot.filter(r => r.pool_name === pool && r.id !== selfId)
  const running = inPool.filter(r => r.status === 'running')
  // Ahead = queued in the same pool before this one. Only countable when the snapshot has our own
  // queued_at; without it, say nothing rather than guess.
  const ahead = self?.queued_at
    ? inPool.filter(r => r.status === 'queued' && !!r.queued_at && r.queued_at < self.queued_at!).length
    : 0
  if (!running.length && !ahead) return null

  const label = (r: InFlightTaskRow) => ctx.labelFor(r.fun_name ?? '') || (r.fun_name ?? '').split('.').pop() || 'task'
  const people = [...new Set(running.map(r => who(r.by, ctx.selfProfile)).filter(Boolean))]

  let short = ''
  if (running.length === 1) {
    const p = people[0]
    short = `${pool} busy: ${label(running[0])}${p ? ` (${p})` : ''}`
  } else if (running.length > 1) {
    short = `${pool} busy: ${running.length} running${people.length ? ` (${people.join(', ')})` : ''}`
  }
  if (ahead) short = short ? `${short} · ${ahead} ahead` : `${ahead} ahead in ${pool}`

  // One entry per function, not per run: a batch of 20 Cellpose runs is "Cellpose ×20", and image
  // names stay out — they are long and the task list already shows them.
  const groups = new Map<string, InFlightTaskRow[]>()
  for (const r of running) groups.set(label(r), [...(groups.get(label(r)) ?? []), r])
  const details = [...groups].slice(0, TIP_GROUPS).map(([name, rs]) => {
    const ppl = [...new Set(rs.map(r => who(r.by, ctx.selfProfile)).filter(Boolean))]
    const proj = elsewhere(rs, ctx)
    const oldest = rs.map(r => r.started_at).filter(Boolean).sort()[0]
    const el = oldest ? taskElapsed(new Date(oldest), undefined, ctx.now) : null
    return `${name}${rs.length > 1 ? ` ×${rs.length}` : ''}${proj ? ` in ${proj}` : ''}`
      + `${ppl.length ? ` (${ppl.join(', ')})` : ''}${el ? `, ${rs.length > 1 ? 'longest ' : ''}${el}` : ''}`
  })
  if (groups.size > TIP_GROUPS) details.push(`+${groups.size - TIP_GROUPS} more`)
  const tip = `Waiting for a free ${pool} slot.`
    + (details.length ? ` Running: ${details.join('; ')}.` : '')
    + (ahead ? ` ${ahead} queued ahead.` : '')
  return { short, tip }
}
