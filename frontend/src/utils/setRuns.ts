// The runs of ONE set, as the Task Manager lists them: this session's live rows for the set's images,
// then the durable history read back from each image's run log (`taskHistoryRows.ts`), newest first.
//
// Built here, not through the task store: the Task Manager hydrates its history with `tasks.setHistory`,
// which REPLACES every history row in the shared store — so a second surface writing the store would
// erase the manager's project-wide list. The Workbench's Runs view (`components/plots/SetRunsView.vue`)
// keeps its rows local and reads the live ones from the store without writing.
import type { TaskEntry } from '../stores/tasks'
import { taskHistoryEntries, liveSchedulerIds, type HistoryImage } from './taskHistoryRows'

export interface SetRunsContext {
  projectUid: string
  labelFor?: (fun: string) => string
}

/** A run is in this set when its image is. `live` is the task store's list; its history rows are
 *  skipped (they are the manager's, and the set's own history is rebuilt below). */
export function setRunEntries(images: HistoryImage[], live: readonly TaskEntry[], ctx: SetRunsContext): TaskEntry[] {
  const uids = new Set(images.map(i => i.uid))
  const mine = live.filter(t => !t.history && uids.has(t.imageUid)
    && (!t.projectUid || t.projectUid === ctx.projectUid))
  // a live row wins over its own record — matched on the scheduler id, as the Task Manager does
  const liveIds = liveSchedulerIds(mine)
  const history = taskHistoryEntries(images, { projectUid: ctx.projectUid, labelFor: ctx.labelFor,
                                               hasId: id => liveIds.has(id) })
  const at = (t: TaskEntry) => t.startedAt?.getTime() ?? -Infinity
  return [...mine.sort((a, b) => at(b) - at(a)), ...history]
}
