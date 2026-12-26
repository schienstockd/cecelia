// What the waiting edits do to the tracks of each segmentation (GET `/api/labels/edits/tracks`), kept at each
// edit log's position: an edit, an undo or a redo, here or in another window, moves that (`labelEditSeqs`) and
// is fetched again. Laid on the stored tracks by `withTrackChanges`. docs/todo/TRACK_DIRECT_PLAN.md.
import { onScopeDispose, shallowRef, watch } from 'vue'
import { getJson, isAbort } from '../utils/api'
import type { TrackChanges } from '../utils/viewer/trackEdit'

export function useVwTrackChanges(d: {
  projectUid: string; imageUid: string
  /** segmentation → its edit log's position (`ViewerMeta.labelEditSeqs`) */
  seqs: () => Readonly<Record<string, number>> | undefined
}) {
  const changes = shallowRef<ReadonlyMap<string, TrackChanges>>(new Map())
  interface Job { seq: number; ac: AbortController; done: Promise<void> }
  const jobs = new Map<string, Job>()

  /** Settles once the answer held is of position `seq` or later. A newer request takes the place of an older one. */
  function follow(vn: string, seq: number, again = false): Promise<void> {
    if (!again && (changes.value.get(vn)?.seq ?? -1) >= seq) return Promise.resolve()
    const was = jobs.get(vn)
    if (was && !again && was.seq >= seq) return was.done
    was?.ac.abort()
    const ac = new AbortController()
    const job: Job = { seq, ac, done: Promise.resolve() }
    job.done = getJson<TrackChanges>('/api/labels/edits/tracks',
      { query: { projectUid: d.projectUid, imageUid: d.imageUid, valueName: vn }, cache: 'no-store', signal: ac.signal })
      .then(r => {
        if (jobs.get(vn) !== job) return
        changes.value = new Map(changes.value).set(vn, r)
      })
      // superseded: whoever waited wants the newer one
      .catch(e => { if (!isAbort(e)) throw e; const now = jobs.get(vn); return now && now !== job ? now.done : undefined })
      .finally(() => { if (jobs.get(vn) === job) jobs.delete(vn) })
    jobs.set(vn, job)
    return job.done
  }
  watch(() => ({ ...d.seqs() }), now => {
    // the client logs a failure; the stored tracks stay up
    for (const [vn, seq] of Object.entries(now)) follow(vn, seq).catch(() => {})
  }, { immediate: true, deep: true })
  onScopeDispose(() => { for (const j of jobs.values()) j.ac.abort(); jobs.clear() })
  return { changes, follow }
}
