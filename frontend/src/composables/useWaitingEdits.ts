// How many edits made in the viewer wait for *Update measures* on one segmentation (GET `/api/labels/edits`, then each
// `labels:edited`). Until then the stored tables don't have them, and the server starts no run that replaces its tracks
// (`waiting_edits_refusal`, app/src/waiting_edits.jl). Outline edits count too, as there.
import { computed, onScopeDispose, ref, watch, type Ref } from 'vue'
import { useWsStore } from '../stores/ws'
import { isTerminalStatus } from '../lib/taskStatus'
import { getJson } from '../utils/api'
import { latestRun } from '../utils/debouncedLatest'
import type { LabelEditState } from '../utils/viewer/labelEdit'

type Seen = Partial<Pick<LabelEditState, 'seq' | 'pending'>>

export function useWaitingEdits(projectUid: Ref<string>, imageUid: Ref<string>, valueName: Ref<string>) {
  const ws = useWsStore()
  const count = ref(0)
  let seq = -1
  function take(s: Seen) {
    if ((s.seq ?? 0) < seq) return            // a reply older than an edit heard of meanwhile
    seq = s.seq ?? 0; count.value = s.pending ?? 0
  }
  const asked = latestRun<void>(async (_, isCurrent, signal) => {
    const query = { projectUid: projectUid.value, imageUid: imageUid.value, valueName: valueName.value }
    try {
      const s = await getJson<Seen>('/api/labels/edits', { query, cache: 'no-store', quiet: true, signal })
      if (isCurrent()) take(s)
    } catch { /* no mask to edit, so none wait; the server refuses a run in any case */ }
  })
  const read = () => {
    seq = -1
    if (projectUid.value && imageUid.value && valueName.value) void asked.run(); else asked.cancel()
  }
  watch([projectUid, imageUid, valueName], () => { count.value = 0; read() }, { immediate: true })

  const onEdited = (m: Record<string, unknown>) => {
    if (m.projectUid === projectUid.value && m.imageUid === imageUid.value && m.valueName === valueName.value) take(m as Seen)
  }
  // an update that ended has written them; another mask leaves its log behind
  const onStatus = (m: Record<string, unknown>) => { if (m.imageUid === imageUid.value && isTerminalStatus(String(m.status ?? ''))) read() }
  ws.on('labels:edited', onEdited); ws.on('task:status', onStatus)
  onScopeDispose(() => { asked.cancel(); ws.off('labels:edited', onEdited); ws.off('task:status', onStatus) })

  const one = computed(() => count.value === 1)
  /** what a view of the stored tracks says while they wait, '' for none */
  const note = computed(() => !count.value ? '' : `${count.value} edit${one.value ? ' waits' : 's wait'} in the viewer. Shown: tracks before ${one.value ? 'it' : 'them'}.`)
  /** why a queue of track edits can't be applied, '' when it can */
  const refusal = computed(() => !count.value ? '' : `Press Update measures or undo ${one.value ? 'it' : 'them'} in the viewer first`)
  return { count, note, refusal }
}
