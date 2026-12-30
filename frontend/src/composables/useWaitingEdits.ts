// How many edits made in the viewer wait for *Update measures* on the segmentations a view shows (GET `/api/labels/edits`, then each
// `labels:edited`). Until then the stored tables don't have them. Outline edits count too.
import { computed, onScopeDispose, ref, watch, type Ref } from 'vue'
import { useWsStore } from '../stores/ws'
import { isTerminalStatus } from '../lib/taskStatus'
import { getJson } from '../utils/api'
import { latestRun } from '../utils/debouncedLatest'
import type { LabelEditState } from '../utils/viewer/labelEdit'

type Seen = Partial<Pick<LabelEditState, 'seq' | 'pending'>>

export function useWaitingEdits(projectUid: Ref<string>, imageUid: Ref<string>, valueNames: Ref<readonly string[]>) {
  const ws = useWsStore()
  const pending = ref<Record<string, number>>({})      // per segmentation: each has its own edit log
  const count = computed(() => Object.values(pending.value).reduce((a, b) => a + b, 0))
  const seqs = new Map<string, number>()
  function take(vn: string, s: Seen) {
    if ((s.seq ?? 0) < (seqs.get(vn) ?? -1)) return            // a reply older than an edit heard of meanwhile
    seqs.set(vn, s.seq ?? 0); pending.value = { ...pending.value, [vn]: s.pending ?? 0 }
  }
  const asked = latestRun<void>(async (_, isCurrent, signal) => {
    await Promise.all(valueNames.value.map(async valueName => {
      const query = { projectUid: projectUid.value, imageUid: imageUid.value, valueName }
      try {
        const s = await getJson<Seen>('/api/labels/edits', { query, cache: 'no-store', quiet: true, signal })
        if (isCurrent()) take(valueName, s)
      } catch { /* no mask to edit, so none wait; the server refuses a run in any case */ }
    }))
  })
  const read = () => {
    seqs.clear()
    if (projectUid.value && imageUid.value && valueNames.value.length) void asked.run(); else asked.cancel()
  }
  watch(() => JSON.stringify([projectUid.value, imageUid.value, valueNames.value]),
        () => { pending.value = {}; read() }, { immediate: true })

  const onEdited = (m: Record<string, unknown>) => {
    const vn = String(m.valueName ?? '')
    if (m.projectUid === projectUid.value && m.imageUid === imageUid.value && valueNames.value.includes(vn)) take(vn, m as Seen)
  }
  // an update that ended has written them; another mask leaves its log behind
  const onStatus = (m: Record<string, unknown>) => { if (m.imageUid === imageUid.value && isTerminalStatus(String(m.status ?? ''))) read() }
  ws.on('labels:edited', onEdited); ws.on('task:status', onStatus)
  onScopeDispose(() => { asked.cancel(); ws.off('labels:edited', onEdited); ws.off('task:status', onStatus) })

  const one = computed(() => count.value === 1)
  /** what a view of the stored tracks says while they wait, '' for none */
  const note = computed(() => !count.value ? '' : `${count.value} edit${one.value ? ' waits' : 's wait'} in the viewer. Shown: tracks before ${one.value ? 'it' : 'them'}.`)
  return { count, note }
}
