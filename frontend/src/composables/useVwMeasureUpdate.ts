// Edit's *Update measures*: runs `segment.update_measures` on the mask being edited, and has Edit read the
// mask's state again whenever a task on this image ends (its edits are in the mask now, or the mask was
// made anew). docs/todo/CORRECTION_DIRECT_PLAN.md → D6.
import { computed, onUnmounted, ref } from 'vue'
import { useTaskStore } from '../stores/tasks'
import { useWsStore } from '../stores/ws'
import { isTerminalStatus } from '../lib/taskStatus'
import type { MeasureSettings } from '../utils/viewer/labelEdit'
import type { useVwLabelEdit } from './useVwLabelEdit'

export const UPDATE_MEASURES_FUN = 'segment.update_measures'

export function useVwMeasureUpdate(d: {
  projectUid: string; imageUid: string; imageName: () => string
  edit: Pick<ReturnType<typeof useVwLabelEdit>, 'state' | 'note' | 'refresh' | 'waiting'>
}) {
  const tasks = useTaskStore()
  const ws = useWsStore()
  /** the run asked for here, until it ends */
  const taskId = ref('')
  const updating = computed(() => !!taskId.value || !!d.edit.state.value?.updating)

  /** `settings` only when the server has none on record; else it measures as last time. */
  function update(settings?: MeasureSettings) {
    const s = d.edit.state.value
    if (!s?.pending || updating.value || d.edit.waiting.value) return
    const params = { valueName: s.valueName, ...settings }
    const t = tasks.add({ module: 'segment', label: 'Update measures', imageUid: d.imageUid, imageName: d.imageName(),
                          status: 'queued', taskName: 'updateMeasures', funName: UPDATE_MEASURES_FUN, params,
                          projectUid: d.projectUid })
    taskId.value = t.id
    d.edit.note.value = null
    ws.send({ type: 'task:run', taskId: t.id, funName: UPDATE_MEASURES_FUN, params, imageUid: d.imageUid,
              projectUid: d.projectUid, setUid: '', poolName: 'cpu' })
  }

  async function onStatus(msg: Record<string, unknown>) {
    const status = String(msg.status ?? ''), ours = !!taskId.value && msg.taskId === taskId.value
    if (!isTerminalStatus(status) || !(ours || msg.imageUid === d.imageUid)) return
    await d.edit.refresh()
    if (!ours) return
    taskId.value = ''
    d.edit.note.value = status === 'done' ? { text: 'Measures updated' }
      : { text: `${status === 'cancelled' ? 'Update cancelled' : 'Update failed, see its log'}. Your edits are kept.`, bad: true }
  }
  ws.on('task:status', onStatus)
  onUnmounted(() => ws.off('task:status', onStatus))

  return { updating, update }
}
