// Edit's *Update measures*: runs `segment.update_measures` on the mask being edited, or `tracking.update_tracks`
// when only tracks were edited (`updateFun`), and has Edit read the
// mask's state again whenever a task on this image ends (its edits are in the mask now, or the mask was
// made anew). docs/todo/CORRECTION_DIRECT_PLAN.md → D6.
import { computed, onUnmounted, ref, shallowRef, watch } from 'vue'
import { useTaskStore } from '../stores/tasks'
import { useWsStore } from '../stores/ws'
import { isTerminalStatus } from '../lib/taskStatus'
import type { MeasureSettings, TrackMeasureSettings } from '../utils/viewer/labelEdit'
import { UPDATE_TRACKS_FUN, updateFun } from '../utils/viewer/trackEdit'
import type { useVwLabelEdit } from './useVwLabelEdit'
import type { useVwTrackFlags } from './useVwTrackFlags'

export function useVwMeasureUpdate(d: {
  projectUid: string; imageUid: string; imageName: () => string
  edit: Pick<ReturnType<typeof useVwLabelEdit>, 'state' | 'note' | 'refresh' | 'waiting'>
  flags: Pick<ReturnType<typeof useVwTrackFlags>, 'key' | 'lost' | 'check'>
  /** a run on this image ended: its cell table may be another */
  onRun: () => void
}) {
  const tasks = useTaskStore()
  const ws = useWsStore()
  /** the run asked for here, until it ends */
  const taskId = ref('')
  const updating = computed(() => !!taskId.value || !!d.edit.state.value?.updating)

  type Settings = Partial<MeasureSettings & TrackMeasureSettings>
  const free = () => !!d.edit.state.value?.pending && !updating.value && !d.edit.waiting.value
  /** *Update measures* pressed, but it would lose flags, or that isn't known yet. `told`: the user was shown which. */
  const held = shallowRef<{ key: string; settings?: Settings; told: boolean } | null>(null)
  /** what to ask before it starts, null for nothing */
  const question = computed(() => held.value && !updating.value ? d.flags.lost.value : null)
  function update(settings?: Settings) {
    if (!free()) return
    d.edit.note.value = null
    if (d.flags.lost.value === 0) { start(settings); return }
    held.value = { key: d.flags.key.value, settings, told: typeof d.flags.lost.value === 'number' }
    d.flags.check()
  }
  const goBack = () => { held.value = null }
  watch([d.flags.key, d.flags.lost], ([key, lost]) => {
    const h = held.value
    if (!h) return
    const moved = key !== h.key || !free()
    if (moved || lost === 0) {
      held.value = null
      // only a press that has not been asked anything starts by itself
      if (h.told) return
      if (moved) d.edit.note.value = { text: 'The edits have changed. Update again.', bad: true }
      else start(h.settings)
    } else if (lost !== 'checking') h.told = true
  }, { flush: 'sync' })

  /** `settings` only when the server has none on record; else it measures as last time. */
  function start(settings?: Settings) {
    const s = d.edit.state.value
    if (!s || !free()) return
    held.value = null
    const funName = updateFun(s), ofTracks = funName === UPDATE_TRACKS_FUN
    const params = { valueName: s.valueName, ...settings }
    const t = tasks.add({ module: ofTracks ? 'tracking' : 'segment', label: 'Update measures', imageUid: d.imageUid, imageName: d.imageName(),
                          status: 'queued', taskName: ofTracks ? 'updateTracks' : 'updateMeasures', funName, params,
                          projectUid: d.projectUid })
    taskId.value = t.id
    d.edit.note.value = null
    ws.send({ type: 'task:run', taskId: t.id, funName, params, imageUid: d.imageUid,
              projectUid: d.projectUid, setUid: '', poolName: 'cpu' })
  }

  async function onStatus(msg: Record<string, unknown>) {
    const status = String(msg.status ?? ''), ours = !!taskId.value && msg.taskId === taskId.value
    if (!isTerminalStatus(status) || !(ours || msg.imageUid === d.imageUid)) return
    await d.edit.refresh()
    d.onRun()
    if (!ours) return
    taskId.value = ''
    d.edit.note.value = status === 'done' ? { text: 'Measures updated' }
      : { text: `${status === 'cancelled' ? 'Update cancelled' : 'Update failed, see its log'}. Your edits are kept.`, bad: true }
  }
  ws.on('task:status', onStatus)
  onUnmounted(() => ws.off('task:status', onStatus))

  return { updating, update, question, goBack, updateAnyway: start }
}
