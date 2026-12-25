// Per-image stale outputs, and which results the user has checked, for the open project —
// `GET /api/analysis/lineage` (whole project, one call: measured ~40 ms on 17 images, ~120 ms on 11
// processed ones), read by the image table's QC dot and the Run panel's advisory
// (lib/staleOutputs.ts), and by the Status cell and the sidebar's tick (utils/checkedRuns.ts).
//
// Refetched when the project changes, when a task finishes (any image's data version bumps) and when one
// starts, fails or is cancelled (a tick can lapse, or its output be busy, without new data). One
// debounced sink, so a set run finishing image after image costs one request, not one per image.
import { defineStore, acceptHMRUpdate } from 'pinia'
import { ref, watch } from 'vue'
import { useProjectMetaStore } from './projectMeta'
import { useProjectStore } from './project'
import { debouncedLatest } from '../utils/debouncedLatest'
import { getJson, postJson } from '../utils/api'
import { useTaskStore } from './tasks'
import type { CheckableRun, ImageChecks } from '../utils/checkedRuns'
import { staleByImage, type Lineage, type StaleOutput } from '../lib/staleOutputs'

export const useStaleOutputsStore = defineStore('staleOutputs', () => {
  const byImage = ref<Record<string, StaleOutput[]>>({})
  const checksByImage = ref<Record<string, ImageChecks>>({})
  const projectMeta = useProjectMetaStore()
  const taskStore = useTaskStore()
  // a lineage request sent before a tick must not put the list from before it back
  let clock = 0
  let answered: Record<string, number> = {}
  const projectStore = useProjectStore()

  const sink = debouncedLatest<string>(async (uid, isCurrent, signal) => {
    if (!uid) return
    const sent = ++clock
    const lin = await getJson<Lineage>('/api/analysis/lineage', { query: { projectUid: uid, checks: '1' }, signal })
    if (!isCurrent() || projectMeta.current?.uid !== uid) return
    byImage.value = staleByImage(lin)
    const next: Record<string, ImageChecks> = {}
    for (const im of lin.images ?? []) {
      const c = (answered[im.uid] ?? 0) > sent ? checksByImage.value[im.uid] : im.checks
      if (c) next[im.uid] = c
    }
    checksByImage.value = next
  }, { wait: 1500, onError: () => { /* advisory: a failed lookup shows nothing, as before */ } })

  watch(() => projectMeta.current?.uid ?? '', uid => {
    byImage.value = {}          // never show one project's findings on another
    checksByImage.value = {}
    answered = {}
    sink.schedule(uid)
    sink.flush()
  }, { immediate: true })
  watch(() => Object.values(projectStore.dataVersion).reduce((a, b) => a + b, 0),
        () => sink.schedule(projectMeta.current?.uid ?? ''))
  watch(() => {
    const n = { running: 0, failed: 0, cancelled: 0 }
    for (const t of taskStore.tasks) if (t.status in n) n[t.status as keyof typeof n]++
    return `${n.running}/${n.failed}/${n.cancelled}`
  }, () => sink.schedule(projectMeta.current?.uid ?? ''))

  /** Tick (or untick) one output's run on an image. Throws when the server refuses. */
  async function setChecked(imageUid: string, run: CheckableRun, checked: boolean): Promise<void> {
    const projectUid = projectMeta.current?.uid
    if (!projectUid) return
    try {
      const r = await postJson<{ checks: ImageChecks }>('/api/images/handcheck',
        { projectUid, imageUid, kind: 'user', checked, runAt: run.at, ...(run.taskId ? { taskId: run.taskId } : {}) })
      if (projectMeta.current?.uid !== projectUid) return
      answered[imageUid] = ++clock
      checksByImage.value = { ...checksByImage.value, [imageUid]: r.checks }
    } catch (e) {
      sink.schedule(projectUid)      // refused: what is on screen is out of date
      throw e
    }
  }

  return { byImage, checksByImage, setChecked }
})

if (import.meta.hot) import.meta.hot.accept(acceptHMRUpdate(useStaleOutputsStore, import.meta.hot))
