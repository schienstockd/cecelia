import { ref, onMounted, onUnmounted } from 'vue'
import { useWsStore } from '../stores/ws'
import { getJson, postJson } from '../utils/api'
import { gpuLendStep, GPU_RECLAIM_DELAY_MS, type GpuLendEvent } from '../utils/gpuLend'

// ── The viewer window lends its GPU to an offline movie render ───────────────────
// `api/src/gpu_lend.jl` broadcasts `gpu:lend` before a movie render and `gpu:return` after the last
// one. The window frees its renderer (all of its VRAM) and shows what it is lent to, then rebuilds a
// few seconds after the return — or at once on "Take back". The sequencing is `utils/gpuLend.ts`.
// A window opened DURING a render asks `GET /api/viewer/gpu-lend` and starts lent.

export interface GpuLendHooks {
  /** Whether a renderer is built right now (holds VRAM). */
  holding: () => boolean
  /** Destroy the renderer; the window must not rebuild one while `lentTo` is set. */
  release: () => void
  /** Rebuild the renderer and reload what was on screen. */
  reclaim: () => void
}

export function useGpuLend(hooks: GpuLendHooks) {
  const ws = useWsStore()
  const lentTo = ref<string | null>(null)
  let timer: number | null = null

  function step(ev: GpuLendEvent): boolean {
    const { state, actions } = gpuLendStep({ lentTo: lentTo.value }, ev)
    lentTo.value = state.lentTo
    if (actions.timer !== undefined && timer !== null) { clearTimeout(timer); timer = null }
    if (actions.timer === true) timer = window.setTimeout(() => { timer = null; step({ kind: 'reclaim' }) }, GPU_RECLAIM_DELAY_MS)
    if (actions.release) hooks.release()
    if (actions.reclaim) hooks.reclaim()
    return actions.released
  }

  function onLend(data: Record<string, unknown>) {
    const leaseId = String(data.leaseId ?? '')
    const released = step({ kind: 'lend', label: String(data.label ?? ''), holding: hooks.holding() })
    if (leaseId) {
      postJson('/api/viewer/gpu-lend/ack', { leaseId, released }, { quiet: true })
        .catch(() => { /* the lease ended — the render went ahead without waiting for us */ })
    }
  }
  const onReturn = () => { step({ kind: 'return' }) }
  /** "Take back": rebuild now, while a render may still need the memory. */
  const takeBack = () => { step({ kind: 'reclaim' }) }

  onMounted(async () => {
    ws.on('gpu:lend', onLend)
    ws.on('gpu:return', onReturn)
    try {
      const s = await getJson<{ lent: boolean; label: string }>('/api/viewer/gpu-lend', { quiet: true })
      if (s.lent && lentTo.value === null) step({ kind: 'lend', label: s.label, holding: hooks.holding() })
    } catch { /* no answer = nothing lent */ }
  })
  onUnmounted(() => {
    ws.off('gpu:lend', onLend)
    ws.off('gpu:return', onReturn)
    if (timer !== null) clearTimeout(timer)
  })

  return { lentTo, takeBack }
}
