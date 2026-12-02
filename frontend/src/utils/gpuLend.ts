// A viewer window lending its GPU to an offline movie render (`api/src/gpu_lend.jl`). The backend
// broadcasts `gpu:lend` before a render and `gpu:return` after the last one; the window frees its
// renderer on the first, and rebuilds a little after the second. Pure step function here, so the
// sequencing is testable without a GPU; `composables/useGpuLend.ts` carries out the actions.

/** How long after `gpu:return` the window waits before rebuilding. A batch's next movie lends again
 *  within a second or two (the backend's ~1.5 s ack wait included), and rebuilding a 12 GB cache in
 *  between would only be thrown away again. */
export const GPU_RECLAIM_DELAY_MS = 4000

export interface GpuLendState {
  /** What the GPU is lent to (a movie's file name), or `null` while the window holds it. */
  lentTo: string | null
}

export type GpuLendEvent =
  | { kind: 'lend'; label: string; holding: boolean }   // `holding` = a renderer is built now
  | { kind: 'return' }
  | { kind: 'reclaim' }                                  // the grace timer fired, or "Take back"

export interface GpuLendActions {
  /** Destroy the renderer now. */
  release: boolean
  /** Rebuild the renderer now. */
  reclaim: boolean
  /** Start (true) or stop (false) the grace timer; `undefined` leaves it alone. */
  timer?: boolean
  /** The ack's `released` — whether THIS lend freed memory. */
  released: boolean
}

const NONE: GpuLendActions = { release: false, reclaim: false, released: false }

export function gpuLendStep(state: GpuLendState, ev: GpuLendEvent): { state: GpuLendState; actions: GpuLendActions } {
  switch (ev.kind) {
    case 'lend': {
      // Already lent (the previous movie of a batch): stay lent, stop a pending rebuild, nothing freed.
      const release = state.lentTo === null && ev.holding
      return { state: { lentTo: ev.label || 'a movie render' },
               actions: { ...NONE, release, released: release, timer: false } }
    }
    case 'return':
      return { state, actions: { ...NONE, timer: state.lentTo !== null ? true : undefined } }
    case 'reclaim':
      if (state.lentTo === null) return { state, actions: NONE }
      return { state: { lentTo: null }, actions: { ...NONE, reclaim: true, timer: false } }
  }
}
