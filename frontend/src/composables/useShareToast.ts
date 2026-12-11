/**
 * The post-Save outcome chip of a Share: the draw / annotate layer closes on Save, taking the "paste to
 * Claude" hint with it, so the host shows the outcome itself for a few seconds (~7 s, long enough to
 * switch windows and paste). One per host: the plot canvases (`useCanvasShare`) and the viewer window
 * (`useVwShare`, `.vw-share-chip`).
 */
import { ref } from 'vue'
import type { ShareOutcome } from '../utils/shareOutcome'

export function useShareToast() {
  const shareToast = ref<ShareOutcome | null>(null)
  let shareToastTimer: number | null = null
  function showShareToast(kind: 'ok' | 'fail', message: string, ms = 7000) {
    shareToast.value = { kind, message }
    if (shareToastTimer) clearTimeout(shareToastTimer)
    shareToastTimer = window.setTimeout(() => { shareToast.value = null; shareToastTimer = null }, ms)
  }
  function dismissShareToast() {
    shareToast.value = null
    if (shareToastTimer) { clearTimeout(shareToastTimer); shareToastTimer = null }
  }
  return { shareToast, showShareToast, dismissShareToast }
}
