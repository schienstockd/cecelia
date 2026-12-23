// A foreground action's outcome, said twice: a log-rail line (the record) and a toast (on screen now).
// For an action whose effect the user can't see from where they clicked — it changed images that aren't
// on screen, or it refused — the log rail alone leaves the click looking like it did nothing.
// docs/UI.md → *Toast notifications*: toast is for "a foreground op just done", which this is.
import { useLogStore } from '../stores/log'
import { useToast, type ToastSeverity } from './useToast'

/** Life per severity: a refusal or a failure is read, not glanced at. */
const LIFE: Record<ToastSeverity, number> = { info: 3000, success: 3000, warn: 4000, error: 6000 }

export function useAnnounce(source: string) {
  const log = useLogStore()
  const toast = useToast()
  return function announce(severity: ToastSeverity, summary: string, detail?: string) {
    const opts = { source, detail }
    if (severity === 'error') log.error(summary, opts)
    else if (severity === 'warn') log.warn(summary, opts)
    else log.info(summary, opts)
    toast.add({ severity, summary, detail, life: LIFE[severity] })
  }
}
