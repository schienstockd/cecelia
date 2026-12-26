// Ask before a tracking run replaces track edits made by hand. Every place that sends a run calls
// `confirmTrackEdits` first; the one dialog (`components/TrackEditsDialog.vue`) is mounted in App.vue.
// The count is the backend's (`run_track_edits`, app/src/applied_track_edits.jl). A chain has its own
// pre-flight, which lists the same edits.

import { ref } from 'vue'
import { postJson } from '../utils/api'

export interface RunToCheck {
  funName: string; params: unknown; projectUid: string; imageUids: readonly string[]
}

/** The open question: edits per image, and how to answer it. */
export const trackEditsQuestion = ref<{ edits: Record<string, number>; answer: (run: boolean) => void } | null>(null)

/** Only a tracking function can replace tracks; the backend decides which of them does. */
export const canReplaceTracks = (funName: string) => funName.startsWith('tracking.')

/** Whether to go ahead with these runs: true at once when they replace no hand edits, else the user's answer. */
export async function confirmTrackEdits(runs: readonly RunToCheck[]): Promise<boolean> {
  const ask = runs.filter(r => canReplaceTracks(r.funName) && r.imageUids.length)
  if (!ask.length) return true
  if (trackEditsQuestion.value) return false       // already asking: a second press is not an answer
  const edits: Record<string, number> = {}
  for (const res of await Promise.all(ask.map(check)))
    for (const [uid, n] of Object.entries(res)) edits[uid] = Math.max(edits[uid] ?? 0, n)
  if (!Object.keys(edits).length) return true
  if (trackEditsQuestion.value) return false
  return new Promise(resolve => {
    trackEditsQuestion.value = { edits, answer: run => { trackEditsQuestion.value = null; resolve(run) } }
  })
}

async function check(r: RunToCheck): Promise<Record<string, number>> {
  try {
    const res = await postJson<{ trackEdits?: Record<string, number> } | null>('/api/tasks/write-check',
      { funName: r.funName, params: r.params, projectUid: r.projectUid, imageUids: r.imageUids })
    return res?.trackEdits ?? {}
  } catch { return {} }   // a check that cannot answer never stops a run
}
