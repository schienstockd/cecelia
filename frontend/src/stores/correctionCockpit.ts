import { defineStore, acceptHMRUpdate } from 'pinia'
import { reactive } from 'vue'

// The tracks selected on the track timeline and in the correction cockpit: one selection, read and written by both.
// Per (project, image, segmentation), because a track id is only unique there.

/** Empty until all three are known, never a partial key. */
export function trackSetKey(projectUid: string, imageUid: string, valueName: string): string {
  return (projectUid && imageUid && valueName) ? `${projectUid}|${imageUid}|${valueName}` : ''
}

export interface CockpitScopeState {
  /** Track IDs currently selected — stringified so the same rendering path works in both. */
  selectedTracks: string[]
}
const EMPTY: CockpitScopeState = { selectedTracks: [] }

export const useCorrectionCockpitStore = defineStore('correctionCockpit', () => {
  const scopes = reactive<Record<string, CockpitScopeState>>({})
  const state = (key: string): CockpitScopeState => key ? (scopes[key] ?? EMPTY) : EMPTY
  function setSelectedTracks(key: string, ids: string[]): void {
    if (key) scopes[key] = { selectedTracks: [...ids] }
  }
  return { scopes, state, setSelectedTracks }
})

if (import.meta.hot) import.meta.hot.accept(acceptHMRUpdate(useCorrectionCockpitStore, import.meta.hot))
