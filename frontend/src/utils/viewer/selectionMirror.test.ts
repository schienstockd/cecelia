import { beforeEach, expect, it, vi } from 'vitest'
import { createPinia, setActivePinia } from 'pinia'
import { showHighlightedTracks } from './selectionMirror'
import { useSettingsStore } from '../../stores/settings'
import { useViewerStore } from '../../stores/viewer'

beforeEach(() => {
  const held = new Map<string, string>()
  vi.stubGlobal('localStorage', { getItem: (k: string) => held.get(k) ?? null, setItem: (k: string, v: string) => held.set(k, v), removeItem: (k: string) => held.delete(k) })
  setActivePinia(createPinia())
})

it('whoever highlights tracks, their segmentation\'s tracks go on; the others stay as they were', () => {
  const viewer = useViewerStore(), settings = useSettingsStore()
  showHighlightedTracks(viewer, settings)
  viewer.setTrackHighlight(null)
  expect(settings.getTrackVisibility('A', ['T', 'B'])).toEqual({ T: false, B: false })
  viewer.setTrackHighlight({ imageUid: 'A', valueName: 'T', trackIds: [3], origin: 'claude' })
  expect(settings.getTrackVisibility('A', ['T', 'B'])).toEqual({ T: true, B: false })
})
it('one segmentation turned on does not turn another off', () => {
  const viewer = useViewerStore(), settings = useSettingsStore()
  showHighlightedTracks(viewer, settings)
  settings.setTrackVisibility('A', { B: true })
  viewer.setTrackHighlight({ imageUid: 'A', valueName: 'T', trackIds: [3] })
  expect(settings.getTrackVisibility('A', ['T', 'B'])).toEqual({ T: true, B: true })
})
