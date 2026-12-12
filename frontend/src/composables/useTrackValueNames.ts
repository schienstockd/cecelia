import { getCurrentScope, onScopeDispose, ref, watch, type Ref } from 'vue'
import { resolveTrackValueName } from '../plots/trackDiagnostics'
import { getJson } from '../utils/api'
import { latestRun } from '../utils/debouncedLatest'

/**
 * Load the (all, tracked, active) value-name triple for an image, and resolve the picker's choice.
 *
 * The one loader for this list — the cockpit, the timeline (`TrackSchemeView`), `TrackDiagnosticsView`,
 * `TrackPathsView` (which also colours by its `columns`) and the on-image overlay all call it — so they pick
 * from the same list with the same fallback rule — a second implementation would drift, and a chip
 * naming a segmentation that the paths call did not use is the exact "picker lies about the data
 * behind it" bug the timeline already had to fix (docs/todo/TRACK_SCHEME_PLAN.md P0).
 *
 * Reactive: refetches whenever projectUid/imageUid change. `resolved` gives the picker's current
 * choice with fallback (prefers wanted → active → first tracked → first-of-anything).
 * `auto: false` drops that watch: a caller whose own load must run AFTER the list (TrackSchemeView,
 * TrackDiagnosticsView, TrackPathsView) drives `await reload()` from its own mount / watch / refresh instead, so the
 * route is not asked twice per image switch.
 */
export function useTrackValueNames(
  projectUid: Ref<string>,
  imageUid: Ref<string>,
  wanted: Ref<string>,
  { auto = true }: { auto?: boolean } = {},
) {
  const valueNames = ref<string[]>([])
  const trackedNames = ref<string[]>([])
  const activeName = ref<string>('')
  // `columns` for popType=track IS the per-track (motility) set — speed, displacement, … — what
  // TrackPathsView colours by. NOT `trackAggregates` (the aggregate SUFFIXES "mean", "median", …).
  const columns = ref<string[]>([])
  // the lists answer the LATEST request — false before the first reply and after a failed one, when
  // they are empty or still the previous image's: a caller that prunes a saved pick against them waits
  const answered = ref(false)
  const loading = ref(false)

  // latest-wins: an image switch whose earlier reply lands last must not offer that image's segmentations
  type Q = { projectUid: string; imageUid: string; popType: 'track'; valueName?: string }
  const loader = latestRun<Q>(async (query, isCurrent, signal) => {
    try {
      const d = await getJson<{ valueNames?: string[]; trackedValueNames?: string[]; valueName?: string
                               columns?: string[] }>(
        // quiet: the caller's own load of the same route reports a failure
        '/api/gating/channels', { query, quiet: true, signal })
      if (!isCurrent()) return
      valueNames.value = d.valueNames ?? []
      trackedNames.value = d.trackedValueNames ?? []
      activeName.value = d.valueName ?? ''
      columns.value = d.columns ?? []
      answered.value = true
    } catch {
      // the caller's own load reports any failure the user actually needs
      if (isCurrent()) answered.value = false
    }
  })
  if (getCurrentScope()) onScopeDispose(() => loader.cancel())

  async function load(): Promise<void> {
    if (!projectUid.value || !imageUid.value) {
      loader.cancel()
      valueNames.value = []; trackedNames.value = []; activeName.value = ''; columns.value = []
      answered.value = false
      return
    }
    loading.value = true
    try {
      await loader.run({ projectUid: projectUid.value, imageUid: imageUid.value, popType: 'track',
                         valueName: wanted.value || undefined })
    } finally { loading.value = false }
  }

  if (auto) watch([projectUid, imageUid], () => { void load() }, { immediate: true })

  return {
    valueNames, trackedNames, activeName, columns, answered, loading, reload: load,
    /** The picker's current value with fallback — wanted → active → first tracked → first-of-anything. */
    resolved: () => resolveTrackValueName(wanted.value, trackedNames.value, valueNames.value, activeName.value),
  }
}
