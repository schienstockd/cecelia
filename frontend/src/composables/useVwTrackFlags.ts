// The flags of the viewer's Tracks strip: the scan of the tracks as shown (GET `/api/tracking/issues?pending=1`),
// stepping through it, and "nothing to fix here" (docs/todo/TRACK_DIRECT_PLAN.md → T4). The scan runs beside the edit
// queue, never in it. An answer counts only for the log position (`seq`) and tracks (`stamp`) the state names.
import { computed, onScopeDispose, ref, shallowRef, watch } from 'vue'
import { getJson } from '../utils/api'
import { debouncedLatest } from '../utils/debouncedLatest'
import type { IssuesResponse, TrackIssue } from '../lib/trackCorrection'
import { answerTrackFlag } from '../lib/trackFlagAnswer'
import { flagTarget, flagText, flagTip, movePlace, noPlace, stepPlace, type FlagPlace, type FlagsLost } from '../utils/viewer/trackFlags'
import type { ShownTracks } from '../utils/viewer/trackEdit'
import type { useVwLabelEdit } from './useVwLabelEdit'

/** All of them: the count and Next must agree. */
const LIMIT = 10000
interface Named { valueName: string; stamp: string; seq: number }
const keyOf = (n: Named) => `${n.valueName}|${n.stamp}|${n.seq}`

export function useVwTrackFlags(d: {
  projectUid: string; imageUid: string
  /** the strip is up: scan after each edit. Otherwise only `check` scans. */
  on: () => boolean
  /** the tracks and log position to scan, null without tracks */
  named: () => Named | null
  /** the tracks drawn: a flag is opened on these */
  tracks: () => ShownTracks | null
  edit: () => Pick<ReturnType<typeof useVwLabelEdit>, 'waiting' | 'refresh' | 'fail'>
  open: (f: TrackIssue) => void
}) {
  const key = computed(() => { const n = d.named(); return n ? keyOf(n) : '' })
  /** `unfinished` null: a flag was called fine since, so it is counted again */
  const answer = shallowRef<{ key: string; unfinished: number | null } | null>(null)
  const failed = ref('')
  const place = shallowRef<FlagPlace>(noPlace())
  let of = ''                    // the tracks `place` is in: other ones start again
  const known = computed(() => !!key.value && answer.value?.key === key.value)

  let running = ''
  const scan = debouncedLatest<Named>(async (n, isCurrent, signal) => {
    const k = running = keyOf(n)
    failed.value = ''
    try {
      const r = await getJson<IssuesResponse>('/api/tracking/issues',
        { query: { projectUid: d.projectUid, imageUid: d.imageUid, valueName: n.valueName, pending: 1, limit: LIMIT }, cache: 'no-store', signal })
      if (!isCurrent() || k !== key.value) return
      if (r.tracked && keyOf({ valueName: n.valueName, stamp: r.stamp ?? '', seq: r.seq ?? 0 }) !== k) {
        await d.edit().refresh()          // edited elsewhere: the state moves, and its scan follows
        if (isCurrent() && k === key.value) failed.value = k
        return
      }
      const tracks = `${n.valueName}|${n.stamp}`
      place.value = movePlace(of === tracks ? place.value : noPlace(), r.issues)
      of = tracks
      answer.value = { key: k, unfinished: r.unfinished ?? 0 }
    } catch {                             // the client logged it
      if (isCurrent()) failed.value = k
    } finally { running = '' }
  }, { wait: 150 })
  onScopeDispose(() => scan.cancel())
  function again() { failed.value = ''; const n = d.named(); if (n) scan.schedule(n) }
  watch(() => d.on() ? key.value : '', k => { if (k && !known.value) again() }, { immediate: true })

  /** Flags no scan finds again after *Update measures*. */
  const lost = computed<FlagsLost>(() => !key.value ? 0 : failed.value === key.value ? 'failed'
    : known.value ? answer.value!.unfinished ?? 'checking' : 'checking')
  /** Have `lost` found out now. */
  function check() {
    if (typeof lost.value === 'number' || running === key.value) return
    again(); scan.flush()
  }
  /** The cells may have moved in the same tracks (a run ended). */
  function reread() { answer.value = null; if (d.on()) again() }

  const ready = computed(() => known.value && !d.edit().waiting.value && !!d.tracks() && keyOf(d.tracks()!) === key.value)
  function go(by: 1 | -1) {
    if (!ready.value || !place.value.flags.length) return
    called.value = null
    place.value = stepPlace(place.value, by)
    d.open(place.value.current!)
  }

  const answering = ref(false)
  /** The flag just called fine, to take that back: until the next step or edit, or the strip is left. */
  const called = shallowRef<{ flag: TrackIssue; key: string } | null>(null)
  const canTakeBack = computed(() => known.value && called.value?.key === key.value && called.value.flag === place.value.current)
  watch(d.on, on => { if (!on) called.value = null })
  /** Nothing to fix at the current flag, or, right after that, flag it again. */
  async function answerCurrent() {
    const back = canTakeBack.value, f = place.value.current, n = d.named(), k = key.value
    if (!known.value || !f?.key || (place.value.left && !back) || !n || answering.value) return
    answering.value = true
    try { await answerTrackFlag({ projectUid: d.projectUid, imageUid: d.imageUid, valueName: n.valueName }, f, !back) }
    catch (e) { d.edit().fail(e); return }
    finally { answering.value = false }
    if (d.named()?.valueName !== n.valueName) return
    if (back) called.value = null         // the scan brings it back, and `movePlace` makes it current
    else {
      if (place.value.current === f && d.on()) called.value = { flag: f, key: k }
      place.value = movePlace(place.value, place.value.flags.filter(x => x.key !== f.key), 'fine')
    }
    if (answer.value) answer.value = { ...answer.value, unfinished: null }
    again()                               // a scan begun before the answer still has it
  }

  /** The flag on screen, while the list is the one for these tracks. */
  const current = computed(() => known.value && !place.value.left ? place.value.current : null)
  const box = computed(() => ({
    state: failed.value && failed.value === key.value ? 'failed' as const : known.value ? 'known' as const : 'checking' as const,
    left: place.value.flags.length, at: current.value ? place.value.at + 1 : 0,
    canStep: ready.value && place.value.flags.length > 0, canFine: !!current.value?.key, canTakeBack: canTakeBack.value, answering: answering.value,
  }))
  /** What to say on the image, and in which frame: the flag gone to last, also once it is off the list. */
  const says = computed(() => {
    const f = known.value ? place.value.current : null, text = f && flagText(place.value)
    return f && text ? { ...flagTarget(f), left: !!place.value.left, text: current.value ? `${text}${text.endsWith('?') ? '' : '.'} ${flagTip(f)}` : text } : null
  })
  return { key, lost, check, reread, again, go, answerCurrent, current, box, says, canTakeBack, answering }
}
