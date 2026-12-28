// A cell in no track, in the viewer's Tracks strip: start a track from it, or add it to one, also before that
// track's first cell (docs/todo/TRACK_DIRECT_PLAN.md → T5). And what a cell put into a track leaves side by side in
// its family, asked before it is saved. The selection and the queue are `useVwTrackEdit`'s.
import { computed, onScopeDispose, shallowRef, watch, type Ref } from 'vue'
import { ApiError, errorMessage, postJson } from '../utils/api'
import { debouncedLatest } from '../utils/debouncedLatest'
import type { FlagCell } from '../lib/trackCorrection'
import { familyWarning, trackOf, TRACKS_MOVED, type ShownTracks, type TrackTool } from '../utils/viewer/trackEdit'
import type { EditReply, useVwLabelEdit } from './useVwLabelEdit'

/** A track with its cells: an id that comes back on other cells is another track. */
export interface PickedTrack { id: number; cells: ReadonlySet<number> }
interface Family { key: string; warns: string }

export function useVwTrackAdd(d: {
  projectUid: string; imageUid: string
  ready: () => boolean
  frame: () => number
  tool: Ref<TrackTool>
  tracks: Ref<ShownTracks | null>
  picked: Ref<PickedTrack | null>
  /** the cell of the flag on screen, when it is about a cell in no track */
  flagged: () => FlagCell | undefined
  edit: () => Pick<ReturnType<typeof useVwLabelEdit>, 'refresh'>
  send: (action: string, make: (s: ShownTracks) => Promise<Record<string, unknown> | string>, done: (r: EditReply) => void) => Promise<void>
  select: (id: number) => void
  say: (text: string, bad?: boolean) => void
}) {
  /** The cell clicked last, and the track selected before that. */
  const clicked = shallowRef<{ label: number; t: number; from: PickedTrack | null } | null>(null)
  const same = (s: ShownTracks, p: PickedTrack) => !!s.byTrack.get(p.id)?.some(r => p.cells.has(s.payload.cells.label![r]))
  const hasCellAt = (s: ShownTracks, id: number, t: number) => !!s.byTrack.get(id)?.some(r => Math.round(s.payload.cells.t?.[r] ?? -1) === t)

  /** The cell in no track that is on offer in this frame, and the track it can go to (0 for none). */
  const loose = computed(() => {
    const s = d.tracks.value, c = [clicked.value, d.flagged()].find(x => x?.t === d.frame())
    if (!s || !c || s.rowOf(c.label) < 0 || trackOf(s, c.label)) return null
    const to = d.picked.value ?? clicked.value?.from
    const track = to && same(s, to) ? to.id : 0
    return { label: c.label, track, taken: !!track && hasCellAt(s, track, c.t) }
  })

  // ── What it does to the family ────────────────────────────────────────────────
  const family = shallowRef<Family | null>(null)
  const keyOf = (s: ShownTracks, track: number, t: number) => `${s.valueName}|${s.stamp}|${s.seq}|${track}|${t}`
  async function ask(s: ShownTracks, track: number, t: number, signal?: AbortSignal): Promise<Family> {
    const r = await postJson<{ daughters: number[]; mother: number }>('/api/labels/edits/link-preview',
      { projectUid: d.projectUid, imageUid: d.imageUid, valueName: s.valueName, trackId: track, t, trackStamp: s.stamp },
      { quiet: [409, 422], signal })
    return { key: keyOf(s, track, t), warns: familyWarning(track, r) }
  }
  /** the track a cell drawn or added now would join */
  const joins = computed(() => {
    const s = d.tracks.value, t = d.frame()
    if (!d.ready() || !s) return null
    const track = loose.value?.track || (d.tool.value === 'draw' ? d.picked.value?.id ?? 0 : 0)
    return track && !hasCellAt(s, track, t) ? { s, track, t, key: keyOf(s, track, t) } : null
  })
  const look = debouncedLatest<NonNullable<typeof joins.value>>(async ({ s, track, t }, isCurrent, signal) => {
    const f = await ask(s, track, t, signal)
    if (isCurrent()) family.value = f
  }, { wait: 60, maxWait: 200, onError: () => {} })          // asked again when it is saved
  onScopeDispose(() => look.cancel())
  watch(() => joins.value?.key, k => { if (!k) look.cancel(); else if (family.value?.key !== k) look.schedule(joins.value!) })
  /** What to know before the next cell is drawn or added. */
  const warns = computed(() => joins.value && family.value?.key === joins.value.key ? family.value.warns : '')

  /** Before a cell goes into `track` at `t`: '' to go on, else why it waits. A warning not shown yet is shown first. */
  async function hold(s: ShownTracks, track: number, t: number, again: string): Promise<string> {
    if (family.value?.key === keyOf(s, track, t)) return ''
    try { family.value = await ask(s, track, t) }
    catch (e) {
      if (!(e instanceof ApiError && e.status === 409)) return errorMessage(e)
      void d.edit().refresh()
      return TRACKS_MOVED
    }
    return family.value.warns && `${family.value.warns}. ${again}`
  }

  // ── The two actions ───────────────────────────────────────────────────────────
  const nowOf = (label: number) => d.tracks.value ? trackOf(d.tracks.value, label) : 0
  function start(): Promise<void> {
    const c = loose.value
    if (!c) return Promise.resolve()
    return d.send('track_start', async () => ({ label: c.label }), () => { const id = nowOf(c.label); d.select(id); d.say(`The cell starts track ${id}`) })
  }
  function add(): Promise<void> {
    const c = loose.value, t = d.frame()
    if (!c?.track) return Promise.resolve()
    return d.send('track_add', async s => {
      if (hasCellAt(s, c.track, t)) return `Track ${c.track} already has a cell in this frame. Take that one out first`
      return await hold(s, c.track, t, 'Press Add again to do it anyway') || { trackId: c.track, label: c.label }
    }, () => { d.select(c.track); d.say(`The cell is in track ${c.track} now`) })
  }
  return { clicked, loose, warns, hold, start, add }
}
