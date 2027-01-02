// The Tracks strip of the viewer's Edit mode, the pure half: the tracks as shown (the stored ones with the
// waiting edits on them), the keys and the wording. State and requests are `composables/useVwTrackEdit.ts`. Which
// cell is in which track is the server's answer (`api/src/track_edits_api.jl`); nothing here works one out.
// docs/todo/TRACK_DIRECT_PLAN.md → T2; layout and wording: docs/todo/track-direct/mock.html.
import type { ViewerMeta } from '../volumeViewer'
import { drawsTracksOf, jumpTest, labelRows, SEG_STRIDE, trackIdHex, zPlaneOf, type OverlayPayload, type SegmentBuffer, type TrackJump } from '../viewerOverlays'
import type { MaskPopLayer } from '../maskPopTable'
import { MEDIA_BG, OVERLAY_GREY, WHITE } from '../../plots/fixedColours'
import { readableOn, tokenColour } from '../colour'
import type { LabelEditState } from './labelEdit'
import { undoKey } from '../undoKey'
import { takesText } from '../typingTarget'

/** GET `/api/labels/edits/tracks`: what the waiting edits do to the tracks of `stamp` (null: nothing to lay on). */
export interface TrackChanges {
  seq: number
  stamp: string | null
  /** cells of the table whose track (0 = none) or `track_source` is another now */
  changes: { label: number; before: number; after: number; source: string }[]
  /** cells drawn since the table was written, at their centre in level-0 pixels */
  cells: { label: number; t: number; track: number; source: string; x: number; y: number; z: number }[]
}

/** The tracks on screen: `stamp` and `seq` name them, and go with a request made on them. */
export interface ShownTracks {
  valueName: string
  stamp: string
  seq: number
  payload: OverlayPayload
  /** label → row of `payload.cells`, -1 for none */
  rowOf: (label: number) => number
  /** track → its rows, in time order */
  byTrack: Map<number, number[]>
}

const patched = new WeakMap<OverlayPayload, { by: TrackChanges; added: boolean; out: OverlayPayload }>()
/**
 * `payload` with the waiting edits on it, or `payload` itself when there are none or they were made on other
 * tracks. `added`: with the cells drawn since, for a layer that draws every cell; a population's rows are its own.
 */
export function withTrackChanges(
  payload: OverlayPayload, by: TrackChanges | null | undefined, voxelUm: ViewerMeta['voxelUm'] | undefined, added = true,
): OverlayPayload {
  const { label, track } = payload.cells
  if (!by || !by.stamp || by.stamp !== payload.trackStamp || !label || !track?.length) return payload
  if (!by.changes.length && !(added && by.cells.length)) return payload
  const held = patched.get(payload)
  if (held?.by === by && held.added === added) return held.out
  const now = new Map(by.changes.map(c => [c.label, c]))
  const cells = { ...payload.cells, track: track.map((id, r) => { const c = now.get(label[r]); return c ? c.after || -1 : id }),
                  storedTrack: track, trackSource: payload.cells.trackSource?.map((s, r) => now.get(label[r])?.source ?? s) }
  const more = added ? by.cells : []
  const plus = <T,>(have: T[] | undefined, of: (c: TrackChanges['cells'][number]) => T) => have?.length ? [...have, ...more.map(of)] : have
  if (more.length) {
    const [vx, vy, vz] = voxelUm ?? [1, 1, 1]
    cells.track = [...cells.track, ...more.map(c => c.track || -1)]
    cells.storedTrack = [...track, ...more.map(() => -1)]
    cells.label = plus(cells.label, c => c.label)
    cells.t = plus(cells.t, c => c.t)
    cells.x = plus(cells.x, c => c.x * vx)
    cells.y = plus(cells.y, c => c.y * vy)
    cells.z = plus(cells.z, c => c.z * vz)
    cells.trackSource = plus(cells.trackSource, c => c.source)
  }
  const values = payload.values && [...payload.values, ...more.map(() => null)]
  // coloured by track: a cell's value is its track
  if (values && payload.valueKind === 'track') values.forEach((_, r) => {
    const now = cells.track[r]
    if (r >= track.length || now !== track[r]) values[r] = now > 0 ? now : null
  })
  const joined = new Map(by.changes.filter(c => c.after > 0).map(c => [c.label, c.source]))
  const pops = payload.pops.map(p => p.hasTracks || !p.labels.some(l => joined.has(l) && (!p.uid || drawsTracksOf(joined.get(l)!, p.uid))) ? p : { ...p, hasTracks: true })
  const out = { ...payload, cells, values, pops, nCells: payload.nCells + more.length }
  patched.set(payload, { by, added, out })
  return out
}

export function shownTracks(valueName: string, seq: number, payload: OverlayPayload): ShownTracks {
  const { label = [], track = [], t = [] } = payload.cells
  const byTrack = new Map<number, number[]>()
  track.forEach((id, r) => { if (id > 0) { const g = byTrack.get(id); if (g) g.push(r); else byTrack.set(id, [r]) } })
  for (const rows of byTrack.values()) rows.sort((a, b) => t[a] - t[b])
  return { valueName, stamp: payload.trackStamp ?? '', seq, payload, rowOf: labelRows(label), byTrack }
}

/** The track of a cell, 0 for none. */
export const trackOf = (s: ShownTracks, label: number): number => {
  const r = s.rowOf(label)
  return r < 0 ? 0 : Math.max(s.payload.cells.track?.[r] ?? 0, 0)
}
/** x, y in level-0 pixels (the middle of a pixel is at .5); `z` is the plane its dot and line are drawn on. */
export interface TrackCell { label: number; t: number; x: number; y: number; z: number }
/** A track's cells in time order. */
export function trackCells(s: ShownTracks, id: number, voxelUm: ViewerMeta['voxelUm']): TrackCell[] {
  const c = s.payload.cells
  return (s.byTrack.get(id) ?? []).map(r => cellAt(c, r, voxelUm))
}
export const cellAt = (c: OverlayPayload['cells'], r: number, [vx, vy, vz]: ViewerMeta['voxelUm']): TrackCell => ({
  label: c.label![r], t: Math.round(c.t?.[r] ?? 0), x: (c.x?.[r] ?? 0) / (vx || 1) + 0.5, y: (c.y?.[r] ?? 0) / (vy || 1) + 0.5,
  z: zPlaneOf(c.z?.[r] ?? 0, vz) })

/** The cells of frame `t` that are in a track, each with its track. */
export function numberedCells(s: ShownTracks, t: number, voxelUm: ViewerMeta['voxelUm']): (TrackCell & { track: number })[] {
  const c = s.payload.cells, out: (TrackCell & { track: number })[] = []
  c.t?.forEach((at, r) => { if (Math.round(at) === t && (c.track?.[r] ?? 0) > 0) out.push({ ...cellAt(c, r, voxelUm), track: c.track![r] }) })
  return out
}

/** The mask coloured by track: a cell its track's colour, one in no track grey (`maskPopTable`): white is the selected one. */
export function trackMaskLayer(s: ShownTracks): MaskPopLayer {
  const { label = [] } = s.payload.cells
  const by = new Map<string, number[]>()
  for (const [id, rows] of s.byTrack) {
    const hex = trackIdHex(id), g = by.get(hex) ?? []
    for (const r of rows) g.push(label[r])
    by.set(hex, g)
  }
  return { payload: { cells: { label }, pops: [...by].map(([colour, labels], i) => ({ path: `/${i}`, colour, labels })) }, rest: OVERLAY_GREY }
}

/** The tracks that are not selected: how wide their lines are (image pixels), and how far they are darkened. */
export const OTHER_TRACKS_PX = 1
export const OTHER_TRACKS_DIM = 0.5
export function dimSegments(s: SegmentBuffer, by = OTHER_TRACKS_DIM): SegmentBuffer {
  const data = new Float32Array(s.data)
  for (let o = 0; o < data.length; o += SEG_STRIDE) { data[o + 6] *= by; data[o + 7] *= by; data[o + 8] *= by }
  return { ...s, data }
}

// ── Tools and keys ───────────────────────────────────────────────────────────────

export type EditStrip = 'cells' | 'tracks'
export type TrackTool = 'select' | 'link' | 'draw'
/** The strip's keys; its buttons are all but Select, which is on when none is. Break is not a tool, it acts at once. */
export const TRACK_TOOLS: { value: TrackTool | 'break'; name: string; key: string; tip: string }[] = [
  { value: 'select', name: 'Select', key: 'V', tip: 'Click a cell to select its track' },
  { value: 'link', name: 'Link', key: 'L', tip: 'Click the cell the selected track goes on with' },
  { value: 'break', name: 'Break here', key: 'B', tip: 'End the selected track before this frame' },
  { value: 'draw', name: 'Draw cell', key: 'D', tip: 'Drag around a missed cell to add it to the selected track' },
]
/** The strip's rows in the viewer's shortcuts popover. */
export const TRACK_SHORTCUTS: { keys: string; what: string }[] = [
  ...TRACK_TOOLS.map(t => ({ keys: t.key, what: `${t.name}: ${t.tip.toLowerCase()}` })),
  { keys: ', / .', what: 'Previous / next flag' },
  { keys: 'Esc', what: 'Back to Select, then clear the selection' },
]

export type TrackCommand = { do: 'tool'; tool: TrackTool } | { do: 'break' | 'undo' | 'redo' | 'escape' } | { do: 'flag'; by: 1 | -1 }
/** What a key press means while the Tracks strip is on, or null when it isn't its. */
export function trackCommand(e: Pick<KeyboardEvent, 'key' | 'ctrlKey' | 'metaKey' | 'shiftKey' | 'altKey' | 'target'>): TrackCommand | null {
  const history = undoKey(e), k = e.key.toLowerCase()
  if (history) return { do: history }
  if (takesText(e.target as HTMLElement | null) || e.ctrlKey || e.metaKey || e.altKey) return null
  if (k === 'escape') return { do: 'escape' }
  if (k === ',' || k === '.') return { do: 'flag', by: k === '.' ? 1 : -1 }
  const v = TRACK_TOOLS.find(t => t.key.toLowerCase() === k)?.value
  return !v ? null : v === 'break' ? { do: 'break' } : { do: 'tool', tool: v }
}

// ── Wording ──────────────────────────────────────────────────────────────────────

/** The one line on the image. `here`: the selected track has a cell in this frame. `loose`: a cell in no track is on offer. */
export function trackHint(tool: TrackTool, track: number, here: boolean, loose?: number): string {
  if (tool === 'link') return `Click the cell track ${track} should go on with`
  if (tool === 'draw') return track && !here ? `Draw round the cell: it joins track ${track}` : 'Draw round a cell to add it'
  if (!track) return loose ? 'To add this cell to a track, select the track first, then click the cell' : 'Click a cell to select its track'
  return here ? `Track ${track}. Step to the first wrong frame, then L or B` : `Track ${track} has no cell in this frame`
}

/** What to know before track `id` is linked (POST `link-preview`): the mothers it takes away, and the daughters it
 *  lives on beside. '' for nothing. */
export function linkWarning(id: number, { mothers: m, daughters }: { mothers: { joined: number; cut: number }; daughters?: number[] }): string {
  return [m.joined ? `Track ${m.joined} loses a daughter` : '',
          m.cut ? `The end cut off is no daughter of track ${m.cut} any more` : '',
          besideDaughters(id, daughters)].filter(Boolean).join('. ')
}
const besideDaughters = (id: number, ds: number[] = []) => ds.length ? `Track ${id} stays beside its daughter${ds.length > 1 ? 's' : ''} ${ds.join(', ')}` : ''
/** The same before a cell is drawn or added into track `id` (`link-preview` with a frame). `mother`: 0 for none. */
export const familyWarning = (id: number, { daughters, mother }: { daughters: number[]; mother: number }): string =>
  [besideDaughters(id, daughters), mother ? `Track ${mother} stays beside its daughter ${id}` : ''].filter(Boolean).join('. ')

export const framesText = (cells: { t: number }[]): string => !cells.length ? '' :
  `Frames ${cells[0].t} to ${cells[cells.length - 1].t}, ${cells.length} cell${cells.length === 1 ? '' : 's'}`

/** The tracks of `payload` are not the ones on disk any more: the edits name others. */
export const tracksReplaced = (payload: OverlayPayload, by: TrackChanges | undefined): boolean =>
  !!by?.stamp && !!payload.trackStamp && by.stamp !== payload.trackStamp

export const TRACKS_MOVED = 'The tracks have changed. Look at them again first.'

// ── Update measures ──────────────────────────────────────────────────────────────

export const UPDATE_MEASURES_FUN = 'segment.update_measures'
export const UPDATE_TRACKS_FUN = 'tracking.update_tracks'
/** The task *Update measures* starts: with no outline waiting the mask and the cell measures stay as they are. */
export const updateFun = (s: Pick<LabelEditState, 'updateWith'>): string => s.updateWith ?? UPDATE_MEASURES_FUN

/** A track's colour for its number on the image, and for its name in the panel: some of the palette is too dark to read. */
export const trackNumberColour = (hex: string): string => readableOn(hex, MEDIA_BG)
export const trackNameColour = (hex: string): string =>
  readableOn(hex, tokenColour('--cc-surface-2', MEDIA_BG), undefined, tokenColour('--cc-text', WHITE))

/** The jumps of track `id` (`jumpTest`) as an SVG path. `cells` are `trackCells`, whose z is a plane, so lengths come from the payload. */
export function jumpPath(s: ShownTracks, id: number, cells: readonly TrackCell[], jumps: readonly TrackJump[] | undefined): string {
  const rows = s.byTrack.get(id) ?? [], c = s.payload.cells, is = jumpTest(jumps ?? [])
  const d = (v: number[] | undefined, i: number) => (v?.[rows[i]] ?? 0) - (v?.[rows[i - 1]] ?? 0)
  return cells.flatMap((to, i) => i && is(id, to.t, Math.hypot(d(c.x, i), d(c.y, i), d(c.z, i)))
    ? [`M${cells[i - 1].x} ${cells[i - 1].y}L${to.x} ${to.y}`] : []).join('')
}

/** More cells in view than this: only the selected track is numbered. */
export const NUMBERS_MAX = 200
/** The selected track as SVG paths: up to frame `t`, and after it. A dot is a line of no length. */
export function trackPaths(cells: readonly TrackCell[], t: number): { past: string; future: string; pastDots: string; futureDots: string } {
  const past = cells.filter(c => c.t <= t), future = cells.filter(c => c.t > t)
  const path = (cs: readonly TrackCell[]) => cs.length > 1 ? 'M' + cs.map(c => `${c.x} ${c.y}`).join('L') : ''
  const dots = (cs: readonly TrackCell[]) => cs.map(c => `M${c.x} ${c.y}h0`).join('')
  return { past: path(past), future: path([...past.slice(-1), ...future]), pastDots: dots(past), futureDots: dots(future) }
}
