// The track flags in the viewer's Tracks strip, the pure half: where a flag takes the user, and their place in the
// list while edits change it. Requests are `composables/useVwTrackFlags.ts`. docs/todo/TRACK_DIRECT_PLAN.md → T4.
import { issueKey, type FlagCell, type TrackIssue } from '../../lib/trackCorrection'
import { nextIndex, prevIndex } from '../reviewPager'
import type { TrackTool } from './trackEdit'

/** What a flag opens on: its track (0: a cell in none), the cell to act on and the tool
 *  (docs/todo/TRACK_DIRECT_PLAN.md → *Which break gets which repair*). Break acts at once, so a jump only gets its frame. */
export function flagTarget(f: TrackIssue): { track: number; cell: FlagCell; tool: TrackTool } {
  const { op, trackId, trackIds } = f.op, cells = f.cells ?? []
  // a join is made on the first cell of the second track, a split on the first cell after the jump
  // two tracks on one cell: where they come together, which can be long after the first cell
  const cell = (op === 'track.join' || op === 'track.split' ? cells[1] : f.kind === 'duplicate' ? cells[2] ?? cells[0] : cells[0]) ?? { label: 0, t: Math.round(f.atT) }
  return { track: trackId ?? trackIds?.[0] ?? f.trackIds[0] ?? 0, cell, tool: op === 'track.join' ? 'link' : 'select' }
}

const labels = (f: TrackIssue) => (f.cells ?? []).map(c => c.label).join()
/** The same break after an edit: the same cells (one may be redrawn), or still between the same tracks. */
const same = (a: TrackIssue, b: TrackIssue) => a.op.op === b.op.op && (a.kind === 'duplicate') === (b.kind === 'duplicate') &&
  (issueKey(a) === issueKey(b) || (!!labels(a) && labels(a) === labels(b)))

export interface FlagPlace {
  flags: TrackIssue[]
  /** the flag gone to last, also once it is off the list */
  current: TrackIssue | null
  /** where `current` is, or, once it is off the list, the flag that Next goes to */
  at: number
  left: 'fixed' | 'fine' | null
}
export const noPlace = (flags: TrackIssue[] = []): FlagPlace => ({ flags, current: null, at: 0, left: null })

/** The user's place in a new list. */
export function movePlace(p: FlagPlace, flags: TrackIssue[], why: 'fixed' | 'fine' = 'fixed'): FlagPlace {
  const c = p.current
  if (!c) return noPlace(flags)
  const find = (f: TrackIssue) => flags.findIndex(x => same(x, f))
  // an undo brings a fixed one back
  const now = find(c)
  if (now >= 0) return { flags, current: flags[now], at: now, left: null }
  const left = p.left ?? why
  // two cells that changed places take two links: the second is next
  const end = c.op.op === 'track.join' && left === 'fixed' ? c.cells?.[1]?.label : undefined
  const half = end ? flags.findIndex(x => x.op.op === 'track.join' && x.cells?.[1]?.label === end) : -1
  if (half >= 0) return { flags, current: c, at: half, left }
  const after = p.flags.slice(p.left ? p.at : p.at + 1).map(find).find(i => i >= 0)
  const before = p.flags.slice(0, p.at).map(find).filter(i => i >= 0).at(-1)
  return { flags, current: c, at: after ?? (before === undefined ? 0 : before + 1), left }
}

/** Go to the next (1) or previous (-1) flag, round the end. */
export function stepPlace(p: FlagPlace, by: 1 | -1): FlagPlace {
  const n = p.flags.length
  if (!n) return p
  // off the list, `at` is already the next one
  const at = by < 0 ? prevIndex(p.at, n) : nextIndex(p.current && !p.left ? p.at : p.at - 1, n)
  return { ...p, current: p.flags[at], at, left: null }
}

/** What is wrong, in the strip's own words: its track is selected and its frame is on screen. */
function flagWhat(f: TrackIssue): string {
  const { track } = flagTarget(f), other = f.op.trackIds?.[1]
  switch (f.kind) {
    case 'touch': return `Track ${track} touches another cell and may be mixed up with it`
    case 'merged': return `Track ${track} may be two cells in one here`
    case 'gap': return other ? `Track ${track} ends, and track ${other} starts close by` : `Track ${track} ends early`
    case 'jump': return `Track ${track} jumps here`
    case 'short': return `Track ${track} is very short`
    case 'duplicate': {
      const on = f.trackIds.find(id => id !== track)
      return f.op.op === 'track.split' ? `Track ${track} takes over from track ${on}: one cell or two?`
        : `Track ${track} stays on track ${on}: one cell or two?`
    }
    case 'new': return 'This cell is in no track'
    default: return `Track ${track}: ${f.reason}`
  }
}

/** The line on the image while a flag is up. */
export function flagText({ flags, current: f, left }: FlagPlace): string {
  if (!f || (left && !flags.length)) return ''
  if (left) return `${left === 'fine' ? 'Off the list' : 'Fixed'}. Go to the next one.`
  const what = flagWhat(f)
  return f.outlineFixed ? `${what}. The outlines are right` : what
}

/** What to do about a flag that Next has opened: its tool is on and its track selected, so it is shorter than the server's advice. */
export function flagTip(f: TrackIssue): string {
  if (f.kind === 'touch') return 'Click the cell it goes on with. If the cells changed places, link the other track too.' +
    (f.joint?.length ? ` To split their outline, go to frame ${Math.max(...f.joint.map(c => c.t))} and select it (V).` : '')
  if (f.kind === 'merged') return 'If so, press Split outline'
  if (f.kind === 'gap') return 'If it is the same cell, click it to link it'
  if (f.kind === 'jump') return 'If it is another cell from here on, press B'
  if (f.kind === 'duplicate') return f.op.op === 'track.split'
    ? `If one, press B, then link track ${f.trackIds.find(id => id !== f.op.trackId)} to it`
    : 'If it is one cell in pieces, remove this track' + (f.lost ? ` (loses ${f.lost} frame${f.lost === 1 ? '' : 's'})` : '')
  if (f.kind === 'short') return 'Link it to its other part, or remove the track'
  if (f.kind === 'new') return 'Start a track with it, or link a track to it'
  return f.advice ?? ''
}

/** Is this cell the one outline round both cells of a touch or merged flag? */
export const isJointOutline = (f: TrackIssue | null, cell: FlagCell | null | undefined): boolean =>
  !!cell && !!(f?.kind === 'merged' ? f.cells : f?.joint)?.some(c => c.label === cell.label && c.t === cell.t)

/** How many flags *Update measures* would lose, or why that isn't known (yet). */
export type FlagsLost = number | 'checking' | 'failed'
/** The question before *Update measures*. */
export const lostText = (n: FlagsLost): string =>
  n === 'checking' ? 'Checking the track flags…'
  : n === 'failed' ? 'Couldn\'t check the track flags. Any left may be lost.'
  : `${n} track flag${n === 1 ? '' : 's'} will be lost. Check ${n === 1 ? 'it' : 'them'} under Tracks first, or update anyway.`
