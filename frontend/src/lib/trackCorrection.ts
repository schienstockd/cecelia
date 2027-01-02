/**
 * The track flags (`GET /api/tracking/issues`): their shape, wording and limits, and the viewer's picked cells as
 * tracks. Pure, so it is unit-tested.
 */

/** One op, in the vocabulary `tracking.correct` accepts verbatim. */
export interface TrackOp {
  op: 'points.remove' | 'points.add' | 'track.remove' | 'track.join' | 'track.split' | 'track.swap'
  labels?: number[]
  trackIds?: number[]
  trackId?: number
  atT?: number
}

/** A cell of a flag: its id and frame. */
export interface FlagCell { label: number; t: number }

/** A candidate from the detector. `op` is submittable as-is — nothing translates it. */
export interface TrackIssue {
  kind: 'gap' | 'touch' | 'merged' | 'jump' | 'short' | 'duplicate' | 'new'
  op: TrackOp
  trackIds: number[]
  atT: number
  centroid: number[]
  severity: number
  /** terse: WHAT is wrong (the row) */
  reason: string
  /** one sentence: what to DO about it (the row's tooltip) */
  advice?: string
  /** of a removal: the frames that go with it, which the other track doesn't have */
  lost?: number
  /** the cells it asks about, as the server knows them: what `flag-fine` takes. Empty = can't be answered. */
  key?: string
  /** those cells: of a join the first track's last and the second's first, of a split the two beside the step */
  cells?: FlagCell[]
  /** touching cells whose outline is put right in every shared frame; the tracks are still apart */
  outlineFixed?: boolean
  /** of a touch: the cells whose outline is still round both, one a shared frame */
  joint?: FlagCell[]
}

export interface IssuesResponse {
  valueName: string
  tracked: boolean
  nTracks?: number
  stepScale?: number
  timeStep?: number
  total?: number
  counts?: Record<string, number>
  /** the thresholds the server ACTUALLY used — the panel seeds its knobs from these (see P4e) */
  thresholds?: TrackThresholds
  issues: TrackIssue[]
  /** flags called fine: off the list, kept to be flagged again */
  fine?: TrackIssue[]
  /** with `pending=1`: the edit log's number and the stored tracks (`trackStamp`) this was scanned on */
  seq?: number
  stamp?: string
  /** … and how many flags no scan finds again once *Update measures* has run */
  unfinished?: number
  paths: Record<string, { t: number[]; x: number[]; y: number[]; label: number[] }>
}

/**
 * A stable identity for a candidate, so "I already dealt with this one" survives a refetch.
 *
 * Keyed on the OP, not the reason text or the severity: a new scan re-ranks.
 */
export function issueKey(i: TrackIssue): string {
  const o = i.op
  // a cell tracked twice gets the edit of a jump or a short track, for another reason
  const parts = [...(i.kind === 'duplicate' ? [i.kind] : []), o.op, (o.trackIds ?? []).join('+'), o.trackId ?? '', o.atT ?? '',
                 (o.labels ?? []).join('+')]
  return parts.join('|')
}

/** Human label for the detector signatures. Short — it sits in a table cell. */
export const KIND_LABEL: Record<string, string> = {
  gap:       'Gap',
  touch:     'Touching',
  merged:    'Two in one',
  jump:      'Jump',
  short:     'Too short',
  duplicate: 'Tracked twice',
  new:       'New cell',
}

// ── Detector thresholds (CORRECTION_PLAN.md → P4e) ────────────────────────────

/**
 * The knobs `GET /api/tracking/issues` accepts. All optional: an absent value means "the server's
 * default", and the server reports back what it used, so the DEFAULTS ARE NEVER DUPLICATED HERE — the
 * numbers live on the Julia constants where they were measured.
 */
export interface TrackThresholds {
  gapFrames?: number
  gapSteps?: number
  touchFrames?: number
  twiceFrames?: number
  mergedSize?: number
  jumpFactor?: number
  jumpQuantile?: number
  minLen?: number
}

export const THRESHOLD_FIELDS: { key: keyof TrackThresholds; label: string; tip: string; step: number }[] = [
  { key: 'gapFrames',    label: 'gap frames',  step: 1,
    tip: 'Flag a break to link: how many frames may be missing between two tracks' },
  { key: 'gapSteps',     label: 'gap steps',   step: 0.5,
    tip: "Flag a break to link: how far apart the ends may be, × this image's median step" },
  { key: 'touchFrames',  label: 'touch frames', step: 1,
    tip: 'Flag a break to link: how long two touching cells may be one object; 0 turns it off' },
  { key: 'twiceFrames',  label: 'twice frames', step: 1,
    tip: 'Flag one cell tracked twice: frames two tracks stay within a cell width; 0 = off' },
  { key: 'mergedSize',   label: 'size ×',      step: 0.5,
    tip: 'Flag two cells in one: this many × its usual size as a neighbour disappears; 0 = off' },
  { key: 'jumpFactor',   label: 'jump ×',      step: 0.5,
    tip: "Flag a jump to break at: a step this many × the track's OWN median step" },
  { key: 'jumpQuantile', label: 'jump top',    step: 0.005,
    tip: 'Flag a jump to break at: …and in this top quantile of every step in the image' },
  { key: 'minLen',       label: 'min frames',  step: 1,
    tip: 'Flag tracks shorter than this many timepoints' },
]

/** Only what the user actually changed — so an untouched panel takes the server's own defaults. */
export function thresholdQuery(t: TrackThresholds, defaults: TrackThresholds): string {
  return THRESHOLD_FIELDS
    .filter(f => t[f.key] !== undefined && t[f.key] !== defaults[f.key])
    .map(f => `&${f.key}=${t[f.key]}`)
    .join('')
}

/** Have the knobs been moved off the server's defaults? Drives whether Reset is offered. */
export function thresholdsChanged(t: TrackThresholds, defaults: TrackThresholds): boolean {
  return thresholdQuery(t, defaults).length > 0
}

// ── The legacy bridge (CORRECTION_PLAN.md → P4d, the other half) ───────────────

/** `GET /api/tracking/selection` — what is drawn in viewer, resolved to tracks. */
export interface TrackSelection {
  valueName: string
  labels: number[]
  tracks: { track: number; nCells: number }[]
  nLabels: number
  nUntracked: number
}

/**
 * The selection in words: what was drawn, and what it resolved to.
 *
 * Says the UNTRACKED count separately because it is the actionable half for `points.add` and the
 * confusing half otherwise — "8 cells, 2 tracks" hides that three of those cells belong to no track.
 */
export function selectionSummary(sel: TrackSelection | null): string {
  if (!sel || !sel.nLabels) return ''
  const bits = [`${sel.nLabels} cell${sel.nLabels === 1 ? '' : 's'}`]
  if (sel.tracks.length) bits.push(`${sel.tracks.length} track${sel.tracks.length === 1 ? '' : 's'}`)
  if (sel.nUntracked) bits.push(`${sel.nUntracked} untracked`)
  return bits.join(' · ')
}

/**
 * The tracks a viewer selection touches, most-represented first.
 *
 * The tracks with the most cells inside the drawn region are the ones the user meant.
 */
export const selectedTracks = (sel: TrackSelection | null): number[] =>
  (sel?.tracks ?? []).map(t => t.track)
