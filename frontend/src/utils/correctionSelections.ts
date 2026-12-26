// Pure logic for the correction cockpit's selection displays. Extracted so the summary line +
// chip-strip options are unit-testable without mounting the .vue (the frontend test convention:
// no jsdom, pure utils only — frontend/CLAUDE.md).
//
// The cockpit's two modes read two independent selections: Review the viewer's `/Pick selection` (cells),
// Tracks its own client-side track-id set (`cockpit.selectedTracks`).

import type { ChipOption } from '../components/ChipSelect.vue'

export type CockpitMode = 'tracks' | 'review'

/** One-line footer summary for the picked LABELS. `t` may be null when the viewer hasn't
 *  published a viewState yet (say so rather than lie about "no picks"). */
export function labelSelectionSummary(ids: readonly number[], t: number | null): string {
  if (t === null) return 'Viewer not ready'
  const n = ids.length
  if (!n) return `No label picked (frame ${t})`
  if (n === 1) return `Label ${ids[0]} @ frame ${t}`
  if (n <= 4) return `Labels ${ids.join(', ')} @ frame ${t}`
  return `${n} labels picked @ frame ${t}`
}

/** One-line footer summary for the picked TRACKS. `splitFrame` is the frame a Split (one
 *  track) or Swap (two) would act from; null when none has been armed. */
export function trackSelectionSummary(ids: readonly string[], splitFrame: number | null): string {
  if (!ids.length) return 'No track selected'
  if (ids.length === 1) {
    return splitFrame !== null
      ? `Track ${ids[0]} @ frame ${splitFrame}`
      : `Track ${ids[0]}`
  }
  if (ids.length === 2)
    return `Tracks ${ids.join(' + ')}${splitFrame !== null ? ` @ frame ${splitFrame}` : ''}`
  return `${ids.length} tracks selected`
}

/** Build the ChipSelect options for a picked-label strip. Chip label is the id; clicking removes.
 *  `focused` (Review's cursor) gets a subtle accent so the user can see which chip is "current". */
export function labelChipOptions(ids: readonly number[], focused: number | null = null): ChipOption[] {
  return ids.map(id => ({
    value: String(id),
    label: String(id),
    tip: focused === id ? `Label ${id} · focused — click to drop from pick`
                         : `Label ${id} · click to drop from pick`,
    accent: focused === id ? 'var(--cc-accent)' : undefined,
  }))
}

/** Build the ChipSelect options for a picked-track strip. No accent — the cockpit currently has
 *  no "focused track" signal to feed one (Review's cursor is a labels-only concept). Add a
 *  parameter here when a real signal shows up, not before. */
export function trackChipOptions(ids: readonly string[]): ChipOption[] {
  return ids.map(id => ({
    value: id,
    label: id,
    tip: `Track ${id} · click to drop from pick`,
  }))
}

/** Parse the ChipSelect's `string[]` model back to a number list for the labels case. Anything
 *  the strip can emit that isn't a positive integer id is dropped silently — the source list is
 *  already validated, so this is a defensive parse rather than a filter. */
export function parseLabelChipValues(vals: readonly string[]): number[] {
  const out: number[] = []
  for (const v of vals) {
    const n = Math.floor(Number(v))
    if (Number.isFinite(n) && n >= 1) out.push(n)
  }
  return out
}

/** The image the Track page's "Correct tracks" opens in the viewer: the one selected, and only when the
 *  viewer shows nothing yet — the cockpit can't do anything without an image there. */
export function cockpitImage(selectedUids: readonly string[], openImageUid: string | null): string | null {
  return !openImageUid && selectedUids.length === 1 ? selectedUids[0] : null
}

/** The image the Segment page's "Correct labels" edits: the one selected, else the one in the viewer. */
export function editImage(selectedUids: readonly string[], openImageUid: string | null): string | null {
  return selectedUids.length === 1 ? selectedUids[0] : selectedUids.length ? null : openImageUid
}
