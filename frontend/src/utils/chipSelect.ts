// Pure state helpers for the shared <ChipSelect> component. Kept out of the SFC so the
// selection/reorder logic is unit-testable (repo convention: logic in utils/*.ts, not the .vue).
//
// ChipSelect is the ONE canonical pill/segmented selection control (see components/ChipSelect.vue):
//  - single-select  → modelValue is a `string`
//  - multi-select   → modelValue is a `string[]` in pick order; with `reorderable`, in DISPLAY order —
//                     every chip keeps its place when toggled (`inPlaceOrder`) and drags
// These helpers operate on the multi-select array form; single-select is a trivial assign in the SFC.

import { toggleSelected } from './selection'
import { matchesQuery } from './textQuery'
import { bulkTurnsOn } from './tableSelection'

/** Toggle `value` in an ordered selection array. Adding appends to the end (preserving pick order);
 *  removing drops it in place. Returns a NEW array (never mutates the input).
 *
 *  Delegates to `utils/selection.ts`, which is the ONE implementation — the canvas hosts each had
 *  their own copy of these three lines, and single-select was about to become a sixth that disagreed. */
export const toggleValue = (selected: readonly string[], value: string): string[] =>
  toggleSelected(selected, value)

/** Move the item at `from` to index `to`, shifting the rest. Out-of-range / no-op indices return a
 *  copy unchanged. Returns a NEW array. Used by the drag-to-reorder handler. */
export function moveItem<T>(arr: readonly T[], from: number, to: number): T[] {
  const out = arr.slice()
  if (from < 0 || from >= out.length || to < 0 || to >= out.length || from === to) return out
  const [item] = out.splice(from, 1)
  out.splice(to, 0, item)
  return out
}

/**
 * Merge a remembered order with the current options: every remembered value in its remembered order,
 * plus each option it has not seen, slotted in after its nearest option-order predecessor that is
 * already placed (or at the front when there is none). Remembered values that are not options are
 * kept — a caller that persists the order uses that to give a column back its slot.
 */
export function mergeOrder(defaults: readonly string[], stored: readonly string[]): string[] {
  const out = stored.filter((g, i) => stored.indexOf(g) === i)
  defaults.forEach((g, i) => {
    if (out.includes(g)) return
    let at = 0
    for (let j = i - 1; j >= 0; j--) {
      const p = out.indexOf(defaults[j])
      if (p >= 0) { at = p + 1; break }
    }
    out.splice(at, 0, g)
  })
  return out
}

/** Each slot of `base` that `inSlot` claims takes the next item of `next`, in order; the rest stay. */
export function fillSlots<T>(base: readonly T[], inSlot: (v: T) => boolean, next: readonly T[]): T[] {
  let k = 0
  return base.map(v => inSlot(v) && k < next.length ? next[k++] : v)
}

/**
 * Where every chip of a reorderable multi-select sits — picked or not. Picked chips follow the
 * selection's order; an unpicked chip keeps the place it had (`remembered`), so switching one off
 * and on again does not move it. Options the memory has not seen fall back to option order.
 */
export function inPlaceOrder(
  optionValues: readonly string[], remembered: readonly string[], selected: readonly string[],
): string[] {
  const here = new Set(optionValues)
  const base = mergeOrder(optionValues, remembered).filter(v => here.has(v))
  const picked = selected.filter((v, i) => here.has(v) && selected.indexOf(v) === i)
  const isPicked = new Set(picked)
  return fillSlots(base, v => isPicked.has(v), picked)
}

/** Flip `value` against a full in-place order; the selection comes back in that order. */
export function toggleInPlace(order: readonly string[], selected: readonly string[], value: string): string[] {
  const next = new Set(selected)
  if (next.has(value)) next.delete(value); else next.add(value)
  return order.filter(v => next.has(v))
}

/**
 * What a select-all toggle should do next, and how it should read.
 *
 * `all` when every selectable option is picked, `none` when none is, `some` in between. `none`
 * fills, `all` clears; from `some` the direction is the user's preference (`bulkTurnsOn`,
 * utils/tableSelection) — clear first by default, or complete the selection.
 *
 * Disabled options are excluded from both the tally and the fill: they can't be picked one by one,
 * so a bulk control must not pick them either, and counting them would leave the toggle stuck at
 * `some` with no way to reach `all`.
 */
export function selectAllState(
  options: readonly { value: string; disabled?: boolean }[],
  selected: readonly string[],
  clearFirst: boolean,
): { state: 'all' | 'some' | 'none'; next: string[]; enabled: boolean; fills: boolean } {
  const pickable = options.filter(o => !o.disabled).map(o => o.value)
  const chosen = new Set(selected)
  const n = pickable.filter(v => chosen.has(v)).length
  const state = n === 0 ? 'none' : n === pickable.length ? 'all' : 'some'
  // Filling keeps any already-selected values in their PICK order (ChipSelect's array is ordered),
  // then appends the rest in option order — so completing a selection never reshuffles it. (A
  // reorderable ChipSelect re-sorts `next` into its in-place order, so a chip keeps its slot.)
  const kept = selected.filter(v => pickable.includes(v))
  const fills = bulkTurnsOn(n, pickable.length, clearFirst)
  const next = fills ? [...kept, ...pickable.filter(v => !chosen.has(v))] : []
  return { state, next, enabled: pickable.length > 0, fills }
}

/**
 * Keep a group-order selection in step with the group it orders.
 *
 * Every repeatable group gets a chip row (`ParamRenderer`): the picked chips are the entries that
 * will RUN, in the order they will run in, and the dimmed ones are switched off. The value lives in
 * a sibling key, `<groupKey>Order`, so it has to follow the group as entries are added and removed.
 *
 * It is reconciled against the group's keys BEFORE and AFTER the edit, not against the current keys
 * alone, because those two cases are indistinguishable from the value on its own: a key absent from
 * the selection is either an entry the user just added or one they deliberately switched off, and
 * guessing re-enables a pass somebody turned off the moment they add another. With both sides:
 *
 *   - an entry that disappeared is dropped, wherever it sat;
 *   - an entry that appeared is appended, switched ON, because adding a pass means wanting it;
 *   - every other entry keeps its state and its position.
 *
 * An empty selection is left empty rather than filled — "run nothing" is a state a user can choose,
 * and the caller decides what an unset value means (see `groupOrderKeys` in paramValues).
 */
export function syncGroupOrder(
  prevKeys: readonly string[],
  nextKeys: readonly string[],
  selected: readonly string[],
): string[] {
  const before = new Set(prevKeys)
  const now = new Set(nextKeys)
  const kept = selected.filter(k => now.has(k))
  const added = nextKeys.filter(k => !before.has(k) && !kept.includes(k))
  return [...kept, ...added]
}

/** One line of a hierarchical chip list: an optional `head` (the parent node — a pickable option, or
 *  plain text when the parent itself is not an option), followed inline by its LEAF children. Parents
 *  with children of their own get their own line one `depth` deeper. */
export interface ChipTreeRow<O> { depth: number; head: O | string | null; leaves: O[] }

interface TrieNode<O> { seg: string; opt?: O; kids: TrieNode<O>[] }

/**
 * Lay out options carrying a `path` (segments, root first) as an indented tree, so each chip shows
 * only its own segment instead of repeating every ancestor — a 30-population gating tree reads as
 * ~a dozen short lines instead of a wall of `A/kat-/frag/nucmem/_aggregated_nuc_in_clump` pills.
 *
 * Leaves sit inline after their parent; parents with children start a new, deeper line. Top-level
 * leaves (e.g. segmentations that are only an all-cells root) share the first, head-less line.
 * Order follows first appearance in `options`. Intermediate segments that are not options themselves
 * render as text heads. Options without a `path` are treated as top-level leaves.
 */
export function chipTree<O extends { path?: readonly string[] }>(options: readonly O[]): ChipTreeRow<O>[] {
  const root: TrieNode<O> = { seg: '', kids: [] }
  for (const o of options) {
    const segs = o.path && o.path.length ? o.path : [String((o as { value?: unknown }).value ?? '')]
    let node = root
    for (const s of segs) {
      let next = node.kids.find(k => k.seg === s)
      if (!next) { next = { seg: s, kids: [] }; node.kids.push(next) }
      node = next
    }
    node.opt = o
  }
  const rows: ChipTreeRow<O>[] = []
  const walk = (node: TrieNode<O>, depth: number, head: O | string | null) => {
    const leaves = node.kids.filter(k => k.kids.length === 0 && k.opt).map(k => k.opt!)
    if (head !== null || leaves.length) rows.push({ depth, head, leaves })
    for (const k of node.kids) if (k.kids.length) walk(k, depth + (head === null ? 0 : 1), k.opt ?? k.seg)
  }
  walk(root, 0, null)
  return rows
}

/** Above this many options a pill list collapses (see `visibleChips`). Chosen so a typical channel
 *  list (≤ 8) never collapses, while a gating tree or a measure-column list does. */
export const CHIP_COLLAPSE_ABOVE = 12

/**
 * Which options a LONG pill list shows. Collapsed, it shows only what is picked — the answer to "what
 * is this set to?" — and the rest sits behind a "+N more" toggle; expanded, everything. A non-empty
 * `filter` overrides both and shows every option whose label, value or path contains it (any case),
 * so finding one chip in 40 is typing, not scanning. Order always follows `options`.
 */
export function visibleChips<O extends { value: string; label?: string; path?: readonly string[] }>(
  options: readonly O[], selected: readonly string[], view: { expanded: boolean; filter: string },
): O[] {
  if (view.filter.trim()) return options.filter(o =>
    matchesQuery([o.label ?? '', o.value, ...(o.path ?? [])], view.filter))
  if (view.expanded) return options.slice()
  const sel = new Set(selected)
  return options.filter(o => sel.has(o.value))
}
