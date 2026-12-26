/**
 * Pure logic for `components/SearchSelect.vue` — a single-pick dropdown with a filter box, for lists
 * too long to scroll (a multiplex panel's 40+ channels on a gate axis). Matching is by label or value
 * through `textQuery.matchesQuery`, the one list-search rule (every word must appear). Groups keep their
 * order and their options' order: in a grouped list a re-ranked result reads as a shuffled one.
 */
import { matchesQuery } from './textQuery'
import { fmtCount } from '../plots/plot'

/** `hint`: a tooltip on the option — the raw stored name behind a worded label.
 *  A TREE list (populations, `popPickGroups`) adds per option: `depth` (indent; a group's options in
 *  pre-order, so an option's children follow it one deeper — they fold under it), `swatch` (a colour dot),
 *  `count` (dim, right-aligned) and `path` (the ancestors, shown under a match while searching, when the
 *  indent is gone — two `s2`s under different parents tell apart). */
export interface SearchOption {
  value: string; label?: string; hint?: string
  depth?: number; swatch?: string; count?: string; path?: string
}
export interface SearchGroup { title?: string; options: readonly SearchOption[] }

export const optionLabel = (o: SearchOption): string => o.label ?? o.value

/** Whether option `i` of a tree list has children: the next option sits deeper. */
export const hasChildren = (options: readonly SearchOption[], i: number): boolean =>
  (options[i + 1]?.depth ?? 0) > (options[i]?.depth ?? 0)

/** The groups with the descendants of every `folded` option (by value) left out. */
export function foldGroups(groups: readonly SearchGroup[], folded: ReadonlySet<string>): SearchGroup[] {
  if (!folded.size) return groups as SearchGroup[]
  return groups.map(g => {
    const options: SearchOption[] = []
    let under = Infinity                       // the depth of the fold we are inside; Infinity = none
    for (const o of g.options) {
      const d = o.depth ?? 0
      if (d > under) continue
      under = folded.has(o.value) ? d : Infinity
      options.push(o)
    }
    return { title: g.title, options }
  })
}

/** One population as a tree picker lists it: `depth` 0 for a top-level one, pre-order. */
export interface PopPickRow { path: string; name: string; colour?: string; depth: number }

type TreeRow = { path: string; depth: number; popType?: string }
// where a row sits in the tree: the first `depth + 1` segments of its path (a `P/_tracked` row sits at P)
const treePlace = (r: TreeRow) => r.path.split('/').filter(Boolean).slice(0, r.depth + 1)
const treeKey = (r: TreeRow, segs: readonly string[]) => `${r.popType ?? ''}|${segs.join('/')}`

/** How deep to indent each row of a population list: under the ancestors the list HAS. A caller may leave
 *  a population out (untracked, another run's), and its children would otherwise read, and fold, as the
 *  previous branch's. Rows of different `popType`s are separate trees. */
export function listedDepth(rows: readonly TreeRow[]): (r: TreeRow) => number {
  const listed = new Set(rows.map(r => treeKey(r, treePlace(r))))
  return r => {
    const segs = treePlace(r)
    return segs.slice(0, -1).filter((_, i) => listed.has(treeKey(r, segs.slice(0, i + 1)))).length
  }
}

/** A population picker's one group: `root` (the "all cells" option, if any) first, then the populations
 *  as a tree — each with its colour, its count (`count`, when known) and, for search, its ancestors (the
 *  first `depth` segments of its path, by name: a track plot's `P/_tracked` row sits at P's depth, so it
 *  has none of its own). The option's value is `value(row)` (default: its path). One builder for every
 *  population dropdown: the gating plot's population, the overlay picker, the pairs panel and the
 *  manager's parent pickers. */
export function popPickGroups<R extends PopPickRow>(rows: readonly R[], opts: {
  root?: SearchOption | null; count?: (path: string) => number | null | undefined
  value?: (row: R) => string
} = {}): SearchGroup[] {
  const nameAt = new Map(rows.map(r => [treePlace(r).join('/'), r.name]))
  const above = (r: R) => treePlace(r).slice(0, -1).map((s, i, segs) => nameAt.get(segs.slice(0, i + 1).join('/')) ?? s)
  const depthOf = listedDepth(rows)
  const rootN = opts.root && opts.root.count === undefined ? opts.count?.('root') : null
  const options: SearchOption[] = opts.root ? [{ ...opts.root, depth: 0, ...(rootN != null ? { count: fmtCount(rootN) } : {}) }] : []
  for (const r of rows) {
    const n = opts.count?.(r.path)
    const up = above(r)
    const o: SearchOption = { value: opts.value?.(r) ?? r.path, label: r.name, hint: r.path, depth: depthOf(r) }
    if (r.colour) o.swatch = r.colour
    if (n != null) o.count = fmtCount(n)
    if (up.length) o.path = up.join(' / ')
    options.push(o)
  }
  return [{ options }]
}

/** The groups narrowed to the options matching `query`; a group left empty is dropped. */
export function filterGroups(groups: readonly SearchGroup[], query: string): SearchGroup[] {
  const out: SearchGroup[] = []
  for (const g of groups) {
    const options = g.options.filter(o => matchesQuery([optionLabel(o), o.value], query))
    if (options.length) out.push({ title: g.title, options })
  }
  return out
}

/** Every option of `groups` in display order — what the arrow keys walk. */
export function flatOptions(groups: readonly SearchGroup[]): SearchOption[] {
  return groups.flatMap(g => g.options)
}

/** The label shown on the closed control for `value` ('' when it is not among the options). */
export function labelFor(groups: readonly SearchGroup[], value: string): string {
  for (const g of groups) for (const o of g.options) if (o.value === value) return optionLabel(o)
  return ''
}

/** Measure groups (`measureGroups`' `{ title, cols }`) as SearchSelect groups, labelled by `label`;
 *  `leading` options (e.g. `density` on a colour picker) come first, untitled; `hint` (optional) gives an
 *  option its tooltip ('' = none). */
export function measurePickGroups(
  groups: readonly { title: string; cols: readonly string[] }[], label: (col: string) => string,
  leading: readonly SearchOption[] = [], hint?: (col: string) => string,
): SearchGroup[] {
  const out: SearchGroup[] = leading.length ? [{ options: leading }] : []
  const option = (c: string): SearchOption => {
    const h = hint?.(c)
    return h ? { value: c, label: label(c), hint: h } : { value: c, label: label(c) }
  }
  for (const grp of groups) out.push({ title: grp.title, options: grp.cols.map(option) })
  return out
}
