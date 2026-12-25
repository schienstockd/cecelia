// The sidebar's flow: the active set's recipe as rows, one per page, in recipe order, each with how
// many of the set's images it is done on (docs/todo/FLOW_RAIL_PLAN.md). Pure, so `AppSidebar.vue` only
// renders it. "Done" and "next" are `setRecipe.ts`'s (`pageCoverage`, `recipeProgress`), the rule
// Welcome's Continue and the Guides dialog read too, so the three never disagree.
//
// Folding: a step joins the row before it when it is on the same page (Cleanup: drift, then AF), or
// when it is optional and its page already has a row (intravital's dim-movie fork — flow model, then
// segment by motion — sits under Segment). So the main path shows each page once.
import type { RecipeStep, WrittenRecipe } from '../lib/guides/recipes'
import { NAV_GROUPS, PLACE_ROUTES, navGroupFor, navLabelFor, type NavGroup } from '../lib/navGroups'
import { stepFunction, stepRoute } from './guideMap'
import type { GuideTask } from '../lib/guides/types'
import { funsRun } from './runLog'
import { checkScopeOf, pageFullyChecked, type ImageChecks } from './checkedRuns'
import type { DotTone } from './statusDot'
import { pageCoverage, pageHasCoverage, ranPagesOf, partialPagesOf, recipeProgress, type ProgressImage, type StaleByImage } from './setRecipe'

/** all = done on every image · some = on some · none = on none · optional = an optional row not
 *  started · unknown = the page can't tell (Metadata, the board, Chains): shown without a count. */
export type FlowStatus = 'all' | 'some' | 'none' | 'optional' | 'unknown'

export interface FlowStep {
  step: RecipeStep
  route: string
  fn: GuideTask | null    // the function the step runs (`stepFunction`); null = the page's own default
}

export interface FlowRow {
  route: string
  label: string           // the page's sidebar name — the same word in both tabs
  group: string | null    // its sidebar group heading, for the stage headings
  steps: FlowStep[]       // in recipe order; the row shows the page, the tooltip the first step's reason
  optional: boolean       // every step on it is optional
  done: number | null     // images it is done on; null when the page can't tell
  of: number              // images in the set
  stale: number           // images whose page ran but is out of date (a stale output on it)
  checked: number | null  // images whose every result on its page the user has checked; null = no checks there
  status: FlowStatus
  next: boolean           // the row `recipeProgress` sends the set to
  fn: GuideTask | null    // the function a click opens the page on (`rowFunction`)
}

/** The function a row opens its page on (decision F): of the steps on the row's own page that name a
 *  function, the first not yet run on every image or stale on one, required steps before optional ones; when all are
 *  done, the first. Null when none names one: the page opens on what it last showed. */
export function rowFunction(row: Pick<FlowRow, 'route' | 'steps'>, images: readonly ProgressImage[],
                            stale: StaleByImage = {}): GuideTask | null {
  const own = row.steps.filter(s => s.route === row.route && s.fn)
  if (!own.length) return null
  const runs = images.map(i => {
    const redo = new Set((stale[i.uid ?? ''] ?? []).map(s => s.run.fun))
    return new Set([...funsRun(i.runLog)].filter(f => !redo.has(f)))
  })
  const doneOnAll = (fn: GuideTask) => runs.length > 0 && runs.every(r => r.has(fn.funName))
  const ordered = [...own.filter(s => !s.step.optional), ...own.filter(s => s.step.optional)]
  return (ordered.find(s => !doneOnAll(s.fn!)) ?? own[0]!).fn
}

function statusOf(done: number | null, of: number, optional: boolean): FlowStatus {
  if (done === null) return 'unknown'
  if (done > 0 && done >= of) return 'all'
  if (done > 0) return 'some'
  return optional ? 'optional' : 'none'
}

/** The recipe as rail rows against a set's images. `checks` = each image's checked results, `stale` = its
 *  stale outputs, by uid. */
export function flowRows(recipe: WrittenRecipe, images: readonly ProgressImage[],
                         groups: NavGroup[] = NAV_GROUPS, checks: Record<string, ImageChecks> = {},
                         stale: StaleByImage = {}): FlowRow[] {
  const rows: FlowRow[] = []
  for (const step of recipe.steps) {
    const route = stepRoute(step)
    if (!route) continue
    const fn = stepFunction(step)
    const fs: FlowStep = { step, route, fn }
    const last = rows[rows.length - 1]
    if (last && (last.route === route || (step.optional && rows.some(r => r.route === route)))) {
      last.steps.push(fs)
      continue
    }
    rows.push({ route, label: navLabelFor(groups, route), group: navGroupFor(groups, route), steps: [fs],
                optional: false, done: null, of: images.length, stale: 0, checked: null, status: 'unknown', next: false, fn: null })
  }

  const ran = pageCoverage(images), cover = pageCoverage(images, stale)
  const partial = partialPagesOf(images, stale)
  const next = recipeProgress(recipe, ranPagesOf(images), partial).next?.route ?? null
  let nextSet = false
  for (const r of rows) {
    // a row's count is its own page's: a sub-step on another page (the flow model under Segment) is
    // optional and doesn't move it
    r.optional = r.steps.filter(s => s.route === r.route).every(s => s.step.optional)
    r.done = pageHasCoverage(r.route) ? (cover.get(r.route) ?? 0) : null
    r.stale = (ran.get(r.route) ?? 0) - (cover.get(r.route) ?? 0)
    // run everywhere but stale everywhere is 0/N and still part-done: there is something to redo
    r.status = r.done !== null && partial.has(r.route) ? 'some' : statusOf(r.done, r.of, r.optional)
    const scope = checkScopeOf(r.route)
    if (scope) r.checked = images.filter(i => pageFullyChecked(checks[i.uid ?? ''], scope)).length
    if (!nextSet && r.route === next) { r.next = true; nextSet = true }
    r.fn = rowFunction(r, images, stale)
  }
  return rows
}

/** The n/N readout: only while the row is part-done or not started. A row done on every image says
 *  so with its green dot alone (a column of "16/16" was noise); an optional row not started, and a
 *  page that can't tell, show nothing. */
export function flowCount(row: FlowRow): string {
  if (row.done === null || row.of === 0) return ''
  if (row.status === 'optional' || row.status === 'all') return ''
  return `${row.done}/${row.of}`
}

/** The row's `.cc-dot` tone: every image = ok, some = warn, none or optional = idle; null = no dot
 *  (the page can't tell). The count and the word "optional" are the second cue, never colour alone. */
export const FLOW_TONE: Record<FlowStatus, DotTone | null> = {
  all: 'ok', some: 'warn', none: 'idle', optional: 'idle', unknown: null,
}

/** Done AND checked on every image: the row's dot becomes a tick. */
export const rowChecked = (row: FlowRow): boolean => row.status === 'all' && row.checked === row.of

/** How far the checking is, for the tooltip: only while it is part-way. */
export const checkedTip = (row: FlowRow): string =>
  row.checked && row.checked < row.of ? `Checked on ${row.checked} of ${row.of}` : ''

/** Why a row that ran is not done, for the tooltip. */
export const staleTip = (row: FlowRow): string =>
  row.stale ? `Out of date on ${row.stale} of ${row.of}` : ''

/** The rail without its places (`PLACE_ROUTES`: the board, Chains, …), which the sidebar shows as icons:
 *  `steps` are the rail's rows; `nextPlace` is the place the set goes to next, when the next step is
 *  one (most recipes end on the board), so its icon carries the mark instead of a row. */
export function splitPlaces(rows: FlowRow[]): { steps: FlowRow[]; nextPlace: string | null } {
  const isPlace = (r: FlowRow) => PLACE_ROUTES.includes(r.route)
  return { steps: rows.filter(r => !isPlace(r)), nextPlace: rows.find(r => r.next && isPlace(r))?.route ?? null }
}
