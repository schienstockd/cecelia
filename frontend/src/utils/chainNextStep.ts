// What a chain step can be, as lists: the palette's pages, and the "next step" list a drag from a step's
// output opens.
import type { TaskDef } from '../tasks/types'
import type { SearchGroup } from './searchSelect'
import { taskPageLabel } from './kiwiTurn'
import { groupTaskDefs, offeredTaskDefs, sortTaskDefs, type TaskGroup } from './taskGroups'
import { acceptingParams, consumerField, type TaskOutput } from './taskOutput'

export interface StepPage { name: string; sections: TaskGroup[] }

/** One heading per PAGE, named and ordered as the sidebar names and orders it (two categories can share
 *  a page: import + export both run on Manage images), with the sub-headings of the page's Function
 *  picker, or one untitled section where headings wouldn't help. Tasks that no longer run are left out. */
export function stepPages(defs: TaskDef[]): StepPage[] {
  const byPage = new Map<string, { order: number; defs: TaskDef[] }>()
  for (const def of offeredTaskDefs(defs)) {
    const { label, order } = taskPageLabel(def.category || def.fun_name.split('.')[0])
    const entry = byPage.get(label) ?? { order, defs: [] }
    entry.defs.push(def)
    byPage.set(label, entry)
  }
  return [...byPage.entries()]
    .sort(([a, x], [b, y]) => x.order - y.order || a.localeCompare(b))
    .map(([name, { defs }]) => ({ name, sections: groupTaskDefs(defs) ?? [{ title: '', defs: sortTaskDefs(defs) }] }))
}

/** The steps to offer after one that hands on `out`: those with an input for it first, then every other
 *  by page. It ranks and never hides: an edge can also carry order alone. */
export function nextStepGroups(defs: TaskDef[], out: TaskOutput | null): SearchGroup[] {
  const field = out && consumerField(out.namespace)
  const uses = (d: TaskDef) => !!field && acceptingParams(d, field).length > 0
  const pages = stepPages(defs).map(p => ({ title: p.name, defs: p.sections.flatMap(s => s.defs) }))
  const groups = [
    { title: `Uses ${out?.name}`, defs: pages.flatMap(p => p.defs).filter(uses) },
    ...pages.map(p => ({ title: p.title, defs: p.defs.filter(d => !uses(d)) })),
  ]
  return groups.filter(g => g.defs.length)
    .map(g => ({ title: g.title, options: g.defs.map(d => ({ value: d.fun_name, label: d.label })) }))
}
