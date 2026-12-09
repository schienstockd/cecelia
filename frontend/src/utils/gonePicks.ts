// A plot's saved pick (its measure, its "Split by" column) that the data no longer has — a re-run
// renamed the column, a task that made it was deleted, the image never had it. The module pages fall
// back silently: they draw another measure, or write the first option over the saved one. A host that
// keeps its plots as a record of a discussion (the Workbench, docs/todo/WORKBENCH_PLAN.md → Decision 9)
// asks the panel to keep the pick and say it is gone instead (`keepMissingPicks` on SummaryPanel).

/**
 * The saved pick, when the loaded columns no longer have it; `null` while the columns are not known
 * for this image yet (`ready` false), when nothing is saved, or when it is there.
 */
export function gonePick(saved: unknown, available: Iterable<string>, ready: boolean): string | null {
  if (!ready || typeof saved !== 'string' || !saved) return null
  for (const a of available) if (a === saved) return null
  return saved
}
