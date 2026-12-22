// What a fixture project's Workbench and analysis board hold (spec.ts → FixtureConversation, FixtureBoard),
// made through the app's own routes. INVENTORY-EXEMPT: fixture.mjs's own part, no other caller.

import { copyFileSync, mkdirSync } from 'node:fs'
import { join } from 'node:path'

const must = (r, what) => { if (!r.ok) throw new Error(`${what}: ${r.body.error ?? 'failed'}`); return r.body }

/** The conversation as a Blackboard thread and its rounds, one add each, in order; false when the copy
 *  has it. The answers and pictures come as Claude's, which needs AI on: switched back off after. A
 *  verdict is the person's, or Claude's own proposal (`suggested`). */
export async function addConversation(api, projectUid, setUid, c, figures, projectDir) {
  const { entries } = must(await api(`/api/blackboard?projectUid=${projectUid}`), 'blackboard')
  if (entries.some(e => e.title === c.title)) return false
  const run = 'docshots'   // the scratch folder a session's pictures sit in
  mkdirSync(join(projectDir, 'scratch', run), { recursive: true })
  for (const r of c.rounds) copyFileSync(join(figures, r.figure), join(projectDir, 'scratch', run, r.figure))
  must(await api('/api/profile/settings/patch', { aiEnabled: true }), 'AI on')
  try {
    const id = i => `s${String(i + 1).padStart(2, '0')}`
    const content = `${c.about}\n${c.rounds.map((r, i) => `\n### ${id(i)} · ${r.question}\n${r.answer}\n`).join('')}`
    const entry = must(await api('/api/blackboard/create', { projectUid, title: c.title, content }, true), 'conversation').entryId
    for (const [i, r] of c.rounds.entries()) {
      must(await api('/api/canvas/add', { projectUid, setUid, entry, section: id(i), plots: [{ plot: 'scratch', file: `${run}/${r.figure}`, title: r.title }] }, true), `round ${i + 1}`)
      must(await api('/api/blackboard/section-outcome', { projectUid, entryId: entry, sectionId: id(i), verdict: r.verdict, note: r.note ?? '' }, !!r.suggested), `verdict ${i + 1}`)
      await new Promise(done => setTimeout(done, 1100))   // rounds are ordered by the second they were added
    }
  } finally {
    await api('/api/profile/settings/patch', { aiEnabled: false })
  }
  return true
}

/** The project's analysis board, set to exactly this one tab (stores/analysisLayout.ts's document). */
export async function setBoard(api, projectUid, b) {
  const { boards } = must(await api(`/api/projects/boards?projectUid=${projectUid}`), 'boards')
  const { name, plots, ...layout } = b
  must(await api('/api/projects/boards', { projectUid, version: boards?.version ?? 0, boards: {
    activeId: 1, nextId: 1, tabs: [{ id: 1, name }],
    layouts: { 'tab:1': { ...layout, activeIndex: 0, contents: plots.map(state => ({ kind: 'summary', ref: state.specId, state })) } } } }), 'board')
}
