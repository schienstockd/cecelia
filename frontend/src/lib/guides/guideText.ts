// The guides and recipes as plain text, for a reader that cannot click: Claude through the MCP
// (`get_guide` in mcp/cecelia_mcp/server.py). Same source as the in-app bubbles, so the text an agent
// is handed is the text a user is shown — nothing written twice to drift apart.
//
// What is dropped is only what needs a screen: anchors, placements, reveals and the `when` predicates.
// What is added is the function a task guide runs (its `awaitTask.fun`), because "pick it from the
// dropdown" names a label, and a REPL caller needs the fun_name.
//
// The Call for Datasets asks ride along (`dataset-call`): what Cecelia could build, or check, once a
// real dataset lands, each with its prefilled issue link, so Claude can match the user's data to an ask; and one
// `request` entry, the feature-request form, for everything else (the URL stays in links.ts).
//
// The rendered catalogue is committed as mcp/cecelia_mcp/guides.json and checked by guideText.test.ts
// (a file snapshot): edit a guide, re-run `npx vitest run -u src/lib/guides/guideText.test.ts`.

import { GUIDES, guideById, RECIPES, isWanted, isGuideStep } from './index'
import type { GuideDef, WrittenRecipe } from './index'
import { CALL_FOR_DATASETS, datasetAskUrl } from '../callForDatasets'
import { FEATURE_REQUEST_URL } from '../links'
import type { CapabilityAsk } from '../callForDatasets'
import { guideStepsFor, type GuideCtx } from './types'

// The reader is Claude, so AI is on: a step with an AI-on and an AI-off wording (`aiVariants`) is
// written once, in its AI-on wording. Machine-wide steps stay in — the MCP text is not per profile.
const MCP_READER = { aiEnabled: true, canManageMachine: true } as GuideCtx

export interface GuideTextEntry {
  id: string
  kind: 'guide' | 'recipe' | 'dataset-call' | 'request' | 'plots'
  title: string
  summary: string
  text: string
}

/** The task functions a guide runs (its steps' `awaitTask.fun`). */
export const funsOf = (g: GuideDef): string[] =>
  [...new Set(g.steps.flatMap(s => (s.awaitTask?.fun ? [s.awaitTask.fun] : [])))]

export function guideText(g: GuideDef): string {
  const lines = [`# ${g.title}`, '', g.summary, '']
  if (g.prereqs.length) lines.push(`Needs: ${g.prereqs.map(p => p.label).join('; ')}.`)
  const funs = funsOf(g)
  if (funs.length) lines.push(`Runs: ${funs.map(f => `\`${f}\``).join(', ')}.`)
  lines.push('')
  guideStepsFor(g.steps, MCP_READER).forEach((s, i) => {
    lines.push(`${i + 1}. ${s.title ? `**${s.title}** — ` : ''}${s.text}`)
    for (const b of s.bullets ?? []) lines.push(`   - ${b}`)
  })
  return lines.join('\n')
}

export function recipeText(r: WrittenRecipe): string {
  const lines = [`# Recipe: ${r.title}`, '', `When this is you: ${r.whenThisIsYou}`, '', '## Steps', '']
  r.steps.forEach((s, i) => {
    const opt = s.optional ? ' — optional' : ''
    if (isGuideStep(s)) {
      const g = guideById(s.guide)
      lines.push(`${i + 1}. ${g?.title ?? s.guide} (guide \`${s.guide}\`)${opt}: ${s.why}`)
    } else {
      lines.push(`${i + 1}. ${s.label} (page \`${s.page}\`, no guide)${opt}: ${s.why}`)
    }
    // What Claude adds here, and through which way in — so a paired session knows what it may do at
    // the step the user is on (WORKFLOW_RECIPES_PLAN D11).
    if (s.assist) lines.push(`   - Claude (${s.assist.where === 'kiwi' ? 'Kiwi or terminal' : 'terminal'}): ${s.assist.text}`)
  })
  const seen = new Set<string>()
  for (const s of r.steps) {
    if (!isGuideStep(s) || seen.has(s.guide)) continue
    seen.add(s.guide)
    const g = guideById(s.guide)
    if (g) lines.push('', '---', '', guideText(g))
  }
  return lines.join('\n')
}

export function datasetCallText(a: CapabilityAsk): string {
  return [`# Call for datasets: ${a.title}`, '', a.oneLiner, '', a.blurb, '',
          `The data that would let us ${a.kind === 'test' ? 'test' : 'build'} it: ${a.sceneryHint}`, '',
          `Ask for it (prefilled GitHub issue): ${datasetAskUrl(a)}`].join('\n')
}

export function guideCatalogue(): GuideTextEntry[] {
  const recipes: GuideTextEntry[] = RECIPES.filter(r => !isWanted(r)).map(r => {
    const w = r as WrittenRecipe
    return { id: w.id, kind: 'recipe', title: w.title, summary: w.whenThisIsYou, text: recipeText(w) }
  })
  const guides: GuideTextEntry[] = GUIDES.map(g => ({
    id: g.id, kind: 'guide', title: g.title, summary: g.summary, text: guideText(g),
  }))
  const calls: GuideTextEntry[] = CALL_FOR_DATASETS.map(a => ({
    id: a.id, kind: 'dataset-call', title: a.title, summary: a.oneLiner, text: datasetCallText(a),
  }))
  const request: GuideTextEntry = {
    id: 'request-a-feature', kind: 'request', title: 'Ask for something Cecelia does not do',
    summary: 'The feature-request form, for a need no guide, task or dataset call covers',
    text: ['# Ask for something Cecelia does not do', '',
           'Check the guides, the task catalogue and the dataset calls first. If none covers it, the user ' +
           'can open a feature request — say what they image and what they want out of it, and leave ' +
           'project names, ids and paths out: the repository is public.', '',
           `Feature request (GitHub): ${FEATURE_REQUEST_URL}`].join('\n'),
  }
  return [...recipes, ...guides, ...calls, request]
}
