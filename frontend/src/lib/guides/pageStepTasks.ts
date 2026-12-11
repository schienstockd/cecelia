// The function behind each recipe PAGE step (`recipes.ts` → `RecipePageStep`), keyed by the step's
// `label` — the task as its page names it, i.e. the spec's `label`. A guide step gets its function from
// the guide (`GuideDef.task`); a page step has no guide, and `recipes.ts` may not name a function, so
// this is where its function lives: in this directory, where the Julia ratchet
// (`app/test/suite/guides_and_flow.jl` → "guide catalogue names real tasks") pairs each `funName`
// with its `taskKey` against the task registry. `utils/guideMap.test.ts` fails when a page step has no
// entry here, or its label is not the spec's.
export const PAGE_STEP_TASKS: Record<string, { funName: string; taskKey: string }> = {
  'Detect aggregates':             { funName: 'spatialAnalysis.detectAggregates', taskKey: 'detectAggregates' },
  'Cell contacts (meshes)':        { funName: 'spatialAnalysis.contactsMeshes', taskKey: 'contactsMeshes' },
  'Branching (skeleton) analysis': { funName: 'segment.branching', taskKey: 'branching' },
}
