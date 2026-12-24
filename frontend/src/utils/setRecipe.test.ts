import { describe, it, expect } from 'vitest'
import { pageCoverage, type StaleByImage, resumeStepOf, ranPagesOf, partialPagesOf, suggestRecipe, resolveSetRecipe, writtenRecipe, WRITTEN_RECIPES, recipeProgress, guideStartView, recipeChoiceRows } from './setRecipe'
import { RECIPES } from '../lib/guides/recipes'

const imgs = (n: number, sizeT: number, sizeC: number) => Array.from({ length: n }, () => ({ sizeT, sizeC }))

describe('suggestRecipe', () => {
  it('suggests the timelapse recipe when most images have a time axis', () => {
    expect(suggestRecipe({ images: [...imgs(2, 40, 3), ...imgs(1, 1, 3)] })?.recipe.id).toBe('intravital-timelapse')
  })
  it('picks tissue recipes by channel count, and nothing in between', () => {
    expect(suggestRecipe({ images: imgs(3, 1, 4) })?.recipe.id).toBe('few-marker-tissue')
    expect(suggestRecipe({ images: imgs(3, 1, 24) })?.recipe.id).toBe('multiplex-tissue')
    expect(suggestRecipe({ images: imgs(3, 1, 8) })).toBeNull()
  })
  it('suggests nothing for an empty set or one with no axis info', () => {
    expect(suggestRecipe({ images: [] })).toBeNull()
    expect(suggestRecipe({ images: [{}] })).toBeNull()
  })
})

describe('resolveSetRecipe', () => {
  it('prefers the set\'s own recipe over the suggestion', () => {
    const r = resolveSetRecipe({ recipe: 'in-vitro-migration', images: imgs(2, 40, 3) })
    expect(r?.recipe.id).toBe('in-vitro-migration')
    expect(r?.source).toBe('set')
  })
  it('falls back to the suggestion for an unknown or wanted id', () => {
    const wanted = RECIPES.find(r => r.wanted)
    for (const id of ['no-such-recipe', wanted?.id]) {
      expect(resolveSetRecipe({ recipe: id, images: imgs(2, 40, 3) })?.source).toBe('suggested')
    }
  })
})

describe('resumeStepOf with nothing run — the recipe\'s first step', () => {
  it('starts every written recipe on a sidebar page', () => {
    for (const r of WRITTEN_RECIPES) expect(resumeStepOf(r, new Set())?.route, r.id).toMatch(/^\//)
  })
  it('skips optional steps', () => {
    const r = writtenRecipe('few-marker-tissue')!
    expect(r.steps[0].optional).toBeFalsy()
    expect(resumeStepOf(r, new Set())?.label.length).toBeGreaterThan(0)
  })
})


describe('resumeStepOf — where Welcome starts a set', () => {
  const r = WRITTEN_RECIPES[0]
  const first = resumeStepOf(r, new Set())!
  it('starts at the first step when nothing has run', () => {
    expect(resumeStepOf(r, new Set())?.route).toBe(first.route)
  })
  it('skips a step whose page already ran on the set (imported images start past Import)', () => {
    const next = resumeStepOf(r, new Set([first.route]))
    expect(next?.route).not.toBe(first.route)
  })
  it('reads the pages from successful runs only', () => {
    const pages = ranPagesOf([{ runLog: [
      { fun: 'importImages.omezarr', at: '2026-11-11T09:00:00' },
      { fun: 'segment.cellpose', status: 'failed', at: '2026-11-11T10:00:00' },
    ] }])
    expect([...pages]).toEqual(['/manage-images'])
  })
})

describe('recipeProgress — the Guides dialog and Welcome read one rule', () => {
  it('numbers the required steps only, and counts them', () => {
    for (const r of WRITTEN_RECIPES) {
      const p = recipeProgress(r, new Set())
      const req = r.steps.filter(s => !s.optional).length
      expect(p.required, r.id).toBe(req)
      expect(p.rows.filter(x => x.n !== null).map(x => x.n), r.id).toEqual(Array.from({ length: req }, (_, i) => i + 1))
      expect(p.rows.filter(x => x.step.optional).every(x => x.n === null), r.id).toBe(true)
    }
  })
  it('ticks a step whose page ran on the set, whether or not its guide was used', () => {
    const r = writtenRecipe('few-marker-tissue')!
    const p = recipeProgress(r, new Set(['/manage-images']))
    expect(p.rows.filter(x => x.ran).every(x => x.route === '/manage-images')).toBe(true)
    expect(p.rows[0].ran).toBe(true)
  })
  it('never makes an optional step the next one', () => {
    for (const r of WRITTEN_RECIPES) {
      const all = new Set<string>()
      for (const row of recipeProgress(r, new Set()).rows) {
        expect(recipeProgress(r, all).next?.step.optional, r.id).toBeFalsy()
        if (row.route) all.add(row.route)
      }
    }
  })
  it('names the same page as resumeStepOf, for every recipe and every prefix of ran pages', () => {
    for (const r of WRITTEN_RECIPES) {
      const ran = new Set<string>()
      for (const row of recipeProgress(r, new Set()).rows) {
        expect(recipeProgress(r, ran).next?.route, r.id).toBe(resumeStepOf(r, ran)?.route)
        if (row.route) ran.add(row.route)
      }
    }
  })
  // Only task pages log a run: Fix metadata, Gate, Build plots and Run a chain never tick. A set that has
  // been segmented must move on to gating, not fall back to the never-ticking metadata step.
  it('moves past steps whose page cannot log a run', () => {
    const r = writtenRecipe('few-marker-tissue')!
    expect(recipeProgress(r, new Set(['/manage-images'])).next?.route).toBe('/metadata')
    expect(recipeProgress(r, new Set(['/manage-images', '/segment'])).next?.route).toBe('/gate')
    expect(recipeProgress(r, new Set(['/manage-images', '/segment', '/spatial'])).next?.route).toBe('/analysis')
  })
  it('starts every written recipe on Import', () => {
    for (const r of WRITTEN_RECIPES) expect(recipeProgress(r, new Set()).next?.route, r.id).toBe('/manage-images')
  })
})

// One movie taken all the way through while the rest of the set is still being segmented: the set is
// in the Segment phase, not at the end of the recipe.
describe('a step part-done across the set is where it picks up', () => {
  const r = writtenRecipe('intravital-timelapse')!
  const log = (...funs: string[]) => funs.map(fun => ({ fun, at: '2026-11-15T12:00:00' }))
  const base = ['importImages.omezarr', 'cleanupImages.driftCorrect']
  const images = [
    { runLog: log(...base, 'segment.cellposeMeasure', 'tracking.bayesian_track_measures', 'behaviour.hmm', 'clustTracks.cluster') },
    ...Array.from({ length: 5 }, () => ({ runLog: log(...base, 'segment.cellposeMeasure') })),
    ...Array.from({ length: 10 }, () => ({ runLog: log(...base) })),
  ]
  it('names the pages run on some images but not all', () => {
    const partial = partialPagesOf(images)
    expect(partial.has('/segment')).toBe(true)
    expect(partial.has('/manage-images')).toBe(false)
  })
  it('continues at Segment, not after the furthest step one image reached', () => {
    expect(resumeStepOf(r, ranPagesOf(images))?.route).toBe('/chain')
    expect(resumeStepOf(r, ranPagesOf(images), partialPagesOf(images))?.route).toBe('/segment')
  })
  it('moves on once every image has run the step', () => {
    const done = images.map(() => ({ runLog: log(...base, 'segment.cellposeMeasure') }))
    expect(partialPagesOf(done).size).toBe(0)
    expect(resumeStepOf(r, ranPagesOf(done), partialPagesOf(done))?.route).not.toBe('/segment')
  })
  it('a failed run leaves its image still to do', () => {
    const failed = [...images.slice(0, 6), { runLog: [...log(...base), { fun: 'segment.cellposeMeasure', status: 'failed', at: '2026-11-15T13:00:00' }] }]
    expect(partialPagesOf(failed).has('/segment')).toBe(true)
  })
})

describe('a stale result is not done', () => {
  const r = writtenRecipe('few-marker-tissue')!
  const seg = 'segment.cellposeMeasure'
  const image = (uid: string) => ({ uid, filepaths: { default: 'x' }, labels: { B: ['a'] }, gatedValueNames: ['B'], runLog: [
    { fun: 'cleanupImages.afCorrect', at: '2026-12-01T10:00:00' }, { fun: seg, at: '2026-12-01T11:00:00' }] })
  const images = [image('a'), image('b')]
  const staleSeg = { run: { fun: seg } }
  it('takes the page back out of the count on that image only', () => {
    expect(pageCoverage(images).get('/segment')).toBe(2)
    expect(pageCoverage(images, { b: [staleSeg] }).get('/segment')).toBe(1)
    expect(pageCoverage(images, { b: [staleSeg] }).get('/gate')).toBe(2)
  })
  it('sends the set back to it, also when it is stale on every image', () => {
    const next = (stale: StaleByImage) => resumeStepOf(r, ranPagesOf(images), partialPagesOf(images, stale))?.route
    expect(next({})).not.toBe('/segment')
    expect(next({ b: [staleSeg] })).toBe('/segment')
    expect(next({ a: [staleSeg], b: [staleSeg] })).toBe('/segment')     // not past the gates made on it
  })
  it('a page never run stays not run, whatever the log says is stale', () => {
    expect(partialPagesOf([{ uid: 'a' }], { a: [staleSeg] }).size).toBe(0)
  })
})

describe('guideStartView — what the Guides dialog opens on', () => {
  const few = { recipe: 'few-marker-tissue', images: imgs(2, 1, 4) }
  it('asks for images first when the project has none', () => {
    expect(guideStartView({ projectImages: 0, set: few, picked: null, changing: false }).kind).toBe('import')
    expect(guideStartView({ projectImages: 0, set: null, picked: null, changing: false }).kind).toBe('import')
  })
  it('walks the set\'s stored recipe', () => {
    const v = guideStartView({ projectImages: 2, set: few, picked: null, changing: false })
    expect(v).toMatchObject({ kind: 'recipe', saved: true })
    expect(v.kind === 'recipe' && v.recipe.id).toBe('few-marker-tissue')
  })
  it('asks, with the suggestion, when the set has no recipe — and saves the answer', () => {
    const v = guideStartView({ projectImages: 2, set: { images: imgs(2, 1, 40) }, picked: null, changing: false })
    expect(v).toMatchObject({ kind: 'choose', saves: true })
    expect(v.kind === 'choose' && v.suggestion?.recipe.id).toBe('multiplex-tissue')
  })
  it('asks again on Change, even with a stored recipe', () => {
    expect(guideStartView({ projectImages: 2, set: few, picked: null, changing: true }).kind).toBe('choose')
  })
  it('with no active set: no suggestion, nothing saved, the selection walked in place', () => {
    expect(guideStartView({ projectImages: 2, set: null, picked: null, changing: false }))
      .toEqual({ kind: 'choose', suggestion: null, saves: false })
    expect(guideStartView({ projectImages: 2, set: null, picked: 'in-vitro-migration', changing: false }))
      .toMatchObject({ kind: 'recipe', saved: false })
  })
})

describe('recipeChoiceRows — the recipe question, Welcome and Guides alike', () => {
  it('lists every written recipe with its recognition line', () => {
    const rows = recipeChoiceRows(null)
    expect(rows.map(r => r.id)).toEqual(WRITTEN_RECIPES.map(r => r.id))
    expect(rows.every(r => r.when.length > 0 && !r.title.includes('suggested'))).toBe(true)
  })
  it('names the suggestion and its reason on its own row only', () => {
    const rows = recipeChoiceRows(suggestRecipe({ images: imgs(2, 1, 40) }))
    expect(rows.filter(r => r.title.includes('suggested')).map(r => r.id)).toEqual(['multiplex-tissue'])
    expect(rows.find(r => r.id === 'multiplex-tissue')!.title).toBe('Multiplex tissue · suggested (40 channels)')
  })
})
