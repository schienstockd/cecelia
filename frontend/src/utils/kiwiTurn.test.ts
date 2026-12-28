import { describe, it, expect } from 'vitest'
import { appendPrompt, taskPageLabel, refKey, refLabel, chipState, pointTarget, draftAdd, draftRemove, parseDraft, upsertTurn,
         turnMeta, searchRefs, viewerRefFor, kindLabel, claimText, plainError, attachmentRows, claimRows,
         TASK_PAGES, taskLanding, taskHome, taskPageScope, taskImageFocus, mentionTargets, turnHeading, type KiwiTurn } from './kiwiTurn'

// The built-in task specs, read raw (Vite glob — this tsconfig has no node types for `fs`).
const TASK_SPECS = import.meta.glob('../../../app/src/tasks/**/*.json',
                                    { import: 'default', eager: true }) as
  Record<string, { fun_name?: string; task?: string } | undefined>
// Page sources + the route table, raw — to check TASK_PAGES scopes against the SFCs (as guides.test.ts does)
const SFC = import.meta.glob('/src/**/*.vue', { query: '?raw', import: 'default', eager: true }) as Record<string, string>
const MAIN_TS = Object.values(import.meta.glob('/src/main.ts', { query: '?raw', import: 'default', eager: true }) as Record<string, string>)[0]
import { KIWI_REF_KINDS, type KiwiRef } from './kiwiRef'
import { linkTaskMentions } from './taskDiscovery'

const img: KiwiRef = { kind: 'image', imageUid: 'KDIeEm' }
const ok = (check: 'exists' | 'live' | 'format' = 'exists') => ({ ok: true, check, label: 'L', error: '' }) as const

describe('refKey', () => {
  it('ignores key order', () => {
    expect(refKey({ kind: 'image', imageUid: 'a' })).toBe(refKey({ imageUid: 'a', kind: 'image' } as KiwiRef))
    expect(refKey({ kind: 'image', imageUid: 'a' })).not.toBe(refKey({ kind: 'image', imageUid: 'b' }))
  })
})

describe('refLabel + pointTarget cover every kind', () => {
  const samples: Record<string, KiwiRef> = {
    project: { kind: 'project' }, set: { kind: 'set', setUid: 's' }, image: img,
    population: { kind: 'population', imageUid: 'i', valueName: 'B', popPath: '/Directed' },
    cells: { kind: 'cells', imageUid: 'i', valueName: 'B', labelIds: [1, 2, 3, 4, 5] },
    tracks: { kind: 'tracks', imageUid: 'i', valueName: 'B', trackIds: [12] },
    viewer: { kind: 'viewer', imageUid: 'i', t: 3, z: 7 }, plot: { kind: 'plot', plotId: 'p' },
    tile: { kind: 'tile', imageUid: 'i', valueName: 'B', cellId: 'A1' }, capture: { kind: 'capture', captureId: 'c' },
    task: { kind: 'task', funName: 'segment.cellpose' }, ui: { kind: 'ui', anchor: 'nav:/gate' },
    blackboard: { kind: 'blackboard', entryId: 'e', version: 2 },
    proposedPlot: { kind: 'proposedPlot', plot: 'track_measures', measure: 'live.track.speed', pops: ['B/qc/_tracked'] },
  }
  it('has a sample per schema kind', () => expect(Object.keys(samples).sort()).toEqual([...KIWI_REF_KINDS].sort()))
  it.each(Object.values(samples))('%o → a label and a target', (r) => {
    expect(refLabel(r)).not.toBe('')
    expect(pointTarget(r).action).toBeTruthy()
  })
  it('labels read naturally', () => {
    expect(refLabel(samples.cells)).toBe('cells 1, 2, 3 +2 · B')
    expect(refLabel(samples.tracks)).toBe('track 12 · B')
    expect(refLabel(samples.viewer)).toBe('viewer i t=3 z=7')
    expect(refLabel(samples.ui)).toBe('/gate')
    expect(refLabel(samples.task)).toBe('segment.cellpose')
    expect(refLabel({ kind: 'task', funName: 'segment.cellpose', imageUid: 'i', valueName: 'B' })).toBe('segment.cellpose · i · B')
    expect(refLabel(samples.proposedPlot)).toBe('live.track.speed · B/qc/_tracked')
  })
})

describe('pointTarget', () => {
  it('tracks and cells open the viewer with the highlight', () => {
    expect(pointTarget({ kind: 'tracks', imageUid: 'i', valueName: 'B', trackIds: [4] }))
      .toEqual({ action: 'viewer', imageUid: 'i', tracks: { valueName: 'B', ids: [4] } })
    expect(pointTarget({ kind: 'viewer', imageUid: 'i', t: 0 })).toEqual({ action: 'viewer', imageUid: 'i', t: 0 })
  })
  it('a task opens its page and remembers the function', () => {
    expect(pointTarget({ kind: 'task', funName: 'cleanupImages.driftCorrect' }))
      .toEqual({ action: 'route', path: '/cleanup', rememberFn: { module: 'cleanup', task: 'driftCorrect' } })
    expect(pointTarget({ kind: 'task', funName: 'myCat.thing' })).toEqual({ action: 'route', path: '/custom/myCat' })
  })
  it('a task chip pre-selects the spec\'s task key, not the fun_name suffix', () => {
    const defs = new Map([['segment.cellpose', { task: 'cellposeSegment' }]])
    expect(pointTarget({ kind: 'task', funName: 'segment.cellpose' }, defs))
      .toEqual({ action: 'route', path: '/segment', rememberFn: { module: 'segment', task: 'cellposeSegment' } })
  })
  it('a run-claim chip (task + imageUid) lands on its page with that image selected', () => {
    const defs = new Map([['segment.cellpose', { task: 'cellposeSegment' }]])
    expect(pointTarget({ kind: 'task', funName: 'segment.cellpose', imageUid: 'IMG1', valueName: 'default' }, defs))
      .toEqual({ action: 'route', path: '/segment', rememberFn: { module: 'segment', task: 'cellposeSegment' },
                 focusImages: { scope: 'segment', imageUids: ['IMG1'] } })
    // a custom page's image table is keyed by its category (CustomModule `:module="category"`)
    expect(pointTarget({ kind: 'task', funName: 'myCat.thing', imageUid: 'IMG1' }))
      .toEqual({ action: 'route', path: '/custom/myCat', focusImages: { scope: 'myCat', imageUids: ['IMG1'] } })
  })
  it('selects the image in the scope the page\'s ModuleLayout keys it by, not the TaskRunner key', () => {
    // BehaviourModule.vue: <ModuleLayout module="behaviourAnalysis"> around <TaskRunner module="behaviour">
    expect(taskPageScope('behaviour.trackMeasures')).toBe('behaviourAnalysis')
    expect(taskPageScope('tracking.btrack')).toBe('tracking')
  })
  it('a run with no image selects nothing; a set-scope run selects its members', () => {
    expect(pointTarget({ kind: 'task', funName: 'segment.cellpose' })).not.toHaveProperty('focusImages')
    expect(taskImageFocus('segment.cellpose', [''])).toBeNull()
    expect(taskImageFocus('clustPops.cluster', ['A', 'B'])).toEqual({ scope: 'clustPops', imageUids: ['A', 'B'] })
  })
  it('every task page\'s scope is the <ModuleLayout module="…"> its page SFC uses', () => {
    const wrong: string[] = []
    for (const [cat, page] of Object.entries(TASK_PAGES)) {
      // path → component, from the one route table
      const m = MAIN_TS.match(new RegExp(`path:\\s*'${page.path}'[^}]*?import\\('\\.(/modules/[^']+)'\\)`))
      if (!m) { wrong.push(`${cat}: no route ${page.path} in main.ts`); continue }
      const layout = SFC[`/src${m[1]}`]?.match(/<ModuleLayout[^>]*?\bmodule="([^"]+)"/)
      if (!layout) { wrong.push(`${cat}: ${m[1]} has no <ModuleLayout module="…">`); continue }
      const scope = taskPageScope(`${cat}.x`)
      if (layout[1] !== scope) wrong.push(`${cat}: scope '${scope}' but page uses '${layout[1]}'`)
    }
    expect(Object.keys(TASK_PAGES).length).toBeGreaterThan(5)
    expect(wrong).toEqual([])
  })
  it('lands every real built-in task on the key TaskRunner remembers (def.task)', () => {
    // The real specs: TaskRunner stores `def.task`, which differs from the fun_name suffix for ~20
    // of them — a chip that remembered the suffix opened the right page with the wrong function.
    const specs = Object.values(TASK_SPECS).filter(
      (s): s is { fun_name: string; task: string } => typeof s?.fun_name === 'string' && typeof s?.task === 'string')
    expect(specs.length).toBeGreaterThan(40)
    const defs = new Map(specs.map(s => [s.fun_name, s]))
    const differ = specs.filter(s => s.fun_name.split('.').slice(1).join('.') !== s.task && taskLanding(s.fun_name))
    expect(differ.length).toBeGreaterThan(10)                    // the case this guards is real
    for (const s of specs) {
      const t = pointTarget({ kind: 'task', funName: s.fun_name }, defs)
      if (t.action === 'route' && t.rememberFn) expect(t.rememberFn.task).toBe(s.task)
    }
  })
  it('a task\'s home page: built-in with its function pre-selected, else its custom page', () => {
    expect(taskHome('segment.cellpose', { task: 'cellposeSegment' }))
      .toEqual({ path: '/segment', rememberFn: { module: 'segment', task: 'cellposeSegment' } })
    expect(taskHome('myCat.thing')).toEqual({ path: '/custom/myCat' })
    expect(taskHome('bare')).toBeNull()
  })
  it('every task page is a route the app has', () => {
    for (const p of Object.values(TASK_PAGES)) expect(p.path).toMatch(/^\/[a-z-]+$/)
  })
  it('a proposed plot is plotted on click, and reads as an invitation, not code', () => {
    expect(pointTarget({ kind: 'proposedPlot', plot: 'track_measures' })).toEqual({ action: 'proposedPlot' })
    expect(kindLabel('proposedPlot')).toBe('plot this')
    expect(kindLabel('plot')).toBe('plot')
    const there = { ok: true, check: 'proposal', label: 'L', error: '', detail: 'already on board “Per image measures”' } as const
    expect(kindLabel('proposedPlot', there)).toBe('plot')
    expect(chipState(there).tip).toBe('On board “Per image measures” — click to open it')
    expect(chipState({ ok: true, check: 'proposal', label: 'L', error: '' })).toEqual({ tone: 'ok', tip: 'Not plotted yet — click to plot it' })
  })
  it('a population is a no-op — too general to point at a single destination', () => {
    const t = pointTarget({ kind: 'population', imageUid: 'i', valueName: 'B', popPath: '/qc' })
    expect(t.action).toBe('none')
    expect(t.action === 'none' && t.why).toMatch(/no single place/i)
  })
  it('a blackboard entry opens by query; a tile says why not', () => {
    expect(pointTarget({ kind: 'blackboard', entryId: 'e1' })).toEqual({ action: 'route', path: '/blackboard', query: { entry: 'e1' } })
    expect(pointTarget({ kind: 'tile', imageUid: 'i', valueName: 'B', cellId: 'A1' }).action).toBe('none')
  })
})

describe('chipState (Decision 10)', () => {
  it('never claims more than was checked', () => {
    expect(chipState(ok()).tone).toBe('ok')
    expect(chipState(ok()).tip).toMatch(/not checked against the claim/)
    expect(chipState(ok('live')).tone).toBe('soft')
    expect(chipState(ok('format')).tone).toBe('soft')
    expect(chipState(undefined).tone).toBe('soft')
  })
  it('fails a ref that does not resolve, or was not seen this turn', () => {
    expect(chipState({ ok: false, check: 'exists', label: '', error: 'no image zz' })).toEqual({ tone: 'fail', tip: 'no image zz' })
    expect(chipState(ok(), false).tone).toBe('fail')
  })
})

describe('draft', () => {
  it('adds once, removes, and resets for another project', () => {
    let d = draftAdd({ projectUid: '', refs: [] }, 'P1', img)
    d = draftAdd(d, 'P1', { imageUid: 'KDIeEm', kind: 'image' } as KiwiRef)
    expect(d.refs).toHaveLength(1)
    expect(draftRemove(d, img).refs).toHaveLength(0)
    expect(draftAdd(d, 'P2', { kind: 'project' })).toEqual({ projectUid: 'P2', refs: [{ kind: 'project' }] })
  })
  it('parses defensively', () => {
    expect(parseDraft(null)).toEqual({ projectUid: '', refs: [] })
    expect(parseDraft('{"projectUid":1}')).toEqual({ projectUid: '', refs: [] })
    expect(parseDraft('{"projectUid":"P","refs":[{"kind":"project"}]}').refs).toHaveLength(1)
  })
})

const T = (over: Partial<KiwiTurn>): KiwiTurn => ({
  turnId: 't1', projectUid: 'P', prompt: 'q', refs: [], reasoning: false, model: 'sonnet', engine: 'E',
  status: 'done', startedAt: '', steps: [], ...over,
})

describe('turns', () => {
  it('upserts by id', () => {
    const a = upsertTurn([], T({}))
    expect(upsertTurn(a, T({ status: 'failed' }))).toEqual([T({ status: 'failed' })])
    expect(upsertTurn(a, T({ turnId: 't2' }))).toHaveLength(2)
  })
  it('meta line', () => {
    const reply = { ok: true, abstain: false, claims: [], errors: [], reasked: true, reasoning: '',
                    usage: { input: 0, output: 0 }, toolCalls: 1, seconds: 41.6 }
    expect(turnMeta(T({ reply, reasoning: true }))).toBe('42s · 1 look · re-asked · sonnet · thought first')
    expect(turnMeta(T({ reply: { ...reply, seconds: 120.6, usage: { input: 18, output: 10468 } } })))
      .toBe('2m 01s · 1 look · re-asked · sonnet · 10.5k tokens')
    expect(turnMeta(T({ model: '' }))).toBe('')
  })
})

describe('turnHeading', () => {
  it('shows a user question as typed', () => {
    expect(turnHeading(T({ prompt: 'why?\nand how?' }))).toEqual({ title: 'why?\nand how?', asked: '' })
    expect(turnHeading(T({ prompt: '' })).title).toBe('(no question — just the attachments)')
  })
  it('heads a review turn by what was reviewed and keeps the app prompt folded', () => {
    const prompt = 'Plan: “Compare movement of OTI and gBT”\nObjects (segmented or tracked):\n- OTI — AF'
    const acq = T({ prompt, acqReview: { entryId: 'bb-1', setUid: 'lfGUDg', round: 2 } })
    expect(turnHeading(acq)).toEqual({ title: 'Acquisition check review · round 2 — “Compare movement of OTI and gBT”',
                                       asked: prompt })
    const claim = T({ prompt: 'Claim: “T cells move faster than B cells”\nSet: XcPcu8', claimReview: { entryId: 'bb-2', round: 1 } })
    expect(turnHeading(claim).title).toBe('Claim review — “T cells move faster than B cells”')
    const leads = (stage: 'find' | 'doubt' | 'gaps') => turnHeading(T({ prompt: 'Set: Movies', leadsRun: { runId: 'r', setUid: 's', setName: 'Movies', stage } }))
    expect(leads('find')).toEqual({ title: 'Find leads · Movies', asked: 'Set: Movies' })
    expect(leads('doubt').title).toBe('Find leads: what could fake them · Movies')
    expect(leads('gaps').title).toBe('Find leads: what could not be tested · Movies')
    expect(turnHeading(T({ prompt: 'odd', claimReview: { entryId: 'bb-2', round: 1 } })).title).toBe('Claim review')
  })
})

describe('searchRefs', () => {
  const src = {
    sets: [{ uid: 'obWDNS', name: 'MERTK crop', images: [{ uid: 'nG1jSi', name: 'M2c-MERTK' }, { uid: 'x4E5HU', name: 'other' }] }],
    tasks: [{ fun_name: 'tracking.bayesian_tracking', label: 'Bayesian tracking' }],
  }
  it('empty query finds nothing', () => expect(searchRefs('  ', src)).toEqual([]))
  it('ranks name prefixes first, then substrings, across kinds', () => {
    const r = searchRefs('mertk', src)
    expect(r.map(c => c.ref.kind)).toEqual(['set', 'image'])
    expect(searchRefs('x4e5', src)[0].ref).toEqual({ kind: 'image', imageUid: 'x4E5HU' })
    expect(searchRefs('bayes', src)[0].ref).toEqual({ kind: 'task', funName: 'tracking.bayesian_tracking' })
  })
  it('caps the list', () => expect(searchRefs('e', src, 1)).toHaveLength(1))
  it('matches every word anywhere, in any order, like every other list search', () => {
    const s = { sets: [{ uid: 'aaaaaa', name: 'cohort', images: [{ uid: 'bbbbbb', name: 'day3_spleen' }] }], tasks: [] }
    expect(searchRefs('spleen day3', s).map(c => c.label)).toEqual(['day3_spleen'])
    expect(searchRefs('spleen day4', s)).toEqual([])
    // a word may be met by the uid
    expect(searchRefs('spleen bbbb', s).map(c => c.label)).toEqual(['day3_spleen'])
  })
})

describe('viewerRefFor', () => {
  const base = { imageUid: 'I', t: 4, z: 9, plane: true }
  it('the view, with z only in 2D', () => {
    expect(viewerRefFor(base).ref).toEqual({ kind: 'viewer', imageUid: 'I', t: 4, z: 9 })
    expect(viewerRefFor({ ...base, plane: false }).ref).toEqual({ kind: 'viewer', imageUid: 'I', t: 4 })
  })
  it('the user selection wins; the assistant’s marks and other images do not', () => {
    const tracks = { imageUid: 'I', valueName: 'B', trackIds: [3, 5] }
    expect(viewerRefFor({ ...base, tracks }).ref).toEqual({ kind: 'tracks', imageUid: 'I', valueName: 'B', trackIds: [3, 5] })
    expect(viewerRefFor({ ...base, tracks }).tip).toBe('Add the 2 selected tracks to Kiwi')
    expect(viewerRefFor({ ...base, tracks: { ...tracks, origin: 'claude' } }).ref.kind).toBe('viewer')
    expect(viewerRefFor({ ...base, tracks: { ...tracks, imageUid: 'J' } }).ref.kind).toBe('viewer')
    expect(viewerRefFor({ ...base, cells: { imageUid: 'I', valueName: 'B', labels: [7] } }).ref)
      .toEqual({ kind: 'cells', imageUid: 'I', valueName: 'B', labelIds: [7] })
  })
  it('a pinned lens rides on the view (2D only), rounded to whole level-0 px', () => {
    const lens = { x: 10.4, y: 20.6, r: 30 }
    expect(viewerRefFor({ ...base, lens }).ref).toEqual({ kind: 'viewer', imageUid: 'I', t: 4, z: 9, lens: { x: 10, y: 21, r: 30, channels: [] } })
    expect(viewerRefFor({ ...base, plane: false, lens }).ref).not.toHaveProperty('lens')
  })
  it('the lens carries its channels by name, and clicking the ref hands the lens back to the viewer', () => {
    const { ref } = viewerRefFor({ ...base, lens: { x: 10, y: 20, r: 30 }, lensChannels: ['CD3', 'CD8'] })
    expect(ref).toMatchObject({ lens: { channels: ['CD3', 'CD8'] } })
    expect(pointTarget(ref)).toEqual({ action: 'viewer', imageUid: 'I', t: 4, z: 9,
                                       lens: { x: 10, y: 20, r: 30, channels: ['CD3', 'CD8'] } })
  })
})

describe('claim text + failures, as the user reads them', () => {
  it('the flag says "I think" — a written-out one is not doubled', () => {
    expect(claimText({ kind: 'interpretation', text: 'I think no single measure is best', refs: [] })).toBe('No single measure is best')
    expect(claimText({ kind: 'observation', text: 'I think is fine here', refs: [] })).toBe('I think is fine here')
  })
  it('errors lose the raw ref JSON', () => {
    const errs = ['claim 1: ref {"kind":"plot","plotId":"summary:b:X:4"} — that plot isn’t open any more',
                  'claim 1 is more than one fact (longer than 160 characters) — split it, one fact per claim',
                  'claim 19: ref {"kind":"image","imageUid":"Q"} was not in any tool result or attachment this turn']
    expect(errs.map(plainError)).toEqual(['Claim 1: that plot isn’t open any more',
                                          'Claim 1 is more than one fact (longer than 160 characters)',
                                          'Claim 19: cites something Kiwi didn’t look at'])
  })
})

describe('attachmentRows', () => {
  const plot: KiwiRef = { kind: 'plot', plotId: 'summary:b:X:4' }
  it('the resolver’s label + detail once it has answered, the ref’s own label until then', () => {
    expect(attachmentRows([plot], {})[0]).toMatchObject({ kind: 'plot', label: 'plot', detail: '', tip: 'Not checked yet' })
    const res = { ok: true, check: 'live', label: 'Track measures · straightness', error: '',
                  detail: 'B/qc, T/qc · MERTK · 12 images' } as const
    expect(attachmentRows([plot], { [refKey(plot)]: res })[0])
      .toMatchObject({ label: 'Track measures · straightness', detail: 'B/qc, T/qc · MERTK · 12 images' })
    const gone = { ok: false, check: 'live', label: '', error: 'that plot isn’t open any more' } as const
    expect(attachmentRows([plot], { [refKey(plot)]: gone })[0]).toMatchObject({ label: 'plot', detail: 'that plot isn’t open any more' })
  })
})

describe('claimRows', () => {
  it('numbers claims like the errors do, trims the flag, marks a failed ref', () => {
    const good = { ref: img, result: ok(), seen: true }
    const bad = { ref: img, result: ok(), seen: false }
    const reply = { ok: false, abstain: false, errors: [], reasked: false, reasoning: '', usage: { input: 0, output: 0 },
                    toolCalls: 0, seconds: 0,
                    claims: [{ kind: 'observation' as const, text: 'One image.', refs: [good] },
                             { kind: 'interpretation' as const, text: 'I think it is fine', refs: [bad] }] }
    expect(claimRows(reply).map(r => [r.n, r.text, r.failed])).toEqual([[1, 'One image.', false], [2, 'It is fine', true]])
    // the failed claim's tip names its ref problem; a shape problem is never shown
    const errs = ['claim 2: ref {"kind":"image","imageUid":"KDIeEm"} was not in any tool result or attachment this turn',
                  'claim 2 is more than one fact (longer than 160 characters) — split it, one fact per claim',
                  'claim 12: ref {"kind":"image","imageUid":"Q"} — gone']
    const rows = claimRows({ ...reply, errors: errs, shapeErrors: [errs[1]] })
    expect(rows[1].tip).toBe('Claim 2: cites something Kiwi didn’t look at')
    expect(rows[0].tip).toBe('')
  })
})

describe('mentionTargets', () => {
  it('resolves a task to its sidebar page and pre-selection, skipping hidden and custom ones', () => {
    const got = mentionTargets([
      { fun_name: 'behaviour.hmmStates', label: 'HMM states', task: 'hmmStates' },
      { fun_name: 'segment.hidden', label: 'Hidden', task: 'h', hidden: true },
      { fun_name: 'myLab.thing', label: 'Thing', task: 'thing' },
    ])
    expect(got).toEqual([{ label: 'HMM states', path: '/behaviour', page: 'Behaviour', module: 'behaviour', task: 'hmmStates' }])
  })
})

describe('mentionTargets over the real task specs', () => {
  const specs = Object.values(TASK_SPECS).filter((s): s is { fun_name: string; task: string; label: string; useWhen?: (string | { text: string })[] } =>
    !!s && typeof (s as { label?: unknown }).label === 'string' && typeof s.fun_name === 'string' && typeof s.task === 'string')
  const targets = mentionTargets(specs)
  it('Cluster tracks names the page HMM states lives on', () => {
    const line = specs.find(s => s.fun_name === 'clustTracks.cluster')!.useWhen!.map(l => typeof l === 'string' ? l : l.text)
      .find(l => l.includes('HMM states'))!
    const links = linkTaskMentions(line, '/clust-tracks', targets).filter(s => s.to)
    expect(links.map(s => [s.text, s.to!.page])).toEqual([['HMM states', 'Behaviour']])
  })
})

describe('taskPageLabel', () => {
  it('names a category by its sidebar page, in sidebar order', () => {
    expect(taskPageLabel('cleanupImages').label).toBe('Cleanup')
    expect(taskPageLabel('opticalFlow').label).toBe('Model training')
    expect(taskPageLabel('clustPops').label).toBe('Cluster cells')
    expect(taskPageLabel('cleanupImages').order).toBeLessThan(taskPageLabel('segment').order)
    expect(taskPageLabel('segment').order).toBeLessThan(taskPageLabel('behaviour').order)
  })

  it('gives import and export one page, so the palette shows one heading', () => {
    expect(taskPageLabel('importImages')).toEqual(taskPageLabel('exportImages'))
  })

  it('every built-in category resolves to a sidebar page', () => {
    for (const cat of Object.keys(TASK_PAGES))
      expect(taskPageLabel(cat).order, cat).toBeLessThan(Number.MAX_SAFE_INTEGER)
  })

  it('names a custom module as its sidebar page does, and sorts it last', () => {
    expect(taskPageLabel('myLabTools')).toEqual({ label: 'My Lab Tools', order: Number.MAX_SAFE_INTEGER })
    expect(taskPageLabel('myImages').label).toBe('My Images')   // the sidebar keeps "Images"
  })
})

// The jump search's "Ask Kiwi" row hands its text over; a question the user typed and has not sent
// must survive that.
describe('appendPrompt', () => {
  it('fills an empty box', () => expect(appendPrompt('', ' capture movie ')).toBe('capture movie'))
  it('adds after an unsent question instead of replacing it', () =>
    expect(appendPrompt('Why is t5 dim?  ', 'export video')).toBe('Why is t5 dim?\nexport video'))
  it('leaves the box alone for blank text', () => expect(appendPrompt('draft', '   ')).toBe('draft'))
})
