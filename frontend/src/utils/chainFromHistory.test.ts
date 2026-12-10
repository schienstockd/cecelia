import { describe, it, expect } from 'vitest'
import { suggestUrl, conflictOptions, applyChoices, groupSteps, defaultKeep, groupLeftOut, uniqueChainName, chainNameTaken, repairChainName,
         historyParamsCsv, historyParamsUrl, boardParamsScope,
         type HistoryConflict, type HistoryFinal } from './chainFromHistory'
import type { ChainTemplate } from '../tasks/types'

describe('suggestUrl', () => {
  it('lists the exemplars and omits keep when every output is wanted', () => {
    const u = new URL(suggestUrl('P', ['a', 'b']), 'http://x')
    expect(u.searchParams.get('imageUids')).toBe('a,b')
    expect(u.searchParams.has('keep')).toBe(false)
  })
  it('sends an explicit keep (even empty) and retrain', () => {
    const u = new URL(suggestUrl('P', ['a'], { keep: [], retrain: true }), 'http://x')
    expect(u.searchParams.get('keep')).toBe('')
    expect(u.searchParams.get('retrain')).toBe('1')
  })
})

const conflict: HistoryConflict = { nodeId: 'trk', param: 'missRate', values: { a: 0.1, b: 0.2, c: 0.1 } }

describe('conflictOptions', () => {
  it('one option per distinct value, naming the exemplars that used it', () => {
    const o = conflictOptions(conflict, u => `img-${u}`)
    expect(o.map(x => x.value)).toEqual([0.1, 0.2])
    expect(o[0].label).toBe('0.1 — img-a, img-c')
  })
})

describe('applyChoices', () => {
  const tpl = {
    name: 't', edges: [],
    nodes: [{ id: 'trk', fn: 'f', scope: 'image', params: { missRate: 0.2, other: 1 } },
            { id: 'seg', fn: 'g', scope: 'image', params: { x: 1 } }],
  } as unknown as ChainTemplate
  it('writes a picked value into its node and leaves the rest alone', () => {
    const key = conflictOptions(conflict)[0].key
    const out = applyChoices(tpl, { trk: { missRate: key } })
    expect(out.nodes[0].params).toEqual({ missRate: 0.1, other: 1 })
    expect(out.nodes[1]).toBe(tpl.nodes[1])
    expect(tpl.nodes[0].params).toEqual({ missRate: 0.2, other: 1 })   // input untouched
  })
  it('leaves a param out when the picked run left it out (null), so the server fills it per image', () => {
    const c: HistoryConflict = { nodeId: 'trk', param: 'missRate', values: { a: null, b: 0.2 } }
    const key = conflictOptions(c).find(o => o.value === null)!.key
    const out = applyChoices(tpl, { trk: { missRate: key } })
    expect(out.nodes[0].params).toEqual({ other: 1 })
    expect(tpl.nodes[0].params).toEqual({ missRate: 0.2, other: 1 })   // input untouched
  })
})

const fin = (id: string, fn: string, at: string, multi = false, detail = ''): HistoryFinal =>
  ({ id, fn, at, multi, detail, output: '', imageUids: [], kept: true })

describe('groupSteps + defaultKeep', () => {
  const finals = [fin('r1', 'regions', '2026-07-30T12:36'), fin('r2', 'regions', '2026-07-30T12:48'),
                  fin('t1', 'track', '2026-10-11T15:39', true, '/qc/frags'),
                  fin('t2', 'track', '2026-10-11T15:40', true, '/qc/cells')]
  const groups = groupSteps(finals)
  it('one group per task, newest version first', () => {
    expect(groups.map(g => g.fn)).toEqual(['regions', 'track'])
    expect(groups[0].versions.map(v => v.id)).toEqual(['r2', 'r1'])
  })
  it('keeps the newest of alternatives, and every version of a fork', () => {
    expect(defaultKeep(groups).sort()).toEqual(['r2', 't1', 't2'])
  })
  it('leaves out a sweep whose other version a later step read', () => {
    const sweep = [2, 4, 6].map(n => ({ ...fin(`h${n}`, 'hmm', `2026-11-15T14:2${n}`, false, `movement_${n}`),
                                        siblingRead: true }))
    expect(defaultKeep(groupSteps([...sweep, fin('c', 'clust', '2026-11-15T14:32')]))).toEqual(['c'])
  })
  it('still keeps a version of that task the later step did not move past', () => {
    const sweep = [2, 4].map(n => ({ ...fin(`h${n}`, 'hmm', `2026-11-15T14:2${n}`, false, `movement_${n}`),
                                     siblingRead: true }))
    const other = fin('hB', 'hmm', '2026-11-15T14:20', false, 'bcells')
    expect(defaultKeep(groupSteps([...sweep, other]))).toEqual(['hB'])
  })
})

describe('groupLeftOut', () => {
  it('folds runs per reason, naming the tasks and counting the images', () => {
    const g = groupLeftOut([
      { fn: 'a', imageUid: 'i1', why: 'gone' }, { fn: 'b', imageUid: 'i1', why: 'gone' },
      { fn: 'a', imageUid: 'i2', why: 'gone' }, { fn: 'c', imageUid: 'i1', why: 'old' }])
    expect(g).toEqual([{ why: 'gone', tasks: ['a', 'b'], images: 2 }, { why: 'old', tasks: ['c'], images: 1 }])
  })
})

describe('uniqueChainName', () => {
  it('never returns a name a chain already has', () => {
    expect(uniqueChainName('From history', [])).toBe('From history')
    expect(uniqueChainName('From history', ['From history', 'From history 2'])).toBe('From history 3')
  })
})

describe('historyParamsCsv', () => {
  const row = {
    step: 'Drift correction', task: 'cleanupImages.driftCorrect', output: 'driftCorrected', images: '7/7',
    lastRun: '2026-10-01T12:49:26', changedFromDefault: 'driftChannel=mem-TOM; driftZSmoothness=0.3',
    conflicts: '', note: '',
  }
  it('writes the columns in a fixed order whatever order the object keys arrive in', () => {
    const shuffled = { note: '', conflicts: '', images: '7/7', task: row.task, step: row.step, output: row.output,
                       changedFromDefault: row.changedFromDefault, lastRun: row.lastRun }
    const [header] = historyParamsCsv([shuffled]).split('\n')
    expect(header).toBe('step,task,output,images,last_run,changed_from_default,differs_between_images,note,cite')
  })
  it('quotes a cell holding a comma-separated channel list', () => {
    const csv = historyParamsCsv([{ ...row, changedFromDefault: 'channels=SHG, nuc-GFP' }])
    expect(csv.split('\n')[1]).toContain('"channels=SHG, nuc-GFP"')
  })
  it('ends each row with the task citations, blank for a row (or old snapshot) without any', () => {
    const lines = historyParamsCsv([{ ...row, cite: '10.1038/s41592-020-01018-x' }, row]).split('\n')
    expect(lines[1].endsWith(',10.1038/s41592-020-01018-x')).toBe(true)
    expect(lines[2].endsWith(',')).toBe(true)
  })
  it('lists the images in the url', () => {
    expect(new URL(historyParamsUrl('P', ['a', 'b']), 'http://x').searchParams.get('imageUids')).toBe('a,b')
  })
})

describe('board parameter scope', () => {
  it('collects population selections, a view\'s label set, and the cluster run only with a cluster slot', () => {
    const slots = [
      { rail: 'pops' as const, sel: ['live::B/qc/_tracked', 'live::T/qc/_tracked'] },
      { rail: 'pops' as const, sel: ['live::B/qc/_tracked'] },
      { rail: 'none' as const, sel: [], valueName: 'OTIf' },
      { rail: 'none' as const, sel: [] },
    ]
    const run = { popType: 'trackclust', suffix: 'movement' }
    expect(boardParamsScope(slots, run)).toEqual(
      { pops: ['live::B/qc/_tracked', 'live::T/qc/_tracked', 'live::OTIf/'], clusterRuns: [] })
    expect(boardParamsScope([...slots, { rail: 'clusterPops', sel: [] }], run).clusterRuns)
      .toEqual(['trackclust:movement'])
  })

  it('sends the scope as JSON so a population name may hold a comma', () => {
    const u = new URL(historyParamsUrl('P', ['a', 'b'], { pops: ['live::B/a, b'], clusterRuns: [] }), 'http://x')
    expect(JSON.parse(u.searchParams.get('pops')!)).toEqual(['live::B/a, b'])
    expect(u.searchParams.get('imageUids')).toBe('a,b')
    expect(new URL(historyParamsUrl('P', ['a']), 'http://x').searchParams.has('pops')).toBe(false)
  })

  it('adds the relation column only to a board-scoped table', () => {
    const row = { step: 'Track', task: 'tracking.t', output: '', images: '1/1', lastRun: '', changedFromDefault: '',
                  conflicts: '', note: '' }
    expect(historyParamsCsv([row]).split('\n')[0]).not.toContain('relation')
    const csv = historyParamsCsv([{ ...row, relation: 'ran on' }]).split('\n')
    expect(csv[0].startsWith('step,task,output,relation,images')).toBe(true)
    expect(csv[1]).toContain('ran on')
  })
})

describe('chainNameTaken', () => {
  const names = ['tracking', 'seg cells']
  it('a new chain under an existing name clashes, trimmed', () => {
    expect(chainNameTaken('tracking', names)).toBe(true)
    expect(chainNameTaken('  seg cells ', names)).toBe(true)
  })
  it('a free or empty name does not', () => {
    expect(chainNameTaken('tracking 2', names)).toBe(false)
    expect(chainNameTaken('   ', names)).toBe(false)
  })
  it('a rename keeping its own name is no clash; onto another chain is', () => {
    expect(chainNameTaken('tracking', names, 'tracking')).toBe(false)
    expect(chainNameTaken('seg cells', names, 'tracking')).toBe(true)
  })
  it('compares the name the server stores: "seg + cells" is stored as "seg cells"', () => {
    expect(chainNameTaken('seg + cells', names)).toBe(true)
    expect(chainNameTaken('(seg) cells', names)).toBe(true)
    expect(chainNameTaken('seg/cells', names)).toBe(true)
    expect(chainNameTaken('seg + cells', names, 'seg cells')).toBe(false)   // a rename onto itself
    expect(chainNameTaken('+++', names)).toBe(false)                        // nothing left: a 400, not a clash
  })
})

describe('repairChainName', () => {
  // expected values from the server rule (_chain_name_suggestion, api/src/routes.jl) and its comments
  it('keeps a valid name, turns refused characters into spaces', () => {
    expect(repairChainName('tracking 2')).toBe('tracking 2')
    expect(repairChainName('Drift + segment')).toBe('Drift segment')
    expect(repairChainName('a (b) / c')).toBe('a b c')
    expect(repairChainName('-a..b-')).toBe('a.b')
    expect(repairChainName('+++')).toBe('')
    expect(repairChainName('x'.repeat(70) + '+')).toBe('x'.repeat(64))
  })
})
