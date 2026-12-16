import { describe, expect, it } from 'vitest'
import type { GateSpec, PopNode } from '../stores/gating'
import { gateGroups, groupsToward, definingPlotState, narrowingPops, tickSignature } from './gateHierarchy'
import { HIST_AXIS } from '../plots/histGeometry'

const lin = { kind: 'linear' as const }
const gate = (x: string, y: string, extra: Partial<GateSpec> = {}): GateSpec =>
  ({ kind: 'rectangle', x_channel: x, y_channel: y, x_transform: lin, y_transform: lin, ...extra })
const pop = (name: string, g?: GateSpec, children: PopNode[] = []): PopNode =>
  ({ name, colour: '#888888', show: true, gate: g, children })

// root ─ Live (fsc/ssc) ─┬ CD4 (cd4/cd8) ─ Treg (foxp3/cd25)
//                        ├ CD8 (cd8/cd4)   ← same pair as CD4, drawn the other way round
//                        └ B (cd19/cd3)
//      └ Sel (no gate: a viewer selection / filter pop)
const tree: PopNode[] = [
  pop('Live', gate('fsc', 'ssc'), [
    pop('CD4', gate('cd4', 'cd8'), [pop('Treg', gate('foxp3', 'cd25'))]),
    pop('CD8', gate('cd8', 'cd4')),
    pop('B', gate('cd19', 'cd3')),
  ]),
  pop('Sel'),
]

describe('gateGroups', () => {
  it('makes one plot per parent and channel pair, depth-first', () => {
    const gs = gateGroups(tree)
    expect(gs.map(g => [g.parentPath, g.children.map(c => c.path)])).toEqual([
      ['root', ['/Live']],
      ['/Live', ['/Live/CD4', '/Live/CD8']],   // cd4×cd8 and cd8×cd4 share a plot
      ['/Live', ['/Live/B']],
      ['/Live/CD4', ['/Live/CD4/Treg']],
    ])
    expect(gs[1].parentName).toBe('Live')
    expect(gs[0].parentName).toBe('all events')
  })

  it('keys a group by its parent and channel pair, the same whichever way round it was drawn', () => {
    const swapped = [pop('Live', gate('ssc', 'fsc'))]
    expect(gateGroups(swapped)[0].key).toBe(gateGroups(tree)[0].key)
  })

  it('starts beneath a given population', () => {
    const live = tree[0]
    expect(gateGroups(live.children, '/Live', 'Live').map(g => g.parentPath))
      .toEqual(['/Live', '/Live', '/Live/CD4'])
  })

  it('gives no plot to an ungated tree', () => {
    expect(gateGroups([pop('Sel')])).toEqual([])
  })
})

describe('groupsToward', () => {
  const all = gateGroups(tree)
  const parents = (pops: string[]) => groupsToward(all, tree, pops).map(g => g.parentPath + ' ' + g.children[0].path)

  it('keeps the plots on the gating path to each pop, a shared path once', () => {
    expect(parents(['/Live/CD4/Treg', '/Live/B'])).toEqual([
      'root /Live',
      '/Live /Live/CD4',      // Treg's path runs through CD4's plot …
      '/Live /Live/B',        // … and B's plot is defined on the same parent
      '/Live/CD4 /Live/CD4/Treg',
    ])
  })

  it('drops plots off every path', () => {
    // CD8's path: root → Live. Treg's plot (parent CD4) is not on it.
    expect(parents(['/Live/CD8', '/Live'])).toEqual(['root /Live', '/Live /Live/CD4', '/Live /Live/B'])
  })

  it('ignores pops that are not in the tree', () => {
    expect(groupsToward(all, tree, ['/Gone', '/Nope'])).toEqual([])
  })
})

describe('definingPlotState', () => {
  it('opens the gate on its parent, channels and transforms', () => {
    const asinh = { kind: 'asinh' as const, cofactor: 150 }
    expect(definingPlotState('/Live', gate('cd4', 'cd8', { x_transform: asinh, y_transform: { kind: 'logicle' } })))
      .toEqual({ kind: 'single', parent: '/Live', x: 'cd4', y: 'cd8', xt: 'asinh', yt: 'logicle', xcof: 150, ycof: undefined })
  })

  it('opens a 1D gate on its histogram', () => {
    expect(definingPlotState('root', gate('cd4', 'cd4', { kind: 'range', lo: 1, hi: 2 })).y).toBe(HIST_AXIS)
  })
})

describe('narrowingPops', () => {
  it('narrows from two ticks up, never on one', () => {
    expect(narrowingPops(['/a'], [])).toEqual([])
    expect(narrowingPops(['/a', '/b'], [])).toEqual(['/a', '/b'])
  })

  it('leaves viewer selections out', () => {
    expect(narrowingPops(['/a', '/sel'], ['/sel'])).toEqual([])
    expect(narrowingPops(['/a', '/b', '/sel'], ['/sel'])).toEqual(['/a', '/b'])
  })
})

it('tickSignature ignores order', () => {
  expect(tickSignature(['/b', '/a'])).toBe(tickSignature(['/a', '/b']))
  expect(tickSignature(['/a'])).not.toBe(tickSignature(['/a', '/b']))
})
