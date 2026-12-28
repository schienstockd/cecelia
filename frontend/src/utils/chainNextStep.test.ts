import { describe, expect, it } from 'vitest'
import { nextStepGroups, stepPages } from './chainNextStep'
import type { TaskDef } from '../tasks/types'

const def = (fun_name: string, label: string, over: Partial<TaskDef> = {}): TaskDef =>
  ({ fun_name, task: fun_name.split('.')[1], label, category: fun_name.split('.')[0], params: [], ...over }) as TaskDef
const reads = (field?: string) => [{ key: 'valueName', label: 'Input', type: 'valueNameSelection', field }] as TaskDef['params']

const defs = [
  def('tracking.btrack', 'Track cells', { params: [{ key: 'adv', label: 'Advanced', type: 'section', params: reads('labelPropsNames') }] as TaskDef['params'] }),
  def('behaviour.hmm', 'HMM states'),
  def('segment.measure', 'Measure labels', { params: reads('labels') }),
  def('segment.cellpose', 'Cellpose', { params: reads('filepaths') }),
  def('segment.old', 'Old', { params: reads('labels'), retired: true } as Partial<TaskDef>),
]
const names = (out: Parameters<typeof nextStepGroups>[1]) =>
  nextStepGroups(defs, out).map(g => [g.title, g.options.map(o => o.value)])

describe('nextStepGroups', () => {
  it('steps that take the output come first, in sidebar order, then every other one by page', () => {
    // a segmentation goes into a labels picker and, measured under the same name, a cell-table picker
    expect(names({ name: 'cells', namespace: 'labels' })).toEqual([
      ['Uses cells', ['segment.measure', 'tracking.btrack']],
      ['Segment', ['segment.cellpose']],
      ['Behaviour', ['behaviour.hmm']],
    ])
  })
  it('offers each runnable step once, whatever the output', () => {
    for (const out of [null, { name: 'x', namespace: 'labels' as const }, { name: 'x', namespace: 'models' as const }])
      expect(names(out).flatMap(g => g[1]).sort())
        .toEqual(['behaviour.hmm', 'segment.cellpose', 'segment.measure', 'tracking.btrack'])
  })
  it('no output, or one no step can be given, shows only the pages', () => {
    const pages = stepPages(defs).map(p => p.name)
    expect(names(null).map(g => g[0])).toEqual(pages)
    expect(names({ name: 'm', namespace: 'models' }).map(g => g[0])).toEqual(pages)
  })
})
