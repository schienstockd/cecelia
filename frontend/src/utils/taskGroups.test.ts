import { describe, it, expect } from 'vitest'
import { groupTaskDefs, offeredTaskDefs, sortTaskDefs, UNGROUPED } from './taskGroups'
import type { TaskDef } from '../tasks/types'

const def = (label: string, group?: string): TaskDef =>
  ({ fun_name: `m.${label}`, task: label, label, category: 'M', env: ['local'], params: [], group })

describe('groupTaskDefs', () => {
  it('orders groups by workflow, not alphabetically', () => {
    const g = groupTaskDefs([
      def('Correct labels', 'Correct'), def('Snapshot', 'Correction tools'),
      def('Measure labels', 'Measure'), def('Cellpose', 'Segment'),
    ])!
    expect(g.map(x => x.title)).toEqual(['Segment', 'Measure', 'Correct', 'Correction tools'])
  })

  // Each page opens on the first group's first def, so the first group is the recipe's first step
  // (docs/todo/GUI_CLARITY_PLAN.md, Decision 12).
  it('opens Segment on segmentation, not on importing labels', () => {
    const g = groupTaskDefs([
      def('Import labels', 'Import'), def('Cellpose segment + measure', 'Segment'),
      def('Measure labels', 'Measure'), def('Correct labels', 'Correct'),
    ])!
    expect(g.map(x => x.title)).toEqual(['Segment', 'Measure', 'Correct', 'Import'])
    expect(g[0].defs[0].label).toBe('Cellpose segment + measure')
  })

  it('opens Cleanup on drift correction, before autofluorescence', () => {
    const g = groupTaskDefs([
      def('AF correction', 'Autofluorescence'), def('Drift correction', 'Align'), def('Smoothing', 'Denoise'),
    ])!
    expect(g.map(x => x.title)).toEqual(['Align', 'Autofluorescence', 'Denoise'])
  })

  it('still opens Manage images on importing', () => {
    const g = groupTaskDefs([
      def('Export as OME-TIFF', 'Export'), def('Measure signal', 'Manage'), def('Convert to OME-ZARR', 'Import'),
    ])!
    expect(g.map(x => x.title)).toEqual(['Import', 'Manage', 'Export'])
  })

  it('sorts defs by label within a group', () => {
    const g = groupTaskDefs([def('Ridge', 'Segment'), def('Cellpose', 'Segment'), def('M', 'Measure')])!
    expect(g[0].defs.map(d => d.label)).toEqual(['Cellpose', 'Ridge'])
  })

  // Plain label order put "Cellpose segment + measure" first but "Ridge segmentation + measure" last.
  const comp = (label: string, group: string, steps: string[]): TaskDef =>
    ({ ...def(label, group), composite: steps.map(s => `m.${s}`) })

  it('puts every composite directly before its own first step, whatever the wording', () => {
    const g = groupTaskDefs([
      def('Ridge segmentation', 'Segment'), comp('Ridge segmentation + measure', 'Segment', ['Ridge segmentation', 'Measure labels']),
      def('Cellpose segmentation', 'Segment'), comp('Cellpose segment + measure', 'Segment', ['Cellpose segmentation', 'Measure labels']),
      def('Measure labels', 'Measure'),
      // first step lives in another group: anchor on the first step that is in this one
      def('Correct labels', 'Correct'), def('Snapshot', 'Correction tools'),
      comp('Correct labels + measures', 'Correct', ['Snapshot', 'Correct labels', 'Measure labels']),
    ])!
    expect(g[0].defs.map(d => d.label)).toEqual([
      'Cellpose segment + measure', 'Cellpose segmentation', 'Ridge segmentation + measure', 'Ridge segmentation',
    ])
    expect(g[2].defs.map(d => d.label)).toEqual(['Correct labels + measures', 'Correct labels'])
  })

  it('sorts a composite with no step in its group by its own label', () => {
    const g = groupTaskDefs([def('B', 'Segment'), comp('A + measure', 'Segment', ['Elsewhere']), def('M', 'Measure')])!
    expect(g[0].defs.map(d => d.label)).toEqual(['A + measure', 'B'])
  })

  it('anchors past a hidden step, so the chain palette orders like the module page', () => {
    const fetch = { ...def('Fetch', 'Import'), hidden: true }
    const defs = [def('Convert', 'Import'), def('Download', 'Import'), def('M', 'Manage'),
      comp('Import from X', 'Import', ['Fetch', 'Convert'])]
    const page = groupTaskDefs(defs)![0].defs.map(d => d.label)
    const palette = groupTaskDefs([...defs, fetch])![0].defs.filter(d => !d.hidden).map(d => d.label)
    expect(page).toEqual(['Import from X', 'Convert', 'Download'])
    expect(palette).toEqual(page)
  })

  it('pairs the same way in an ungrouped list (a single-group page)', () => {
    const ds = sortTaskDefs([def('Ridge segmentation'), comp('Ridge segmentation + measure', '', ['Ridge segmentation'])])
    expect(ds.map(d => d.label)).toEqual(['Ridge segmentation + measure', 'Ridge segmentation'])
  })

  it('returns null when there are fewer than two groups', () => {
    expect(groupTaskDefs([def('A', 'Segment'), def('B', 'Segment')])).toBeNull()
    expect(groupTaskDefs([def('A'), def('B')])).toBeNull()
    expect(groupTaskDefs([])).toBeNull()
  })

  it('puts unknown groups after known ones and ungrouped defs last', () => {
    const g = groupTaskDefs([def('P'), def('Z', 'Zeta'), def('Y', 'Alpha'), def('S', 'Segment')])!
    expect(g.map(x => x.title)).toEqual(['Segment', 'Alpha', 'Zeta', UNGROUPED])
  })
})

describe('offeredTaskDefs', () => {
  it('a new chain can take a hidden task but not a retired one', () => {
    const defs = [def('A'), { ...def('B'), hidden: true }, { ...def('C'), hidden: true, retired: true }]
    expect(offeredTaskDefs(defs).map(d => d.label)).toEqual(['A', 'B'])
  })
})
