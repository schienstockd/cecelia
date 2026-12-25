import { describe, expect, it } from 'vitest'
import {
  compareOptions, compareProgress, comparedModels, formModels, modelLabels, onCanvas, outlinesApply, paneFromReply,
  picksAfterUse, regionMatrix, withModel, COMPARE_MAX, type ModelCompare,
} from './modelCompare'
import { baseOnlyWarning, hasPreviewableModel } from './taskPreview'
import type { TaskDef } from '../tasks/types'

const def = {
  fun_name: 'segment.cellpose', params: [{ key: 'models', type: 'group', params: [
    { key: 'model', type: 'select', options: [
      { value: '', label: 'None' },
      { value: 'cpsam_v2', label: 'v2', backend: 'v4' }, { value: 'cpsam', label: 'v1', backend: 'v4' },
      { value: 'cyto3', label: 'cyto3', backend: 'v3' }, { value: 'mine', label: 'mine (user)', backend: 'v4' },
    ] }] }],
} as unknown as TaskDef
const form = (...m: [string, string?][]) =>
  ({ blockSize: 512, models: Object.fromEntries(m.map(([model, matchAs], i) => [String(i), { model, cellDiameter: 10 + i, ...(matchAs ? { matchAs } : {}) }])) })

describe('which models can be compared', () => {
  it('offers the other models of the same environment', () => {
    expect(compareOptions(def, form(['cpsam_v2'])).map(o => o.value)).toEqual(['cpsam', 'mine'])
    expect(compareOptions(def, form(['cyto3']))).toEqual([])
  })
  it('offers a DINO model next to a Cellpose-SAM one, once installed', () => {
    const withDino = (installed: boolean) => {
      const d = JSON.parse(JSON.stringify(def)) as TaskDef
      d.params[0].params![0].options!.push({ value: 'cpdino', label: 'dino', backend: 'dino', installed })
      return d
    }
    expect(compareOptions(withDino(true), form(['cpsam_v2'])).map(o => o.value)).toContain('cpdino')
    expect(compareOptions(withDino(true), form(['cpdino'])).map(o => o.value)).toEqual(['cpsam_v2', 'cpsam', 'mine'])
    expect(compareOptions(withDino(false), form(['cpsam_v2'])).map(o => o.value)).not.toContain('cpdino')
    expect(compareOptions(withDino(true), form(['cyto3']))).toEqual([])
  })
  it('names every model as the picker does', () => {
    expect(modelLabels(def)).toMatchObject({ cpsam_v2: 'v2', mine: 'mine (user)' })
    expect(modelLabels(null)).toEqual({})
  })
  it('offers nothing without a model picker or a model', () => {
    expect(compareOptions({ params: [] } as unknown as TaskDef, form(['cpsam']))).toEqual([])
    expect(compareOptions(def, null)).toEqual([])
    expect(compareOptions(def, form(['']))).toEqual([])
  })
  it('offers a model one of two passes uses: every pass on it is a different run', () => {
    expect(compareOptions(def, form(['cpsam_v2'], ['cpsam'])).map(o => o.value)).toContain('cpsam')
  })
  it('drops picks that are gone and stops at the limit', () => {
    const o = ['a', 'b', 'c', 'd', 'e'].map(v => ({ value: v, label: v }))
    expect(comparedModels(['gone', 'c', 'a'], o)).toEqual(['a', 'c'])
    expect(comparedModels(o.map(x => x.value), o)).toHaveLength(COMPARE_MAX - 1)
  })
})

describe('the preview notes follow the order chips', () => {
  const nuc = (modelsOrder?: string[]) => ({ ...form(['cpsam', 'base'], ['cpsam', 'nuc']), ...(modelsOrder ? { modelsOrder } : {}) })
  it('says nothing about a nucleus pass that is switched off', () => {
    expect(baseOnlyWarning(nuc()).short).toBe('Base model only')
    expect(baseOnlyWarning(nuc(['0'])).short).toBe('')
  })
  it('has nothing to preview when the base pass is switched off', () => {
    expect(hasPreviewableModel(nuc())).toBe(true)
    expect(hasPreviewableModel(nuc(['1']))).toBe(false)
  })
})

describe('swapping the model', () => {
  it('changes the model of base passes only, and nothing else', () => {
    const p = form(['cpsam_v2'], ['cpsam_v2', 'nuc'], ['cpsam', 'base'])
    const q = withModel(p, 'mine')
    expect(Object.values(q.models).map(m => m.model)).toEqual(['mine', 'cpsam_v2', 'mine'])
    expect(q.models['2'].cellDiameter).toBe(12)
    expect(q.blockSize).toBe(512)
    expect(p.models['0'].model).toBe('cpsam_v2')
  })
  it('reads the form models in pass order, once each', () => {
    expect(formModels(form(['b'], ['a'], ['b'], ['n', 'nuc']))).toEqual(['b', 'a'])
  })
  it('using a model trades places with the one in the form', () => {
    expect(picksAfterUse(['cpsam', 'mine'], 'cpsam', ['cpsam_v2'])).toEqual(['mine', 'cpsam_v2'])
    expect(picksAfterUse(['cpsam'], 'cpsam', ['a', 'b'])).toEqual([])
  })
})

describe('panes', () => {
  const c = (...s: ('running' | 'done')[]): ModelCompare => ({ projectUid: 'p', imageUid: 'i',
    region: { x0: 10, y0: 20, x1: 110, y1: 70, z: 3, t: 1 }, panes: s.map(state => ({ model: 'm', state })) })
  it('counts progress', () => {
    expect(compareProgress(c('done', 'running', 'running'))).toBe('Previewing 2 of 3 models…')
    expect(compareProgress(c('done', 'done'))).toBe('')
  })
  it('a reply without outlines is a failure, not zero cells', () => {
    expect(paneFromReply('m', null).state).toBe('failed')
    expect(paneFromReply('m', { cells: 0, paths: { same: '', extra: '', missing: '' } })).toMatchObject({ state: 'done', cells: 0 })
  })
  it('outlines apply to their own plane and timepoint', () => {
    expect(outlinesApply(c('done'), 3, 1)).toBe(true)
    expect(outlinesApply(c('done'), 4, 1)).toBe(false)
    expect(outlinesApply(c('done'), 3, 2)).toBe(false)
  })
  it('the matrix maps the region corners onto the canvas, turned views included', () => {
    const r = c('done').region
    expect(regionMatrix(r, { x: 5, y: 6 }, { x: 205, y: 6 }, { x: 5, y: 106 })).toBe('matrix(2 0 0 2 5 6)')
    expect(regionMatrix(r, { x: 5, y: 6 }, { x: 5, y: 206 }, { x: -95, y: 6 })).toBe('matrix(0 2 -2 0 5 6)')
  })
  it('a pane event lands on the same spot of the canvas', () => {
    const e = { clientX: 530, clientY: 90, deltaY: 3, shiftKey: true, preventDefault() {}, stopPropagation() {} } as unknown as WheelEvent
    const got = onCanvas(e, { left: 500, top: 40 } as DOMRect, { left: 0, top: 40 } as DOMRect)
    expect([got.clientX, got.clientY, got.deltaY, got.shiftKey]).toEqual([30, 90, 3, true])
  })
})
