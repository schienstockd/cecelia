import { describe, it, expect } from 'vitest'
import {
  runOutputLabel, taskOutput, taskHandsOn, taskParamsName, taskReads, namesParamsRecord, consumerField, normaliseField, isValueNameNamespace,
} from './taskOutput'
import { previewValueName } from './taskPreview'
import type { TaskDef } from '../tasks/types'
import bayesianTracking from '../../../app/src/tasks/tracking/bayesian_tracking.json'
import branching from '../../../app/src/tasks/segment/branching.json'
import measureLabels from '../../../app/src/tasks/segment/measure_labels.json'
import afCorrect from '../../../app/src/tasks/cleanupImages/af_correct.json'

const def = (over: Partial<TaskDef>): TaskDef => ({
  fun_name: 'x.y', task: 'y', label: 'Y', category: 'x', env: [], params: [], ...over,
})

describe('taskOutput', () => {
  it('reads a FIXED output declared on the def', () => {
    const d = def({ outputValueName: 'smoothed', outputField: 'filepath' })
    expect(taskOutput(d, {})).toEqual({ name: 'smoothed', namespace: 'filepaths' })
  })

  it('a fixed output beats a param — the task always writes there', () => {
    const d = def({
      outputValueName: 'smoothed',
      params: [{ key: 'outputValueName', label: 'n', type: 'text', namespace: 'labels' }],
    })
    expect(taskOutput(d, { outputValueName: 'ignored' })?.name).toBe('smoothed')
  })

  it('reads a user-set param via its declared namespace, whatever the key is called', () => {
    const d = def({
      params: [{ key: 'valueNameSuffix', label: 'n', type: 'valueNameInput', namespace: 'clusters' }],
    })
    expect(taskOutput(d, { valueNameSuffix: 'immune' }))
      .toEqual({ name: 'immune', namespace: 'clusters' })
  })

  it('falls back to the param default when nothing is entered yet', () => {
    const d = def({
      params: [{ key: 'graphSuffix', label: 'n', type: 'valueNameInput',
                 namespace: 'spatialGraphs', default: 'default' }],
    })
    expect(taskOutput(d, {})).toEqual({ name: 'default', namespace: 'spatialGraphs' })
  })

  it('finds a param nested inside a group/section', () => {
    const d = def({
      params: [{ key: 'sec', label: 'S', type: 'section', params: [
        { key: 'statsSuffix', label: 'n', type: 'valueNameInput', namespace: 'stats' },
      ] }],
    })
    expect(taskOutput(d, { statsSuffix: 'contacts' })?.namespace).toBe('stats')
  })

  it('Branching hands on the segmentation it read, not its network', () => {
    const d = branching as unknown as TaskDef
    expect(taskOutput(d, { valueName: 'Tcells', outputValueName: 'skel' })).toEqual({ name: 'skel', namespace: 'branches' })
    for (const outputValueName of ['skel', 'Tcells'])
      expect(taskHandsOn(d, { valueName: 'Tcells', outputValueName })).toEqual({ name: 'Tcells', namespace: 'labels' })
  })

  it('still resolves a pre-registry `outputValueName` param as labels', () => {
    const d = def({ params: [{ key: 'outputValueName', label: 'n', type: 'text' }] })
    expect(taskOutput(d, { outputValueName: 'Tcell' }))
      .toEqual({ name: 'Tcell', namespace: 'labels' })
  })

  it('is null when the task declares no output of its own', () => {
    expect(taskOutput(def({ params: [{ key: 'valueName', label: 'v', type: 'valueNameSelection' }] }), {}))
      .toBeNull()
    expect(taskOutput(undefined, { outputValueName: 'x' })).toBeNull()
  })

  it('ignores an empty string — a cleared field is not an output name', () => {
    const d = def({ params: [{ key: 'outputValueName', label: 'n', type: 'text' }] })
    expect(taskOutput(d, { outputValueName: '' })).toBeNull()
  })

  it('rejects an unknown namespace rather than trusting the spec', () => {
    expect(isValueNameNamespace('labels')).toBe(true)
    expect(isValueNameNamespace('nonsense')).toBe(false)
    const d = def({
      params: [{ key: 'k', label: 'n', type: 'valueNameInput',
                 namespace: 'nonsense' as never, default: 'v' }],
    })
    expect(taskOutput(d, {})).toBeNull()
  })
})

// The name a run's params are remembered under. Julia twin: `task_params_name` (image_model.jl).
describe('taskParamsName', () => {
  const tracking = def({
    writesInto: 'valueName',
    params: [{ key: 'valueName', label: 'Segmentation', type: 'valueNameSelection', default: 'default' }],
  })

  it('is the output name when the task names one', () => {
    const d = def({ params: [{ key: 'outputValueName', label: 'n', type: 'valueNameInput', namespace: 'labels' }] })
    expect(taskParamsName(d, { outputValueName: 'Tcell' })).toBe('Tcell')
  })

  it('is the input a task writes into, when it names no output', () => {
    expect(taskParamsName(tracking, { valueName: 'B' })).toBe('B')
    expect(taskParamsName(tracking, {})).toBe('default')
  })

  it('is null for a task that reads a valueName but declares no writesInto', () => {
    const d = def({ params: [{ key: 'valueName', label: 'i', type: 'valueNameSelection' }] })
    expect(taskParamsName(d, { valueName: 'B' })).toBeNull()
  })
})

// A label correction that re-measures, as the definitions route serves it (both keys `valueName`, no picker
// of its re-measure's: api/test/suite/task_form_and_preview.jl). Julia half: correction_output_name.jl.
describe('a label correction', () => {
  const picker = (key: string) =>
    ({ key, label: key, type: 'valueNameSelection' as const, field: 'labels' as const, default: 'default' })
  const composite = def({
    writesInto: 'valueName', rewritesInPlace: 'valueName', params: [picker('valueName')],
  })
  const bare = def({ rewritesInPlace: 'valueName', params: [picker('valueName')] })
  // the cockpit's params (utils/labelOpsRun.ts), and a chain node's saved while that picker was on its form
  const shapes = [
    { valueName: 'B', labelOps: '[]' },
    { valueName: 'B', labelOps: '[]', outputValueName: 'default', intensityValueName: 'default' },
  ]

  it('makes no output of its own, and is remembered under the set it corrected', () => {
    for (const p of shapes) {
      expect(taskOutput(composite, p)).toBeNull()
      expect(taskParamsName(composite, p)).toBe('B')
    }
  })

  it('restores nothing when the set to correct is picked: its record holds edits already applied', () => {
    for (const key of ['valueName', 'outputValueName']) expect(namesParamsRecord(composite, key)).toBe(false)
  })

  it('is labelled by the set it corrected, any other run by its output', () => {
    for (const p of shapes) expect(runOutputLabel(composite, p)).toBe('B')
    expect(runOutputLabel(undefined, { valueName: 'A', outputValueName: 'B' })).toBe('B')
    expect(runOutputLabel(undefined, { valueName: 'A' })).toBe('')
  })

  it('hands the corrected set to the next step of a chain', () => {
    for (const p of shapes) expect(taskHandsOn(composite, p)).toEqual({ name: 'B', namespace: 'labels' })
    expect(taskHandsOn(bare, { valueName: 'B' })).toEqual({ name: 'B', namespace: 'labels' })
  })

  it('does not read the label set its unused picker names', () => {
    for (const p of shapes) expect(taskReads(composite, p)).toEqual([{ name: 'B', ns: 'labels' }])
  })

  it('on its own is remembered under nothing, and a measure alone still answers its picker', () => {
    expect(taskParamsName(bare, { valueName: 'B' })).toBeNull()
    const measure = def({ writesInto: 'outputValueName', params: [picker('outputValueName')] })
    expect(taskOutput(measure, { outputValueName: 'B' })?.name).toBe('B')
    expect(taskHandsOn(def({ writesInto: 'valueName', params: [picker('valueName')] }), { valueName: 'B' })).toBeNull()
  })
})

describe('namesParamsRecord', () => {
  it('is true for the output-naming param and the writesInto input, false otherwise', () => {
    const seg = def({ params: [
      { key: 'valueName', label: 'i', type: 'valueNameSelection' },
      { key: 'outputValueName', label: 'n', type: 'valueNameInput', namespace: 'labels' },
    ] })
    expect(namesParamsRecord(seg, 'outputValueName')).toBe(true)
    // picking the INPUT image of a segmentation must not load the record of a label set that shares its name
    expect(namesParamsRecord(seg, 'valueName')).toBe(false)
    expect(namesParamsRecord(seg, 'version')).toBe(false)
    const tracking = def({ writesInto: 'valueName',
      params: [{ key: 'valueName', label: 's', type: 'valueNameSelection' }] })
    expect(namesParamsRecord(tracking, 'valueName')).toBe(true)
  })
})

describe('consumerField', () => {
  it('maps the namespaces a consumer param can read', () => {
    expect(consumerField('labels')).toBe('labels')
    expect(consumerField('filepaths')).toBe('filepaths')
    expect(consumerField('spatialGraphs')).toBe('spatialGraphs')
  })

  it('maps the suffix namespaces to the payload fields they are listed under', () => {
    // deliberately named nothing like the namespace — the payload field is where the frontend READS
    // names from, which is a different vocabulary to what a task WRITES into
    expect(consumerField('stats')).toBe('statsSuffixes')
    expect(consumerField('clusters')).toBe('clusterSuffixes')
    expect(consumerField('regions')).toBe('regionSuffixes')
  })

  it('reports null for a namespace no IMAGE field can name', () => {
    // `models` is the global vault, so its suggestions arrive as injected spec options instead;
    // the rest name nothing a task writes through a valueNameInput today. The old `normField`
    // collapsed all of these to 'filepath', which would prefill an image-version picker with a
    // cluster suffix.
    for (const ns of ['models', 'tracks', 'branches', 'obsCols'] as const)
      expect(consumerField(ns)).toBeNull()
  })
})

describe('normaliseField — the singular/plural trap', () => {
  // Two spellings are already on disk and differ by one letter: consumer params say
  // `field: "filepaths"`, a fixed output says `outputField: "filepath"`. Compared raw they never
  // match, and the chain propagation silently does nothing.
  it('collapses both spellings of the image-version field', () => {
    expect(normaliseField('filepaths')).toBe('filepaths')
    expect(normaliseField('filepath')).toBe('filepaths')
  })

  it('passes the suffix fields through', () => {
    for (const f of ['statsSuffixes', 'clusterSuffixes', 'regionSuffixes'] as const)
      expect(normaliseField(f)).toBe(f)
  })

  it('treats an absent field as the image-version field, like paramValues does', () => {
    expect(normaliseField(undefined)).toBe('filepaths')
    expect(normaliseField(null)).toBe('filepaths')
  })

  it('passes the other two through', () => {
    expect(normaliseField('labels')).toBe('labels')
    expect(normaliseField('spatialGraphs')).toBe('spatialGraphs')
  })

  it('round-trips against consumerField, so a producer and a consumer can be compared', () => {
    for (const ns of ['labels', 'filepaths', 'spatialGraphs',
                      'stats', 'clusters', 'regions'] as const) {
      const f = consumerField(ns)
      expect(f).not.toBeNull()
      expect(normaliseField(f)).toBe(f)
    }
  })
})

describe('previewValueName still answers its own question', () => {
  // The preview layer stem is NOT "the task's output" — it falls back to the INPUT version for a task
  // with no output of its own, and must always be a string. Delegating the shared half must not
  // change either property. (Ported from taskPreview.test.ts, which pins the same cases.)
  const cellpose = def({ params: [{ key: 'outputValueName', label: 'n', type: 'text' }] })
  const afCorrect = def({ params: [{ key: 'valueName', label: 'v', type: 'valueNameSelection' }] })

  it('prefers the output name when the task has one', () => {
    expect(previewValueName(cellpose, { valueName: 'corrected', outputValueName: 'Tcell' }))
      .toBe('Tcell')
  })

  it('falls back to the input version for a task with no output name', () => {
    expect(previewValueName(afCorrect, { valueName: 'corrected' })).toBe('corrected')
  })

  it('falls back to "default" rather than returning empty', () => {
    expect(previewValueName(afCorrect, {})).toBe('default')
    expect(previewValueName(cellpose, { outputValueName: '' })).toBe('default')
  })
})

// The Julia twin is `run_inputs`; the expected reads are what it recorded in a real run log
// (`inputs` of tracking.bayesian_tracking / segment.cellposeMeasure runs) for these same params.
describe('taskReads — what a run reads, as run_inputs records it', () => {
  it('tracking reads its label set', () => {
    expect(taskReads(bayesianTracking as unknown as TaskDef, { valueName: 'B' }))
      .toEqual([{ name: 'B', ns: 'labels' }])
  })
  it('an image-version picker reads ns "" and a labels field reads the label set', () => {
    expect(taskReads(measureLabels as unknown as TaskDef, { outputValueName: 'B', intensityValueName: 'afCorrected' }))
      .toEqual([{ name: 'B', ns: 'labels' }, { name: 'afCorrected', ns: '' }])
  })
  it('falls back to the spec default, and skips an empty picker', () => {
    expect(taskReads(afCorrect as unknown as TaskDef, {})).toEqual([{ name: 'default', ns: '' }])
    expect(taskReads(afCorrect as unknown as TaskDef, { valueName: '' })).toEqual([])
  })
  it('a writing param (namespace) is not a read; groups and multi-selects are walked', () => {
    const d = def({ params: [
      { key: 'out', type: 'valueNameInput', namespace: 'labels', label: '', tip: '' },
      { key: 'g', type: 'group', label: '', tip: '', params: [
        { key: 'vn', type: 'valueNameSelection', field: 'labels', label: '', tip: '' }] },
      { key: 'many', type: 'valueNameSelection', multiple: true, label: '', tip: '' },
    ] } as Partial<TaskDef>)
    expect(taskReads(d, { out: 'X', g: [{ vn: 'A' }, { vn: 'A' }], many: ['v1', 'v2'] }))
      .toEqual([{ name: 'A', ns: 'labels' }, { name: 'v1', ns: '' }, { name: 'v2', ns: '' }])
  })
})
