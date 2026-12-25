// Comparing segmentation models in the task preview: same settings, same region, one model swapped in
// at a time. Pure logic — the requests live in `stores/taskPreview.ts`, the drawing in
// `components/viewerWindow/VwCompare*.vue`. How it works: docs/UI.md → *Comparing models in the preview*.

import { groupOrderKeys } from '../tasks/paramValues'
import type { ParamDef, TaskDef } from '../tasks/types'

export interface CompareOption { value: string; label: string }

/** One model's result on the region. `paths` are SVG paths in image pixels, from the region's corner. */
export interface ComparePane {
  /** the model's name; for the reference with several passes, all of them */
  model: string
  /** what the picker calls it */
  label?: string
  state: 'running' | 'done' | 'failed'
  /** why it failed: short on the pane, detail on hover */
  error?: string
  errorDetail?: string
  errorCode?: string
  cells?: number
  /** median equivalent diameter, in `unit` */
  medianDiameter?: number | null
  unit?: string
  /** cells the reference does not have / the reference's cells this one lacks */
  extra?: number
  missing?: number
  paths?: { same: string; extra: string; missing: string }
}

export interface CompareRegion { x0: number; y0: number; x1: number; y1: number; z: number; t: number }

/** The comparison on screen. The first pane is the model in the form; the others are matched to it. */
export interface ModelCompare {
  projectUid: string
  imageUid: string
  region: CompareRegion
  panes: ComparePane[]
}

/** What the viewer asks of the form: take this model, or stop comparing. */
export interface CompareAction { kind: 'use' | 'close'; model?: string; updateId: number }

/** Most models compared at once, the form's included: past it the panes are too narrow to judge. */
export const COMPARE_MAX = 4

type Entry = Record<string, unknown>
type Models = Record<string, Entry>
const modelsOf = (params: Record<string, unknown> | null): Models =>
  params?.models && typeof params.models === 'object' ? params.models as Models : {}
/** A pass that makes the base mask; the preview runs only these (`preview_worker._base_groups`). */
const isBase = (e: Entry | undefined) => !e?.matchAs || e.matchAs === 'base'

/** The model passes a run would make, in run order: a pass switched off in the order chips is not one. */
export function modelPasses(params: Record<string, unknown> | null): Entry[] {
  const m = modelsOf(params)
  return groupOrderKeys(m, params?.modelsOrder).map(k => m[k])
}
export const basePasses = (params: Record<string, unknown> | null) => modelPasses(params).filter(isBase)

function modelParam(def: TaskDef | null | undefined): ParamDef | undefined {
  return def?.params?.find(p => p.key === 'models')?.params?.find(p => p.key === 'model')
}

/** The distinct models the form's base passes use, in run order. */
export function formModels(params: Record<string, unknown> | null): string[] {
  return [...new Set(basePasses(params).map(e => String(e.model ?? '')).filter(Boolean))]
}

/** The environments one preview worker covers: the DINO env also runs the other cellpose 4 models
 *  (`preview_py_env` in `segment/cellpose.jl`). */
const workerOf = (backend: string | undefined) => backend === 'dino' ? 'v4' : backend

/** Models the task can be previewed with next to the form's: installed, and run by the same preview
 *  worker, because switching restarts it. Empty when the task has no model picker or the form no
 *  model yet. */
export function compareOptions(def: TaskDef | null | undefined, params: Record<string, unknown> | null): CompareOption[] {
  const inForm = formModels(params)
  const opts = modelParam(def)?.options ?? []
  if (!inForm.length) return []
  const worker = workerOf(opts.find(o => o.value === inForm[0])?.backend)
  return opts.filter(o => o.value !== '' && o.installed !== false && workerOf(o.backend) === worker
      && !(inForm.length === 1 && o.value === inForm[0]))
    .map(({ value, label }) => ({ value, label }))
}

/** What the picker calls each model, by value. */
export function modelLabels(def: TaskDef | null | undefined): Record<string, string> {
  return Object.fromEntries((modelParam(def)?.options ?? []).map(o => [String(o.value), o.label]))
}

/** The named source the picker's options come from (`optionsFrom`). */
export const modelSource = (def: TaskDef | null | undefined) => modelParam(def)?.optionsFrom

/** The ticked models that will run: still offered, and within the limit. */
export function comparedModels(picked: string[], options: CompareOption[]): string[] {
  return options.map(o => o.value).filter(v => picked.includes(v)).slice(0, COMPARE_MAX - 1)
}

/** The params with every base pass on `model`, everything else untouched. A nucleus pass keeps its
 *  own, and so does a pass switched off in the order chips: it was not part of the comparison. */
export function withModel<T extends Record<string, unknown>>(params: T, model: string): T {
  const m = modelsOf(params), runs = groupOrderKeys(m, params.modelsOrder)
  const models = Object.fromEntries(Object.entries(m)
    .map(([k, e]) => [k, isBase(e) && runs.includes(k) ? { ...e, model } : e]))
  return { ...params, models }
}

/** The picks after "Use this model": the one now in the form is no longer a pick, and the one it
 *  replaced becomes one, so the same models stay on screen. */
export function picksAfterUse(picked: string[], used: string, before: string[]): string[] {
  const out = picked.filter(m => m !== used)
  return before.length === 1 && !out.includes(before[0]) ? [...out, before[0]] : out
}

/** A finished reply → the pane. */
export function paneFromReply(model: string, c: Partial<ComparePane> | null | undefined): ComparePane {
  if (!c?.paths) return { model, state: 'failed', error: 'No result' }
  return { model, state: 'done', cells: c.cells ?? 0, medianDiameter: c.medianDiameter ?? null, unit: c.unit,
           extra: c.extra ?? 0, missing: c.missing ?? 0, paths: c.paths }
}

/** "Previewing 2 of 3 models…" while a comparison runs, else ''. */
export function compareProgress(c: ModelCompare | null): string {
  if (!c) return ''
  const left = c.panes.filter(p => p.state === 'running').length
  return left ? `Previewing ${c.panes.length - left + 1} of ${c.panes.length} models…` : ''
}

export const cellsLabel = (n: number | undefined) => `${n ?? 0} ${n === 1 ? 'cell' : 'cells'}`

export function sizeLabel(p: ComparePane): string {
  return p.medianDiameter == null ? '' : `median ${p.medianDiameter.toFixed(1)} ${p.unit ?? 'px'}`
}

/** Outlines belong to one plane of one timepoint; anywhere else they would sit on the wrong cells. */
export const outlinesApply = (c: ModelCompare, z: number, t: number) => c.region.z === z && c.region.t === t

/** The SVG matrix that puts a region's pixel coordinates on the canvas, from the region's corners there:
 *  its origin, its far end along x, and its far end along y (so a turned view works too). */
export function regionMatrix(
  r: CompareRegion, o: { x: number; y: number }, ax: { x: number; y: number }, ay: { x: number; y: number },
): string {
  const w = Math.max(1, r.x1 - r.x0), h = Math.max(1, r.y1 - r.y0)
  return `matrix(${[(ax.x - o.x) / w, (ax.y - o.y) / w, (ay.x - o.x) / h, (ay.y - o.y) / h, o.x, o.y].join(' ')})`
}

/** A pointer or wheel event on a mirrored pane as the canvas's own handlers would get it: the same spot
 *  on the canvas. A plain object, because a real event's coordinates cannot be rewritten. */
export function onCanvas<E extends PointerEvent | WheelEvent>(e: E, pane: DOMRect, canvas: DOMRect): E {
  const p = e as unknown as PointerEvent & WheelEvent
  return {
    clientX: e.clientX - pane.left + canvas.left, clientY: e.clientY - pane.top + canvas.top,
    shiftKey: e.shiftKey, altKey: e.altKey, ctrlKey: e.ctrlKey, metaKey: e.metaKey,
    button: e.button, buttons: e.buttons, pointerId: p.pointerId, deltaY: p.deltaY, deltaX: p.deltaX,
    deltaMode: p.deltaMode, target: e.currentTarget, currentTarget: e.currentTarget,
    preventDefault: () => e.preventDefault(), stopPropagation: () => e.stopPropagation(),
  } as unknown as E
}
