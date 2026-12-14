// The agent's Plot spec (`<name>.plot.json`, docs/todo/SCRATCH_VIEWS_PLAN.md → S2): an Observable Plot
// subset with every function-valued part taken out, checked against ONE whitelist
// (`scratchPlotSpec.json`, which the kernel's `save_plot` checks too) and interpreted into `Plot.*`
// calls. Pure: the Vue host (`ScratchPlotBody.vue`) only sizes, themes and draws what this builds.
//
// Shape:
//   { "version": 1, "title"?: str, "data": [ {col: value, …}, … ],
//     "marks": [ { "mark": "dot", "options": { "x": "col", "fill": "col", … },
//                  "transform"?: { "name": "binX", "outputs": { "y": "count" }, "options": { … } } } ],
//     "x"?: { scale options }, "y"?: …, "color"?: …, "grid"?: bool, "margin*"?: number }
//
// A string option is a column name or a constant (Plot's own rule: a CSS colour is a constant).
// Values are JSON scalars or arrays of them; nothing is evaluated.

import * as Plot from '@observablehq/plot'
import REGISTRY from './scratchPlotSpec.json'
import { POPULATION_PALETTE } from './plot'

export type Scalar = string | number | boolean | null
export type Row = Record<string, Scalar>
export interface SpecTransform { name: string; outputs?: Record<string, string>; options?: Record<string, unknown> }
export interface SpecMark { mark: string; options?: Record<string, unknown>; transform?: SpecTransform }
export interface ScratchPlotSpec {
  version?: number
  title?: string; subtitle?: string; caption?: string
  data: Row[]
  marks: SpecMark[]
  [scale: string]: unknown
}

export const SCRATCH_PLOT_MAX_ROWS: number = REGISTRY.maxRows
const MARKS = new Set(REGISTRY.marks)
const TOP = new Set(REGISTRY.topKeys)
const SCALES = new Set(REGISTRY.scales)
const SCALE_KEYS = new Set(REGISTRY.scaleKeys)
const MARK_KEYS = new Set(REGISTRY.markKeys)
const TRANSFORMS = REGISTRY.transforms as Record<string, 'outputs' | 'options'>
const TRANSFORM_KEYS = new Set(REGISTRY.transformKeys)
const REDUCERS = new Set(REGISTRY.reducers)

const isScalar = (v: unknown): v is Scalar =>
  v === null || ['string', 'number', 'boolean'].includes(typeof v)
const isPlain = (v: unknown): v is Record<string, unknown> =>
  typeof v === 'object' && v !== null && !Array.isArray(v)
// a value an option may hold: a scalar, or a flat list of scalars (a domain, a range, a dash pattern)
const isValue = (v: unknown): boolean => isScalar(v) || (Array.isArray(v) && v.every(isScalar))

function checkKeys(where: string, obj: Record<string, unknown>, allowed: Set<string>, errs: string[]) {
  for (const [k, v] of Object.entries(obj)) {
    if (!allowed.has(k)) errs.push(`${where}: "${k}" is not an allowed option`)
    else if (!isValue(v)) errs.push(`${where}.${k}: must be a number, text, true/false or a list of them`)
  }
}

/** Every reason the spec is refused, in the order found; empty = it may be drawn. */
export function validateScratchPlot(spec: unknown): string[] {
  const errs: string[] = []
  if (!isPlain(spec)) return ['the spec must be a JSON object']
  for (const k of Object.keys(spec)) if (!TOP.has(k)) errs.push(`"${k}" is not an allowed top-level key`)
  if (spec.version !== undefined && spec.version !== REGISTRY.version)
    errs.push(`version ${String(spec.version)} is not supported (this is version ${REGISTRY.version})`)
  for (const k of ['title', 'subtitle', 'caption'])
    if (spec[k] !== undefined && typeof spec[k] !== 'string') errs.push(`${k}: must be text`)
  for (const k of ['grid']) if (spec[k] !== undefined && typeof spec[k] !== 'boolean') errs.push(`${k}: must be true/false`)
  for (const k of ['marginLeft', 'marginRight', 'marginTop', 'marginBottom', 'aspectRatio'])
    if (spec[k] !== undefined && typeof spec[k] !== 'number') errs.push(`${k}: must be a number`)

  const data = spec.data
  if (!Array.isArray(data)) errs.push('data: must be a list of rows ({column: value})')
  else {
    if (data.length > SCRATCH_PLOT_MAX_ROWS)
      errs.push(`data: ${data.length} rows is over the ${SCRATCH_PLOT_MAX_ROWS} cap; bin it (binX, hexbin, density) or save a PNG`)
    const bad = data.findIndex(r => !isPlain(r) || !Object.values(r).every(isScalar))
    if (bad >= 0) errs.push(`data[${bad}]: a row must map column names to numbers, text, true/false or null`)
  }

  for (const s of SCALES) {
    const o = spec[s]
    if (o === undefined) continue
    if (!isPlain(o)) { errs.push(`${s}: must be an object of scale options`); continue }
    checkKeys(s, o, SCALE_KEYS, errs)
  }

  if (!Array.isArray(spec.marks) || !spec.marks.length) errs.push('marks: must be a non-empty list')
  else spec.marks.forEach((m: unknown, i: number) => {
    const at = `marks[${i}]`
    if (!isPlain(m)) { errs.push(`${at}: must be an object`); return }
    for (const k of Object.keys(m)) if (!['mark', 'options', 'transform'].includes(k)) errs.push(`${at}: "${k}" is not allowed`)
    if (typeof m.mark !== 'string' || !MARKS.has(m.mark)) errs.push(`${at}.mark: "${String(m.mark)}" is not an allowed mark`)
    if (m.options !== undefined) {
      if (!isPlain(m.options)) errs.push(`${at}.options: must be an object`)
      else checkKeys(`${at}.options`, m.options, MARK_KEYS, errs)
    }
    const t = m.transform
    if (t === undefined) return
    if (!isPlain(t)) { errs.push(`${at}.transform: must be an object`); return }
    for (const k of Object.keys(t)) if (!['name', 'outputs', 'options'].includes(k)) errs.push(`${at}.transform: "${k}" is not allowed`)
    // own keys only: `constructor` / `__proto__` are on every object's prototype
    const kind = typeof t.name === 'string' && Object.hasOwn(TRANSFORMS, t.name) ? TRANSFORMS[t.name] : undefined
    if (!kind) { errs.push(`${at}.transform.name: "${String(t.name)}" is not an allowed transform`); return }
    if (kind === 'outputs') {
      if (!isPlain(t.outputs) || !Object.keys(t.outputs).length)
        errs.push(`${at}.transform.outputs: ${t.name} needs outputs, e.g. {"y": "count"}`)
      else for (const [ch, red] of Object.entries(t.outputs)) {
        if (!MARK_KEYS.has(ch)) errs.push(`${at}.transform.outputs: "${ch}" is not a channel`)
        if (typeof red !== 'string' || !REDUCERS.has(red)) errs.push(`${at}.transform.outputs.${ch}: "${String(red)}" is not an allowed reducer`)
      }
    } else if (t.outputs !== undefined) errs.push(`${at}.transform: ${t.name} takes no outputs`)
    if (t.options !== undefined) {
      if (!isPlain(t.options)) errs.push(`${at}.transform.options: must be an object`)
      else checkKeys(`${at}.transform.options`, t.options, TRANSFORM_KEYS, errs)
    }
  })
  return errs
}

/** `col` names a column of `data` whose values are text or true/false (nulls aside). */
export function isCategoryColumn(data: Row[], col: unknown): boolean {
  if (typeof col !== 'string') return false
  let seen = false
  for (const r of data) {
    if (!Object.hasOwn(r, col)) continue
    const v = r[col]
    if (v === null) continue
    if (typeof v === 'number') return false
    seen = true
  }
  return seen
}

export interface ScratchPlotLook { width: number; height: number; ink: string; ground: string }

type MarkFn = (data: unknown, options?: Record<string, unknown>) => Plot.Markish
type TransformFn = (a: Record<string, unknown>, b?: Record<string, unknown>) => Record<string, unknown>

/** The `Plot.plot` options for a spec `validateScratchPlot` passed. Throws on one it would refuse. */
export function buildScratchPlot(spec: ScratchPlotSpec, look: ScratchPlotLook): Plot.PlotOptions {
  const errs = validateScratchPlot(spec)
  if (errs.length) throw new Error(errs[0])
  const markFns = Plot as unknown as Record<string, MarkFn>
  const transformFns = Plot as unknown as Record<string, TransformFn>
  const marks = spec.marks.map(m => {
    const opts: Record<string, unknown> = { ...(m.options ?? {}) }
    const t = m.transform
    const channelled: Record<string, unknown> = !t ? opts
      : TRANSFORMS[t.name] === 'outputs'
        ? transformFns[t.name](t.outputs ?? {}, { ...opts, ...(t.options ?? {}) })
        : transformFns[t.name]({ ...opts, ...(t.options ?? {}) })
    // `frame` is drawn from options alone (`Plot.frame(options)`): rows in its first argument would be
    // read as its options
    return m.mark === 'frame' ? (markFns.frame as unknown as (o: Record<string, unknown>) => Plot.Markish)(channelled)
      : markFns[m.mark](spec.data, channelled)
  })
  const scales = Object.fromEntries([...SCALES].filter(s => spec[s] !== undefined).map(s => [s, spec[s]]))
  // the house categorical palette unless the spec names its own scheme or range
  const color = scales.color as Record<string, unknown> | undefined
  if (!color?.scheme && !color?.range && !['linear', 'log', 'sqrt', 'pow', 'symlog', 'diverging', 'sequential', 'quantize', 'quantile', 'threshold']
    .includes(String(color?.type ?? ''))) {
    // only for a column of categories: a numeric column keeps Plot's sequential ramp, and a constant
    // (a CSS colour, not a column) uses no scale
    if (spec.marks.some(m => ['fill', 'stroke'].some(k => isCategoryColumn(spec.data, m.options?.[k]))))
      scales.color = { ...(color ?? {}), range: [...POPULATION_PALETTE] }
  }
  const margins = Object.fromEntries(['marginLeft', 'marginRight', 'marginTop', 'marginBottom', 'aspectRatio']
    .filter(k => typeof spec[k] === 'number').map(k => [k, spec[k]]))
  return {
    width: look.width, height: look.height,
    style: { background: look.ground, color: look.ink, fontSize: '11px' },
    ...(spec.title ? { title: spec.title } : {}),
    ...(spec.subtitle ? { subtitle: spec.subtitle } : {}),
    ...(spec.caption ? { caption: spec.caption } : {}),
    ...(typeof spec.grid === 'boolean' ? { grid: spec.grid } : {}),
    ...margins,
    ...scales,
    marks,
  } as Plot.PlotOptions
}
