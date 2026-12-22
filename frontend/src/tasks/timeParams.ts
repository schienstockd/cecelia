// Time params in the form: a `unit: "min"` setting the task runs as frames at each image's interval.
// The run-time rule is Julia's (`time_param_frames`, app/src/tasks/task/time_params.jl); this is its
// form-side twin — the frames read-back beside the field, the slider span at the image's interval, and
// a value saved in frames before the setting was in minutes (`framesKey`) carried to the run as stored.
// docs/MODULES.md → *Time params*; design: docs/todo/TIME_PARAMS_PLAN.md.
import type { ParamDef, ParamValues, TaskDef } from './types'
import { spanAnchorRate, type RateImage } from '../utils/frameDuration'
import { toSeconds } from '../utils/timeAxis'
import { nearestFactor, scaledDefault } from './umRange'

/** The frame interval the `min` defaults and slider spans were tuned at (15 s/frame, intravital 2P). */
export const TIME_REFERENCE_SECONDS = 15

/** Span factors on offer (1-2-5), as for µm. */
const TIME_SCALES = [0.1, 0.2, 0.5, 1, 2, 5, 10, 20, 50] as const

type TimeParam = Pick<ParamDef, 'timeAs' | 'minFrames' | 'maxFrames'>

/** Whole frame intervals in `minutes` at `secs` per frame, rounded down — Julia's `frames_in`. */
export function framesIn(minutes: number, secs: number): number {
  return secs > 0 && minutes > 0 ? Math.floor((minutes * 60) / secs + 1e-9) : 0
}

/** The frames a `min` param runs with — `time_param_frames` for a minutes value: by `timeAs`, then
 *  held to `minFrames` / `maxFrames`. `floored`/`capped` say which bound applied. */
export function timeParamFrames(p: TimeParam, minutes: number, secs: number):
    { frames: number; floored: boolean; capped: boolean } {
  let n = framesIn(minutes, secs)
  n = p.timeAs === 'missed' ? Math.max(n - 1, 0) : p.timeAs === 'points' ? n + 1 : n
  let floored = false, capped = false
  if (p.minFrames !== undefined && n < p.minFrames) { n = p.minFrames; floored = true }
  if (p.maxFrames !== undefined && n > p.maxFrames) { n = p.maxFrames; capped = true }
  return { frames: n, floored, capped }
}

/** The interval an image RUNS at, in seconds — `img_physical_sizes`, which every time param's run reads:
 *  none recorded is 1 min/frame, a missing or unknown unit reads the value as seconds, and 0 stays 0
 *  (every duration is 0 frames). `runFrameSeconds` instead declines (null) on those, which is right
 *  for anchoring a span (`spanAnchorRate`) and wrong for saying what a run measures. */
export function runSeconds(im: RateImage): number {
  const t = im.timeIncrement
  if (t == null || !Number.isFinite(t)) return 60
  return toSeconds(t, im.timeIncrementUnit) ?? t
}

/** The slider-span factor for `min` params: the coarsest recorded interval (`spanAnchorRate`) over the
 *  reference, snapped to 1-2-5. Coarsest, so the span covers a useful range on every movie. */
export function autoTimeScale(images: readonly RateImage[] | undefined): number {
  const rate = spanAnchorRate(images)
  return rate ? nearestFactor(rate.seconds / TIME_REFERENCE_SECONDS, TIME_SCALES) : 1
}

/** The old frame keys an edit of `p` from `before` to `after` retires: its own `framesKey`, and for a
 *  section those of the children whose value changed (an untouched child still runs as stored). */
export function framesKeysOf(p: ParamDef | undefined, before?: unknown, after?: unknown): string[] {
  if (!p) return []
  if (p.type !== 'section') return p.framesKey ? [p.framesKey] : []
  const b = (before ?? {}) as ParamValues, a = (after ?? {}) as ParamValues
  return (p.params ?? []).filter(c => c.framesKey && b[c.key] !== a[c.key]).map(c => c.framesKey as string)
}

/** The old frame values a bag still holds, flat (`heldFrame` per key) — what the form keeps so the
 *  run gets them as stored and the advisory can say so. */
export function heldFrames(def: TaskDef, bag: ParamValues): ParamValues {
  const out: ParamValues = {}
  for (const p of def.params ?? []) {
    for (const c of [p, ...(p.type === 'section' ? p.params ?? [] : [])]) {
      const v = c.framesKey ? heldFrame(bag, c.framesKey) : undefined
      if (v !== undefined) out[c.framesKey as string] = v as ParamValues[string]
    }
  }
  return out
}

/** An old frame value as `time_param_frames` runs it: rounded half to even (Julia's `round`), capped
 *  at `maxFrames`, never floored. */
export function storedFramesRun(p: Pick<ParamDef, 'maxFrames'>, old: number): { frames: number; capped: boolean } {
  const f = Math.floor(old)
  const n = old - f === 0.5 ? (f % 2 === 0 ? f : f + 1) : Math.round(old)
  return p.maxFrames !== undefined && n > p.maxFrames ? { frames: p.maxFrames, capped: true } : { frames: n, capped: false }
}

/** A `framesKey` value in a bag of form or node params: flat, else under any section — the flat one
 *  first, as `_flatten_sections` lifts a section entry only where no flat value exists. */
export function heldFrame(bag: ParamValues | undefined, key: string): unknown {
  if (!bag) return undefined
  if (bag[key] !== undefined) return bag[key]
  for (const v of Object.values(bag)) {
    if (v && typeof v === 'object' && !Array.isArray(v) && (v as ParamValues)[key] !== undefined) return (v as ParamValues)[key]
  }
  return undefined
}

/** An old key's value meaning "the default it had then" — Julia's `OLD_DEFAULT` (time_params.jl). */
export const OLD_DEFAULT = 'old-default'

/** The old value `param` runs from, if the bag holds one: as stored, or its old default — a speed's
 *  (µm per frame) at the µm factor `umScale`, as `_fill_old_frames` resolves it per image. */
export function oldFrameValue(param: { framesKey?: string; framesDefault?: number; unit?: string } | undefined,
                              bag: ParamValues | undefined, umScale: number): number | undefined {
  const held = param?.framesKey ? heldFrame(bag, param.framesKey) : undefined
  if (held !== OLD_DEFAULT) return typeof held === 'number' && Number.isFinite(held) ? held : undefined
  return param?.unit === 'um/min'
    ? scaledDefault({ unit: 'um', type: 'float', min: 1, step: 1 }, param.framesDefault, umScale) as number
    : param?.framesDefault
}

/** A `min` param's value read back as frames at each interval the selected images run at, for the
 *  advisory. */
export function framesReadback(p: TimeParam, minutes: number, images: readonly RateImage[] | undefined):
    { secs: number; frames: number; floored: boolean; capped: boolean }[] {
  const secs = [...new Set((images ?? []).map(runSeconds))].sort((a, b) => a - b)
  return secs.map(s => ({ secs: s, ...timeParamFrames(p, minutes, s) }))
}
