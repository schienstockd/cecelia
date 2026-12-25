// Image-aware slider ranges for µm task params.
//
// A spec's `min`/`max`/`step` for a length were picked on intravital 2P data (~0.3–1 µm/px, cells
// ~10 µm). On finer data — SIM at 0.04 µm/px, objects of 0.2–0.7 µm — the whole useful span sits in
// the slider's first step and its floor (`windowSize` ≥ 5 µm, `rMax` ≥ 10 µm) is above it. One rule,
// by role, for every param whose spec declares `unit: "um"` (a length) or `"um2"` (an area): the range
// is scaled by a factor derived from the selected images' pixel size, or one the user picks. Nothing
// task-specific lives here. The spec range is the reference range at ×1; the server checks a unit
// param only for sign (`_validate_leaf`), so a value typed outside the slider still runs.
//
// See docs/MODULES.md → *Length params (`unit`)*.
import type { ParamDef } from './types'
import type { CciaImage } from '../stores/project'
import { calibratedPixelSizesUm } from '../utils/physicalSize'
import { niceStep } from '../utils/niceStep'

/** µm/px the µm defaults and ranges were tuned at (the low end of the intravital 2P data: zolIMa at
 *  0.33 µm/px). An image at or above it gets ×1; finer images scale down. */
export const UM_REFERENCE_PX = 0.3

/** The factors on offer, coarse → fine (1-2-5 steps so a scaled range reads as round numbers). */
export const UM_SCALES = [5, 2, 1, 0.5, 0.2, 0.1, 0.05, 0.02, 0.01] as const

export type UmUnit = 'um' | 'um2'

export function isUmParam(p: Pick<ParamDef, 'unit' | 'type'>): boolean {
  return (p.unit === 'um' || p.unit === 'um2') && (p.type === 'int' || p.type === 'float')
}

/** Any unit role — a length, an area, a duration (`min`) or a speed (`um/min`): its spec range is a
 *  slider span, so only the sign is a bound (`badLength`, the server's `_is_unit_param`). Default
 *  scaling stays µm-only (`isUmParam`): a duration or a speed means the same at any pixel size. */
export function isUnitParam(p: Pick<ParamDef, 'unit' | 'type'>): boolean {
  return isUmParam(p) || ((p.unit === 'min' || p.unit === 'um/min') && (p.type === 'int' || p.type === 'float'))
}

/** Is `v` a value a length param refuses? Only the sign is a bound: < 0, or ≤ 0 when the spec's floor
 *  is above 0 (there 0 means nothing, not "off"). The one frontend copy of `_validate_range`'s rule. */
export function badLength(p: Pick<ParamDef, 'min' | 'hardMin' | 'hardMax'>, v: number): boolean {
  if (p.hardMin !== undefined && v < p.hardMin) return true
  if (p.hardMax !== undefined && v > p.hardMax) return true
  return (p.min ?? 0) > 0 ? v <= 0 : v < 0
}

/** The nearest value `badLength` accepts — `_clamp_to_range` (validate.jl) for a length. */
export function clampLength(p: Pick<ParamDef, 'min' | 'hardMin' | 'hardMax'>, v: number): number {
  if (p.hardMin !== undefined && v < p.hardMin) return p.hardMin
  if (p.hardMax !== undefined && v > p.hardMax) return p.hardMax
  return badLength(p, v) ? Math.max(p.min ?? 0, 0) : v
}

/** The finest calibrated pixel size across the images (µm/px), and how many images carry one.
 *  Finest, not first: the finest image is the one the ×1 range is useless for, and a coarser image in
 *  the same batch can still type its value. Uncalibrated images are skipped. */
export function finestPixelUm(images: Pick<CciaImage, 'physicalSizeX' | 'physicalSizeUnit'>[] | undefined):
    { um: number; calibrated: number; distinct: boolean } | null {
  const sizes = calibratedPixelSizesUm(images)
  if (!sizes.length) return null
  const um = Math.min(...sizes)
  return { um, calibrated: sizes.length, distinct: sizes.some(v => Math.abs(v - um) > um * 1e-3) }
}

/** The factor a pixel size earns: 1 at or above the reference, else the nearest `UM_SCALES` entry
 *  (log distance) to `px / UM_REFERENCE_PX`. Never above 1 — coarse data keeps the spec range,
 *  because cells do not get bigger when the pixels do. */
export function autoUmScale(pxUm: number | null | undefined): number {
  if (pxUm == null || !(pxUm > 0) || pxUm >= UM_REFERENCE_PX) return 1
  return nearestFactor(pxUm / UM_REFERENCE_PX, UM_SCALES.filter(s => s <= 1))
}

/** The µm factor a form shows and runs its defaults at: the one it is told, else its images'. */
export function formUmScale(ctx: { umScale?: number; images?: Parameters<typeof finestPixelUm>[0] } | undefined): number {
  return ctx?.umScale ?? autoUmScale(finestPixelUm(ctx?.images)?.um)
}

/** The entry of `factors` nearest `ratio` on a log scale (1 when none is nearer) — the 1-2-5 snap a
 *  span factor takes, for µm (`autoUmScale`) and minutes (`timeParams.autoTimeScale`). */
export function nearestFactor(ratio: number, factors: readonly number[]): number {
  const want = Math.log10(ratio)
  let best = 1
  for (const s of factors) {
    if (Math.abs(Math.log10(s) - want) < Math.abs(Math.log10(best) - want)) best = s
  }
  return best
}

/** Snap to a multiple of `step`, without float residue (0.1 × 3 = 0.30000000000000004). */
function onStep(x: number, step: number): number {
  const decimals = Math.max(0, -Math.floor(Math.log10(step)) + 1)
  return +(Math.round(x / step) * step).toFixed(decimals)
}

export interface SliderRange { min: number; max: number; step: number }

/** The slider range for a param at `scale`: the spec's own range for a param without a unit (or at
 *  ×1); otherwise min/max × scale (× scale² for an area) and the step rounded to a 1-2-5 value. An int
 *  param keeps whole-number positions. */
export function umSliderRange(p: Pick<ParamDef, 'unit' | 'type' | 'min' | 'max' | 'step' | 'hardMin' | 'hardMax'>,
                              scale: number): SliderRange {
  const base: SliderRange = {
    min: p.min ?? 0,
    max: p.max ?? 100,
    step: p.step ?? (p.type === 'int' ? 1 : 0.01),
  }
  // a duration's span scales too, by the interval factor its caller passes (`autoTimeScale`)
  if (!(isUmParam(p) || p.unit === 'min') || scale === 1 || !(scale > 0)) return base
  const k = p.unit === 'um2' ? scale * scale : scale
  const step = scaledStep(p, k)
  let min = p.type === 'int' ? Math.floor(base.min * k) : onStep(base.min * k, step)
  let max = p.type === 'int' ? Math.ceil(base.max * k) : onStep(base.max * k, step)
  // the tool's own limits hold at any scale (`hardMin` / `hardMax`)
  if (p.hardMin !== undefined) min = Math.max(min, p.hardMin)
  if (p.hardMax !== undefined) max = Math.min(max, p.hardMax)
  if (max <= min) max = min + step
  return { min, max, step }
}

/** The slider step at factor `k` (already squared for an area): the 1-2-5 at or above the spec step
 *  × k; the input trimmed first, or 0.1² = 0.010000000000000002 rounds up to 0.02. */
function scaledStep(p: Pick<ParamDef, 'type' | 'step'>, k: number): number {
  const step = +niceStep(+((p.step ?? (p.type === 'int' ? 1 : 0.01)) * k).toPrecision(9)).toPrecision(6)
  return p.type === 'int' ? Math.max(1, Math.round(step)) : step
}

/**
 * A param's default at `scale` — the value a form or a headless run fills in when nothing was set.
 * A `unit` param's spec default was tuned at ×1 like its range, so it scales with it: × scale (× scale²
 * for an area), on the scaled slider step, never rounded to 0 from a positive default, inside
 * `hardMin`/`hardMax`. Anything else is the spec default unchanged. Cellpose diameter 10 µm on SIM
 * (×0.1) → 1 µm. The Julia twin is `_scaled_default` (tasks/task/um_scale.jl); both are pinned to
 * `app/test/fixtures/um_scaled_defaults.json`.
 */
export function scaledDefault(p: Pick<ParamDef, 'unit' | 'type' | 'step' | 'min' | 'hardMin' | 'hardMax'>,
                              v: unknown, scale: number): unknown {
  if (!isUmParam(p) || typeof v !== 'number' || !Number.isFinite(v) || scale === 1 || !(scale > 0)) return v
  const k = p.unit === 'um2' ? scale * scale : scale
  const step = scaledStep(p, k)
  const raw = v * k
  let out = p.type === 'int' ? Math.round(raw) : onStep(raw, step)
  if (raw > 0 && out <= 0) out = p.type === 'int' ? 1 : step
  return clampLength(p, out)
}

/** "×0.1" — the factor as the form shows it. */
export function umScaleLabel(scale: number): string {
  return `×${+scale.toPrecision(3)}`
}

/** Does the form hold a `unit` param anywhere (sections and groups included)? */
export function hasUmParam(params: ParamDef[] | undefined): boolean {
  return (params ?? []).some(p => isUmParam(p) || hasUmParam(p.params))
}

/** The scale-control tooltip: what auto picked and from what. */
export function umAutoReason(images: Parameters<typeof finestPixelUm>[0]): string {
  const f = finestPixelUm(images)
  if (!f) return 'No pixel size on the selected images'
  const px = `${+f.um.toPrecision(3)} µm pixels`
  return f.distinct ? `From the finest selected image: ${px}` : `From ${px}`
}

/** Per-project storage key for a picked factor (absent = auto). */
export function umScaleKey(projectUid: string): string {
  return `cc.umScale.${projectUid}`
}

/** A stored factor, or null (auto) for anything that is not one on offer. */
export function parseUmScale(raw: string | null | undefined): number | null {
  const n = Number(raw)
  return raw != null && raw !== '' && (UM_SCALES as readonly number[]).includes(n) ? n : null
}
