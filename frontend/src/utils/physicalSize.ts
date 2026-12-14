import { toSeconds } from './timeAxis'   // ONE time-unit conversion, shared with the time axis
// Pixel-size / calibration + timing formatting — the same short readout used by ImageTable's
// calibration cell and by the metadata modal's Dimensions section. Extracted here so both surfaces
// render the same "0.346 µm" instead of one carrying `0.3459441507762987 micrometer`, and "30.26 s"
// instead of "30.26second" (no space) or "30.26 second" (long form).

/**
 * Normalise an OME unit name to a display symbol. OME sometimes spells the micron out
 * (`micrometer` / `micrometre` / `microns`) — the calibration readouts need a symbol that fits a
 * cell, so those variants collapse to `µm`. Any other unit is kept verbatim: an image calibrated
 * in nm is rare, and silently mislabelling it would be worse than the extra character.
 */
export function shortUnit(u: string | null | undefined): string {
  if (!u) return 'µm'
  return /^micro(meter|metre|n)s?$/i.test(u) ? 'µm' : u
}

/**
 * Trim to 3 decimals AND strip trailing zeros: `0.3459441507762987` → `0.346`, `1.5` → `1.5`,
 * `2` → `2`. The zero-strip is what keeps a round number reading as `1` instead of `1.000`.
 */
export function fmtNum(n: number): string {
  return Number(n.toFixed(3)).toString()
}

/**
 * `"<n> <unit>"` with n trimmed and unit shortened, or `fallback` when n is null/undefined.
 * Default fallback is the em dash the modal already uses for absent values.
 */
export function formatPhysicalSize(n: number | null | undefined,
                                   unit: string | null | undefined,
                                   fallback = '—'): string {
  if (n === null || n === undefined) return fallback
  return `${fmtNum(n)} ${shortUnit(unit)}`
}

/**
 * Time-unit shortening — OME writes the long forms (`second` / `millisecond` / `minute` / `hour`)
 * but the readouts want a symbol (`s` / `ms` / `min` / `h`). A missing unit reads as `s`, matching
 * `frameDuration.ts` which treats an absent OME unit as seconds. Anything unrecognised is passed
 * through verbatim — same reasoning as `shortUnit`: mislabelling is worse than an extra character.
 */
export function shortTimeUnit(u: string | null | undefined): string {
  if (!u) return 's'
  const s = u.toLowerCase()
  if (s === 'second' || s === 'seconds' || s === 'sec' || s === 's') return 's'
  if (s === 'millisecond' || s === 'milliseconds' || s === 'ms') return 'ms'
  if (s === 'minute' || s === 'minutes' || s === 'min') return 'min'
  if (s === 'hour' || s === 'hours' || s === 'h' || s === 'hr') return 'h'
  return u
}

/**
 * `"<n> <shortTimeUnit>"` for a frame interval, or `fallback` when n is null/undefined.
 */
export function formatTimeIncrement(n: number | null | undefined,
                                    unit: string | null | undefined,
                                    fallback = '—'): string {
  if (n === null || n === undefined) return fallback
  return `${fmtNum(n)} ${shortTimeUnit(unit)}`
}

/** µm per stored length unit — mirrors `length_unit_um` (app/src/model/image.jl) and
 *  `cecelia.utils.units`. No unit → µm assumed; an unknown unit → 1 (shown as-is elsewhere). */
const UM_PER: Record<string, number> = {
  um: 1, 'µm': 1, micrometer: 1, micrometre: 1, micron: 1, microns: 1,
  nm: 1e-3, nanometer: 1e-3, nanometre: 1e-3, mm: 1e3, millimeter: 1e3, millimetre: 1e3,
}
export function pixelSizeUm(n: number | null | undefined, unit: string | null | undefined): number | null {
  if (n == null || !Number.isFinite(n)) return null
  return n * (unit ? (UM_PER[unit.trim().toLowerCase()] ?? 1) : 1)
}

/** Whether the import only ASSUMED the pixel size's unit (`PhysicalSizeUnitAssumed`: a TIFF with no
 *  resolution unit, its number labelled µm) — mirrors the Julia `PIXEL_UNIT_ASSUMED_KEY`; such an
 *  image counts as uncalibrated (`img_is_calibrated`) until a calibration edit clears the mark. */
export function pixelUnitAssumed(img: { extraMeta?: Record<string, unknown> | null }): boolean {
  return img.extraMeta?.PhysicalSizeUnitAssumed === true
}

/** Each image's calibrated XY pixel size in µm, skipping images with none (a non-positive one, or one
 *  whose unit was only assumed) — the one reader of "the selected images' pixel sizes" (task form: µm
 *  slider factor, group strip). Mirrors the Julia `um_scale`'s `img_is_calibrated`. */
export function calibratedPixelSizesUm(
  images: { physicalSizeX?: number | null; physicalSizeUnit?: string | null
             extraMeta?: Record<string, unknown> | null }[] | undefined,
): number[] {
  return (images ?? [])
    .filter(i => !pixelUnitAssumed(i))
    .map(i => pixelSizeUm(i.physicalSizeX, axisUnit(i, 'X')))   // X may keep its own unit
    .filter((v): v is number => typeof v === 'number' && v > 0)
}

/** µm per `unit`, strictly: 1 when no unit is recorded, null for a unit we don't know — the backend's
 *  `length_unit_um`. Use it where a wrong factor would print a confident wrong length (tissue size);
 *  `pixelSizeUm` keeps its ×1 fallback for its existing callers. */
export function lengthUnitUm(unit: string | null | undefined): number | null {
  if (!unit || !unit.trim()) return 1
  return UM_PER[unit.trim().toLowerCase()] ?? null
}

// ── Per-axis length units in a calibration edit ──────────────────────────────────────────────────
// The backend keeps ONE shared `PhysicalSizeUnit` plus an optional per-axis `PhysicalSize{X,Y,Z}Unit`
// (surfaced in the payload's `extraMeta`) for an axis stored in its own unit — a Z in nm beside X/Y
// in µm. `apply_calibration_edit!` reads an edited axis with no unit of its own as the shared unit and
// drops that axis's per-axis unit, so an edit must restate the value in the shared unit or send the
// axis's unit with it — a bare number would be relabelled, off by the unit factor.

export type LengthAxis = 'X' | 'Y' | 'Z'

interface AxisUnitImage {
  physicalSizeX?: number | null
  physicalSizeY?: number | null
  physicalSizeZ?: number | null
  physicalSizeUnit?: string | null
  extraMeta?: Record<string, unknown> | null
}

/** The axis's own unit (`PhysicalSize{A}Unit`), or null when it is in the shared unit. */
export function axisOwnUnit(img: AxisUnitImage, axis: LengthAxis): string | null {
  const u = img.extraMeta?.[`PhysicalSize${axis}Unit`]
  return typeof u === 'string' && u.trim() ? u : null
}

/** The unit an axis is stored in: its own `PhysicalSize{A}Unit` when it has one, else the shared one. */
export function axisUnit(img: AxisUnitImage, axis: LengthAxis): string | null {
  return axisOwnUnit(img, axis) ?? img.physicalSizeUnit ?? null
}

/** An axis value stated in the image's shared `physicalSizeUnit` where it can be (`unit: null`), else
 *  kept as stored with its own `unit` — an unknown unit, or no shared unit to convert into. */
export function axisInSharedUnit(img: AxisUnitImage, axis: LengthAxis): { value: number | null; unit: string | null } {
  const v = img[`physicalSize${axis}`]
  const value = typeof v === 'number' && Number.isFinite(v) ? v : null
  const own = axisOwnUnit(img, axis)
  if (value == null || own == null) return { value, unit: null }
  const shared = img.physicalSizeUnit
  const fOwn = lengthUnitUm(own)
  const fShared = shared && shared.trim() ? lengthUnitUm(shared) : null
  if (fOwn != null && fShared != null) return { value: value * fOwn / fShared, unit: null }
  return { value, unit: own }
}

/** Two length-unit names for the same unit: same name, or both known with the same µm factor. */
function sameLengthUnit(a: unknown, b: unknown): boolean {
  const key = (u: unknown) => (typeof u === 'string' && u.trim() ? u.trim().toLowerCase() : null)
  if (key(a) === key(b)) return true
  const fa = lengthUnitUm(key(a)), fb = lengthUnitUm(key(b))
  return fa != null && fa === fb
}

/** The image's `extraMeta` after a calibration edit `fields` lands, mirroring
 *  `apply_calibration_edit!`: an edited axis takes the unit sent with it, or loses its own. Given the
 *  image `before` the edit, an edit that changes the shared unit pins each axis it doesn't send to its
 *  old unit (`_pin_untouched_axis_units!`) — else that axis's number is read in the new unit. */
export function extraMetaAfterCalibrationEdit(
  extraMeta: Record<string, string | number | boolean> | undefined,
  fields: Record<string, unknown>,
  before?: AxisUnitImage,
): Record<string, string | number | boolean> {
  const out = { ...(extraMeta ?? {}) }
  if (before && 'PhysicalSizeUnit' in fields && !sameLengthUnit(before.physicalSizeUnit, fields.PhysicalSizeUnit)) {
    const old = before.physicalSizeUnit?.trim() ? before.physicalSizeUnit : 'micrometer'
    for (const A of ['X', 'Y', 'Z'] as const) {
      const key = `PhysicalSize${A}Unit`
      if (`PhysicalSize${A}` in fields || key in fields || typeof out[key] === 'string') continue
      const v = before[`physicalSize${A}`]
      if (typeof v === 'number' && Number.isFinite(v)) out[key] = old
    }
  }
  // an XY scale entered by a person is no longer the import's assumed one (`apply_calibration_edit!`);
  // the unit alone does not count — a Z-only edit sends it too
  if ('PhysicalSizeX' in fields || 'PhysicalSizeY' in fields) delete out.PhysicalSizeUnitAssumed
  for (const A of ['X', 'Y', 'Z'] as const) {
    const key = `PhysicalSize${A}Unit`
    if (typeof fields[key] === 'string') out[key] = fields[key] as string
    else if (`PhysicalSize${A}` in fields) delete out[key]
  }
  return out
}

/** After a calibration edit is posted: patch each target's store copy at once (`patchFor`, the local
 *  mirror), then re-read it from the backend, whose result wins. The mirror can't see what the backend
 *  did beyond the merge — `repair_axes_before_unit_edit!` converting a legacy axis before the pin. */
export async function settleCalibrationEdit(
  uids: string[],
  patchFor: (uid: string) => Record<string, unknown>,
  update: (uid: string, patch: Record<string, unknown>) => void,
  refresh: (uid: string) => Promise<void>,
): Promise<void> {
  for (const u of uids) update(u, patchFor(u))
  await Promise.all(uids.map(refresh))
}

/** The calibration-edit fields for one axis of the editor form. The form shows each axis in the
 *  shared unit where it can (`axisInSharedUnit`), and a typed number is in the form's unit picker — so
 *  an edited axis is sent bare. An axis left at its seeded value in its own unit is sent back exactly
 *  as stored (value + own unit), so neither a picker relabel nor the round-trip moves it. */
export function axisEditFields(img: AxisUnitImage, axis: LengthAxis,
                               formValue: number | null | undefined): Record<string, unknown> {
  if (formValue == null || !Number.isFinite(formValue)) return {}
  const own = axisOwnUnit(img, axis)
  const stored = img[`physicalSize${axis}`]
  if (own != null && typeof stored === 'number' && formValue === axisInSharedUnit(img, axis).value)
    return { [`PhysicalSize${axis}`]: stored, [`PhysicalSize${axis}Unit`]: own }
  return { [`PhysicalSize${axis}`]: formValue }
}

// ── Comparing calibration across images ─────────────────────────────────────────────────────────
// The import keeps each source's own unit, so 40 nm beside 0.04 µm (or 30000 ms beside 30 s) is ONE
// pixel size — and 0.6 nm beside 0.6 µm is two. Compare in µm / s; a unit with no known factor keeps
// its raw value and is compared by name, so it differs from every other unit.

export type CalibField = 'physicalSizeX' | 'physicalSizeY' | 'physicalSizeZ' | 'timeIncrement'

interface CalibImage extends AxisUnitImage {
  timeIncrement?: number | null
  timeIncrementUnit?: string | null
}

/** A calibration field as compared across images: in µm / s (`unit` '' ), or raw with its own `unit`. */
export function comparableCalibration(img: CalibImage, field: CalibField): { value: number | null; unit: string } {
  const v = img[field]
  if (typeof v !== 'number' || !Number.isFinite(v)) return { value: null, unit: '' }
  if (field === 'timeIncrement') {
    const u = img.timeIncrementUnit
    if (!u || !u.trim()) return { value: v, unit: '' }      // no unit reads as seconds (backend: 1.0)
    const s = toSeconds(v, u)
    return s == null ? { value: v, unit: u.trim().toLowerCase() } : { value: s, unit: '' }
  }
  const u = axisUnit(img, field.slice(-1) as LengthAxis)
  const f = lengthUnitUm(u)
  return f == null ? { value: v, unit: (u ?? '').trim().toLowerCase() } : { value: v * f, unit: '' }
}

// Files from one acquisition differ by resolution-tag rounding (0.59643 vs 0.59600, ~0.07%): a
// relative tolerance reads that as equal while still catching Z = 3.0 vs 0.6.
function calibEqual(a: { value: number | null; unit: string }, b: { value: number | null; unit: string }): boolean {
  if (a.unit !== b.unit) return false
  if (a.value === null || b.value === null) return a.value === b.value
  if (a.value === b.value) return true
  return Math.abs(a.value - b.value) / Math.max(Math.abs(a.value), Math.abs(b.value), 1e-12) < 1e-3
}

/** Whether the images disagree on `field`, compared in µm / s (missing images are skipped). */
export function calibrationMixed(images: (CalibImage | undefined)[], field: CalibField): boolean {
  const vals = images.map(i => (i ? comparableCalibration(i, field) : { value: null, unit: '' }))
  return !vals.every(v => calibEqual(v, vals[0]))
}
