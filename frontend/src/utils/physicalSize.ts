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
 * The unit one axis' pixel size is stored in: a per-axis `extraMeta.PhysicalSize{X,Y,Z}Unit` when the
 * image has a non-blank one (the reader keeps it when an axis' unit has no factor into the shared unit,
 * `importImages/omezarr/reader.jl`), else the shared `physicalSizeUnit`. Mirrors the backend's
 * `_meta_axis_length_unit` (`app/src/model/image.jl`). The ONE resolver every readout, export and
 * µm conversion labels an axis with.
 */
export function axisLengthUnit(
  img: { physicalSizeUnit?: string | null; extraMeta?: Record<string, unknown> | null },
  axis: 'X' | 'Y' | 'Z',
): string | null {
  const own = img.extraMeta?.[`PhysicalSize${axis}Unit`]
  return typeof own === 'string' && own.trim() ? own : (img.physicalSizeUnit ?? null)
}

/**
 * The `extraMeta` an image has after a calibration edit `fields` (OME keys, as sent to
 * `/api/images/meta/set`): an axis whose size was entered without its own unit is now in the shared
 * unit, so its `PhysicalSize{X,Y,Z}Unit` override is dropped — mirrors `apply_calibration_edit!`
 * (`calibration_sync.jl`); an axis sent WITH its unit takes that unit as its override. `undefined`
 * when nothing changes, so the store patch leaves it alone.
 */
export function extraMetaAfterCalibrationEdit(
  extraMeta: Record<string, string | number | boolean> | null | undefined, fields: Record<string, unknown>,
): Record<string, string | number | boolean> | undefined {
  const out = { ...(extraMeta ?? {}) }
  let changed = false
  for (const a of ['X', 'Y', 'Z'] as const) {
    const k = `PhysicalSize${a}Unit`
    if (k in fields) {                       // sent with its own unit: that unit is the override now
      const v = fields[k]
      if (typeof v === 'string' && out[k] !== v) { out[k] = v; changed = true }
    } else if (`PhysicalSize${a}` in fields && k in out) { delete out[k]; changed = true }
  }
  return changed ? out : undefined
}

/** An axis' own unit when it differs from the shared `physicalSizeUnit` (a non-blank
 *  `extraMeta.PhysicalSize{X,Y,Z}Unit`), else null — the axes a calibration edit must write WITH
 *  their unit, or the backend would relabel the number into the shared one. */
export function axisUnitOverride(
  img: { physicalSizeUnit?: string | null; extraMeta?: Record<string, unknown> | null } | null | undefined,
  axis: 'X' | 'Y' | 'Z',
): string | null {
  if (!img) return null
  const u = axisLengthUnit(img, axis)
  return u && u !== (img.physicalSizeUnit ?? null) ? u : null
}

/** `fields` (OME keys of a calibration edit) plus `PhysicalSize{A}Unit` for every edited axis whose
 *  value is in its own unit on `img` (the image the numbers were read from) — a copy of `img`'s stored
 *  calibration. `seeded` (the dialog's Apply): only an axis whose value is still the one read off
 *  `img` keeps its unit; a value the user typed is in the shared unit picked beside it, so it is sent
 *  without one and the backend drops the override. */
export function withAxisUnitFields(
  fields: Record<string, unknown>,
  img: { physicalSizeUnit?: string | null; extraMeta?: Record<string, unknown> | null
         physicalSizeX?: number | null; physicalSizeY?: number | null; physicalSizeZ?: number | null } | null | undefined,
  seeded = false,
): Record<string, unknown> {
  const out = { ...fields }
  for (const a of ['X', 'Y', 'Z'] as const) {
    const own = axisUnitOverride(img, a)
    const k = `PhysicalSize${a}` as const
    if (!own || !(k in fields)) continue
    if (seeded && fields[k] !== img?.[`physicalSize${a}`]) continue
    out[`PhysicalSize${a}Unit`] = own
  }
  return out
}

/**
 * `"XY 0.5 × 0.5 µm/px"` — the XY pixel size with each axis in its own unit (`axisLengthUnit`); the
 * unit is written once when X and Y share it, after each value when they don't. `?` for a missing size.
 */
export function xyScaleText(img: {
  physicalSizeX?: number | null; physicalSizeY?: number | null
  physicalSizeUnit?: string | null; extraMeta?: Record<string, unknown> | null
}): string {
  const x = img.physicalSizeX != null ? fmtNum(img.physicalSizeX) : '?'
  const y = img.physicalSizeY != null ? fmtNum(img.physicalSizeY) : '?'
  const ux = shortUnit(axisLengthUnit(img, 'X')), uy = shortUnit(axisLengthUnit(img, 'Y'))
  return ux === uy ? `XY ${x} × ${y} ${ux}/px` : `XY ${x} ${ux} × ${y} ${uy}/px`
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

/** Each image's calibrated XY pixel size in µm, skipping images with none (or a non-positive one) —
 *  the one reader of "the selected images' pixel sizes" (task form: µm slider factor, group strip). */
export function calibratedPixelSizesUm(
  images: { physicalSizeX?: number | null; physicalSizeUnit?: string | null
             extraMeta?: Record<string, unknown> | null }[] | undefined,
): number[] {
  return (images ?? [])
    .map(i => pixelSizeUm(i.physicalSizeX, axisLengthUnit(i, 'X')))
    .filter((v): v is number => typeof v === 'number' && v > 0)
}

/** µm per `unit`, strictly: 1 when no unit is recorded, null for a unit we don't know — the backend's
 *  `length_unit_um`. Use it where a wrong factor would print a confident wrong length (tissue size);
 *  `pixelSizeUm` keeps its ×1 fallback for its existing callers. */
export function lengthUnitUm(unit: string | null | undefined): number | null {
  if (!unit || !unit.trim()) return 1
  return UM_PER[unit.trim().toLowerCase()] ?? null
}
