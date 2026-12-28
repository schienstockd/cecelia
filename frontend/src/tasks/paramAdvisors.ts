// Param advisories — the "before you run this, know THIS about your data" line under a task param.
//
// A param that is easy to set wrongly deserves an answer at the point of setting it, not a surprise
// after the run. The first of these was hand-rolled inside `ParamRenderer.vue` for
// `motionDimsSelection` (a `motionDims` ref + `motionWarn`/`motionMsg`/`motionFlag`/`motionTip`
// computeds + its own template block). The second one — the anisotropy grid's stored size — would
// have been a second copy of that shape, which is how a pattern becomes four bespoke variants. So
// the mechanism is generalised here and `ParamRenderer` renders ONE advisory block for all of them.
//
// Deliberately a plain `.ts` module, not more logic in the SFC: the frontend test scope is pure
// logic in `src/utils`/`src/tasks` modules (docs/DEV.md → Tests), so the judgement — thresholds,
// wording, severity — is unit-tested, and the component only fetches and renders.
//
// ONE kind: `advise(value, ctx) => Promise<ParamAdvisory | null>`. It began as two (a pure `compute`
// and an async `load`), but once both real advisors needed to fetch, `compute` had no user — and a
// purely local advisory is just an `advise` that never awaits. One shape, no dead branch in the
// renderer, nothing to choose between.
//
// Adding one: write the advisor, register it under the param key, done — no template edit. See
// docs/MODULES.md → *Param advisories*.

import type { Severity } from '../lib/severity'
import type { ParamDef, ParamValues } from './types'
import { formUmScale, scaledDefault } from './umRange'
import { framesReadback, heldFrame, oldFrameValue, runSeconds, storedFramesRun } from './timeParams'
import type { CciaImage } from '../stores/project'
import { axisUnit, pixelSizeUm } from '../utils/physicalSize'
import { findParamByKey, isImageVersionField } from './paramValues'
import { DEFAULT_VALUE_NAME } from '../utils/imageDelete'
import { spanAnchorRate, secondsLabel, type RateImage } from '../utils/frameDuration'
import { imageAxes } from '../utils/taskGating'
import { getSystemEnvs, type SystemEnvInfo } from '../utils/systemEnvs'
import { getJson, postJson } from '../utils/api'

/** What the renderer shows: a one-line readout, a severity, and the full reasoning on hover. */
export interface ParamAdvisory {
  severity: Severity
  /** One short line, shown inline under the control. No trailing period — it is a fragment. */
  message: string
  /** The reasoning, on hover. May be a sentence or two; this is the one place prose is allowed. */
  tip: string
  /** Optional second signal — see `DataFlag`. */
  flag?: DataFlag
  /** Optional trailing action button beside the note. Descriptive, no closures — `ParamRenderer`
   *  dispatches by `kind`. Today only `install-env` is defined (opt-in pixi env from the app).
   *  The InlineNote docstring notes a host may add a trailing control without the tooltips firing
   *  on top of each other, which is exactly what this is. */
  action?: {
    kind: 'install-env'
    label: string
    /** The env name to install (matches `_OPT_IN_ENVS` in `api/src/system_api.jl`). */
    env: string
  }
}

/**
 * A **data-quality flag**: how trustworthy the input is, as opposed to how concerning the advice is.
 * Rendered as a second shape-distinct severity icon after the message, with its own tooltip.
 *
 * **The split is the point, and it is easy to get wrong.** The `message`/`severity` answer *"what
 * should I do?"*; the flag answers *"how much can I trust what this is based on?"*. They move
 * independently:
 *
 * | | message / severity | flag |
 * |---|---|---|
 * | motion dims | "2D recommended" — a mild, actionable note | z is *reversing*: the axis reads as jitter (`fail`) |
 * | grid spacing | "64×64 grid · 33 MB" — a fine, ordinary setting | image is uncalibrated, so µm are being read as px (`warn`) |
 *
 * Merging them loses information in a specific way: the advice's tone swallows the data's. That is
 * exactly what happened when the motion advisory was first generalised — "2D recommended" reads as
 * mild, and the severe fact underneath ("your z axis may be noise") vanished from the UI.
 *
 * Rule of thumb: if re-running the task with a different setting would NOT change it, it is a flag,
 * not a severity.
 */
export interface DataFlag {
  severity: Severity
  /** One short phrase, shown on hover. No trailing period — it is a fragment. */
  tip: string
}

/** The image fields an advisor may read — a structural subset of `CciaImage` (stores/project.ts),
 *  kept narrow on purpose so an advisor cannot quietly grow a dependency on the whole payload.
 *
 *  NOTE there is no frame extent here. X/Y is NOT a per-image property: `filepath` is versioned, and
 *  drift correction expands the canvas while a crop shrinks it, so the extent belongs to a specific
 *  VERSION. Fetch it for the active version (`/api/images/geometry`) rather than reading a stored field. */
export interface AdvisorImage {
  uid?: string
  sizeT?: number | null
  /** Frame interval + its unit, as `ccid.json` recorded them — Bioformats' word, not the OME enum. */
  timeIncrement?: number | null
  timeIncrementUnit?: string | null
  sizeZ?: number | null
  physicalSizeX?: number | null
  physicalSizeUnit?: string | null
  /** the version the image is currently ON — what the viewer shows and what a picker preselects */
  activeValueName?: string
  /** every registered image version, valueName → filename */
  filepaths?: Record<string, string>
  /** uncalibrated version (denoised) → the version to measure intensities from (server `_intensity_sources`) */
  intensitySources?: Record<string, string>
  /** the active version's filename — changes when a re-run rewrites it */
  filepath?: string | null
  /** per-axis `PhysicalSize{X,Y,Z}Unit` overrides of `physicalSizeUnit` (`axisUnit`) */
  extraMeta?: Record<string, unknown> | null
  /** valueName → segmentation label filenames (matches `CciaImage.labels`). Used by cross-image
   *  advisors to check whether a selected pop's VN is present on every image. */
  labels?: Record<string, string[]>
  /** valueName → branch label filenames (matches `CciaImage.branchLabels`) — segment.branching's registry. */
  branchLabels?: Record<string, string[]>
  /** display names of the image's channels (matches `CciaImage.channelNames`) — a rename changes them */
  channelNames?: string[]
  /** Source file path (pre-import). Present on newly registered, not-yet-imported rows — the
   *  pre-import pyramid advisor reads it to peek dims through `/api/import/peek-pyramid`. */
  oriPath?: string | null
}

/** Frame geometry of ONE resolved image version — what the grid estimate actually needs. */
export interface FrameGeometry {
  /** full-resolution frame width/height, in pixels, of the version this was read from */
  sizeX: number
  sizeY: number
  sizeT: number
  /** planes, channels and bytes per voxel — one frame's size in memory (the cluster memory hint) */
  sizeZ?: number
  sizeC?: number
  bytesPerVoxel?: number
  /** µm per pixel; unchanged by drift correction (which moves the canvas, not the sampling) */
  umPerPx?: number | null
}

/** Everything an advisor may read: the current value + the task panel's context. */
export interface AdvisorContext {
  projectUid?: string
  /** The task the form is for (`TaskDef.fun_name`) — what `taskBackendAdvisor` asks the backend about. */
  funName?: string
  images?: AdvisorImage[]
  values?: Record<string, unknown>
  /** The form's params and the µm factor it shows defaults at (`formUmScale`). */
  params?: ParamDef[]
  umScale?: number
  /** Per-image data revision (`project.dataVersion`, bumped when a task finishes on the image). Every
   *  advisor is re-asked when it moves (`advisoryReloadKey`): a task's result is merged into the same
   *  image object (`refreshImageMeta`), so the uid alone never changes. An advisor that reads it in
   *  `advise` (an extra cache key) still names it in `reloadOn`. */
  dataVersion?: Record<string, number>
}

/** The param an advisor is running ON — a structural subset of `ParamDef` (tasks/types.ts).
 *
 *  Needed because an advisor registered under a TYPE serves every param of that type, and one type
 *  can mean different things: a `valueNameSelection` names image versions, label sets or spatial
 *  graphs depending on its `field`, and only the first has an "active version" to compare against.
 *  The two key-registered advisors ignore this argument, which is fine — they can only ever run on
 *  the one param they are registered for. */
export interface AdvisorParam {
  type?: string
  key?: string
  field?: string
  /** `optionsFrom` on a `select` — surfaced so a key-registered advisor (`model` is used by BOTH
   *  `segment.cellpose` and `segment.coastal`) can self-gate to the source that actually applies. */
  optionsFrom?: string
  options?: { value: string; backend?: string }[]
  /** Server-set: a Julia validator is registered for this task + key (see `taskBackendAdvisor`). */
  backendAdvisory?: boolean
  /** Server-set beside `backendAdvisory`: sibling keys the verdict reads, so a change re-asks. */
  advisoryReloadOn?: string[]
  /** `namespace` on a `valueNameInput` — which registry the name writes into (`labels`, …). */
  namespace?: string
  /** `outputRegistry` on a label writer's `valueNameInput` — `branch_labels` for branching. */
  outputRegistry?: string
  /** A time param's role and conversion (`unit: "min"`, docs/MODULES.md → Time params). */
  unit?: string
  timeAs?: 'interval' | 'missed' | 'points'
  minFrames?: number
  maxFrames?: number
  framesKey?: string
  framesDefault?: number
  /** `preferCalibrated` on an intensity-image picker (measureLabels) — judged against `intensitySources`. */
  preferCalibrated?: boolean
}

export interface ParamAdvisor {
  /**
   * Produce the advisory, or `null` when there is nothing useful to say (a missing input included —
   * silence beats a wrong number). Async so an advisor MAY fetch; one that doesn't simply returns.
   * Never throws: an advisory is not load-bearing. `signal` aborts once a newer value supersedes this
   * one — hand it to any request (ParamRenderer's `advisoryRun` passes its scheduler's).
   */
  advise: (value: unknown, ctx: AdvisorContext, param?: AdvisorParam, signal?: AbortSignal) => Promise<ParamAdvisory | null>
  /** Context values whose change should re-run `advise`, beyond the param value itself. */
  reloadOn?: (ctx: AdvisorContext, param?: AdvisorParam) => unknown[]
}

// ── anisotropy grid spacing ────────────────────────────────────────────────────────────────────
//
// Bytes per grid box per frame. MUST match `_aniso_grid_bytes` in app/src/tasks/segment/branching.jl
// — five `orientation_*` arrays at 10 float32 per box (2 coords + 2 eigenvalues + 4 eigenvector
// components + length + coherence). The duplication is deliberate and narrow: the estimate has to be
// live in the browser, and shipping a round-trip for a multiplication would be worse. Both sides are
// pinned to the same number for the same input by a test, so a change to one fails the other.
export const ANISO_BYTES_PER_BOX_PER_FRAME = 40

/** Warn past this. Matches `_ANISO_SIDECAR_WARN_BYTES` in branching.jl. */
export const ANISO_WARN_BYTES = 100_000_000

/** Below this many pixels a box stops summarising and just resamples noise (`_ANISO_MIN_BOX_PX`). */
export const ANISO_MIN_BOX_PX = 3

export interface AnisoGridEstimate {
  boxPx: number
  clamped: boolean
  nBoxes: number
  grid: [number, number]
  frames: number
  bytes: number
}

/**
 * Grid and stored size for a µm spacing on a given image. Mirrors the Julia handler's conversion
 * (µm → px via the image's own pixel size, clamped to a usable minimum) and its cost model, so the
 * number shown before the run is the number the run reports afterwards.
 *
 * Takes the geometry of the ACTIVE version, so it stays right when drift correction has expanded
 * the canvas or a crop has shrunk it. Reading a stored per-image SizeX/SizeY instead was wrong for
 * exactly that reason — it described the default import while the task runs on
 * whichever version is active.
 *
 * `null` when there is not enough to say anything, rather than a guess.
 */
export function anisoGridEstimate(
  boxUm: number,
  geom: FrameGeometry | undefined | null,
): AnisoGridEstimate | null {
  if (!geom) return null
  const { sizeX, sizeY } = geom
  if (!sizeX || !sizeY || sizeX <= 0 || sizeY <= 0) return null
  if (!(boxUm > 0)) return null
  // No pixel size → the Julia side treats µm as px (and raises `branching.uncalibrated`); match it
  // rather than refusing to estimate, so the readout still reflects what will actually happen.
  const umPerPx = geom.umPerPx && geom.umPerPx > 0 ? geom.umPerPx : 1
  const raw = boxUm / umPerPx
  const boxPx = Math.round(Math.max(raw, ANISO_MIN_BOX_PX))
  const ny = Math.max(1, Math.ceil(sizeY / boxPx))
  const nx = Math.max(1, Math.ceil(sizeX / boxPx))
  const frames = Math.max(1, geom.sizeT ?? 1)
  return {
    boxPx,
    clamped: raw < ANISO_MIN_BOX_PX,
    nBoxes: ny * nx,
    grid: [ny, nx],
    frames,
    bytes: ny * nx * ANISO_BYTES_PER_BOX_PER_FRAME * frames,
  }
}

/** "37 MB" / "940 kB" — a size a person reads, not bytes. */
export function formatBytes(bytes: number): string {
  if (bytes >= 1e9) return `${(bytes / 1e9).toFixed(1)} GB`
  if (bytes >= 1e6) return `${Math.round(bytes / 1e6)} MB`
  if (bytes >= 1e3) return `${Math.round(bytes / 1e3)} kB`
  return `${bytes} B`
}

export function anisoGridAdvisory(value: unknown, geom: FrameGeometry | null): ParamAdvisory | null {
  const est = anisoGridEstimate(Number(value), geom)
  if (!est) return null
  const { grid, nBoxes, frames, bytes, boxPx, clamped } = est
  const size = formatBytes(bytes)
  const msg = `${grid[1]}×${grid[0]} grid · ${size}`

  // Data-quality flag: is this image calibrated? Without a pixel size the µm setting is silently
  // read as PIXELS (the Julia handler does the same and raises `branching.uncalibrated`), so every
  // number here — and the run's own output — means something other than what the label says. That
  // is a property of the DATA: changing the spacing does not fix it.
  const flag: DataFlag = geom?.umPerPx && geom.umPerPx > 0
    ? { severity: 'ok', tip: `calibrated at ${geom.umPerPx.toFixed(3)} µm/px` }
    : { severity: 'warn', tip: 'no pixel size on this image — µm are being read as pixels' }

  if (clamped) {
    return {
      severity: 'warn',
      flag,
      message: `${msg} · clamped to ${boxPx} px`,
      tip: `This image's pixels are ${(geom?.umPerPx ?? 1).toFixed(3)} µm, so the `
        + `spacing you asked for is under ${ANISO_MIN_BOX_PX} px and was raised to that. Below ~3 px `
        + `a box holds too few pixels to pool and the grid resamples noise instead of summarising it.`,
    }
  }
  if (bytes >= ANISO_WARN_BYTES) {
    return {
      severity: 'warn',
      flag,
      message: `${msg} — large`,
      tip: `${nBoxes} boxes on each of ${frames} frame(s) stores ${size} in the branch sidecar. `
        + `Boxes scale as 1/spacing², so doubling the spacing cuts this to about a quarter. `
        + `A fine grid is a legitimate choice — this is a heads-up, not a limit.`,
    }
  }
  return {
    severity: 'ok',
    flag,
    message: msg,
    tip: `${nBoxes} boxes (${boxPx} px each) on ${frames} frame(s) → ${size} stored. `
      + `Boxes scale as 1/spacing², so halving the spacing quadruples this.`,
  }
}

// ── track-measure motion dimensionality (migrated from ParamRenderer) ──────────────────────────

export interface MotionDims {
  dims: number
  zUsed: boolean
  confidence: string
  reason: string
  metrics?: { nSteps?: number; autocorrX?: number; autocorrY?: number; autocorrZ?: number
              persist2D?: number; persist3D?: number }
}

/** Pure shaping of a fetched z-assessment into an advisory. Split out so it is testable without a fetch. */
export function motionDimsAdvisory(value: unknown, m: MotionDims | null): ParamAdvisory | null {
  if (!m) return null
  const chosen = (value as string) ?? 'auto'
  if (chosen !== 'auto') {
    return { severity: 'ok', message: `using ${chosen} (auto: ${m.dims}D)`,
             tip: `You have overridden the recommendation. The detector read this data as ${m.dims}D.` }
  }
  const mt = m.metrics ?? {}
  const f = (x?: number) => typeof x === 'number' ? x.toFixed(2) : '?'
  const n = mt.nSteps

  // No z autocorrelation was measured and too few steps is not why: the verdict is structural (2D
  // segmentation, no tracks yet, or a single z plane) — the backend's reason IS the explanation;
  // the motion wording below ("did not clear the migration cutoff") would be false.
  if (typeof mt.autocorrZ !== 'number' && (typeof n !== 'number' || (m.dims === 2 && n >= 50))) {
    return m.dims === 2
      ? { severity: 'ok', message: '2D — no z to track in', tip: m.reason }
      : { severity: 'warn', message: '3D — not judged yet', tip: m.reason }
  }

  // too little data to judge — say so rather than implying a verdict
  if (typeof n === 'number' && n < 50) {
    return { severity: 'warn', message: `${m.dims}D — too few steps to judge`,
             tip: `Only ${n} track steps, which is too few to assess the z-axis reliably. Kept `
                + `${m.dims}D to be safe; review whether that is right for this acquisition.` }
  }
  const aZ = mt.autocorrZ
  const persistence = (typeof mt.persist2D === 'number' && typeof mt.persist3D === 'number')
    ? ` Directional persistence (mean cosine of the turning angle) is ${f(mt.persist2D)} in-plane vs `
      + `${f(mt.persist3D)} once z is included.` : ''

  // The Z-AXIS QUALITY flag — a separate signal from the recommendation. ok = real 3D motion,
  // warn = borderline/uncertain, fail = z reads as jitter (anti-persistent, i.e. reversing).
  const reversing = typeof aZ === 'number' && aZ <= 0
  const flagSev: Severity = m.dims === 3
    ? (m.confidence === 'high' ? 'ok' : 'warn')
    : (reversing ? 'fail' : 'warn')
  const flagTip = flagSev === 'ok' ? 'z carries real migration'
    : flagSev === 'fail' ? 'z reads as jitter — check, if cells move at random'
    : 'borderline — only just decided'
  const flag: DataFlag = { severity: flagSev, tip: flagTip }

  if (m.dims === 3) {
    return { severity: m.confidence === 'high' ? 'ok' : 'warn', flag,
             message: `3D recommended${m.confidence === 'high' ? '' : ' — uncertain'}`,
             tip: m.confidence === 'high'
               ? `z carries real migration (autocorrelation ${f(aZ)}).${persistence}`
               : `z is neither clearly migration nor clearly jitter (autocorrelation ${f(aZ)}), so it is kept.${persistence}` }
  }
  return {
    severity: 'warn',                     // the RECOMMENDATION is a mild note; severity of the DATA
    flag,                                 // is what `flag` carries — do not merge them
    message: `2D recommended${m.confidence === 'low' ? ' — uncertain' : ''}`,
    tip: reversing
      ? `z reverses direction step to step (autocorrelation ${f(aZ)}), which reads as jitter. `
        + `Cells that move at random can look the same; for those, select 2D or 3D yourself.${persistence}`
      : `z did not clear the migration cutoff (autocorrelation ${f(aZ)}).${persistence}`,
  }
}

// ── image version: is this the version the image is actually ON? ───────────────────────────────
//
// A `valueNameSelection` over `filepaths` picks WHICH VERSION of the image the task reads. The form
// preselects the active one (`preferredValueName`), but every option is selectable and nothing said
// what picking another one meant.
//
// THE COST, measured: `WIaUjL/p6t4mC` was re-segmented on `default` (the 512x512 raw import) while
// the image is active on `afCorrected` (605x617 — drift correction expands the canvas). The run
// reported done, banked 92374 cells, and wrote a 512x512 label store that the viewer then laid over
// a 605x617 image, so every neutrophil sat displaced in XY. Nothing in the app said the run and the
// view were on different versions; it read as a segmentation bug for as long as it took to compare
// the two store shapes on disk.
//
// NOT a guard. Running an older version is a legitimate thing to do — re-segmenting the raw import
// to compare against a correction is the obvious case — which is exactly why this is one advisory
// line and not a block.
//
// Applies only where `field` names image versions (`isImageVersionField`). Label sets and spatial
// graphs use the same widget and have no "active", so there is nothing to compare them to.
export function imageVersionAdvisory(
  value: unknown, images: AdvisorImage[] | undefined, preferCalibrated = false,
): ParamAdvisory | null {
  const chosen = typeof value === 'string' ? value : ''
  if (!chosen || !images?.length) return null

  // Only images that HAVE this version can be judged against it. A name on NONE of them is an
  // upstream chain node's future output ("driftCorrected" — `ParamContext.extraValueNames`), which
  // does not exist yet and is not a mistake. Nothing to compare, so say nothing.
  const known = images.filter(i => chosen in (i.filepaths ?? {}))
  if (!known.length) return null

  // Nowhere to go wrong where there is only one version to pick. Keeps the line off every task in a
  // project that has never run a correction, which is most of them on first use.
  // Not for an intensity picker on denoised pixels, though: a crop of a denoised version has only
  // `default`, and it is denoised (server `_inherited_taint`).
  const denoisedHere = preferCalibrated && known.some(i => i.intensitySources?.[chosen] !== undefined)
  if (!denoisedHere && known.every(i => Object.keys(i.filepaths ?? {}).length < 2)) return null

  const activeOf = (i: AdvisorImage) => i.activeValueName || DEFAULT_VALUE_NAME

  // An intensity picker (`preferCalibrated`) judges against what intensities should come from, not the
  // active version: a version holding denoised pixels reads dim signal low (`preselectVersion`).
  if (preferCalibrated) {
    const denoised = known.filter(i => i.intensitySources?.[chosen] !== undefined)
    if (denoised.length) {
      const sources = [...new Set(denoised.map(i => i.intensitySources![chosen]))]
      return {
        severity: 'warn',
        message: `"${chosen}" holds denoised intensities`,
        tip: sources.includes('')
          ? 'Denoising dims weak signal unevenly, and no version without it lines up with these labels. '
            + 'Re-run the steps after denoising on the version before it, then measure there.'
          : sources.length > 1
            ? 'Denoising dims weak signal unevenly. These images were denoised from different versions: measure them in separate runs.'
            : `Denoising dims weak signal unevenly. Segment on "${chosen}", measure from "${sources[0]}".`,
      }
    }
    if (known.every(i => i.intensitySources?.[activeOf(i)] === chosen)) {
      const actives = [...new Set(known.map(activeOf))]
      return {
        severity: 'ok',
        message: `source of "${actives.join('", "')}"`,
        tip: `Intensities come from "${chosen}", the frames the denoised version was made from: denoising dims weak signal.`,
      }
    }
  }

  const off = known.filter(i => activeOf(i) !== chosen)

  if (!off.length) {
    return {
      severity: 'ok',
      message: 'active version',
      tip: `"${chosen}" is the version these images are on, so the run reads the pixels you are looking at.`,
    }
  }

  // Name the version to switch TO when the selection agrees on one. With a mixed selection there is
  // no single name to offer, so report the spread rather than picking one image's answer for all.
  const actives = [...new Set(off.map(activeOf))]
  const partial = off.length < known.length ? ` on ${off.length} of ${known.length} images` : ''
  return {
    severity: 'warn',
    message: actives.length === 1 && !partial
      ? `not the active version ("${actives[0]}")`
      : `not the active version${partial}`,
    tip: actives.length === 1
      ? `These images are on "${actives[0]}", so this run reads pixels the viewer is not showing and `
        + `writes its output against a different canvas. Pick "${actives[0]}", or make "${chosen}" active first.`
      : `The selected images are on ${actives.length} different versions, so "${chosen}" is not what `
        + `the viewer shows for all of them. Check the version on each before running.`,
  }
}

// ── a label set name that is already taken ────────────────────────────────────────────────────
//
// Every label writer refuses an output name the image already has unless "Overwrite existing" is
// ticked (`assert_labels_free`, app/src/segmentation.jl). This says so BEFORE Run, from the names the
// form already holds — no fetch. Only for a task that offers the toggle (`overwrite` in the form), and
// silent once it is ticked. The server check also counts an unregistered store left on disk, which the
// image payload cannot see; that case is still refused at Run, with the same wording.
export function labelsTakenAdvisory(
  value: unknown, images: AdvisorImage[] | undefined, values: Record<string, unknown> | undefined,
  registry: string = 'labels',
): ParamAdvisory | null {
  const name = typeof value === 'string' ? value.trim() : ''
  if (!name || !images?.length || !values || !('overwrite' in values) || values.overwrite === true) {
    return null
  }
  const names = registryNames(registry)
  if (!names) return null
  const taken = images.filter(i => name in names(i))
  if (!taken.length) return null
  const alt = freeLabelName(name, images, registry)
  const on = taken.length < images.length ? ` on ${taken.length} of ${images.length} images` : ''
  return {
    severity: 'warn',
    message: `Exists${on} — use '${alt}', or tick Overwrite existing`,
    tip: `"${name}" is already ${registry === 'branch_labels' ? 'a branch set' : 'a label set'}`
      + `${on || ' on this image'}. The run is refused unless you pick another name ("${alt}" is free) `
      + 'or tick Overwrite existing, which replaces it and what was built on it.',
  }
}

/** The image field holding a `LABEL_REGISTRIES` registry's names (segmentation.jl) — `null` for one
 *  the payload does not carry, so the hint stays silent rather than check the wrong list. */
export function registryNames(registry: string): ((i: AdvisorImage) => Record<string, unknown>) | null {
  if (registry === 'labels') return i => i.labels ?? {}
  if (registry === 'branch_labels') return i => i.branchLabels ?? {}
  return null
}

/** The first of `{name}_2`, `{name}_3`, … no selected image has in `registry` — the form-side twin
 *  of `free_label_name` (segmentation.jl), which also checks the disk. */
export function freeLabelName(name: string, images: AdvisorImage[], registry: string = 'labels'): string {
  const names = registryNames(registry) ?? (() => ({}))
  const used = new Set(images.flatMap(i => Object.keys(names(i))))
  let n = 2
  while (used.has(`${name}_${n}`)) n++
  return `${name}_${n}`
}

// ── cellpose model backend (Mac-only opt-in v3 env) ───────────────────────────────────────────
//
// Cellpose 4 (Cellpose-SAM) runs slowly on Apple Silicon MPS; cellpose 3 CNNs (`cyto2`, `cyto3`)
// are ~10× faster there. On Mac the app offers a second pixi env (`cellpose-v3`) as a one-click
// install. This advisory fires ONLY on macOS and:
//   * v4 model + env not installed → warn, "cellpose 4 is slow on Apple Silicon", + Install button
//   * v4 model + env installed     → warn, "switch to cyto3 for ~10× speedup" (no button)
//   * v3 model + env not installed → fail, "cellpose-v3 env is not installed", + Install button
// Silent on Linux/Windows (where CUDA v4 is fast and the v3 env isn't shipped).
//
// See docs/todo/CELLPOSE_V3_OPTIN_PLAN.md. Kept in step with the Python side (`_CELLPOSE_V3_BUILTINS`
// in `python/cecelia/utils/cellpose_utils.py`) and the Julia side (`BUILTIN_CELLPOSE_MODELS` in
// `app/src/config.jl`). Add a v3 model → update all three.

const CELLPOSE_V3_MODELS: ReadonlySet<string> = new Set(['cyto2', 'cyto3'])
export const CELLPOSE_V3_ENV_NAME = 'cellpose-v3'

/** Platforms where the advisor is allowed to fire. Mac only — v4 is fast on CUDA and the v3 env
 *  isn't shipped for Linux/Windows (`[feature.cellpose-v3]` in `pixi.toml`). */
const CELLPOSE_V3_ADVISORY_PLATFORMS: ReadonlySet<string> = new Set(['osx-arm64'])

/** Pure: takes the selected model, platform, and env installed state. Testable without a fetch. */
export function cellposeModelAdvisory(
  selectedModel: unknown,
  platform: string | undefined,
  envInstalled: boolean,
): ParamAdvisory | null {
  if (!platform || !CELLPOSE_V3_ADVISORY_PLATFORMS.has(platform)) return null
  const name = typeof selectedModel === 'string' ? selectedModel : ''
  if (!name) return null

  const isV3 = CELLPOSE_V3_MODELS.has(name)

  if (isV3 && !envInstalled) {
    return {
      severity: 'fail',
      message: 'cellpose-v3 env is not installed',
      tip: 'This model runs in a second pixi environment that ships cellpose 3. It is not '
         + 'installed yet — click Install to fetch it (~500 MB, one-time). The run will fail '
         + 'until the env is present.',
      action: { kind: 'install-env', env: CELLPOSE_V3_ENV_NAME, label: 'Install cellpose-v3 (~500 MB)' },
    }
  }

  if (!isV3 && !envInstalled) {
    return {
      severity: 'warn',
      message: 'cellpose 4 is slow on Apple Silicon',
      tip: 'Cellpose-SAM (v4) is a large transformer and MPS is much slower than CUDA on it. '
         + 'The v3 CNN models (cyto2, cyto3) run ~10× faster on Apple Silicon. Install the opt-in '
         + 'cellpose-v3 env to get the faster path.',
      action: { kind: 'install-env', env: CELLPOSE_V3_ENV_NAME, label: 'Install cellpose-v3 (~500 MB)' },
    }
  }

  if (!isV3 && envInstalled) {
    return {
      severity: 'warn',
      message: 'switch to cyto3 for ~10× speedup on Apple Silicon',
      tip: 'Cellpose-SAM (v4) is slow on MPS. You already have the cellpose-v3 env installed — '
         + 'picking cyto3 (or cyto2) in this dropdown will use it and run much faster.',
    }
  }

  return null   // v3 model + env installed = the happy path, no advisory
}

/** A Cellpose-DINO model without its environment: offer the install. Every platform, and only when one
 *  is picked. `env` is the server's row for `cellpose-dino`. */
export function cellposeDinoAdvisory(backend: string | undefined, env: SystemEnvInfo | undefined): ParamAdvisory | null {
  if (backend !== 'dino' || env?.installed) return null
  const base = { severity: 'fail' as const, message: 'Cellpose-DINO is not installed' }
  if (!env?.supported) return { ...base, tip: 'Not available on this platform. Pick another model.' }
  return {
    ...base,
    tip: "Installs Meta's DINOv3 under the DINOv3 License: publications that use it must acknowledge DINOv3.",
    action: { kind: 'install-env', env: 'cellpose-dino', label: `Install Cellpose-DINO (~${env.approxSizeMb ?? 600} MB)` },
  }
}

// ── registry ───────────────────────────────────────────────────────────────────────────────────
//
// Looked up by param TYPE first, then by param KEY. Types are global (`motionDimsSelection` is a
// dedicated widget, so it can only ever mean one thing), whereas keys are per-task and can repeat —
// the motion param's key is just `dims`, which another task could plausibly reuse. So: register a
// widget-type advisor under the type, and a one-off advisor for a specific param under its key,
// picking a key distinctive enough not to collide (`anisotropyBoxUm`, not `box`).

/**
 * Spatial smoothing at zero, when a temporal statistic is about to run over it.
 *
 * **Spatial before temporal is load-bearing, and measured.** A temporal statistic alone keeps 8.5% of
 * the reference channel's signal past background subtraction — worse than doing nothing (15.4%) —
 * because at single-digit photon counts a median over three mostly-zero samples is zero. The Gaussian
 * has to fill the counts first (`docs/todo/SMOOTHING_PLAN.md`). The task cannot repair this for the
 * user: a sigma silently raised from what they set is a worse surprise than the run being wrong, and
 * 0 is a legitimate setting for the two other statistics on well-exposed data.
 *
 * **The wording states the effect, not the downstream task.** That 8.5%/15.4% pair was measured as
 * signal surviving AF's background subtraction, and the first draft of this tip said so — but AF is
 * one consumer of a smoothed image, not the reason smoothing is on the form. A user who smooths for
 * segmentation, or to watch a movie, would be reading a number about a task they never run. The fact
 * survives; the pipeline it was measured through stays here, where it is provenance rather than copy.
 *
 * **`gated` fails rather than warns**, because there it is not merely weaker — on the data this task
 * exists for it is nothing at all. The gate's scale is `2*(k*sigma)^2` with sigma the MAD of the
 * temporal difference, and on sparse data that difference is a majority of exact zeros, so the MAD is
 * exactly 0, the scale clamps to 1e-12 and every weight collapses: measured on `zolIMa/fXgbTl` at
 * sigma 0, amplitude kept 1.00 and background noise kept 1.00 on all four channels — the output IS
 * the input. Well-exposed data at sigma 0 still has noise to measure, so this is a warning about a
 * regime rather than an arithmetic certainty; `smooth_run.py` makes the actual call, refusing the run
 * when the estimate really does come back at zero rather than spending minutes producing a copy.
 */
export function spatialSigmaAdvisory(value: unknown, stat: unknown, frames?: unknown): ParamAdvisory | null {
  if (Number(frames) < 3) return null   // a window of 1 or 2 runs no temporal step (smooth_run.py `half`)
  const sigma = typeof value === 'number' ? value : Number(value)
  if (!Number.isFinite(sigma) || sigma > 0) return null
  return stat === 'gated'
    ? { severity: 'fail',
        message: 'gated needs spatial smoothing first',
        tip: 'The gate scales its weights by the noise it measures between frames. With no Gaussian '
           + 'to fill the counts first, photon-limited data measures zero noise, every weight '
           + 'collapses and each frame is returned as it was. The run stops rather than spending '
           + 'minutes copying the input.' }
    : { severity: 'warn',
        message: 'temporal smoothing alone keeps less signal than none',
        tip: 'On photon-limited data a median over three mostly-zero frames is zero, and an average '
           + 'of them rounds to zero, so the temporal term removes signal rather than noise '
           + '— measured worse than not smoothing at all. The Gaussian has to fill the counts before a statistic across frames means anything.' }
}

/** The temporal window that will run: 1 when every selected image is a still (the run drops the setting,
 *  the form's hidden control keeps its default). */
export function temporalWindow(ctx: AdvisorContext): unknown {
  const imgs = ctx.images ?? []
  return imgs.length && !imgs.some(i => imageAxes(i as CciaImage).has('T')) ? 1 : ctx.values?.temporalFrames
}

/**
 * What the picked lags mean in seconds, and whether every selected movie can be read at them.
 *
 * `opticalFlow.train` picks frame lags, and a lag is not a displacement until you know the interval —
 * the same chips are 5–40 s on one movie and 15–120 s on another. Under *read other rates as the same
 * durations* it is those SECONDS that define the model, so the number the run will actually train on
 * has to be visible before the run.
 *
 * Anchored on the COARSEST interval in the set, which is what `train_run.reference_interval` picks —
 * the only anchor every selected movie can carry. If this readout used a different one it would
 * promise spans the run does not train.
 *
 * Deliberately NOT a re-implementation of the resolver: whether a COARSER movie can be read at these
 * spans is the runner's call and it refuses per movie by name. What this can say without a second
 * spelling of that rule is when the set mixes rates at all, which is when the question arises.
 */
export function temporalSpanAdvisory(
  value: unknown, images: readonly RateImage[] | undefined, mode: unknown,
): ParamAdvisory | null {
  const lags = (Array.isArray(value) ? value : []).map(Number)
    .filter(n => Number.isFinite(n) && n > 0).sort((a, b) => a - b)
  if (!lags.length) return null
  const rate = spanAnchorRate(images)

  // No rate, nothing to say in seconds — but say THAT, because under `seconds` mode the run cannot
  // start at all, and a silent form would let it be discovered at the runner.
  if (!rate) {
    return mode === 'seconds'
      ? { severity: 'warn',
          message: 'no frame interval in seconds — spans cannot be resolved',
          tip: 'Reading other rates as the same durations needs at least one selected movie with a '
             + 'frame interval recorded in seconds. Switch to "Same lags", or fix the metadata.' }
      : null
  }

  const spans = lags.map(n => secondsLabel(n * rate.seconds))
  const anchor = rate.mixed ? `coarsest of ${rate.known}` : rate.uid || 'the set'
  const partial = rate.known < rate.total ? `, ${rate.total - rate.known} without one` : ''
  return {
    // `ok` — this is a readout, not a concern. The doubts ride on `flag`.
    severity: 'ok',
    message: `${spans.join(', ')} at ${secondsLabel(rate.seconds)}/frame (${anchor})${partial}`,
    tip: mode === 'seconds'
      ? 'These durations are what the model is fitted on. Every other movie is read at the same '
      + 'durations, i.e. at its own frame lags — one too coarse for them is skipped, by name, in the '
      + 'run log.'
      : 'Every movie is read at these LAGS, so a movie at another frame rate sees a different '
      + 'displacement. Switch to "Same durations" to read it at these times instead.',
    // Two different doubts, one slot, so the more serious wins. A CONVERTED rate is one the runner
    // will not use at all — it skips a movie whose interval is not in seconds rather than guessing —
    // so the form must not quietly promise it. Mixed rates are merely the case the mode exists for:
    // legitimate to pool, wrong to read as one timescale.
    flag: rate.converted
      ? { severity: 'fail',
          tip: 'this interval is not recorded in seconds — the run skips a movie it cannot read '
             + 'in seconds rather than converting it' }
      : rate.mixed && mode !== 'seconds'
        ? { severity: 'warn',
            tip: 'the selected movies were acquired at different rates, so one set of lags is not '
               + 'one timescale' }
        : undefined,
  }
}

/** `30` → `"30 s"`, `120` → `"2 min"` — a frame interval as a person would say it. */
const intervalLabel = (secs: number): string => {
  const r = (v: number) => Number(v.toFixed(2))
  return secs >= 60 ? `${r(secs / 60)} min` : `${r(secs)} s`
}

/** A µm param's value in the bag, or the default a run fills in where a chain node leaves it out. */
export function umValueOrDefault(key: string, ctx: Pick<AdvisorContext, 'images' | 'values' | 'params' | 'umScale'>): number {
  const v = heldFrame(ctx.values as ParamValues | undefined, key)
  if (typeof v === 'number') return v
  const p = findParamByKey(ctx.params, key)
  const d = p && scaledDefault(p, p.default, formUmScale(ctx))
  return typeof d === 'number' ? d : 0
}

/** µm/min to the precision a speed is read at: whole numbers from 10 up, one decimal below. */
const speedLabel = (v: number): string => `${v >= 10 ? Math.round(v) : Number(v.toFixed(1))}`

/**
 * What a speed setting (`unit: "um/min"`, tracking's `maxSpeed`) runs as: µm per frame at each
 * interval the selected images run at (`runSeconds`, as `speed_param_distance` reads them), never
 * below `minDistance` (`minSearchRadius`). A radius saved in µm per frame before the setting was a
 * speed (`framesKey`) runs as stored, minimum or not, and says so.
 */
export function speedRadiusAdvisory(
  value: unknown, param: AdvisorParam | undefined, ctx: Pick<AdvisorContext, 'images' | 'values' | 'umScale'>,
  minDistance: number,
): ParamAdvisory | null {
  const old = oldFrameValue(param, ctx.values as ParamValues | undefined, formUmScale(ctx))
  if (old !== undefined) {
    return { severity: 'warn', message: `Runs as ${speedLabel(old)} µm/frame, saved before speed`,
             tip: 'Set a speed to scale with the frame interval instead.' }
  }
  const speed = typeof value === 'number' ? value : Number(value)
  if (!Number.isFinite(speed) || !(speed > 0)) return null
  const secs = [...new Set((ctx.images ?? []).map(runSeconds))].sort((a, b) => a - b)
  if (!secs.length) return null
  const floor = Math.max(minDistance, 0)
  const radius = (s: number) => Math.max((speed * s) / 60, floor)
  const raised = secs.some(s => (speed * s) / 60 < floor) ? ' (raised to the minimum)' : ''
  const tip = 'The search radius per frame: speed × frame interval. Tracks can break well inside it.'
  if (secs.length === 1) {
    return { severity: 'ok', tip,
             message: `≈ ${speedLabel(radius(secs[0]))} µm/frame at ${intervalLabel(secs[0])}/frame${raised}` }
  }
  const lo = secs[0], hi = secs[secs.length - 1]
  return { severity: 'ok', tip,
           message: `≈ ${speedLabel(radius(lo))}–${speedLabel(radius(hi))} µm/frame across `
                  + `${intervalLabel(lo)}–${intervalLabel(hi)}/frame${raised}` }
}

/**
 * A `min` param read back as the frames it runs with at the selected images' intervals — the
 * conversion `time_param_frames` does per image at run time, so it is never hidden. A value still
 * saved in frames from before the setting was in minutes (`framesKey`) runs as stored, and says so.
 */
export function timeFramesAdvisory(value: unknown, param: AdvisorParam | undefined,
                                   ctx: Pick<AdvisorContext, 'images' | 'values' | 'umScale'>): ParamAdvisory | null {
  if (!param || param.unit !== 'min') return null
  const old = oldFrameValue(param, ctx.values as ParamValues | undefined, formUmScale(ctx))
  if (old !== undefined) {
    const run = storedFramesRun(param, old)
    return { severity: 'warn', message: `Runs as ${run.frames} frames, saved before minutes${run.capped ? ' (capped)' : ''}`,
             tip: 'Set a value to run in minutes instead.' }
  }
  const minutes = typeof value === 'number' ? value : Number(value)
  if (!Number.isFinite(minutes)) return null
  const rows = framesReadback(param, minutes, ctx.images)
  if (!rows.length) return null
  const bound = rows.some(r => r.capped) ? ' (capped)' : rows.some(r => r.floored) ? ' (raised to the minimum)' : ''
  if (rows.length === 1) {
    return { severity: 'ok', message: `≈ ${rows[0].frames} frames at ${intervalLabel(rows[0].secs)}/frame${bound}`,
             tip: 'Each image runs this many whole frames at its own interval.' }
  }
  const fs = rows.map(r => r.frames)
  return {
    severity: 'ok',
    message: `≈ ${Math.min(...fs)}–${Math.max(...fs)} frames across `
           + `${intervalLabel(rows[0].secs)}–${intervalLabel(rows[rows.length - 1].secs)}/frame${bound}`,
    tip: 'Each image runs this many whole frames at its own interval.',
  }
}

/**
 * Fetch a form-time advisory from the Julia backend. Use this INSTEAD of writing a client-side
 * mirror of a rule the runner already enforces: the same helper the task's `_run_task` calls at Run
 * time also serves this endpoint, so the two cannot drift. The rule lives in Julia
 * (`app/src/tasks/param_validators.jl` + a `register_param_validator!` call in the task file); the
 * frontend just picks a name and renders the reply.
 *
 * See `POST /api/tasks/validate` (`api/src/task_validate_api.jl`).
 */
export function backendAdvisor(funName: string, paramKey: string): ParamAdvisor {
  return {
    reloadOn: imagesKey,
    advise: (value, ctx, _param, signal) => validateOnBackend(funName, paramKey, value, ctx, signal),
  }
}

// The set of images matters (min sizeT across the selection is what most validators look at) —
// re-run when the picked images change even if the value hasn't. `sizeT` is on the payload the form
// already has, so a change there tracks a re-import, not just a re-selection.
const imagesKey = (ctx: AdvisorContext) => [(ctx.images ?? []).map(i => `${i.uid}:${i.sizeT ?? ''}`).join(',')]

/**
 * The same backend advisory, for any param the server stamped `backendAdvisory` (a Julia validator is
 * registered for this task + key — `stamp_backend_advisories!`, app/src/tasks/param_validators.jl).
 * The task comes from the form (`ctx.funName`), the key from the param. `paramAdvisor` returns it
 * for a stamped param before the type/key registry, so a shared key (`channels`, `model`) asks the
 * backend on the tasks that registered it and on no other.
 */
export const taskBackendAdvisor: ParamAdvisor = {
  // the images, plus any sibling the server says the verdict reads (`advisoryReloadOn`)
  reloadOn: (ctx, param) => [...imagesKey(ctx),
                             ...(param?.advisoryReloadOn ?? []).map(k => ctx.values?.[k])],
  advise: async (value, ctx, param, signal) =>
    ctx.funName && param?.key ? validateOnBackend(ctx.funName, param.key, value, ctx, signal) : null,
}

async function validateOnBackend(funName: string, paramKey: string, value: unknown,
                                 ctx: AdvisorContext, signal?: AbortSignal): Promise<ParamAdvisory | null> {
  try {
    // quiet: re-asked on every value change, so a failing validator would flood the log rail
    const body = await postJson('/api/tasks/validate', {
      funName, paramKey, value,
      projectUid:    ctx.projectUid ?? '',
      imageUids:     (ctx.images ?? []).map(i => i.uid).filter(Boolean),
      siblingValues: ctx.values ?? {},
    }, { quiet: true, signal })
    // The endpoint returns `null` (as JSON) when the validator had nothing useful to say. Fall
    // through to `null` on any other shape — an advisory is never load-bearing.
    if (!body || typeof body !== 'object') return null
    const b = body as Partial<ParamAdvisory>
    if (typeof b.severity !== 'string' || typeof b.message !== 'string' ||
        typeof b.tip !== 'string') return null
    return b as ParamAdvisory
  } catch {
    return null      // network failed / server down — silence beats an error banner
  }
}

/** Distinct VN prefixes from a pop list, first-seen order. Duplicates the `scopeValueNames` rule
 *  (`paramValues.ts`) so this file's advisor stays free of a task-value dependency. */
function _vnsFromPops(pops: readonly unknown[]): string[] {
  const seen = new Set<string>()
  const out: string[] = []
  for (const p of pops) {
    const s = String(p)
    if (!s || s.startsWith('/')) continue
    const idx = s.indexOf('/')
    if (idx <= 0) continue
    const vn = s.slice(0, idx)
    if (!seen.has(vn)) { seen.add(vn); out.push(vn) }
  }
  return out
}

/** Advisory for `popsToCluster` — see the registration comment for the invariant it defends. */
export const popsCompatAdvisor: ParamAdvisor = {
  // rerun on: images changing, their label sets shifting (a re-import can wipe a VN), a channel
  // rename (the advice quotes the names), or the pop pick
  reloadOn: ctx => [
    (ctx.images ?? []).map(i => `${i.uid}:${Object.keys(i.labels ?? {}).sort().join('/')}:${(i.channelNames ?? []).join('|')}`).join(','),
    JSON.stringify(ctx.values?.popsToCluster ?? []),
  ],
  advise: async (value, ctx, _param, signal) => {
    const pops = Array.isArray(value) ? value as unknown[] : []
    if (!pops.length) return null
    const vns = _vnsFromPops(pops)
    if (!vns.length) return null
    const imgs = ctx.images ?? []
    // (a) VN presence per image — client-side, `img.labels` is on the payload already
    const gapsPerImage: string[] = []
    for (const img of imgs) {
      const has = img.labels ?? {}
      const missing = vns.filter(v => !(v in has))
      if (missing.length) gapsPerImage.push(`${img.uid ?? '?'} (${missing.join(', ')})`)
    }
    // (b) channel names per VN, one backend hop — only when multi-VN. Reuses the multi-VN branch of
    // /api/gating/channels; single-VN would carry nothing to compare.
    let chanMsg: string | null = null
    if (vns.length >= 2 && imgs[0]?.uid && ctx.projectUid) {
      try {
        const d = await getJson<{ channelNamesPerVn?: Record<string, string[]> }>('/api/gating/channels', {
          query: { projectUid: ctx.projectUid, imageUid: imgs[0].uid, valueNames: vns.join(','), popType: 'track' },
          signal,
        }) ?? {}
        const perVn = d.channelNamesPerVn ?? {}
        const ref = perVn[vns[0]] ?? []
        const mismatched = vns.slice(1).some(v => {
          const list = perVn[v] ?? []
          return list.length !== ref.length || list.some((c, i) => c !== ref[i])
        })
        if (mismatched) {
          chanMsg = vns.map(v => `${v}: [${(perVn[v] ?? []).join(', ')}]`).join(' vs ')
        }
      } catch { /* silence — advisory never load-bearing */ }
    }
    if (!gapsPerImage.length && !chanMsg) return null
    const parts: string[] = []
    if (chanMsg) parts.push('channel names differ across VNs')
    if (gapsPerImage.length) parts.push(`${gapsPerImage.length} image${gapsPerImage.length > 1 ? 's' : ''} missing a VN`)
    const tipParts: string[] = []
    if (chanMsg) tipParts.push(`Channel names must match for intensity features to be comparable — ${chanMsg}.`)
    if (gapsPerImage.length) tipParts.push(
      `Missing: ${gapsPerImage.slice(0, 4).join('; ')}${gapsPerImage.length > 4 ? '; …' : ''}.`)
    return {
      severity: 'warn',
      message: parts.join(' — '),
      tip: tipParts.join(' '),
    }
  },
}

// ── pyramid levels — advises the omezarr importer's `pyramidLevels` field ──────────────────────
//
// Peeks the source file's XY through `/api/import/peek-pyramid` (metadata only, no pixels) and
// says which level count fits the tiering rule (peek_pyramid_run.py::target_for_shape). Two-tier:
// 256 for a timelapse (each frame is a fetch, deeper = smoother playback), the import's chunk for a
// still (matches `qc.jl::pyramid_layout` so pre-import advice and post-import QC agree).
//
// The cache lives in `pyramidPeek.ts` — shared with `TaskRunner`, which reads it synchronously
// to pre-fill the field on form load. `ManageImagesModule.submitRegister` primes it eagerly on
// add so the form's first open finds the recommendation already settled. Silent when the source
// is missing (already-imported image, or a format the fast-path readers can't handle).

import {
  primePyramidPeek, cachedPyramidPeek, isPeekInFlight, isFastPeekPath,
  pyramidPeekRev, type PeekResult,
} from './pyramidPeek'

/** Deepest-level XY (+Z when the source is a stack) at N levels of the source dims. Powers-of-two
 *  downsampling matches what bioformats2raw actually writes, so the number the advisor shows is
 *  the number the imported store will have. */
export function pyramidDeepestDims(
  n: number, peek: Pick<PeekResult, 'nX' | 'nY' | 'nZ'>,
): { w: number; h: number; z: number | null } | null {
  const nx = peek.nX, ny = peek.nY
  if (!nx || !ny || nx <= 0 || ny <= 0) return null
  const scale = 2 ** Math.max(0, Math.floor(n) - 1)
  return {
    w: Math.max(1, Math.ceil(nx / scale)),
    h: Math.max(1, Math.ceil(ny / scale)),
    z: (peek.nZ && peek.nZ > 1) ? peek.nZ : null,
  }
}

function _formatDeepest(d: { w: number; h: number; z: number | null }): string {
  return d.z !== null ? `${d.w}×${d.h}×${d.z}` : `${d.w}×${d.h}`
}

export function pyramidLevelsAdvisory(
  value: unknown, peek: PeekResult | null,
): ParamAdvisory | null {
  if (!peek || peek.reader === 'unsupported' || peek.reader === 'error') return null
  const rec = peek.recommendedPyramidLevels
  if (!rec || rec <= 0) return null
  const nRaw = Number(value)
  const n = Number.isFinite(nRaw) && nRaw > 0 ? Math.floor(nRaw) : rec
  const current = pyramidDeepestDims(n, peek)
  if (!current) return null
  // Severity: neutral if the user is already at (or above) the recommendation, warn if below —
  // a shallower pyramid means zoomed-out reads pull more data. Same rule as `qc.jl::pyramid_layout`.
  const behind = n < rec
  const playback = (peek.nT ?? 1) > 1
  const reason = playback ? 'playback' : 'still'
  // Message: current-N always shown ("this is what you'll get"). The recommendation is called out
  // ONLY when it disagrees — otherwise the value is right and the extra clause is noise. Two lines
  // (separated by `\n`, rendered by `.param-advisory` in ParamRenderer's `white-space: pre-line`)
  // rather than one long "A · B" run — cheaper to scan when both halves carry dims.
  const parts = [`${n} level${n === 1 ? '' : 's'} → deepest ${_formatDeepest(current)}`]
  if (n !== rec) {
    const suggested = pyramidDeepestDims(rec, peek)
    if (suggested) parts.push(`Suggested: ${rec} (${_formatDeepest(suggested)}) for ${reason}`)
  }
  return {
    severity: behind ? 'warn' : 'ok',
    message: parts.join('\n'),
    tip: `Deepest level shrinks by 2× per level. Suggested N picks the smallest that fits ${peek.targetChunk ?? '—'} px on the long XY side — 256 for a timelapse (each frame is a fetch, smaller is smoother), the import chunk for a still (matches the post-import QC finding qc.jl::pyramid_layout).`,
  }
}

// Every `unit: "min"` param, whatever its key: the frames it runs with at each selected interval.
const MINUTES_ADVISOR: ParamAdvisor = {
  reloadOn: (ctx, param) => [(ctx.images ?? [])
    .map(i => `${i.timeIncrement ?? ''}:${i.timeIncrementUnit ?? ''}`).join(','),
    oldFrameValue(param, ctx.values as ParamValues | undefined, formUmScale(ctx)) ?? null],
  advise: async (value, ctx, param) => timeFramesAdvisory(value, param, ctx),
}

export const PARAM_ADVISORS: Record<string, ParamAdvisor> = {
  // Peek the source file for a level-count recommendation. Registered under the KEY (only the
  // omezarr importer has a `pyramidLevels` param). Silently no-op when the setting is off.
  //
  // Two peek priming strategies (see pyramidPeek.ts): fast-reader formats (.tif/.lif/.ims) are
  // primed on set-add and are already settled by the time the wizard opens; JVM-only formats
  // (.czi/.nd2/.oir/...) are primed LAZILY here — the fetch fires on wizard open, the advisor
  // shows a "Peeking source dims…" placeholder, and `pyramidPeekRev()` in `reloadOn` re-runs
  // this once the peek settles (~2 s cold for the JVM cold-start). The peek is a NO-AWAIT
  // trigger so `advise` can return the placeholder synchronously — awaiting would block the
  // first render for the whole JVM spin.
  pyramidLevels: {
    reloadOn: ctx => [ctx.images?.[0]?.uid, ctx.images?.[0]?.oriPath ?? '', pyramidPeekRev()],
    advise: async (value, ctx) => {
      // Lazy import: avoid a top-level dep between advisors and the settings store (advisors run in
      // every task form and the store's Pinia setup shouldn't be a load-time requirement for a test).
      const { useSettingsStore } = await import('../stores/settings')
      if (!useSettingsStore().importPyramidAdvisor) return null
      const img = ctx.images?.[0]
      const oriPath = img?.oriPath
      if (!oriPath) return null

      const cached = cachedPyramidPeek(oriPath)
      // Fast-reader path — the set-add primer already settled this. Just render.
      if (cached !== undefined) return pyramidLevelsAdvisory(value, cached)

      // Not primed yet. Fast extensions will be picked up by the set-add primer any moment; JVM
      // extensions need a lazy trigger here — the wizard is what motivates paying the JVM cost.
      if (!isFastPeekPath(oriPath)) primePyramidPeek(oriPath)

      // Still in flight (either fast primer racing us, or the JVM peek we just kicked off): show
      // a placeholder so the field doesn't look ignored. The rev counter re-runs us on settle.
      if (isPeekInFlight(oriPath)) {
        return {
          severity: 'ok',
          message: 'Peeking source dims…',
          tip: 'Reading the source file\'s XY through Bio-Formats to suggest a level count. Cold '
             + 'JVM start takes a couple of seconds; the recommendation appears when it lands.',
        }
      }
      // Race — fell through before the fetch was registered. `reloadOn(pyramidPeekRev)` will
      // pick it up on the next tick.
      return null
    },
  },

  // Registered under the KEY, not `chipSelect`: every chipSelect in every task would match the type,
  // and this judgement is about what a temporal LAG means.
  temporalScales: {
    // the anchor is the selected images' coarsest interval, and the phrasing depends on the mode
    reloadOn: ctx => [(ctx.images ?? []).map(i => `${i.uid}:${i.timeIncrement ?? ''}`).join(','),
                      ctx.values?.temporalScaleMode],
    advise: async (value, ctx) =>
      temporalSpanAdvisory(value, ctx.images, ctx.values?.temporalScaleMode),
  },

  // Tracking's speed, read back as the per-frame search radius at each selected image's interval.
  // Registered under the KEY: `float` is the widget type and would match every float in every task.
  maxSpeed: {
    reloadOn: (ctx, param) => [(ctx.images ?? [])
      .map(i => `${i.uid}:${i.timeIncrement ?? ''}:${i.timeIncrementUnit ?? ''}`).join(','),
      umValueOrDefault('minSearchRadius', ctx), oldFrameValue(param, ctx.values as ParamValues | undefined, formUmScale(ctx)) ?? null],
    advise: async (value, ctx, param) =>
      speedRadiusAdvisory(value, param, ctx, umValueOrDefault('minSearchRadius', ctx)),
  },

  // ASYNC, not pure: the frame extent belongs to the ACTIVE image version, and only its store knows
  // it. `/api/images/geometry` reads it off that version (omit `valueName` ⇒ the ACTIVE one, which
  // is what the task will run against).
  // Keyed by the active version + its data revision (`activeGeometryOpts`): a crop or correction that
  // re-points the active version merges into the same image object, uid unchanged.
  anisotropyBoxUm: {
    reloadOn: ctx => {
      const img = ctx.images?.[0]
      return [img?.uid, img?.activeValueName, img?.filepath, img?.uid ? ctx.dataVersion?.[img.uid] ?? 0 : 0]
    },
    advise: async (value, ctx) => {
      const img = ctx.images?.[0]
      if (!img?.uid || !ctx.projectUid) return null
      const geom = await frameGeometry(ctx.projectUid, img.uid, pixelSizeUm(img.physicalSizeX, axisUnit(img, 'X')),
                                       activeGeometryOpts(img, ctx.dataVersion?.[img.uid]))
      return anisoGridAdvisory(value, geom)
    },
  },

  // Every image-version picker in every task, which is the point: the mismatch is not a property of
  // one task, it is a property of the widget. Purely local — the image payload already carries both
  // the version list and the active name, so this never awaits.
  // A label set's output name: warn before Run when it is taken and Overwrite existing is off.
  // Registered under the TYPE, so it checks the namespace — other `valueNameInput`s name other things.
  valueNameInput: {
    reloadOn: ctx => [ctx.values?.overwrite, (ctx.images ?? []).map(i =>
      `${i.uid}:${Object.keys(i.labels ?? {}).join('|')}:${Object.keys(i.branchLabels ?? {}).join('|')}`)
      .join(',')],
    advise: async (value, ctx, param) => param?.namespace === 'labels'
      ? labelsTakenAdvisory(value, ctx.images, ctx.values, param.outputRegistry ?? 'labels') : null,
  },

  valueNameSelection: {
    // the active version changes under the form (a correction finishing mid-session re-points it), and
    // a task adds a version: the verdict reads both
    reloadOn: ctx => [(ctx.images ?? [])
      .map(i => `${i.uid}:${i.activeValueName ?? ''}:${Object.keys(i.filepaths ?? {}).join('|')}`
        + `:${JSON.stringify(i.intensitySources ?? {})}`).join(',')],
    advise: async (value, ctx, param) =>
      isImageVersionField(param?.field)
        ? imageVersionAdvisory(value, ctx.images, param?.preferCalibrated === true) : null,
  },

  // Smoothing's Gaussian. Registered under the KEY: `float` is the widget type and would match every
  // slider in every task, and the judgement here is about what the SMOOTHING pipeline does with it.
  // SUPPORT's temporal window. Backend-served (`/api/tasks/validate`) — the rule lives in
  // `app/src/tasks/opticalFlow/train_support_denoise.jl` next to the runner that enforces it, so
  // the pre-run line and the post-Run refusal cannot drift.
  inputFrames: backendAdvisor('opticalFlow.trainSupportDenoise', 'inputFrames'),

  spatialSigma: {
    // the verdict depends on the statistic and window beside it, so it has to re-run when they change
    reloadOn: ctx => [ctx.values?.temporalStat, temporalWindow(ctx)],
    advise: async (value, ctx) => spatialSigmaAdvisory(value, ctx.values?.temporalStat, temporalWindow(ctx)),
  },

  // Cellpose model dropdown. `model` is the KEY on `segment.cellpose.json` (and also on
  // `segment.coastal.json`), so the advisor self-gates on `optionsFrom === 'cellposeModels'`. A DINO
  // model without its env is said on every platform; the v3 advice fires only on osx-arm64 — see
  // `cellposeModelAdvisory` for the decision matrix.
  model: {
    // env-installed state changes when the install job completes (`stores/ws.ts` invalidates the
    // cache) — the watch on `val` in `ParamRenderer` doesn't cover it, so re-run whenever the picker
    // is touched OR the panel remounts. Cheap: `getSystemEnvs()` is cached and served from a small
    // JSON endpoint.
    advise: async (value, _ctx, param) => {
      if (param?.optionsFrom !== 'cellposeModels') return null
      const envs = await getSystemEnvs()
      if (!envs) return null
      const v3 = envs.envs['cellpose-v3']
      const backend = param.options?.find(o => o.value === value)?.backend
      // the v3 advice quotes Cellpose-SAM's speed, so a DINO model gets only its own
      if (backend === 'dino') return cellposeDinoAdvisory(backend, envs.envs['cellpose-dino'])
      return cellposeModelAdvisory(value, envs.platform, !!v3?.installed)
    },
  },

  // Cluster-tracks / cluster-pops compatibility check. A joint clustering only makes sense when the
  // selected pops sit on VNs that (a) exist on every selected image, and (b) share the same channel
  // names — otherwise `mean_intensity_0` means different molecules on different rows. Not a blocker:
  // R permitted the union with NA→0, but we prefer the flag so a genuine mistake doesn't get
  // silently zero-padded. Registered under the KEY (both `clustTracks.cluster` and
  // `clustPops.cluster` name their pop param `popsToCluster`).
  popsToCluster: popsCompatAdvisor,

  motionDimsSelection: {
    // the data revision too: tracking adds the track columns to the SAME image (uid unchanged)
    reloadOn: ctx => {
      const uid = ctx.images?.[0]?.uid
      return [uid, ctx.values?.valueName, uid ? ctx.dataVersion?.[uid] ?? 0 : 0]
    },
    advise: async (value, ctx, _param, signal) => {
      const img = ctx.images?.[0]
      if (!img || !ctx.projectUid) return null
      const vn = (ctx.values?.valueName as string) ?? 'default'
      try {
        // quiet 400: the server's answer for a segmentation not made yet (no labelProps) — a normal state
        return motionDimsAdvisory(value, await getJson<MotionDims>('/api/tracking/motion-dims',
          { query: { projectUid: ctx.projectUid, imageUid: img.uid, valueName: vn }, quiet: [400], signal }))
      } catch {
        return null      // an advisory is never load-bearing; silence beats an error banner
      }
    },
  },
}

/** Type wins over key — see the note on the registry. */
// Geometry is memoised per (project, image): the advisory re-runs on every slider tick, but the
// frame extent does not depend on the value — only the arithmetic does. One metadata read per image,
// not per keystroke. Kept here rather than made a contract concept: one advisor needs it, and a
// `fetch`-then-`compute` third kind would be machinery for a single case.
const _geomCache = new Map<string, Promise<FrameGeometry | null>>()

// `version` names the version to read (omitted ⇒ the active one) and `rev` is any extra cache key —
// the image table passes the active filename + data revision so a re-run or a version switch re-reads.
export function frameGeometry(
  projectUid: string, imageUid: string, umPerPx?: number | null,
  opts: { version?: string | null, rev?: string | number } = {},
): Promise<FrameGeometry | null> {
  const key = `${projectUid}|${imageUid}|${opts.version ?? ''}|${opts.rev ?? ''}`
  const hit = _geomCache.get(key)
  if (hit) return hit.then(g => g && { ...g, umPerPx })
  const p = (async (): Promise<FrameGeometry | null> => {
    try {
      const d = await getJson<{ sizeX?: number; sizeY?: number; sizeT?: number; sizeZ?: number
                                sizeC?: number; bytesPerVoxel?: number }>('/api/images/geometry',
        { query: { projectUid, imageUid, valueName: opts.version || undefined } })
      if (!d?.sizeX || !d.sizeY) return null
      return { sizeX: d.sizeX, sizeY: d.sizeY, sizeT: d.sizeT ?? 1, sizeZ: d.sizeZ ?? 1, sizeC: d.sizeC ?? 1,
               bytesPerVoxel: d.bytesPerVoxel ?? 2 }
    } catch {
      return null      // an advisory is never load-bearing; silence beats an error banner
    }
  })()
  _geomCache.set(key, p)
  return p.then(g => g && { ...g, umPerPx })
}

/** The `frameGeometry` opts for an image's ACTIVE version at its current data revision — the active
 *  name, plus the active filename and `project.dataVersion[uid]` as `rev`, so a version switch, a
 *  re-run or a crop/correction re-reads instead of serving the extent cached for the old one. The ONE
 *  key every caller that wants "the active version, now" passes. */
export function activeGeometryOpts(
  img: { activeValueName?: string | null; filepath?: string | null }, dataRev?: number | null,
): { version: string | null; rev: string } {
  return { version: img.activeValueName ?? null, rev: `${img.filepath ?? ''}|${dataRev ?? 0}` }
}

/** Drop cached geometry — call after anything that can change a version's extent (crop, correction),
 *  and wherever `project.dataVersion` is reset (a project load): a `rev` counted from 0 again would
 *  otherwise hit the extent cached for the store before an in-place re-run. */
export function clearFrameGeometryCache(): void { _geomCache.clear() }

/** The advisory watch's key: the param, its value, its advisor's `reloadOn` and each image's data
 *  revision, as ONE string, so the watch fires when one of them changes and not merely because the
 *  form rebuilt its context (a fresh array under `deep` fired on every param write). The data revision
 *  (`dataVersion`, bumped when a task finishes on the image) re-asks every advisor after a run, whatever
 *  its `reloadOn` names. Every `reloadOn` returns plain values — strings, numbers, a sibling param's
 *  value — which is what makes a JSON key exact. */
export function advisoryReloadKey(paramKey: string, value: unknown, reloadOn: unknown[] | undefined,
                                  ctx: Pick<AdvisorContext, 'images' | 'dataVersion'>): string {
  const revs = (ctx.images ?? []).map(i => `${i.uid}:${(i.uid && ctx.dataVersion?.[i.uid]) || 0}`).join(',')
  return JSON.stringify([paramKey, value ?? null, reloadOn ?? null, revs])
}

export function paramAdvisor(param: AdvisorParam): ParamAdvisor | undefined {
  if (param.backendAdvisory) return taskBackendAdvisor
  if (param.unit === 'min') return MINUTES_ADVISOR
  return (param.type ? PARAM_ADVISORS[param.type] : undefined)
    ?? (param.key ? PARAM_ADVISORS[param.key] : undefined)
}
