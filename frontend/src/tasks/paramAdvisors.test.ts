import { describe, it, expect, vi } from 'vitest'
import {
  anisoGridEstimate, anisoGridAdvisory, motionDimsAdvisory, imageVersionAdvisory, formatBytes,
  paramAdvisor, spatialSigmaAdvisory, temporalSpanAdvisory, backendAdvisor, taskBackendAdvisor, popsCompatAdvisor,
  cellposeDinoAdvisory, cellposeModelAdvisory, pyramidLevelsAdvisory, speedRadiusAdvisory, pyramidDeepestDims, labelsTakenAdvisory, freeLabelName,
  ANISO_BYTES_PER_BOX_PER_FRAME, ANISO_WARN_BYTES, ANISO_MIN_BOX_PX, type AdvisorParam, type AdvisorContext,
} from './paramAdvisors'
import { isImageVersionField, preferredValueName } from './paramValues'

// EaMaVq's ACTIVE (drift-corrected) version — 544x548, not the 512x512 of its default import. That
// gap is the whole reason this takes version geometry rather than a per-image stored size.
const EAMAVQ = { sizeX: 548, sizeY: 544, sizeT: 201, umPerPx: 0.596 }

describe('anisoGridEstimate', () => {
  it('converts µm → px with the image pixel size and grids the frame', () => {
    const e = anisoGridEstimate(5, EAMAVQ)!
    expect(e.boxPx).toBe(8)                        // 5 / 0.596 = 8.39 → 8
    expect(e.grid).toEqual([68, 69])               // ceil(544/8), ceil(548/8)
    expect(e.frames).toBe(201)
    expect(e.clamped).toBe(false)
  })

  it('is the SAME cost model as the Julia handler', () => {
    // `_aniso_grid_bytes(n_boxes, n_frames) = n_boxes * 40 * n_frames` in branching.jl. Pinned on
    // both sides for the same input: 1296 boxes (a 36×36 grid) over 201 frames.
    expect(1296 * ANISO_BYTES_PER_BOX_PER_FRAME * 201).toBe(10_419_840)
    expect(ANISO_BYTES_PER_BOX_PER_FRAME).toBe(40)
    expect(ANISO_WARN_BYTES).toBe(100_000_000)     // _ANISO_SIDECAR_WARN_BYTES
    expect(ANISO_MIN_BOX_PX).toBe(3)               // _ANISO_MIN_BOX_PX
  })

  it('bytes scale as 1/spacing² — halving the spacing quadruples the file', () => {
    const coarse = anisoGridEstimate(10, EAMAVQ)!
    const fine   = anisoGridEstimate(5, EAMAVQ)!
    // not exactly 4x because the box is rounded to whole pixels and the grid ceils, so assert the
    // relationship rather than a bogus exact multiple
    const ratio = fine.bytes / coarse.bytes
    expect(ratio).toBeGreaterThan(3.5)
    expect(ratio).toBeLessThan(4.5)
  })

  it('clamps a sub-pixel spacing and flags that it did', () => {
    const e = anisoGridEstimate(0.5, EAMAVQ)!      // 0.5 / 0.596 = 0.84 px
    expect(e.boxPx).toBe(ANISO_MIN_BOX_PX)
    expect(e.clamped).toBe(true)
  })

  it('treats µm as px on an uncalibrated image — matching the Julia fallback', () => {
    const e = anisoGridEstimate(8, { sizeX: 548, sizeY: 544, sizeT: 1, umPerPx: null })!
    expect(e.boxPx).toBe(8)                        // no conversion applied
    expect(e.frames).toBe(1)
  })

  it('returns null when the geometry is missing rather than guessing', () => {
    // an image imported before SizeX/SizeY were recorded — a metadata resync backfills them
    expect(anisoGridEstimate(5, { sizeX: 0, sizeY: 0, sizeT: 10, umPerPx: 0.5 })).toBeNull()
    expect(anisoGridEstimate(5, undefined)).toBeNull()
    expect(anisoGridEstimate(0, EAMAVQ)).toBeNull()
    expect(anisoGridEstimate(NaN, EAMAVQ)).toBeNull()
  })

  it('a single 2D frame is cheap at a fine spacing — the reason a static threshold would be wrong', () => {
    const still = anisoGridEstimate(1, { sizeX: 512, sizeY: 512, sizeT: 1, umPerPx: 0.5 })!
    expect(still.bytes).toBeLessThan(ANISO_WARN_BYTES)
    const movie = anisoGridEstimate(1, EAMAVQ)!
    expect(movie.bytes).toBeGreaterThan(ANISO_WARN_BYTES)
  })
})

describe('anisoGridAdvisory', () => {
  it('reports the grid and size, ok at the default', () => {
    const a = anisoGridAdvisory(5, EAMAVQ)!
    expect(a.severity).toBe('ok')
    expect(a.message).toContain('69×68')
    expect(a.message).toMatch(/MB/)
    expect(a.tip).toContain('1/spacing²')
  })

  it('warns when the stored grid gets large, without forbidding it', () => {
    // 2 µm / 0.596 = 3.36 px — fine, but NOT clamped, so this exercises the size branch alone
    const a = anisoGridAdvisory(2, EAMAVQ)!
    expect(a.severity).toBe('warn')
    expect(a.message).toContain('large')
    expect(a.tip).toContain('not a limit')
  })

  it('when a spacing is BOTH clamped and huge, the clamp wins but the size is still shown', () => {
    // 1 µm on this image is 1.68 px → clamped. The clamp is the more fundamental fact (the setting
    // is not being honoured at all), but the user still needs the size, so the line carries both.
    const a = anisoGridAdvisory(1, EAMAVQ)!
    expect(a.severity).toBe('warn')
    expect(a.message).toContain('clamped')
    expect(a.message).toMatch(/MB/)
  })

  it('warns about a clamp, naming the pixel size that caused it', () => {
    const a = anisoGridAdvisory(0.5, EAMAVQ)!
    expect(a.severity).toBe('warn')
    expect(a.message).toContain('clamped')
    expect(a.tip).toContain('0.596')
  })

  it('flags calibration as a DATA-quality signal, separate from the advice', () => {
    // ok setting + bad data: the message is an ordinary "this is fine", but the flag says the µm
    // you typed are not µm at all. Changing the spacing would not fix that — hence a flag.
    const uncal = anisoGridAdvisory(8, { sizeX: 512, sizeY: 512, sizeT: 1, umPerPx: null })!
    expect(uncal.severity).toBe('ok')
    expect(uncal.flag!.severity).toBe('warn')
    expect(uncal.flag!.tip).toContain('read as pixels')

    const cal = anisoGridAdvisory(5, EAMAVQ)!
    expect(cal.flag!.severity).toBe('ok')
    expect(cal.flag!.tip).toContain('0.596')
  })

  it('keeps the flag on every branch, including the warning ones', () => {
    for (const v of [5, 2, 1]) {
      expect(anisoGridAdvisory(v, EAMAVQ)!.flag).toBeDefined()
    }
  })

  it('says nothing when it cannot compute', () => {
    expect(anisoGridAdvisory(5, null)).toBeNull()
  })
})

describe('motionDimsAdvisory', () => {
  const M = (over: Record<string, unknown> = {}) => ({
    dims: 3, zUsed: true, confidence: 'high', reason: '',
    metrics: { nSteps: 500, autocorrZ: 0.4, persist2D: 0.5, persist3D: 0.6 }, ...over,
  }) as Parameters<typeof motionDimsAdvisory>[1]

  it('3D with high confidence is ok', () => {
    const a = motionDimsAdvisory('auto', M())!
    expect(a.severity).toBe('ok')
    expect(a.message).toContain('3D recommended')
  })

  it('2D states the jitter share the detector found, also where z autocorrelation is above 0', () => {
    const a = motionDimsAdvisory('auto', M({ dims: 2, confidence: 'high',
      metrics: { nSteps: 500, autocorrZ: 0.05, zJitterShare: 0.67 } }))!
    expect(a.message).toBe('2D recommended')
    expect(a.tip).toContain('At least 67% of the z step variance is jitter')
    expect(a.flag!.severity).toBe('fail')
  })

  it('2D at low confidence is a warn', () => {
    const a = motionDimsAdvisory('auto', M({ dims: 2, confidence: 'low',
      metrics: { nSteps: 500, autocorrZ: 0.05 } }))!
    expect(a.severity).toBe('warn')
    expect(a.message).toContain('2D recommended')
  })

  it('a 2D segmentation reads as 2D, not as a missed motion cutoff', () => {
    const a = motionDimsAdvisory('auto', M({ dims: 2, zUsed: false, confidence: 'high',
      reason: 'no z axis (2D segmentation)', metrics: {} }))!
    expect(a.severity).toBe('ok')
    expect(a.message).toBe('2D — no z to track in')
    expect(a.tip).toBe('no z axis (2D segmentation)')
    expect(a.flag).toBeUndefined()
  })

  it('untracked 3D data is not called a 3D recommendation', () => {
    const a = motionDimsAdvisory('auto', M({ dims: 3, confidence: 'low',
      reason: 'no tracks yet — z is assessed once tracking has run', metrics: {} }))!
    expect(a.message).not.toContain('recommended')
    expect(a.tip).toContain('no tracks yet')
  })

  it('too few steps says so instead of implying a verdict', () => {
    const a = motionDimsAdvisory('auto', M({ metrics: { nSteps: 12 } }))!
    expect(a.severity).toBe('warn')
    expect(a.message).toContain('too few steps')
    expect(a.tip).toContain('12 track steps')
  })

  it('an explicit override reports what it is doing, and does not nag', () => {
    const a = motionDimsAdvisory('2D', M())!
    expect(a.severity).toBe('ok')
    expect(a.message).toContain('using 2D')
  })

  it('carries a SEPARATE z-quality flag — merging it into the severity loses information', () => {
    // this was lost when the advisory was first generalised and had to be restored: the
    // recommendation ("2D recommended", a mild note) and the data quality ("z is jitter", severe)
    // are two different statements and the user reads both at a glance.
    const jitter = motionDimsAdvisory('auto', M({ dims: 2, confidence: 'high',
      metrics: { nSteps: 500, autocorrZ: -0.2 } }))!
    expect(jitter.severity).toBe('warn')                 // the recommendation itself is just a note
    expect(jitter.flag!.severity).toBe('fail')           // the z-axis, though, is bad
    expect(jitter.flag!.tip).toContain('jitter')

    const good = motionDimsAdvisory('auto', M())!
    expect(good.flag!.severity).toBe('ok')
    expect(good.flag!.tip).toContain('real migration')

    const borderline = motionDimsAdvisory('auto', M({ confidence: 'low' }))!
    expect(borderline.flag!.severity).toBe('warn')
    expect(borderline.flag!.tip).toContain('borderline')
    // 3D kept because Z was unclear: the tip must not say the movie shows real migration in Z
    expect(borderline.tip).not.toContain('real migration')
    expect(borderline.tip).toContain('so it is kept')
  })

  it('no flag when the user overrode the recommendation, or when there is nothing to assess', () => {
    expect(motionDimsAdvisory('2D', M())!.flag).toBeUndefined()
    expect(motionDimsAdvisory('auto', M({ metrics: { nSteps: 12 } }))!.flag).toBeUndefined()
  })

  it('no assessment → no advisory', () => {
    expect(motionDimsAdvisory('auto', null)).toBeNull()
  })
})

// ── image version ──────────────────────────────────────────────────────────────────────────────
//
// The case this exists for, from live data: `WIaUjL/p6t4mC` is active on `afCorrected` (605x617,
// drift-corrected) and was re-segmented on `default` (the 512x512 raw import). The run said done and
// the labels were displaced in XY in the viewer, because a 512x512 label store was laid over a
// 605x617 image. Both versions are used throughout as the realistic pair.
const P6T4MC = {
  uid: 'p6t4mC',
  activeValueName: 'afCorrected',
  filepaths: { default: 'ccidImage.ome.zarr', driftCorrected: 'd.zarr', afCorrected: 'af.zarr' },
}

describe('imageVersionAdvisory', () => {
  it('warns, and names the version to switch to, when the pick is not the active one', () => {
    const a = imageVersionAdvisory('default', [P6T4MC])!
    expect(a.severity).toBe('warn')
    expect(a.message).toContain('afCorrected')       // the fix is IN the one line, not only the tip
    expect(a.tip).toContain('afCorrected')
  })

  it('confirms the ordinary case rather than going quiet on it', () => {
    // silence here would be ambiguous with "this widget has no advisory" — the picker should say
    // which of the two states it is in
    const a = imageVersionAdvisory('afCorrected', [P6T4MC])!
    expect(a.severity).toBe('ok')
    expect(a.message).toBe('active version')
  })

  it('an intensity picker warns on a denoised version and names the version to measure from', () => {
    const img = { uid: 'a', activeValueName: 'denoised',
                  filepaths: { default: 'i.zarr', driftCorrected: 'd.zarr', denoised: 'n.zarr' },
                  intensitySources: { denoised: 'driftCorrected' } }
    const warn = imageVersionAdvisory('denoised', [img], true)!
    expect(warn.severity).toBe('warn')
    expect(warn.message).toContain('denoised intensities')
    expect(warn.tip).toContain('"driftCorrected"')
    // the version it was made from is the right answer there, not "not the active version"
    const ok = imageVersionAdvisory('driftCorrected', [img], true)!
    expect(ok.severity).toBe('ok')
    expect(ok.message).toContain('denoised')
    // a plain version picker keeps judging against the active version
    expect(imageVersionAdvisory('driftCorrected', [img])!.severity).toBe('warn')
  })

  it('an intensity picker warns on a version holding denoised pixels even when no source lines up', () => {
    // denoised BEFORE drift correction: `driftCorrected` is denoised too and nothing aligned is calibrated
    const img = { uid: 'a', activeValueName: 'driftCorrected',
                  filepaths: { default: 'i.zarr', driftCorrected: 'd.zarr', denoised: 'n.zarr' },
                  intensitySources: { denoised: 'default', driftCorrected: '' } }
    const a = imageVersionAdvisory('driftCorrected', [img], true)!
    expect(a.severity).toBe('warn')
    expect(a.tip).toContain('no version without it lines up')
  })

  it('says nothing when there is only one version — nothing to get wrong', () => {
    expect(imageVersionAdvisory('default', [
      { uid: 'a', activeValueName: 'default', filepaths: { default: 'i.zarr' } },
    ])).toBeNull()
  })

  it('says nothing about a name no selected image has — an upstream chain output, not a mistake', () => {
    // `ParamContext.extraValueNames`: a whiteboard node's output ("smoothed") is selectable
    // before it exists on disk. There is nothing to compare it to, so silence is the honest answer.
    expect(imageVersionAdvisory('smoothed', [P6T4MC])).toBeNull()
  })

  it('counts the images that are off, rather than judging the selection by its first image', () => {
    const onIt = { uid: 'b', activeValueName: 'default', filepaths: P6T4MC.filepaths }
    const a = imageVersionAdvisory('default', [P6T4MC, onIt, { ...P6T4MC, uid: 'c' }])!
    expect(a.severity).toBe('warn')
    expect(a.message).toBe('not the active version on 2 of 3 images')
  })

  it('reports the spread instead of offering one image\'s version to all of them', () => {
    const other = { uid: 'b', activeValueName: 'driftCorrected', filepaths: P6T4MC.filepaths }
    const a = imageVersionAdvisory('default', [P6T4MC, other])!
    expect(a.message).toBe('not the active version')          // no single name to offer
    expect(a.tip).toContain('2 different versions')
    expect(a.tip).not.toContain('Pick "')
  })

  it('treats a missing active name as `default` — an image that never had a version registered', () => {
    const raw = { uid: 'z', filepaths: { default: 'i.zarr', smoothed: 's.zarr' } }
    expect(imageVersionAdvisory('default', [raw])!.severity).toBe('ok')
    expect(imageVersionAdvisory('smoothed', [raw])!.severity).toBe('warn')
  })

  it('has nothing to say with no images, no value, or a non-string value', () => {
    expect(imageVersionAdvisory('default', [])).toBeNull()
    expect(imageVersionAdvisory('default', undefined)).toBeNull()
    expect(imageVersionAdvisory('', [P6T4MC])).toBeNull()
    expect(imageVersionAdvisory(null, [P6T4MC])).toBeNull()
  })
})

describe('the valueNameSelection advisor reloads on the version list', () => {
  it('a version added by a task (same uid, same active) changes its reload key', () => {
    const adv = paramAdvisor({ type: 'valueNameSelection', key: 'valueName', field: 'filepaths' })!
    const img = { uid: 'i1', activeValueName: 'default', filepaths: { default: 'a.zarr' } }
    const before = JSON.stringify(adv.reloadOn!({ images: [img] }))
    const after = JSON.stringify(adv.reloadOn!({ images: [{ ...img, filepaths: { ...img.filepaths, denoised: 'b.zarr' } }] }))
    expect(after).not.toBe(before)
  })
})

describe('the valueNameSelection advisor only speaks about IMAGE VERSIONS', () => {
  const run = (field: string | undefined) =>
    paramAdvisor({ type: 'valueNameSelection', key: 'valueName', field })!
      .advise('default', { images: [P6T4MC] }, { type: 'valueNameSelection', key: 'valueName', field })

  it('advises on `filepaths`, and on an absent field (which means filepaths)', async () => {
    expect((await run('filepaths'))!.severity).toBe('warn')
    expect((await run(undefined))!.severity).toBe('warn')
  })

  it('stays silent on label sets and spatial graphs — neither has an "active"', async () => {
    // same widget, same key (`valueName` on branching / bayesianTracking / trackMeasures), different
    // meaning. Comparing a label-set name to the image's active VERSION would warn on every one.
    expect(await run('labels')).toBeNull()
    expect(await run('spatialGraphs')).toBeNull()
  })

  it('is the same test the picker preselects with — one answer, not two', () => {
    // `preferredValueName` selects the active version for exactly the fields this advises on. If
    // these two ever disagree, the form preselects a value its own advisory then warns about.
    for (const field of ['filepaths', undefined, 'labels', 'spatialGraphs'] as const) {
      const advises = isImageVersionField(field)
      expect(preferredValueName(['default', 'afCorrected'], field, 'afCorrected'))
        .toBe(advises ? 'afCorrected' : 'default')
    }
  })
})

describe('registry lookup', () => {
  it('resolves by param TYPE first — types are global, keys are per-task', () => {
    // the motion param's key is just `dims`, which another task could reuse; its TYPE is unique
    expect(paramAdvisor({ type: 'motionDimsSelection', key: 'dims' })).toBeDefined()
    expect(paramAdvisor({ type: 'select', key: 'dims' })).toBeUndefined()
  })

  it('falls back to the key for a one-off advisor on a plain widget', () => {
    expect(paramAdvisor({ type: 'float', key: 'anisotropyBoxUm' })).toBeDefined()
    expect(paramAdvisor({ type: 'float', key: 'preDilationSize' })).toBeUndefined()
  })

  it('every advisor exposes the same single entry point', () => {
    expect(paramAdvisor({ type: 'float', key: 'anisotropyBoxUm' })!.advise).toBeTypeOf('function')
    expect(paramAdvisor({ type: 'motionDimsSelection' })!.advise).toBeTypeOf('function')
  })
})

describe('formatBytes', () => {
  it('reads as a size a person recognises', () => {
    expect(formatBytes(37_000_000)).toBe('37 MB')
    expect(formatBytes(940_000)).toBe('940 kB')
    expect(formatBytes(2_500_000_000)).toBe('2.5 GB')
    expect(formatBytes(512)).toBe('512 B')
  })
})

// ── template structure guard ───────────────────────────────────────────────────────────────────
//
// Not unit-testable through the module: this is about WHERE the advisory renders in ParamRenderer's
// template. It earned a test the hard way. The advisory block was first inserted in the middle of the
// widget `v-if`/`v-else-if` chain, which starts a NEW chain — so every `v-else-if`/`v-else` below it
// re-parented onto `advisoryLoading`, and the chain's final `v-else` fallback ("unsupported type" +
// spinner) rendered under EVERY param on every task page. Typecheck and the unit tests were all green;
// only opening the app showed it.
const SFC = import.meta.glob('/src/tasks/ParamRenderer.vue', {
  query: '?raw', import: 'default', eager: true,
}) as Record<string, string>

describe('spatialSigmaAdvisory', () => {
  it('says nothing while the Gaussian is on — the invariant holds', () => {
    expect(spatialSigmaAdvisory(1.0, 'gated')).toBeNull()
    expect(spatialSigmaAdvisory(0.5, 'median')).toBeNull()
  })

  it('warns at 0 for the median: a temporal statistic over raw counts keeps LESS than none', () => {
    const a = spatialSigmaAdvisory(0, 'median')!
    expect(a.severity).toBe('warn')
    expect(a.tip).toContain('removes signal rather than noise')
    // AF is ONE consumer of a smoothed image, not the reason smoothing is on the form — a user who
    // smooths for segmentation would be reading a number about a task they never run.
    expect(`${a.message} ${a.tip}`).not.toMatch(/\bAF\b|autofluor|background subtraction/i)
  })

  it('says nothing at 0 when the window runs no temporal step', () => {
    for (const frames of [1, 2]) for (const stat of ['median', 'gated'])
      expect(spatialSigmaAdvisory(0, stat, frames)).toBeNull()
    expect(spatialSigmaAdvisory(0, 'gated', 3)!.severity).toBe('fail')
  })

  it('says nothing at 0 on still images, whose temporal settings the run drops', async () => {
    const values = { temporalStat: 'gated', temporalFrames: 3 }
    const adv = paramAdvisor({ key: 'spatialSigma', type: 'float' })!
    const p = { key: 'spatialSigma', type: 'float' }
    expect(await adv.advise(0, { values, images: [{ uid: 'a', sizeT: 1 }] }, p)).toBeNull()
    expect((await adv.advise(0, { values, images: [{ uid: 'a', sizeT: 1 }, { uid: 'b', sizeT: 9 }] }, p))!.severity).toBe('fail')
  })

  it('fails at 0 for gated, which is the case that produces a copy of the input', () => {
    expect(spatialSigmaAdvisory(0, 'gated')!.severity).toBe('fail')
  })

  it('reads a string value — a form field is not always a number', () => {
    expect(spatialSigmaAdvisory('0', 'gated')!.severity).toBe('fail')
    expect(spatialSigmaAdvisory('nonsense', 'gated')).toBeNull()
  })

  it('is registered on the KEY, so it does not fire on every float in the app', () => {
    expect(paramAdvisor({ key: 'spatialSigma', type: 'float' })).toBeTruthy()
    expect(paramAdvisor({ key: 'someOtherSlider', type: 'float' })).toBeUndefined()
  })
})

// The generic "ask the backend" advisor. What we test on the client is the CONTRACT with the
// endpoint (URL, body shape, response handling) — the actual rule lives in Julia
// (`app/src/tasks/param_validators.jl`) and is pinned by the Julia test suite. That split is the
// whole point of migrating client-side mirrors: one source of truth, tested where it lives.
describe('taskBackendAdvisor — a shared key or type, asked about the form\'s task', () => {
  const CTX = { projectUid: 'p', images: [{ uid: 'a', sizeT: 31 }], values: {},
                funName: 'cleanupImages.denoise' } as Parameters<typeof taskBackendAdvisor.advise>[1]
  const okReply = () => vi.fn(async (_url: string, init?: RequestInit) => (new Response(JSON.stringify({ severity: 'warn', message: 'SHG saturated: skipped at Run', tip: 't',
                                   echo: JSON.parse(String(init?.body)) }))) as unknown as Response)

  it('POSTs ctx.funName + the param key', async () => {
    const f = okReply(); globalThis.fetch = f as unknown as typeof fetch
    const out = await taskBackendAdvisor.advise(['SHG'], CTX, { key: 'channels', type: 'channelSelection' })
    expect(out?.message).toBe('SHG saturated: skipped at Run')
    const body = JSON.parse(String(f.mock.calls[0][1]?.body))
    expect(body.funName).toBe('cleanupImages.denoise')
    expect(body.paramKey).toBe('channels')
  })

  it('a superseded value stops its request: the scheduler\'s signal reaches the fetch', async () => {
    // the form re-asks per value change (ParamRenderer's `advisoryRun`); the older ask is aborted
    let seen: AbortSignal | null | undefined
    globalThis.fetch = vi.fn((_url: string, init?: RequestInit) => {
      seen = init?.signal
      return new Promise<Response>((_res, rej) => init?.signal?.addEventListener('abort',
        () => rej(new DOMException('aborted', 'AbortError')), { once: true }))
    }) as unknown as typeof fetch
    const ctl = new AbortController()
    const out = taskBackendAdvisor.advise(['SHG'], CTX, { key: 'channels', type: 'channelSelection' }, ctl.signal)
    await Promise.resolve()
    ctl.abort()
    expect(seen?.aborted).toBe(true)
    expect(await out).toBeNull()                     // an advisory is never load-bearing: nothing shown
  })

  it('re-asks when a sibling the server named changes, and only then', () => {
    const p = { key: 'pooling', type: 'select', backendAdvisory: true, advisoryReloadOn: ['graphSuffix'] }
    const at = (values: Record<string, unknown>) => taskBackendAdvisor.reloadOn!({ ...CTX, values }, p)
    expect(at({ graphSuffix: 'cells' })).not.toEqual(at({ graphSuffix: 'win50' }))
    expect(at({ graphSuffix: 'cells', clusterMethod: 'leiden' }))
      .toEqual(at({ graphSuffix: 'cells', clusterMethod: 'kmeans' }))
    // a param with no named siblings keeps reloading on the images alone
    const plain = { key: 'channels', type: 'channelSelection', backendAdvisory: true }
    expect(taskBackendAdvisor.reloadOn!({ ...CTX, values: { graphSuffix: 'a' } }, plain))
      .toEqual(taskBackendAdvisor.reloadOn!({ ...CTX, values: { graphSuffix: 'b' } }, plain))
  })

  it('asks nothing without a task — a form with no funName stays silent', async () => {
    const f = okReply(); globalThis.fetch = f as unknown as typeof fetch
    expect(await taskBackendAdvisor.advise(['SHG'], { ...CTX, funName: undefined },
                                           { key: 'channels', type: 'channelSelection' })).toBeNull()
    expect(f).not.toHaveBeenCalled()
  })

  it('serves exactly the params the server stamped — before the type/key registry', () => {
    expect(paramAdvisor({ key: 'channels', type: 'channelSelection', backendAdvisory: true })).toBe(taskBackendAdvisor)
    expect(paramAdvisor({ key: 'channels', type: 'channelSelection' })).toBeUndefined()
    expect(paramAdvisor({ key: 'model', type: 'select', backendAdvisory: true })).toBe(taskBackendAdvisor)
    expect(paramAdvisor({ key: 'model', type: 'select' })).not.toBe(taskBackendAdvisor)   // cellpose's own
  })
})

describe('backendAdvisor', () => {
  const CTX = { projectUid: 'p', images: [{ uid: 'a', sizeT: 31 }, { uid: 'b', sizeT: 60 }],
                values: { learningRate: 0.0005 } } as unknown as Parameters<
                  ReturnType<typeof backendAdvisor>['advise']>[1]

  it('POSTs the funName + paramKey + form context, returns the parsed advisory', async () => {
    const seen: { url?: string; init?: RequestInit } = {}
    globalThis.fetch = vi.fn(async (url: string, init?: RequestInit) => {
      seen.url = url; seen.init = init
      return new Response(JSON.stringify({ severity: 'warn', message: '1 of 3 too short',
                                              tip: 'Set the window to 31' })) as unknown as Response
    }) as unknown as typeof fetch

    const advisor = backendAdvisor('opticalFlow.trainSupportDenoise', 'inputFrames')
    const out = await advisor.advise(41, CTX)
    expect(out?.severity).toBe('warn')
    expect(out?.message).toContain('1 of 3')

    expect(seen.url).toBe('/api/tasks/validate')
    expect(seen.init?.method).toBe('POST')
    const body = JSON.parse(String(seen.init?.body))
    expect(body.funName).toBe('opticalFlow.trainSupportDenoise')
    expect(body.paramKey).toBe('inputFrames')
    expect(body.value).toBe(41)
    expect(body.projectUid).toBe('p')
    expect(body.imageUids).toEqual(['a', 'b'])
    expect(body.siblingValues).toEqual({ learningRate: 0.0005 })
  })

  it('returns null when the endpoint returns null — the validator had nothing to say', async () => {
    globalThis.fetch = vi.fn(async () => (new Response(JSON.stringify(null))) as Response) as unknown as typeof fetch
    const out = await backendAdvisor('t', 'k').advise(1, CTX)
    expect(out).toBeNull()
  })

  it('returns null on HTTP error — silence beats an error banner', async () => {
    globalThis.fetch = vi.fn(async () => (new Response(JSON.stringify({}), { status: 500 })) as Response) as unknown as typeof fetch
    expect(await backendAdvisor('t', 'k').advise(1, CTX)).toBeNull()
  })

  it('returns null when the network throws — an advisory is not load-bearing', async () => {
    globalThis.fetch = vi.fn(async () => { throw new Error('offline') }) as unknown as typeof fetch
    expect(await backendAdvisor('t', 'k').advise(1, CTX)).toBeNull()
  })

  it('returns null on a garbage response — sanity-check before rendering', async () => {
    globalThis.fetch = vi.fn(async () => (new Response(JSON.stringify({ severity: 'warn' }))) as Response) as unknown as typeof fetch
    expect(await backendAdvisor('t', 'k').advise(1, CTX)).toBeNull()   // missing message/tip
  })

  it('registers `inputFrames` on the SUPPORT training task by KEY', () => {
    expect(paramAdvisor({ key: 'inputFrames', type: 'int' })).toBeTruthy()
    expect(paramAdvisor({ key: 'someOtherInt', type: 'int' })).toBeUndefined()
  })

  it('re-runs when the SET of images changes, not just the value', () => {
    const a = backendAdvisor('t', 'k')
    const before = a.reloadOn?.({ images: [{ uid: 'x', sizeT: 20 }] }) ?? []
    const after  = a.reloadOn?.({ images: [{ uid: 'x', sizeT: 20 }, { uid: 'y', sizeT: 40 }] }) ?? []
    expect(before).not.toEqual(after)
  })
})

describe('popsCompatAdvisor — cluster-tracks VN compatibility', () => {
  const IMG = (uid: string, labels: Record<string, string[]>) =>
    ({ uid, labels } as unknown as Parameters<typeof popsCompatAdvisor.advise>[1]['images'] extends
      (infer T)[] | undefined ? T : never)

  const CTX = (images: unknown[], pops: string[]) =>
    ({ projectUid: 'p', images, values: { popsToCluster: pops } }) as unknown as
      Parameters<typeof popsCompatAdvisor.advise>[1]

  it('is silent when the selection sits on one VN present everywhere', async () => {
    globalThis.fetch = vi.fn(async () => { throw new Error('never called') }) as unknown as typeof fetch
    const ctx = CTX([IMG('a', { flowTom: [] }), IMG('b', { flowTom: [] })],
                    ['flowTom/qc/CD169-/cells/_tracked'])
    expect(await popsCompatAdvisor.advise(ctx.values!.popsToCluster, ctx)).toBeNull()
  })

  it('flags images that lack a VN a selected pop lives on', async () => {
    globalThis.fetch = vi.fn(async () =>
      (new Response(JSON.stringify({ channelNamesPerVn: {} }))) as Response) as unknown as typeof fetch
    const ctx = CTX(
      [IMG('a', { flowTom: [], cpSAM: [] }), IMG('b', { flowTom: [] })],
      ['flowTom/qc/_tracked', 'cpSAM/A/_tracked'])
    const out = await popsCompatAdvisor.advise(ctx.values!.popsToCluster, ctx)
    expect(out?.severity).toBe('warn')
    expect(out?.message).toContain('1 image missing a VN')
    expect(out?.tip).toContain('b (cpSAM)')
  })

  it('flags a channel-name mismatch across VNs on the reference image', async () => {
    globalThis.fetch = vi.fn(async () => (new Response(JSON.stringify({
      channelNamesPerVn: { flowTom: ['nuc-GFP', 'mem-TOM', 'CD169-Kat'], cpSAM: ['dapi', 'gfp'] },
    }))) as Response) as unknown as typeof fetch
    const ctx = CTX(
      [IMG('a', { flowTom: [], cpSAM: [] })],
      ['flowTom/qc/_tracked', 'cpSAM/A/_tracked'])
    const out = await popsCompatAdvisor.advise(ctx.values!.popsToCluster, ctx)
    expect(out?.severity).toBe('warn')
    expect(out?.message).toContain('channel names differ')
    expect(out?.tip).toContain('cpSAM: [dapi, gfp]')
  })

  it('re-runs after a channel rename (the advice quotes the names)', () => {
    const img = (names: string[]) => ({ uid: 'a', labels: { flowTom: [] }, channelNames: names })
    const before = popsCompatAdvisor.reloadOn!(CTX([img(['GFP', 'TOM'])], ['flowTom/qc']))
    const after = popsCompatAdvisor.reloadOn!(CTX([img(['GFP', 'CD169'])], ['flowTom/qc']))
    expect(before).not.toEqual(after)
  })

  it('registers under the popsToCluster key so clustTracks + clustPops both pick it up', () => {
    expect(paramAdvisor({ key: 'popsToCluster', type: 'popSelection' })).toBe(popsCompatAdvisor)
  })

  it('does not fetch when only one VN is selected — nothing to compare across', async () => {
    let called = false
    globalThis.fetch = vi.fn(async () => { called = true; return new Response(JSON.stringify({})) }) as unknown as typeof fetch
    const ctx = CTX([IMG('a', { flowTom: [] })], ['flowTom/qc/_tracked', 'flowTom/other/_tracked'])
    await popsCompatAdvisor.advise(ctx.values!.popsToCluster, ctx)
    expect(called).toBe(false)
  })
})

describe('ParamRenderer advisory placement', () => {
  const src = Object.values(SFC)[0] ?? ''

  it('renders the advisory AFTER the widget chain closes, not inside it', () => {
    expect(src).not.toBe('')
    const fallback = src.indexOf('class="picker-placeholder"')      // the chain's final v-else
    const advisory = src.indexOf('v-if="advisoryLoading"')
    expect(fallback).toBeGreaterThan(-1)
    expect(advisory).toBeGreaterThan(-1)
    // a v-if BEFORE the fallback would break the chain and make the fallback catch everything
    expect(advisory).toBeGreaterThan(fallback)
  })

  it('keeps the widget chain contiguous — nothing starts a second chain inside it', () => {
    const start = src.indexOf("v-if=\"param.type === 'int'")        // first link
    const end   = src.indexOf('class="picker-placeholder"')          // last link
    const chain = src.slice(start, end)
    // `v-if` inside the chain is fine only where it opens a NESTED element (indented deeper, e.g.
    // the empty-state inside channelSelection). A `v-if` at the chain's own indent level is the bug.
    const siblingIf = chain.split('\n').filter(l => /^ {4}<\w[^>]*\sv-if=/.test(l))
    expect(siblingIf).toEqual([])
  })
})

// ── what a speed runs as: the per-frame search radius ───────────────────────────────────────────
describe('speedRadiusAdvisory', () => {
  const at = (uid: string, v: number | null, unit: string | null = 'second') =>
    ({ uid, timeIncrement: v, timeIncrementUnit: unit })
  const param = { key: 'maxSpeed', unit: 'um/min', framesKey: 'maxSearchRadius' }
  const adv = (speed: unknown, images: ReturnType<typeof at>[], values = {}, min = 5) =>
    speedRadiusAdvisory(speed, param, { images, values }, min)

  // radius = speed × interval: 80 µm/min is 20 µm/frame at 15 s, 160 at 2 min
  it('reads back µm per frame at the shared interval', () => {
    expect(adv(80, [at('a', 15), at('b', 15)])).toMatchObject({ severity: 'ok', message: '≈ 20 µm/frame at 15 s/frame' })
    expect(adv(80, [at('a', 2, 'min')])?.message).toBe('≈ 160 µm/frame at 2 min/frame')
  })
  it('gives the range across intervals, no flag: the speed is the same on each', () => {
    const a = adv(80, [at('a', 30), at('b', 2, 'min'), at('c', 60)])
    expect(a?.message).toBe('≈ 40–160 µm/frame across 30 s–2 min/frame')
    expect(a?.flag).toBeUndefined()
  })
  it('never below the minimum radius', () => {
    expect(adv(80, [at('a', 2)])?.message).toBe('≈ 5 µm/frame at 2 s/frame (raised to the minimum)')
    expect(adv(80, [at('a', 2)], {}, 0)?.message).toBe('≈ 2.7 µm/frame at 2 s/frame')
  })
  it('an image with no interval runs at 1 min/frame, as img_physical_sizes reads it', () => {
    expect(adv(80, [at('a', 15), at('b', null, null)])?.message).toBe('≈ 20–80 µm/frame across 15 s–1 min/frame')
  })
  it('warns when a radius saved before the speed still runs, as stored', () => {
    expect(adv(80, [at('a', 15)], { maxSearchRadius: 2 }))
      .toMatchObject({ severity: 'warn', message: 'Runs as 2 µm/frame, saved before speed' })
  })
  it('says nothing without a positive speed or an image', () => {
    expect(adv(0, [at('a', 30)])).toBeNull()
    expect(adv('x', [at('a', 30)])).toBeNull()
    expect(adv(80, [])).toBeNull()
  })
  it('is registered under the key', () => {
    expect(paramAdvisor({ key: 'maxSpeed', type: 'float' })).toBeDefined()
  })
})

// ── what a frame lag means in seconds ───────────────────────────────────────────────────────────
describe('temporalSpanAdvisory', () => {
  const LAGS = ['1', '2', '4', '8']

  // fXgbTl's ACTUAL stored metadata. `ccid.json` keeps Bioformats' word `second`, while the store's
  // OME-XML — what the Python side reads — says `s`. The first cut of `spanAnchorRate` compared to
  // `'s'` and surfaced "no frame interval in seconds" about a movie that records 15 of them.
  const fXgbTl = { uid: 'fXgbTl', timeIncrement: 15, timeIncrementUnit: 'second' }

  it('reads the unit Bioformats actually wrote', () => {
    const a = temporalSpanAdvisory(LAGS, [fXgbTl], 'seconds')
    expect(a?.message).toBe('15s, 30s, 60s, 120s at 15s/frame (fXgbTl)')
    expect(a?.flag).toBeUndefined()
  })

  it('anchors on the coarsest rate, and says it is one of several', () => {
    const a = temporalSpanAdvisory(LAGS, [fXgbTl, { uid: 'fast', timeIncrement: 5,
                                                    timeIncrementUnit: 's' }], 'seconds')
    // Still fXgbTl's 15 s/frame: the coarsest is the only anchor every movie can carry.
    expect(a?.message).toBe('15s, 30s, 60s, 120s at 15s/frame (coarsest of 2)')
  })

  // Pooling two rates is legitimate; reading one set of LAGS across them as one timescale is not.
  it('flags mixed rates only in lag mode, which is where it is wrong', () => {
    const imgs = [fXgbTl, { uid: 'fast', timeIncrement: 5, timeIncrementUnit: 's' }]
    expect(temporalSpanAdvisory(LAGS, imgs, 'frames')?.flag?.severity).toBe('warn')
    expect(temporalSpanAdvisory(LAGS, imgs, 'seconds')?.flag).toBeUndefined()
  })

  it('counts the images that cannot be read at durations at all', () => {
    const a = temporalSpanAdvisory(LAGS, [fXgbTl, { uid: 'none', timeIncrement: null }], 'seconds')
    expect(a?.message).toContain('1 without one')
  })

  // The runner SKIPS a movie whose interval is not in seconds rather than converting it, so a
  // converted rate is one the form can print and the run will refuse. Flagged, not silently shown.
  it('flags a converted unit, because the runner will not use it', () => {
    const a = temporalSpanAdvisory(LAGS, [{ uid: 'ms', timeIncrement: 250,
                                            timeIncrementUnit: 'ms' }], 'seconds')
    expect(a?.message).toContain('0.25s/frame')
    expect(a?.flag?.severity).toBe('fail')
  })

  it('says the run cannot start when nothing records an interval, but only in seconds mode', () => {
    const none = [{ uid: 'a', timeIncrement: null }]
    expect(temporalSpanAdvisory(LAGS, none, 'seconds')?.severity).toBe('warn')
    expect(temporalSpanAdvisory(LAGS, none, 'seconds')?.message).toContain('cannot be resolved')
    // In lag mode there is nothing to resolve, so there is nothing to say.
    expect(temporalSpanAdvisory(LAGS, none, 'frames')).toBeNull()
  })

  it('says nothing with no lags picked', () => {
    expect(temporalSpanAdvisory([], [fXgbTl], 'seconds')).toBeNull()
    expect(temporalSpanAdvisory(undefined, [fXgbTl], 'seconds')).toBeNull()
  })

  it('is registered under the key, not the widget type', () => {
    expect(paramAdvisor({ key: 'temporalScales', type: 'chipSelect' })).toBeDefined()
    // Otherwise every chipSelect in every task would get a frame-rate readout.
    expect(paramAdvisor({ key: 'flowMetrics', type: 'chipSelect' })).toBeUndefined()
  })
})

describe('cellposeDinoAdvisory', () => {
  const env = { installed: false, supported: true, approxSizeMb: 600 }
  it('offers the install, naming the licence, when a DINO model is picked without its env', () => {
    const a = cellposeDinoAdvisory('dino', env)!
    expect(a.severity).toBe('fail')
    expect(a.tip).toContain('DINOv3 License')
    expect(a.action).toMatchObject({ kind: 'install-env', env: 'cellpose-dino' })
  })
  it('is silent on other models and once installed', () => {
    expect(cellposeDinoAdvisory('v4', env)).toBeNull()
    expect(cellposeDinoAdvisory(undefined, env)).toBeNull()
    expect(cellposeDinoAdvisory('dino', { ...env, installed: true })).toBeNull()
  })
  it('offers no install where the env cannot be installed', () => {
    const a = cellposeDinoAdvisory('dino', { ...env, supported: false })!
    expect(a.severity).toBe('fail')
    expect(a.action).toBeUndefined()
  })
})

describe('cellposeModelAdvisory', () => {
  it('is silent on non-Mac platforms — v4 is fast on CUDA and v3 env is not shipped there', () => {
    expect(cellposeModelAdvisory('cpsam_v2', 'linux-64', false)).toBeNull()
    expect(cellposeModelAdvisory('cyto3',    'win-64',   false)).toBeNull()
    expect(cellposeModelAdvisory('cpsam_v2', 'osx-64',   false)).toBeNull()   // Intel Mac: not the target
    expect(cellposeModelAdvisory('cpsam_v2', undefined,  false)).toBeNull()
  })

  it('is silent when no model is selected', () => {
    expect(cellposeModelAdvisory('',   'osx-arm64', false)).toBeNull()
    expect(cellposeModelAdvisory(null, 'osx-arm64', false)).toBeNull()
    expect(cellposeModelAdvisory(42,   'osx-arm64', false)).toBeNull()
  })

  it('warns on v4 model + env not installed, with the Install action', () => {
    const a = cellposeModelAdvisory('cpsam_v2', 'osx-arm64', false)!
    expect(a).not.toBeNull()
    expect(a.severity).toBe('warn')
    expect(a.message).toMatch(/slow on Apple Silicon/i)
    expect(a.action?.kind).toBe('install-env')
    expect(a.action?.env).toBe('cellpose-v3')
    expect(a.action?.label).toMatch(/Install/i)
  })

  it('nudges toward cyto3 when v4 model picked but env is already installed', () => {
    const a = cellposeModelAdvisory('cpsam_v2', 'osx-arm64', true)!
    expect(a.severity).toBe('warn')
    expect(a.message).toMatch(/cyto3/)
    expect(a.action).toBeUndefined()   // env is already there — no button
  })

  it('fails hard on a v3 model when the env is missing, and offers Install', () => {
    const a = cellposeModelAdvisory('cyto3', 'osx-arm64', false)!
    expect(a.severity).toBe('fail')
    expect(a.message).toMatch(/not installed/i)
    expect(a.action?.kind).toBe('install-env')
  })

  it('says nothing when the happy path is met (v3 model, v3 env installed)', () => {
    expect(cellposeModelAdvisory('cyto3', 'osx-arm64', true)).toBeNull()
    expect(cellposeModelAdvisory('cyto2', 'osx-arm64', true)).toBeNull()
  })
})

describe('pyramidDeepestDims — powers-of-two downsample of the source', () => {
  it('returns the source at N=1', () => {
    expect(pyramidDeepestDims(1, { nX: 1111, nY: 1057, nZ: 31 })).toEqual({ w: 1111, h: 1057, z: 31 })
  })

  it('halves XY per level and keeps Z (bf2raw does not downsample Z)', () => {
    // VJy1Nx: at N=3 the deepest is ~278×265×31 — the "not enough for 3D playback" case
    expect(pyramidDeepestDims(3, { nX: 1111, nY: 1057, nZ: 31 })).toEqual({ w: 278, h: 265, z: 31 })
    // At N=4 it's ~139×132×31 — the maintainer's "good" answer
    expect(pyramidDeepestDims(4, { nX: 1111, nY: 1057, nZ: 31 })).toEqual({ w: 139, h: 133, z: 31 })
  })

  it('drops the Z field when the source is not a stack', () => {
    expect(pyramidDeepestDims(2, { nX: 1024, nY: 1024, nZ: 1 })?.z).toBeNull()
  })

  it('never returns dims below 1 px, even for a deeply zoomed pyramid on a small image', () => {
    const d = pyramidDeepestDims(20, { nX: 512, nY: 512, nZ: 1 })!
    expect(d.w).toBeGreaterThanOrEqual(1)
    expect(d.h).toBeGreaterThanOrEqual(1)
  })
})

describe('pyramidLevelsAdvisory — pre-import level count advice', () => {
  const peek = (n: number, opts: { xy?: [number, number]; nT?: number; nZ?: number } = {}) =>
    ({
      reader: 'h5py',
      nX: opts.xy?.[0] ?? 2048, nY: opts.xy?.[1] ?? 2048,
      nT: opts.nT ?? 1, nZ: opts.nZ ?? 1,
      recommendedPyramidLevels: n,
      targetChunk: 1024,
    }) as const

  it('says nothing when the peek is missing or unsupported', () => {
    expect(pyramidLevelsAdvisory(2, null)).toBeNull()
    expect(pyramidLevelsAdvisory(2, { reader: 'unsupported' })).toBeNull()
    expect(pyramidLevelsAdvisory(2, { reader: 'error', error: 'x' })).toBeNull()
  })

  it("shows the deepest dims at the currently-selected N so the user sees what N buys them", () => {
    // VJy1Nx: current=3, recommended=4 — should show BOTH so the user can compare
    const a = pyramidLevelsAdvisory(3, peek(4, { xy: [1111, 1057], nT: 181, nZ: 31 }))!
    expect(a.message).toMatch(/3 levels → deepest 278×265×31/)
    expect(a.message).toMatch(/Suggested: 4 \(139×133×31\) for playback/)
  })

  it("omits the 'suggested' clause when the current value equals the recommendation", () => {
    const a = pyramidLevelsAdvisory(4, peek(4, { xy: [1111, 1057], nT: 181, nZ: 31 }))!
    expect(a.severity).toBe('ok')
    expect(a.message).toMatch(/4 levels → deepest 139×133×31/)
    expect(a.message).not.toMatch(/Suggested/)
  })

  it('warns when the current value is below the recommendation', () => {
    const a = pyramidLevelsAdvisory(2, peek(4))!
    expect(a.severity).toBe('warn')
    expect(a.message).toMatch(/Suggested: 4/)
  })

  it("doesn't warn when the current value exceeds the recommendation", () => {
    // over-recommended is a storage-only cost, not a playability regression
    expect(pyramidLevelsAdvisory(5, peek(3))?.severity).toBe('ok')
  })

  it('handles the single-level case with correct singular wording', () => {
    const a = pyramidLevelsAdvisory(1, peek(1, { xy: [512, 512] }))!
    expect(a.message).toMatch(/1 level(?!s) → /)   // "1 level", not "1 levels"
  })

  it("names the shape reason (playback vs still) when the current N differs from the suggestion", () => {
    expect(pyramidLevelsAdvisory(3, peek(4, { nT: 181, nZ: 31 }))!.message).toMatch(/for playback/)
    expect(pyramidLevelsAdvisory(3, peek(4, { nT: 100, nZ: 1  }))!.message).toMatch(/for playback/)
    expect(pyramidLevelsAdvisory(1, peek(2, { nT: 1,   nZ: 31 }))!.message).toMatch(/for still/)
    expect(pyramidLevelsAdvisory(1, peek(2, { nT: 1,   nZ: 1  }))!.message).toMatch(/for still/)
  })

  it("uses the recommendation when `value` is missing/NaN so the user always sees SOMETHING", () => {
    const a = pyramidLevelsAdvisory(undefined, peek(4, { xy: [1111, 1057], nT: 181, nZ: 31 }))!
    expect(a.message).toMatch(/4 levels → deepest 139×133×31/)
  })
})

describe('labelsTakenAdvisory', () => {
  const img = (uid: string, labels: string[]) =>
    ({ uid, labels: Object.fromEntries(labels.map(l => [l, [`${l}.zarr`]])) })
  const off = { overwrite: false }
  it('warns when the name is taken and Overwrite existing is off', () => {
    const a = labelsTakenAdvisory('default', [img('a', ['default'])], off)
    expect(a?.severity).toBe('warn')
    expect(a?.message).toBe("Exists — use 'default_2', or tick Overwrite existing")
  })
  it('counts the images that have it in a mixed selection', () => {
    expect(labelsTakenAdvisory('default', [img('a', ['default']), img('b', [])], off)?.message)
      .toBe("Exists on 1 of 2 images — use 'default_2', or tick Overwrite existing")
  })
  it('is silent for a free name, once ticked, or on a task without the toggle', () => {
    expect(labelsTakenAdvisory('new', [img('a', ['default'])], off)).toBeNull()
    expect(labelsTakenAdvisory('default', [img('a', ['default'])], { overwrite: true })).toBeNull()
    expect(labelsTakenAdvisory('default', [img('a', ['default'])], {})).toBeNull()
  })
  it('suggests the first name free on every selected image', () => {
    expect(freeLabelName('default', [img('a', ['default', 'default_2']), img('b', ['default_3'])]))
      .toBe('default_4')
  })
  it('checks the registry the spec declares — branching writes branch_labels, not labels', async () => {
    const im = { uid: 'a', labels: { default: ['default.zarr'] }, branchLabels: { skel: ['skel.zarr'] } }
    // a segmentation called "default" does not take branching's "default"…
    expect(labelsTakenAdvisory('default', [im], off, 'branch_labels')).toBeNull()
    // …but an existing branch set does, and the suggestion is free in that registry
    expect(labelsTakenAdvisory('skel', [im], off, 'branch_labels')?.message)
      .toBe("Exists — use 'skel_2', or tick Overwrite existing")
    const adv = paramAdvisor({ type: 'valueNameInput' })!
    const p = { type: 'valueNameInput', namespace: 'labels', outputRegistry: 'branch_labels' }
    expect(await adv.advise('default', { images: [im], values: off }, p)).toBeNull()
    expect(await adv.advise('skel', { images: [im], values: off }, p)).not.toBeNull()
  })
  it('runs only on a labels-namespace name', async () => {
    const adv = paramAdvisor({ type: 'valueNameInput' })!
    const ctx = { images: [img('a', ['default'])], values: off }
    expect(await adv.advise('default', ctx, { type: 'valueNameInput', namespace: 'labels' })).not.toBeNull()
    expect(await adv.advise('default', ctx, { type: 'valueNameInput', namespace: 'clusters' })).toBeNull()
  })
})

// A task's result is merged into the SAME image object (refreshImageMeta): uid unchanged. Advisors
// whose fetch reads the image's data must re-run on its data revision / active version.
describe('advisors that read image data re-run when a task changes it', () => {
  const reloadKey = (p: AdvisorParam, ctx: AdvisorContext) => JSON.stringify(paramAdvisor(p)!.reloadOn!(ctx, p))
  const DIMS = { type: 'motionDimsSelection', key: 'dims' }
  const ANISO = { type: 'float', key: 'anisotropyBoxUm' }

  it('motion dims: a finished tracking run (data revision bump) changes the reload key', () => {
    const images = [{ uid: 'i1' }], values = { valueName: 'default' }
    expect(reloadKey(DIMS, { images, values, dataVersion: { i1: 1 } }))
      .not.toBe(reloadKey(DIMS, { images, values, dataVersion: {} }))
  })

  it('anisotropy: a new active version or a data revision changes the reload key', () => {
    const before = { uid: 'i1', activeValueName: 'default', filepath: 'ccidImage.ome.zarr' }
    const k0 = reloadKey(ANISO, { images: [before], dataVersion: {} })
    expect(reloadKey(ANISO, { images: [{ uid: 'i1', activeValueName: 'corrected', filepath: 'ccidImage_corrected.ome.zarr' }],
                              dataVersion: {} })).not.toBe(k0)
    expect(reloadKey(ANISO, { images: [before], dataVersion: { i1: 2 } })).not.toBe(k0)
  })

  it('anisotropy: reads the ACTIVE version geometry, not the extent cached for the old one', async () => {
    const sizes: Record<string, number> = { default: 512, corrected: 548 }
    const asked: (string | null)[] = []
    globalThis.fetch = vi.fn(async (url: string) => {
      const vn = new URL(url, 'http://x').searchParams.get('valueName')
      asked.push(vn)
      const s = sizes[vn ?? 'default']
      return new Response(JSON.stringify({ sizeX: s, sizeY: s, sizeT: 1 }))
    }) as unknown as typeof fetch
    const a = paramAdvisor(ANISO)!
    const img = { uid: 'aniso-img', physicalSizeX: 1, physicalSizeUnit: 'micrometer', activeValueName: 'default',
                  filepath: 'ccidImage.ome.zarr' }
    const first = await a.advise(10, { projectUid: 'p', images: [img] }, ANISO)
    Object.assign(img, { activeValueName: 'corrected', filepath: 'ccidImage_corrected.ome.zarr' })   // merged in place
    const second = await a.advise(10, { projectUid: 'p', images: [img], dataVersion: { 'aniso-img': 1 } }, ANISO)
    expect(asked).toEqual(['default', 'corrected'])
    expect(second!.message).not.toBe(first!.message)
  })

  // A `frameGeometry(pu, uid)` with no opts keys `pu|uid||` and serves the extent read before a crop
  // or correction for the rest of the session (the HPC memory hint did). Every caller keys by the
  // active version + data revision; the form hands advisors that revision.
  it('every frameGeometry caller passes activeGeometryOpts, and the form passes dataVersion', () => {
    const srcs = import.meta.glob(['/src/**/*.vue', '/src/**/*.ts', '!/src/**/*.test.ts', '!/src/tasks/paramAdvisors.ts'],
                                  { query: '?raw', import: 'default', eager: true }) as Record<string, string>
    const calls = Object.entries(srcs).flatMap(([f, s]) =>
      [...s.matchAll(/frameGeometry\(([^\n]*)/g)].map(m => [f, m[1]] as const))
    expect(calls.length).toBeGreaterThanOrEqual(2)
    expect(calls.filter(([, args]) => !args.includes('activeGeometryOpts') && !args.includes('GeomOpts('))).toEqual([])
    expect(Object.values(SFC)[0]).toMatch(/dataVersion: projectStore\.dataVersion/)
  })
})
