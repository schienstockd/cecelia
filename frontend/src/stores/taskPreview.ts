// Task preview — the frontend's single owner of "show me what these params do, here".
//
// A STORE rather than a composable because there is exactly one of everything behind it: one worker
// process holding a GPU model, one viewer layer. A per-component composable would let two module pages
// fight over both, and the state would reset on every remount — while the worker kept running.
//
// The decisions live in `utils/taskPreview.ts` and the timing in `utils/debouncedLatest.ts`, both
// unit-tested; this file is the wiring (refs, WS subscription, HTTP) and should stay that way.
//
// One trigger, one scheduler: the user edits a parameter → `setContext`. Funnels into one debounced,
// latest-wins run, because a preview that fires per event queues seconds of stale cellpose behind
// the one result the user is waiting for.

import { defineStore, acceptHMRUpdate } from 'pinia'
import { computed, ref, watch } from 'vue'
import { previewApi, type SvcError } from '../utils/serviceApi'
import { debouncedLatest, type RunState } from '../utils/debouncedLatest'
import {
  previewBlocker, previewNotice, previewSummary, baseOnlyWarning, tilingWarning,
  compositeWarning, warmPollAction,
  PREVIEW_DEBOUNCE_MS, WORKER_WARM_POLL_MS,
  type PreviewContext, type PreviewStatus, type PreviewBlocker, type PreviewPass,
  previewFailureLog, isWeightsJob } from '../utils/taskPreview'
import {
  compareProgress, comparedModels, formModels, paneFromReply, withModel,
  type CompareOption, type ComparePane, type ModelCompare } from '../utils/modelCompare'
import { useLogStore } from './log'
import { useViewerStore, type PreviewImage } from './viewer'
import { useTaskCompletionWatch } from '../composables/useTaskCompletionWatch'

export const useTaskPreviewStore = defineStore('taskPreview', () => {
  // SESSION-ONLY, and a deliberate exception to "persist every user-settable option"
  // (docs/MODULES.md). That rule is about VIEW options: restoring a chart type costs nothing, so
  // losing it is pure annoyance. Restoring this one spawns a 17.7 s Python process, loads a cellpose
  // model into GPU memory and starts inference the moment the user scrolls — a side effect, not a
  // restored preference. Persisted, it meant every session after the first ran previews without
  // anyone asking for one.
  //
  // The store outlives route changes (Pinia is created once per app load), so navigating away from the
  // task page and back does NOT lose the toggle — only a reload/restart does, which is exactly the
  // boundary where resuming GPU work unasked would be wrong. A worker left running from a previous
  // session is adopted rather than relaunched, and Settings → Task preview can stop it.
  //
  // `pinned` additionally MUST NOT persist: a pin holds one result, and the result does not survive a
  // reload. Persisted, `enabled` + `pinned` restored together left the toggle looking on while
  // `previewBlocker` returned 'pinned' — an on-looking preview that could never run.
  const enabled = ref(false)
  const pinned  = ref(false)

  const runState = ref<RunState>('idle')
  const status   = ref<PreviewStatus | null>(null)
  const context  = ref<PreviewContext | null>(null)
  const counts   = ref<Record<string, number> | null>(null)
  /** what `counts.base` counts, when the backend says it is not cells ("tissue") */
  const countNoun = ref<string | null>(null)
  // Per model group, for a multi-pass config — see `previewSummary`. Null for a single pass.
  const passes   = ref<PreviewPass[] | null>(null)
  const fallback2d = ref(false)
  const signal   = ref<{ hasSignal?: boolean; noSignalWhy?: string } | null>(null)
  const tiling   = ref<{ runSeams?: Record<string, number>; blockSize?: number } | null>(null)
  /** composite steps the preview does not run, from the backend (each step's own label) */
  const notPreviewed = ref<Array<{ label?: string; fun?: string }>>([])
  const error    = ref('')
  /** the backend's machine-readable refusal reason — what the notice's severity/label switch on */
  const errorCode = ref('')
  /** true between toggle-on and the worker answering — its imports take ~18 s, so this is visible */
  const starting = ref(false)

  // ── comparing models (docs/UI.md → *Comparing models in the preview*) ───────
  // Session-only like `enabled`, for the same reason: each ticked model is another GPU run per change.
  /** the other models ticked in the form, and the ones this task offers (set by the control) */
  const comparePicks   = ref<string[]>([])
  const compareOffered = ref<CompareOption[]>([])
  /** the picker's names, for the viewer's headers (`modelLabels`) */
  const compareLabels = ref<Record<string, string>>({})
  const compareWith = computed(() => comparedModels(comparePicks.value, compareOffered.value))

  const log = useLogStore()
  const viewerStore = useViewerStore()

  // Reload eviction. `enabled` is deliberately session-only (~L45), so on a page reload NO preview is
  // active — but the viewer store's `previewLabels`/`previewImages` bags DO seed from localStorage
  // (they have to, for a viewer window opened AFTER a preview run to pick it up). That combination
  // meant a stale AF badge (and the corresponding channel-slab swap) survived a reload with no
  // preview running to feed it. This store lives on the MAIN window, is created once per app load,
  // and knows the ground truth: if `enabled` is false, no preview is showing — clear both bags so
  // the viewer window sees `null` on its next storage-event read too. Popup viewer windows don't
  // import this store, so they don't fight this write; the main window is the sole author.
  viewerStore.setPreviewLabels(null)
  viewerStore.setPreviewImages(null)
  viewerStore.setModelCompare(null)
  viewerStore.setPreviewBox(null)   // and the box those results were in

  /**
   * Record a failure: the readout AND the error console.
   *
   * One helper because three paths set `error` and every one of them was readout-only. The notice shows
   * ≤4 words with the specifics in a tooltip, which is how an `AttributeError` from the worker reached
   * the user as a bare "Preview failed" — the text was there, one hover away, with nothing saying so.
   * `previewFailureLog` (pure, unit-tested) decides the level and the headline so the console and the
   * button cannot disagree.
   */
  function fail(message: string, code = '') {
    error.value = message
    errorCode.value = code
    const entry = previewFailureLog({ message, code })
    if (entry) log[entry.level](entry.message, { detail: entry.detail, source: entry.source })
  }

  /** Forget the last result. Called whenever it stops describing what is on screen. */
  function clearResult() {
    counts.value = null
    countNoun.value = null
    passes.value = null
    fallback2d.value = false
    signal.value = null
    tiling.value = null
    notPreviewed.value = []
    // Preview labels are cross-window state (bridged through localStorage; see stores/viewer.ts). Clear
    // via the store's setter so the viewer popup's Pinia also drops back to the real labels store.
    viewerStore.setPreviewLabels(null)
    viewerStore.setModelCompare(null)
    // Same for AF preview: every corrected channel's slab URL flips back to the source image.
    viewerStore.setPreviewImages(null)
  }

  const blocker = computed<PreviewBlocker | null>(
    () => previewBlocker(context.value, status.value,
      { enabled: enabled.value, pinned: pinned.value,
        openImage: viewerStore.openImage,
        hasRegion: viewerStore.visibleRegion !== null }))
  /** the one line under the button: what is wrong, and whether it is amber */
  const notice  = computed(() => previewNotice(
    blocker.value, error.value ? { message: error.value, code: errorCode.value } : null))
  const summary = computed(() => previewSummary(counts.value, fallback2d.value, signal.value ?? undefined, passes.value,
                                                  countNoun.value ?? undefined))
  /** a two-model run previews only its base type — say so rather than let it look complete */
  const baseOnly = computed(() => baseOnlyWarning(context.value?.params ?? null))
  /** a run would split this region at a tile seam; the preview segments it whole */
  const tiled    = computed(() => tilingWarning(tiling.value?.runSeams, tiling.value?.blockSize))
  /** a composite runs more steps than it previews */
  const composite = computed(() => compositeWarning(notPreviewed.value))
  /**
   * Every "the run will not look exactly like this" caveat, in one list.
   *
   * Collected here rather than as four near-identical spans in the component: they are the same kind of
   * statement, they render identically, and a fifth (this one) made the duplication the obvious thing
   * to remove rather than extend.
   */
  const warnings = computed(() => [
    { short: summary.value.warn, detail: summary.value.warnDetail },
    baseOnly.value,
    tiled.value,
    composite.value,
  ].filter(w => w.short))
  /** what the toggle shows: a run in flight, or one about to start */
  const busy    = computed(() => runState.value !== 'idle' || starting.value)

  async function refreshStatus() {
    try {
      status.value = await previewApi.status()
    } catch {
      status.value = null            // backend unreachable; the blocker becomes 'no-viewer-open'
    }
    // Sync `starting` OUTSIDE the try, so a status fetch that throws still clears a stuck 'Starting…'
    // — otherwise a transient error during `start()` (e.g. the backend still restarting) leaves the
    // toggle showing a spinner with nothing scheduled to clear it.
    starting.value = Boolean(status.value?.starting)
  }

  let compareSeq = 0
  // ── the one scheduler ───────────────────────────────────────────────────────
  const scheduler = debouncedLatest<PreviewContext>(async (ctx, isCurrent) => {
    // Region and the browser-viewer's open image come from the viewer store (P7). If the viewer
    // hasn't reported yet the run is skipped — same intent as `no-image-open`, but before spending a
    // request. This never fires in practice: `request()`'s blocker check catches the same state.
    const openImage = viewerStore.openImage
    const region = viewerStore.visibleRegion
    if (!region) return
    // One request per model, the form's first: it is the ordinary preview, and what the worker matches
    // the others against. One at a time — they share the worker and its GPU.
    const others = compareWith.value
    const compareId = others.length ? `${Date.now()}-${++compareSeq}` : null
    const ask = (params: Record<string, unknown>, reference: boolean) => previewApi.run({
      projectUid: ctx.projectUid, imageUid: ctx.imageUid,
      valueName: ctx.valueName, funName: ctx.funName, params,
      region,
      zarrPath: openImage?.zarrPath, taskDir: openImage?.taskDir,
      ...(compareId ? { compare: { id: compareId, reference } } : {}),
    })
    const nameOf = (m: string) => compareLabels.value[m] ?? m
    const running = (model: string): ComparePane => ({ model, state: 'running', label: model.split(' + ').map(nameOf).join(' + ') })
    let compare: ModelCompare | null = compareId ? {
      projectUid: ctx.projectUid, imageUid: ctx.imageUid,
      region: { x0: region.xy.X[0], x1: region.xy.X[1], y0: region.xy.Y[0], y1: region.xy.Y[1], z: region.z, t: region.t },
      panes: [formModels(ctx.params).join(' + '), ...others].map(running),
    } : null
    viewerStore.setModelCompare(compare)
    const setPane = (i: number, pane: ComparePane) => {
      if (!compare || !viewerStore.modelCompare) return   // closed while this model ran: stay closed
      compare = { ...compare, panes: compare.panes.map((p, j) => (j === i ? { ...pane, label: p.label } : p)) }
      viewerStore.setModelCompare(compare)
    }
    const res = await ask(ctx.params ?? {}, true)
    // Superseded while cellpose ran: the user has already moved on, so applying this would show a mask
    // for a region that is no longer on screen. The layer the backend just set is replaced by the next
    // run; only the READOUT would lie, so only the readout is guarded.
    if (!isCurrent()) return
    // 202: the worker is warming. Wait it out and re-request — nothing else will.
    if (res?.starting) { starting.value = true; pollUntilWarm(); return }
    starting.value = false
    counts.value = res?.counts ?? null
    countNoun.value = typeof res?.countNoun === 'string' ? res.countNoun : null
    passes.value = res?.passes ?? null
    fallback2d.value = Boolean(res?.fallback2d)
    signal.value = { hasSignal: res?.hasSignal, noSignalWhy: res?.noSignalWhy }
    tiling.value = { runSeams: res?.runSeams, blockSize: res?.blockSize }
    notPreviewed.value = Array.isArray(res?.notPreviewed) ? res.notPreviewed : []
    // P7: a labels-shaped reply carries `previewLabels: {valueName, imageUid, projectUid}`; when set,
    // the ViewerWindow's labels slab URL flips to the scratch `<vn>__preview.ome.zarr` for this vn.
    // Goes on the VIEWER STORE (bridged across windows), because the run completes in the module
    // page's Pinia and the render happens in the popup viewer's Pinia — a plain ref here would never
    // reach it.
    // The region rides along so the viewer can outline what was previewed when the cap cut it down.
    viewerStore.setPreviewLabels(
      res?.previewLabels && typeof res.previewLabels === 'object'
        ? { ...res.previewLabels, region, wholeImage: Boolean(res?.wholeImage) } : null)
    // P7.1: an AF-shaped reply carries `previewImages: [{sourceChannel, valueName, ...}, …]`; when
    // set, ViewerWindow swaps each corrected channel's slab onto the scratch AF store. Same
    // cross-window story as previewLabels.
    viewerStore.setPreviewImages(
      Array.isArray(res?.previewImages)
        ? res.previewImages.map((p: Omit<PreviewImage, 'updateId'>) => ({ ...p, region })) : null)
    error.value = ''
    errorCode.value = ''
    if (!compare) return
    setPane(0, paneFromReply(compare.panes[0].model, res?.compare))
    const wanted = () => isCurrent() && !!viewerStore.modelCompare   // superseded, or closed
    for (const [i, model] of others.entries()) {
      if (!wanted()) return
      let pane: ComparePane
      try {
        const r = await ask(withModel(ctx.params ?? {}, model), false)
        pane = r?.starting ? { model, state: 'failed', error: 'Preview restarted' } : paneFromReply(model, r?.compare)
      } catch (e) {
        // one model failing (weights still downloading, a checkpoint it can't load) leaves the others up
        if (!wanted()) return
        const err = { message: e instanceof Error ? e.message : String(e), code: (e as SvcError)?.code ?? '' }
        const said = previewNotice(null, err)
        const entry = previewFailureLog(err)
        if (entry) log[entry.level](`${model}: ${entry.message}`, { detail: entry.detail, source: entry.source })
        pane = { model, state: 'failed', error: said.short, errorDetail: said.detail, errorCode: err.code }
      }
      if (!wanted()) return
      setPane(i + 1, pane)
    }
  }, {
    wait: PREVIEW_DEBOUNCE_MS,
    onState: s => { runState.value = s },
    // A failed preview must be visible, not a console-only unhandled rejection — and the previous
    // result must go with it. "12 cells" beside "Wrong version open" reads as twelve cells in THIS
    // version; the count no longer describes anything we accepted.
    onError: e => {
      fail(e instanceof Error ? e.message : String(e), (e as SvcError)?.code ?? '')
      starting.value = false
      clearResult()
    },
  })

  // Pinning has to take effect NOW, not after the queue drains. `previewBlocker` stops new requests,
  // but a request queued a moment before the click would still run — so the readout stayed
  // "Previewing…" and the pin read as a dead button. `dropPending` (not `cancel`) because the run in
  // flight is the freshest there will be and its mask is the one that ends up on screen: superseding
  // it would leave the readout describing an older result.
  // Unpinning must refresh, not wait for the next move. The view has probably moved while pinned (the
  // bridge kept reporting; `request` kept declining), and the bridge dedups against the region it last
  // reported — so there may be no further event to ride, and the user would sit looking at a mask for
  // a region they left. "Follow the view again" has to include catching up to it.
  watch(pinned, v => (v ? scheduler.dropPending() : request()))

  /** Ask for a preview unless something says not to. Safe to call on every keystroke. */
  function request() {
    if (blocker.value !== null || !context.value) return
    scheduler.schedule(context.value)
  }

  // ── waiting out a cold worker ───────────────────────────────────────────────
  // A request that arrives while the worker is still importing gets `202 {starting}` instead of a
  // result, and the worker cannot call back when it is ready. That made the 202 a DEAD END: the UI sat
  // on "Starting…" until the user happened to change a parameter again, so toggling the preview on — or
  // editing a param during the ~18 s warm-up — looked like a preview that never finished. So poll, and
  // re-issue the request that got the 202. Decision logic is `warmPollAction` (pure, tested).
  let warmTimer: ReturnType<typeof setTimeout> | null = null
  let warmStartedAt = 0

  function cancelWarmPoll() {
    if (warmTimer !== null) { clearTimeout(warmTimer); warmTimer = null }
  }

  function pollUntilWarm() {
    if (warmTimer !== null) return          // one loop at a time, however many 202s arrive
    warmStartedAt = Date.now()
    const tick = async () => {
      warmTimer = null
      await refreshStatus()
      // refreshStatus sets `starting` from the backend; it is authoritative from here on
      switch (warmPollAction(status.value, Date.now() - warmStartedAt,
                             { enabled: enabled.value, pinned: pinned.value })) {
        case 'stop':                        // user turned it off or pinned — their choice, not an error
          starting.value = false
          return
        case 'request':
          starting.value = false
          request()
          return
        case 'abandon':
          starting.value = false
          fail('The preview worker did not start.', 'timeout')
          return
        default:
          warmTimer = setTimeout(tick, WORKER_WARM_POLL_MS)
      }
    }
    warmTimer = setTimeout(tick, WORKER_WARM_POLL_MS)
  }

  /** The module page keeps this current; a change re-previews (debounced). */
  function setContext(ctx: PreviewContext | null) {
    context.value = ctx
    request()
  }

  async function start() {
    enabled.value = true
    pinned.value = false
    error.value = ''
    errorCode.value = ''
    starting.value = true
    try {
      // warm first: pays the worker's imports (and, on the first run, the normalisation statistic) at
      // toggle-on rather than making the user's first parameter change look like a 10 s hang
      await previewApi.start(context.value ?? undefined)
    } catch (e) {
      fail(e instanceof Error ? e.message : String(e), (e as SvcError)?.code ?? '')
    }
    await refreshStatus()
    request()
  }

  async function stop() {
    enabled.value = false
    scheduler.cancel()               // drop pending + supersede in flight, so no late mask lands
    cancelWarmPoll()                 // …and stop waiting on a worker we are about to shut down
    clearResult()
    viewerStore.setPreviewBox(null)  // the next preview starts from the view again
    error.value = ''
    errorCode.value = ''
    starting.value = false
    try {
      // sweeps the preview labels store AND stops the worker — the only thing that releases the
      // model's VRAM. `taskDir` scopes the sweep to the currently-open image.
      await previewApi.stop(viewerStore.openImage?.taskDir)
    } catch (e) {
      fail(e instanceof Error ? e.message : String(e))
    }
    await refreshStatus()
  }

  const toggle = () => (enabled.value ? stop() : start())

  // ── the view-change trigger ─────────────────────────────────────────────────
  // Subscribed once, at store creation, NOT in a component's onMounted: the preview must keep tracking
  // the view while the user is on another page (the worker and the layer both outlive the panel).
  //
  // The BROWSER VIEWER writes to `useViewerStore().visibleRegion`, and we watch that directly rather
  // than routing through a WS message: the store update happens in the same tab, debounce is already
  // done at the viewer store's sink, and this saves a round trip through the backend just to reach a
  // peer store.
  watch(() => viewerStore.visibleRegion, () => { request() })
  // a model ticked or unticked; by value, since the list is recomputed whenever the form changes
  watch(() => compareWith.value.join('\n'), v => {
    if (!v) viewerStore.setModelCompare(null)   // now, not when the model still running has finished
    request()
  })
  watch(() => viewerStore.compareAction, a => { if (a?.kind === 'close') comparePicks.value = [] })
  // A preview refused with `weights-downloading` waits on the `model-weights:` job; when that job
  // ends, ask again — a `done` previews, a `failed` comes back as the same refusal with a fresh job.
  useTaskCompletionWatch({
    enabled: () => errorCode.value === 'weights-downloading'
      || !!viewerStore.modelCompare?.panes.some(p => p.errorCode === 'weights-downloading'),
    frameTypes: ['task:status'],
    isTrigger: f => isWeightsJob(String(f.taskId ?? '')) && ['done', 'failed'].includes(String(f.status ?? '')),
    debounceMs: 0,
    onComplete: () => { error.value = ''; errorCode.value = ''; request() },
  }).install()
  watch(() => viewerStore.openImage, () => {
    // Opening a different image (route load, valueName picker) invalidates the mask on screen — the
    // preview labels store belongs to the previous vn/uid pair.
    scheduler.cancel()
    clearResult()
    viewerStore.setPreviewBox(null)
    void refreshStatus().then(request)
  })

  return {
    enabled, pinned, runState, status, context, counts, passes, fallback2d, signal, tiling,
    error, errorCode, starting,
    comparePicks, compareOffered, compareLabels, compareWith,
    compareStatus: computed(() => compareProgress(viewerStore.modelCompare)),
    blocker, notice, summary, busy, baseOnly, tiled, composite, warnings, notPreviewed,
    setContext, request, start, stop, toggle, refreshStatus,
    /** show the current result now, skipping the debounce (the manual "preview now" action) */
    flush: () => scheduler.flush(),
  }
})

// Replace the live instance on hot-reload — see the note in `stores/customModules.ts`.
if (import.meta.hot) import.meta.hot.accept(acceptHMRUpdate(useTaskPreviewStore, import.meta.hot))
