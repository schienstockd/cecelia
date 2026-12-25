import { describe, it, expect } from 'vitest'
import { BACKEND_CALL } from './api'
import { openingTags, templateBlock, sinkOf, rangeControls, undeclaredControls, rearmedTimers,
         driftingTextFields, schedulerCallbacks } from './continuousControls'

describe('openingTags', () => {
  it('does not end a tag on a `>` inside an attribute value', () => {
    const tags = openingTags('<input type="range" @input="a = x => x + 1" /><span>')
    expect(tags[0]).toContain('x => x + 1')
    expect(tags[1]).toBe('<span>')
  })
  it('ignores a `<` that is not a tag start', () => {
    expect(openingTags('{{ a < b }}<span>')).toEqual(['<span>'])
  })
})

describe('templateBlock', () => {
  // the scan used to run over the whole SFC; a `<` in the script (a comparison, a TS generic) opened a
  // quote-tracking run that the next apostrophe in a comment swallowed, and the scanner silently found
  // nothing from there on. Two real components dropped out of the audit that way.
  it('scans the template, not the script — an apostrophe in a comment cannot blind it', () => {
    const sfc = `<script setup lang="ts">
// it doesn't matter if a < b here
const n = ref(0)
</script>
<template><input type="range" @input="go()" /></template>`
    expect(templateBlock(sfc).trim()).toBe('<input type="range" @input="go()" />')
    expect(undeclaredControls(sfc)).toHaveLength(1)
  })
})

describe('sinkOf', () => {
  it('a write is a write', () => {
    expect(sinkOf('t = Number(($event.target as HTMLInputElement).value)', false)).toBe('bind')
    expect(sinkOf('pools[name] = +($event.target as HTMLInputElement).value', false)).toBe('bind')
    expect(sinkOf('f.duration = Number(x)', false)).toBe('bind')
    expect(sinkOf('anything', true)).toBe('bind')                    // v-model
  })
  it('an emit hands the decision to the parent', () => {
    expect(sinkOf("emit('update:lineWidth', v)", false)).toBe('emit')
    expect(sinkOf("$emit('update:zSlice', v)", false)).toBe('emit')
  })
  it('anything else is a call, and must be declared', () => {
    expect(sinkOf('set({ fontSize: 12 })', false)).toBe('call')
    expect(sinkOf('layout.applyTemplate(k, uniform(2, 3))', false)).toBe('call')
    // a comparison is not an assignment
    expect(sinkOf('go(a === b)', false)).toBe('call')
  })
})

describe('rangeControls', () => {
  it('picks up the release-only escape hatch', () => {
    const [c] = rangeControls(
      `<input type="range" :value="n" @input="n = +$event.target.value" @change="apply(n)" />`)
    expect(c.sink).toBe('bind')
    expect(c.hasChange).toBe(true)
  })
  it('ignores non-range inputs', () => {
    expect(rangeControls('<input type="text" @input="go()" />')).toEqual([])
  })
  it('flags a side-effecting drag handler', () => {
    expect(undeclaredControls('<input type="range" @input="refreshOverlays()" />')).toHaveLength(1)
  })
})

// ── The enforcement ────────────────────────────────────────────────────────────────────────────
// A continuous control (`<input type="range">`) fires per pixel of travel. Its `@input` may WRITE the
// value; anything more has to be coalesced or moved to `@change` (once, on release). See
// docs/UI.md → *Continuous controls* for the rule and utils/continuousControls.ts for the reasoning.
//
// A file appears below only if one of its sliders calls something on `@input` — i.e. the effect is not
// visibly a write and not visibly release-only, so somebody had to check where it lands. The value
// says where. Adding a slider whose handler does real work fails this test until the sink is named.
const DECLARED_SINKS: Record<string, string> = {
  'components/canvas/PlotOptions.vue':
    'emits a vis patch into panel state; the plots it restyles rebuild at most once per frame (PlotChart)',
  'components/canvas/LayoutCanvas.vue':
    'applyTemplate mutates the board layout store — debounced autosave, and the slot re-renders coalesce in PlotChart',
  'components/TitleCardControls.vue':
    'patches the local title-card config object; the card is only rendered at record time',
  'modules/MoviesModule.vue':
    'sets the CSS zoom of the <video> element + the persisted preference; no request, no re-decode',
  'modules/ViewerWindow.vue':
    'the timepoint scrubber: paints through usePlotResize (rafCoalesce) and prefetches through debouncedLatest — the two canonical schedulers, one per half',
}

const RAW = import.meta.glob('/src/**/*.vue', { query: '?raw', import: 'default', eager: true }) as Record<string, string>
const sources = Object.entries(RAW).map(([path, text]) => ({ path: path.replace('/src/', ''), text }))

describe('continuous controls do not fire an un-coalesced effect per event', () => {
  it('the glob resolved', () => { expect(sources.length).toBeGreaterThan(50) })

  it('every side-effecting slider handler names where its effect lands', () => {
    const undeclared = sources
      .filter(s => undeclaredControls(s.text).length > 0)
      .filter(s => !(s.path in DECLARED_SINKS))
      .map(s => s.path)
    expect(undeclared).toEqual([])
  })

  it('the declaration list stays honest — every entry still has such a slider', () => {
    const stale = Object.keys(DECLARED_SINKS).filter(p => {
      const s = sources.find(x => x.path === p)
      return !s || undeclaredControls(s.text).length === 0
    })
    expect(stale).toEqual([])
  })

  it('no slider reaches the network straight from its @input', () => {
    const direct = sources.flatMap(s => rangeControls(s.text)
      .filter(c => BACKEND_CALL.test(c.handler) || /\baxios\b/.test(c.handler))
      .map(() => s.path))
    expect(direct).toEqual([])
  })
})

describe('rearmedTimers', () => {
  it('matches the clear-then-re-arm shape', () => {
    expect(rearmedTimers('if (t) clearTimeout(t); t = setTimeout(go, 200)')).toEqual(['t'])
  })
  it('a one-shot timer is not a re-arm', () => {
    expect(rearmedTimers('const t = setTimeout(go, 200); onUnmounted(() => clearTimeout(t))')).toEqual([])
  })
})

describe('driftingTextFields', () => {
  it('flags a text field bound with :value and committed on @change', () => {
    expect(driftingTextFields('<input type="text" :value="name" @change="save($event)" />')).toHaveLength(1)
    expect(driftingTextFields('<input :value="name" @change="save($event)" />')).toHaveLength(1)   // no type = text
  })
  it('a v-model draft is the fix, so it is not flagged', () => {
    expect(driftingTextFields('<input type="text" v-model="draft" @change="save(draft)" />')).toEqual([])
  })
  it('a select cannot drift — its value only changes when the user picks, which fires change', () => {
    expect(driftingTextFields('<select :value="v" @change="set($event)"><option/></select>')).toEqual([])
  })
  // REVISED (2026-08-24). This used to assert a range was NOT this rule's business — it was the
  // continuous-controls rule's. That drew the line in the wrong place, and a `:value` + `@change` range
  // fell through BOTH: `undeclaredControls` only looks at `@input` handlers, so a slider that commits on
  // release is invisible to it, and this rule excluded the type. The viewer's z slider then drifted
  // exactly as a text field does, and worse — a drag is far longer than a keystroke, so every re-render
  // in between patched the thumb back out from under the pointer.
  it('flags a range committed on @change with nothing writing the value mid-drag', () => {
    expect(driftingTextFields('<input type="range" :value="n" @change="apply(n)" />')).toHaveLength(1)
  })
  it('the canonical range shape — @input writes, @change commits — cannot drift', () => {
    // This is the pattern docs/UI.md prescribes and PoolThrottle/PopulationManager use. It is controlled
    // on every event, so widening the type list without this exemption over-reports it as a bug.
    expect(driftingTextFields(
      '<input type="range" :value="n" @input="n = +$event.target.value" @change="apply(n)" />')).toEqual([])
    expect(driftingTextFields('<input type="range" :value="n" @input="apply(n)" />')).toEqual([])
    expect(driftingTextFields('<input type="range" v-model="n" @change="apply(n)" />')).toEqual([])
  })
})

// The sibling of the coalescing rule, and the same underlying mistake: letting the DOM and the model
// disagree. A field bound with `:value` and committed on `@change` is uncontrolled while focused, and
// Vue force-patches `value` against the DOM's current text on every element patch — so a re-render
// mid-typing throws away what the user typed. Reported as "I enter a movie name and it reverts to the
// prefilled one"; the plot-styling panel had five more of them. `useFieldDraft` is the fix.
describe('no text field lets the DOM drift from its binding', () => {
  it('every :value + @change text field uses a v-model draft', () => {
    const drifting = sources
      .flatMap(s => driftingTextFields(s.text).map(tag => `${s.path}: ${tag.slice(0, 80)}`))
    expect(drifting).toEqual([])
  })
})

// The coalescing rule again, from the other side. Five near-copies of the same scheduler had grown up
// across the app, each with its own answer to "what happens to the superseded run" — which is exactly
// the divergence a canonical helper exists to stop. There are three now (`debouncedLatest` for a
// request, `rafCoalesce` for a paint, `debouncedSave` for a write); a new hand-rolled one must say what
// it is. Legitimate re-arming timers exist — that's what this list is; it is not an exemption from the
// rule so much as the inventory that makes a NEW entry a visible decision.
// Meta-ratchet: growing DECLARED_TIMERS requires bumping DECLARED_TIMERS_MAX in the same PR, so a
// reviewer sees "weaken the check" attempts.
const DECLARED_TIMERS_MAX = 14
const DECLARED_TIMERS: Record<string, string> = {
  'utils/debouncedLatest.ts': 'IS the canonical request scheduler',
  'utils/debouncedSave.ts':   'IS the canonical write-behind scheduler',
  'stores/ws.ts':             'connect timeout + reconnect backoff — a deadline per attempt, not a debounce',
  'composables/useFlash.ts':          'clears the "copied"/"saved" flash; re-armed so a second flash restarts the window',
  'composables/useDelayedLoading.ts': 'LEADING delay before a spinner appears — the opposite shape',
  'composables/useCanvasZoom.ts':     'trailing "the drag has stopped" detector for the compositor layer, not the zoom itself',
  'composables/useTaskCompletionWatch.ts':
    'coalesces terminal WS frames over an 8 s window — no result, no restore; the canonical helper for that job (INVENTORY)',
  'components/ConfirmButton.vue':     'disarms a confirm button after a grace period',
  'components/canvas/PlotPicker.vue': 'hover intent — a kind shows its plots only once the pointer rests on it, so crossing the column on the way to a card does not flip it',
  'stores/taskPreview.ts':            'a POLL loop while the preview worker warms up — each tick arms the next',
  'stores/guide.ts':
    'two, both deliberate: a POLL that re-reads DOM-derived gate state while a guide is open (Vue cannot track a <select>\'s value), and a one-shot delay before advancing a satisfied step so the user sees it acknowledged',
  'composables/usePlaybackTimer.ts':
    'the shared timecourse playback clock (viewer window, population positions) — a chosen frame rate, so a timer and not rAF; each tick arms the next, and a tick that finds the frame uncached holds instead of advancing',
  'components/canvas/SummaryPanel.vue':
    'trailing sticky window that holds the plot spinner up between fetches during a click burst — the fetch scheduler stays at the standard 80 ms wait; this only defers the spinner-off transition so intermediate re-renders stay covered instead of the plot trickling in one pop at a time',
}

describe('nobody hand-rolls a fourth debounce', () => {
  const ALL_SRC = import.meta.glob('/src/**/*.{vue,ts}', { query: '?raw', import: 'default', eager: true }) as Record<string, string>
  const srcs = Object.entries(ALL_SRC)
    .map(([path, text]) => ({ path: path.replace('/src/', ''), text }))
    // the scanner itself carries these patterns as regex literals
    .filter(s => !s.path.endsWith('.test.ts') && s.path !== 'utils/continuousControls.ts')

  it('every re-armed timer says what it is', () => {
    const undeclared = srcs
      .filter(s => rearmedTimers(s.text).length > 0)
      .filter(s => !(s.path in DECLARED_TIMERS))
      .map(s => s.path)
    expect(undeclared).toEqual([])
  })

  it('the list stays honest — every entry still has one', () => {
    const stale = Object.keys(DECLARED_TIMERS).filter(p => {
      const s = srcs.find(x => x.path === p)
      return !s || rearmedTimers(s.text).length === 0
    })
    expect(stale).toEqual([])
  })

  it('the declared list has not grown — bump DECLARED_TIMERS_MAX with justification', () => {
    expect(Object.keys(DECLARED_TIMERS).length).toBeLessThanOrEqual(DECLARED_TIMERS_MAX)
  })
})

// ── A ResizeObserver that re-renders INTO what it observes ────────────────────
//
// Same family as the rules above — an effect that outruns its cause — but the feedback is structural
// rather than merely wasteful. Five views had written `new ResizeObserver(() => render())` where
// `render` appends an `<svg>` into the observed element, and every one of them sized that svg with a
// floor (`Math.max(200, host.clientWidth)`): in a panel narrower than the floor the svg is wider than
// its host, the host grows, the observer fires again. The browser breaks the cycle and reports
// "ResizeObserver loop completed with undelivered notifications" — which is exactly what showed up in
// the log rail. `usePlotResize` is the fix (rAF coalescing + skip a render the size did not ask for).
// Meta-ratchet: growing RO_EXEMPT requires bumping RO_EXEMPT_MAX in the same PR, so a reviewer sees
// "weaken the check" attempts.
const RO_EXEMPT_MAX = 8
const RO_EXEMPT: Record<string, string> = {
  'components/canvas/CanvasPanel.vue':
    'writes its OWN height to keep a square plot square — but through rafCoalesce, NOT in the callback (pinned below)',
  // it DOES size a child from the measurement (the zoom workspace), which is the Movies trap — but
  // that child is `position: absolute` inside a box with no `overflow`, so it cannot put a scrollbar
  // on the observed element and cannot move its box
  'composables/useCanvasWorkspace.ts': 'sizes an out-of-flow child in a non-scrolling box — cannot move what it observes',
  'composables/usePlotResize.ts': 'IS the fix (and `observeBoxChanges`, its size-guarded twin for canvas/rAF painters)',
  'components/TeleportPopover.vue':
    're-places a floating box: writes only fixed top/left, whose box size is position-independent — but through rafCoalesce, NOT in the callback (pinned below)',
  'modules/MoviesModule.vue':
    'measures the viewport into the video\'s box — but through rafCoalesce, NOT in the callback (pinned below)',
  // Observes the WebGPU canvas so the popout's `viewState.canvas.{width,height}` follows a resize —
  // the movie surfaces read those fields as the size fields' placeholder. Callback body is a single
  // `publishViewStateSink.schedule(undefined)`: no DOM write to the observed element, so no
  // self-resize loop is possible.
  'modules/ViewerWindow.vue': 'schedules a debouncedLatest publish; callback writes no DOM',
  'components/SelectionTable.vue':
    'fit="fill" measures its parent to widen one column to the spare width — through rafCoalesce, NOT in the callback (pinned below)',
  'components/canvas/CanvasTray.vue':
    'measures its row to choose how many chips fit — filling it changes its height, so through rafCoalesce, NOT in the callback (pinned below)',
}

describe('no plot re-renders into the element it observes', () => {
  // `sources` above is .vue only; the observer pattern also lives in composables, so this block needs
  // both extensions
  const RO_RAW = import.meta.glob('/src/**/*.{vue,ts}', { query: '?raw', import: 'default', eager: true }) as Record<string, string>
  const roSources = Object.entries(RO_RAW).map(([path, text]) => ({ path: path.replace('/src/', ''), text }))

  it('every ResizeObserver that triggers a render goes through usePlotResize', () => {
    const offenders = roSources
      .filter(s => /new ResizeObserver\(/.test(s.text))
      .filter(s => !(s.path in RO_EXEMPT))
      .filter(s => !s.path.endsWith('.test.ts'))
      .map(s => s.path)
    expect(offenders).toEqual([])
  })

  it('the RO exemption list has not grown — bump RO_EXEMPT_MAX with justification', () => {
    expect(Object.keys(RO_EXEMPT).length).toBeLessThanOrEqual(RO_EXEMPT_MAX)
  })

  // Two exemptions are CONDITIONAL, and the condition is the whole point: each writes layout that the
  // observed element's own box depends on. Inline in the callback that is a self-resize during
  // delivery — exactly what the browser reports as "ResizeObserver loop completed with undelivered
  // notifications", and both of them did, in the log rail. Prose was not enough to keep either right,
  // so the callback line itself is pinned. The value is the function that must NOT be called inline.
  const RO_SCHEDULED: Record<string, string> = {
    // writes `root.style.height` on the element it OBSERVES; the `>1px` guard bounds the loop, not the
    // message
    'components/canvas/CanvasPanel.vue': 'enforceSquare',
    // measures into `displaySize`, which sizes the video INSIDE the observed viewport: grown past the
    // box a scrollbar appears, and that shrinks the CONTENT box the observer reports. The border box
    // never moves — which is how "measures a video element; writes nothing" read as safe for a release,
    // and why `roLoopTrace` now measures the inner box too.
    'modules/MoviesModule.vue': 'measureViewport',
    // observes the popover it also MOVES. Moving a `position: fixed` box cannot resize it, so this is
    // not the self-resize the other two are — but a box that grows (async content, a collapsible
    // section) fires the observer per step, and a re-place is a paint, so it takes the same route.
    'components/TeleportPopover.vue': 'reposition',
    // widens a column INSIDE the box it observes, to exactly that box's width
    'components/SelectionTable.vue': 'parentPx',
    // chooses which chips go on the row it observes; the chips change the row's height
    'components/canvas/CanvasTray.vue': 'width.value',
  }
  it.each(Object.entries(RO_SCHEDULED))(
    '%s schedules its write instead of writing in the callback', (path, inlineFn) => {
    const src = roSources.find(s => s.path === path)!.text
    const ctorLine = src.split('\n').find(l => l.includes('new ResizeObserver(')) ?? ''
    expect(ctorLine).toContain('schedule')
    expect(ctorLine).not.toContain(inlineFn)
  })

  it('the exemption list stays honest — every entry still exists and still observes', () => {
    const stale = Object.keys(RO_EXEMPT).filter(p => {
      const s = roSources.find(x => x.path === p)
      return !s || !/new ResizeObserver\(/.test(s.text)
    })
    expect(stale).toEqual([])
  })
})

// ── A scheduled request hands on its signal ───────────────────────────────────
//
// `debouncedLatest` / `latestRun` give `work` a third argument, `signal`, that aborts once the run is
// superseded or cancelled. A callback that drops it leaves a superseded request running to its end —
// and the next request waits for it (`debouncedLatest` never runs two at once), so the newer selection
// sits behind every request of the old one. Every scheduler callback takes the signal, or is listed
// here with why it has no request to stop. Growing the list means bumping NO_SIGNAL_MAX in the same
// change.
const NO_SIGNAL_MAX = 12
const NO_SIGNAL: Record<string, string> = {
  'utils/resizePaint.ts#settle': 'a paint, no request',
  'tasks/TaskRunner.vue#optionRefetch': "calls the host's onReloadDefs prop — the request is the host's",
  'stores/taskPreview.ts#scheduler':
    'starts a preview RUN that writes the scratch layer the viewer swaps to — a compute job, not a read to drop',
  'modules/TasksView.vue#show': 'opens a project — a state change, not a read',
  'modules/ViewerWindow.vue#pump': 'the prefetch walk aborts its own slab fetches (`schedulePump`, per-timepoint AbortControllers)',
  'modules/ViewerWindow.vue#tilePump': 'tile fetches carry their own per-tile AbortControllers',
  'modules/ViewerWindow.vue#zPump': 'a renderer re-point; aborts the in-flight slab fetches itself',
  'modules/ViewerWindow.vue#levelPump': 'a renderer reallocate, no request of its own',
  'modules/ViewerWindow.vue#publishRegionSink': 'publishes to the viewer store, no request',
  'modules/ViewerWindow.vue#publishViewStateSink': 'publishes to the viewer store, no request',
  'modules/ViewerWindow.vue#cacheClears': 'each run applies the clears merged so far — never superseded, so never aborted',
  'composables/useVwShare.ts#recomputeLandscapeSched':
    'reads the canvas (GPU readback); its one request is a fire-and-forget write',
}

describe('schedulerCallbacks', () => {
  it('counts the callback parameters, through a type argument with braces and an async arrow', () => {
    const src = `const a = debouncedLatest<{ x: number; y: Map<string, number> }>(
      async ({ x, y }, isCurrent, signal) => {}, { wait: 1 })
    const b = latestRun<void>((_a, isCurrent) => go(isCurrent))
    const c = debouncedLatest<void>(async () => paint(), { wait: 5 })
    const d = latestRun<string>(q => go(q))
    const e = debouncedLatest<void>(work, { wait: 5 })`
    expect(schedulerCallbacks(src)).toEqual([
      { name: 'a', params: 3 }, { name: 'b', params: 2 }, { name: 'c', params: 0 },
      { name: 'd', params: 1 }, { name: 'e', params: null }])
  })
})

describe('a scheduled request hands on its signal', () => {
  const ALL_SRC = import.meta.glob('/src/**/*.{vue,ts}', { query: '?raw', import: 'default', eager: true }) as Record<string, string>
  const sites = Object.entries(ALL_SRC)
    .map(([path, text]) => ({ path: path.replace('/src/', ''), text }))
    // the scheduler itself, and the scanner whose doc carries the pattern
    .filter(s => !s.path.endsWith('.test.ts') && s.path !== 'utils/debouncedLatest.ts' && s.path !== 'utils/continuousControls.ts')
    .flatMap(s => schedulerCallbacks(s.text).map(c => ({ key: `${s.path}#${c.name}`, params: c.params })))

  it('the scan finds the schedulers', () => { expect(sites.length).toBeGreaterThan(30) })

  it('every scheduler callback takes the signal, or is listed with why it has no request to stop', () => {
    const dropped = sites.filter(c => (c.params ?? 0) < 3 && !(c.key in NO_SIGNAL)).map(c => c.key)
    expect(dropped).toEqual([])
  })

  it('the list stays honest — every entry is still a scheduler that drops the signal', () => {
    const stale = Object.keys(NO_SIGNAL).filter(k => !sites.some(c => c.key === k && (c.params ?? 0) < 3))
    expect(stale).toEqual([])
  })

  it('the list has not grown — bump NO_SIGNAL_MAX with justification', () => {
    expect(Object.keys(NO_SIGNAL).length).toBeLessThanOrEqual(NO_SIGNAL_MAX)
  })
})
