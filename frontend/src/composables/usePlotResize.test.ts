import { describe, it, expect, vi, beforeEach, afterEach } from 'vitest'
import { effectScope, ref } from 'vue'
import { usePlotResize } from './usePlotResize'
import { SLOW_PAINT_MS } from '../utils/slowPaint'

// Hand-driven frames + clock, as in utils/slowPaint.test.ts. `usePlotResize` is called outside a
// component (an effect scope), so its `onMounted` observer never attaches — `redraw()` is the path
// under test, which is the one every option toggle takes.
let queued: Array<() => void> = []
let now = 0
const flushMicro = async () => { for (let i = 0; i < 8; i++) await Promise.resolve() }
async function frame() { const cbs = queued; queued = []; cbs.forEach(cb => cb()); await flushMicro() }

beforeEach(() => {
  queued = []; now = 0
  vi.stubGlobal('requestAnimationFrame', (cb: () => void) => { queued.push(cb); return queued.length })
  vi.stubGlobal('cancelAnimationFrame', () => {})
  vi.stubGlobal('performance', { now: () => now })
  vi.spyOn(console, 'warn').mockImplementation(() => {})   // "onMounted outside a component"
})
afterEach(() => { vi.unstubAllGlobals(); vi.restoreAllMocks() })

function setup(drawMs: number, opts?: { slowPaint?: boolean }) {
  const host = ref({ clientWidth: 400, clientHeight: 300, isConnected: true } as unknown as HTMLElement)
  const log: string[] = []
  const scope = effectScope()
  const box = scope.run(() => usePlotResize(host, () => { log.push('draw'); now += drawMs }, opts))!
  return { box, log, scope }
}

describe('usePlotResize — slow redraws', () => {
  it('with slowPaint, a redraw after a slow draw raises `redrawing` before it draws', async () => {
    const { box, log } = setup(SLOW_PAINT_MS + 300, { slowPaint: true })
    box.redraw(); await frame()                     // first draw: nothing known yet
    expect(log).toEqual(['draw'])
    expect(box.redrawing.value).toBe(false)
    box.redraw(); await frame()                     // the coalesced frame runs the paint
    expect(box.redrawing.value).toBe(true)          // announced …
    expect(log).toEqual(['draw'])                   // … and not yet drawn, so the wheel can paint
    await frame(); await frame()
    expect(log).toEqual(['draw', 'draw'])
    expect(box.redrawing.value).toBe(false)
  })

  it('with slowPaint, a fast plot never raises it', async () => {
    const { box, log } = setup(10, { slowPaint: true })
    for (let i = 0; i < 3; i++) { box.redraw(); await frame() }
    expect(log).toEqual(['draw', 'draw', 'draw'])
    expect(box.redrawing.value).toBe(false)
  })

  it('without the option a slow draw is never delayed (a canvas painter must not wait frames)', async () => {
    const { box, log } = setup(SLOW_PAINT_MS + 300)
    box.redraw(); await frame()
    box.redraw(); await frame()
    expect(log).toEqual(['draw', 'draw'])
    expect(box.redrawing.value).toBe(false)
  })
})

// Every view that builds its own Observable Plot inside the render it hands to `usePlotResize` has
// redraws with no request behind them (resize, theme, a mode toggle) — no loading flag sees them. One
// that can be slow opts in and SHOWS the flag; one that cannot be is listed here with why.
const RAW = import.meta.glob('/src/**/*.vue', { query: '?raw', import: 'default', eager: true }) as Record<string, string>
const SMALL_PLOTS: Record<string, string> = {
  'components/plots/FlowTrainingView.vue': 'one <path> per loss term — a few elements however many epochs',
  'modules/cluster/ClusterHmmStatesPanel.vue': 'a states × features grid — tens of cells',
  'modules/cluster/ClusterHmmTransitionsPanel.vue': 'a states × states grid — tens of cells',
}

describe('self-drawn plots announce a slow redraw', () => {
  const views = Object.entries(RAW)
    .map(([path, text]) => ({ path: path.replace('/src/', ''), text }))
    .filter(v => /usePlotResize\(\s*host\s*,\s*render\b/.test(v.text) && /Plot\.plot\(/.test(v.text))

  it('finds the views it polices', () => {
    expect(views.map(v => v.path)).toContain('components/plots/TrackPathsView.vue')
  })

  it.each(['components/plots/TrackPathsView.vue', 'components/plots/TrackDiagnosticsView.vue'])(
    '%s opts in and shows the wheel on `redrawing`', path => {
      const text = RAW[`/src/${path}`]
      expect(text).toMatch(/usePlotResize\(host, render, \{ slowPaint: true \}\)/)
      expect(text).toMatch(/<PlotSpinner v-(?:else-)?if="redrawing"/)
    })

  it('every other one is listed as small, with a reason', () => {
    const unlisted = views
      .filter(v => !/slowPaint: true/.test(v.text))
      .map(v => v.path)
      .filter(p => !(p in SMALL_PLOTS))
    expect(unlisted).toEqual([])
  })

  it('an opted-in view uses the flag (an unread `redrawing` is a wheel nobody sees)', () => {
    const silent = views
      .filter(v => /slowPaint: true/.test(v.text) && !/<PlotSpinner v-(?:else-)?if="redrawing"/.test(v.text))
      .map(v => v.path)
    expect(silent).toEqual([])
  })
})
