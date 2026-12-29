// SummaryPanel's linked-brushing "Select" chip strip in a real browser: on a categorical frequency
// chart (Track cluster frequency) the strip sits BELOW the plot, never over it. It used to be an
// absolute overlay at the bottom of the body, so it covered the rotated x-axis labels.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { h, provide, reactive } from 'vue'
import { routeLocationKey } from 'vue-router'
import SummaryPanel from './SummaryPanel.vue'
import { frames, mountInto } from '../../test/browser/mount'
import spec from '../../../../app/src/plotDefinitions/track_cluster_frequency.json'
import trackSpec from '../../../../app/src/plotDefinitions/track_measures.json'
import type { PlotSpec } from '../../plots/types'

const CATS = ['fast high-turning', 'fast straight', 'long meandering', 'long-range displacing',
              'slow confined', 'straight short slow']
const MEASURE = 'clusters.behaviour'

function serve() {
  const plot = {
    chartType: 'stacked100', measure: MEASURE, measureType: 'categorical', granularity: 'track',
    categories: CATS,
    series: ['A', 'B', 'C'].map(uID => ({ pop: 'default/tracked', value_name: 'default', uID,
      counts: CATS.map(() => 10), values: CATS.map(() => 1 / CATS.length) })),
  }
  vi.stubGlobal('fetch', vi.fn(async (url: string) => {
    const u = String(url)
    const body = u.includes('/api/gating/channels') ? { columns: [], obsColumns: [], trackObsColumns: [MEASURE] }
      : u.includes('/api/plot_data') ? plot : {}
    return new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } })
  }))
}

async function settle(host: HTMLElement) {
  for (let i = 0; i < 80 && !host.querySelector('.sp-brush-strip'); i++)
    await new Promise(r => setTimeout(r, 25))
  for (let i = 0; i < 80 && !host.querySelector('.plot-host svg'); i++) await new Promise(r => setTimeout(r, 25))
  await frames(4)
}

afterEach(() => vi.unstubAllGlobals())

describe('SummaryPanel Select strip', () => {
  it('sits below the plot, inside the panel body — never over the x-axis labels', async () => {
    serve()
    const host = mountInto({ setup() { provide(routeLocationKey, reactive({ path: '/analysis', query: {}, params: {} }) as never) },
      render: () => h('div', { style: 'width:560px;height:480px;display:flex;flex-direction:column' },
      [h(SummaryPanel, {
        index: 0, active: true, spec: spec as unknown as PlotSpec, projectUid: 'p', imageUid: 'A',
        series: [{ valueName: 'default', pop: 'default/tracked', popType: 'live' }],
        seriesColor: () => '#888', ui: { chartType: 'stacked100', measure: MEASURE }, docked: true,
      })]) })
    await settle(host)
    const strip = host.querySelector('.sp-brush-strip')
    const plot = host.querySelector('.plot-host')
    const body = host.querySelector('.sp-body')
    expect(strip, 'Select strip rendered').not.toBeNull()
    expect(plot, 'chart rendered').not.toBeNull()
    const s = strip!.getBoundingClientRect(), p = plot!.getBoundingClientRect(), b = body!.getBoundingClientRect()
    expect(s.top).toBeGreaterThanOrEqual(p.bottom - 0.5)      // no overlap with the chart (axis labels included)
    expect(s.bottom).toBeLessThanOrEqual(b.bottom + 0.5)      // and not clipped off the panel body
    expect(p.height).toBeGreaterThan(150)                     // the chart still gets the room left over
  })
})

describe('SummaryPanel Show series picker', () => {
  // It was an absolute popup inside the panel, so the panel's overflow:hidden clipped it at the plot
  // edge — rows and the Show button were unreachable. It is now teleported out of the panel.
  it('opens outside the panel, whole box on screen and clickable', async () => {
    vi.stubGlobal('fetch', vi.fn(async (url: string) => {
      const body = String(url).includes('/api/plot_data') ? { chartType: 'boxplot', measure: 'live.track.speed', series: [] } : {}
      return new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } })
    }))
    const host = mountInto({ setup() { provide(routeLocationKey, reactive({ path: '/analysis', query: {}, params: {} }) as never) },
      render: () => h('div', { class: 't-panel', style: 'margin-top:300px;width:320px;height:240px;display:flex;flex-direction:column;overflow:hidden' },
      [h(SummaryPanel, {
        index: 0, active: true, spec: trackSpec as unknown as PlotSpec, projectUid: 'p', imageUid: 'A',
        series: [{ valueName: 'default', pop: 'default/tracked', popType: 'live' }],
        seriesColor: () => '#888', ui: { chartType: 'boxplot' }, docked: false,
      })]) })
    await frames(4)
    const btn = [...host.querySelectorAll<HTMLButtonElement>('button')].find(b => b.querySelector('.pi-chart-bar'))
    expect(btn, 'Show series button rendered').toBeTruthy()
    btn!.click()
    await frames(4)
    const pop = document.querySelector<HTMLElement>('.sp-explode-pop')
    expect(pop, 'picker open').not.toBeNull()
    expect(host.querySelector('.t-panel')!.contains(pop)).toBe(false)   // escaped the clipping panel
    const r = pop!.getBoundingClientRect()
    expect(r.height).toBeGreaterThan(100)                              // all ten measures, not a sliver
    expect(r.left).toBeGreaterThanOrEqual(0)
    expect(r.right).toBeLessThanOrEqual(window.innerWidth)
    const show = [...pop!.querySelectorAll('button')].find(b => b.textContent?.startsWith('Show'))!
    const s = show.getBoundingClientRect()
    expect(show.contains(document.elementFromPoint(s.left + s.width / 2, s.top + s.height / 2))).toBe(true)
  })
})

describe('SummaryPanel images that lack a population', () => {
  // a mouse with two images, one of them without /b: the server counts it, and leaves it out when asked
  const mounted = async (ui: Record<string, unknown>) => {
    const sent: Record<string, unknown>[] = []
    vi.stubGlobal('fetch', vi.fn(async (url: string, init?: RequestInit) => {
      const plot = String(url).includes('/api/plot_data')
      const body = plot ? JSON.parse(String(init!.body)) : {}
      if (plot) sent.push(body)
      return new Response(JSON.stringify(plot ? { chartType: 'boxplot', measure: 'live.track.speed',
        unevenImages: { images: ['B'], leftOut: !!body.sharedImages },
        series: ['/a', '/b'].map(p => ({ pop: `T${p}`, value_name: 'T', uID: '', group: '', q1: 1, median: 2, q3: 3, lower: 0, upper: 4, mean: 2, n: 5, points: [] })) } : {}),
        { headers: { 'Content-Type': 'application/json' } })
    }))
    const host = mountInto({ setup() { provide(routeLocationKey, reactive({ path: '/analysis', query: {}, params: {} }) as never) },
      render: () => h('div', { style: 'width:560px;height:480px;display:flex;flex-direction:column' }, [h(SummaryPanel, {
        index: 0, active: true, spec: trackSpec as unknown as PlotSpec, projectUid: 'p', imageUid: null, setUid: 'S', imageUids: ['A', 'B'],
        replicateAttrs: ['Mouse'], scope: 'summarised',
        series: ['a', 'b'].map(p => ({ valueName: 'T', pop: `/${p}`, popType: 'live' })),
        seriesColor: () => '#888', ui: { chartType: 'boxplot', ...ui }, docked: true })]) })
    await vi.waitFor(() => expect(sent.length).toBeGreaterThan(0))
    await frames(4)
    return { sent, host }
  }
  it('warns while such an image is averaged in', async () => {
    const { sent, host } = await mounted({})
    expect(sent.some(b => 'sharedImages' in b)).toBe(false)
    expect(host.innerHTML).toContain('1 image lacks a population')
    expect(host.textContent).not.toContain('left out')
  })
  it('leaves it out when set, and says so under the plot', async () => {
    const { sent, host } = await mounted({ sharedImages: true })
    expect(sent.every(b => b.sharedImages === true && b.statUnit === 'replicate')).toBe(true)
    expect(host.textContent).toContain('1 image without every group left out')
    expect(host.innerHTML).not.toContain('1 image lacks a population')
  })
})

describe('SummaryPanel cluster populations picked before a re-run', () => {
  const mounted = async (stale: boolean) => {
    let asked = 0
    vi.stubGlobal('fetch', vi.fn(async (url: string) => {
      const plot = String(url).includes('/api/plot_data')
      if (plot) asked++
      return new Response(JSON.stringify(plot ? { chartType: 'boxplot', measure: 'live.track.speed',
        ...(stale ? { stalePops: { pops: ['T/a'], images: ['A'] } } : {}),
        series: [{ pop: 'T/a', value_name: 'T', uID: '', group: '', q1: 1, median: 2, q3: 3, lower: 0, upper: 4, mean: 2, n: 5, points: [] }] } : {}),
        { headers: { 'Content-Type': 'application/json' } })
    }))
    const host = mountInto({ setup() { provide(routeLocationKey, reactive({ path: '/analysis', query: {}, params: {} }) as never) },
      render: () => h('div', { style: 'width:560px;height:480px;display:flex;flex-direction:column' }, [h(SummaryPanel, {
        index: 0, active: true, spec: trackSpec as unknown as PlotSpec, projectUid: 'p', imageUid: 'A',
        series: [{ valueName: 'T', pop: '/a', popType: 'trackclust' }],
        seriesColor: () => '#888', ui: { chartType: 'boxplot', popType: 'trackclust' }, docked: true })]) })
    await vi.waitFor(() => expect(asked).toBeGreaterThan(0))
    await frames(4)
    return host
  }
  it('warns in the footer and says it under the plot', async () => {
    const host = await mounted(true)
    expect(host.innerHTML).toContain('Clustering re-run since')
    expect(host.textContent).toContain('clusters of T/a picked before a re-run')
  })
  it('says nothing when the picks are current', async () => {
    expect((await mounted(false)).innerHTML).not.toContain('re-run')
  })
})

describe('SummaryPanel populations that share cells', () => {
  const bodies = async (ui: Record<string, unknown>, two = true) => {
    const sent: Record<string, unknown>[] = []
    vi.stubGlobal('fetch', vi.fn(async (url: string, init?: RequestInit) => {
      const plot = String(url).includes('/api/plot_data')
      if (plot) sent.push(JSON.parse(String(init!.body)))
      return new Response(JSON.stringify(plot ? { chartType: 'boxplot', measure: 'live.track.speed', series: [] } : {}), { headers: { 'Content-Type': 'application/json' } })
    }))
    const host = mountInto({ setup() { provide(routeLocationKey, reactive({ path: '/analysis', query: {}, params: {} }) as never) },
      render: () => h('div', { style: 'width:560px;height:480px;display:flex;flex-direction:column' }, [h(SummaryPanel, {
        index: 0, active: true, spec: trackSpec as unknown as PlotSpec, projectUid: 'p', imageUid: 'A',
        series: ['a', 'b'].slice(0, two ? 2 : 1).map(p => ({ valueName: 'T', pop: `/${p}`, popType: 'live' })),
        seriesColor: () => '#888', ui: { chartType: 'boxplot', ...ui }, docked: true })]) })
    await vi.waitFor(() => expect(sent.length).toBeGreaterThan(0))
    await frames(4)
    return { sent, host }
  }
  it('asks to keep a shared cell in each only when the plot says so, and says it under the plot', async () => {
    const whole = await bodies({ wholePops: true })
    expect(whole.sent.every(b => b.wholePops === true)).toBe(true)
    expect(whole.host.textContent).toContain('shared tracks in each population')
    const plain = await bodies({})
    expect(plain.sent.some(b => 'wholePops' in b)).toBe(false)
    expect(plain.host.textContent).not.toContain('shared tracks')
    expect((await bodies({ wholePops: true }, false)).sent.some(b => 'wholePops' in b)).toBe(false)
  })
})
