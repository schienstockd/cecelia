// The "Bout duration" plot in a real panel: what it asks the server for, the line it states under the
// curves, and what it says where the images have nothing to measure.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { h, provide, reactive } from 'vue'
import { routeLocationKey } from 'vue-router'
import SummaryPanel from './SummaryPanel.vue'
import { frames, mountInto, pointerAway } from '../../test/browser/mount'
import spec from '../../../../app/src/plotDefinitions/bout_duration.json'
import type { PlotSpec } from '../../plots/types'

const CONTACT = 'flow.cell.contact#flow./T'
// 6 bouts, 1 2+ 3 3 5+ 6: S(1) = 5/6, S(3) = 5/12, S(6) = 0 (worked out in app/test/suite/track_bouts.jl)
const curve = (unit = '') => ({ unit, time: [1, 3, 6], survival: [5 / 6, 5 / 12, 0], atRisk: [6, 4, 1], events: [1, 2, 1],
                                cutAt: [2, 5], median: 3, followed: 6, n: 6 })
const flat = { unit: '', time: [], survival: [], atRisk: [], events: [], cutAt: [4, 8], median: null, followed: 8, n: 2 }

async function open(o: { obs: string[]; ui?: Record<string, unknown>; props?: Record<string, unknown>; series?: unknown[]; statUnit?: string; reply?: Record<string, unknown> }) {
  const sent: Record<string, unknown>[] = []
  vi.stubGlobal('fetch', vi.fn(async (url: string, init?: RequestInit) => {
    const u = String(url)
    if (u.includes('/api/plot_data')) sent.push(JSON.parse(String(init?.body)))
    const body = u.includes('/api/gating/channels') ? { columns: [], obsColumns: o.obs, cellObsMeasures: o.obs }
      : u.includes('/api/plot_data') ? { chartType: 'survival', measure: CONTACT, measureType: 'numeric', granularity: 'track',
          statUnit: o.statUnit ?? 'individual', series: o.series ?? [
            { pop: 'T/A', value_name: 'T', uID: '', group: '', n: 6, median: 3, followed: 6, nLeftOut: 4, nUnits: 1, boutCurves: [curve()] },
            { pop: 'T/B', value_name: 'T', uID: '', group: '', n: 2, median: null, followed: 8, nLeftOut: 0, nUnits: 1, boutCurves: [flat] }], ...o.reply }
      : {}
    return new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } })
  }))
  const host = mountInto({ setup() { provide(routeLocationKey, reactive({ path: '/analysis', query: {}, params: {} }) as never) },
    render: () => h('div', { style: 'width:620px;height:420px;display:flex;flex-direction:column' },
    [h(SummaryPanel, { index: 0, active: true, spec: spec as unknown as PlotSpec, projectUid: 'p', imageUid: 'u1',
      series: [{ valueName: 'T', pop: '/A', popType: 'live' }, { valueName: 'T', pop: '/B', popType: 'live' }],
      seriesColor: (s: { pop: string }) => (s.pop === 'T/A' ? '#1f77b4' : '#d62728'), ui: reactive(o.ui ?? {}), docked: true, ...o.props } as never)]) })
  for (let i = 0; i < 80 && !host.querySelector('.plot-host svg'); i++) await new Promise(r => setTimeout(r, 25))
  await frames(4)
  return { host, sent }
}

afterEach(() => vi.unstubAllGlobals())

describe('Bout duration panel', () => {
  it('asks for the contact found on the image and states the medians and what was left out', async () => {
    const { host, sent } = await open({ obs: ['flow.cell.min_distance#flow./T', CONTACT, 'track_id'] })
    expect(sent.at(-1)).toMatchObject({ chartType: 'survival', measure: CONTACT, imageUid: 'u1',
      series: [{ valueName: 'T', pop: '/A' }, { valueName: 'T', pop: '/B' }] })
    expect(sent.at(-1)).not.toHaveProperty('statUnit')
    const foot = [...host.querySelectorAll('.sp-n')].map(e => e.textContent).join('')
    expect(foot).toContain('median 3 min (6 bouts, 4 left out: start not seen)')
    expect(foot).toContain('median not reached by 8 min (2 bouts)')
    expect(host.querySelectorAll('.plot-host svg').length).toBeGreaterThan(0)
    // on screen, not only in the page
    const line = [...host.querySelectorAll('.sp-n')].at(-1)!.getBoundingClientRect()
    expect(line.width).toBeGreaterThan(100)
    expect(line.bottom).toBeLessThanOrEqual(host.getBoundingClientRect().bottom + 1)
  })
  it('shows how many bouts are left out without hovering', async () => {
    const { host } = await open({ obs: [CONTACT] })
    await pointerAway()
    const el = host.querySelector('.sp-bout-count')!
    expect(el.textContent).toBe('8 bouts · 4 left out: already running when the track started')
    const box = el.getBoundingClientRect(), body = host.querySelector('.sp-body')!.getBoundingClientRect()
    expect(box.height).toBeGreaterThan(8)
    expect(box.bottom).toBeLessThanOrEqual(body.bottom)
    expect(host.querySelector('.plot-host')!.getBoundingClientRect().bottom).toBeLessThanOrEqual(box.top + 1)
    // what is drawn at that spot is the line itself, not an overlay or a hover-only footer
    expect(document.elementFromPoint(box.left + 20, box.top + box.height / 2)).toBe(el.firstElementChild)
  })
  const lists = (ready: number, rerun = 0) => ({ partnerLists: { ready, rerun, untracked: 0 } })
  const perSelect = (host: HTMLElement) => host.querySelector<HTMLSelectElement>('select[aria-label="One bout is"]')
  it('follows each partner when asked, and shows what it leaves out without hovering', async () => {
    const { host, sent } = await open({ obs: [CONTACT], ui: { boutPer: 'partner' }, reply: { boutPer: 'partner', ...lists(3, 2),
      series: [{ pop: 'T/A', value_name: 'T', uID: '', group: '', n: 6, median: 3, followed: 6, nLeftOut: 4, nUnits: 1, nInRange: 50, nNoTrack: 9, boutCurves: [curve()] }] } })
    expect(sent.at(-1)).toMatchObject({ measure: CONTACT, boutPer: 'partner' })
    expect(perSelect(host)!.value).toBe('partner')
    await pointerAway()
    const lines = [...host.querySelectorAll<HTMLElement>('.sp-bout-count > div')]
    expect(lines.map(l => l.textContent)).toEqual(['6 partner bouts · 4 left out: already running when the track started',
      '18% of targets in range left out: not tracked', '2 images left out: run contacts again'])
    for (const l of lines) {
      const b = l.getBoundingClientRect()
      expect(document.elementFromPoint(b.left + 20, b.top + b.height / 2)).toBe(l)
    }
  })
  it('asks again when the choice changes, and per contact as before', async () => {
    const { host, sent } = await open({ obs: [CONTACT], reply: { boutPer: 'contact', ...lists(1) } })
    expect(sent.at(-1)).not.toHaveProperty('boutPer')
    const s = perSelect(host)!, asked = sent.length
    s.value = 'partner'; s.dispatchEvent(new Event('change'))
    for (let i = 0; i < 80 && sent.length === asked; i++) await new Promise(r => setTimeout(r, 25))
    expect(sent.at(-1)).toMatchObject({ boutPer: 'partner' })
  })
  it('says to run contacts again where the run kept no list', async () => {
    const old = await open({ obs: [CONTACT], reply: { boutPer: 'contact', ...lists(0, 1) } })
    const o = perSelect(old.host)!.querySelectorAll('option')[1]!
    expect([o.disabled, o.textContent!.trim()]).toEqual([true, 'each partner (run contacts again)'])
    const { host } = await open({ obs: [CONTACT], ui: { boutPer: 'partner' }, reply: { boutPer: 'partner', ...lists(0, 1), series: [] } })
    expect(host.querySelector('.sp-msg')!.textContent).toBe('Run contacts again to follow each partner.')
  })
  it('sends the datapoint setting across images', async () => {
    const { sent } = await open({ obs: [CONTACT], ui: { statUnit: 'image' }, statUnit: 'image',
      props: { setUid: 's', imageUids: ['u1', 'u2'], scope: 'summarised' } })
    expect(sent.at(-1)).toMatchObject({ setUid: 's', scope: 'summarised', statUnit: 'image' })
  })
  it('says so when the images have no contact or state, and asks nothing', async () => {
    const { host, sent } = await open({ obs: ['track_id'] })
    expect(sent).toHaveLength(0)
    expect(host.querySelector('.sp-body')!.textContent).toContain('No contacts or HMM states')
  })
})
