// "Around a contact" in a real panel: what it asks the server for, the counts it states under the chart
// without hovering, and what it says when nothing can be shown.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { h, provide, reactive } from 'vue'
import { routeLocationKey } from 'vue-router'
import SummaryPanel from './SummaryPanel.vue'
import { frames, mountInto, pointerAway } from '../../test/browser/mount'
import spec from '../../../../app/src/plotDefinitions/contact_events.json'
import type { PlotSpec } from '../../plots/types'

const CONTACT = 'live.cell.contact#live./T', OTHER = 'live.cell.contact#live./D'
const count = { pop: 'B/_tracked', value_name: 'B', uID: '', phase: 'before', n: 3, nTracks: 3, nImages: 2,
                leftOut: { startUnseen: 84, otherBout: 15 }, value: 7, reference: 5, speed: 7 }
const box = (group: string) => ({ pop: 'B/_tracked', value_name: 'B', uID: '', group, n: 3, mean: 7, median: 7, q1: 6, q3: 8, lower: 5, upper: 9, points: [5, 7, 9] })

async function open(o: { obs?: string[]; ui?: Record<string, unknown>; props?: Record<string, unknown>; reply?: Record<string, unknown> } = {}) {
  const sent: Record<string, unknown>[] = []
  const obs = o.obs ?? [CONTACT, 'track_id']
  vi.stubGlobal('fetch', vi.fn(async (url: string, init?: RequestInit) => {
    const u = String(url), plot = u.includes('/api/plot_data')
    const body = plot ? JSON.parse(String(init?.body)) as Record<string, unknown> : null
    if (body) sent.push(body)
    const ev = body?.contactEvents as Record<string, unknown> | undefined
    const reply = u.includes('/api/gating/channels') ? { columns: ['area', 'mean_intensity_0'], channels: ['mean_intensity_0'], channelNames: ['CD4'], obsColumns: obs, cellObsMeasures: obs }
      : plot ? { chartType: 'boxplot', measure: body!.measure, measureType: 'numeric', granularity: 'track', groupBy: ev?.view === 'phases' ? 'phase' : '',
          statUnit: 'individual', series: ev?.view === 'phases' ? ['before', 'during', 'after'].map(box) : [box('')], eventFlag: ev?.flag,
          eventView: ev?.view, eventReadout: ev?.readout, spans: [2, 2], eventCounts: [count], ...o.reply }
      : {}
    return new Response(JSON.stringify(reply), { headers: { 'Content-Type': 'application/json' } })
  }))
  const host = mountInto({ setup() { provide(routeLocationKey, reactive({ path: '/analysis', query: {}, params: {} }) as never) },
    render: () => h('div', { style: 'width:620px;height:420px;display:flex;flex-direction:column' },
    [h(SummaryPanel, { index: 0, active: true, spec: spec as unknown as PlotSpec, projectUid: 'p', imageUid: 'u1',
      series: [{ valueName: 'B', pop: '/_tracked', popType: 'live' }],
      seriesColor: () => '#1f77b4', ui: reactive(o.ui ?? {}), docked: true, ...o.props } as never)]) })
  const settled = () => host.querySelector('.plot-host svg') || /contact/i.test(host.querySelector('.sp-msg')?.textContent ?? '')
  for (let i = 0; i < 80 && !settled(); i++) await new Promise(r => setTimeout(r, 25))
  await frames(4)
  return { host, sent }
}

afterEach(() => vi.unstubAllGlobals())

describe('Around a contact panel', () => {
  it('asks for the contact on the image, two minutes before it', async () => {
    const { host, sent } = await open()
    expect(sent.at(-1)).toMatchObject({ chartType: 'boxplot', measure: 'speed', imageUid: 'u1', series: [{ valueName: 'B', pop: '/_tracked' }],
      contactEvents: { flag: CONTACT, view: 'before', readout: 'value', around: 2 } })
    expect(sent.at(-1)).not.toHaveProperty('groupBy')
    expect(host.textContent).toContain('Speed before contact (µm/min)')
  })
  it('shows how many contacts are left out, and why, without hovering', async () => {
    const { host } = await open()
    await pointerAway()
    const el = host.querySelector('.sp-bout-count')!
    expect([...el.children].map(c => c.textContent)).toEqual(['3 contacts, 3 tracks, 2 images', '99 left out: 84 start not seen, 15 another contact nearby'])
    const line = el.lastElementChild!.getBoundingClientRect(), body = host.querySelector('.sp-body')!.getBoundingClientRect()
    expect(line.height).toBeGreaterThan(8)
    expect(line.bottom).toBeLessThanOrEqual(body.bottom)
    // what is drawn at that spot is the line itself, not an overlay or a hover-only footer
    expect(document.elementFromPoint(line.left + 20, line.top + line.height / 2)).toBe(el.lastElementChild)
  })
  it('says in its title that all phases means complete contacts only', async () => {
    const { host, sent } = await open({ ui: { eventView: 'phases' } })
    expect(sent.at(-1)).toMatchObject({ contactEvents: { view: 'phases' } })
    expect(host.textContent).toContain('Around a contact: complete contacts only')
  })
  it('does not ask for straightness during a contact', async () => {
    const { host, sent } = await open({ ui: { eventView: 'during', measure: 'straightness' } })
    expect(sent.at(-1)).toMatchObject({ measure: 'straightness', contactEvents: { view: 'before' } })
    const phase = host.querySelector<HTMLSelectElement>('select[aria-label="Phase"]')!
    expect([...phase.options].map(x => x.value)).toEqual(['before', 'after', 'phases'])
  })
  it('makes each dot an image across images, also where the canvas asks for each track', async () => {
    const { sent } = await open({ props: { setUid: 's', imageUids: ['u1', 'u2'], scope: 'summarised', canvasStatUnit: 'individual' } })
    expect(sent.at(-1)).toMatchObject({ setUid: 's', statUnit: 'image', imageAgg: 'mean' })
  })
  it('asks again for another contact, readout or length', async () => {
    const ui = reactive<Record<string, unknown>>({})
    const { sent } = await open({ obs: [CONTACT, OTHER], ui })
    expect(sent.at(-1)).toMatchObject({ contactEvents: { flag: OTHER } })   // alphabetical
    Object.assign(ui, { eventFlag: CONTACT, eventReadout: 'difference', aroundMinutes: 1 })
    await new Promise(r => setTimeout(r, 300))
    expect(sent.at(-1)).toMatchObject({ contactEvents: { flag: CONTACT, readout: 'difference', around: 1 } })
  })
  it('says why no contact can be shown', async () => {
    const { host } = await open({ reply: { series: [], eventCounts: [{ ...count, n: 0, nTracks: 0, nImages: 0 }] } })
    expect(host.querySelector('.sp-msg')!.textContent).toContain('None of 99 contacts can be shown: 84 start not seen, 15 another contact nearby.')
  })
  it('asks nothing when the images have no contact', async () => {
    const { host, sent } = await open({ obs: ['track_id'] })
    expect(sent).toHaveLength(0)
    expect(host.querySelector('.sp-msg')!.textContent).toContain('Run Cell contacts first')
  })
})
