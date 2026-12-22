// The Workbench's Rounds view (docs/todo/WORKBENCH_ROUNDS_PLAN.md → P1, P2): one round per add call, newest
// first, the newest two open and older ones folded to one line; Pin hands the unit to the canvas; two
// picked stills open Compare. A round that names a Blackboard entry sits in its thread, under its section.
import { afterEach, describe, expect, it } from 'vitest'
import { computed, defineComponent, h, provide, reactive } from 'vue'
import WorkbenchRounds from './WorkbenchRounds.vue'
import { KEPT_CAPTURES_KEY, keptCaptures, type WorkbenchUnit } from '../../utils/workbenchUnits'
import { frames, mountInto } from '../../test/browser/mount'

const unit = (id: string, at: string, file: string, title?: string): WorkbenchUnit =>
  ({ id, kind: 'interactive', ref: 'scratch', at, state: { file, ...(title ? { title } : {}) } })
const UNITS = [
  unit('u1', '2026-12-17T23:14:00Z', 's/a.png', 'Foreground 0.05'),
  unit('u2', '2026-12-18T04:32:00Z', 's/b.png', 'Trim compare'),
  unit('u3', '2026-12-18T04:32:00Z', 's/c.png'),
  unit('u4', '2026-12-19T04:53:00Z', 's/d.png', 'Snug 0.35'),
]

function page(units: WorkbenchUnit[] = UNITS) {
  const pins: string[] = []
  const shared = reactive<Record<string, unknown>>({})
  const Host = defineComponent({
    setup() {
      provide(KEPT_CAPTURES_KEY, computed(() => keptCaptures(units)))     // as SummaryCanvas does
      return () => h('div', { style: 'width:1200px;height:900px;display:flex;flex-direction:column' }, [
        h(WorkbenchRounds, { units, projectUid: 'P', shared, pinned: new Set<string>(),
          onPatch: (p: Record<string, unknown>) => Object.assign(shared, p), onPin: (u: WorkbenchUnit) => pins.push(u.id) })])
    },
  })
  return { host: mountInto(Host), pins, shared }
}

describe('Workbench rounds', () => {
  it('lists rounds newest first, the newest two open and the third folded to its titles', async () => {
    const { host } = page()
    await frames(2)
    expect(host.querySelectorAll('.wbr-card').length).toBe(3)           // 1 + 2 open, the oldest folded
    expect(host.textContent).toMatch(/Foreground 0\.05/)                 // the folded one shows its titles
    const order = [...host.querySelectorAll('.wbr-card .wbr-title')].map(e => e.textContent?.trim())
    expect(order).toEqual(['Snug 0.35', 'Trim compare', 'c.png'])
  })

  it('pins a unit, and opens Compare only once two stills are picked', async () => {
    const { host, pins } = page()
    await frames(2)
    host.querySelector<HTMLElement>('.wbr-card .pi-thumbtack')!.parentElement!.click()
    expect(pins).toEqual(['u4'])
    const boxes = [...host.querySelectorAll<HTMLInputElement>('.wbr-card input[type=checkbox]')]
    boxes[0]!.click(); await frames(1)
    const btn = () => [...host.querySelectorAll<HTMLButtonElement>('.wbr-bar button')].find(b => b.textContent?.includes('Compare'))!
    expect(btn().disabled).toBe(true)
    boxes[1]!.click(); await frames(1)
    expect(btn().disabled).toBe(false)
    btn().click(); await frames(2)
    expect(document.querySelectorAll('.zi-img').length).toBeGreaterThanOrEqual(2)
    // the title is one line; the figure gets the rest of the cell
    const cell = document.querySelector<HTMLElement>('.wbr-cmp-cell')!, title = cell.querySelector<HTMLElement>('.wbr-title')!
    expect(title.getBoundingClientRect().height).toBeLessThan(40)
    expect(cell.lastElementChild!.getBoundingClientRect().height).toBeGreaterThan(cell.getBoundingClientRect().height * 0.8)
  })

  it('folds an open round and hides one, both as layout in shared', async () => {
    const { host, shared } = page()
    await frames(2)
    host.querySelector<HTMLElement>('[class*=cs-actions] .pi-eye-slash')!.parentElement!.click()
    await frames(2)
    expect(shared.roundsHidden).toEqual(['2026-12-19T04:53:00Z'])
    expect([...host.querySelectorAll('.wbr-card .wbr-title')].map(e => e.textContent?.trim())).toEqual(['Trim compare', 'c.png'])   // the oldest stays folded
    expect(host.textContent).toMatch(/Show 1 hidden/)
  })
})

// The Blackboard's two reads, answered here with the route's own reply shape; anything else reaches the
// setup's guard and fails the test.
const ENTRY = { entryId: 'E1', title: 'Foreground threshold', status: 'open', updatedAt: '2026-12-19T05:00:00Z',
  content: 'Which threshold?\n\n### s01 · 0.05 vs 0.40\n- too loose\n\n### s02 · snug 0.35\n- holds\n',
  sectionOutcomes: { s02: { verdict: 'good', note: '', at: '2026-12-19T05:01:00Z', by: { profile: 'default', via: 'claude' } } } }
let guard: typeof fetch | null = null
function serveBlackboard() {
  guard = window.fetch
  const g = guard
  window.fetch = ((input: RequestInfo | URL, init?: RequestInit) => {
    const u = String(input)
    if (u.includes('/api/blackboard/entry')) return Promise.resolve(new Response(JSON.stringify({ entry: ENTRY }), { status: 200 }))
    if (u.includes('/api/blackboard?')) return Promise.resolve(new Response(JSON.stringify({ entries: [ENTRY] }), { status: 200 }))
    return g(input, init)
  }) as typeof fetch
}
afterEach(() => { if (guard) { window.fetch = guard; guard = null } })

describe('Workbench threads', () => {
  const threaded = [
    { ...UNITS[0]!, entry: 'E1', section: 's01' },
    { ...UNITS[3]!, entry: 'E1', section: 's02' },
    UNITS[1]!, UNITS[2]!,
  ]
  it('puts each round under the section it answers, newest section first, and the rest under Loose', async () => {
    serveBlackboard()
    const { host } = page(threaded)
    await frames(6)
    expect(host.querySelector('.wbr-thread')?.textContent).toMatch(/Foreground threshold/)
    const secs = [...host.querySelectorAll('.wbr-thread .wbr-sec')]
    expect(secs.map(s => s.querySelector('.wbr-md')?.textContent?.trim())).toEqual(['s02 · snug 0.35', 's01 · 0.05 vs 0.40'])
    expect(secs[0]!.textContent).toMatch(/Snug 0\.35/)
    expect(secs[1]!.textContent).toMatch(/Foreground 0\.05/)
    expect(host.querySelector('.wbr-loose')?.textContent).toMatch(/Loose/)
    const loose = [...host.querySelectorAll('.wbr-round')].filter(r => !r.closest('.wbr-thread'))
    expect(loose.map(r => r.textContent)).toEqual([expect.stringMatching(/Trim compare/)])
    expect(secs[0]!.textContent).toMatch(/Proposed|Claude/)                    // a Claude mark shows as a proposal
  })
})

// A resolved thread's figures: the kept one shows its capture (the scratch file may be swept), the one
// that could not be kept says so.
describe('Workbench kept figures', () => {
  const FRAME = 'data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8DwHwAFBQIAX8jx0gAAAABJRU5ErkJggg=='
  let g: typeof fetch | null = null
  afterEach(() => { if (g) { window.fetch = g; g = null } })
  it('shows a kept unit from its capture, and marks the one that was not kept', async () => {
    g = window.fetch
    const guard = g
    const asked: string[] = []
    window.fetch = ((input: RequestInfo | URL, init?: RequestInit) => {
      const u = String(input)
      if (u.includes('/api/viewer/capture?')) {
        asked.push(u)
        return Promise.resolve(new Response(JSON.stringify({ capture: {}, frame: FRAME }), { status: 200 }))
      }
      return guard(input, init)
    }) as typeof fetch
    const kept: WorkbenchUnit[] = [
      { ...UNITS[3]!, ref: 'scratch', kept: { captureId: 'cap-20261222T120000-abcdef' } },
      { ...UNITS[2]!, ref: 'scratch', kept: { reason: 'redrawn since it was added' } },
    ]
    const { host } = page(kept)
    await frames(6)
    const cards = [...host.querySelectorAll('.wbr-card')]
    expect(cards[0]!.textContent).toMatch(/Kept/)
    expect(cards[0]!.querySelector('img')?.getAttribute('src')).toBe(FRAME)      // the capture, not the scratch URL
    expect(asked.some(u => u.includes('captureId=cap-20261222T120000-abcdef'))).toBe(true)
    expect(cards[1]!.textContent).toMatch(/Not kept/)
  })
})
