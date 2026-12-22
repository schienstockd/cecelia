// The Workbench's Rounds view (docs/todo/WORKBENCH_ROUNDS_PLAN.md → P1, P2): one round per add call, newest
// first, one open at a time (an accordion) and the rest folded to one line of mini thumbnails, the question
// and the outcome; Pin hands the unit to the canvas; two picked stills open Compare. A round that names a
// Blackboard entry sits in its thread, under its section.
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
  const titles = (host: HTMLElement) => [...host.querySelectorAll('.wbr-card .wbr-title')].map(e => e.textContent?.trim())
  const toggle = (host: HTMLElement, text: RegExp) => [...host.querySelectorAll<HTMLElement>('.wbr-round')]
    .find(r => text.test(r.querySelector('.cs-bar')?.textContent ?? ''))!.querySelector<HTMLElement>('.cs-toggle')!

  it('opens the newest round only; the others fold to mini thumbnails and their titles', async () => {
    const { host } = page()
    await frames(2)
    expect(titles(host)).toEqual(['Snug 0.35'])
    const folded = [...host.querySelectorAll('.wbr-round')].slice(1)
    expect(folded.map(r => r.querySelector('.wbr-sum')?.textContent?.trim())).toEqual(['Trim compare · c.png', 'Foreground 0.05'])
    expect(folded.map(r => [...r.querySelectorAll('img.wbr-mini')].map(i => decodeURIComponent(i.getAttribute('src')!).match(/s\/(\w)\.png/)?.[1])))
      .toEqual([['b', 'c'], ['a']])
  })

  it('opening a folded round folds the open one, and the pick is kept in shared', async () => {
    const { host, shared } = page()
    await frames(2)
    toggle(host, /Foreground/).click(); await frames(2)
    expect(titles(host)).toEqual(['Foreground 0.05'])
    expect(shared.roundsOpen).toEqual({ key: '2026-12-17T23:14:00Z', newest: '2026-12-19T04:53:00Z' })
  })

  it('pins a unit, and opens Compare once two stills from different rounds are picked', async () => {
    const { host, pins } = page()
    await frames(2)
    host.querySelector<HTMLElement>('.wbr-card .pi-thumbtack')!.parentElement!.click()
    expect(pins).toEqual(['u4'])
    host.querySelector<HTMLInputElement>('.wbr-card input[type=checkbox]')!.click(); await frames(1)
    const btn = () => [...host.querySelectorAll<HTMLButtonElement>('.wbr-bar button')].find(b => b.textContent?.includes('Compare'))!
    expect(btn().disabled).toBe(true)
    toggle(host, /Foreground/).click(); await frames(2)
    host.querySelector<HTMLInputElement>('.wbr-card input[type=checkbox]')!.click(); await frames(1)
    expect(btn().disabled).toBe(false)
    btn().click(); await frames(2)
    expect(document.querySelectorAll('.zi-img').length).toBeGreaterThanOrEqual(2)
    // the title is one line; the figure gets the rest of the cell
    const cell = document.querySelector<HTMLElement>('.wbr-cmp-cell')!, title = cell.querySelector<HTMLElement>('.wbr-title')!
    expect(title.getBoundingClientRect().height).toBeLessThan(40)
    expect(cell.lastElementChild!.getBoundingClientRect().height).toBeGreaterThan(cell.getBoundingClientRect().height * 0.8)
  })

  it('hides a round as layout in shared, and the next newest opens', async () => {
    const { host, shared } = page()
    await frames(2)
    host.querySelector<HTMLElement>('[class*=cs-actions] .pi-eye-slash')!.parentElement!.click()
    await frames(2)
    expect(shared.roundsHidden).toEqual(['2026-12-19T04:53:00Z'])
    expect(titles(host)).toEqual(['Trim compare', 'c.png'])
    expect(host.textContent).toMatch(/Show 1 hidden/)
  })

  it('grows an open round to its figures, so a wheel over them scrolls the view, not the round under its own bar', async () => {
    const many = Array.from({ length: 5 }, (_, i) => unit(`m${i}`, '2026-12-20T01:00:00Z', `s/m${i}.png`, `Fig ${i}`))
    const { host } = page(many)
    await frames(2)
    const body = host.querySelector<HTMLElement>('.wbr-round .cs-body')!
    expect(host.querySelectorAll('.wbr-card').length).toBe(5)              // two rows of cards, ~700 px
    expect(body.scrollHeight - body.clientHeight).toBeLessThanOrEqual(1)
  })
})

// The Blackboard's two reads, answered here with the route's own reply shape; anything else reaches the
// setup's guard and fails the test.
const ENTRY = { entryId: 'E1', title: 'Foreground threshold', status: 'open', updatedAt: '2026-12-19T05:00:00Z',
  content: 'Which threshold?\n\n### s01 · 0.05 vs 0.40\n- too loose\n\n### s02 · snug 0.35\n- holds\n',
  sectionOutcomes: { s02: { verdict: 'good', note: '', at: '2026-12-19T05:01:00Z', by: { profile: 'default', via: 'claude' } },
                     s01: { verdict: 'bad', note: 'too loose', at: '2026-12-19T05:02:00Z', by: { profile: 'default', via: 'app' } } } }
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
  it('puts each round under the section it answers, newest section first and open, and the rest under Loose', async () => {
    serveBlackboard()
    const { host } = page(threaded)
    await frames(6)
    expect(host.querySelector('.wbr-thread')?.textContent).toMatch(/Foreground threshold/)
    expect(host.querySelector('.wbr-thread .cs-bar')?.textContent).toMatch(/2 rounds/)
    const secs = [...host.querySelectorAll('.wbr-thread .wbr-round')]
    expect(secs.length).toBe(2)
    // open: the question, its figures, then the verdict; the Claude mark is a proposal
    expect(secs[0]!.querySelector('.cs-body .wbr-md')?.textContent?.trim()).toBe('s02 · snug 0.35')
    expect(secs[0]!.querySelector('.wbr-card')?.textContent).toMatch(/Snug 0\.35/)
    expect(secs[0]!.querySelector('.cs-bar')?.textContent).toMatch(/✦ good/)
    // folded: one line of the question and the user's own mark
    expect(secs[1]!.querySelector('.wbr-card')).toBeNull()
    expect(secs[1]!.querySelector('.wbr-sum')?.textContent?.trim()).toBe('0.05 vs 0.40')
    expect(secs[1]!.querySelector('.cs-bar .cc-label-chip-red')?.textContent?.trim()).toBe('bad')
    expect(host.querySelector('.wbr-loose')?.textContent).toMatch(/Loose/)
    const loose = [...host.querySelectorAll('.wbr-round')].filter(r => !r.closest('.wbr-thread'))
    expect(loose.map(r => r.textContent)).toEqual([expect.stringMatching(/Trim compare/)])
  })
  it('grows an open thread to its rounds too, so the thread is no scroll box of its own', async () => {
    serveBlackboard()
    const many = Array.from({ length: 5 }, (_, i) =>
      ({ ...unit(`m${i}`, '2026-12-20T01:00:00Z', `s/m${i}.png`, `Fig ${i}`), entry: 'E1', section: 's02' }))
    const { host } = page(many)
    await frames(6)
    const body = host.querySelector<HTMLElement>('.wbr-thread > .cs-body')!
    expect(host.querySelectorAll('.wbr-thread .wbr-card').length).toBe(5)  // two rows of cards, ~700 px
    expect(body.scrollHeight - body.clientHeight).toBeLessThanOrEqual(1)
  })
  it('keeps a half-typed verdict when its section folds and opens again', async () => {
    serveBlackboard()
    const { host } = page(threaded)
    await frames(6)
    const secs = () => [...host.querySelectorAll<HTMLElement>('.wbr-thread .wbr-round')]
    secs()[0]!.querySelector<HTMLElement>('.sv-bad')!.click()
    await frames(2)
    const note = secs()[0]!.querySelector<HTMLInputElement>('.sv-note-input')!
    note.value = 'too snug'
    note.dispatchEvent(new Event('input'))
    secs()[1]!.querySelector<HTMLElement>('.cs-toggle')!.click()       // opens s01, folds s02
    await frames(2)
    expect(secs()[0]!.querySelector('.wbr-card')).toBeNull()
    secs()[0]!.querySelector<HTMLElement>('.cs-toggle')!.click()
    await frames(2)
    expect(secs()[0]!.querySelector<HTMLInputElement>('.sv-note-input')?.value).toBe('too snug')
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
      { ...UNITS[2]!, at: UNITS[3]!.at, ref: 'scratch', kept: { reason: 'redrawn since it was added' } },
    ]
    const { host } = page(kept)
    await frames(6)
    const cards = [...host.querySelectorAll('.wbr-card')]
    expect(cards[0]!.textContent).toMatch(/Kept/)
    expect(cards[0]!.querySelector('img')?.getAttribute('src')).toBe(FRAME)      // the capture, not the scratch URL
    expect(asked.some(u => u.includes('captureId=cap-20261222T120000-abcdef'))).toBe(true)
    expect(cards[1]!.textContent).toMatch(/Not kept/)
  })
  it('shows the kept mini of a folded round from its capture too', async () => {
    g = window.fetch
    const guard = g
    window.fetch = ((input: RequestInfo | URL, init?: RequestInit) => String(input).includes('/api/viewer/capture?')
      ? Promise.resolve(new Response(JSON.stringify({ capture: {}, frame: FRAME }), { status: 200 }))
      : guard(input, init)) as typeof fetch
    const { host } = page([UNITS[3]!, { ...UNITS[0]!, kept: { captureId: 'cap-20261222T120000-fedcba' } }])
    await frames(6)
    const folded = [...host.querySelectorAll('.wbr-round')].find(r => !r.querySelector('.wbr-card'))!
    expect(folded.querySelector('.wbr-mini')?.getAttribute('src')).toBe(FRAME)
  })
})
