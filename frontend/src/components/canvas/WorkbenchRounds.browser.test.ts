// The Workbench's Rounds view (docs/todo/WORKBENCH_ROUNDS_PLAN.md → P1): one round per add call, newest
// first, the newest two open and older ones folded to one line; Pin hands the unit to the canvas; two
// picked stills open Compare.
import { describe, expect, it } from 'vitest'
import { defineComponent, h, reactive } from 'vue'
import WorkbenchRounds from './WorkbenchRounds.vue'
import type { WorkbenchUnit } from '../../utils/workbenchUnits'
import { frames, mountInto } from '../../test/browser/mount'

const unit = (id: string, at: string, file: string, title?: string): WorkbenchUnit =>
  ({ id, kind: 'interactive', ref: 'scratch', at, state: { file, ...(title ? { title } : {}) } })
const UNITS = [
  unit('u1', '2026-12-17T23:14:00Z', 's/a.png', 'Foreground 0.05'),
  unit('u2', '2026-12-18T04:32:00Z', 's/b.png', 'Trim compare'),
  unit('u3', '2026-12-18T04:32:00Z', 's/c.png'),
  unit('u4', '2026-12-19T04:53:00Z', 's/d.png', 'Snug 0.35'),
]

function page() {
  const pins: string[] = []
  const shared = reactive<Record<string, unknown>>({})
  const Host = defineComponent({
    setup() {
      return () => h('div', { style: 'width:1200px;height:900px;display:flex;flex-direction:column' }, [
        h(WorkbenchRounds, { units: UNITS, projectUid: 'P', shared, pinned: new Set<string>(),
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
