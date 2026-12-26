// SeriesPicker's "All populations" row in a real browser: one click plots every listed population,
// the next clears them, and another family's picks are left alone. The selection maths is
// `toggleAllSelection` (utils/tableSelection.ts); this pins the wiring — row shown, one `reorder` emitted.
import { describe, expect, it } from 'vitest'
import { h, ref } from 'vue'
import { userEvent } from 'vitest/browser'
import SeriesPicker from './SeriesPicker.vue'
import { frames, mountInto } from '../../test/browser/mount'
import { tkey } from '../../plots/series'

const pop = (path: string) => ({ path, name: path.slice(1), colour: '#888', popType: 'region', uid: '' })
const groups = [{ valueName: 'A', populations: [pop('/r1'), pop('/r2')] },
                { valueName: 'B', populations: [pop('/r1')] }]
const listed = [tkey('region', 'A', '/r1'), tkey('region', 'A', '/r2'), tkey('region', 'B', '/r1')]

function mount(initial: string[], extra: Record<string, unknown> = {}) {
  const sel = ref<string[]>(initial)
  const host = mountInto({ render: () => h(SeriesPicker, { groups, selected: sel.value, scope: 'global', docked: true,
    ...extra, onReorder: (k: string[]) => (sel.value = k) }) })
  return { host, sel }
}

describe('SeriesPicker All row', () => {
  it('plots every listed population, then clears them; other families stay picked', async () => {
    const other = tkey('flow', 'A', '/T')
    const { host, sel } = mount([other])
    await frames()
    const eye = host.querySelector<HTMLElement>('.pick-allrow .pick-eye')!
    await userEvent.click(eye)
    expect(sel.value).toEqual([other, ...listed])
    await userEvent.click(eye)
    expect(sel.value).toEqual([other])
  })

  it('is absent on a one-at-a-time plot', async () => {
    const { host } = mount([], { single: true })
    await frames()
    expect(host.querySelector('.pick-allrow')).toBeNull()
  })
})

// Only the newest clustering run is listed until another is picked, so a population's parent may be hidden.
describe('SeriesPicker indentation', () => {
  it('a child whose parent is hidden is not indented under the row before it', async () => {
    const at = (path: string, run: string, runAt: string) => ({ ...pop(path), name: path.split('/').pop()!, run, runAt })
    const nested = [{ valueName: 'A', populations: [
      at('/old', 'one', '2026-01-01'), at('/new', 'two', '2026-02-01'), at('/new/kept', 'two', '2026-02-01'),
      at('/old/refined', 'two', '2026-02-01')] }]
    const { host } = mount([], { groups: nested })
    await frames()
    const left = Object.fromEntries([...host.querySelectorAll<HTMLElement>('.pick-row:not(.pick-allrow)')]
      .map(r => [r.querySelector('.pick-name')!.textContent, r.querySelector('.pick-swatch')!.getBoundingClientRect().left]))
    expect(Object.keys(left)).toEqual(['new', 'kept', 'refined'])
    expect(left.kept).toBeGreaterThan(left.new)
    expect(left.refined).toBe(left.new)
  })
})

// The panel header's chevron folds the list (the shared CanvasSidePanel, docked or floating) and
// leaves the footer; there is no second Populations bar inside the list.
describe('SeriesPicker population list folds from the header', () => {
  it('the header chevron hides and restores the rows, the footer stays', async () => {
    const { host } = mount([])
    await frames()
    expect([...host.querySelectorAll('.cs-toggle')].some(t => /Populations/.test(t.textContent ?? ''))).toBe(false)
    const fold = host.querySelector<HTMLElement>('.csp-header .csp-fold')!
    expect(fold).toBeTruthy()
    const visibleRows = () => [...host.querySelectorAll<HTMLElement>('.pick-row:not(.pick-allrow)')]
      .filter(r => r.offsetParent !== null).length
    const footerShown = () => host.querySelector<HTMLElement>('.csp-footer')?.offsetParent != null
    expect(visibleRows()).toBe(3)
    fold.click(); await frames()
    expect(visibleRows()).toBe(0)
    expect(footerShown()).toBe(true)
    fold.click(); await frames()
    expect(visibleRows()).toBe(3)
  })
})
