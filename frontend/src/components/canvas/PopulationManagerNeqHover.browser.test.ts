// A `neq`/`gt` cluster population over the run's ids (judge fanout-250bf978): hovering its row lights the
// clusters it SELECTS in the strip — the same ids the cluster map paints for it (useClusterContext
// shownPopsFor) — and its row counts them. It still OWNS none: no chip takes its colour.
import { describe, expect, it } from 'vitest'
import { defineComponent, h } from 'vue'
import { userEvent } from 'vitest/browser'
import PopulationManager from './PopulationManager.vue'
import { provideGatingStore, type PopNode } from '../../stores/gating'
import { frames, mountInto } from '../../test/browser/mount'

const pop = (name: string, fun: string, values: unknown): PopNode =>
  ({ name, colour: '#e04040', show: true, uid: name, children: [],
     filter: { measure: 'clusters.default', fun, values } } as never)

function mount() {
  return mountInto(defineComponent({
    setup() {
      const g = provideGatingStore('clust' as never)
      g.tree = { value_name: 'default', pop_type: 'clust', populations: [pop('notThree', 'neq', 3)] }
      return () => h(PopulationManager, { selected: '', highlighted: [], scope: 'global', lineWidth: 1,
        gateLabels: true, axisFromZero: true, docked: true, popType: 'clust', suffix: 'default', clusterIds: [1, 2, 3] })
    },
  }))
}

describe('PopulationManager neq cluster pop', () => {
  it('hover lights the clusters it selects and the row counts them; no chip is owned', async () => {
    const host = mount(); await frames()
    const row = [...host.querySelectorAll<HTMLElement>('.pm-row:not(.pm-allrow)')]
      .find(r => r.querySelector('.pm-name')?.textContent === 'notThree')!
    expect(row.querySelector('.pm-ncl')?.textContent?.trim()).toBe('2 cl')
    await userEvent.hover(row); await frames()
    const chips = [...host.querySelectorAll<HTMLElement>('.pm-chip')]
    const lit = chips.filter(c => c.classList.contains('lit')).map(c => c.textContent?.trim())
    expect(lit).toEqual(['1', '2'])
    expect(chips.filter(c => c.classList.contains('on'))).toHaveLength(0)
  })
})
