// On a cluster page the population tree is mirrored to the run's other images and its counts are pooled
// over them, so the manager's header says how many images it counts ("3 images"). A single image's
// manager (the Gate page: no mirrors) shows no note.
import { describe, expect, it } from 'vitest'
import { defineComponent, h } from 'vue'
import PopulationManager from './PopulationManager.vue'
import { provideGatingStore, type GatingStore, type PopNode } from '../../stores/gating'
import { frames, mountInto } from '../../test/browser/mount'

const pop = (name: string): PopNode =>
  ({ name, colour: '#e04040', show: true, uid: name, children: [],
     filter: { measure: 'clusters.default', fun: 'in', values: [1] } } as never)

function mount(mirrors: string[]) {
  let g!: GatingStore
  const host = mountInto(defineComponent({
    setup() {
      g = provideGatingStore('clust' as never)
      g.tree = { value_name: 'default', pop_type: 'clust', populations: [pop('T')] }
      g.mirrorUids = mirrors
      return () => h(PopulationManager, { selected: '', highlighted: [], scope: 'global', lineWidth: 1,
        gateLabels: true, axisFromZero: true, docked: true, popType: 'clust', suffix: 'default', clusterIds: [1, 2] })
    },
  }))
  return { host, g: () => g }
}

const headerText = (host: HTMLElement) => host.querySelector('.csp-header')?.textContent ?? ''

describe('PopulationManager pooled-count note', () => {
  it('names how many images a mirrored tree counts over', async () => {
    const { host } = mount(['B', 'C'])
    await frames()
    expect(headerText(host)).toContain('3 images')
  })
  it('a single image shows no note', async () => {
    const { host } = mount([])
    await frames()
    expect(headerText(host)).not.toMatch(/images/)
  })
})
