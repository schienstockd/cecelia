// The ✦ chip of an agent's scratch layer (docs/todo/SCRATCH_VIEWS_PLAN.md → S3): its close is the only
// way the layer goes, it takes only this image's layer, and the mask slot then holds the ticked mask.
import { afterEach, describe, expect, it } from 'vitest'
import { defineComponent, h } from 'vue'
import { userEvent } from 'vitest/browser'
import VwScratchLayerChip from './VwScratchLayerChip.vue'
import { useViewerStore } from '../../stores/viewer'
import { scratchLayerOf } from '../../utils/viewer/scratchLayers'
import { maskSlotVn } from '../../utils/viewerLabels'
import { frames, mountInto } from '../../test/browser/mount'

const KEY = 'cc.viewer.scratchLayers'
afterEach(() => window.localStorage.removeItem(KEY))

function mount(imageUid: string) {
  let store!: ReturnType<typeof useViewerStore>
  const host = mountInto(defineComponent({
    setup() {
      store = useViewerStore()
      return () => h(VwScratchLayerChip, { imageUid })
    },
  }))
  return { host, store: () => store }
}

describe('the scratch layer chip', () => {
  it('shows the layer marked ✦, and its close removes it, this image only, giving the slot back', async () => {
    const { host, store } = mount('A')
    const layer = { name: 'blobs', session: '20261215-0930-ef56', projectUid: 'P', valueName: 'default' }
    store().setScratchLayer('A', 'labels', layer)
    store().setScratchLayer('B', 'labels', layer)
    await frames()
    expect(host.querySelector('.pi-sparkles')).toBeTruthy()
    expect(host.textContent).toContain('blobs')
    const scratchA = () => scratchLayerOf(store().scratchLayers, 'A', 'labels')?.name ?? ''
    expect(maskSlotVn('', '', scratchA(), 'cells')).toBe('blobs')

    await userEvent.click(host.querySelector<HTMLButtonElement>('button[aria-label="Close blobs"]')!)
    await frames()
    expect(host.querySelector('.pi-sparkles')).toBeNull()
    expect(scratchA()).toBe('')
    expect(maskSlotVn('', '', scratchA(), 'cells')).toBe('cells')            // the ticked mask is back
    expect(scratchLayerOf(store().scratchLayers, 'B', 'labels')?.name).toBe('blobs')
    // and the popup viewer hears it through the bridge: only B is left in storage
    expect(Object.keys(JSON.parse(window.localStorage.getItem(KEY)!))).toEqual(['B'])
  })

  it('is absent for an image with no layer', async () => {
    const { host } = mount('A')
    await frames()
    expect(host.querySelector('.pi-sparkles')).toBeNull()
  })
})
