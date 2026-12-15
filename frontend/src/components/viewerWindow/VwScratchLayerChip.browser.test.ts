// The ✦ chip of an agent's scratch layers (docs/todo/SCRATCH_VIEWS_PLAN.md → S3, S4): its close is the
// only way a layer goes, it takes only this image's layer of that kind, and the mask slot then holds the
// ticked mask; an image layer and a labels layer are listed and closed separately.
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

function mount(imageUid: string, channelNames?: string[], imageNotDrawn?: boolean) {
  let store!: ReturnType<typeof useViewerStore>
  const host = mountInto(defineComponent({
    setup() {
      store = useViewerStore()
      return () => h('div', [h(VwScratchLayerChip, { imageUid, channelNames, imageNotDrawn })])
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

    await userEvent.click(host.querySelector<HTMLButtonElement>('button[aria-label="Close blobs (labels)"]')!)
    await frames()
    expect(host.querySelector('.pi-sparkles')).toBeNull()
    expect(scratchA()).toBe('')
    expect(maskSlotVn('', '', scratchA(), 'cells')).toBe('cells')            // the ticked mask is back
    expect(scratchLayerOf(store().scratchLayers, 'B', 'labels')?.name).toBe('blobs')
    // and the popup viewer hears it through the bridge: only B is left in storage
    expect(Object.keys(JSON.parse(window.localStorage.getItem(KEY)!))).toEqual(['B'])
  })

  it('lists an image layer beside a labels layer of the same name; closing one leaves the other (S4)', async () => {
    const { host, store } = mount('A', ['CD4', 'CD8'])
    const layer = { name: 'blobs', session: '20261215-0930-ef56', projectUid: 'P', valueName: 'default' }
    store().setScratchLayer('A', 'labels', layer)
    store().setScratchLayer('A', 'image', { ...layer, channel: 1 })
    await frames()
    expect(host.querySelectorAll('.pi-sparkles').length).toBe(2)
    expect(host.querySelector('[data-kind="image"]')?.textContent).toContain('CD8')   // the channel it replaces
    const of = (k: 'labels' | 'image') => scratchLayerOf(store().scratchLayers, 'A', k)?.name ?? ''

    await userEvent.click(host.querySelector<HTMLButtonElement>('button[aria-label="Close blobs (image)"]')!)
    await frames()
    expect(of('image')).toBe('')                                    // the source channel is back
    expect(of('labels')).toBe('blobs')                              // the labels layer stays shown
    expect(host.querySelectorAll('.pi-sparkles').length).toBe(1)
    expect(host.querySelector('[data-kind="labels"]')).toBeTruthy()

    store().setScratchLayer('A', 'image', { ...layer, channel: 0 })
    await frames()
    await userEvent.click(host.querySelector<HTMLButtonElement>('button[aria-label="Close blobs (labels)"]')!)
    await frames()
    expect(of('labels')).toBe('')
    expect(of('image')).toBe('blobs')
    expect(host.querySelector('[data-kind="image"]')?.textContent).toContain('CD4')
  })

  it('says the image layer is not drawn while the Brick renderer is on; the labels row has no warning', async () => {
    const { host, store } = mount('A', ['CD4', 'CD8'], true)
    const layer = { name: 'blobs', session: '20261215-0930-ef56', projectUid: 'P', valueName: 'default' }
    store().setScratchLayer('A', 'labels', layer)
    store().setScratchLayer('A', 'image', { ...layer, channel: 1 })
    await frames()
    expect(host.querySelector('[data-kind="image"] .pi-exclamation-triangle')).toBeTruthy()
    expect(host.querySelector('[data-kind="labels"] .pi-exclamation-triangle')).toBeNull()
  })

  it('is absent for an image with no layer', async () => {
    const { host } = mount('A')
    await frames()
    expect(host.querySelector('.pi-sparkles')).toBeNull()
  })
})
