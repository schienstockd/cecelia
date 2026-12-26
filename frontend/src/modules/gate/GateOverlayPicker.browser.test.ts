// The gating plot's Overlay "+" in a real browser: it lists the chosen image's segmentations (the base's
// one first picked) and their populations, a pick reports the layer's image + segmentation + pop type +
// population, and a layer from another image is marked as such (decision 10).
// docs/POPULATION.md → Overlays on a gating plot.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { defineComponent, h, ref } from 'vue'
import GateOverlayPicker from './GateOverlayPicker.vue'
import { useProjectStore, type CciaSet } from '../../stores/project'
import { frames, mountInto } from '../../test/browser/mount'

const pop = (path: string) => ({ path, name: path.split('/').pop(), colour: '#e41a1c', popType: 'flow', uid: path,
                                 run: '', runAt: '', granularity: 'cell', category: 'gate' })
// what /api/plots/populations answers, per image
const LISTING: Record<string, unknown> = {
  imgA: [{ valueName: 'B', populations: [pop('/cells')] },
         { valueName: 'T', populations: [pop('/cells'), pop('/cells/big')] }],
  imgB: [{ valueName: 'B', populations: [pop('/cells')] }],
  imgC: [{ valueName: 'B', populations: [pop('/cells')] }],
}
const IMAGES = [{ uid: 'imgA', name: 'movie A', attr: { genotype: 'MERTK' } },
                { uid: 'imgB', name: 'movie B', attr: { genotype: 'WT' } },
                { uid: 'imgC', name: 'movie C', attr: { genotype: 'MERTK' } }]
const listed: URLSearchParams[] = []
function stubApi() {
  listed.length = 0
  vi.stubGlobal('fetch', vi.fn(async (url: string) => {
    const q = new URL(String(url), 'http://x').searchParams
    listed.push(q)
    const uid = q.get('imageUid') ?? q.get('imageUids')?.split(',')[0] ?? ''
    return new Response(JSON.stringify(LISTING[uid] ?? []), { headers: { 'Content-Type': 'application/json' } })
  }))
}
afterEach(() => vi.unstubAllGlobals())

async function until(ok: () => boolean) {
  for (let i = 0; i < 80 && !ok(); i++) await new Promise(r => setTimeout(r, 25))
  await frames()
}
function mount() {
  const added: unknown[] = []
  const open = ref(false), anchor = ref<HTMLElement | null>(null)
  mountInto(defineComponent({
    setup() {
      useProjectStore().sets = [{ uid: 'set1', name: 'set', images: IMAGES }] as unknown as CciaSet[]
      return () => h('div', [
        h('button', { ref: anchor, onClick: () => { open.value = true } }, '+'),
        h(GateOverlayPicker, {
          modelValue: open.value, 'onUpdate:modelValue': (v: boolean) => { open.value = v }, anchor: anchor.value,
          projectUid: 'p', tracks: false, setUid: 'set1',
          base: { imageUid: 'imgA', valueName: 'B', popType: 'flow', pop: '/cells' },
          images: IMAGES,
          onAdd: (o: unknown) => added.push(o),
        })])
    },
  }))
  return { added, open: async () => { open.value = true; await frames() } }
}
const segSelect = () => document.querySelector<HTMLSelectElement>('select[aria-label="Segmentation"]')!
const trigger = (label: string) => document.querySelector<HTMLButtonElement>(`button[aria-label="${label}"]`)!
async function pickOption(label: string, text: string) {
  trigger(label).click(); await frames()
  const o = [...document.querySelectorAll<HTMLElement>('.ss-item')].find(b => b.textContent?.trim() === text)!
  o.dispatchEvent(new MouseEvent('mousedown', { bubbles: true })); await frames()
}

describe('GateOverlayPicker', () => {
  it('a population of another segmentation of this image → the layer names that segmentation', async () => {
    stubApi()
    const p = mount(); await p.open()
    await until(() => segSelect()?.options.length === 2)
    expect([...segSelect().options].map(o => o.value)).toEqual(['B', 'T'])
    expect(segSelect().value).toBe('B')                         // the base's segmentation first
    expect(document.body.textContent).not.toContain('different image')
    segSelect().value = 'T'; segSelect().dispatchEvent(new Event('change')); await frames()
    await pickOption('Population to overlay', 'big')
    expect(p.added).toEqual([{ imageUid: 'imgA', valueName: 'T', popType: 'flow', pop: '/cells/big' }])
  })

  it('lists the populations as a tree: a child is indented under its parent, not a flat list', async () => {
    stubApi()
    const p = mount(); await p.open()
    await until(() => segSelect()?.options.length === 2)
    segSelect().value = 'T'; segSelect().dispatchEvent(new Event('change')); await frames()
    trigger('Population to overlay').click(); await frames()
    const pad = (text: string) => parseFloat(getComputedStyle(
      [...document.querySelectorAll<HTMLElement>('.ss-item')].find(b => b.textContent?.trim() === text)!).paddingLeft)
    expect(pad('big')).toBeGreaterThan(pad('cells'))
    expect(pad('cells')).toBe(pad('All cells'))
  })

  it('another image is marked "different image" and lists its own segmentations', async () => {
    stubApi()
    const p = mount(); await p.open()
    await until(() => segSelect()?.options.length === 2)
    await pickOption('Image to take the population from', 'movie B')
    await until(() => segSelect()?.options.length === 1)
    expect(document.body.textContent).toContain('different image')
    await pickOption('Population to overlay', 'All cells')
    expect(p.added).toEqual([{ imageUid: 'imgB', valueName: 'B', popType: 'flow', pop: 'root' }])
  })

  it('"all images where" pools the group: its images listed together, equal cells by default', async () => {
    stubApi()
    const p = mount(); await p.open()
    await until(() => segSelect()?.options.length === 2)
    await pickOption('Image to take the population from', 'genotype = MERTK')
    await until(() => listed.some(q => q.get('setUid') === 'set1'))
    expect(listed.find(q => q.get('setUid') === 'set1')!.get('imageUids')).toBe('imgA,imgC')
    expect(document.body.textContent).toContain('2 images')
    expect(document.body.textContent).not.toContain('different image')
    await pickOption('Population to overlay', 'cells')
    expect(p.added).toEqual([{ imageUid: '', valueName: 'B', popType: 'flow', pop: '/cells',
                               attr: { name: 'genotype', value: 'MERTK' }, equal: true }])
  })
})
