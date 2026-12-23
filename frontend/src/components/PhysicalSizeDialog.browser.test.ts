// "Copy to selected" and "Fill flagged" write to images that aren't on screen, and the dialog stays
// open, so their outcome must show on screen: a toast beside the log line, for the refusals ("select
// another image first") and for the copy that worked. With the log rail alone the click looked like it
// did nothing. No project is open here, so the copy settles the local store without a backend call.
import { afterEach, describe, expect, it } from 'vitest'
import { h } from 'vue'
import PhysicalSizeDialog from './PhysicalSizeDialog.vue'
import ToastHost from './ToastHost.vue'
import { useProjectStore, type CciaImage } from '../stores/project'
import { useToast } from '../composables/useToast'
import { frames, mountInto, unmountAll } from '../test/browser/mount'

const REF: CciaImage = { uid: 'a', name: 'ref', status: 'done', physicalSizeX: 0.5, physicalSizeY: 0.5, physicalSizeUnit: 'micrometer' }
// No pixel size: flagged for X and Y (the findings `metadata_qc_findings` in app/src/qc.jl emits, under
// the key `all_qc_docs` files them by), so those default on.
const pixelSizeUnknown = (field: 'x' | 'y') => ({
  level: 'warn', code: 'metadata.pixel_size_unknown', key: 'metadata.pixel_size_unknown',
  short: 'Pixel size unknown',
  long: 'No XY pixel size found — nothing that measures in microns can run until it is set (enter it from your acquisition settings).',
  detail: { field },
})
const BARE = {
  uid: 'b', name: 'bare', status: 'done',
  qc: { 'importImages.omezarr/default': { funName: 'importImages.omezarr', valueName: 'default',
                                          findings: [pixelSizeUnknown('x'), pixelSizeUnknown('y')] } },
} as unknown as CciaImage

function mount(images: CciaImage[], focusUid: string, selectedUids: string[]) {
  const host = mountInto({
    setup() {
      useProjectStore().sets = [{ uid: 's', name: 'set', images: images.map(i => structuredClone(i)) }]
      return () => h('div', [h(PhysicalSizeDialog, { setUid: 's', focusUid, selectedUids }), h(ToastHost)])
    },
  })
  return host
}

const button = (label: string) =>
  [...document.querySelectorAll<HTMLButtonElement>('button')].find(b => b.textContent?.trim() === label)!
const toastText = () => [...document.querySelectorAll('.cc-toast-summary')].map(e => e.textContent?.trim())
const severities = () => useToast().toasts.value.map(t => t.severity)

afterEach(() => useToast().clear())

describe('PhysicalSizeDialog copy / fill feedback', () => {
  it('Copy to selected with nothing included says there is nothing to copy', async () => {
    // only the clean reference is a target: nothing flagged → no field included → no values
    mount([REF, BARE], 'a', ['a'])
    await frames()
    button('Copy to selected').click()
    await frames()
    expect(toastText()).toEqual(['No values to copy yet.'])
    expect(severities()).toEqual(['warn'])
  })

  it('Copy to selected with no other image selected asks for one', async () => {
    mount([REF, BARE], 'a', ['a'])
    await frames()
    button('X').click()                     // include X: there is a value now, but no other image
    await frames()
    button('Copy to selected').click()
    await frames()
    expect(toastText()).toEqual(['Select at least one other image first.'])
    expect(severities()).toEqual(['warn'])
  })

  it('a done copy toasts its count', async () => {
    // focus the reference, select the bare image too: X/Y flagged → included
    mount([REF, BARE], 'a', ['a', 'b'])
    await frames()
    button('Copy to selected').click()
    await frames(4)
    expect(toastText()).toEqual(['Copied to 1 selected image(s).'])
    expect(severities()).toEqual(['success'])
    expect(useProjectStore().sets[0].images.find(i => i.uid === 'b')?.physicalSizeX).toBe(0.5)
  })

  it('Fill flagged: done and nothing-flagged both toast', async () => {
    mount([REF, BARE], 'a', ['a', 'b'])
    await frames()
    button('Fill flagged').click()
    await frames(4)
    expect(toastText()).toEqual(['Filled 1 flagged image(s) from "ref".'])
    useToast().clear()
    await frames()
    // nothing else selected is flagged (the reference itself never counts)
    unmountAll()
    mount([REF, BARE], 'a', ['a'])
    await frames()
    button('X').click()                     // a value to fill with, so the refusal is the flagged one
    await frames()
    button('Fill flagged').click()
    await frames()
    expect(toastText()).toEqual(['No other selected images are flagged.'])
    expect(severities()).toEqual(['warn'])
  })
})
