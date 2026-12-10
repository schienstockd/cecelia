// The viewer's Segmentation section in a real browser: at the rail's narrow width the mask's colour
// control stays inside it. It is one *Cell ids* toggle (else the mask follows the one *Colour* pick);
// the segmented chips it replaced (Cell id / Populations / Track clusters / Colour by) ran past the
// rail's edge and were clipped.
import { describe, expect, it } from 'vitest'
import { h } from 'vue'
import VwSegmentationSection from './VwSegmentationSection.vue'
import { frames, mountInto } from '../../test/browser/mount'

// The rail as it was when the chips clipped (~220 px wide).
const RAIL_PX = 220

describe('VwSegmentationSection Cell ids', () => {
  it('the mask colour toggle sits inside a narrow rail and switches', async () => {
    let redraws = 0
    const host = mountInto({
      render: () => h('div', { class: 't-rail', style: `width:${RAIL_PX}px;overflow:hidden` }, [
        h(VwSegmentationSection, {
          maskName: 'Tcells', maskState: '', hidden: false, shownLabelCount: 1, labelName: 'Tcells',
          colourNote: '', truncatedPast: null, singlePlane: true, mode: 'plane', graphShown: false,
          onRedraw: () => { redraws++ },
        }),
      ]),
    })
    await frames()
    // the section may start collapsed (accordion); open it if its body is hidden
    const body = host.querySelector<HTMLElement>('.cs-body')
    if (body && body.style.display === 'none') { host.querySelector<HTMLElement>('.cs-toggle')!.click(); await frames() }

    const rail = host.querySelector<HTMLElement>('.t-rail')!.getBoundingClientRect()
    const input = host.querySelector<HTMLInputElement>('input[aria-label="Colour the mask by cell id"]')!
    const control = input.closest('label') ?? input
    const box = control.getBoundingClientRect()
    expect(box.width).toBeGreaterThan(0)
    expect(box.right).toBeLessThanOrEqual(rail.right + 0.5)
    // clicking it flips the mask between a colour per cell and "as the points", and asks for a redraw
    const was = input.checked
    input.click(); await frames()
    expect(input.checked).toBe(!was)
    expect(redraws).toBeGreaterThan(0)
  })
})
