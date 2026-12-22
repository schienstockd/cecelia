// A native select in a density class (`cc-input-xs`, `cc-input-2xs`) keeps the room its arrow is drawn in:
// the class sets all four paddings, and the words ran under the arrow.
import { describe, expect, it } from 'vitest'
import { h } from 'vue'
import { mountInto } from '../test/browser/mount'

describe('small selects', () => {
  it.each(['', 'cc-input-xs', 'cc-input-2xs'])('"%s" keeps its words clear of the arrow', cls => {
    const host = mountInto({ render: () => h('select', { class: cls }, [h('option', 'µm ×1 auto')]) })
    const st = getComputedStyle(host.querySelector('select')!)
    // the arrow's own box: its width and its distance from the right edge
    const edge = parseFloat(st.backgroundPositionX.match(/([\d.]+)px/)![1]!)
    expect(parseFloat(st.paddingRight)).toBeGreaterThanOrEqual(edge + parseFloat(st.backgroundSize))
  })
})
