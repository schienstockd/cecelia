// The printed settings card of an image with both scanning and camera channels: two channel tables,
// each channel in the one of what recorded it.
import { describe, expect, it } from 'vitest'
import { h } from 'vue'
import AcquisitionCardSheet from './AcquisitionCardSheet.vue'
import { acquisitionCard, type CardImage } from '../utils/acquisitionCard'
import FIX from '../utils/acquisitionCard.fixture.json'
import { mountInto } from '../test/browser/mount'

const LSM = FIX.lsm780_multitrack
const sections = (acquisition: unknown) => {
  const card = acquisitionCard({ uid: 'u', name: 'n', acquisition: acquisition as CardImage['acquisition'] }, { projectUid: 'p', printedOn: 'today' })
  const host = mountInto({ render: () => h(AcquisitionCardSheet, { card }) })
  return [...host.querySelectorAll('h2')].filter(e => e.textContent!.startsWith('2'))
    .map(e => ({ title: e.textContent!.trim(), table: e.nextElementSibling as HTMLElement }))
}

describe('AcquisitionCardSheet channel tables', () => {
  it('a mixed camera + scanning .czi prints both', () => {
    const camera = { order: 6, acquisitionMode: 'WideField', name: 'H3342', dyePreset: 'Hoechst 33342', laser: null, detector: 'Axiocam506m',
      hv: null, gain: null, offset: null, filterCube: '96 HE BFP', exposureMs: 7, illuminationIntensity: 50 }
    const s = sections({ ...LSM, camera: { name: 'Axiocam506m', binning: 1 }, channels: [...LSM.channels, camera] })
    expect(s.map(x => x.title)).toEqual(['2a · Tracks, one row per channel', '2b · Camera, per channel'])
    expect(s[0].table.textContent).toContain('T PMT-T4')
    expect(s[0].table.textContent).not.toContain('H3342')
    expect([...s[1].table.querySelectorAll('tbody td')].map(td => td.textContent!.replace(/\u00a0/g, ' ').trim()))
      .toEqual(['H3342', 'Hoechst 33342', '◆ 96 HE BFP', '◆ 7 ms', '○ not recorded', '◆ 50'])
  })
  it('a scanning-only image keeps its one table', () => {
    expect(sections(LSM).map(x => x.title)).toEqual(['2 · Tracks, one row per channel'])
  })
})
