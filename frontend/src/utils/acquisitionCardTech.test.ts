// The settings card laid out per technology, on real reader output (acquisitionCard.fixture.json: the
// readers run on test-data/acquisition), and its pages.
import { describe, it, expect } from 'vitest'
import { acquisitionCard, NONE, type CardImage } from './acquisitionCard'
import { cardPages } from './acquisitionCardPages'
import FIX from './acquisitionCard.fixture.json'

type Acq = CardImage['acquisition']
const ctx = { projectUid: 'p', printedOn: '2026-11-13' }
const card = (acq: unknown, extra: Partial<CardImage> = {}) =>
  acquisitionCard({ uid: 'u', name: 'n', acquisition: acq as Acq, ...extra }, ctx)
const label = (c: ReturnType<typeof card>, l: string) => c.settings.find(r => r.label === l)?.items.map(i => i.text)

describe('confocal, Zeiss tracks (LSM 780, ZEN black)', () => {
  const c = card(FIX.lsm780_multitrack)
  const t = c.detectorTable!
  it('groups channels by track, two channels in track 4', () => {
    expect(t.groupBy).toBe('Track')
    expect(t.groups.map(g => [g.label, g.rows.map(r => r.channel)])).toEqual([
      ['T1', ['Ch2-T1']], ['T2', ['ChS2-T2']], ['T3', ['ChS1-T3']], ['T4', ['Ch1-T4', 'T PMT-T4']]])
  })
  it('gives each track its lines with power, and drops the laser powers from the settings', () => {
    expect(t.groups.map(g => g.lines?.map(l => l.text))).toEqual([['633 nm · 10 %'], ['561 nm · 0.2 %'], ['488 nm · 0.2 %'], ['405 nm · 2 %']])
    expect((label(c, 'Power') ?? []).some(x => /%$/.test(x))).toBe(false)
  })
  it('keeps the band and pinhole per channel', () => {
    const r = t.groups[0].rows[0]
    expect(r.filter.source).toBe('file')
    expect(r.pinhole?.text).toMatch(/AU/)
    expect(t.cols.pinhole).toBe(true)
  })
})

describe('Airyscan (LSM 980)', () => {
  const c = card(FIX.lsm980_airyscan)
  const t = c.detectorTable!
  it('adds the processing mode and the beam splitters per track', () => {
    expect(t.cols.airyscan).toBe(true)
    expect(t.groups.every(g => g.rows[0].airyscan?.text === 'FastAiryScanSheppardSum')).toBe(true)
    expect(t.cols.splitters).toBe(true)
    expect(new Set(t.groups.map(g => g.splitters?.text)).size).toBeGreaterThan(1)
    expect(label(c, 'Emission filters') ?? []).not.toContain('Dichroics not recorded')
  })
  it('the confocal caveat, not the two-photon one', () => {
    expect(c.caveat).toMatch(/pinhole/)
    expect(c.caveat).not.toMatch(/laser age/)
  })
})

describe('a lambda run (LSM 880 spectral)', () => {
  const c = card(FIX.lsm880_spectral)
  it('collapses the 32 wavelength channels into one row, the transmitted channel kept', () => {
    const rows = c.detectorTable!.groups.flatMap(g => g.rows)
    expect(rows.map(r => r.channel)).toEqual(['Lambda 410–695 nm', 'T PMT'])
    expect(rows[0].spans).toBe(32)
    expect(rows[0].filter.text).toBe('410-695 nm')
  })
})

describe('confocal, Leica sequences (SP8)', () => {
  const c = card(FIX.sp8_sequential)
  it('groups by sequence, each with its own line and power', () => {
    const t = c.detectorTable!
    expect(t.groupBy).toBe('Sequence')
    expect(t.groups.map(g => g.label)).toEqual(['1', '2', '3', '4'])
    expect(t.groups.map(g => g.lines?.map(l => l.text))).toEqual(FIX.sp8_sequential.channels.map(ch =>
      ch.laserLines.map(l => `${l.wavelengthNm} nm · ${l.pct} %`)))
    expect(label(c, 'Lasers')!.filter(x => x.startsWith('OPSL 552'))).toHaveLength(1)   // two powers, one laser
    expect(label(c, 'Emission filters')).toContain('Sequential: one sequence per channel')
  })
})

describe('PhenoCycler run', () => {
  const c = card(FIX.phenocycler_cyclic)
  it('one row per marker, by cycle, with reagents and the band; no camera table', () => {
    expect(c.camera).toBeNull()
    expect(c.markers!.map(cy => [cy.cycle, cy.rows.map(m => m.marker)])).toEqual([
      [1, ['DAPI']], [2, ['Podoplanin', 'SMA', 'CD68']], [3, ['CD45', 'HLA-DR', 'HIF1A']]])
    const sma = c.markers![1].rows[1]
    const src = FIX.phenocycler_cyclic.channels.find(ch => ch.name === 'SMA')!
    expect([sma.clone.text, sma.reagent.text]).toEqual([src.clone, [src.reporter, src.barcode].filter(Boolean).join(' · ')])
    expect(sma.band.text).toMatch(/^\d+-\d+ → \d+-\d+$/)
    expect(c.markers![0].rows[0].clone).toEqual(NONE)          // a nuclear stain: a dash, not "not recorded"
  })
  it('names the run, shows a planned exposure only when the run differed', () => {
    expect(c.settings[0]).toMatchObject({ label: 'Run', items: [{ text: 'EXPERIMENT', source: 'file' }] })
    expect(c.markers![1].rows[0].exposure.text).toBe('150 ms')
    const off = card({ ...FIX.phenocycler_cyclic, channels: FIX.phenocycler_cyclic.channels.map((ch, i) => (i === 1 ? { ...ch, exposureMs: 200 } : ch)) })
    expect(off.markers![1].rows[0].exposure.text).toBe('200 ms (planned 150 ms)')
    expect(c.caveat).toMatch(/cycle number/)
  })
  it('a registered image names each scan’s run, and says when none was kept', () => {
    const reg = (cycles: object) => card({ ...FIX.phenocycler_cyclic, cycles })
    expect(reg({ count: 3, registered: true, experiments: ['A', null, 'C'] }).settings[0].items.map(i => i.text))
      .toEqual(['A · C', '1 scan(s) without a run file'])
    expect(reg({ count: 3, registered: true }).settings[0].items).toEqual([{ text: 'Run not recorded', source: 'missing' }])
  })
})

// No committed .czi mixes the two, so: the LSM 780's channels plus the Axio Scan.Z1's Hoechst channel
// and camera, each as `czi_meta.parse_settings` gives it.
const HOECHST = { acquisitionMode: 'WideField', name: 'H3342', dyePreset: 'Hoechst 33342', laser: null, detector: 'Axiocam506m',
  hv: null, gain: null, offset: null, detectorMode: null, bitDepth: 14, track: null, laserLines: [], emissionFilter: null,
  pinholeUm: null, pinholeAiry: null, beamSplitters: [], filterCube: '96 HE BFP', exposureMs: 7, illuminationIntensity: 50, airyscan: null }
const LSM = FIX.lsm780_multitrack
const mixed = (cam: object = {}, over: object = {}) => ({ ...LSM, ...over, camera: { name: 'Axiocam506m', binning: 1, bitDepth: 14, sensorPixelUm: null },
  channels: [{ ...HOECHST, order: 1, ...cam }, ...LSM.channels.map(ch => ({ ...ch, order: ch.order + 1 }))] })

describe('a .czi mixing camera and scanning tracks', () => {
  it.each(['confocal', 'widefield'])('each channel is in the table of what recorded it (%s)', technology => {
    const c = card(mixed({}, { technology }))
    expect(c.camera!.map(r => [r.channel, r.dye, r.cube.text, r.exposure.text, r.lamp.text])).toEqual([['H3342', 'Hoechst 33342', '96 HE BFP', '7 ms', '50']])
    // the scanning channels read as they do without the camera track
    expect(c.detectorTable).toEqual(card(LSM).detectorTable)
    expect(c.detectors.map(d => d.channel)).toEqual(LSM.channels.map(ch => ch.name))
  })
  it('names the camera in the settings, and a scanning-only card has none', () => {
    expect(label(card(mixed()), 'Camera')).toEqual(['Axiocam506m · binning 1×1'])
    expect(label(card(LSM), 'Camera')).toBeUndefined()
    expect(card(LSM).camera).toBeNull()
  })
  it('keeps the band and the power of a line that only the camera channel used', () => {
    const c = card(mixed({ laser: '385 nm', laserLines: [{ wavelengthNm: 385, pct: 20 }], emissionFilter: '420-470 nm' },
      { lasers: [...LSM.lasers, { name: '385 nm', wavelengthNm: 385, transmissionPct: 20 }] }))
    expect(c.camera![0].band?.text).toBe('? → 420-470')
    expect(label(c, 'Power')!.filter(t => /%$/.test(t))).toEqual(['385 nm 20 %'])
  })
  it('prints both tables, each whole', () => {
    const blocks = cardPages(card(mixed())).flatMap(p => p.blocks).filter(b => b.kind === 'channels')
    expect(blocks).toEqual([{ kind: 'channels', table: 'detectors', from: 0, to: 4, cont: false },
      { kind: 'channels', table: 'camera', from: 0, to: 1, cont: false }])
  })
})

describe('the target table follows the image', () => {
  const facts = { channels: [{ index: 0, name: 'A', zeroPct: 4, clippedPct: 0, floor: { kind: 'photon-counted' as const, firstValue: null, photonStep: null, photons: null, evidence: null } }] }
  it('a widefield snapshot: no depth or time column, zeros without the photon reading', () => {
    const wf = { technology: 'widefield', channels: [{ order: 1, name: 'A', dyePreset: null, laser: null, detector: null, hv: null, gain: 1, offset: null }] }
    const c = card(wf, { cleanupFacts: facts, sizeZ: 1, sizeT: 1 })
    expect(c.targetCols).toEqual({ depth: false, time: false })
    expect(c.targets[0].zeros.text).toBe('4 %')
    expect(c.targetsMissing).toBe(false)
  })
  it('a laser-scanning z-stack keeps the depth column and the photon reading', () => {
    const c = card(FIX.lsm980_airyscan, { cleanupFacts: facts, sizeZ: 50, sizeT: 1 })
    expect(c.targetCols).toEqual({ depth: true, time: false })
    expect(c.targets[0].zeros.text).toBe('4 % · no photon')
  })
  it('a mixed camera + scanning .czi decides the photon reading per channel, as the data-path panel does', () => {
    const ch = (order: number, mode: string) => ({ order, name: `C${order}`, dyePreset: null, laser: null, detector: null, hv: null, gain: null, offset: null, acquisitionMode: mode })
    const two = { channels: [0, 1].map(index => ({ ...facts.channels[0], index, name: `C${index + 1}` })) }
    const zeros = (technology: string | null) => card({ technology, camera: { model: 'Axiocam' },
      channels: [ch(1, 'WideField'), ch(2, 'LaserScanningConfocalMicroscopy')] }, { cleanupFacts: two }).targets.map(t => t.zeros.text)
    expect(zeros('confocal')).toEqual(['4 %', '4 % · no photon'])
    expect(zeros(null)).toEqual(['4 %', '4 % · no photon'])
    expect(zeros('widefield')).toEqual(['4 %', '4 % · no photon'])
  })
  it('no measurements at all is said, not left as an empty table', () => {
    expect(card(FIX.lsm980_airyscan).targetsMissing).toBe(true)
  })
})

describe('pages', () => {
  it('a small card is one page with everything on it', () => {
    const p = cardPages(card(FIX.sp8_sequential))
    expect(p).toHaveLength(1)
    expect(p[0].blocks.map(b => b.kind)).toEqual(['settings', 'channels', 'targets', 'fillIn', 'caveat'])
  })
  it('a long marker table continues on page 2, split between cycles, nothing lost', () => {
    const base = FIX.phenocycler_cyclic
    const channels = Array.from({ length: 14 }, (_, k) => base.channels.slice(1, 4).concat(base.channels[0]).map((ch, i) =>
      ({ ...ch, order: k * 4 + i + 1, cycle: k + 1, name: `${ch.name}-${k + 1}` }))).flat()
    const c = card({ ...base, channels })
    const pages = cardPages(c)
    expect(pages.length).toBeGreaterThan(1)
    const parts = pages.flatMap(p => p.blocks).filter(b => b.kind === 'channels') as { from: number; to: number; cont: boolean }[]
    expect(parts[0].from).toBe(0)
    expect(parts.at(-1)!.to).toBe(14)
    parts.slice(1).forEach((b, i) => { expect(b.from).toBe(parts[i].to); expect(b.cont).toBe(true) })
    expect(pages.at(-1)!.blocks.at(-1)!.kind).toBe('caveat')
  })
})
