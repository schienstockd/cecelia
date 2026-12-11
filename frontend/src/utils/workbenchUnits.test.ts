import { describe, it, expect } from 'vitest'
import { boardFromCanvas, PLACED_KEY, panelHeading, parseWorkbenchUnits, unplacedUnits, unitPanelState, unitsNeedLocalScope, type WorkbenchUnit } from './workbenchUnits'

const claude = { profile: 'default', via: 'claude', model: 'claude-opus-5-5' }
const speed: WorkbenchUnit = { id: 'a1', kind: 'summary', ref: 'track_measures', createdBy: claude,
  state: { specId: 'track_measures', chartType: 'boxplot', measure: 'live.track.speed', sel: ['live::T/qc/OTI'] } }
const runs: WorkbenchUnit = { id: 'b2', kind: 'interactive', ref: 'runs', state: {}, createdBy: claude }

describe('parseWorkbenchUnits', () => {
  it('keeps units and drops what is not one', () => {
    const got = parseWorkbenchUnits({ units: [speed, runs, null, { id: 'x', kind: 'still', ref: 'y' }, { kind: 'summary' }] })
    expect(got.map(u => u.id)).toEqual(['a1', 'b2'])
  })
  it('drops a unit of a view the Workbench no longer has: an Images unit beside the page\'s own image table', () => {
    const images: WorkbenchUnit = { id: 'i', kind: 'interactive', ref: 'images' }
    const summaryNamedImages: WorkbenchUnit = { id: 's', kind: 'summary', ref: 'images' }
    expect(parseWorkbenchUnits({ units: [images, runs, summaryNamedImages] }).map(u => u.id)).toEqual([runs.id, 's'])
  })
  it('reads a missing or malformed reply as no units', () => {
    expect(parseWorkbenchUnits(null)).toEqual([])
    expect(parseWorkbenchUnits({ units: 'no' })).toEqual([])
  })
})

describe('unplacedUnits', () => {
  it('skips what the canvas placed, so a unit the user closed stays closed', () => {
    expect(unplacedUnits([speed, runs], ['a1']).map(u => u.id)).toEqual(['b2'])
    expect(unplacedUnits([speed, runs], undefined).map(u => u.id)).toEqual(['a1', 'b2'])
  })
})

describe('unitPanelState', () => {
  it('a summary unit names its spec and keeps the plot state the board spec wrote', () => {
    expect(unitPanelState(speed)).toEqual({ specId: 'track_measures', chartType: 'boxplot',
      measure: 'live.track.speed', sel: ['live::T/qc/OTI'], createdBy: claude })
  })
  it("the slot title becomes the panel heading: the canvas has no caption above a panel", () => {
    const u: WorkbenchUnit = { ...speed, state: { ...speed.state, title: 'Track speed' } }
    const st = unitPanelState(u)
    expect(st.heading).toBe('Track speed')
    expect(st).not.toHaveProperty('title')
  })
  it('falls back to the ref when the state names no spec', () => {
    expect(unitPanelState({ id: 'c', kind: 'summary', ref: 'pop_summary' }).specId).toBe('pop_summary')
  })
  it('an interactive unit is its view over the view initial state, stamped', () => {
    expect(unitPanelState(runs, { hl: [] })).toEqual({ hl: [], kind: 'runs', createdBy: claude })
  })
  it('the unit state wins over the view initial state', () => {
    const u: WorkbenchUnit = { id: 'd', kind: 'interactive', ref: 'trackPaths', state: { mode: 'rose' } }
    expect(unitPanelState(u, { mode: 'paths' }).mode).toBe('rose')
  })
})

describe('unitsNeedLocalScope', () => {
  it('only when a unit names populations', () => {
    expect(unitsNeedLocalScope([runs])).toBe(false)
    expect(unitsNeedLocalScope([runs, speed])).toBe(true)
  })
})

describe('panelHeading', () => {
  it('a heading wins over the label; none, or an empty one, keeps the label', () => {
    expect(panelHeading({ heading: 'Track speed' }, 'Track measures')).toBe('Track speed')
    expect(panelHeading({ heading: '' }, 'Track measures')).toBe('Track measures')
    expect(panelHeading(undefined, 'Track measures')).toBe('Track measures')
  })
})

describe('boardFromCanvas', () => {
  const at = (x: number, y: number, state: Record<string, unknown>) => ({ state, geom: { x, y, w: 300, h: 300 } })
  const sum = (m: string, extra: Record<string, unknown> = {}) => ({ specId: 'track_measures', measure: m, ...extra })
  const onBoard = (v: string) => v !== 'runs'

  it('rows of 4, 2 and 2 plots make a 4-column board, the pairs two columns wide', () => {
    const b = boardFromCanvas([
      at(0, 0, sum('a')), at(310, 0, sum('b')), at(620, 0, sum('c')), at(930, 0, sum('d')),
      at(0, 310, sum('e')), at(620, 315, sum('f')),
      at(0, 620, sum('g')), at(620, 620, sum('h')),
    ], onBoard, {})
    expect([b.cols, b.rows]).toEqual([4, 3])
    expect(b.slotAreas).toEqual([
      '1 / 1 / 2 / 2', '1 / 2 / 2 / 3', '1 / 3 / 2 / 4', '1 / 4 / 2 / 5',
      '2 / 1 / 3 / 3', '2 / 3 / 3 / 5',
      '3 / 1 / 4 / 3', '3 / 3 / 4 / 5',
    ])
    expect(b.contents.map(c => c.state.measure)).toEqual(['a', 'b', 'c', 'd', 'e', 'f', 'g', 'h'])
  })
  it('a summary panel is a summary slot by its spec, its heading the slot title', () => {
    const b = boardFromCanvas([at(0, 0, sum('live.track.speed', { heading: 'Track speed', sel: ['live::T/a'] }))], onBoard, {})
    expect(b.contents).toEqual([{ kind: 'summary', ref: 'track_measures',
      state: { specId: 'track_measures', measure: 'live.track.speed', sel: ['live::T/a'], title: 'Track speed' } }])
  })
  it('a view is an interactive slot by its key; one the board does not offer stays behind', () => {
    const b = boardFromCanvas([at(0, 0, { kind: 'gatingStrategy', x: 1 }), at(310, 0, { kind: 'runs' })], onBoard, {})
    expect(b.contents).toEqual([{ kind: 'interactive', ref: 'gatingStrategy', state: { x: 1 } }])
    expect(b.skipped).toEqual(['runs'])
    expect(b.slotAreas).toEqual(['1 / 1 / 2 / 2'])
  })
  it('the shared bag goes along without the placed-unit list', () => {
    const b = boardFromCanvas([at(0, 0, sum('a'))], onBoard, { scope: 'local', [PLACED_KEY]: ['u1'] })
    expect(b.shared).toEqual({ scope: 'local' })
  })
  it('rows whose counts share no small multiple get one column per plot', () => {
    const row = (y: number, n: number) => Array.from({ length: n }, (_, i) => at(i * 310, y, sum(`${y}:${i}`)))
    const b = boardFromCanvas([...row(0, 5), ...row(310, 4)], onBoard, {})
    expect(b.cols).toBe(5)
    expect(b.slotAreas[5]).toBe('2 / 1 / 3 / 2')
  })
})
