import { describe, it, expect } from 'vitest'
import { panelHeading, parseWorkbenchUnits, unplacedUnits, unitPanelState, unitsNeedLocalScope, type WorkbenchUnit } from './workbenchUnits'

const claude = { profile: 'default', via: 'claude', model: 'claude-opus-5-5' }
const speed: WorkbenchUnit = { id: 'a1', kind: 'summary', ref: 'track_measures', createdBy: claude,
  state: { specId: 'track_measures', chartType: 'boxplot', measure: 'live.track.speed', sel: ['live::T/qc/OTI'] } }
const runs: WorkbenchUnit = { id: 'b2', kind: 'interactive', ref: 'runs', state: {}, createdBy: claude }

describe('parseWorkbenchUnits', () => {
  it('keeps units and drops what is not one', () => {
    const got = parseWorkbenchUnits({ units: [speed, runs, null, { id: 'x', kind: 'still', ref: 'y' }, { kind: 'summary' }] })
    expect(got.map(u => u.id)).toEqual(['a1', 'b2'])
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
