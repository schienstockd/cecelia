import { describe, it, expect } from 'vitest'
import { boardFromCanvas, sendToBoardText, PLACED_KEY, panelHeading, panelsByUnit, parseWorkbenchUnits, keptCaptures, keptCaptureId, keptFileKey, planPlacement, redrawState, userCopy, unplacedUnits, unitPanelState, unitsNeedLocalScope, type WorkbenchUnit } from './workbenchUnits'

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
  it('keeps the capture when a unit has records for two threads, one a reason', () => {
    const got = parseWorkbenchUnits({ units: [{ id: 'k', kind: 'interactive', ref: 'scratch' }],
      kept: [{ unitId: 'k', entryId: 'OLD', captureId: 'cap-1' }, { unitId: 'k', entryId: 'NEW', reason: 'gone from scratch' }] })
    expect(got[0]!.kept).toEqual({ captureId: 'cap-1' })
  })
  it('gives a unit its links in file order, dropping a record missing a field', () => {
    const got = parseWorkbenchUnits({
      units: [{ id: 'a', kind: 'interactive', ref: 'scratch' }, { id: 'b', kind: 'summary', ref: 'population_summary' }],
      links: [{ unitId: 'a', entryId: 'E', section: 's01' }, { unitId: 'a', entryId: 'F', section: 's04' },
              { unitId: 'b', entryId: 'E' }, { unitId: 'b', entryId: 'E', section: 's02' }],
    })
    expect(got.map(u => u.links)).toEqual([[{ entry: 'E', section: 's01' }, { entry: 'F', section: 's04' }],
                                           [{ entry: 'E', section: 's02' }]])
    expect(parseWorkbenchUnits({ units: [{ id: 'a', kind: 'interactive', ref: 'scratch' }] })[0]!.links).toBeUndefined()
  })
  it('gives a scratch unit its kept record: the capture its thread kept, or why it could not', () => {
    const sc = (id: string): WorkbenchUnit => ({ id, kind: 'interactive', ref: 'scratch', state: { file: `s/${id}.png` } })
    const got = parseWorkbenchUnits({
      units: [sc('k'), sc('r'), sc('n'), runs],
      kept: [{ unitId: 'k', entryId: 'E', captureId: 'cap-1' }, { unitId: 'r', entryId: 'E', reason: 'gone from scratch' },
             { unitId: runs.id, captureId: 'cap-x' }, { unitId: 'n' }, null, 'junk'],
    })
    expect(got.map(u => u.kept)).toEqual([{ captureId: 'cap-1' }, { reason: 'gone from scratch' }, undefined, undefined])
    expect([...keptCaptures(got)]).toEqual([['k', 'cap-1']])     // only a kept capture, only a scratch unit
    // a duplicated panel has no unitId: it finds the copy by its file at the same content
    const withSha = parseWorkbenchUnits({ units: [{ ...sc('k'), state: { file: 's/k.png', sha256: 'ab' } }],
                                          kept: [{ unitId: 'k', captureId: 'cap-1' }] })
    const m = keptCaptures(withSha)
    expect(m.get(keptFileKey({ file: 's/k.png', sha256: 'ab' }))).toBe('cap-1')
    expect(m.get(keptFileKey({ file: 's/k.png', sha256: 'cd' }))).toBeUndefined()   // redrawn: another file
    expect(keptFileKey({ file: 's/k.png' })).toBe('')
    // a unit finds its capture by its id, else by its file at the same content
    expect(keptCaptureId(m, 'k', {})).toBe('cap-1')
    expect(keptCaptureId(m, 'copy', { file: 's/k.png', sha256: 'ab' })).toBe('cap-1')
    expect(keptCaptureId(m, undefined, { file: 's/k.png', sha256: 'cd' })).toBe('')
    expect(parseWorkbenchUnits({ units: [sc('k')] })[0]!.kept).toBeUndefined()   // an older server sends no `kept`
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
      measure: 'live.track.speed', sel: ['live::T/qc/OTI'], unitId: 'a1', createdBy: claude })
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
    expect(unitPanelState(runs, { hl: [] })).toEqual({ hl: [], kind: 'runs', unitId: 'b2', createdBy: claude })
  })
  it('the unit state wins over the view initial state', () => {
    const u: WorkbenchUnit = { id: 'd', kind: 'interactive', ref: 'trackPaths', state: { mode: 'rose' } }
    expect(unitPanelState(u, { mode: 'paths' }).mode).toBe('rose')
  })
})

describe('planPlacement: a redraw swaps the panel in place', () => {
  const v1: WorkbenchUnit = { id: 'v1', kind: 'summary', ref: 'track_measures' }
  const v2: WorkbenchUnit = { id: 'v2', kind: 'summary', ref: 'track_measures', replaces: 'v1' }
  const v3: WorkbenchUnit = { id: 'v3', kind: 'summary', ref: 'track_measures', replaces: 'v2' }
  it('new units become new panels', () => {
    expect(planPlacement([v1, runs], [], new Map())).toEqual({
      steps: [{ unit: v1, panelId: null }, { unit: runs, panelId: null }], placed: ['v1', 'b2'] })
  })
  it('a redraw of an open unit takes its panel', () => {
    expect(planPlacement([v1, v2], ['v1'], new Map([['v1', 7]])).steps).toEqual([{ unit: v2, panelId: 7 }])
  })
  it('an unplaced unit that was redrawn is never placed, only its redraw', () => {
    expect(planPlacement([v1, v2], [], new Map())).toEqual({ steps: [{ unit: v2, panelId: null }], placed: ['v1', 'v2'] })
  })
  it('follows the chain back to the unit on screen', () => {
    // v1 on panel 4; v2 and v3 both arrive before the canvas reads them
    expect(planPlacement([v1, v2, v3], ['v1'], new Map([['v1', 4]])).steps).toEqual([{ unit: v3, panelId: 4 }])
  })
  it('a redraw of a unit the user closed comes back as a new panel', () => {
    expect(planPlacement([v1, v2], ['v1'], new Map()).steps).toEqual([{ unit: v2, panelId: null }])
  })
  it('a replaces loop ends', () => {
    const a: WorkbenchUnit = { id: 'a', kind: 'summary', ref: 'x', replaces: 'b' }
    const b: WorkbenchUnit = { id: 'b', kind: 'summary', ref: 'x', replaces: 'a' }
    expect(planPlacement([a, b], [], new Map()).steps).toEqual([])
  })
  it('panelsByUnit maps the panels that show a unit', () => {
    expect([...panelsByUnit([{ id: 1, state: { unitId: 'v1' } }, { id: 2, state: {} }, { id: 3, state: { unitId: 'v1' } }])])
      .toEqual([['v1', 1]])
  })
  it('parse keeps a text replaces and drops any other', () => {
    expect(parseWorkbenchUnits({ units: [v2, { ...v1, replaces: 3 }] }).map(u => u.replaces)).toEqual(['v1', undefined])
  })
})

describe('a redraw and a user copy', () => {
  const defaults = { specId: '', sel: [], vis: { dots: true } }
  it('a redraw that named no populations keeps what the panel draws, the user pick included', () => {
    // the server filled the redraw from the replaced unit (agent's live pops); the user had picked others
    expect(redrawState({ specId: 'a', sel: ['live::T/mine'], popType: 'live', measure: 'm1', unitId: 'v1' },
                       { specId: 'a', sel: ['live::T/x'], popType: 'live', measure: 'm2', unitId: 'v2' }, defaults, true))
      .toEqual({ specId: 'a', sel: ['live::T/mine'], popType: 'live', vis: { dots: true }, measure: 'm2', unitId: 'v2' })
  })
  it('a redraw that names populations draws those', () => {
    expect(redrawState({ sel: ['live::T/mine'], popType: 'live' }, { specId: 'a', sel: ['live::T/y'], popType: 'live' }, defaults))
      .toMatchObject({ sel: ['live::T/y'] })
  })
  it('a panel the user moved to another popType takes the redraw whole', () => {
    expect(redrawState({ sel: ['track::T/t'], popType: 'track' }, { specId: 'a', sel: ['live::T/x'], popType: 'live' }, defaults, true))
      .toMatchObject({ sel: ['live::T/x'], popType: 'live' })
  })
  it('a user copy is no longer the agent unit', () => {
    expect(userCopy({ specId: 'a', unitId: 'v1', createdBy: claude })).toEqual({ specId: 'a', createdBy: claude })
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
    const b = boardFromCanvas([at(0, 0, sum('live.track.speed', { heading: 'Track speed', sel: ['live::T/a'], unitId: 'u9' }))], onBoard, {})
    expect(b.contents).toEqual([{ kind: 'summary', ref: 'track_measures',
      state: { specId: 'track_measures', measure: 'live.track.speed', sel: ['live::T/a'], title: 'Track speed' } }])
  })
  it('a view is an interactive slot by its key; one the board does not offer stays behind', () => {
    const b = boardFromCanvas([at(0, 0, { kind: 'gatingStrategy', x: 1 }), at(310, 0, { kind: 'runs' })], onBoard, {})
    expect(b.contents).toEqual([{ kind: 'interactive', ref: 'gatingStrategy', state: { x: 1 } }])
    expect(b.skipped).toEqual(['runs'])
    expect(b.slotAreas).toEqual(['1 / 1 / 2 / 2'])
  })
  it('sent lists the given panels that go to the board, not those left behind or empty', () => {
    const b = boardFromCanvas([at(0, 0, { kind: 'runs' }), at(310, 0, sum('a')), at(620, 0, {}), at(930, 0, { kind: 'gatingStrategy' })], onBoard, {})
    expect(b.sent).toEqual([1, 3])
  })
  it('the shared bag goes along without the placed-unit list', () => {
    const b = boardFromCanvas([at(0, 0, sum('a'))], onBoard, { scope: 'local', [PLACED_KEY]: ['u1'] })
    expect(b.shared).toEqual({ scope: 'local' })
  })
  it('nor the Rounds view state, the layout of this page', () => {
    const b = boardFromCanvas([at(0, 0, sum('a'))], onBoard, { scope: 'local', workbenchView: 'rounds',
      roundsOpen: { key: 'k', newest: 'k' }, threadOpen: { entryId: null, newest: 'k' }, roundsOpened: ['k'], roundsHidden: ['h'] })
    expect(b.shared).toEqual({ scope: 'local' })
  })
  it('rows whose counts share no small multiple get one column per plot', () => {
    const row = (y: number, n: number) => Array.from({ length: n }, (_, i) => at(i * 310, y, sum(`${y}:${i}`)))
    const b = boardFromCanvas([...row(0, 5), ...row(310, 4)], onBoard, {})
    expect(b.cols).toBe(5)
    expect(b.slotAreas[5]).toBe('2 / 1 / 3 / 2')
  })
})

describe('sendToBoardText', () => {
  const c = { kind: 'summary' as const, ref: 'x', state: {} }
  it('names the board, counts the plots, says what stayed and which carry notes', () => {
    const t = sendToBoardText({ contents: [c, c], skipped: ['runs', 'runs'], noted: 1 }, 'Set A · Phenotype')
    expect(t.summary).toBe('Board "Set A · Phenotype" made')
    expect(t.log).toBe('Sent 2 plots to the Analysis board "Set A · Phenotype". 2 stay here: the board has no runs plot. 1 has open notes, kept here.')
    expect(t.detail).toBe('2 plots · click to open 2 stay here: the board has no runs plot. 1 has open notes, kept here.')
  })
  it('one plot, no notes; nothing to send says so', () => {
    expect(sendToBoardText({ contents: [c], skipped: [] }, 'S · Workbench').detail).toBe('1 plot · click to open')
    expect(sendToBoardText({ contents: [], skipped: [] }, 'S · Workbench')).toEqual({ log: 'No plots to send.', summary: 'No plots to send', detail: undefined })
  })
})
