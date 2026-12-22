import { describe, it, expect } from 'vitest'
import { containBox, tileBox, GATE_CELL_PAD, sharedAxisNames, GREY_BASE, colourColumn, framesIn, popWireToken, positionLayers, positionPops,
         resolveFrame, sharedValueScale } from './popPositions'
import { POPULATION_PALETTE } from './plot'

// [x, y, t, popIdx, value] per cell — the /api/plots/pop-positions wire (api/src/gating_api.jl)
const WIRE = Float32Array.from([
  1, 2, 0, 0, 0.5,      // frame 0, pop 0
  3, 4, 0, -1, NaN,     // frame 0, in none, no value
  5, 6, 1, 1, 4,        // frame 1, pop 1
  7, 8, 1, 0, -2,       // frame 1, pop 0
  9, 10, 1, 5, 9,       // frame 1, an index past the requested pops → base only
])

describe('population positions — layers', () => {
  it('lists the frames present, ascending', () => {
    expect(framesIn(WIRE)).toEqual([0, 1])
  })

  it('one frame: every cell as base, each population its own cells', () => {
    const l = positionLayers(WIRE, 1, 2)
    expect(l.n).toBe(3)
    expect([...l.base]).toEqual([5, 6, 7, 8, 9, 10])
    expect([...l.pops[0]!]).toEqual([7, 8])
    expect([...l.pops[1]!]).toEqual([5, 6])
    expect([...l.values]).toEqual([4, -2, 9])          // one value per base point, in base order
  })

  it('all frames: nothing filtered', () => {
    const l = positionLayers(WIRE, null, 2)
    expect(l.n).toBe(5)
    expect([...l.pops[0]!]).toEqual([1, 2, 7, 8])
  })

  it('a measure on the picked populations only: their cells keep it, every other cell is missing', () => {
    const l = positionLayers(WIRE, 1, 2, true)
    expect([...l.base]).toEqual([5, 6, 7, 8, 9, 10])   // every cell still drawn (grey where missing)
    expect([...l.values]).toEqual([4, -2, NaN])
  })

  it('a frame the data lacks is empty, not every cell', () => {
    expect(positionLayers(WIRE, 7, 2).n).toBe(0)
  })
})

describe('population positions — frame', () => {
  it('keeps a persisted frame the data has, else starts at the first', () => {
    expect(resolveFrame(1, [0, 1])).toBe(1)
    expect(resolveFrame(4, [0, 1])).toBe(0)
    expect(resolveFrame(undefined, [0, 1])).toBe(0)
  })
  it('null is "all frames", and a still has nothing to step through', () => {
    expect(resolveFrame(null, [0, 1])).toBeNull()
    expect(resolveFrame(undefined, [0])).toBeNull()
  })
})

describe('population positions — populations', () => {
  it('encodes a rail pick as the server token', () => {
    expect(popWireToken({ popType: 'live', valueName: 'B', pop: '/qc/_tracked' })).toBe('live~B/qc/_tracked')
  })

  it('takes the rail picks in order, with their own colour or the palette', () => {
    const p = positionPops({
      popType: 'region',
      series: [{ popType: 'region', valueName: 'T', pop: '/Population 1' },
               { popType: 'region', valueName: 'T', pop: '/Population 2' }],
      colourOf: t => (t.pop === '/Population 2' ? '#123456' : undefined),
    })
    expect(p.map(x => x.token)).toEqual(['region~T/Population 1', 'region~T/Population 2'])
    expect(p.map(x => x.label)).toEqual(['Population 1', 'Population 2'])
    expect(p.map(x => x.colour)).toEqual([POPULATION_PALETTE[0], '#123456'])
  })

  it('falls back to the cluster manager\'s shown populations under the page family', () => {
    const p = positionPops({ popType: 'trackclust', shownPops: [{ path: '/fast', name: 'fast', colour: '#abcdef' }] })
    expect(p).toEqual([{ token: 'trackclust~/fast', label: 'fast', colour: '#abcdef' }])
  })

  it('nothing picked → no populations (the cells alone)', () => {
    expect(positionPops({ popType: 'flow' })).toEqual([])
  })
  it('names tracked populations by the one they track, and same-named gates apart', () => {
    const labels = (popType: string, pops: string[]) => positionPops({ popType,
      series: pops.map(pop => ({ popType, valueName: 'T', pop })) }).map(p => p.label)
    expect(labels('live', ['/qc/OTI/_tracked', '/qc/non-OTI/gBT/_tracked'])).toEqual(['OTI', 'gBT'])
    expect(labels('flow', ['/a/CD8', '/b/CD8'])).toEqual(['a/CD8', 'b/CD8'])
    const two = positionPops({ popType: 'live', series: ['A', 'B'].map(valueName => ({ popType: 'live', valueName, pop: '/_tracked' })) })
    expect(two.map(p => p.label)).toEqual(['A All tracks', 'B All tracks'])
  })
})

describe('population positions — tile size', () => {
  it('fits the map inside its cell without stretching it', () => {
    expect(containBox(400, 200, 1)).toEqual({ w: 200, h: 200 })     // height-bound
    expect(containBox(200, 400, 2)).toEqual({ w: 200, h: 100 })     // width-bound
  })
  it('a bigger cell never gives a smaller map', () => {
    const small = containBox(300, 300, 1.2), big = containBox(500, 300, 1.2)
    expect(big.w).toBeGreaterThanOrEqual(small.w)
  })
  it('unmeasured → nothing; a bad aspect → square', () => {
    expect(containBox(0, 100, 1)).toEqual({ w: 0, h: 0 })
    expect(containBox(100, 100, NaN)).toEqual({ w: 100, h: 100 })
  })
  it('a tile is the dots at the image shape plus the axis room, inside its cell', () => {
    const pad = { x: 100, y: 60 }
    const t = tileBox(500, 460, 0.8, pad)                       // portrait: height-bound
    expect(t.dots).toEqual({ w: 320, h: 400 })
    expect(t).toMatchObject({ w: 420, h: 460 })
    const l = tileBox(500, 460, 2, pad)                         // landscape: width-bound
    expect(l.dots).toEqual({ w: 400, h: 200 })
    expect(l).toMatchObject({ w: 500, h: 260 })
  })
  it('no room for the axes → nothing', () => {
    expect(tileBox(80, 40, 1, GATE_CELL_PAD.full)).toMatchObject({ w: 0, h: 0 })
  })
})


describe('population positions — colour by a value', () => {
  it('one scale over every tile: the span of their ranges, one set of round ticks over it', () => {
    const s = sharedValueScale([{ valueRange: [0, 10] }, { valueRange: null }, { valueRange: [-5, 4] }])
    // span 15 over ~4 intervals → step 5 (the next of 1/2/5 × 10^k above 3.75): −5, 0, 5, 10
    expect(s).toEqual({ extent: [-5, 10], ticks: [{ pos: -5, label: '-5' }, { pos: 0, label: '0' },
                                                 { pos: 5, label: '5' }, { pos: 10, label: '10' }] })
    expect(sharedValueScale([{ valueRange: null }, {}])).toBeNull()
  })
  it('tiles with different ranges never interleave their own ticks on the one bar', () => {
    // each tile's six evenly spaced ticks (the route's `_axis_ticks`) over its own range
    const six = (lo: number, hi: number) => Array.from({ length: 6 }, (_, i) => {
      const v = lo + (hi - lo) * i / 5
      return { pos: v, label: String(Math.round(v * 100) / 100) }
    })
    const metas: { valueRange: [number, number]; valueTicks: { pos: number; label: string }[] }[] =
      [{ valueRange: [2.51, 124.57], valueTicks: six(2.51, 124.57) }, { valueRange: [0, 310.2], valueTicks: six(0, 310.2) }]
    const s = sharedValueScale(metas)!
    // span 310.2 / 4 = 77.6 → step 100: 0, 100, 200, 300 — four labels, not twelve
    expect(s.ticks.map(t => t.label)).toEqual(['0', '100', '200', '300'])
  })
})

describe('population positions — colour', () => {
  it('the grey backdrop is a population colouring, never sent as a column', () => {
    expect(colourColumn(GREY_BASE)).toBe('')
    expect(colourColumn('')).toBe('')
    expect(colourColumn('CD4')).toBe('CD4')
  })
})

describe('population positions — shared axis names', () => {
  it('several maps in one unit: the names once', () => {
    expect(sharedAxisNames(['µm', 'µm', 'µm'])).toEqual({ x: 'X (µm)', y: 'Y (µm)' })
  })
  it('one map, or units that disagree: each tile keeps its own', () => {
    expect(sharedAxisNames(['µm'])).toBeNull()
    expect(sharedAxisNames([])).toBeNull()
    expect(sharedAxisNames(['µm', 'px'])).toBeNull()
  })
})
