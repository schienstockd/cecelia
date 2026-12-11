import { describe, it, expect } from 'vitest'
import { flowRows, flowCount, splitPlaces } from './flowRail'
import { NAV_GROUPS, ICON_ROW_ROUTES, PLACE_ROUTES, placeItems, withoutPlaces } from '../lib/navGroups'
import { WRITTEN_RECIPES, writtenRecipe } from './setRecipe'
import { stepRoute } from './guideMap'

const at = '2026-12-09T10:00:00'
const ran = (...funs: string[]) => funs.map(fun => ({ fun, at }))

describe('flowRows — folding', () => {
  it('puts every routed step of every recipe in exactly one row', () => {
    for (const r of WRITTEN_RECIPES) {
      const rows = flowRows(r, [])
      const routed = r.steps.filter(s => stepRoute(s)).length
      expect(rows.flatMap(x => x.steps).length, r.id).toBe(routed)
    }
  })
  it('never shows the same page in two rows in a row', () => {
    for (const r of WRITTEN_RECIPES) {
      const routes = flowRows(r, []).map(x => x.route)
      routes.slice(1).forEach((p, i) => expect(p, r.id).not.toBe(routes[i]))
    }
  })
  it('labels a row with its sidebar page name', () => {
    const rows = flowRows(writtenRecipe('intravital-timelapse')!, [])
    expect(rows.find(x => x.route === '/cleanup')?.label).toBe('Cleanup')
    expect(rows.find(x => x.route === '/gate')?.label).toBe('Gate')
  })
  it('folds drift and AF into one Cleanup row, AF optional', () => {
    const rows = flowRows(writtenRecipe('intravital-timelapse')!, [])
    const cleanup = rows.filter(x => x.route === '/cleanup')
    expect(cleanup).toHaveLength(1)
    expect(cleanup[0].steps.map(s => !!s.step.optional)).toEqual([false, true])
    expect(cleanup[0].optional).toBe(false)
  })
  it('hangs the dim-movie fork under Segment, so Segment shows once', () => {
    const rows = flowRows(writtenRecipe('intravital-timelapse')!, [])
    expect(rows.filter(x => x.route === '/segment')).toHaveLength(1)
    const seg = rows.find(x => x.route === '/segment')!
    expect(seg.steps.map(s => s.route)).toEqual(['/segment', '/model-training', '/segment'])
  })
})

describe('flowRows — coverage and next', () => {
  const r = writtenRecipe('intravital-timelapse')!
  const base = { filepaths: { default: 'x.ome.zarr' } }
  const images = [
    { ...base, labels: { cyto: ['a'] }, runLog: ran('cleanupImages.driftCorrect') },
    { ...base, labels: { cyto: ['a'] }, runLog: ran('cleanupImages.driftCorrect') },
    { ...base, runLog: ran('cleanupImages.driftCorrect') },
  ]
  const rows = flowRows(r, images)
  const row = (p: string) => rows.find(x => x.route === p)!

  it('counts images per page, from state or the run log', () => {
    expect(row('/manage-images')).toMatchObject({ done: 3, status: 'all' })
    expect(row('/cleanup')).toMatchObject({ done: 3, status: 'all' })
    expect(flowCount(row('/segment'))).toBe('2/3')
    expect(row('/segment').status).toBe('some')
    expect(row('/track').status).toBe('none')
  })
  it('counts tracks from the image, not the run log (a migrated project has no tracking entry)', () => {
    const migrated = flowRows(r, [{ trackValueNames: ['cyto'] }, {}])
    expect(flowCount(migrated.find(x => x.route === '/track')!)).toBe('1/2')
  })
  it('counts Gate from the stored cell gates on each image (`gatedValueNames`), not a run', () => {
    expect(row('/gate')).toMatchObject({ done: 0, status: 'none' })
    const gated = flowRows(r, [{ gatedValueNames: ['cyto'] }, { gatedValueNames: [] }, {}])
    expect(flowCount(gated.find(x => x.route === '/gate')!)).toBe('1/3')
  })
  it('marks exactly one row next: the part-done one', () => {
    expect(rows.filter(x => x.next).map(x => x.route)).toEqual(['/segment'])
  })
  it('marks an untouched optional row optional, with no count', () => {
    const train = row('/model-training')
    expect(train.optional).toBe(true)
    expect(train.status).toBe('optional')
    expect(flowCount(train)).toBe('')
  })
  it('marks exactly one row next for every recipe on an empty set', () => {
    for (const rr of WRITTEN_RECIPES) expect(flowRows(rr, []).filter(x => x.next), rr.id).toHaveLength(1)
  })
})

describe('flowRows — the function a row opens on (decision F)', () => {
  const r = writtenRecipe('intravital-timelapse')!
  const cleanup = (images: Parameters<typeof flowRows>[1]) => flowRows(r, images).find(x => x.route === '/cleanup')!

  it('opens on the first required step not yet run on every image', () => {
    expect(cleanup([{ runLog: [] }]).fn?.funName).toBe('cleanupImages.driftCorrect')
  })
  it('moves on to the optional step once the required one is done everywhere', () => {
    const row = cleanup([{ runLog: ran('cleanupImages.driftCorrect') }, { runLog: ran('cleanupImages.driftCorrect') }])
    expect(row.fn?.funName).not.toBe('cleanupImages.driftCorrect')
    expect(row.fn).not.toBeNull()
  })
  it('stays on the required step while one image still lacks it', () => {
    const row = cleanup([{ runLog: ran('cleanupImages.driftCorrect') }, { runLog: [] }])
    expect(row.fn?.funName).toBe('cleanupImages.driftCorrect')
  })
  it('never opens a page on a function from another page (the flow model under Segment)', () => {
    for (const rec of WRITTEN_RECIPES) for (const row of flowRows(rec, [])) {
      if (!row.fn) continue
      expect(row.steps.some(s => s.route === row.route && s.fn?.funName === row.fn!.funName), `${rec.id} ${row.route}`).toBe(true)
    }
  })
})

describe('Metadata', () => {
  it('has no count: a pixel size (even the 1 µm/px import default) is no sign it was checked', () => {
    const rows = flowRows(writtenRecipe('intravital-timelapse')!, [{ physicalSizeX: 1, physicalSizeY: 1 } as never])
    expect(rows.find(x => x.route === '/metadata')).toMatchObject({ done: null, status: 'unknown' })
  })
})

describe('flowCount', () => {
  it('shows n/N only while a row is part-done or not started; done everywhere = the dot alone', () => {
    const rows = flowRows(writtenRecipe('intravital-timelapse')!, [{ filepaths: { default: 'x' } }, { filepaths: { default: 'x' } }])
    expect(flowCount(rows.find(x => x.route === '/manage-images')!)).toBe('')
    expect(flowCount(rows.find(x => x.route === '/track')!)).toBe('0/2')
  })
})

describe('places (the icon row)', () => {
  it('every place is a real sidebar page', () => {
    expect(placeItems(NAV_GROUPS).map(i => i.to)).toEqual([...ICON_ROW_ROUTES])
    expect(PLACE_ROUTES).toContain('/tasks')
  })
  it('the page list never repeats a place or a rail row', () => {
    const shown = withoutPlaces(NAV_GROUPS, new Set(['/segment'])).flatMap(g => g.items.map(i => i.to))
    for (const p of PLACE_ROUTES) expect(shown).not.toContain(p)
    expect(shown).not.toContain('/segment')
    expect(shown).toContain('/gate')
  })
  it('keeps places off the rail, and moves "next" to the place when the set is at the board', () => {
    for (const r of WRITTEN_RECIPES) {
      const { steps } = splitPlaces(flowRows(r, []))
      for (const s of steps) expect(PLACE_ROUTES, r.id).not.toContain(s.route)
    }
    const rows = flowRows(writtenRecipe('intravital-timelapse')!, [])
    const board = rows.find(x => x.route === '/analysis')
    if (board) {
      const fake = rows.map(x => ({ ...x, next: x === board }))
      expect(splitPlaces(fake)).toMatchObject({ nextPlace: '/analysis' })
      expect(splitPlaces(fake).steps.some(x => x.next)).toBe(false)
    }
  })
})
