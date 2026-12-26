import { describe, it, expect } from 'vitest'
import { overlayKey, overlayLabel, overlayChips, nextOverlayColour, addOverlay, reorderOverlays, remapOverlays,
         layerQ, sameTree, movesWithBase, skippedLine, poolImages, loadPooledLayer, pooledLabel, countQ,
         type GateOverlay, type OverlayBase } from './gateOverlays'

// expected values from the plan's definitions (a chip names only what differs; same-tree layers follow
// a rename, others don't; every layer query carries the base's ids), not from the code's output
const base: OverlayBase = { imageUid: 'tCyE8b', valueName: 'Bcells', popType: 'flow', pop: '/Kat-/cells' }
const ov = (o: Partial<GateOverlay>): GateOverlay =>
  ({ imageUid: 'tCyE8b', valueName: 'Bcells', popType: 'flow', pop: '/Kat-/cells', colour: '#111111', ...o })
const name = (uid: string) => ({ tCyE8b: 'movie 1', KDIeEx: 'movie 2' } as Record<string, string>)[uid] ?? uid

describe('overlayChips short — the legend names a population, not its path', () => {
  it('a layer of another segmentation names the leaf; two leaves that clash climb a parent', () => {
    const list = [ov({ valueName: 'newseg', pop: '/qc/OTI/s2' }), ov({ valueName: 'newseg', pop: '/qc/gBT/s2' }),
                  ov({ valueName: 'newseg', pop: '/qc/CD4' })]
    expect(overlayChips(list, base, name, undefined, { short: true }).map(c => c.label))
      .toEqual(['newseg · OTI/s2', 'newseg · gBT/s2', 'newseg · CD4'])
    // the full label (CSV, tooltip) keeps the path
    expect(overlayChips(list, base, name).map(c => c.label)[2]).toBe('newseg · /qc/CD4')
  })
  it('names the root as the picker does, and a track plot names a tracked population by its own name', () => {
    const short = (l: GateOverlay[], tracks = false) => overlayChips(l, base, name, undefined, { short: true, tracks }).map(c => c.label)
    expect(short([ov({ valueName: 'newseg', pop: 'root' })])).toEqual(['newseg · All cells'])
    expect(short([ov({ valueName: 'newseg', pop: 'root' })], true)).toEqual(['newseg · All tracks'])
    expect(short([ov({ valueName: 'newseg', pop: '/qc/OTI/_tracked' })], true)).toEqual(['newseg · OTI'])
  })
})

describe('overlayLabel — only what differs from the base', () => {
  it('a new segmentation of the same image and population', () => {
    expect(overlayLabel(ov({ valueName: 'newseg' }), base, name)).toBe('newseg')
  })
  it('another image', () => {
    expect(overlayLabel(ov({ imageUid: 'KDIeEx' }), base, name)).toBe('movie 2')
  })
  it('another segmentation and another population', () => {
    expect(overlayLabel(ov({ valueName: 'newseg', pop: '/cells' }), base, name)).toBe('newseg · /cells')
  })
  it('the population alone when nothing else differs', () => {
    expect(overlayLabel(ov({ pop: '/CD4' }), base, name)).toBe('/CD4')
    expect(overlayLabel(ov({}), base, name)).toBe('/Kat-/cells')
  })
  it('the chip carries the full path as its tip and the colour as its swatch', () => {
    const [c] = overlayChips([ov({ imageUid: 'KDIeEx', colour: '#abcdef' })], base, name)
    expect(c).toEqual({ value: 'KDIeEx|Bcells|flow|/Kat-/cells', label: 'movie 2', swatch: '#abcdef',
                        tip: 'movie 2 · Bcells · /Kat-/cells' })
  })
})

describe('the overlay list', () => {
  it('adds once per population of a tree, keeps chip order, drops a chip clicked off', () => {
    const a = ov({ valueName: 'a' }), b = ov({ valueName: 'b' })
    const l = addOverlay(addOverlay(addOverlay([], a), b), { ...a, colour: '#999999' })
    expect(l.map(o => o.valueName)).toEqual(['a', 'b'])
    expect(reorderOverlays(l, [overlayKey(b), overlayKey(a)]).map(o => o.valueName)).toEqual(['b', 'a'])
    expect(reorderOverlays(l, [overlayKey(b)]).map(o => o.valueName)).toEqual(['b'])
  })
  it('a new layer takes the first colour neither a layer nor a highlight uses', () => {
    const pal = ['#A00000', '#00b000', '#0000c0']
    expect(nextOverlayColour([], pal)).toBe('#A00000')
    expect(nextOverlayColour([ov({ colour: '#a00000' })], pal, ['#00B000'])).toBe('#0000c0')
    expect(nextOverlayColour([ov({ colour: '#a00000' }), ov({ colour: '#00b000' }), ov({ colour: '#0000c0' })], pal))
      .toBe('#A00000')
  })
  it("a rename on the base's tree moves a same-tree layer; another tree's layer is left alone", () => {
    const own = ov({ pop: '/Kat-/cells' }), seg = ov({ valueName: 'newseg', pop: '/Kat-/cells' })
    const img = ov({ imageUid: 'KDIeEx', pop: '/Kat-/cells' }), root = ov({ pop: 'root' })
    const renamed = remapOverlays([own, seg, img, root], base, p => p === '/Kat-/cells' ? '/Kat-/live' : p)
    expect(renamed.map(o => o.pop)).toEqual(['/Kat-/live', '/Kat-/cells', '/Kat-/cells', 'root'])
    expect(sameTree(own, base) && !sameTree(seg, base) && !sameTree(img, base)).toBe(true)
    // a delete drops only the same-tree layer
    expect(remapOverlays([own, seg], base, () => null).map(o => o.valueName)).toEqual(['newseg'])
  })
})

describe('layerQ', () => {
  it("asks for the layer's own ids on the base's columns and transforms, with the base as ref", () => {
    const q = new URLSearchParams(layerQ('P1', { imageUid: 'tCyE8b', valueName: 'Bcells', popType: 'flow' },
      ov({ imageUid: 'KDIeEx', valueName: 'new seg' }), 'volume', 'volume',
      { kind: 'logicle', T: 100, W: 0.5, M: 4.5, A: 0 }, { kind: 'logicle', T: 100, W: 0.5, M: 4.5, A: 0 }, true))
    expect(Object.fromEntries(['projectUid', 'imageUid', 'valueName', 'popType', 'pop', 'x', 'y', 'xt', 'xT',
                               'autoLinear', 'x0', 'refImageUid', 'refValueName', 'refPopType'].map(k => [k, q.get(k)])))
      .toEqual({ projectUid: 'P1', imageUid: 'KDIeEx', valueName: 'new seg', popType: 'flow', pop: '/Kat-/cells',
                 x: 'volume', y: 'volume', xt: 'logicle', xT: '100', autoLinear: '1', x0: '1',
                 refImageUid: 'tCyE8b', refValueName: 'Bcells', refPopType: 'flow' })
  })
})

describe('skippedLine', () => {
  it('names each layer and its reason', () => {
    expect(skippedLine([{ label: 'movie 2', reason: 'channels don’t match' }, { label: 'x', reason: 'y' }]))
      .toBe('movie 2: channels don’t match · x: y')
  })
})

// P2 — a layer pooled over every image with one attribute value (decisions 7, 8)
describe('pooled layers', () => {
  const mertk = ov({ imageUid: '', attr: { name: 'genotype', value: 'MERTK' } })
  const images = [{ uid: 'a', attr: { genotype: 'MERTK' } }, { uid: 'b', attr: { genotype: 'WT' } },
                  { uid: 'c', attr: { genotype: 'MERTK' } }, { uid: 'd' }]

  it('takes the images of the attribute group, by the attrGroupsOf rule', () => {
    expect(poolImages(images, { name: 'genotype', value: 'MERTK' })).toEqual(['a', 'c'])
    expect(poolImages(images, { name: 'genotype', value: 'KO' })).toEqual([])
  })
  it('is named by the value, is never the base tree, and says what it drew', () => {
    expect(overlayLabel(mertk, base, name)).toBe('MERTK')
    expect(sameTree(mertk, { ...base, imageUid: '' })).toBe(false)
    // ...but a gate edit on a tree of its segmentation and pop type can move it (the base may be one of its images)
    expect(movesWithBase(mertk, { ...base, imageUid: '' })).toBe(true)
    expect(movesWithBase(mertk, { ...base, valueName: 'other' })).toBe(false)
    expect(movesWithBase(mertk, { ...base, popType: 'live' })).toBe(false)
    expect(overlayKey(mertk)).toBe('genotype=MERTK|Bcells|flow|/Kat-/cells')
    const [c] = overlayChips([mertk], base, name, () => ({ images: 4, each: 1203, total: 4812 }))
    expect(c.label).toBe('MERTK · 4 images × 1,203')
    expect(c.tip).toBe('all images where genotype = MERTK · Bcells · /Kat-/cells')
    expect(pooledLabel({ images: 1, each: null, total: 5210 })).toBe('1 image, 5,210 cells')
  })
  it('equal cells: every image read at the smallest non-empty count, concatenated; a failure named', async () => {
    const counts: Record<string, number> = { a: 50, b: 7, c: 0, d: 20 }
    const asked: [string, number][] = []
    const r = await loadPooledLayer(['a', 'b', 'c', 'd', 'x'], true, {
      count: async u => { if (!(u in counts)) throw new Error(`no ${u}`); return counts[u] },
      points: async (u, cap) => { asked.push([u, cap]); return new Float32Array(2 * Math.min(cap || counts[u], counts[u])).fill(1) },
    }, e => (e as Error).message)
    expect(asked).toEqual([['a', 7], ['b', 7], ['d', 7]])            // the empty image sets no cap
    expect(r.points.length).toBe(2 * 21)
    expect(r.info).toEqual({ images: 3, each: 7, total: 21 })
    expect(r.failed).toEqual([{ uid: 'x', reason: 'no x' }])
  })
  it('all cells: no cap', async () => {
    const r = await loadPooledLayer(['a', 'b'], false, {
      count: async () => 5, points: async (_u, cap) => { expect(cap).toBe(0); return new Float32Array(10) },
    }, String)
    expect(r.info).toEqual({ images: 2, each: null, total: 10 })
  })
  it("one image's read asks for its own ids, the cap, and the base as ref; its count asks the stats route", () => {
    const q = new URLSearchParams(layerQ('P1', { imageUid: 'tCyE8b', valueName: 'Bcells', popType: 'flow' }, mertk,
      'volume', 'area', { kind: 'linear' }, { kind: 'linear' }, true, { imageUid: 'c', cap: 7 }))
    expect([q.get('imageUid'), q.get('cap'), q.get('refImageUid')]).toEqual(['c', '7', 'tCyE8b'])
    expect(new URLSearchParams(layerQ('P1', { imageUid: 'tCyE8b', valueName: 'Bcells', popType: 'flow' }, mertk,
      'volume', 'area', { kind: 'linear' }, { kind: 'linear' }, true, { imageUid: 'c', cap: 0 })).has('cap')).toBe(false)
    const c = new URLSearchParams(countQ('P1', 'c', mertk))
    expect([c.get('imageUid'), c.get('valueName'), c.get('popType'), c.get('pop')]).toEqual(['c', 'Bcells', 'flow', '/Kat-/cells'])
  })
})
