import { describe, it, expect } from 'vitest'
import { overlayKey, overlayLabel, overlayChips, nextOverlayColour, addOverlay, reorderOverlays, remapOverlays,
         layerQ, sameTree, skippedLine, type GateOverlay, type OverlayBase } from './gateOverlays'

// expected values from the plan's definitions (a chip names only what differs; same-tree layers follow
// a rename, others don't; every layer query carries the base's ids), not from the code's output
const base: OverlayBase = { imageUid: 'tCyE8b', valueName: 'Bcells', popType: 'flow', pop: '/Kat-/cells' }
const ov = (o: Partial<GateOverlay>): GateOverlay =>
  ({ imageUid: 'tCyE8b', valueName: 'Bcells', popType: 'flow', pop: '/Kat-/cells', colour: '#111111', ...o })
const name = (uid: string) => ({ tCyE8b: 'movie 1', KDIeEx: 'movie 2' } as Record<string, string>)[uid] ?? uid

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
