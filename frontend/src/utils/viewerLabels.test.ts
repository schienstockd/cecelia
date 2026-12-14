import { describe, it, expect } from 'vitest'
import { hslCssToRgb, labelPaletteBytes, widenLabelSlab, labelBpv, maskStoreFor, maskStoreQuery, maskSlotVn, LABEL_PALETTE_N,
         drawnMaskVn, landscapeLabelsVn, shownLabelFiles,
         PICK_BITSET_CAPACITY, PICK_BITSET_WORDS, PICK_BUFFER_WORDS, PICK_BUFFER_BYTES,
         packPickBuffer, pickBufferHas, pickBufferFocus, emptyPickBuffer,
         pickBufferWgsl } from './viewerLabels'
import { slabUrl, slabShapeError, type ViewerMeta } from './volumeViewer'
import { distinctColors } from '../plots/plot'

describe('hslCssToRgb', () => {
  it('matches the CSS Color 4 reference at the primaries', () => {
    expect(hslCssToRgb('hsl(0 100% 50%)')).toEqual([255, 0, 0])
    expect(hslCssToRgb('hsl(120 100% 50%)')).toEqual([0, 255, 0])
    expect(hslCssToRgb('hsl(240 100% 50%)')).toEqual([0, 0, 255])
    expect(hslCssToRgb('hsl(0 0% 50%)')).toEqual([128, 128, 128])
  })
  it('reads every colour distinctColors emits', () => {
    for (const css of distinctColors(LABEL_PALETTE_N)) expect(() => hslCssToRgb(css)).not.toThrow()
  })
  // Black would render as "this cell has no mask" — a wrong answer that looks like a real one.
  it('throws rather than returning black on anything else', () => {
    expect(() => hslCssToRgb('#ff0000')).toThrow()
    expect(() => hslCssToRgb('rgb(1,2,3)')).toThrow()
  })
})

describe('labelPaletteBytes', () => {
  it('is one opaque rgba row', () => {
    const b = labelPaletteBytes()
    expect(b.length).toBe(LABEL_PALETTE_N * 4)
    for (let i = 3; i < b.length; i += 4) expect(b[i]).toBe(255)
  })
  // The property the whole palette is chosen for: segmentation gives touching cells near-consecutive
  // ids, so consecutive ROWS have to be far apart in colour, not merely different.
  it('puts consecutive rows far apart in colour', () => {
    const b = labelPaletteBytes()
    for (let i = 0; i < 8; i++) {
      const d = Math.abs(b[i * 4] - b[i * 4 + 4]) + Math.abs(b[i * 4 + 1] - b[i * 4 + 5]) +
                Math.abs(b[i * 4 + 2] - b[i * 4 + 6])
      expect(d).toBeGreaterThan(80)
    }
  })
})

describe('widenLabelSlab', () => {
  it('hands a UInt32 slab straight through', () => {
    const buf = Uint32Array.from([1, 2, 4_000_000_000]).buffer
    expect(widenLabelSlab(buf, 4)).toBe(buf)
  })
  it('widens a narrower store rather than rendering it at half width', () => {
    const src = Uint16Array.from([0, 1, 65535]).buffer
    expect([...new Uint32Array(widenLabelSlab(src, 2))]).toEqual([0, 1, 65535])
    expect([...new Uint32Array(widenLabelSlab(Uint8Array.from([0, 7]).buffer, 1))]).toEqual([0, 7])
  })
  it('refuses a width that is not a label width', () => {
    expect(() => widenLabelSlab(new ArrayBuffer(8), 8)).toThrow(/bytes per voxel/)
  })
})

describe('labelBpv', () => {
  it('reads the header, and falls back to what every real store is', () => {
    expect(labelBpv('4')).toBe(4)
    expect(labelBpv('2')).toBe(2)
    expect(labelBpv(null)).toBe(4)
    expect(labelBpv('nonsense')).toBe(4)
  })
})

const META = { nX: 4, nY: 3, nZ: 2, nT: 5, nC: 2, bytesPerVoxel: 2,
               voxelUm: [1, 1, 1], channels: [] } as unknown as ViewerMeta

describe('the mask rides the image route', () => {
  it('adds `labels` and keeps the plane selection', () => {
    const u = slabUrl({ projectUid: 'p', imageUid: 'i', t: 3, c: 0, z: 5, zTo: 8, labels: 'base' })
    expect(u).toContain('labels=base')
    expect(u).toContain('z=5')
    expect(u).toContain('zTo=8')
  })
  it('omits it entirely for an image slab', () => {
    expect(slabUrl({ projectUid: 'p', imageUid: 'i', t: 0, c: 0 })).not.toContain('labels')
  })
  // Same geometry, different dtype — so the shape half of the guard is the same question and the
  // length half is not. Without the override every mask would read as "truncated".
  it('guards the mask at ITS bytes per voxel', () => {
    const bytes = 4 * 3 * 2 * 4
    expect(slabShapeError('2,3,4', bytes, META, 2, 4)).toBeNull()
    expect(slabShapeError('2,3,4', bytes, META, 2)).toMatch(/bytes, expected/)
    expect(slabShapeError('1,3,4', bytes, META, 2, 4)).toMatch(/but 2x3x4 was asked for/)
  })
})

describe('shownLabelFiles', () => {
  it('every file the segmentation has, less the ones turned off, in the server order', () => {
    expect(shownLabelFiles('cells', ['halo', 'nuc'], new Set(), undefined)).toEqual(['halo', 'nuc'])
    expect(shownLabelFiles('cells', ['halo', 'nuc'], new Set(['halo']), undefined)).toEqual(['nuc'])
    expect(shownLabelFiles('cells', undefined, new Set(), undefined)).toEqual([])
  })
  it('none without a mask, or for a preview / live store', () => {
    expect(shownLabelFiles('', ['halo'], new Set(), undefined)).toEqual([])
    expect(shownLabelFiles('cells', ['halo'], new Set(), 'preview')).toEqual([])
    expect(shownLabelFiles('cells', ['halo'], new Set(), 'live')).toEqual([])
  })
})

describe('pick buffer', () => {
  it('sizes for the documented ceiling', () => {
    expect(PICK_BITSET_CAPACITY).toBe(65_536)
    expect(PICK_BITSET_WORDS).toBe(PICK_BITSET_CAPACITY / 32)
    expect(PICK_BUFFER_WORDS).toBe(PICK_BITSET_WORDS + 4)
    expect(PICK_BUFFER_BYTES).toBe(PICK_BUFFER_WORDS * 4)
    expect(emptyPickBuffer().length).toBe(PICK_BUFFER_WORDS)
    expect(pickBufferFocus(emptyPickBuffer())).toBe(0)
  })
  it('sets exactly the ids given, absorbs duplicates', () => {
    const buf = packPickBuffer([1, 5, 5, 100, 1000])
    expect(pickBufferHas(buf, 1)).toBe(true)
    expect(pickBufferHas(buf, 5)).toBe(true)
    expect(pickBufferHas(buf, 100)).toBe(true)
    expect(pickBufferHas(buf, 1000)).toBe(true)
    expect(pickBufferHas(buf, 2)).toBe(false)
    expect(pickBufferHas(buf, 99)).toBe(false)
    expect(pickBufferHas(buf, 999)).toBe(false)
  })
  it('drops 0, negatives and NaN silently — 0 is the background', () => {
    const buf = packPickBuffer([0, -1, NaN, 3])
    expect(pickBufferHas(buf, 0)).toBe(false)
    expect(pickBufferHas(buf, 3)).toBe(true)
  })
  it('drops ids at or above the ceiling — grow the buffer to accept them', () => {
    const buf = packPickBuffer([PICK_BITSET_CAPACITY, PICK_BITSET_CAPACITY + 1, 42])
    expect(pickBufferHas(buf, 42)).toBe(true)
    expect(pickBufferHas(buf, PICK_BITSET_CAPACITY)).toBe(false)
  })
  it('carries focus id in the header even when it is not in the pick set', () => {
    // Typical Review: focus is the ONE label the pager sits on; pick set is the working set.
    const buf = packPickBuffer([1, 2, 3], { focusId: 42, contourPx: 2 })
    expect(pickBufferFocus(buf)).toBe(42)
    expect(pickBufferHas(buf, 42)).toBe(false)
    expect(pickBufferHas(buf, 1)).toBe(true)
  })
  it('rejects a focus id outside the id range', () => {
    expect(pickBufferFocus(packPickBuffer([], { focusId: 0 }))).toBe(0)
    expect(pickBufferFocus(packPickBuffer([], { focusId: -1 }))).toBe(0)
    expect(pickBufferFocus(packPickBuffer([], { focusId: PICK_BITSET_CAPACITY }))).toBe(0)
  })
  it('the WGSL snippet stamps the caller-supplied binding number', () => {
    const s = pickBufferWgsl(7)
    expect(s).toContain('@binding(7)')
    expect(s).toContain('array<u32, ' + PICK_BITSET_WORDS + '>')
    expect(s).toContain('fn labInPick')
    expect(s).toContain('fn labIsFocus')
    expect(s).toContain('fn labPickContourPx')
  })
})

// The capture legend and the landscape segCount name the mask ON SCREEN — not the ticked store a
// preview or live mask covers, and nothing while the mask eye is off.
describe('drawnMaskVn', () => {
  it('is the mask slot, or nothing when its eye is off', () => {
    expect(drawnMaskVn('flowKat', false)).toBe('flowKat')
    expect(drawnMaskVn('flowKat', true)).toBe('')
    expect(drawnMaskVn('', false)).toBe('')
  })
})

describe('landscapeLabelsVn', () => {
  it('counts the drawn durable store', () => {
    expect(landscapeLabelsVn('default', false, '', '')).toBe('default')
  })
  it('counts nothing with the mask eye off', () => {
    expect(landscapeLabelsVn('default', true, '', '')).toBe('')
  })
  it('counts nothing while a preview or live store is drawn — no label_props, and the ticked one is covered', () => {
    expect(landscapeLabelsVn('flowKat', false, 'flowKat', '')).toBe('')
    expect(landscapeLabelsVn('runVn', false, '', 'runVn')).toBe('')
  })
})

describe('maskStoreFor', () => {
  it('a preview wins over a live store of the same name; anything else is the durable store', () => {
    expect(maskStoreFor('cells', 'cells', 'cells')).toBe('preview')
    expect(maskStoreFor('cells', '', 'cells')).toBe('live')
    expect(maskStoreFor('cells', 'nuc', 'nuc')).toBeUndefined()
    expect(maskStoreFor('', '', '')).toBeUndefined()
  })
})

describe('the mask slot with a scratch layer (SCRATCH_VIEWS_PLAN Decision 5)', () => {
  it('ranks a task preview, then a watched run, then the scratch layer, then the ticked mask', () => {
    expect(maskSlotVn('prev', 'run', 'blobs', 'cells')).toBe('prev')
    expect(maskSlotVn('', 'run', 'blobs', 'cells')).toBe('run')
    expect(maskSlotVn('', '', 'blobs', 'cells')).toBe('blobs')
    expect(maskSlotVn('', '', '', 'cells')).toBe('cells')     // closing the layer gives the ticked mask back
  })
  it('reads the scratch store only while the layer holds the slot, whatever segmentation shares its name', () => {
    // a layer named like a segmentation: in the slot it is the scratch store …
    expect(maskStoreFor('cells', '', '', 'cells')).toBe('scratch')
    // … under a preview or a watched run it is nobody's store, so the ticked `cells` stays the durable one
    expect(maskStoreFor('cells', 'nuc', '', 'cells')).toBeUndefined()
    expect(maskStoreFor('cells', '', 'nuc', 'cells')).toBeUndefined()
    expect(maskStoreFor('cells', 'cells', '', 'cells')).toBe('preview')
    expect(maskStoreFor('other', '', '', 'cells')).toBeUndefined()
    expect(maskStoreFor('', '', '', '')).toBeUndefined()
  })
  it('sends the session and the layer stamp, and no derived files', () => {
    expect(maskStoreQuery('scratch', 9, undefined, '20261215-0930-ef56')).toEqual({
      preview: false, previewId: undefined, live: false, liveId: undefined, scratch: '20261215-0930-ef56', scratchId: 9 })
    expect(maskStoreQuery('live', 4, undefined, 'sess')).not.toHaveProperty('scratch')
    expect(shownLabelFiles('cells', ['halo'], new Set(), 'scratch')).toEqual([])
    const u = new URL(slabUrl({ projectUid: 'P', imageUid: 'I', t: 0, c: 0, labels: 'cells', labelFiles: ['halo'],
                                ...maskStoreQuery('scratch', 9, undefined, 'sess') }), 'http://x')
    expect([u.searchParams.get('scratch'), u.searchParams.get('_sv'), u.searchParams.get('files')]).toEqual(['sess', '9', null])
    // a mask-only mode: no labels, no flag
    expect(slabUrl({ projectUid: 'P', imageUid: 'I', t: 0, c: 0, scratch: 'sess' })).not.toContain('scratch=')
  })
})

describe('maskStoreQuery', () => {
  it('points a labels read at the store, its stamp as the cache-buster', () => {
    expect(maskStoreQuery('preview', 3)).toEqual({ preview: true, previewId: 3, live: false, liveId: undefined })
    expect(maskStoreQuery('live', 4)).toEqual({ preview: false, previewId: undefined, live: true, liveId: 4 })
    expect(maskStoreQuery(undefined, 5)).toEqual({ preview: false, previewId: undefined, live: false, liveId: undefined })
    // the run's start rides only on a live read — a durable or preview store has no run to date
    expect(maskStoreQuery('live', 4, '2026-10-11T03:10:43Z').liveSince).toBe('2026-10-11T03:10:43Z')
    expect(maskStoreQuery('preview', 3, '2026-10-11T03:10:43Z')).not.toHaveProperty('liveSince')
    expect(maskStoreQuery(undefined, 5, '2026-10-11T03:10:43Z')).not.toHaveProperty('liveSince')
  })
})
