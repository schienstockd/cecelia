// Population positions in a real browser: the map fills its panel at the image's own shape. Before
// this, the tile box took the image's aspect but the scatter inside drew its dots as a SQUARE off the
// tile width, plus fixed axis padding — so a portrait image left ~100 px blank under the plot and its
// y axis squashed (x and y µm drawn at different scales). Both are measured here, on the real CSS.
import { afterEach, describe, expect, it, vi } from 'vitest'
import { h, reactive } from 'vue'
import PopPositionsView from './PopPositionsView.vue'
import { frames, mountInto } from '../../test/browser/mount'

const rect = (el: Element) => el.getBoundingClientRect()

/** Serve `/api/plots/pop-positions` for one image with these extents (µm). */
function serve(ext: { xMin: number; xMax: number; yMin: number; yMax: number }) {
  const meta = {
    n: 3, unit: 'µm', extents: ext, frames: [0, 0],
    xTicks: [{ pos: ext.xMin, label: String(ext.xMin) }, { pos: ext.xMax, label: String(ext.xMax) }],
    yTicks: [{ pos: ext.yMin, label: String(ext.yMin) }, { pos: ext.yMax, label: String(ext.yMax) }],
  }
  // [x, y, t, popIdx] per cell
  const data = new Float32Array([ext.xMin, ext.yMin, 0, -1, ext.xMax, ext.yMax, 0, -1,
                                 (ext.xMin + ext.xMax) / 2, (ext.yMin + ext.yMax) / 2, 0, -1])
  vi.stubGlobal('fetch', vi.fn(async (url: string) => String(url).includes('meta=1')
    ? new Response(JSON.stringify(meta), { headers: { 'Content-Type': 'application/json' } })
    : new Response(data.buffer)))
}

async function settle(host: HTMLElement) {
  for (let i = 0; i < 40 && !host.querySelector('.ppv-plot'); i++) await new Promise(r => setTimeout(r, 25))
  await frames(4)
}

function mount(w: number, hgt: number, imageUids = ['img1']) {
  return mountInto({ render: () => h('div', { style: `width:${w}px;height:${hgt}px;display:flex;flex-direction:column` },
    [h(PopPositionsView, { projectUid: 'p', imageUids, setUid: null, state: {} })]) })
}

afterEach(() => vi.unstubAllGlobals())

describe('PopPositionsView fit', () => {
  for (const [name, ext] of [
    ['portrait', { xMin: 0, xMax: 5600, yMin: 0, yMax: 6500 }],
    ['landscape', { xMin: 0, xMax: 6500, yMin: 0, yMax: 4000 }],
  ] as const) {
    it(`${name}: the dots keep the image's shape (equal µm scale on x and y)`, async () => {
      serve(ext)
      const host = mount(460, 420)
      await settle(host)
      const dots = rect(host.querySelector('.panel-plot')!)
      expect(dots.width / dots.height).toBeCloseTo((ext.xMax - ext.xMin) / (ext.yMax - ext.yMin), 1)
    })

    it(`${name}: no blank band — the plot reaches the panel along its tight axis`, async () => {
      serve(ext)
      const host = mount(460, 420)
      await settle(host)
      const grid = rect(host.querySelector('.ppv-grid')!)
      const cap = rect(host.querySelector('.plot-capture')!)
      // the capture (dots + axis room) fills the grid on one axis and fits inside it on the other
      const slackW = grid.width - cap.width, slackH = grid.height - cap.height
      expect(Math.min(slackW, slackH)).toBeLessThan(2)
      expect(slackW).toBeGreaterThan(-1)
      expect(slackH).toBeGreaterThan(-1)
      // and the capture is exactly the tile box it was sized for — nothing drawn outside or short of it
      const tile = rect(host.querySelector('.ppv-plot')!)
      expect(cap.height).toBeCloseTo(tile.height, 0)
    })
  }

  it('several images (compact tiles): each map keeps its shape and fills its tile', async () => {
    serve({ xMin: 0, xMax: 5600, yMin: 0, yMax: 6500 })
    const host = mount(700, 420, ['a', 'b'])
    await settle(host)
    const caps = [...host.querySelectorAll('.plot-capture')], tiles = [...host.querySelectorAll('.ppv-plot')]
    expect(caps.length).toBe(2)
    caps.forEach((c, i) => {
      expect(rect(c).height).toBeCloseTo(rect(tiles[i]!).height, 0)
      const d = rect(c.querySelector('.panel-plot')!)
      expect(d.width / d.height).toBeCloseTo(5600 / 6500, 1)
    })
  })

  it('several images: the axis names once under and left of the grid, none on the tiles', async () => {
    serve({ xMin: 0, xMax: 5600, yMin: 0, yMax: 6500 })
    const host = mount(700, 420, ['a', 'b', 'c'])
    await settle(host)
    expect(host.querySelectorAll('.plot-capture .axis-x, .plot-capture .axis-y').length).toBe(0)
    const xs = host.querySelectorAll('.ppv-axis-x'), ys = host.querySelectorAll('.ppv-axis-y')
    expect([xs.length, ys.length]).toEqual([1, 1])
    expect(xs[0]!.textContent).toBe('X (µm)')
    expect(ys[0]!.textContent).toBe('Y (µm)')
    const grid = rect(host.querySelector('.ppv-grid')!), x = rect(xs[0]!), y = rect(ys[0]!)
    expect(x.top).toBeGreaterThanOrEqual(grid.bottom - 1)                 // under the grid
    expect(y.right).toBeLessThanOrEqual(grid.left + 1)                   // left of it
    expect(y.height).toBeGreaterThan(y.width)                            // reads up the side
    // the padding the names took goes to the maps: each still keeps its shape and fills its tile
    const caps = [...host.querySelectorAll('.plot-capture')], tiles = [...host.querySelectorAll('.ppv-plot')]
    caps.forEach((c, i) => {
      expect(rect(c).height).toBeCloseTo(rect(tiles[i]!).height, 0)
      expect(rect(c).width).toBeCloseTo(rect(tiles[i]!).width, 0)
      const d = rect(c.querySelector('.panel-plot')!)
      expect(d.width / d.height).toBeCloseTo(5600 / 6500, 1)
    })
  })

  it('one image: its own axis names, no shared ones', async () => {
    serve({ xMin: 0, xMax: 5600, yMin: 0, yMax: 6500 })
    const host = mount(460, 420)
    await settle(host)
    expect(host.querySelectorAll('.ppv-axis').length).toBe(0)
    expect(host.querySelector('.plot-capture .axis-x')!.textContent).toBe('X (µm)')
  })
})

// Play: the button by the frame slider steps through the frames in a loop, holds while the cells are
// being refetched (nothing advances past data that has not landed), and is gone with All frames on.
describe('PopPositionsView play', () => {
  const ext = { xMin: 0, xMax: 100, yMin: 0, yMax: 100 }
  const meta = { n: 3, unit: 'µm', extents: ext, frames: [0, 2],
                 xTicks: [{ pos: 0, label: '0' }], yTicks: [{ pos: 0, label: '0' }] }
  // [x, y, t, popIdx, value] — one cell in each of frames 0, 1, 2
  const data = new Float32Array([10, 10, 0, -1, NaN, 50, 50, 1, -1, NaN, 90, 90, 2, -1, NaN])
  let hold: Promise<void> = Promise.resolve()
  function servePlay() {
    vi.stubGlobal('fetch', vi.fn(async (url: string) => {
      if (String(url).includes('colourBy=')) await hold
      return String(url).includes('meta=1')
        ? new Response(JSON.stringify(meta), { headers: { 'Content-Type': 'application/json' } })
        : new Response(data.buffer.slice(0))
    }))
  }
  const sleep = (ms: number) => new Promise(r => setTimeout(r, ms))
  const readout = (host: HTMLElement) => host.querySelector('.ppv-frame .cc-fs-xs')!.textContent!.trim()
  const playBtn = (host: HTMLElement) => host.querySelector<HTMLButtonElement>('.ppv-frame button')

  function mountState(state: Record<string, unknown>) {
    return mountInto({ render: () => h('div', { style: 'width:460px;height:420px;display:flex;flex-direction:column' },
      [h(PopPositionsView, { projectUid: 'p', imageUids: ['img1'], setUid: null, state })]) })
  }

  it('steps through the frames in a loop and pauses', async () => {
    servePlay()
    const host = mountState(reactive({}))
    await settle(host)
    expect(readout(host)).toBe('t 0')
    playBtn(host)!.click()
    const seen = new Set<string>()
    for (let i = 0; i < 20 && seen.size < 3; i++) { await sleep(100); seen.add(readout(host)) }
    expect([...seen].sort()).toEqual(['t 0', 't 1', 't 2'])
    playBtn(host)!.click()
    const at = readout(host)
    await sleep(500)
    expect(readout(host)).toBe(at)
  })

  it('holds on a frame while the cells are refetched', async () => {
    servePlay()
    const state = reactive<Record<string, unknown>>({})
    const host = mountState(state)
    await settle(host)
    let release!: () => void
    hold = new Promise(r => { release = r })
    state.colourBy = 'area'          // a cell column: refetches, held until released
    playBtn(host)!.click()
    const seen = new Set<string>()
    for (let i = 0; i < 7; i++) { await sleep(100); seen.add(readout(host)) }
    expect([...seen]).toEqual(['t 0'])
    release()
    hold = Promise.resolve()
    let moved = false
    for (let i = 0; i < 20 && !moved; i++) { await sleep(100); moved = readout(host) !== 't 0' }
    expect(moved).toBe(true)
  })

  it('no play button with All frames on', async () => {
    servePlay()
    const host = mountState(reactive({ frame: null }))
    await settle(host)
    expect(host.querySelector('.ppv-frame')).toBeNull()
    expect(host.querySelector('[aria-label="Play"]')).toBeNull()
  })
})

// A population whose NAME holds a comma ("Lymphoid, mixed (AF)") must reach the server as one. The
// populations go as one comma-separated `pops` param the server splits (`_query_list`,
// api/src/routes/helpers.jl); an unescaped comma split it into two tokens that resolve to nothing, and
// the tile read "No cells to show".
describe('PopPositionsView population names with a comma', () => {
  // the server's `_query_list` + `_query_item`: split on `,`, trim, drop empties, `%2C` → `,`, `%25` → `%`
  const serverList = (v: string | null) => (v ?? '').split(',').map(x => x.trim()).filter(Boolean)
    .map(x => x.replace(/%(2C|25)/gi, m => (m.toUpperCase() === '%2C' ? ',' : '%')))
  const POPS = ['clust~/Lymphoid, mixed (AF)', 'clust~/Stromal (AF)']
  const ext = { xMin: 0, xMax: 10, yMin: 0, yMax: 10 }

  it('"Lymphoid, mixed (AF)" reaches the server as one population and its cells show', async () => {
    const seen: string[][] = []
    // as the server answers: cells only when every token names a real population (one that resolves
    // to nothing adds no segmentation → n = 0)
    vi.stubGlobal('fetch', vi.fn(async (url: string) => {
      const u = new URL(String(url), location.origin)
      if (u.pathname !== '/api/plots/pop-positions')
        return new Response('[]', { headers: { 'Content-Type': 'application/json' } })
      const toks = serverList(u.searchParams.get('pops'))
      seen.push(toks)
      const n = toks.length && toks.every(t => POPS.includes(t)) ? 2 : 0
      return u.searchParams.get('meta') === '1'
        ? new Response(JSON.stringify({ n, unit: 'px', extents: ext, frames: [0, 0],
                                        xTicks: [{ pos: 0, label: '0' }], yTicks: [{ pos: 0, label: '0' }] }),
                       { headers: { 'Content-Type': 'application/json' } })
        : new Response(new Float32Array([1, 1, 0, 0, NaN, 5, 5, 0, 1, NaN]).buffer)
    }))
    const host = mountInto({ render: () => h('div', { style: 'width:460px;height:420px;display:flex;flex-direction:column' },
      [h(PopPositionsView, { projectUid: 'p', imageUids: ['img1'], setUid: null, popType: 'clust', state: {},
        shownPops: [{ path: '/Lymphoid, mixed (AF)', name: 'Lymphoid, mixed (AF)', colour: '#94C56F' },
                    { path: '/Stromal (AF)', name: 'Stromal (AF)', colour: '#888888' }] })]) })
    for (let i = 0; i < 40 && !seen.length; i++) await new Promise(r => setTimeout(r, 25))
    await settle(host)
    expect(seen[0]).toEqual(POPS)
    expect(host.textContent).not.toContain('No cells to show')
    expect(host.querySelector('.ppv-plot')).not.toBeNull()
  })
})

// Changing the images mid-load: the old pass is two requests per image, one image after another. A
// superseded pass stops its request in flight, so the new selection draws without waiting for every
// image of the old one — and the server is not left working on a plot nobody will see.
describe('PopPositionsView selection change mid-load', () => {
  const ext = { xMin: 0, xMax: 10, yMin: 0, yMax: 10 }
  const meta = { n: 1, unit: 'µm', extents: ext, frames: [0, 0],
                 xTicks: [{ pos: 0, label: '0' }], yTicks: [{ pos: 0, label: '0' }] }

  it('the old pass is aborted and the new image draws at once', async () => {
    const stalled: AbortSignal[] = []
    vi.stubGlobal('fetch', vi.fn((url: string, init?: RequestInit) => {
      const u = new URL(String(url), location.origin)
      if (u.pathname !== '/api/plots/pop-positions')
        return Promise.resolve(new Response('[]', { headers: { 'Content-Type': 'application/json' } }))
      // the old images' reads never answer on their own — a slow server — and stop when aborted
      if (u.searchParams.get('imageUid')!.startsWith('old')) {
        stalled.push(init!.signal!)
        return new Promise<Response>((_res, rej) => init?.signal?.addEventListener('abort',
          () => rej(new DOMException('aborted', 'AbortError')), { once: true }))
      }
      return Promise.resolve(u.searchParams.has('meta')
        ? new Response(JSON.stringify(meta), { headers: { 'Content-Type': 'application/json' } })
        : new Response(new Float32Array([5, 5, 0, -1]).buffer))
    }))
    const sel = reactive({ imageUids: ['old1', 'old2', 'old3'] })
    const host = mountInto({ render: () => h('div', { style: 'width:460px;height:420px;display:flex;flex-direction:column' },
      [h(PopPositionsView, { projectUid: 'p', imageUids: sel.imageUids, setUid: null, state: {} })]) })
    for (let i = 0; i < 40 && !stalled.length; i++) await new Promise(r => setTimeout(r, 25))
    expect(stalled.length).toBe(1)                     // the first old image's meta, in flight
    sel.imageUids = ['new1']
    await settle(host)
    expect(stalled[0]!.aborted).toBe(true)
    expect(stalled.length).toBe(1)                     // old2 / old3 were never asked
    expect(host.querySelectorAll('.ppv-plot').length).toBe(1)
  })
})

// The exported image is on white, so its ink must be paper ink whatever the app's theme.
describe('PopPositionsView export from the dark theme', () => {
  const ext = { xMin: 0, xMax: 100, yMin: 0, yMax: 100 }
  // one cell, in the middle of the image: [x, y, t, popIdx, value]
  const cell = new Float32Array([50, 50, 0, -1, NaN])
  const json = (v: unknown) => new Response(JSON.stringify(v), { headers: { 'Content-Type': 'application/json' } })

  /** Mount in the dark theme (the default) and export. `darkest(el, half?)` = the darkest grey (0–255) the
   *  image holds where `el` is, or within `half` px of its centre. */
  async function exported(imageUids: string[], unitOf: (uid: string) => string) {
    vi.stubGlobal('fetch', vi.fn(async (url: string) => {
      const u = new URL(String(url), location.origin)
      if (u.pathname !== '/api/plots/pop-positions') return json([])
      if (!u.searchParams.has('meta')) return new Response(cell.buffer.slice(0))
      return json({ n: 1, unit: unitOf(u.searchParams.get('imageUid')!), extents: ext, frames: [0, 0],
                    xTicks: [{ pos: 0, label: '0' }], yTicks: [{ pos: 0, label: '0' }] })
    }))
    const refs: { exportImage(): Promise<string | null> }[] = []
    const state = reactive({ colourBy: ':grey' })
    const host = mountInto({ render: () => h('div', { style: 'width:700px;height:420px;display:flex;flex-direction:column' },
      [h(PopPositionsView, { ref: (v: unknown) => { if (v) refs[0] = v as typeof refs[0] },
                             projectUid: 'p', imageUids, setUid: null, state })]) })
    await settle(host)
    const root = host.querySelector<HTMLElement>('.ppv')!
    const url = await refs[0]!.exportImage()
    expect(root.classList.contains('cc-light')).toBe(false)      // the screen goes back to its theme
    const img = new Image()
    img.src = url!
    await img.decode()
    const c = document.createElement('canvas')
    c.width = img.naturalWidth; c.height = img.naturalHeight
    const ctx = c.getContext('2d')!
    ctx.drawImage(img, 0, 0)
    const o = rect(root), k = img.naturalWidth / o.width
    const darkest = (el: Element, half?: number) => {
      const r = rect(el), cx = (r.left + r.right) / 2 - o.left, cy = (r.top + r.bottom) / 2 - o.top
      const w = half ?? r.width / 2, hgt = half ?? r.height / 2
      const px = ctx.getImageData(Math.round((cx - w) * k), Math.round((cy - hgt) * k),
                                  Math.max(1, Math.round(2 * w * k)), Math.max(1, Math.round(2 * hgt * k))).data
      let min = 255
      for (let i = 0; i < px.length; i += 4) min = Math.min(min, (px[i]! + px[i + 1]! + px[i + 2]!) / 3)
      return min
    }
    return { host, darkest, corner: [...ctx.getImageData(1, 1, 1, 1).data] }
  }

  it('several images: the shared axis names and the grey cells are dark on white', async () => {
    const { host, darkest, corner } = await exported(['a', 'b'], () => 'µm')
    expect(corner).toEqual([255, 255, 255, 255])
    const names = [...host.querySelectorAll('.ppv-axis')]
    expect(names.length).toBe(2)
    for (const n of names) expect(darkest(n)).toBeLessThan(100)
    for (const p of host.querySelectorAll('.panel-plot')) expect(darkest(p, 4)).toBeLessThan(140)
  })

  it('images in different units: each tile’s own axis names are dark', async () => {
    const { host, darkest } = await exported(['a', 'b'], uid => (uid === 'a' ? 'µm' : 'px'))
    const names = [...host.querySelectorAll('.plot-capture .axis-x, .plot-capture .axis-y')]
    expect(names.length).toBe(4)
    for (const n of names) expect(darkest(n)).toBeLessThan(100)
  })
})
