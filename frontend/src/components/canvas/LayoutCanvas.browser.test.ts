// The Analysis board's undo in a real browser: the size sliders and the keys, wherever focus is left, and
// a plot that comes back after its population was renamed.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { h, provide, reactive } from 'vue'
import { routeLocationKey } from 'vue-router'
import LayoutCanvas from './LayoutCanvas.vue'
import { useAnalysisLayoutStore } from '../../stores/analysisLayout'
import { useProjectMetaStore } from '../../stores/projectMeta'
import { useWsStore } from '../../stores/ws'
import { uniform } from '../../plots/layoutTemplates'
import { defaultVis } from '../../plots/plot'
import { frames, mountInto, unmountAll } from '../../test/browser/mount'
import spec from '../../../../app/src/plotDefinitions/track_measures.json'

const KEY = 'analysis:P:tab:1'
let popName = 'old'
beforeEach(() => {
  popName = 'old'
  vi.stubGlobal('fetch', vi.fn(async (url: string) => {
    const u = String(url)
    const body = u.startsWith('/api/plots/definitions') ? [spec]
      : u.startsWith('/api/plots/populations')
        ? [{ valueName: 'T', populations: [{ path: `/${popName}`, name: popName, colour: '#888', popType: 'live', uid: 'u1' }] }]
        : u.includes('/api/plot_data') ? { chartType: 'boxplot', measure: 'live.track.speed', series: [] } : {}
    return new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } })
  }))
})
afterEach(() => { unmountAll(); vi.unstubAllGlobals() })

async function setup() {
  let board!: ReturnType<typeof useAnalysisLayoutStore>
  const heard: ((d: Record<string, unknown>) => void)[] = []   // what listens for a changed population tree
  const el = mountInto({
    setup() {
      provide(routeLocationKey, reactive({ path: '/analysis', query: {}, params: {} }) as never)
      useProjectMetaStore().$patch({ current: { uid: 'P' } } as never)
      vi.spyOn(useWsStore(), 'on').mockImplementation((type, fn) => { if (type === 'gating:pop-tree') heard.push(fn) })
      board = useAnalysisLayoutStore()
      board.applyTemplate(KEY, uniform(3, 1))
      for (let i = 0; i < 3; i++) board.setContent(KEY, i, { kind: 'summary', ref: 'track_measures',
        state: { specId: 'track_measures', title: `plot ${i}`, sel: ['live::T/old'], vis: defaultVis() } })
      board.entries[KEY].shared = { scope: 'local' }
      board.clearHistory(KEY)
    },
    render: () => h('div', { style: 'width:1200px;height:700px' }, [h(LayoutCanvas, { imageUids: ['A'], canvasKey: KEY })]),
  })
  await frames(6)
  const titles = () => board.entries[KEY].contents.map(c => (c?.state.title as string) ?? null)
  const press = (key: string, mods: KeyboardEventInit = { ctrlKey: true }) =>
    document.activeElement!.dispatchEvent(new KeyboardEvent('keydown', { key, bubbles: true, cancelable: true, ...mods }))
  /** The `cols` slider, in the size popover. */
  const cols = async () => {
    if (!document.querySelector('.lc-pop')) { el.querySelector<HTMLElement>('.lc-gear')!.click(); await frames(3) }
    return document.querySelector<HTMLInputElement>('.lc-pop input[type="range"]')!
  }
  /** What a drag of it fires: `input` per stop, `change` on release only if it ended elsewhere. */
  const slide = async (...stops: number[]) => {
    const s = await cols(), from = s.value
    s.focus()
    for (const v of stops) { s.value = String(v); s.dispatchEvent(new Event('input', { bubbles: true })); await frames(1) }
    if (s.value !== from) s.dispatchEvent(new Event('change', { bubbles: true }))
    await frames(2)
    return s
  }
  const button = (name: string) => el.querySelector<HTMLButtonElement>(`button[aria-label="${name}"]`)!
  return { el, board, heard, titles, press, slide, button }
}
const ALL = ['plot 0', 'plot 1', 'plot 2']

describe('Analysis board undo', () => {
  it('one drag of the size slider is one step, taken back with the slider still focused', async () => {
    const b = await setup()
    expect(b.button('Undo').disabled).toBe(true)
    const slider = await b.slide(2, 1)
    expect(b.titles()).toEqual(['plot 0'])
    expect(document.activeElement).toBe(slider)
    b.press('z')
    await frames(2)
    expect(b.titles()).toEqual(ALL)
    expect(b.button('Undo').disabled).toBe(true)
    b.press('y')
    expect(b.titles()).toEqual(['plot 0'])
  })

  it('a drag through one column and back loses no plot', async () => {
    const b = await setup()
    await b.slide(2, 1, 2, 3)
    expect(b.titles()).toEqual(ALL)
    expect(b.button('Undo').disabled).toBe(true)
  })

  it('Ctrl+Z works from a dropdown, and stays with a text field', async () => {
    const b = await setup()
    b.board.setContent(KEY, 1, null)
    await frames(2)
    b.el.querySelector<HTMLInputElement>('.lc-slot-cap')!.focus()
    b.press('z')
    expect(b.titles()).toEqual(['plot 0', null, 'plot 2'])
    const select = document.createElement('select')
    b.el.append(select); select.focus()
    b.press('z')
    expect(b.titles()).toEqual(ALL)
  })

  it('the buttons step back and forth', async () => {
    const b = await setup()
    b.board.swap(KEY, 0, 2)
    await frames(2)
    b.button('Undo').click(); await frames(2)
    expect(b.titles()).toEqual(ALL)
    b.button('Redo').click(); await frames(2)
    expect(b.titles()).toEqual(['plot 2', 'plot 1', 'plot 0'])
  })

  it('a plot off the board follows a population rename, and comes back drawing it', async () => {
    const b = await setup()
    b.board.applyTemplate(KEY, uniform(1, 1))
    await frames(3)
    popName = 'new'
    b.heard.forEach(fn => fn({ imageUid: 'A', valueName: 'T', popType: 'live' }))
    const sel = (i: number) => b.board.entries[KEY].contents[i]?.state.sel
    await vi.waitFor(() => expect(sel(0)).toEqual(['live::T/new']))
    b.board.undo(KEY)
    expect([sel(0), sel(1), sel(2)]).toEqual([['live::T/new'], ['live::T/new'], ['live::T/new']])
  })
})
