// Picking dots on a real chart and clearing the selection, on the two hosts whose plots select: a page's
// SummaryCanvas and the Analysis board. The viewer's highlights follow through the app's own mirror.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { h, nextTick, provide, reactive, ref } from 'vue'
import { routeLocationKey, routerKey } from 'vue-router'
import SummaryCanvas from './SummaryCanvas.vue'
import TabbedCanvas from './TabbedCanvas.vue'
import { useCanvasPanelsStore } from '../../stores/canvasPanels'
import { useAnalysisTabsStore } from '../../stores/analysisTabs'
import { useLinkedSelectionStore, linkedSourceKey } from '../../stores/linkedSelection'
import { useProjectMetaStore } from '../../stores/projectMeta'
import { useViewerStore } from '../../stores/viewer'
import { mirrorSelectionClears } from '../../utils/viewer/selectionMirror'
import { defaultVis } from '../../plots/plot'
import { frames, mountInto, unmountAll } from '../../test/browser/mount'
import trackSpec from '../../../../app/src/plotDefinitions/track_measures.json'

const KEY = 'test:brush'
const plot = {
  chartType: 'boxplot', measure: 'live.track.speed', granularity: 'track', pointIdKind: 'track',
  // the same track ids in two populations: a dot is never its bare id
  series: ['/A', '/B'].map(pop => ({ pop, value_name: 'T', uID: '', group: '', points: [2, 5, 8], pointIds: [11, 12, 13],
                                     q1: 3, median: 5, q3: 7, lower: 2, upper: 8, mean: 5, n: 3 })),
}
beforeEach(() => vi.stubGlobal('fetch', vi.fn(async (url: string) => {
  const u = String(url)
  const body = u.startsWith('/api/plots/definitions') ? [trackSpec] : u.startsWith('/api/plots/populations') ? []
    : u.includes('/api/plot_data') ? plot : {}
  return new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } })
})))
afterEach(() => { unmountAll(); vi.unstubAllGlobals() })   // a closing plot still tells the server

async function until<T>(get: () => T | null | undefined | false, what: string): Promise<T> {
  for (let i = 0; i < 160; i++) { const v = get(); if (v) return v; await new Promise(r => setTimeout(r, 25)) }
  throw new Error(`never happened: ${what}`)
}
const clearBtn = (host: HTMLElement) =>
  [...host.querySelectorAll<HTMLButtonElement>('button')].find(b => b.textContent?.includes('Clear selection'))
const esc = (on: EventTarget = document.body) => on.dispatchEvent(new KeyboardEvent('keydown', { key: 'Escape', bubbles: true, cancelable: true }))

function setup(host: 'page' | 'board') {
  const shown = ref(true)
  let selection!: ReturnType<typeof useLinkedSelectionStore>, viewer!: ReturnType<typeof useViewerStore>
  let tabs!: ReturnType<typeof useAnalysisTabsStore>
  const el = mountInto({
    setup() {
      provide(routeLocationKey, reactive({ path: '/behaviour', query: {}, params: {} }) as never)
      provide(routerKey, { push: () => {} } as never)
      selection = useLinkedSelectionStore(); viewer = useViewerStore(); tabs = useAnalysisTabsStore()
      mirrorSelectionClears(selection, viewer)
      useProjectMetaStore().$patch({ current: { uid: 'P' } } as never)
      const store = useCanvasPanelsStore()
      const e = store.ensure(KEY)
      e.panels = [{ id: 1, arrange: null, state: { specId: 'track_measures', sel: [], vis: defaultVis(), chartType: 'boxplot' } }]
      e.nextId = 1; e.activeId = 1
      e.shared = { scope: 'global', sel: ['live::T/A', 'live::T/B'], vis: defaultVis() }
      store.setGeom(`${KEY}:1`, { x: 10, y: 10, w: 560, h: 420 })
    },
    render: () => h('div', { style: 'width:1200px;height:700px' }, shown.value
      ? [host === 'page' ? h(SummaryCanvas, { imageUids: ['A'], canvasKey: KEY }) : h(TabbedCanvas, { imageUids: ['A'] })] : []),
  })
  /** A mark as `mark_tracks` leaves it (stores/ws.ts). */
  const claudeMarks = (ids: number[]) => {
    viewer.setTrackHighlight({ imageUid: 'A', valueName: 'T', trackIds: ids, origin: 'claude', ttlSeconds: 300 })
    selection.set({ scope: 'tracks', ids, source: 'claude:mark_tracks', perSource: { [linkedSourceKey('A', 'T')]: ids } })
  }
  const dot = (pop: string, id: number) => el.querySelector<SVGCircleElement>(`.cc-brush-dot circle[data-pop="${pop}"][data-pid="${id}"]`)
  /** Press, move, release with the mouse, in client px. */
  const drag = (pts: [number, number][], mods: MouseEventInit = {}) => {
    const svg = el.querySelector('.plot-host svg')!
    const send = (type: string, [clientX, clientY]: [number, number]) =>
      svg.dispatchEvent(new MouseEvent(type, { bubbles: true, cancelable: true, button: 0, clientX, clientY, ...mods }))
    send('mousedown', pts[0]); pts.slice(1).forEach(p => send('mousemove', p)); send('mouseup', pts.at(-1)!)
  }
  const click = async (pop: string, id: number, mods: MouseEventInit = {}) => {
    const c = await until(() => dot(pop, id), `dot ${pop} ${id}`)
    c.dispatchEvent(new MouseEvent('click', { bubbles: true, cancelable: true, ...mods }))
    await frames(3)
  }
  /** An empty corner of the chart, clear of every dot. */
  const corner = (): [number, number] => {
    const r = el.querySelector('.plot-host svg')!.getBoundingClientRect()
    return [r.left + 4, r.top + 4]
  }
  const ready = () => until(() => dot('/A', 11), 'the chart drew its dots')
  return { el, shown, ready, selection, viewer, tabs, claudeMarks, dot, drag, click, corner }
}

describe('picking dots', () => {
  it('a click selects, on the only selected dot clears; Shift, Ctrl and ⌘ add and remove', async () => {
    const p = setup('page')
    await p.ready()
    await p.click('/A', 11)
    expect(p.selection.bag?.perSource).toEqual({ 'A|T|/A': [11] })
    expect(p.viewer.trackHighlight).toMatchObject({ imageUid: 'A', valueName: 'T', trackIds: [11] })
    await p.click('/B', 11, { shiftKey: true })
    await p.click('/A', 12, { ctrlKey: true })
    await p.click('/A', 13, { metaKey: true })
    expect(p.selection.bag?.perSource).toEqual({ 'A|T|/A': [11, 12, 13], 'A|T|/B': [11] })
    expect(clearBtn(p.el)?.textContent).toContain('· 4')
    await p.click('/A', 11, { shiftKey: true })
    expect(p.selection.bag?.perSource).toEqual({ 'A|T|/A': [12, 13], 'A|T|/B': [11] })
    await p.click('/A', 12)
    expect(p.selection.bag?.perSource).toEqual({ 'A|T|/A': [12] })
    await p.click('/A', 12)
    expect(p.selection.bag).toBeNull()
    expect(p.viewer.trackHighlight).toBeNull()
  })

  it('a lasso or rectangle round no dots clears; one under 4 px does nothing', async () => {
    const p = setup('page')
    await p.ready()
    for (const mods of [{}, { shiftKey: true }]) {
      await p.click('/A', 12)
      const [x, y] = p.corner()
      p.drag([[x, y], [x + 3, y], [x + 1, y + 2]], mods)
      await frames(3)
      expect(p.selection.bag?.ids, 'a slip keeps it').toEqual([12])
      p.drag([[x, y], [x + 8, y], [x + 8, y + 8], [x, y + 8]], mods)
      await frames(3)
      expect(p.selection.bag, 'nothing inside: cleared').toBeNull()
    }
  })

  it('a rectangle takes the dots in it', async () => {
    const p = setup('page')
    await p.ready()
    const a = p.dot('/A', 13)!.getBoundingClientRect(), b = p.dot('/B', 13)!.getBoundingClientRect()
    p.drag([[Math.min(a.left, b.left) - 6, Math.min(a.top, b.top) - 6], [Math.max(a.right, b.right) + 6, Math.max(a.bottom, b.bottom) + 6]], { shiftKey: true })
    await frames(3)
    expect(p.selection.bag?.perSource).toEqual({ 'A|T|/A': [13], 'A|T|/B': [13] })
  })
})

describe('clearing on a SummaryCanvas page', () => {
  it('the button, in the toolbar, and Esc clear the selection and the outline', async () => {
    const p = setup('page')
    await p.ready()
    expect(clearBtn(p.el)).toBeUndefined()
    for (const clear of [() => clearBtn(p.el)!.click(), () => { esc() }]) {
      await p.click('/A', 12)
      expect(clearBtn(p.el)!.closest('.sc-bar')).not.toBeNull()
      clear()
      await frames(2)
      expect(p.selection.bag).toBeNull()
      expect(p.viewer.trackHighlight).toBeNull()
      expect(clearBtn(p.el)).toBeUndefined()
    }
  })

  it('Esc clears what Claude marked too, and closes an open popover first', async () => {
    const p = setup('page')
    await p.ready()
    p.claudeMarks([11, 12])
    await frames(2)
    const pop = document.createElement('div'); pop.className = 'cc-popover'; document.body.append(pop)
    esc(); await nextTick()
    expect(p.selection.bag?.ids).toEqual([11, 12])
    pop.remove()
    esc(); await nextTick()
    expect(p.selection.bag).toBeNull()
    expect(p.viewer.trackHighlight).toBeNull()
  })

  it('leaving drops a dot picked there', async () => {
    const p = setup('page')
    await p.ready()
    await p.click('/A', 12)
    p.shown.value = false
    await frames(2)
    expect(p.selection.bag).toBeNull()
    expect(p.viewer.trackHighlight).toBeNull()
  })

  it("leaving keeps Claude's mark", async () => {
    const p = setup('page')
    await p.ready()
    p.claudeMarks([11])
    p.shown.value = false
    await frames(2)
    expect(p.selection.bag?.ids).toEqual([11])
    expect(p.viewer.trackHighlight?.trackIds).toEqual([11])
  })

  it('leaving after a lasso keeps an outline Claude set before it', async () => {
    const p = setup('page')
    await p.ready()
    p.viewer.setPickHighlight({ imageUid: 'A', valueName: 'T', labels: [7], focusId: 7, origin: 'claude', ttlSeconds: 300 })
    p.selection.set({ scope: 'cells', ids: [7], source: 'claude:mark_cells', perSource: { [linkedSourceKey('A', 'T')]: [7] } })
    await frames(2)
    const r = p.dot('/A', 12)!.getBoundingClientRect()
    p.drag([[r.left - 6, r.top - 6], [r.right + 6, r.top - 6], [r.right + 6, r.bottom + 6], [r.left - 6, r.bottom + 6]])
    await frames(3)
    expect(p.selection.bag).toMatchObject({ scope: 'tracks', ids: [12] })
    p.shown.value = false
    await frames(2)
    expect(p.selection.bag).toBeNull()
    expect(p.viewer.trackHighlight).toBeNull()
    expect(p.viewer.pickHighlight?.labels).toEqual([7])
  })
})

describe('clearing on the Analysis board', () => {
  it('a tab switch keeps the selection; the button and leaving clear it', async () => {
    const p = setup('board')
    await frames(4)
    const pick = () => p.selection.set({ scope: 'tracks', ids: [1, 2], source: 'plot', pickedOnPlot: true })
    pick()
    await frames(2)
    expect(clearBtn(p.el)!.closest('.tab-bar')).not.toBeNull()
    p.tabs.addTab('analysis:P')
    await frames(4)
    expect(p.tabs.entries['analysis:P'].tabs).toHaveLength(2)
    expect(p.selection.bag?.ids).toEqual([1, 2])
    clearBtn(p.el)!.click()
    expect(p.selection.bag).toBeNull()
    pick()
    p.shown.value = false
    await frames(2)
    expect(p.selection.bag).toBeNull()
  })
})
