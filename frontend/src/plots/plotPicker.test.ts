import { describe, it, expect } from 'vitest'
import {
  PLOT_CATEGORIES, PLOT_CATEGORY_IDS, PLOT_SKETCH_KINDS, groupPlotOptions, matchesPlotQuery,
  specOption, type PlotOption, type PlotSketchKind,
} from './plotPicker'
import { CLUSTER_PANELS } from '../modules/cluster/clusterPanels'
import { INTERACTIVE_VIEWS, viewOption } from '../components/canvas/interactiveViews'
import { plotSketchArt } from './plotSketchArt'

// the registry plot specs, exactly as the backend serves them (app/src/plotDefinitions)
type SpecJson = { id: string; label: string; answers?: string; keywords?: string[]; category?: string; sketch?: string; chartTypes?: string[] }
const SPECS = Object.values(import.meta.glob<SpecJson>('../../../app/src/plotDefinitions/*.json',
                                                       { eager: true, import: 'default' }))

// Plots allowed to share a sketch, as their sorted ids joined by ' + '. None today; add a pair only when
// two plots deliberately draw the same thing.
const SHARED_SKETCH_OK: string[] = []

const opt = (value: string, category: PlotOption['category'], label = value, answers = ''): PlotOption =>
  ({ value, label, answers, category, sketch: 'generic' })

describe('plot picker categories', () => {
  it('every built-in spec is filed under a real category (not the plugin fallback)', () => {
    expect(SPECS.length).toBeGreaterThan(10)
    for (const s of SPECS) {
      expect(PLOT_CATEGORY_IDS, s.id).toContain(s.category)
      expect(s.category, s.id).not.toBe('other')
      // named, not left to the fallback: a built-in plot that loses its sketch shows the plain one
      expect(PLOT_SKETCH_KINDS, `${s.id}: sketch`).toContain(s.sketch)
      expect(s.sketch, s.id).not.toBe('generic')
    }
  })

  it('every cluster panel is filed under a real category with a known sketch', () => {
    for (const [k, d] of Object.entries(CLUSTER_PANELS)) {
      expect(PLOT_CATEGORY_IDS, k).toContain(d.category)
      expect(d.category, k).not.toBe('other')
      expect(PLOT_SKETCH_KINDS, k).toContain(d.sketch)
    }
  })

  // the report that started this: the plain comparison of a track measure between treatments must
  // be the first thing under the first group on the behaviour page, not item 9 of an A–Z list
  // A card's sketch is how a user tells the plots of one kind apart, so two built-in plots must not draw
  // the same thing — compared by the drawn shapes, so two kinds with identical art count too.
  it('no two built-in plots draw the same sketch', () => {
    const plots = [
      ...SPECS.map(s => ({ id: `spec:${s.id}`, sketch: s.sketch as PlotSketchKind })),
      ...Object.entries(INTERACTIVE_VIEWS).map(([k, v]) => ({ id: `view:${k}`, sketch: v.sketch })),
      ...Object.entries(CLUSTER_PANELS).map(([k, v]) => ({ id: `cluster:${k}`, sketch: v.sketch })),
    ]
    const byArt = new Map<string, string[]>()
    for (const p of plots) {
      const art = JSON.stringify(plotSketchArt(p.sketch))
      byArt.set(art, [...(byArt.get(art) ?? []), p.id])
    }
    const shared = [...byArt.values()].filter(ids => ids.length > 1).map(ids => ids.sort().join(' + '))
    expect(shared.filter(s => !SHARED_SKETCH_OK.includes(s))).toEqual([])
  })

  it('the plain between-group comparisons come first', () => {
    expect(PLOT_CATEGORIES[0]!.id).toBe('compare')
    const compare = SPECS.filter(s => s.category === 'compare').map(s => s.id)
    expect(compare).toEqual(expect.arrayContaining(['track_measures', 'cell_properties', 'population_summary']))
  })

  it('groups in the fixed category order, drops empty groups, keeps order within a group', () => {
    const g = groupPlotOptions([opt('a', 'checks'), opt('b', 'compare'), opt('c', 'checks'), opt('d', 'time')])
    expect(g.map(x => x.id)).toEqual(['compare', 'time', 'checks'])
    expect(g[2]!.options.map(o => o.value)).toEqual(['a', 'c'])
  })
})

describe('plot sketch', () => {
  it('a spec draws the sketch it names', () => {
    expect(specOption({ id: 'x', label: 'X', sketch: 'track' }).sketch).toBe('track')
  })

  it('a plugin spec with no or an unknown sketch draws the plain one, not a blank card', () => {
    expect(specOption({ id: 'x', label: 'X' }).sketch).toBe('generic')
    expect(specOption({ id: 'x', label: 'X', sketch: 'box' }).sketch).toBe('generic')
  })

  it('a plugin spec with no or an unknown category lands in Other', () => {
    expect(specOption({ id: 'x', label: 'X' }).category).toBe('other')
    expect(specOption({ id: 'x', label: 'X', category: 'nonsense' }).category).toBe('other')
    expect(specOption({ id: 'x', label: 'X', category: 'time' }, 'summary:x'))
      .toMatchObject({ value: 'summary:x', category: 'time' })
  })
})

describe('plot search', () => {
  const track = specOption(SPECS.find(s => s.id === 'track_measures')!)
  const hmm = specOption(SPECS.find(s => s.id === 'hmm_state_count')!)

  it('an empty query matches everything', () => {
    expect(matchesPlotQuery(hmm, '  ')).toBe(true)
  })

  it('matches the label and the question, case-insensitive', () => {
    expect(matchesPlotQuery(track, 'TRACK')).toBe(true)
    expect(matchesPlotQuery(track, 'straightness')).toBe(true)
    expect(matchesPlotQuery(hmm, 'straightness')).toBe(false)
  })

  // the user's words: they asked for "mean velocity between treatments"; the app says "speed"
  it('finds Track measures from "mean velocity between treatments"', () => {
    expect(matchesPlotQuery(track, 'mean velocity between treatments')).toBe(true)
    expect(matchesPlotQuery(hmm, 'mean velocity between treatments')).toBe(false)
  })

  it('every word must match', () => {
    expect(matchesPlotQuery(track, 'speed heatmap')).toBe(false)
  })
})

describe('search still finds words the shortened question lines dropped', () => {
  const byId = (id: string) => specOption(SPECS.find(s => s.id === id)!)
  it.each([
    ['proportion', 'population_summary'], ['proportion', 'hmm_state_frequency'], ['fraction', 'motif_class_frequency'],
    ['displacement', 'track_measures'], ['duration', 'track_measures'], ['marker', 'cell_properties'],
    ['turning angle', 'cell_properties'], ['neighbourhood', 'spatial_cell_properties'],
    ['behaviour', 'track_cluster_frequency'], ['proportion over time', 'population_over_time'],
  ])('"%s" finds %s', (q, id) => {
    expect(matchesPlotQuery(byId(id), q)).toBe(true)
  })

  // a view's words ride its registry entry, through the same option builder the pickers use
  it('"screenshot" finds Image / strip, "behaviour map" finds Cluster map', () => {
    expect(matchesPlotQuery({ ...viewOption('filmstrip', INTERACTIVE_VIEWS.filmstrip!), value: 'filmstrip' }, 'screenshot')).toBe(true)
    expect(matchesPlotQuery({ ...viewOption('clusterMap', INTERACTIVE_VIEWS.clusterMap!), value: 'clusterMap' }, 'behaviour map')).toBe(true)
  })

  // general vocabulary stays a synonym: it reaches every plot whose question uses the app's word
  it('"fraction" finds every split plot, "neighbourhood" every contact plot', () => {
    expect(matchesPlotQuery(byId('track_cluster_frequency'), 'fraction')).toBe(true)
    expect(matchesPlotQuery({ ...viewOption('hmmStates', CLUSTER_PANELS.hmmStates!), value: 'hmmStates' }, 'fraction')).toBe(true)
    expect(matchesPlotQuery(byId('spatial_interaction_pairs'), 'neighbourhood')).toBe(true)
  })

  // one list: every plot's `keywords` word finds that plot (the which-plot guide prints the same list)
  it('every keywords word finds its own plot', () => {
    const all: [string, PlotOption][] = [
      ...SPECS.map(s => [s.id, specOption(s)] as [string, PlotOption]),
      ...Object.entries({ ...INTERACTIVE_VIEWS, ...CLUSTER_PANELS })
        .map(([k, v]) => [k, { ...viewOption(k, v), value: k }] as [string, PlotOption]),
    ]
    expect(all.filter(([, o]) => o.keywords?.length).length).toBeGreaterThan(5)
    for (const [id, o] of all) for (const t of o.keywords ?? [])
      expect(matchesPlotQuery(o, t), `${id}: ${t}`).toBe(true)
  })

  it('a plugin spec with a malformed keywords keeps only its strings', () => {
    const o = specOption({ id: 'p', label: 'P', keywords: ['ok', 3, null] as unknown as string[] })
    expect(o.keywords).toEqual(['ok'])
    expect(specOption({ id: 'p', label: 'P', keywords: 'oops' as unknown as string[] }).keywords).toBeUndefined()
  })
})
