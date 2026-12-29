import { describe, it, expect } from 'vitest'
import { cohortParams } from '../../plots/trackGroups'
import { tkey, parseTkey } from '../../plots/series'
import { resolvePopType } from '../../plots/popTypes'
import { PLOT_CATEGORY_IDS, PLOT_SKETCH_KINDS } from '../../plots/plotPicker'
import { INTERACTIVE_VIEWS, boardViews, pageViews, railFor, isPluginView, popTypesFor,
         VIEW_ALIASES, migrateViewKey, familiesElsewhere, moduleViewKeys } from './interactiveViews'
import { popTypeLabel } from '../../plots/popTypes'
import { CLUSTER_PANELS, clusterPanelRail } from '../../modules/cluster/clusterPanels'

// the two PICKER HOSTS, read as source: each must derive its options from the registry rather than
// naming view keys (see the recurrence guards below)
const SFC = import.meta.glob(
  ['/src/components/canvas/LayoutCanvas.vue', '/src/modules/gate/GatingPlots.vue'], {
    query: '?raw', import: 'default', eager: true }) as Record<string, string>

// The shipped example plugins' manifests, read as JSON. A relative glob (they live outside the vite
// root) rather than node:fs, because this repo's frontend has no @types/node and `vue-tsc -b` is part
// of CI.
const MANIFESTS = import.meta.glob('../../../../docs/examples/plugins/*/plugin.json', {
  eager: true }) as Record<string, { contributions?: { views?: { view: string }[] } }>

// The board spec expander's view table (`add_analysis_board`), read as source for the parity check below.
const BOARD_SPEC_JL = Object.values(import.meta.glob('../../../../app/src/analysis_board_spec.jl', {
  query: '?raw', import: 'default', eager: true }) as Record<string, string>)[0] ?? ''
const jlTableKeys = (name: string): string[] => {
  const m = BOARD_SPEC_JL.match(new RegExp(`const ${name} = Dict\\{[^}]*\\}\\(([\\s\\S]*?)\\n\\)`))
  return m ? [...m[1].matchAll(/^\s*"(\w+)"\s*=>/gm)].map(x => x[1]) : []
}

describe('board views the expander can author', () => {
  // A board-flagged view the expander does not name is one Claude (and the run record's stage boards)
  // can never put on a board, with nothing saying so. Every flagged key of BOTH registries must be in
  // BOARD_VIEWS or in BOARD_VIEWS_UNSUPPORTED (with its reason) — and nothing else may be.
  it('names every board-flagged interactive view and cluster panel, once', () => {
    const views = jlTableKeys('BOARD_VIEWS'), unsupported = jlTableKeys('BOARD_VIEWS_UNSUPPORTED')
    expect(views.length).toBeGreaterThan(5)                    // anti-vacuity: the table was found
    expect(unsupported.length).toBeGreaterThan(0)
    const flagged = [
      ...Object.entries(INTERACTIVE_VIEWS).filter(([, v]) => v.analysisBoard).map(([k]) => k),
      ...Object.entries(CLUSTER_PANELS).filter(([, v]) => v.analysisBoard).map(([k]) => k),
    ]
    expect([...views, ...unsupported].sort()).toEqual([...flagged].sort())
  })
})

describe('interactive view surface flags', () => {
  it('the board offers exactly the analysisBoard views, each filed under a picker category', () => {
    const flagged = Object.entries(INTERACTIVE_VIEWS).filter(([, v]) => v.analysisBoard).map(([k]) => k)
    expect(boardViews().map(v => v.key).sort()).toEqual([...flagged].sort())
    for (const v of boardViews()) {
      expect(PLOT_CATEGORY_IDS, v.key).toContain(v.category)
      expect(v.category, `${v.key}: 'other' is the plugin fallback, a built-in view picks a real one`).not.toBe('other')
      expect(PLOT_SKETCH_KINDS, v.key).toContain(v.sketch)
    }
  })

  it('unflagged views are offered nowhere', () => {
    const anywhere = new Set([
      ...boardViews(), ...pageViews('clusterPage'), ...pageViews('opticalFlowPage'),
    ].map(v => v.key))
    for (const [key, v] of Object.entries(INTERACTIVE_VIEWS))
      expect(anywhere.has(key)).toBe(!!(v.analysisBoard || v.clusterPage || v.opticalFlowPage))
  })

  it('an agent-only view is in no picker, whatever its page flags', () => {
    const agentOnly = Object.entries(INTERACTIVE_VIEWS).filter(([, v]) => v.agentOnly).map(([k]) => k)
    expect(agentOnly).toContain('scratch')                     // anti-vacuity
    const pickers = [boardViews(), pageViews('workbench'), pageViews('clusterPage'), pageViews('trackPage'),
                     pageViews('opticalFlowPage')].flat().map(v => v.key)
    for (const k of agentOnly) expect(pickers, k).not.toContain(k)
  })

  it('a picker row carries the question the view answers', () => {
    const row = boardViews().find(v => v.key === 'clusterMap')!
    expect(row.answers).toBe(INTERACTIVE_VIEWS.clusterMap!.answers)
    expect(row.category).toBe('profiles')
  })

  it('the flow views are offered on their module page AND the board', () => {
    expect(pageViews('opticalFlowPage').map(v => v.key))
      .toEqual(['flowMetrics', 'flowTraining', 'flowProbability'])
    for (const k of ['flowMetrics', 'flowTraining', 'flowProbability'])
      expect(boardViews().map(v => v.key)).toContain(k)
  })

  it('the cluster page offers only cluster-page views', () => {
    expect(pageViews('clusterPage').map(v => v.key)).toEqual(['clusterMap', 'popPositions'])
  })

  // The rail is the SECOND thing the board must derive from the registry rather than a key list. The
  // first (the picker) shipped broken once; this pins the same rule for the manager, so a new view
  // cannot land on the board with a rail the board has no branch for — which is exactly how
  // `flowProbability` ended up dead there, permanently asking for a vault the board never rendered.
  const RENDERABLE = ['pops', 'clusterPops', 'flowModels', 'none']
  it('every board-flagged plot declares a rail the board can render', () => {
    for (const [key, v] of Object.entries(INTERACTIVE_VIEWS))
      if (v.analysisBoard) expect(RENDERABLE, `view "${key}"`).toContain(railFor(key))
    for (const [key, d] of Object.entries(CLUSTER_PANELS))
      if (d.analysisBoard) expect(RENDERABLE, `cluster panel "${key}"`).toContain(clusterPanelRail(key))
  })

  it('a plot that needs a model asks for the vault, and the pre-model one does not', () => {
    expect(railFor('flowTraining')).toBe('flowModels')
    expect(railFor('flowProbability')).toBe('flowModels')
    // asked BEFORE a model exists — handing it one turns "what should I train on" into "what did I train"
    expect(railFor('flowMetrics')).toBe('none')
  })

  it('cluster plots all ask for the cluster pop manager', () => {
    expect(railFor('clusterMap')).toBe('clusterPops')
    for (const key of Object.keys(CLUSTER_PANELS)) expect(clusterPanelRail(key)).toBe('clusterPops')
  })

  it('an undeclared plot falls back to the population picker', () => {
    expect(railFor('no-such-view')).toBe('pops')
  })

  // A plugin may NAME one of these ids in `plugin.json` → `contributions.views` (PLUGINS_PLAN
  // Decision 11), which is what makes the keys of this registry a public contract: rename `trackPaths`
  // and every installed plugin that asked for it gets a "Unknown plot" notice instead of a plot.
  //
  // Julia cannot check that — the registry is a frontend module — so the check has to live here. It is
  // also the only place the two halves of a shipped example meet.
  it('every view a shipped example plugin names is offered to plugins', () => {
    const paths = Object.keys(MANIFESTS)
    expect(paths.length, 'no example plugin manifests found — fix the glob').toBeGreaterThan(0)
    let declared = 0
    for (const path of paths)
      for (const v of MANIFESTS[path].contributions?.views ?? []) {
        declared++
        // `pluginPage`, not merely registered: naming `trackScheme` would put a view that WRITES on
        // a plugin's page, and naming a view with a rail this canvas does not render draws nothing.
        expect(isPluginView(v.view), `${path} names the view "${v.view}"`).toBe(true)
      }
    // …and at least one must declare one, or the loop above is vacuous.
    expect(declared).toBeGreaterThan(0)
  })

  // A plugin's page IS the summary canvas, which renders the population picker and nothing else. So a
  // plugin-nameable view must want a rail that canvas actually has: `none` (self-contained) or `pops`.
  // `clusterPops`/`flowModels` would be silently handed the wrong manager.
  //
  // This started as "must be rail: 'none'" and was wrong within a day — #593 moved both track plots
  // onto the pops rail so they could take the board's comparison, which would have made the two most
  // useful plugin plots un-nameable. The rule is the HOST's capability, not a fixed value.
  const SUMMARY_CANVAS_RAILS = ['none', 'pops']
  it('every plugin-nameable view wants a rail the summary canvas renders', () => {
    for (const [key, v] of Object.entries(INTERACTIVE_VIEWS))
      if (v.pluginPage) expect(SUMMARY_CANVAS_RAILS, `view "${key}"`).toContain(railFor(key))
  })

  // …and a pops-rail view must declare its families, or the rail lists whichever family `specs[0]`
  // happens to carry — a picker full of populations the plot cannot draw. Already true on the board;
  // pinned here for the plugin surface too, which resolves the family the same way.
  it('a plugin-nameable view on the pops rail declares its families', () => {
    for (const [key, v] of Object.entries(INTERACTIVE_VIEWS))
      if (v.pluginPage && railFor(key) === 'pops')
        expect(popTypesFor(key).length, `view "${key}"`).toBeGreaterThan(0)
  })

  // The Workbench is a summary canvas too (docs/todo/WORKBENCH_PLAN.md), so its flag carries the same
  // limits as `pluginPage`: a rail the canvas renders, families on a pops-rail view, nothing that mutates
  // — and nothing that creates a record only its panel would hold (`filmstrip` captures frames).
  it('every Workbench view wants a rail the summary canvas renders, and declares its families', () => {
    const flagged = pageViews('workbench').map(v => v.key)
    expect(flagged.length).toBeGreaterThan(5)                  // anti-vacuity
    for (const key of flagged) {
      expect(SUMMARY_CANVAS_RAILS, `view "${key}"`).toContain(railFor(key))
      if (railFor(key) === 'pops') expect(popTypesFor(key).length, `view "${key}"`).toBeGreaterThan(0)
    }
    expect(flagged).not.toContain('trackScheme')               // writes the flags called fine
    expect(flagged).not.toContain('filmstrip')                 // its frames would live only in the panel
    expect(flagged).toEqual(expect.arrayContaining(['figure', 'runs']))
    expect(flagged).not.toContain('images')                    // the page's own image table lists the set
    // the agent's scratch: on the Workbench only as its unit (no file to pick), never on a board (not kept)
    expect(INTERACTIVE_VIEWS.scratch?.workbench).toBe(true)
    expect(flagged).not.toContain('scratch')
    expect(INTERACTIVE_VIEWS.scratch?.analysisBoard).toBeFalsy()
  })

  // The recurrence guard. `flowMetrics` shipped with `analysisBoard: true` and never showed up, because
  // LayoutCanvas filtered a HARDCODED key list (`ANALYSIS_VIEWS`/`IMAGE_VIEWS`) that the flag could not
  // reach — the flag was a checkbox wired to nothing, and nothing failed. A board host must therefore
  // name no view key at all; it derives every group from the registry.
  it('LayoutCanvas names no view key — the board picker is registry-derived', () => {
    const src = SFC['/src/components/canvas/LayoutCanvas.vue']
    expect(src, 'LayoutCanvas.vue not found — fix the glob').toBeTruthy()
    for (const key of Object.keys(INTERACTIVE_VIEWS)) {
      expect(src, `LayoutCanvas hardcodes the view key "${key}" — build the picker from boardViews()`)
        .not.toMatch(new RegExp(`['"\`]${key}['"\`]`))
    }
  })

  // Same guard for the TRACK canvas. It shipped one `+ Xxx` button per track view — four hardcoded
  // keys — which both made the toolbar wider than the window and meant a new track view needed an edit
  // here to be reachable at all. It now builds the "+ Track…" picker from `pageViews('trackPage')`.
  it('GatingPlots names no view key — the track picker is registry-derived', () => {
    const src = SFC['/src/modules/gate/GatingPlots.vue']
    expect(src, 'GatingPlots.vue not found — fix the glob').toBeTruthy()
    for (const key of Object.keys(INTERACTIVE_VIEWS)) {
      expect(src, `GatingPlots hardcodes the view key "${key}" — build the picker from pageViews('trackPage')`)
        .not.toMatch(new RegExp(`['"\`]${key}['"\`]`))
    }
  })

  // A retired key must MAP, not vanish: `isInteractiveView` would return false and the Track canvas's
  // `v-else` would render a GATING PLOT carrying the old panel's state.
  it('every alias points at a view that exists, and none shadows a live key', () => {
    for (const [from, to] of Object.entries(VIEW_ALIASES)) {
      expect(INTERACTIVE_VIEWS[to], `alias ${from} → ${to} names no view`).toBeTruthy()
      expect(INTERACTIVE_VIEWS[from], `${from} is aliased AND registered`).toBeUndefined()
    }
  })

  it('migrates a saved worklist panel into the timeline that replaced it', () => {
    const state = { kind: 'trackCorrection' }
    expect(migrateViewKey(state)).toBe(true)
    expect(state.kind).toBe('trackScheme')
    const live = { kind: 'trackPaths' }
    expect(migrateViewKey(live)).toBe(false)
    expect(live.kind).toBe('trackPaths')
  })

  it('migrates a saved UMAP panel to the cluster map that replaced it', () => {
    const state = { kind: 'umap' }
    expect(migrateViewKey(state)).toBe(true)
    expect(state.kind).toBe('clusterMap')
  })

  it('every track view is offered on the Track page', () => {
    const offered = pageViews('trackPage').map(v => v.key)
    expect(offered).toEqual(
      Object.entries(INTERACTIVE_VIEWS).filter(([, v]) => v.trackPage).map(([k]) => k))
    for (const k of ['trackPaths', 'trackDiagnostics', 'trackScheme'])
      expect(offered).toContain(k)
  })
})

// ── The rail's selection must actually REACH the plot it was picked for ──────────────────────────
//
// This is the shape of a bug that shipped: the Track canvas built its `series` by tagging every ticked
// population with the CANVAS's popType (`track`), while a track panel resolves its family from this
// registry (so `live`, the first one declared). `filterSeriesToPopType` then dropped all of them and the
// panels silently drew the whole segmentation — a picker on screen, clicked, reaching nothing.
//
// The fix is that the picker's rows carry their own family (`tkey`), so what follows is the round trip
// that must hold for EVERY family a track view declares.
describe('a picked population survives the trip to the request', () => {
  const TRACK_VIEWS = ['trackPaths', 'trackDiagnostics', 'trackScheme']

  it('every track view declares its families (without them the rail lists another plot’s)', () => {
    for (const key of TRACK_VIEWS) expect(popTypesFor(key).length).toBeGreaterThan(0)
  })

  it('a row ticked under any declared family arrives as `pops`', () => {
    for (const key of TRACK_VIEWS) {
      for (const fam of popTypesFor(key)) {
        // what the picker emits → what the canvas stores → what the panel asks under
        const target = parseTkey(tkey(fam.popType, 'memTom', '/T cells'))
        const resolved = resolvePopType({ dataSource: { popTypes: popTypesFor(key) } }, fam.popType)
        const p = cohortParams({ imageUids: ['i'], compareMode: 'image', series: [target],
                                 popType: resolved })
        expect([key, fam.popType, p.get('pops')])
          .toEqual([key, fam.popType, 'memTom/T cells'])
      }
    }
  })

  it('a series tagged with a family the panel is NOT showing is dropped — the old bug, pinned', () => {
    // 'track' populations asked for under the 'live' family: no error, no pops, whole segmentation
    const p = cohortParams({ imageUids: ['i'], compareMode: 'image', popType: 'live',
                             series: [{ popType: 'track', valueName: 'memTom', pop: '/T cells' }] })
    expect(p.get('pops')).toBeNull()
  })
})

describe('familiesElsewhere — what a page leaves out, and where it is', () => {
  it('Spatial lists regions only; the positions plot says where gates and clusters are', () => {
    const out = familiesElsewhere('popPositions', 'spatialAnalysis')
    const label = (popType: string) => popTypeLabel({ popType, granularity: 'cell' })
    expect(out).toContainEqual({ label: label('flow'), pages: ['Phenotype'] })
    expect(out).toContainEqual({ label: label('clust'), pages: ['Phenotype'] })
    expect(out).toContainEqual({ label: label('live'), pages: ['Phenotype', 'Behaviour'] })
    expect(out.map(f => f.label)).not.toContain(label('region'))
  })
  it('a family on no other page is not offered as elsewhere; no page → nothing', () => {
    expect(familiesElsewhere('popPositions', 'behaviourAnalysis').map(f => f.pages.join()))
      .toEqual(expect.arrayContaining(['Phenotype']))
    expect(familiesElsewhere('popPositions', null)).toEqual([])
    expect(familiesElsewhere('motifCards', 'spatialAnalysis')).toEqual([])
  })
})

describe('Phenotype offers tracked cells', () => {
  // A tracked population's cells (`P/_tracked`) are a cell-grain question too: a marker or shape on the
  // cells the tracker followed. The positions plot lists the Tracked family on Phenotype as on Behaviour.
  it('the positions plot lists the Tracked family on Phenotype', () => {
    expect(popTypesFor('popPositions', 'phenotype').map(o => o.popType).sort()).toEqual(['clust', 'flow', 'live'])
  })
})

describe('Behaviour page offers the behaviour cards', () => {
  it('motif and HMM state cards are listed on behaviourAnalysis, not on Phenotype', () => {
    expect(moduleViewKeys('behaviourAnalysis')).toEqual(expect.arrayContaining(['motifCards', 'hmmStateCards']))
    expect(moduleViewKeys('phenotype')).not.toContain('motifCards')
    expect(popTypesFor('motifCards', 'behaviourAnalysis')).toEqual([])
  })
})
