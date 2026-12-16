/**
 * The gating hierarchy as plots: one plot per (parent population × gate channel pair). Siblings
 * gated on the same parent and the same two channels (a quadrant set, a range split, a row of
 * rectangles) share ONE plot, the way they were drawn. Ordered depth-first, so a parent's plot comes
 * before its children's.
 *
 * Two consumers: the Analysis board's read-only "Gating strategy" montage (GatingStrategyView) and the
 * Gate page's "All gates" mode (GatingPlots), which lays out one drawable gate plot per group.
 */
import type { GateSpec, PopNode } from '../stores/gating'
import { popPath } from './popName'
import { isHistGate, HIST_AXIS } from '../plots/histGeometry'

export interface GateGroup {
  key: string                                   // `${parentPath}::${channel pair}` — stable per group
  parentPath: string; parentName: string
  gate: GateSpec                                // the first child's gate: axes + transforms of the plot
  children: { path: string; node: PopNode }[]   // the gated children drawn on it
}

// order-free: a gate drawn x=CD4,y=CD8 and its sibling drawn the other way round share a plot
const pairKey = (a: string, b: string) => [a, b].sort().join('~~')

/** Every gate group in the tree beneath `rootPath` (whose children are `nodes`), depth-first. */
export function gateGroups(nodes: PopNode[], rootPath = 'root', rootName = 'all events'): GateGroup[] {
  const out: GateGroup[] = []
  const walk = (parentPath: string, parentName: string, kids: PopNode[]) => {
    const groups = new Map<string, GateGroup>()
    for (const n of kids) if (n.gate) {
      const k = pairKey(n.gate.x_channel, n.gate.y_channel)
      let gr = groups.get(k)
      if (!gr) {
        gr = { key: `${parentPath}::${k}`, parentPath, parentName, gate: n.gate, children: [] }
        groups.set(k, gr)
      }
      gr.children.push({ path: popPath(parentPath, n.name), node: n })
    }
    out.push(...groups.values())
    for (const n of kids) walk(popPath(parentPath, n.name), n.name, n.children ?? [])
  }
  walk(rootPath, rootName, nodes)
  return out
}

/** Path → parent path for every population in the tree. */
function parentsOf(nodes: PopNode[]): Map<string, string> {
  const out = new Map<string, string>()
  const walk = (parent: string, kids: PopNode[]) => {
    for (const n of kids) { const p = popPath(parent, n.name); out.set(p, parent); walk(p, n.children ?? []) }
  }
  walk('root', nodes)
  return out
}

/**
 * The groups on the gating PATH to each of `pops`: the plots whose parent is an ancestor of one of
 * them (the plot that defines the pop, and every plot upstream of it). A path shared by two pops is
 * kept once. Pops not in the tree are ignored.
 */
export function groupsToward(groups: GateGroup[], nodes: PopNode[], pops: string[]): GateGroup[] {
  const parents = parentsOf(nodes)
  const onPath = new Set<string>()
  for (const pop of pops) {
    let p = parents.get(pop)
    while (p !== undefined && !onPath.has(p)) { onPath.add(p); p = parents.get(p) }
  }
  return groups.filter(g => onPath.has(g.parentPath))
}

/** The gate-plot settings that show `gate` as it was drawn: on its parent, its channels, its transforms. */
export function definingPlotState(parent: string, gate: GateSpec) {
  return {
    kind: 'single', parent,
    x: gate.x_channel,
    // a 1D gate (range / bisector) was drawn on its channel's histogram
    y: isHistGate(gate) ? HIST_AXIS : gate.y_channel,
    xt: gate.x_transform.kind, yt: gate.y_transform.kind,
    // an asinh gate opens at its own cofactor, so its outline and the dots sit where they were drawn
    xcof: gate.x_transform.kind === 'asinh' ? gate.x_transform.cofactor : undefined,
    ycof: gate.y_transform.kind === 'asinh' ? gate.y_transform.cofactor : undefined,
  }
}

/** The ticked pops that narrow "All gates": the global ticks minus viewer selections, only from 2 up. */
export function narrowingPops(ticked: string[], transient: string[]): string[] {
  const t = new Set(transient)
  const pops = ticked.filter(p => !t.has(p))
  return pops.length >= 2 ? pops : []
}

/** A tick set's identity, order-free — what "Show all" remembers so new ticks narrow again. */
export const tickSignature = (pops: string[]) => [...pops].sort().join('\n')
