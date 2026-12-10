// THE sidebar navigation catalogue — the one list of module pages, their groups and their order.
//
// Extracted from AppSidebar.vue because three surfaces must agree on it: the sidebar renders it, the
// view-profile editor offers it (you can only curate pages that exist), and the guide picker checks a
// guide's pages against it. A second copy of this list is how a page ends up offerable but unroutable.
// Route paths must match `frontend/src/main.ts`; `meta.label` there is the router's own copy.

import type { CustomCategory } from '../stores/customModules'

export interface NavItem {
  to: string
  label: string
  icon: string
  tip: string
  disabled?: boolean
  soon?: boolean
  requiresProject?: boolean
}

export interface NavGroup { heading: string; items: NavItem[] }

// The four analysis stages' colour (GUI_CLARITY_PLAN Decision 15): it tints only the sidebar group
// heading and the active page's bar — never a dot per row, and always next to its label (the warm hues
// merge under red-green colour blindness). Groups with no stage (Pipeline, Custom) get none.
const STAGE_TINT: Record<string, string> = {
  Data: 'var(--cc-stage-data)',
  Populations: 'var(--cc-stage-populations)',
  Explore: 'var(--cc-stage-explore)',
  Analysis: 'var(--cc-stage-analysis)',
}
export function stageTint(heading: string): string | null {
  return STAGE_TINT[heading] ?? null
}

// Grouped by pipeline stage, not by "everything is analysis":
//   Data        — get images in and ready (import → segment)
//   Populations — the modules that DEFINE populations (gate / track / cluster cells / cluster tracks)
//   Explore     — modules that USE those populations to explore their properties (phenotype/behaviour/spatial)
//   Analysis    — the only free-form analysis surfaces (board + notebooks)
//   Pipeline    — orchestration (tasks + whiteboard); Settings lives in the footer, not here.
export const NAV_GROUPS: NavGroup[] = [
  {
    heading: 'Data',
    items: [
      { to: '/manage-images', label: 'Manage images', icon: 'pi-upload', tip: 'Add, organise and export images.', requiresProject: true },
      { to: '/preprocess', label: 'Preprocessing', icon: 'pi-image', tip: 'Crop, project or resample the image into a new one.', requiresProject: true },
      { to: '/metadata', label: 'Metadata', icon: 'pi-tag',      tip: 'Edit channel names, colours and other image metadata.', requiresProject: true },
      { to: '/cleanup',  label: 'Cleanup',  icon: 'pi-brush-cleaning', tip: 'Correct and denoise images before segmentation.', requiresProject: true },
      { to: '/model-training', label: 'Model training', icon: 'pi-sync', tip: 'Train and manage models (optical-flow segmentation, denoise).', requiresProject: true },
      { to: '/segment',  label: 'Segment',  icon: 'pi-th-large', tip: 'Run cell segmentation (Cellpose, optical flow, …).', requiresProject: true },
    ],
  },
  {
    heading: 'Populations',
    items: [
      { to: '/gate',    label: 'Gate',    icon: 'pi-chart-scatter', tip: 'FlowJo-style manual gating on segmented populations.', requiresProject: true },
      { to: '/track',   label: 'Track',   icon: 'pi-share-alt',     tip: 'Track segmented or gated cells over time (btrack).', requiresProject: true },
      { to: '/clust-cells',  label: 'Cluster cells',  icon: 'pi-palette', tip: 'Leiden cluster cells (intensities + morphology), then define populations from clusters.', requiresProject: true },
      { to: '/clust-tracks', label: 'Cluster tracks', icon: 'pi-sitemap', tip: 'Leiden cluster tracks (motility + HMM/behaviour), then define populations from clusters.', requiresProject: true },
      // Region clustering DEFINES populations (the `region` pop type) on the same ClusterPlots +
      // PopulationManager as its two siblings above, so it belongs here rather than under Explore.
      { to: '/regions',      label: 'Cluster regions', icon: 'pi-objects-column', tip: 'Cluster cells into spatial regions by neighbourhood composition, then define region populations.', requiresProject: true },
    ],
  },
  {
    heading: 'Explore',
    items: [
      { to: '/phenotype', label: 'Phenotype', icon: 'pi-percentage', tip: 'Summarise populations — counts / proportion of each population across images.', requiresProject: true },
      { to: '/behaviour', label: 'Behaviour', icon: 'pi-chart-bar',  tip: 'Summary plots of cell/track measures (speed, HMM states, …).', requiresProject: true },
      { to: '/spatial',   label: 'Spatial',   icon: 'pi-map',        tip: 'Neighbour graph, cell interactions, contacts and aggregates.', requiresProject: true },
    ],
  },
  {
    heading: 'Analysis',
    items: [
      { to: '/analysis',   label: 'Analysis board', icon: 'pi-clone',     tip: 'Free-form canvas combining plots across modules, images and segmentations.', requiresProject: true },
      { to: '/workbench',  label: 'Workbench',      icon: 'pi-layout-dashboard',  tip: 'One set on one canvas, to discuss with Claude Code.', requiresProject: true },
      { to: '/blackboard', label: 'Blackboard',     icon: 'pi-align-left', tip: 'Shared Markdown notes and diagrams — the working record of an analysis.', requiresProject: true },
      { to: '/notebooks',  label: 'Notebooks',      icon: 'pi-file-code',      tip: 'Pure-Julia downstream analysis in Pluto notebooks (load objects, pop_df, plot, export).', requiresProject: true },
      { to: '/animation', label: 'Animation',      icon: 'pi-video', tip: 'Capture viewer snapshots and record them as movies (channels, populations, colour-by).', requiresProject: true },
      { to: '/batch-movies', label: 'Batch movies', icon: 'pi-images', tip: 'Author one config (channels, overlays, colour-by) and generate a timelapse mp4 for every selected image.', requiresProject: true },
      { to: '/movies',    label: 'Movies & figures', icon: 'pi-play-circle', tip: 'Play the project\'s movies and view its still figures — native player with adjustable speed and zoom.', requiresProject: true },
    ],
  },
  {
    heading: 'Pipeline',
    items: [
      { to: '/tasks',    label: 'Tasks',      icon: 'pi-list-check', tip: 'View and manage all running and completed analysis tasks.' },
      { to: '/chain',    label: 'Chains', icon: 'pi-workflow',        tip: 'Wire tasks into a chain and run it over a set.', requiresProject: true },
    ],
  },
]

// Places, not steps (docs/todo/FLOW_RAIL_PLAN.md): project-wide pages you GO to, rather than steps you
// work through on a set's images. They never appear as rail rows or in the page list. The sidebar shows
// ICON_ROW_ROUTES as an icon row above the flow, in this order; Tasks is monitoring, so it sits in the
// header beside the lab log (`HeaderLaunchers.vue`).
export const ICON_ROW_ROUTES: readonly string[] = ['/workbench', '/analysis', '/notebooks', '/blackboard', '/movies', '/chain']
export const PLACE_ROUTES: readonly string[] = [...ICON_ROW_ROUTES, '/tasks']

/** The icon row's items, in order, from whatever groups are shown (a view profile may hide one). */
export function placeItems(groups: NavGroup[]): NavItem[] {
  const all = groups.flatMap(g => g.items)
  return ICON_ROW_ROUTES.flatMap(to => all.filter(i => i.to === to))
}

/** The groups without the places (the page list under the flow); a group left empty is dropped. */
export function withoutPlaces(groups: NavGroup[], drop: ReadonlySet<string> = new Set()): NavGroup[] {
  return groups
    .map(g => ({ ...g, items: g.items.filter(i => !PLACE_ROUTES.includes(i.to) && !drop.has(i.to)) }))
    .filter(g => g.items.length)
}

// User custom-module categories that have NO built-in page get their own generic page + nav entry
// (docs/CUSTOM_MODULES.md). Tasks in an existing category surface on that category's real page, so
// only `builtin === false` categories appear here. Group is hidden entirely when there are none.
/** A custom category's page name as the sidebar shows it ('myLabTools' → 'My Lab Tools'). */
export function prettifyCategory(name: string): string {
  const spaced = name.replace(/([a-z0-9])([A-Z])/g, '$1 $2').replace(/[_-]+/g, ' ').trim()
  return spaced.charAt(0).toUpperCase() + spaced.slice(1)
}
export function customNavGroup(categories: CustomCategory[]): NavGroup | null {
  const items = categories
    .filter(c => !c.builtin)
    .map<NavItem>(c => ({
      to: `/custom/${c.name}`,
      label: prettifyCategory(c.name),
      icon: 'pi-wrench',
      tip: `Custom module: ${c.funNames.join(', ')}`,
      requiresProject: true,
    }))
  return items.length ? { heading: 'Custom', items } : null
}

/** The full menu: the static pipeline groups plus the custom-module group when the user has one. */
export function allNavGroups(categories: CustomCategory[]): NavGroup[] {
  const custom = customNavGroup(categories)
  return custom ? [...NAV_GROUPS, custom] : NAV_GROUPS
}

/** The heading of the group holding `path` — a page or a sub-route of one (`/custom/x/y` under
 *  `/custom/x`) — or null when no menu item leads there. */
export function navGroupFor(groups: NavGroup[], path: string): string | null {
  for (const g of groups) {
    if (g.items.some(i => i.to === path || path.startsWith(i.to + '/'))) return g.heading
  }
  return null
}

/** The menu item for exactly `path` (its label + icon), or null — for a button that sends you there. */
export function navItemFor(groups: NavGroup[], path: string): NavItem | null {
  for (const g of groups) {
    const hit = g.items.find(i => i.to === path)
    if (hit) return hit
  }
  return null
}

/** A page's menu label, for messages that must name a page rather than show a raw path. */
export function navLabelFor(groups: NavGroup[], path: string): string {
  return navItemFor(groups, path)?.label ?? path
}
