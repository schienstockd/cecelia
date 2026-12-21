// The map of Cecelia — what the sidebar can't say: what each page is for, which page summarises the populations it defines, and which guide teaches it. ONLY that.
// Everything else about a page (label, icon, group, order, hover tip) is `navGroups.ts`'s, and what a
// guide needs is its own prereqs — so this file never restates them (WORKFLOW_RECIPES_PLAN → *The
// map*, "one source"). Three things read it: `utils/guideMap.ts` (which page a guide teaches, so recipe
// steps land on pages), user-docs/README.md (generated from it — `utils/userDocs.ts`), and the checks in
// `utils/guideMap.test.ts` (every sidebar page has an entry; every guide and pair exists).
//
// Keyed by sidebar route. A renamed page is a one-line change in navGroups.ts; nothing here moves.

export interface MapEntry {
  what: string          // what it's for, one line, no trailing period — the README's cell
  pairedWith?: string   // the page that summarises what this one defines (Gate → Phenotype)
  guide?: string        // the guide that teaches it, if one exists
  claude?: string       // what Claude MAKES on this page — the README's Claude column. Only
                        // pages where it creates something you keep; Kiwi reads every page, so a
                        // badge for reading would mark them all. Which pages: CLAUDE_MAKES below.
}

export const MAP: Record<string, MapEntry> = {
  // Data
  '/manage-images':  { what: 'Add, organise, copy, move and export images', guide: 'import-images' },
  '/preprocess':     { what: 'Crop, project or resample into a new image', guide: 'preprocess-images' },
  '/metadata':       { what: 'Pixel size, channel names, groups and the experiment design', guide: 'fix-metadata' },
  '/cleanup':        { what: 'Drift correction, bleedthrough and autofluorescence, denoise', guide: 'drift-correct' },
  '/model-training': { what: 'Train your own denoise or flow models', guide: 'train-flow-model' },
  '/segment':        { what: 'Find cells, with segmentation QC', guide: 'segment-an-image' },
  // Populations — define who the cells are
  '/gate':           { what: 'Draw gates on cell measures, like flow cytometry', pairedWith: '/phenotype', guide: 'gate-populations',
                      claude: 'Claude Code proposes a gate; keep or delete it' },
  '/track':          { what: 'Link cells over time; gate tracks', pairedWith: '/behaviour', guide: 'track-cells' },
  '/clust-cells':    { what: 'Group cells by phenotype across a set', pairedWith: '/phenotype', guide: 'cluster-cells',
                      claude: 'Claude Code groups clusters into populations; keep or delete' },
  '/clust-tracks':   { what: 'Group tracks by behaviour', pairedWith: '/behaviour', guide: 'cluster-tracks' },
  '/regions':        { what: 'Find tissue neighbourhoods', pairedWith: '/spatial', guide: 'cluster-regions' },
  // Explore — summarise those populations
  '/phenotype':      { what: 'Counts and proportions per population, across images', guide: 'check-populations' },
  '/behaviour':      { what: 'Speed, HMM states and other track measures', guide: 'behaviour-states' },
  '/spatial':        { what: 'Neighbours, interactions, contacts — build the graph first', guide: 'spatial-analysis' },
  // Analysis — your own figures and notes
  '/analysis':       { what: 'Combine any plots across pages and images; export PDF or CSV', guide: 'build-plots',
                      claude: 'Claude Code builds a board of plots for you' },
  '/workbench':      { what: 'One set on one canvas: plots, figures, images and runs together',
                      claude: 'Claude Code adds plots to it, marked ✦' },
  '/blackboard':     { what: 'Notes for an open question, versioned, tagged good or bad', guide: 'use-the-blackboard',
                      claude: 'Kiwi replies you save land here; Claude Code writes entries' },
  '/notebooks':      { what: 'Pluto (Julia) notebooks for what the board can’t do', guide: 'create-a-notebook',
                      claude: 'Claude Code writes a notebook for you' },
  '/animation':      { what: 'Keyframe a fly-through of one image into a movie', guide: 'build-an-animation' },
  '/batch-movies':   { what: 'One movie setup, one timelapse movie per image', guide: 'record-a-movie' },
  '/movies':         { what: 'Play the movies this project has rendered',
                      claude: 'Claude Code makes a figure of a cell for you' },
  // Pipeline — run many images
  '/tasks':          { what: 'Everything running or finished; history of past runs' },
  '/chain':          { what: 'Wire the steps you settled on into a chain; run it over a set', guide: 'run-a-chain',
                      claude: 'Claude Code designs the chain, and runs it if you say yes' },
}

// Every observer tool that creates something (kind `add` in mcp/cecelia_mcp/tools.json) → the sidebar
// page it lands on, or null for one that lands off the sidebar.
// `utils/guideMap.test.ts` reads tools.json: a new add tool fails it until it's classified here, and
// these pages and the `claude` lines above must agree — so the ✦ can't drift from what Claude can do.
export const CLAUDE_MAKES: Record<string, string | null> = {
  add_analysis_board: '/analysis',
  add_to_canvas: '/workbench',
  add_gate: '/gate',
  add_boolean_pop: '/gate',
  add_filter_pop: '/gate',
  add_cluster_pops: '/clust-cells',   // also track runs (/clust-tracks) — one page per tool here
  create_blackboard_entry: '/blackboard',
  create_notebook: '/notebooks',
  create_chain: '/chain',
  add_figure: '/movies',             // figures share the movie list
  add_roi_set: null,                 // the viewer's ROI list — a window, not a sidebar page
  add_plot_note: null,               // a badge on the plot, on whichever page holds it
  state_claim: '/blackboard',        // a claim is a Blackboard entry with its checks as sections
  append_lab_log: null,   // the lab log is a panel, not a sidebar page
}

// One line under each sidebar group's heading — the README's.
export const GROUP_BLURB: Record<string, string> = {
  Data: 'Get images in and ready',
  Populations: 'Define who the cells are',
  Explore: 'Summarise those populations across images',
  Analysis: 'Your own figures and notes',
  Pipeline: 'Run many images',
}
