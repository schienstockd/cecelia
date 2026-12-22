// What a person and Claude Code left on the four T cell movies: a conversation on the Workbench, with the
// pictures Claude drew for it (figures/, drawn once from the movies' tracks: speed per track, from the
// cell tables; a retake does not redraw them, so redraw them and check the answers when those tracks change), and an analysis board. The
// posters "How does a question become a figure?" and "What goes in the paper?" show them.

import type { Action, FixtureBoard, FixtureConversation } from './spec.ts'

export const STATE = 'live.cell.hmm.state.movement_3'
export const TYPES = ['/qc/OTI', '/qc/non-OTI/gBT', '/qc/non-OTI/P14'].map(p => `live::Tcells${p}/_tracked`)

const ALL = 'css:.sel-table thead input[type="checkbox"]'
/** Every movie of the set: the first click clears the one in focus, the second ticks all. */
export const EVERY_MOVIE: Action[] = [{ click: ALL }, { click: ALL }]

/** The plots' settings: no legend, and type that reads on A1. An x title of ' ' is left blank. */
export const look = (o: Record<string, unknown> = {}) => ({
  jitter: 'sina', pointSize: 3, pointOpacity: 0.35, colorData: true, superplot: true, legend: false, logScale: false, grid: false,
  rotateXLabel: false, rotateXAngle: 45, rotate: false, facetBy: 'none', yMin: '', yMax: '', palette: 'standard', userColors: '',
  title: '', labX: ' ', labY: '', fontSize: 17, heatmapScale: 'minmax', heatmapValues: false, statsEnabled: false, statsTest: 'auto',
  statsShowNs: false, statsUseStars: false, statsUseLetters: false, statsPaired: false, ...o })

const measured = (measure: string, labY: string) => ({ specId: 'track_measures', popType: 'live', chartType: 'boxplot', measure, sel: TYPES, vis: look({ labY }) })
export const SPEED = measured('live.track.speed', 'speed (µm/min)')
export const STRAIGHTNESS = measured('live.track.straightness', 'straightness')
export const STATE_SHARE = { specId: 'hmm_state_frequency', popType: 'live', chartType: 'stacked100', measure: STATE, sel: TYPES,
  vis: look({ labY: 'share of time', legend: true, title: ' ' }) }

export const CONVERSATION: FixtureConversation = {
  title: 'Do the three T cell types move differently?',
  about: 'Three T cell types in the same mice.',
  rounds: [
    { question: 'Do they all move at the same speed?', answer: 'About the same: 18, 17 and 16 µm/min.',
      figure: 'speed-by-type.png', title: 'Speed of each track', verdict: 'good' },
    { question: 'Is it the same in all four movies?', answer: 'Yes. The movies differ more than the cell types do.',
      figure: 'speed-by-movie.png', title: 'Median speed, a line is a movie', verdict: 'good' },
    { question: 'Could the label hide a difference?', answer: 'A brighter cell is no slower. But each type has its own label, so these movies cannot rule it out.',
      figure: 'speed-by-brightness.png', title: 'Speed by brightness', verdict: 'unsure', suggested: true, note: 'Swap the labels next time.' },
  ],
}

/** A dot an image: few, so large. */
const MEANS = (vis: Record<string, unknown>) => ({ ...vis, pointSize: 8, pointOpacity: 0.75 })
/** Speed large, straightness and the movement states beside it, on a landscape A4. */
export const BOARD: FixtureBoard = {
  name: 'Figure 2', sheet: 'a4-landscape', cols: 3, rows: 2, slotAreas: ['1 / 1 / 3 / 3', '1 / 3 / 2 / 4', '2 / 3 / 3 / 4'],
  shared: { compareMode: 'summarised', scope: 'local', compareAttr: '', compareAttr2: '', attrOrder: {}, sel: [], vis: look(), poolGroups: false,
            designApplied: false, dots: 'image', manualApply: false, stagedSel: [] },
  plots: [{ ...SPEED, title: 'Speed', vis: MEANS(SPEED.vis) }, { ...STRAIGHTNESS, title: 'Straightness', vis: MEANS(STRAIGHTNESS.vis) }, { ...STATE_SHARE, title: 'Time in each movement state' }],
}
