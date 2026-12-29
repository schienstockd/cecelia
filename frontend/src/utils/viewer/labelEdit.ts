// The viewer's Edit mode, the pure half: what the server says about a mask's edits, the keys, the
// outlines and the wording. State and requests are `composables/useVwLabelEdit.ts`; the pixels change
// on the server (`api/src/label_edits_api.jl`, docs/todo/CORRECTION_DIRECT_PLAN.md → P2).

import { undoKey } from '../undoKey'

/** GET `/api/labels/edits`, and what every POST answers with. */
export interface LabelEditState {
  valueName: string
  /** the log's last line — sent back with each edit, and part of the mask's URL */
  seq: number
  /** edits not in the measures yet */
  pending: number
  /** the task that writes them (`updateFun`) */
  updateWith?: string | null
  /** the action Undo / Redo would act on, or null */
  undo: string | null
  redo: string | null
  /** edits waiting that were drawn on a mask since replaced */
  foreign: number
  /** why this segmentation can't be edited, or null */
  /** Its other masks (`nuc`, `halo`): they follow the edits on *Update measures*, not before. */
  alsoMasks: string[]
  blocked: string | null
  /** a task is writing this mask: edits wait */
  updating?: boolean
  /** the edits that change tracks: `stale` were made on tracks since replaced, `blocked` = why tracks can't be
   *  edited now, `stamp` names the stored tracks (null: none), `toMeasure`: writing the edits measures them. */
  tracks?: { pending: number; stale: number; blocked: string | null; stamp: string | null; toMeasure?: boolean }
  /** how the cells were last measured, `null` when no run on record says; only GET sends it */
  measured?: MeasureSettings | null
  /** the same for the tracks */
  trackMeasured?: TrackMeasureSettings | null
  /** without that record: whether the cell table holds means or medians */
  tableIntensity?: 'mean' | 'median' | null
}

/** What *Update measures* measures with (the Measure labels task's settings). */
export interface MeasureSettings {
  intensityValueName: string
  intensityMeasure: 'mean' | 'median'
  gaussianFilter: number
  extendedMeasures: boolean
}

/** What it measures the tracks with (the Track measures task's settings). */
export interface TrackMeasureSettings { dims: 'auto' | '2D' | '3D'; windowMinutes: number }

/** A row run of one cell's pixels: `[x, y, length]`, level-0 pixels. */
export type CellRun = [number, number, number]
/** GET `/api/labels/edits/cell`: a cell at one timepoint, plane by plane. `cell: 0` is background. */
export interface EditCell { cell: number; planes: { z: number; runs: CellRun[] }[] }

export type EditTool = 'select' | 'draw' | 'paint' | 'erase' | 'split'
export const EDIT_TOOLS: { value: EditTool; name: string; key: string; tip: string }[] = [
  { value: 'select', name: 'Select', key: 'V', tip: 'Click a cell, Shift+click adds another' },
  { value: 'draw', name: 'Draw', key: 'D', tip: 'Drag around a cell on this plane' },
  { value: 'paint', name: 'Paint', key: 'B', tip: 'Brush onto the selected cell, Alt erases' },
  { value: 'erase', name: 'Erase', key: 'E', tip: 'Brush away the selected cells, or any cell with none selected' },
  { value: 'split', name: 'Split', key: 'S', tip: 'Drag a line across a cell to cut it on every plane' },
]

/** A drag on the image, in level-0 pixels, from the press until the server has answered it. */
export interface EditStroke { id: number; tool: Exclude<EditTool, 'select'>; size: number; pts: [number, number][] }

export const isBrush = (tool: EditTool): tool is 'paint' | 'erase' => tool === 'paint' || tool === 'erase'
/** Brush width in level-0 pixels. */
export const BRUSH = { min: 1, max: 100, start: 8 }
export const clampBrush = (n: number): number =>
  Number.isFinite(n) ? Math.min(BRUSH.max, Math.max(BRUSH.min, Math.round(n))) : BRUSH.start
/** The next size up (1) or down (-1), in steps of about a tenth. */
export const stepBrush = (size: number, by: 1 | -1): number => clampBrush(size + by * Math.max(1, Math.round(size / 10)))

/** Edit's rows in the viewer's shortcuts popover. */
export const EDIT_SHORTCUTS: { keys: string; what: string }[] = [
  ...EDIT_TOOLS.map(t => ({ keys: t.key, what: `${t.name}: ${t.tip.toLowerCase()}` })),
  { keys: '[ / ]', what: 'Smaller / larger brush' },
  { keys: 'F', what: 'Fill the planes missing between those the cell is on' },
  { keys: 'M', what: 'Merge the selected cells' },
  { keys: 'Delete', what: 'Delete the selected cells' },
  { keys: 'Ctrl + Z', what: 'Undo, with Shift: redo' },
  { keys: 'Shift + drag', what: 'Pan' },
  { keys: 'Esc', what: 'Drop the stroke, then the selection' },
]

export type EditCommand =
  | { do: 'tool'; tool: EditTool }
  | { do: 'brush'; by: 1 | -1 }
  | { do: 'undo' | 'redo' | 'fill' | 'merge' | 'delete' | 'escape' }

/** What a key press means while Edit is on, or null when it isn't Edit's. */
export function editCommand(
  e: Pick<KeyboardEvent, 'key' | 'ctrlKey' | 'metaKey' | 'shiftKey' | 'altKey'> & { target?: EventTarget | null },
): EditCommand | null {
  const k = e.key.toLowerCase()
  if (e.ctrlKey || e.metaKey) {
    const history = undoKey(e)
    return history && { do: history }
  }
  if (e.altKey) return null
  if (k === 'escape') return { do: 'escape' }
  if (k === 'delete' || k === 'backspace') return { do: 'delete' }
  if (k === 'f') return { do: 'fill' }
  if (k === 'm') return { do: 'merge' }
  if (k === '[' || k === ']') return { do: 'brush', by: k === ']' ? 1 : -1 }
  const tool = EDIT_TOOLS.find(t => t.key.toLowerCase() === k)
  return tool ? { do: 'tool', tool: tool.value } : null
}

/** The plane to trace against: the cell's nearest plane, when it isn't on plane `z` (ties: the lower). */
export function ghostPlane(cell: EditCell | null, z: number): EditCell['planes'][number] | null {
  if (!cell?.planes.length || cell.planes.some(p => p.z === z)) return null
  return [...cell.planes].sort((a, b) => Math.abs(a.z - z) - Math.abs(b.z - z) || a.z - b.z)[0]
}

/** The pixel edges round a set of row runs, as an SVG path in the runs' own pixels. */
export function runsOutline(runs: CellRun[]): string {
  const rows = new Map<number, [number, number][]>()
  for (const [x, y, n] of runs) rows.set(y, [...(rows.get(y) ?? []), [x, x + n]])
  // runs of one row, joined where they touch (a cell crossing two store chunks comes in two)
  for (const [y, segs] of rows) {
    segs.sort((a, b) => a[0] - b[0])
    const out: [number, number][] = []
    for (const s of segs) {
      const last = out[out.length - 1]
      if (last && s[0] <= last[1]) last[1] = Math.max(last[1], s[1])
      else out.push([s[0], s[1]])
    }
    rows.set(y, out)
  }
  const d: string[] = []
  const minus = (segs: [number, number][], cut: [number, number][]) => {
    let left = segs.map(s => [...s] as [number, number])
    for (const [c0, c1] of cut) left = left.flatMap(([a, b]): [number, number][] =>
      c1 <= a || c0 >= b ? [[a, b]] : [...(c0 > a ? [[a, c0] as [number, number]] : []), ...(c1 < b ? [[c1, b] as [number, number]] : [])])
    return left
  }
  for (const [y, segs] of rows) {
    for (const [a, b] of segs) d.push(`M${a} ${y}V${y + 1}`, `M${b} ${y}V${y + 1}`)
    for (const [a, b] of minus(segs, rows.get(y - 1) ?? [])) d.push(`M${a} ${y}H${b}`)
    for (const [a, b] of minus(segs, rows.get(y + 1) ?? [])) d.push(`M${a} ${y + 1}H${b}`)
  }
  return d.join('')
}

/** Does the cell skip a plane between two it is on? */
export const hasGap = (cell: EditCell): boolean => {
  const zs = cell.planes.map(p => p.z)
  return zs.length > 0 && Math.max(...zs) - Math.min(...zs) + 1 > new Set(zs).size
}

/** "Planes 6, 8" (counted from 0, as the z slider reads). */
export const planesText = (cell: EditCell): string =>
  `${cell.planes.length === 1 ? 'Plane' : 'Planes'} ${cell.planes.map(p => p.z).join(', ')}`

/** The one line on the image: what a drag does now. */
export function editHint(tool: EditTool, selected: number, onPlane: boolean, gone = false): string {
  if (tool === 'select') return selected ? 'Shift+click adds a cell' : 'Click a cell'
  if (tool === 'paint') return selected === 1 ? 'Paint onto the selected cell, Alt erases' : 'Paint a new cell'
  if (tool === 'erase') return gone ? 'Select a cell, or press Esc to erase from any' : !selected ? 'Erase from any cell' : `Erase from the selected cell${selected === 1 ? '' : 's'}`
  if (tool === 'split') return gone ? 'Click a cell to split' : selected === 1 ? 'Drag a line across the selected cell' : 'Drag a line across a cell'
  if (selected === 1) return onPlane ? 'Drag around the cell to redraw it, or elsewhere to add one' : 'Drag over the dashed outline to add it here'
  return 'Drag around a cell to add it'
}

/** The logged actions by name, for Undo and Redo. */
const ACTION_NAMES: Record<string, string> = {
  draw: 'draw', paint: 'paint', erase: 'erase', split: 'split', fill: 'fill planes', merge: 'merge', delete: 'delete',
  track_link: 'link', track_break: 'break', track_points_remove: 'take out cell', track_remove: 'remove track',
  track_give_back: 'give track', track_start: 'start a track', track_add: 'add to track',
}
export const actionName = (action: string | null | undefined): string => ACTION_NAMES[action ?? ''] ?? ''

/** What an edit did, on the image. `action`: what an undo or redo was of. */
export function outcomeText(outcome: string, cell: number, action?: string | null): string {
  const name = actionName(action)
  switch (outcome) {
    case 'replaced': return `Redrew cell ${cell}`
    case 'added': return `Added cell ${cell} to this plane`
    case 'new': return `New cell ${cell}`
    case 'paint': return `Painted onto cell ${cell}`
    case 'erase': return 'Erased'
    case 'split': return `Split off cell ${cell}`
    case 'fill': return `Filled the missing planes of cell ${cell}`
    case 'fill_part': return `Filled cell ${cell}, except where other cells are in the way`
    case 'merge': return `Merged into cell ${cell}`
    case 'delete': return 'Deleted'
    case 'undo': return name ? `Undone: ${name}` : 'Undone'
    case 'redo': return name ? `Redone: ${name}` : 'Redone'
    case 'discarded': return 'Old edits discarded'
    default: return ''
  }
}
