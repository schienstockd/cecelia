// The viewer's Edit mode, the pure half: what the server says about a mask's edits, the keys, the
// outlines and the wording. State and requests are `composables/useVwLabelEdit.ts`; the pixels change
// on the server (`api/src/label_edits_api.jl`, docs/todo/CORRECTION_DIRECT_PLAN.md → P2).

/** GET `/api/labels/edits`, and what every POST answers with. */
export interface LabelEditState {
  valueName: string
  /** the log's last line — sent back with each edit, and part of the mask's URL */
  seq: number
  /** edits not in the measures yet */
  pending: number
  /** the action Undo / Redo would act on, or null */
  undo: string | null
  redo: string | null
  /** edits waiting that were drawn on a mask since replaced */
  foreign: number
  /** why this segmentation can't be edited, or null */
  blocked: string | null
  /** a task is writing this mask: edits wait */
  updating?: boolean
  /** how the cells were last measured, `null` when no run on record says; only GET sends it */
  measured?: MeasureSettings | null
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

/** A row run of one cell's pixels: `[x, y, length]`, level-0 pixels. */
export type CellRun = [number, number, number]
/** GET `/api/labels/edits/cell`: a cell at one timepoint, plane by plane. `cell: 0` is background. */
export interface EditCell { cell: number; planes: { z: number; runs: CellRun[] }[] }

export type EditTool = 'select' | 'draw'
export const EDIT_TOOLS: { value: EditTool; name: string; key: string; tip: string }[] = [
  { value: 'select', name: 'Select', key: 'V', tip: 'Click a cell, Shift+click adds another' },
  { value: 'draw', name: 'Draw', key: 'D', tip: 'Drag around a cell on this plane' },
]

/** Edit's rows in the viewer's shortcuts popover. */
export const EDIT_SHORTCUTS: { keys: string; what: string }[] = [
  ...EDIT_TOOLS.map(t => ({ keys: t.key, what: `${t.name}: ${t.tip.toLowerCase()}` })),
  { keys: 'M', what: 'Merge the selected cells' },
  { keys: 'Delete', what: 'Delete the selected cells' },
  { keys: 'Ctrl + Z', what: 'Undo, with Shift: redo' },
  { keys: 'Shift + drag', what: 'Pan' },
  { keys: 'Esc', what: 'Drop the stroke, then the selection' },
]

export type EditCommand =
  | { do: 'tool'; tool: EditTool }
  | { do: 'undo' | 'redo' | 'merge' | 'delete' | 'escape' }

/** What a key press means while Edit is on, or null when it isn't Edit's. */
export function editCommand(
  e: Pick<KeyboardEvent, 'key' | 'ctrlKey' | 'metaKey' | 'shiftKey' | 'altKey'>,
): EditCommand | null {
  const k = e.key.toLowerCase()
  if (e.ctrlKey || e.metaKey) return k === 'z' && !e.altKey ? { do: e.shiftKey ? 'redo' : 'undo' } : null
  if (e.altKey) return null
  if (k === 'escape') return { do: 'escape' }
  if (k === 'delete' || k === 'backspace') return { do: 'delete' }
  if (k === 'm') return { do: 'merge' }
  const tool = EDIT_TOOLS.find(t => t.key.toLowerCase() === k)
  return tool ? { do: 'tool', tool: tool.value } : null
}

/** Does this element take typed text? Edit's letters stay off there, but not on a toggle or a slider. */
export function takesText(el: { tagName?: string; type?: string; isContentEditable?: boolean } | null): boolean {
  if (!el) return false
  if (el.isContentEditable) return true
  if (/^(TEXTAREA|SELECT)$/.test(el.tagName ?? '')) return true
  return el.tagName === 'INPUT' && !/^(checkbox|radio|range|button)$/.test(el.type ?? 'text')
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

/** "Planes 6, 8" (counted from 0, as the z slider reads). */
export const planesText = (cell: EditCell): string =>
  `${cell.planes.length === 1 ? 'Plane' : 'Planes'} ${cell.planes.map(p => p.z).join(', ')}`

/** The one line on the image: what a drag does now. */
export function editHint(tool: EditTool, selected: number, onPlane: boolean): string {
  if (tool === 'select') return selected ? 'Shift+click adds a cell' : 'Click a cell'
  if (selected === 1) return onPlane ? 'Drag around the cell to redraw it, or elsewhere to add one' : 'Drag over the dashed outline to add it here'
  return 'Drag around a cell to add it'
}

/** What an edit did, in the panel. */
export function outcomeText(outcome: string, cell: number): string {
  switch (outcome) {
    case 'replaced': return `Redrew cell ${cell}`
    case 'added': return `Added cell ${cell} to this plane`
    case 'new': return `New cell ${cell}`
    case 'merge': return `Merged into cell ${cell}`
    case 'delete': return 'Deleted'
    case 'undo': return 'Undone'
    case 'redo': return 'Redone'
    case 'discarded': return 'Old edits discarded'
    default: return ''
  }
}
