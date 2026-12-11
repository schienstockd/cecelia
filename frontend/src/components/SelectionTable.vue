<script setup lang="ts" generic="Row extends Record<string, any>">
// THE canonical table (docs/ui/PRIMITIVES.md). Rows and columns anywhere in the app.
//
// It began as the single-select COMPARISON table — pick one option where the reason to prefer one is
// a set of comparable numbers (a codec, a preset, a model). A dropdown is the wrong control there: it
// hides the very figures the decision rests on behind a label. That case is still what it is best at,
// and `selectionMode: 'single'` is still the default.
//
// It now also covers the other two shapes, because four tables were hand-rolled purely for want of
// them (`docs/todo/MOVIE_MANAGEMENT_PLAN.md` Decision 9): `'multi'` (checkboxes) and `'none'` (a plain
// list, where a row click means whatever the caller says via `@row-click`). None of those four could
// sort or resize as a result — capabilities that live here and are free on the way in.
//
// Deliberately dumb: it renders whatever display strings it is handed and never formats a number
// itself. The values are measured somewhere real (a backend constant, a benchmark) and should be
// stated in exactly one place — a component that reformatted them would become a second one.
//
// Two scoped slots keep a caller from forking it:
//   #actions            a trailing cell per row for row-scoped buttons (rename, delete). Clicks
//                       inside it do NOT select the row.
//   #cell-<columnKey>   render one cell yourself — an inline edit, a badge, an icon — falling back to
//                       the verbatim value, which is what every column was before the slot existed.
//                       NOTE the fallback applies when your slot renders NOTHING (a `v-if` that is
//                       false), not only when you omit it: give such a slot a `v-else` placeholder, or
//                       `row[key]` leaks through. The image table's status column did exactly that.
//
// GENERIC over its row type, so `#cell-<key>`/`#actions`/`rowClass` hand the caller its OWN row type
// rather than a bare record — without it every slot that calls a typed helper needs a cast.
//
// Rows are selected by CLICKING ANYWHERE on the row; the radio/checkbox is a visual + a11y affordance,
// not the hit target (a 12px radio is a poor one). The row carries the tooltip, which is also what
// satisfies the `uncoveredControls` ratchet — see docs/UI.md → Tooltips.
import { computed, ref, watch, nextTick, getCurrentInstance, useSlots, onMounted, onUpdated, onBeforeUnmount } from 'vue'
import { profileStorage } from '../utils/profileStorage'
import { sortRows, cycleSort, sortIconFor, parseSortState,
         type SortState, type SortValue } from '../utils/sortRows'
import { useColumnResize } from '../composables/useColumnResize'
import { fillColumnKey, fillExtraPx, lengthPx } from '../utils/columnFill'
import { rafCoalesce } from '../utils/rafCoalesce'
import { headerLift, liftScrollBox, verticalScrollBox } from '../utils/stickyHead'
import { nextRange, rowOffsets, type RowRange } from '../utils/rowWindow'
import { useSettingsStore } from '../stores/settings'
import { resyncCheckbox } from '../utils/checkboxResync'
import { allSelected as allChosen, someSelected as someChosen,
         toggleAllSelection, toggleOneSelection, rangeSelection, edgeScrollStep,
         fileManagerPick } from '../utils/tableSelection'

export interface SelectionColumn {
  /** key into the row object; its value is rendered verbatim */
  key: string
  label: string
  /** 'link' renders the value as an external link icon instead of text */
  kind?: 'text' | 'link'
  /** clickable header that sorts by this column (asc → desc → off). Off by default. */
  sortable?: boolean
  /**
   * Row field to SORT by, when `key` holds a formatted string. The table renders display strings
   * verbatim and must not parse them back — sorting "3.4 MB" or "08/08/2026" as text is wrong — so a
   * formatted column carries its raw value (bytes, epoch seconds) in a second field and names it here.
   */
  sortKey?: string
  /** truncate an over-long value with an ellipsis instead of widening the table. Full value on hover. */
  ellipsis?: boolean
  /** starting px width for THIS column, overriding `defaultColumnWidth`. A size or a count needs far
   *  less room than a name, and one width for all of them is what pushes a table off its panel. */
  width?: number
  /**
   * Pin this column to the left while the rest scrolls horizontally. Only meaningful on a LEADING run
   * of columns — a sticky column after a scrolling one would slide over its neighbour.
   *
   * The offsets are COMPUTED from the pick column plus the widths of the sticky columns before it, so
   * they stay right when a column is dragged. Hand-written `left:` values are what kept this
   * ImageTable-only: they were `0 / 36px / 68px`, correct until one of those columns changed width.
   */
  sticky?: boolean
  /** Exclude from the drag-resize path — a fixed-width column (an icon, a badge, a count). */
  fixed?: boolean
  /** hover help on the header — what a short label means ("Balance": brightest ÷ dimmest). */
  tip?: string
}

const props = withDefaults(defineProps<{
  columns: SelectionColumn[]
  rows: Row[]
  /** the chosen row id (`selectionMode: 'single'`), or the current row (`multi` + `pickBy: 'box'`). */
  modelValue?: string
  /**
   * The chosen row ids (`selectionMode: 'multi'`), as `v-model:selected`.
   *
   * A SEPARATE model rather than widening `modelValue` to `string | string[]`: that union propagates
   * into every single-select caller's handler signature, so the three existing consumers would each
   * have to start handling an array they can never receive. One id and many ids are different data,
   * and naming them differently keeps each caller's types honest.
   */
  selected?: string[]
  /** which row field is the id (defaults to `name`) */
  idKey?: string
  disabled?: boolean
  /** per-row hover help. Falls back to a generic line so the control is never tooltip-less. */
  rowTooltip?: (row: Row) => string
  /** header for the trailing `#actions` column; omit when the slot is unused */
  actionsLabel?: string
  /** profileStorage key (per profile) for the chosen sort. Omit and the sort resets on remount. */
  sortStorageKey?: string
  /**
   * Drag-resizable columns, persisted under this localStorage key. Omit and the table sizes to its
   * content as before — which is right for a short options table and wrong for a list of long names.
   */
  columnWidthKey?: string
  /** starting px width per column when `columnWidthKey` is set. */
  defaultColumnWidth?: number
  /**
   * How the SIZED table meets its container (`columnWidthKey` only — an unsized table is auto-layout
   * and sizes to its content already):
   *
   *  - `fill`    (default) the table is the container's width; the declared column widths are starting
   *              points and any spare width goes to the LAST resizable column (`utils/columnFill.ts`) —
   *              a `fixed` column keeps its width. Right for a table that fits.
   *  - `content` the table is AT LEAST as wide as its columns declare, and a wrapper with
   *              `overflow-x: auto` scrolls it. Right for a table with more columns than panel — and
   *              REQUIRED for one with `sticky` columns. It still fills a container wider than that,
   *              so a table with room to spare doesn't leave a strip of empty page beside it.
   *
   * It is a prop and not something the caller states in its own CSS because `.sel-table.sized`'s
   * `width: 100%` outranks a single-class rule: ImageTable's `width: max-content` was silently dead,
   * and under `table-layout: fixed` a table narrower than its columns scales every column down while
   * `stickyLeft` still computes offsets from the widths as SPECIFIED — so the frozen columns sat where
   * the columns were not and the header stopped agreeing with the rows.
   */
  fit?: 'fill' | 'content'
  /**
   * Width of the trailing `#actions` column when the sized path is on.
   *
   * It MUST be declared. `table-layout: fixed` splits only what is left over between columns with no
   * width — so in a panel narrower than the declared columns there is nothing left, and the actions
   * column collapses to zero: the Movies list asked for 3x150px plus the pick column inside a 380px
   * panel, and its star and delete buttons simply were not there.
   *
   * Size it to the WIDEST row's buttons AT ONCE: a sized table's cells clip (`overflow: hidden` +
   * ellipsis), so a short column hides the trailing buttons behind a "…" rather than growing. Each
   * `.cc-btn-icon` is 1.5rem; add the gaps (0.3rem, compact 0.15rem) and the cell's side padding.
   */
  actionsWidth?: string
  /**
   * How a row is picked (docs/todo/MOVIE_MANAGEMENT_PLAN.md Decision 9):
   *
   *  - `single` a radio; `modelValue` is the chosen id. The original behaviour, still the default.
   *  - `multi`  a checkbox per row; `modelValue` is an array of ids.
   *  - `none`   no pick column at all — the table is a LIST, and what a row click means is the
   *             caller's business (`@row-click`: navigate into a directory, open a notebook).
   *
   * Four hand-rolled tables existed only because this axis didn't: a table with no selection, or with
   * checkboxes, had nowhere to go and grew its own `<thead>`/`<tbody>`/hover CSS — and none of them
   * could sort or resize as a result.
   */
  selectionMode?: 'single' | 'multi' | 'none'
  /**
   * Extra classes for a row — `{ 'dir-row': e.isdir, active: … }`, exactly as you'd write on a `<tr>`.
   * Three of the four migrated tables state something about a row in CSS (a directory, an already-open
   * project, an excluded image), and none of it is the table's business to know.
   */
  rowClass?: (row: Row) => string | Record<string, boolean>
  /** Rows the checkbox can't reach in `multi` (already migrated, not an image, …), by id. */
  disabledIds?: string[]
  /**
   * CONTROLLED sort, as `v-model:sort`. Pass it and the caller owns the state and does the ordering —
   * the table only renders the affordance and reports the cycle. Omit it and the table sorts itself,
   * which is what every existing consumer does.
   *
   * It exists because a sort is not always a view preference: the image table persists one per (scope,
   * set) in the project store, and its ordering is domain-aware (`attr:<key>`, a timelapse duration),
   * neither of which a table that reads row fields out of a localStorage key can do.
   */
  sort?: SortState
  /**
   * Which rows show their `#row-detail`. Required for that slot to render anything: without it the
   * table would emit a detail `<tr>` under EVERY row and the caller's `v-if` would leave an empty,
   * bordered, tinted row behind each one. Expansion state stays the CALLER's — the table only asks.
   */
  isExpanded?: (row: Row) => boolean
  /**
   * Offer the header select-all in `multi`. Off for a table that is multi in SHAPE but capped to one
   * by its own rule (the image table's `singleSelect`), where "select all" is a button that cannot do
   * what it says.
   */
  selectAll?: boolean
  /**
   * Row density.
   *
   *  - `default`  the comfortable table — a page-width list you read a few rows of at a time.
   *  - `compact`  a dense STATUS FEED: smaller type and roughly half the cell padding, for a list you
   *               scan rather than read, in a panel that has no width to spare.
   *
   * It exists because the task lists are the second kind and the first kind's spacing made them
   * unreadable — a 280px sidebar spent most of its width on padding, and the header stood as tall as
   * the row it labelled. It is a PROP rather than each caller reaching in with `:deep()` on `th`/`td`,
   * because "dense" is one decision the table should own once, not a padding number rediscovered per
   * panel — the exact thing this component exists to stop.
   */
  density?: 'default' | 'compact'
  /**
   * Drop the header row entirely — for a list whose columns need no naming and which is read as a
   * FEED rather than a table (the per-module task list: five rows in a 280px panel, where a header
   * stood as tall as the rows it labelled).
   *
   * It takes the header's affordances with it, which is the whole trade: **no sort, no column
   * resize, no reset-widths button**, since all three live in a header cell. Pass it only where those
   * are genuinely not wanted — a table the user might want to sort keeps its header.
   */
  headerless?: boolean
  /**
   * Keep the header row in view while the rows scroll VERTICALLY inside the caller's scroll box (a
   * list under fixed controls). Opt-in: on a table that scrolls with its page, a pinned header would
   * stick to the page top instead. The header sits above the pinned pick column, so its radios never
   * draw over the column titles. A scroll box with top padding must set `--cc-scroll-pad-top` to it
   * (BaseModal's body does), or rows show through the padding strip above the pinned header.
   * Something already pinned above the table (a sticky CollapsibleSection bar) publishes its height as
   * `--cc-sticky-above`, and the header stops below it. Works inside a `fit="content"` wrapper too,
   * whose `overflow-x` traps CSS sticky — the header is then lifted by hand (`utils/stickyHead.ts`).
   */
  stickyHeader?: boolean
  /**
   * Scroll the picked row into view when the selection changes from OUTSIDE a click — a keyboard
   * pager stepping a long list (the viewer's ROI list). `nearest`, so a row already on screen does not
   * move. Opt-in: a table whose selection is set elsewhere for other reasons should not jump.
   */
  followSelection?: boolean
  /**
   * What ticks a row in `multi`:
   *
   *  - `row` (default) a click anywhere on the row toggles it — the checkbox is only a visual.
   *  - `box` only the checkbox toggles; a row click makes that row the CURRENT one instead
   *          (`modelValue`, highlighted, followed by `followSelection`). For a list you both step
   *          through and pick from — the viewer's ROI list: click to go to an ROI, tick to record it.
   */
  pickBy?: 'row' | 'box'
  /**
   * Render only the rows near the viewport, two spacer rows standing in for the rest
   * (`utils/rowWindow.ts`). For a list that can run to thousands of rows: every rendered row is laid
   * out and painted on each frame anything on the page changes, and mounted with all its cell slots
   * when it comes back from a filter — the image table at 2000 rows spent ~80 ms a frame on an
   * unrelated keystroke and seconds on clearing a filter. Needs a SIZED table (`columnWidthKey` or
   * `headerless`): under auto layout the column widths would follow whichever rows are rendered.
   * Selection, ranges, select-all and sort all work on every row, rendered or not; the browser's own
   * find-in-page sees only the rendered ones.
   */
  windowed?: boolean
}>(), {
  idKey: 'name',
  disabled: false,
  actionsLabel: '',
  sortStorageKey: '',
  columnWidthKey: '',
  defaultColumnWidth: 140,
  fit: 'fill',
  actionsWidth: '4.5rem',
  selectionMode: 'single',
  disabledIds: () => [],
  selectAll: true,
  density: 'default',
  headerless: false,
  pickBy: 'row',
})

const emit = defineEmits<{
  'update:modelValue': [string]
  'update:selected': [string[]]
  'update:sort': [SortState]
  /** a row was clicked. Always fires, whatever the selection mode — `none` uses only this. */
  'row-click': [Row]
  'row-dblclick': [Row]
}>()

const idOf = (row: Row) => String(row[props.idKey])
// No tooltip unless the CALLER supplies one. The fallback here used to be "Select this option",
// which put a content-free tip on every row of every table — it restated the control instead of
// saying anything about the row, and a tooltip that adds nothing is noise the user has to dismiss.
const tipOf = (row: Row) => props.rowTooltip?.(row) || undefined

// A `none`-mode row is only interactive if the caller listens for the click, so the pointer cursor and
// the hover highlight follow that rather than being on unconditionally — a list of read-only rows that
// lights up under the mouse promises something it doesn't do.
const inst = getCurrentInstance()
const slots = useSlots()
const rowsClickable = computed(() =>
  props.selectionMode !== 'none' || !!inst?.vnode.props?.onRowClick)

/** The chosen ids, whichever mode — one shape for the template so it never branches on the mode. */
const selectedIds = computed<string[]>(() =>
  props.selectionMode === 'multi' ? (props.selected ?? [])
    : props.modelValue ? [props.modelValue] : [])
const isPicked = (row: Row) => selectedIds.value.includes(idOf(row))
// `pickBy: 'box'` splits the two: the checkbox is the pick, the highlight is the current row
const boxPicks = computed(() => props.selectionMode === 'multi' && props.pickBy === 'box')
const isOn = (row: Row) => boxPicks.value ? idOf(row) === props.modelValue : isPicked(row)

// Two quick clicks on a control inside a row (a cell-slot button, arm→confirm) also fire the row's
// dblclick — only a double-click on the row itself means "activate this row". The pick column's
// radio/checkbox is part of the row's hit target, so it still counts.
function onRowDblClick(row: Row, e: MouseEvent) {
  const t = e.target as HTMLElement
  if (!t.closest('.sel-sticky-pick') && t.closest('button, a, input, select, textarea')) return
  emit('row-dblclick', row)
}
// ── File-manager picking (`multi` + `pickBy: 'row'`) ────────────────────────────
// What every file browser does, so nobody has to learn it: a click selects THAT row only, ctrl/⌘-click
// (or a click on the checkbox) toggles one, shift-click selects the range from the last clicked row,
// and pressing on a row and dragging sweeps a range (ctrl/⌘ held adds the sweep to the selection).
// Ranges follow the rows as RENDERED — sorted, filtered — and skip `disabledIds` (`rangeSelection`).
const fileStyle = computed(() => props.selectionMode === 'multi' && !boxPicks.value)
const INTERACTIVE = 'button, a, input, select, textarea, [contenteditable]'
const additive = (e: MouseEvent) => e.ctrlKey || e.metaKey
let anchorId: string | null = null
let drag: { anchor: string; base: string[]; moved: boolean } | null = null
// a drag that ends back on its own row still produces a `click` there — which must not undo the sweep
let swallowClick = false
const renderedIds = () => sortedRows.value.map(idOf)

function onRowMouseDown(row: Row, e: MouseEvent) {
  swallowClick = false
  if (!fileStyle.value || props.disabled || e.button !== 0) return
  const t = e.target as HTMLElement
  if (t.closest('.sel-sticky-pick') || t.closest(INTERACTIVE)) return
  // no text selection while sweeping rows or extending with shift (the browser's own shift-click)
  e.preventDefault()
  if (e.shiftKey) return
  drag = { anchor: idOf(row), base: additive(e) ? [...selectedIds.value] : [], moved: false }
  pointer = { x: e.clientX, y: e.clientY }
  scroller = scrollBoxOf(tableEl.value)
  window.addEventListener('mousemove', onDragMove)
  window.addEventListener('mouseup', endDrag, { once: true })
  scrollFrame = requestAnimationFrame(autoScroll)
}
function sweepTo(id: string) {
  if (!drag || (!drag.moved && id === drag.anchor)) return
  drag.moved = true
  anchorId = drag.anchor
  emit('update:selected', rangeSelection(renderedIds(), drag.anchor, id, props.disabledIds, drag.base))
}
function onRowMouseEnter(row: Row) { if (drag) sweepTo(idOf(row)) }
function endDrag() {
  if (drag?.moved) swallowClick = true
  drag = null
  scroller = null
  cancelAnimationFrame(scrollFrame)
  window.removeEventListener('mousemove', onDragMove)
}
onBeforeUnmount(() => { window.removeEventListener('mouseup', endDrag); endDrag() })

// Auto-scroll: holding the pointer near (or past) the top/bottom of the box the table scrolls in keeps
// the sweep going, like a file browser. Scrolling moves rows under a STILL pointer, which fires no
// `mouseenter`, so each scrolled frame hit-tests the pointer for the row now beneath it. The pointer
// may also be past the box (above a header, below the panel) — then the nearest row along the edge
// is taken, by clamping the hit-test into the table's visible band.
let pointer = { x: 0, y: 0 }
let scroller: HTMLElement | null = null
let scrollFrame = 0
function onDragMove(e: MouseEvent) { pointer = { x: e.clientX, y: e.clientY } }
function scrollBoxOf(el: HTMLElement | null): HTMLElement {
  return verticalScrollBox(el) ?? (document.scrollingElement as HTMLElement) ?? document.documentElement
}
function autoScroll() {
  if (!drag || !scroller || !tableEl.value) return
  const page = scroller === document.scrollingElement || scroller === document.documentElement
  const box = page ? { top: 0, bottom: window.innerHeight } : scroller.getBoundingClientRect()
  const step = edgeScrollStep(pointer.y, box.top, box.bottom)
  if (step) {
    scroller.scrollTop += step
    const t = tableEl.value.getBoundingClientRect()
    const head = tableEl.value.tHead?.getBoundingClientRect().height ?? 0
    const y = Math.min(Math.max(pointer.y, Math.max(box.top, t.top) + head + 2), Math.min(box.bottom, t.bottom) - 2)
    const x = Math.min(Math.max(pointer.x, t.left + 2), t.right - 2)
    const tr = document.elementFromPoint(x, y)?.closest<HTMLElement>('tr[data-sel-id]')
    if (tr && tableEl.value.contains(tr)) sweepTo(tr.dataset.selId!)
  }
  scrollFrame = requestAnimationFrame(autoScroll)
}

function pickMulti(id: string, e: MouseEvent) {
  const toggle = !!(e.target as HTMLElement).closest('.sel-sticky-pick')
  const r = fileManagerPick(renderedIds(), selectedIds.value, anchorId, id,
                            { shift: e.shiftKey, additive: additive(e), toggle }, props.disabledIds)
  anchorId = r.anchor
  emit('update:selected', r.selected)
}

function pick(row: Row, e: MouseEvent) {
  if (swallowClick) { swallowClick = false; return }
  emit('row-click', row)
  if (props.disabled || props.selectionMode === 'none') return
  const id = idOf(row)
  // `disabledIds` greys the checkbox; the ROW is the hit target, so it has to refuse here too or a
  // click anywhere else on the row selects what the checkbox says cannot be selected
  if (boxPicks.value) { if (id !== props.modelValue) emit('update:modelValue', id); return }
  if (props.disabledIds.includes(id)) return
  if (props.selectionMode === 'multi') { pickMulti(id, e); return }
  if (id !== props.modelValue) emit('update:modelValue', id)
}

// ── Select-all (multi) ─────────────────────────────────────────────────────────
// Lives here rather than being a caller's header cell: it is part of what `multi` MEANS, and both
// tables that had it had also hand-rolled the same tri-state (`allSelected` / `someSelected` /
// `:indeterminate.prop`). It only ever covers the rows currently RENDERED — a select-all that reached
// rows a filter is hiding is the classic way to act on something you cannot see.
const selectableIds = computed(() =>
  sortedRows.value.map(idOf).filter(id => !props.disabledIds.includes(id)))
const allSelected  = computed(() => allChosen(selectableIds.value, selectedIds.value))
const someSelected = computed(() => someChosen(selectableIds.value, selectedIds.value))
function toggleBox(row: Row) {
  const id = idOf(row)
  if (props.disabled || props.disabledIds.includes(id)) return
  emit('update:selected', toggleOneSelection(id, selectedIds.value))
}
const settings = useSettingsStore()
function toggleAll(e: Event) {
  if (props.disabled) return
  emit('update:selected', toggleAllSelection(selectableIds.value, selectedIds.value, settings.bulkToggleClearsFirst))
  resyncCheckbox(e, () => allSelected.value, () => someSelected.value)
}

// ── Sorting (opt-in per column) ────────────────────────────────────────────────
// A header cycles asc → desc → OFF, where off restores the order the caller handed us — which is
// itself meaningful (the movie list arrives newest-first, the compressor list in the order worth
// reading). The ordering rule is the shared `sortRows`, so this table agrees with the image table
// about blanks, numeric strings and stable ties.
function loadSort(): SortState {
  if (!props.sortStorageKey) return null
  return parseSortState(profileStorage.getItem(props.sortStorageKey))
}
const ownSort = ref<SortState>(loadSort())
// controlled when the caller passes `sort`, else the table's own persisted state
const controlled = computed(() => props.sort !== undefined)
const sort = computed<SortState>({
  get: () => (controlled.value ? props.sort! : ownSort.value),
  set: v => { controlled.value ? emit('update:sort', v) : (ownSort.value = v) },
})
watch(sort, s => {
  if (!props.sortStorageKey || controlled.value) return
  try {
    if (s) profileStorage.setItem(props.sortStorageKey, JSON.stringify(s))
    else profileStorage.removeItem(props.sortStorageKey)
  } catch { /* ignore */ }
})

function toggleSort(c: SelectionColumn) {
  if (c.sortable) sort.value = cycleSort(sort.value, c.key)
}
const sortActive = (key: string) => sort.value?.key === key
const sortIcon = (key: string) => sortIconFor(sort.value, key)

const sortedRows = computed(() => {
  const s = sort.value
  // a controlled sort means the caller has already ordered the rows — re-sorting here would fight it
  if (!s || controlled.value) return props.rows
  const col = props.columns.find(c => c.key === s.key)
  const field = col?.sortKey ?? s.key
  return sortRows(props.rows, (r: Row) => r[field] as SortValue, s.dir)
})

// ── Windowed rendering (`windowed`) ──────────────────────────────────────────────
// Which rows are in the DOM. Everything that reasons about rows — ranges, select-all, the drag sweep's
// `renderedIds` — keeps using `sortedRows`; only the template's loop reads `shownRows`. Heights are
// measured per row id as rows render (a note line or a thumbnail makes a row taller), unmeasured rows
// count at the mean of the measured ones; `view` is the visible band in tbody px, set from the scroll
// box each frame something scrolls.
const windowing = computed(() => props.windowed && sized.value)
const rowHeights = new Map<string, number>()
const heightsRev = ref(0)
const DEFAULT_ROW_PX = 32
let meanRowPx = DEFAULT_ROW_PX
const view = ref({ y0: 0, y1: typeof window === 'undefined' ? 800 : window.innerHeight })
const offsets = computed(() => {
  void heightsRev.value
  return windowing.value
    ? rowOffsets(sortedRows.value.map(r => rowHeights.get(idOf(r)) ?? meanRowPx))
    : null
})
const range = computed<RowRange>(prev => {
  const off = offsets.value
  if (!off) return { start: 0, end: sortedRows.value.length }
  const next = nextRange(off, prev ?? null, view.value.y0, view.value.y1)
  return prev && prev.start === next.start && prev.end === next.end ? prev : next
})
const shownRows = computed(() =>
  windowing.value ? sortedRows.value.slice(range.value.start, range.value.end) : sortedRows.value)
const padTop = computed(() => offsets.value ? offsets.value[range.value.start] : 0)
const padBottom = computed(() => {
  const off = offsets.value
  return off ? off[off.length - 1] - off[range.value.end] : 0
})
const colCount = computed(() =>
  props.columns.length + (props.selectionMode !== 'none' ? 1 : 0) + (slots.actions ? 1 : 0))

// ── Column widths (opt-in) ─────────────────────────────────────────────────────
// Only when the caller asks (`columnWidthKey`). Sizing the columns means `table-layout: fixed`, and
// under fixed layout EVERY column shares the width evenly unless it is given one — which is how the
// radio column ended up as wide as the data columns. So the fixed path declares all of them: a narrow
// constant for the radio, the composable's width per data column, and the rest for `#actions`.
const resizable = computed(() => !!props.columnWidthKey)
/**
 * Whether the declared column widths are HONOURED — the `<colgroup>` plus `table-layout: fixed`.
 *
 * Resizing implies it, and so does `headerless`, which is why this is separate from `resizable`. The
 * two were one flag, and that conflated "the user can drag the columns" with "the columns have
 * widths at all": a headerless table fell back to AUTO layout, where a cell grows to its content and
 * an inner `text-overflow: ellipsis` can never engage — so one long image name set the column width
 * and pushed the row's buttons off the side of a 280px panel.
 */
const sized = computed(() => resizable.value || props.headerless)

// px offset for each sticky column: the pick column, then every sticky column before this one. Only a
// LEADING run counts — the first non-sticky column ends it, since pinning something after a scrolling
// column would let it slide over its neighbour.
// .sel-col-pick — MUST track the CSS, in both densities: these are the offsets a sticky column is
// pinned at, so a stale number slides the frozen columns off where the columns actually are.
const PICK_COL_REM = { default: 1.75, compact: 1.25 } as const
const pickColRem = computed(() => PICK_COL_REM[props.density])
const pickColPx  = computed(() => pickColRem.value * 16)
const stickyLeft = computed<Record<string, number>>(() => {
  const out: Record<string, number> = {}
  let x = props.selectionMode === 'none' ? 0 : pickColPx.value
  for (const c of props.columns) {
    if (!c.sticky) break
    out[c.key] = x
    x += parseFloat(widthOf(c.key))
  }
  return out
})
const stickyStyle = (key: string) =>
  key in stickyLeft.value ? { left: `${stickyLeft.value[key]}px` } : undefined
const isResizable = (c: SelectionColumn) => resizable.value && !c.fixed
// Where the width reset lives: the first column with an actual HEADING, not the first column. Callers
// open with a narrow label-less chrome column as often as not (the image table's viewer eye), and the
// icon then floats alone in a blank 32px header while the Movies table has it tucked after "Movie" —
// one rule reading as two placements. Both of those columns are sticky, so anchoring to the heading
// keeps the reset on screen when a wide table is scrolled sideways, which is the point of it.
const resetColIndex = computed(() => {
  const i = props.columns.findIndex(c => !!c.label)
  return i < 0 ? 0 : i          // every column unlabelled → nowhere better than the front
})
const { widthOf, onColumnResizeStart, resetWidths } = useColumnResize({
  defaultWidth: (key: string) =>
    props.columns.find(c => c.key === key)?.width ?? props.defaultColumnWidth,
  storageKey: props.columnWidthKey || undefined,
})

// What the columns ADD UP TO — the pick column, every column's width, the actions column. `calc()`
// rather than a px total because `actionsWidth` is a caller-supplied CSS length (`11rem`).
const declaredWidth = computed(() => {
  const parts: string[] = []
  if (props.selectionMode !== 'none') parts.push(`${pickColRem.value}rem`)   // .sel-col-pick
  for (const c of props.columns) {
    parts.push(c.fixed ? `${c.width ?? props.defaultColumnWidth}px` : widthOf(c.key))
  }
  if (slots.actions) parts.push(props.actionsWidth)
  return `calc(${parts.join(' + ')})`
})
/**
 * `fit="content"` as a MIN width, with `width: 100%` left in place — deliberately not `width:
 * max-content`.
 *
 * A `table-layout: fixed` table honours its declared column widths only while its own width is
 * DEFINITE. Under an intrinsic keyword the browser has to measure something, so it sizes from the
 * CONTENT — and one long movie name then set the Movie column, ignoring its 190px, with no way to drag
 * it back down because the content held it open. Both bounds here are definite,
 * so content never enters into it: at least what the columns declare (the wrapper scrolls the rest),
 * and the container's width when there is room to spare.
 */
const tableStyle = computed(() =>
  sized.value && props.fit === 'content' ? { minWidth: declaredWidth.value } : undefined)

// `fit="fill"`: spare width goes to ONE column, the last resizable one (`utils/columnFill.ts`) —
// left to the browser it is shared over every column, so a `fixed` one grew with the panel. The
// PARENT is measured, not the table: the table is at least as wide as its columns, so it could
// never report the panel shrinking back. The width is applied a frame later (`rafCoalesce`), never in
// the observer callback: the column it widens sits inside the observed box.
const tableEl = ref<HTMLTableElement | null>(null)
// `followSelection`: after the DOM has the new `.sel-on`, bring it into view
watch(() => props.modelValue, async id => {
  if (!props.followSelection) return
  await nextTick()
  // windowed, the row may not be rendered: scroll its spot into the box first, then it is
  if (windowing.value && id !== undefined && !tableEl.value?.querySelector('tbody tr.sel-on')) {
    const i = sortedRows.value.findIndex(r => idOf(r) === id)
    const off = offsets.value
    const body = tableEl.value?.tBodies[0]
    if (i >= 0 && off && body) {
      const box = verticalScrollBox(tableEl.value)
      const boxTop = box ? box.getBoundingClientRect().top : 0
      const boxH = box ? box.clientHeight : window.innerHeight
      const delta = body.getBoundingClientRect().top + off[i] - boxTop - boxH / 2
      if (box) box.scrollTop += delta
      else window.scrollBy(0, delta)
      updateView.cancel()
      measureView()
      await nextTick()
    }
  }
  tableEl.value?.querySelector('tbody tr.sel-on')?.scrollIntoView({ block: 'nearest' })
})
const parentPx = ref(0)
const measureParent = rafCoalesce((w: number) => { parentPx.value = w })
let fillRo: ResizeObserver | null = null
onMounted(() => {
  const parent = tableEl.value?.parentElement
  if (!parent || typeof ResizeObserver === 'undefined' || props.fit !== 'fill' || !sized.value) return
  fillRo = new ResizeObserver(([e]) => measureParent.schedule(e.contentRect.width))
  fillRo.observe(parent)
})
onBeforeUnmount(() => { fillRo?.disconnect(); fillRo = null; measureParent.cancel() })
// `stickyHeader` inside a horizontal scroll wrapper (`fit="content"`): the wrapper traps CSS sticky,
// so the header is lifted by hand against the box that really scrolls (`utils/stickyHead.ts`). Any
// scroll on the page can move the table, so one capturing listener, coalesced to a frame. `null` box
// = CSS sticky is doing it, lift 0.
const headLift = ref(0)
// Lifting by hand, the CSS `top` must be off: it is relative to the wrapper, which never scrolls, so a
// non-zero `top` (`--cc-sticky-above`) pushes the header that far down into the rows even at rest —
// and the lift then adds the same inset again. Two mechanisms placing one header is what floated it.
const liftMode = ref(false)
const updateLift = rafCoalesce(() => {
  const table = tableEl.value
  const head = table?.tHead
  if (!table || !head) return
  const box = liftScrollBox(table)
  liftMode.value = box !== null
  if (box === null) { headLift.value = 0; return }
  const boxTop = box ? box.getBoundingClientRect().top + box.clientTop : 0
  const above = parseFloat(getComputedStyle(table).getPropertyValue('--cc-sticky-above')) || 0
  const t = table.getBoundingClientRect()
  headLift.value = headerLift(boxTop + above, t.top, t.height, head.getBoundingClientRect().height)
})
const onAnyScroll = () => updateLift.schedule(undefined)
onMounted(() => {
  if (!props.stickyHeader) return
  window.addEventListener('scroll', onAnyScroll, { capture: true, passive: true })
  window.addEventListener('resize', onAnyScroll, { passive: true })
  onAnyScroll()
  void updateLift.flush()   // placed before the first paint, not a frame after it
})
onBeforeUnmount(() => {
  window.removeEventListener('scroll', onAnyScroll, { capture: true })
  window.removeEventListener('resize', onAnyScroll)
  updateLift.cancel()
})
// `windowed`: the visible band, in tbody px, from the box that scrolls the table (or the page)
function measureView() {
  const table = tableEl.value
  const body = table?.tBodies[0]
  if (!windowing.value || !table || !body) return
  const box = verticalScrollBox(table)
  const r = box?.getBoundingClientRect()
  const top = body.getBoundingClientRect().top
  const y0 = (r ? r.top : 0) - top, y1 = (r ? r.bottom : window.innerHeight) - top
  if (y0 !== view.value.y0 || y1 !== view.value.y1) view.value = { y0, y1 }
}
const updateView = rafCoalesce(measureView)
// …and the rendered rows' heights, which `offsets` reads. A ResizeObserver rather than a read per
// render, so a row that grows by itself (a thumbnail arriving, a note line opening) is caught too.
let rowRo: ResizeObserver | null = null
function measureRows() {
  const body = tableEl.value?.tBodies[0]
  if (!body) return
  let changed = false, sum = 0, count = 0
  for (const tr of body.querySelectorAll<HTMLElement>(':scope > tr[data-sel-id]')) {
    let h = tr.getBoundingClientRect().height
    const next = tr.nextElementSibling
    if (next?.classList.contains('sel-detail-row')) h += next.getBoundingClientRect().height
    if (!h) continue                                  // hidden (collapsed section, kept-alive page)
    const id = tr.dataset.selId!
    if (Math.abs((rowHeights.get(id) ?? -1) - h) > 0.5) { rowHeights.set(id, h); changed = true }
    sum += h; count++
  }
  if (count) meanRowPx = sum / count
  if (changed) heightsRev.value++
}
const remeasure = rafCoalesce(() => { measureRows(); measureView() })
function observeRows() {
  const body = tableEl.value?.tBodies[0]
  if (!windowing.value || !body || typeof ResizeObserver === 'undefined') return
  // measured a frame later, never in the callback: the new heights re-render the rows it observes
  rowRo ??= new ResizeObserver(() => remeasure.schedule(undefined))
  rowRo.disconnect()
  for (const tr of body.querySelectorAll(':scope > tr:not(.sel-spacer)')) rowRo.observe(tr)
}
onMounted(observeRows)
onUpdated(observeRows)
// the rows changed (a filter, a sort): the band is where it was, the rows under it are not
watch(sortedRows, () => updateView.schedule(undefined))
const onWindowScroll = () => updateView.schedule(undefined)
onMounted(() => {
  if (!props.windowed) return
  window.addEventListener('scroll', onWindowScroll, { capture: true, passive: true })
  window.addEventListener('resize', onWindowScroll, { passive: true })
  measureView()
})
onBeforeUnmount(() => {
  window.removeEventListener('scroll', onWindowScroll, { capture: true })
  window.removeEventListener('resize', onWindowScroll)
  updateView.cancel()
  remeasure.cancel()
  rowRo?.disconnect(); rowRo = null
})
const headStyle = computed(() => headLift.value ? { transform: `translateY(${headLift.value}px)` } : undefined)
const fillKey = computed(() => sized.value && props.fit === 'fill' ? fillColumnKey(props.columns) : null)
const colPx = (c: SelectionColumn) => c.fixed ? (c.width ?? props.defaultColumnWidth) : lengthPx(widthOf(c.key))
const fillExtra = computed(() => {
  if (!fillKey.value || !parentPx.value) return 0
  const declared: (number | null)[] = props.columns.map(colPx)
  if (props.selectionMode !== 'none') declared.push(pickColPx.value)
  if (slots.actions) declared.push(lengthPx(props.actionsWidth))
  return fillExtraPx(parentPx.value, declared)
})
function colStyle(c: SelectionColumn) {
  if (c.fixed) return c.width ? { width: `${c.width}px` } : undefined
  if (c.key === fillKey.value && fillExtra.value > 0) return { width: `${(colPx(c) ?? 0) + fillExtra.value}px` }
  return { width: widthOf(c.key) }
}

</script>

<template>
  <table ref="tableEl" class="sel-table" :class="{ sized, compact: density === 'compact', 'sticky-head': stickyHeader, 'sticky-head-lift': stickyHeader && liftMode }" :style="tableStyle">
    <!-- fixed layout needs every column declared, or the radio column claims an equal share -->
    <colgroup v-if="sized">
      <col v-if="selectionMode !== 'none'" class="sel-col-pick">
      <col v-for="c in columns" :key="c.key" :style="colStyle(c)">
      <col v-if="$slots.actions" :style="{ width: actionsWidth }">
    </colgroup>
    <thead v-if="!headerless" :class="{ 'sel-head-lifted': headLift > 0 }" :style="headStyle">
      <tr>
        <th v-if="selectionMode !== 'none'" class="sel-sticky sel-sticky-pick">
          <input v-if="selectionMode === 'multi' && selectAll" type="checkbox" :checked="allSelected"
                 :indeterminate.prop="someSelected" :disabled="disabled" @click.stop="toggleAll"
                 v-tooltip.right="'Select all / none'" />
        </th>
        <!-- the sort tip belongs on the sortable LABEL, not the whole cell: the cell also holds the
             reset-widths button and the resize grip, each with their own (docs/UI.md → nested tips) -->
        <th v-for="(c, ci) in columns" :key="c.key" :class="{ 'sel-sticky': c.sticky }"
            :style="stickyStyle(c.key)">
          <span v-if="c.sortable" class="sel-th-sort" :class="{ active: sortActive(c.key) }"
                v-tooltip.bottom="`${c.tip ?? c.label} — click to sort`"
                @click="toggleSort(c)">
            {{ c.kind === 'link' ? '' : c.label }} <i :class="['sel-sort-ico', sortIcon(c.key)]" />
          </span>
          <span v-else-if="c.tip" v-tooltip.bottom="c.tip">{{ c.label }}</span>
          <template v-else>{{ c.kind === 'link' ? '' : c.label }}</template>
          <!-- extra header chrome for this column (a select-flagged button, a re-sync) -->
          <slot :name="`head-${c.key}`" :column="c" />
          <!-- Widths persist, so there has to be a way back from a drag that left a column unusably
               narrow — and from a stored width whose column key has since changed, which nothing can
               be dragged to fix. Beside the first real HEADING (see `resetColIndex`), which is both
               still on screen when a wide table is scrolled sideways and somewhere the icon reads as
               belonging to something. -->
          <button v-if="resizable && ci === resetColIndex" class="sel-reset-w cc-btn cc-btn-bare cc-btn-icon cc-btn-micro"
                  @click.stop="resetWidths" v-tooltip.bottom="'Reset the column widths'">
            <i class="pi pi-arrows-h" />
          </button>
          <!-- drag the header's right edge to widen the column (persisted) -->
          <div v-if="isResizable(c)" class="sel-col-resize" @mousedown.stop="onColumnResizeStart(c.key, $event)"
               v-tooltip.bottom="'Drag to resize the column'" />
        </th>
        <th v-if="$slots.actions">{{ actionsLabel }}</th>
      </tr>
    </thead>
    <tbody>
      <!-- `windowed`: the rows above the rendered ones -->
      <tr v-if="windowing" class="sel-spacer" aria-hidden="true">
        <td :colspan="colCount" :style="{ height: `${padTop}px` }" />
      </tr>
      <template v-for="row in shownRows" :key="idOf(row)">
      <tr :class="[{ 'sel-row': rowsClickable, 'sel-on': isOn(row) }, rowClass?.(row)]" :data-sel-id="idOf(row)"
          v-tooltip.top="tipOf(row)"
          @click="pick(row, $event)" @dblclick="onRowDblClick(row, $event)"
          @mousedown="onRowMouseDown(row, $event)" @mouseenter="onRowMouseEnter(row)">
        <td v-if="selectionMode !== 'none'" class="sel-sticky sel-sticky-pick">
          <input :type="selectionMode === 'multi' ? 'checkbox' : 'radio'"
                 :checked="isPicked(row)"
                 :disabled="disabled || disabledIds.includes(idOf(row))" tabindex="-1"
                 @click="boxPicks && ($event.stopPropagation(), toggleBox(row))">
        </td>
        <td v-for="c in columns" :key="c.key"
            :class="{ 'sel-ellipsis': c.ellipsis, 'sel-sticky': c.sticky }" :style="stickyStyle(c.key)">
          <!-- A caller may render a cell itself — an inline edit, a badge, an icon — without forking
               the table. Falls through to the verbatim value, which is what every column was. -->
          <slot :name="`cell-${c.key}`" :row="row" :value="row[c.key]">
            <a v-if="c.kind === 'link' && row[c.key]" :href="row[c.key]" target="_blank"
               rel="noopener" @click.stop><i class="pi pi-external-link" /></a>
            <template v-else-if="c.kind !== 'link'">{{ row[c.key] }}</template>
          </slot>
        </td>
        <!-- Per-row actions (rename, delete, …). `@click.stop` so a button never doubles as a row
             pick — the row hit target is the whole row, which would otherwise swallow the intent.
             `@dblclick.stop` too: arm→confirm on ConfirmDeleteButton is two quick clicks, which the
             browser also reports as a row double-click (ProjectPanel opened a project + closed). -->
        <td v-if="$slots.actions" class="sel-actions" @click.stop @dblclick.stop>
          <slot name="actions" :row="row" />
        </td>
      </tr>
      <!-- An expanded detail row under its row, spanning every column — a version history, a preview,
           a diff. The caller decides which row is open (the slot simply renders nothing for the rest),
           so the table keeps no expansion state of its own. -->
      <tr v-if="$slots['row-detail'] && isExpanded?.(row)" class="sel-detail-row">
        <td :colspan="colCount">
          <slot name="row-detail" :row="row" />
        </td>
      </tr>
      </template>
      <tr v-if="windowing" class="sel-spacer" aria-hidden="true">
        <td :colspan="colCount" :style="{ height: `${padBottom}px` }" />
      </tr>
      <tr v-if="!sortedRows.length && $slots.empty">
        <td :colspan="colCount" class="sel-empty">
          <slot name="empty" />
        </td>
      </tr>
    </tbody>
  </table>
</template>

<style scoped>
.sel-table {
  border-collapse: collapse;
  font-size: var(--cc-fs-sm);
}
/* The actions cell: right-aligned and nowrap, and deliberately NOT `display: flex` — that takes the
   <td> out of the table layout, so it stops sharing the row's height and vertical-align, which reads
   as a ragged row. `.cc-btn` is inline-flex already, so margin (not `gap`) spaces them — and it spaces
   EVERY control, since ConfirmDeleteButton's root is `.cc-del`, not `.cc-btn`. */
.sel-actions { white-space: nowrap; text-align: right; }
.sel-actions > * + * { margin-left: 0.3rem; }
.sel-table th {
  text-align: left;
  font-weight: 500;
  color: var(--cc-text-dim);
  padding: 0.15rem 0.55rem;
  /* one line, like the cells: a two-word label ("Bright Z") wrapping makes the header row ragged */
  white-space: nowrap;
}
.sel-table td {
  padding: 0.2rem 0.55rem;
  border-top: 1px solid var(--cc-border);
  white-space: nowrap;
}
/* a sortable header: the label + its direction arrow, clickable as one target */
.sel-th-sort { cursor: pointer; user-select: none; display: inline-flex; align-items: center; gap: 0.25rem; }
.sel-th-sort:hover, .sel-th-sort.active { color: var(--cc-text); }
.sel-sort-ico { font-size: var(--cc-fs-xs); opacity: 0.55; }
.sel-th-sort.active .sel-sort-ico { opacity: 1; }
/* ── Sized (drag-resizable) columns ───────────────────────────────────────────
   Only when the caller opts in. `fixed` is what makes a column obey its width instead of stretching
   to its content — and is also why the radio column needs one of its own (see the colgroup). */
.sel-table.sized { width: 100%; table-layout: fixed; }
/* `fit="content"` is an INLINE `min-width` (see `tableStyle`) — it has to outrank `width: 100%` here
   without inviting a caller to try the same thing from its own stylesheet, where a single class loses
   to `.sel-table.sized` and does nothing at all. */
.sel-col-pick { width: 1.75rem; }
/* Dim until the header is hovered — it is a rescue, not something to reach for. ABSOLUTE, so it takes
   no part in the header's layout: as an inline element with a margin it wrapped to a second line in a
   narrow column, which stood the whole header row up at double height for the sake of a 12px icon
. It sits inside the resize grip's 5px. */
.sel-reset-w {
  opacity: 0.25;
  position: absolute; right: 6px; top: 50%; transform: translateY(-50%);
}
th:hover .sel-reset-w { opacity: 0.7; }
.sel-reset-w:hover { opacity: 1; color: var(--cc-text); background: var(--cc-surface-2); }
/* Pinned columns. They need an OPAQUE background or the scrolled cells show THROUGH them — and it has
   to track the ROW's state, or a hovered or selected row loses its tint exactly where it is frozen.
   Hence `--row-bg` rather than a fixed colour: the selected tint is a `color-mix` onto transparent for
   the normal cells, and the same mix onto the page background here. */
.sel-table { --row-bg: var(--cc-bg); }
.sel-row:hover { --row-bg: var(--cc-surface-2); }
.sel-on { --row-bg: color-mix(in srgb, var(--cc-selected) 12%, var(--cc-bg)); }
.sel-sticky { position: sticky; z-index: 2; background: var(--row-bg); }
.sel-sticky-pick { left: 0; }
thead .sel-sticky { z-index: 3; background: var(--cc-bg); }
/* `relative` only so the resize handle can sit on the header's right edge. It must NOT beat the sticky
   columns: `.sel-table.sized th` is (0,2,0) and `.sel-sticky` is (0,1,0), so a pinned HEADER cell was
   winning `position: relative` while its body cell stayed `sticky` — and `relative` + `left: 60px`
   SHIFTS the cell 60px right without moving the layout, so the header slid over its neighbour and
   stopped agreeing with the rows. A sticky box is a containing block too, so the handle is fine. */
.sel-table.sized th { position: relative; }
.sel-table.sized th.sel-sticky, .sel-table.sized td.sel-sticky { position: sticky; }
.sel-table.sized th, .sel-table.sized td { overflow: hidden; text-overflow: ellipsis; }
/* `stickyHeader`: the header row pins to the TOP of the caller's scroll box, above the body's pinned
   cells (z 2); a header cell that is also a pinned column is above both. Opaque, and the bottom rule is
   a shadow because a collapsed border does not travel with a sticky cell. Out-ranks `.sized th`. */
.sel-table.sticky-head thead th {
  /* `top: 0` sticks at the scroll box's PADDING edge, so rows show through a strip above the header;
     a padded scroll box publishes its top padding as `--cc-scroll-pad-top` (BaseModal's body does). */
  position: sticky; top: calc(var(--cc-sticky-above) - var(--cc-scroll-pad-top)); z-index: 3; background: var(--cc-bg);
  box-shadow: inset 0 -1px 0 var(--cc-border);
}
.sel-table.sticky-head thead th.sel-sticky { z-index: 4; }
/* lifted by hand (`headLift`): the transform makes the header its own stacking context, so it needs a
   z-index of its own to stay above the rows' pinned cells (z 2) — below a pinned section bar (z 5) */
.sel-table.sticky-head thead.sel-head-lifted { position: relative; z-index: 4; }
/* …and with the lift doing the vertical placement, CSS sticky keeps only the horizontal pinning */
.sel-table.sticky-head-lift thead th { top: auto; }
/* a row scrolled into view (`followSelection`) stops below the pinned header, not under it */
.sel-table.sticky-head tbody tr { scroll-margin-top: 2rem; }
.sel-col-resize {
  position: absolute; right: 0; top: 0; width: 5px; height: 100%;
  cursor: col-resize; z-index: 1;
}
.sel-col-resize::after {
  content: ''; position: absolute; right: 1px; top: 20%; bottom: 20%; width: 1px;
  background: var(--cc-border);
}
.sel-col-resize:hover::after { background: var(--cc-accent); }
/* ── Compact density ──────────────────────────────────────────────────────────
   A dense status feed rather than a comfortable table: one step down the type scale and roughly half
   the cell padding. Only spacing and size change — colour, selection, sorting and sticky behaviour are
   the same table, so a compact list still agrees with every other one about what a selected row is. */
.sel-table.compact { font-size: var(--cc-fs-xs); }
.sel-table.compact th { padding: 0.05rem 0.3rem; }
.sel-table.compact td { padding: 0.1rem 0.3rem; }
.sel-table.compact .sel-actions > * + * { margin-left: 0.15rem; }
/* the radio/checkbox gutter shrinks with everything else — at default it is 28px of a 280px panel */
.sel-table.compact .sel-col-pick { width: 1.25rem; }
.sel-table.compact input[type="radio"], .sel-table.compact input[type="checkbox"] {
  width: 11px; height: 11px; margin: 0;
}
/* an over-long value truncates instead of widening the table; the row tooltip carries the full text */
.sel-ellipsis { max-width: 0; width: 100%; overflow: hidden; text-overflow: ellipsis; }
/* `windowed`: the stand-ins for the rows not rendered — no rule, no padding, just their height */
.sel-table .sel-spacer > td { padding: 0; border: 0; }
/* an EMPTY `row-detail` slot still renders a <tr>, so it must not draw a border/hover of its own */
.sel-detail-row:hover { background: none; }
.sel-empty { text-align: center; padding: 0.6rem; }
.sel-row { cursor: pointer; }
.sel-row:hover { background: var(--cc-surface-2); }
/* selected = `--cc-selected` (neutral), as a tint + left rule rather than a solid fill — `--cc-selected` is the house
   ACCENT (canvas panels ring with it), so filling the row would read as a different component */
.sel-on { background: color-mix(in srgb, var(--cc-selected) 12%, transparent); }
.sel-on td:first-child { box-shadow: inset 2px 0 0 var(--cc-selected); }
</style>
