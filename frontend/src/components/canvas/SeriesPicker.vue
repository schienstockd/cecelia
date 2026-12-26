<!--
  Read-only population picker for the SUMMARY canvas — the cross-image / cross-segmentation series
  selector. Unlike the gating PopulationManager (single tree, mutation: rename/delete/gate), this
  lists the populations AVAILABLE across the selected images, GROUPED BY SEGMENTATION (value_name),
  and the user eye-selects which ones to plot. Each selected (segmentation, pop) is a plot series —
  so populations from DIFFERENT segmentations can be overlaid on one plot (docs/UI.md).

  Source data comes from GET /api/plots/populations (the union across the selected images). The
  host owns the selection set (keyed by `tkey`) and the highlight scope; this component is purely
  presentational + emits toggles. Draggable by its header (shared useFloatingPanel), collapsible.
-->
<script setup lang="ts">
import { computed } from 'vue'
import { tkey, pickedOrderChips, mergePickOrder, pickerRows, rowTarget, type PickerRow } from '../../plots/series'
import { allSelected, bulkTurnsOn, toggleAllSelection } from '../../utils/tableSelection'
import { useSettingsStore } from '../../stores/settings'
import { listedDepth } from '../../utils/searchSelect'
import ChipSelect from '../ChipSelect.vue'
import type { VisProps } from '../../plots/plot'
import type { SegmentationPops } from '../../plots/types'
import CanvasSidePanel from './CanvasSidePanel.vue'
import { popAvailable, type PlotReadout } from '../../plots/plotReadout'
import { useProjectStore } from '../../stores/project'
import { usePopRunFilter, popRuns, runListed, shownRuns } from '../../utils/popRuns'

const props = defineProps<{
  groups: SegmentationPops[]          // populations available, grouped by segmentation
  selected: string[]                  // selected target keys (tkey), in the current scope
  scope: 'global' | 'local'
  // The shared plot-styling block, OPT-IN as `CanvasSidePanel` documents it: omit the bag and the
  // block does not render. The Track canvas's rail is the case that needs the omission — its track
  // panels read no `vis`, so offering layout/points/colours there would be five controls wired to
  // nothing, which is the dead-chrome failure the rail plan exists to avoid.
  vis?: VisProps
  // header identity, when this picker is not "Populations" — the Track canvas swaps this box in for the
  // gating tree, and two boxes that differ only in their rows are two boxes a user cannot tell apart.
  title?: string
  icon?: string
  readout?: PlotReadout               // active plot's last render: stats test + auto-overridden settings
  docked?: boolean                    // render in a fixed rail (Analysis board) instead of floating
  // the active plot doesn't use this selection — either it is PRECOMPUTED (plots/popTypes.ts
  // isPrecomputedSpec, populations fixed by the run it reads) or it is self-contained (`rail: 'none'`,
  // it picks its own data in-panel). Say so instead of offering dead toggles; the panel stays for its
  // styling block + scope footer.
  selectionUnused?: boolean
  unusedNote?: string
  // ONE population at a time (the host enforces it in its toggle handler; this only makes the picker
  // SAY so). A list that behaves like radio buttons while looking like checkboxes is a control that
  // lies about itself — the note is the cheapest way to stop that being a surprise.
  single?: boolean
  // Manual-apply (opt-in): when on, pop toggles stage in the host and only apply on the Apply chip.
  // See useSummaryData.manualApply — the escape hatch for a canvas with many pops / images where a
  // per-click fetch trickles pops into the plot. `null` = host doesn't offer staging; anything else
  // (true / false) forwards the toggle state to CanvasSidePanel. Same tri-state as CollapsibleSection.
  manualApply?: boolean | null
  hasStaged?: boolean
  stagedChangeCount?: number
  reloadable?: boolean | null      // forward to CanvasSidePanel — manual reload button (null = hide)
  // "compare by attribute": the attribute groups in the order the plots draw them (draggable). Omit, or
  // fewer than two, and the strip doesn't render.
  attrGroups?: string[]
  // the family listed, and the active plot's other families with the pages that offer them — a page
  // curates its families, so a one-family list must say it is one family
  familyNote?: { listed: string; elsewhere: string[] }
  // the active plot is a TRACK plot: each `_tracked` row folds into the population it tracks
  // (`pickerRows`), and the order chips name it so (`pickedOrderChips`)
  tracks?: boolean
}>()
const emit = defineEmits<{
  toggle: [valueName: string, pop: string, popType: string]
  /** the picked keys in a new order (dragged) or fewer (a chip clicked off) — the plots' order */
  reorder: [keys: string[]]
  /** the attribute groups in a new order (dragged) */
  'reorder:attrs': [groups: string[]]
  'update:scope': ['global' | 'local']
  'update:vis': [patch: Partial<VisProps>]
  'update:manualApply': [boolean]
  'apply:staged': []
  'discard:staged': []
  reload: []
}>()

// Which clustering runs are listed (`utils/popRuns.ts`) — the newest until picked, shared with the viewer,
// per project. A pop of a hidden run is dropped from the list unless it is picked: a plotted series must
// stay findable.
const project = useProjectStore()
const runFilter = usePopRunFilter(() => project.loadedProjectUid ?? '')
// per segmentation × pop type → its runs and the ones shown
const groupTypeRuns = computed(() => new Map(props.groups.map(g => {
  const types = [...new Set(g.populations.map(p => p.popType))]
  return [g.valueName, types.map(pt => {
    const pops = g.populations.filter(p => p.popType === pt)
    return { popType: pt, pops, all: popRuns(pops), shown: shownRuns(runFilter.picks.value, g.valueName, pt, pops) }
  })]
})))
// …the pop types whose pops come from two or more runs, which get a row of run chips
const groupRuns = computed(() => new Map([...groupTypeRuns.value].map(([vn, rs]) => [vn, rs.filter(r => r.all.length > 1)])))
const popRunListed = (vn: string, popType: string, run: string | undefined) =>
  runListed(groupTypeRuns.value.get(vn)?.find(r => r.popType === popType)?.shown ?? [], run)
const runChips = (all: string[]) => all.map(r => ({ value: r, label: r, tip: `Clustering run ${r}` }))
// the rows each segmentation SHOWS — on a track plot, `_tracked` folded into its population
const rowGroups = computed(() => props.groups.map(g => ({ valueName: g.valueName,
  rows: pickerRows(g.populations.filter(p => popRunListed(g.valueName, p.popType, p.run)
                                             || isLit(g.valueName, p.path, p.popType)), !!props.tracks) })))
// each segmentation's row indent: a child of a hidden run's population must not read as the row before's
const indentOf = computed(() => new Map(rowGroups.value.map(g => [g.valueName, listedDepth(g.rows)])))
const total = computed(() => rowGroups.value.reduce((n, g) => n + g.rows.filter(r => !r.inert).length, 0))
const inertKeys = computed(() => new Set(rowGroups.value.flatMap(g => g.rows.filter(r => r.inert)
  .map(r => tkey(r.popType, g.valueName, r.path)))))
const isLit = (vn: string, pop: string, pt: string) => props.selected.includes(tkey(pt, vn, pop))
// the active plot has no data for this population (a per-image metric's run did not score it): it can't
// be added, but a stale pick can still be taken off
// …or, on a track plot, it is a plain population with no tracks of its own (`pickerRows` inert)
const isInert = (vn: string, pop: string, pt: string) => inertKeys.value.has(tkey(pt, vn, pop))
const isOff = (vn: string, pop: string, pt: string) =>
  (!popAvailable(props.readout, vn, pop) || isInert(vn, pop, pt)) && !isLit(vn, pop, pt)
function pick(vn: string, pop: string, pt: string) { if (!isOff(vn, pop, pt)) emit('toggle', vn, pop, pt) }
// a folded row (`PickerRow.also`) also stands for its plain population's pick: shown lit by it, and
// clicking takes that pick off rather than adding the tracked one beside it
const rowPath = (vn: string, r: PickerRow) => rowTarget(r, q => isLit(vn, q, r.popType))
const rowLit = (vn: string, r: PickerRow) => isLit(vn, rowPath(vn, r), r.popType)
const rowOff = (vn: string, r: PickerRow) => isOff(vn, rowPath(vn, r), r.popType)
const pickRow = (vn: string, r: PickerRow) => pick(vn, rowPath(vn, r), r.popType)
// the picked populations in plot order, draggable — only when there is an order to choose
const orderChips = computed(() => pickedOrderChips(props.selected, props.groups, { tracks: !!props.tracks }))
const showOrder = computed(() => !props.selectionUnused && !props.single && orderChips.value.length > 1)
// a chip dropped or dragged reorders only the picks the strip shows; the other slots' picks stay put
function reorderShown(shown: string[]) {
  emit('reorder', mergePickOrder(props.selected, shown, orderChips.value.map(c => c.value)))
}
// "All" row: every population this picker lists and can be picked, in one click — the same row the
// gating PopulationManager has. One selection write (via `reorder`, which every host applies as the
// whole selection) rather than a toggle per row.
const listedKeys = computed(() => rowGroups.value.flatMap(g => g.rows
  .filter(p => !isOff(g.valueName, p.path, p.popType)).map(p => tkey(p.popType, g.valueName, p.path))))
const showAll = computed(() => !props.selectionUnused && !props.single && listedKeys.value.length > 1)
const allLit = computed(() => allSelected(listedKeys.value, props.selected))
const settings = useSettingsStore()
const allTurnsOn = computed(() => bulkTurnsOn(listedKeys.value.filter(k => props.selected.includes(k)).length,
                                              listedKeys.value.length, settings.bulkToggleClearsFirst))
const toggleAll = () => emit('reorder', toggleAllSelection(listedKeys.value, props.selected, settings.bulkToggleClearsFirst))
const attrChips = computed(() => (props.attrGroups ?? []).map(g => ({ value: g, label: g, tip: g })))
// a chip clicked off would drop the group from the order, not from the plot — so only a reorder counts
function reorderAttrs(v: string[]) { if (v.length === attrChips.value.length) emit('reorder:attrs', v) }
</script>

<template>
  <CanvasSidePanel :count="total" :scope="scope" :vis="vis" :docked="docked" :readout="readout"
                        v-bind="{ ...(title ? { title } : {}), ...(icon ? { icon } : {}) }"
                        :options-sections="['layout', 'points', 'colours', 'labels', 'stats']"
                        :manual-apply="manualApply" :has-staged="hasStaged"
                        :staged-change-count="stagedChangeCount" :reloadable="reloadable"
                        @update:scope="emit('update:scope', $event)" @update:vis="emit('update:vis', $event)"
                        @update:manualApply="emit('update:manualApply', $event)"
                        @apply:staged="emit('apply:staged')" @discard:staged="emit('discard:staged')"
                        @reload="emit('reload')" list-key="seriesPicker.list">
    <div v-if="selectionUnused" class="pick-empty cc-muted">
      {{ unusedNote ?? "This plot's populations come from its run." }}
    </div>
    <div v-else-if="!total" class="pick-empty cc-muted">No populations in the selected segmentations.</div>
    <div v-else-if="single" class="pick-note cc-muted cc-fs-2xs">one at a time</div>
    <div v-if="familyNote && !selectionUnused" class="pick-family cc-fs-2xs">
      <span>{{ familyNote.listed }}</span>
      <span v-for="e in familyNote.elsewhere" :key="e" class="cc-muted">{{ e }}</span>
    </div>
    <div v-if="showOrder" class="pick-order">
      <span class="cc-muted cc-fs-2xs" v-tooltip.left="'Drag to set the order on the plots'">plot order</span>
      <ChipSelect multiple reorderable :options="orderChips" :model-value="orderChips.map(c => c.value)"
                  aria-label="Population order on the plots"
                  @update:model-value="v => reorderShown(v as string[])" />
    </div>
    <div v-if="!selectionUnused && attrChips.length > 1" class="pick-order">
      <span class="cc-muted cc-fs-2xs" v-tooltip.left="'Drag to set the order of the attribute groups on the plots'">attribute order</span>
      <ChipSelect multiple reorderable :options="attrChips" :model-value="attrGroups ?? []"
                  aria-label="Attribute group order on the plots"
                  @update:model-value="v => reorderAttrs(v as string[])" />
    </div>
    <div v-if="showAll" class="pick-row pick-allrow">
      <span class="pick-name cc-fs-2xs cc-muted">All populations</span>
      <button class="pick-eye cc-btn cc-btn-bare cc-btn-icon" :class="{ lit: allLit }"
              v-tooltip.left="allTurnsOn ? 'Plot all populations' : 'Remove all from plots'" @click="toggleAll">
        <i :class="allLit ? 'pi pi-eye' : 'pi pi-eye-slash'" />
      </button>
    </div>
    <template v-for="grp in (selectionUnused ? [] : rowGroups)" :key="grp.valueName">
      <div v-if="grp.rows.length" class="pick-group-head">{{ grp.valueName }}</div>
      <div v-for="r in groupRuns.get(grp.valueName) ?? []" :key="'runs' + r.popType" class="pick-order"
           v-tooltip.bottom="'Clustering runs to list'">
        <span class="cc-muted cc-fs-2xs">runs{{ (groupRuns.get(grp.valueName)?.length ?? 0) > 1 ? ` · ${r.popType}` : "" }}</span>
        <ChipSelect multiple :options="runChips(r.all)" :model-value="r.shown" aria-label="Clustering runs to list"
                    @update:model-value="v => runFilter.setShown(grp.valueName, r.popType, r.pops, v as string[])" />
      </div>
      <div v-for="p in grp.rows" :key="p.popType + grp.valueName + p.path"
           class="pick-row" :class="{ active: rowLit(grp.valueName, p), off: rowOff(grp.valueName, p) }"
           :style="{ paddingLeft: 12 + (indentOf.get(grp.valueName)?.(p) ?? 0) * 14 + 'px' }"
           @click="pickRow(grp.valueName, p)">
        <span class="pick-swatch" :style="{ background: p.colour }" />
        <span class="pick-name">{{ p.name }}</span>
        <span v-if="p.popType !== 'live'" class="pick-tag" v-tooltip.left="'Gated on per-track properties'">{{ p.popType }}</span>
        <button class="pick-eye cc-btn cc-btn-bare cc-btn-icon" :class="{ lit: rowLit(grp.valueName, p) }"
                v-tooltip.left="rowOff(grp.valueName, p)
                  ? (isInert(grp.valueName, p.path, p.popType) ? 'No tracks of its own' : 'Not in this run')
                  : rowLit(grp.valueName, p) ? 'Remove from plots' : 'Plot this population'"
                @click.stop="pickRow(grp.valueName, p)">
          <i :class="rowLit(grp.valueName, p) ? 'pi pi-eye' : 'pi pi-eye-slash'" />
        </button>
      </div>
    </template>
  </CanvasSidePanel>
</template>

<style scoped>
/* row styles — applied to the population list rendered into CanvasSidePanel's default slot
   (slotted content keeps THIS component's scoped styles; the chrome lives in the shell, prefixed
   `csp-`). `pick-` is this component's own prefix: it was `pm-` from when the shell was the
   population manager, which made two different components look like one. */
.pick-note { padding: 2px 12px 4px; }
.pick-order { display: flex; flex-direction: column; gap: 2px; padding: 4px 8px 6px; border-bottom: 1px solid var(--cc-border); }
.pick-empty { padding: 12px; }
/* the "All" row is a control strip, not a population: no pick cursor or hover */
.pick-row.pick-allrow { cursor: default; }
.pick-row.pick-allrow:hover { background: none; }
.pick-family { display: flex; flex-direction: column; padding: 4px 8px; border-bottom: 1px solid var(--cc-border); }   /* + .cc-muted */
.pick-group-head {
  padding: 5px 8px; background: var(--cc-surface-2); color: var(--cc-text-dim);
  font-size: var(--cc-fs-2xs); text-transform: uppercase; letter-spacing: 0.06em;
  border-bottom: 1px solid var(--cc-border); position: sticky; top: 0; z-index: 1;
}
.pick-row { display: flex; align-items: center; gap: 6px; padding: 4px 8px 4px 12px; cursor: pointer; border-bottom: 1px solid var(--cc-border); }
.pick-row:hover { background: var(--cc-surface-2); }
.pick-row.active { background: color-mix(in srgb, var(--cc-accent) 22%, transparent); }
.pick-row.off { opacity: 0.35; cursor: not-allowed; }
.pick-row.off:hover { background: none; }
.pick-swatch { width: 14px; height: 14px; border-radius: var(--cc-radius-xs); flex-shrink: 0; border: 1px solid var(--cc-swatch-edge); }
.pick-name { flex: 1; white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.pick-tag { font-size: var(--cc-fs-3xs); text-transform: uppercase; letter-spacing: 0.04em; color: var(--cc-text-dim);
  border: 1px solid var(--cc-border); border-radius: var(--cc-radius-xs); padding: 0 3px; flex-shrink: 0; }
/* the eye is `cc-btn cc-btn-bare cc-btn-icon`; the only rule it needs of its own is the LIT state —
   its old `:hover` was byte-identical to `.cc-btn-bare:hover` and is gone. */
.pick-eye.lit { color: var(--cc-accent); }
</style>
