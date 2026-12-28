<!--
  Shared two-column module layout.
  Left column: SetBar + count bar + optional attr filter + collapsible ImageTable
               + a consistent collapsible #plots canvas + optional #below-table slot.
  Right column: slot #right — TaskRunner, MetadataPanel, or a custom panel.

  Props
  ─────
    module        string?   Passed to ImageTable for per-module column config.
    allowManage   bool      SetBar: show New/Rename/Delete set controls (default: false).
    showAttrs     bool      ImageTable: show attr columns (default: false).
    editableMeta  bool      ImageTable: allow inline attr/channel-name editing — Metadata page ONLY
                            (default: false; every other page shows these read-only).
    showFilter    bool      Show the attr-value filter panel (default: true).
    plotsLabel    string    Heading for the #plots section (default: 'Plots').
    noSetHint     string    Custom empty-state message.

  Slots
  ─────
    #actions  { hasSet, setUid, selectedUids,
                selectUids }                    — extra items in the action bar. The selection is
                                                  passed in so a bar item can ACT on it (Import's
                                                  copy/move/remove); `selectUids([])` clears it.
    #right    { setUid, selectedUids,
                selectedNames }                 — the right-hand panel.
    #plots    { setUid, selectedUids,
                selectedNames, selectUids,
                orderedUids }                   — the module's plot canvas. ModuleLayout wraps it in
                                                  ONE consistent, collapse-persisted CollapsibleSection
                                                  (labelled `plotsLabel`) — do NOT wrap it yourself.
                                                  This is how every module page gets the SAME
                                                  collapsible plot canvas.
    #below-table { setUid, selectedUids,
                   selectedNames, selectUids }  — extra custom content below the plots (rare).
                                                  Wrap each piece in <CollapsibleSection> yourself.
                                                  `selectUids(uids)` drives the image selection.

  Emits
  ─────
    selectionChange(uids: string[])             — whenever the image selection changes.

  See docs/UI.md for the full module page authoring guide.
-->
<script setup lang="ts">
import { ref, computed, watch, onMounted, onUpdated, onBeforeUnmount, useSlots, useTemplateRef } from 'vue'
import { profileStorage } from '../utils/profileStorage'
import { debouncedSave } from '../utils/debouncedSave'
import { onRevealPlots, setSectionOpen, useStoredSectionOpen } from '../utils/sectionOpen'
import { usePlotFullscreen, reportCanvasMaximised } from '../composables/usePlotFullscreen'
import { useProjectStore } from '../stores/project'
import { useTaskDefsStore } from '../stores/taskDefs'
import { isExcluded, canSelectExcluded, dropExcluded } from '../utils/inclusion'
import CcToggle from './CcToggle.vue'
import { ROW_FILTERS, rowFilterKey, anyRowFilterActive, hiddenByRowFilters, nextRowFilterValue,
  parseRowFilterValue, serializeRowFilterValue, rowFilterButton, rowFilterShown, rowFiltersOff,
  type RowFilterState } from '../utils/rowFilters'
import { emptyAttrFilter, attrFilterActive, matchesAttrFilter, attrKeysOf, APPLY_WAIT, SELECT_SHOWN_WAIT,
         type AttrFilterState } from '../utils/attrFilter'
import AttrFilterPanel from './AttrFilterPanel.vue'
import { funsRunAcross, wasProcessedWith, funModuleLabel, type ProcMode } from '../utils/runLog'
import { imageTableCsvRows, matchesImageSearch, imageSearchSuggestions } from '../utils/imageTable'
import SuggestInput from './SuggestInput.vue'
import { rowsToCsv, downloadBlob } from '../plots/export'
import SetBar from './SetBar.vue'
import ChecksCluster from './ChecksCluster.vue'
import FindLeadsButton from './FindLeadsButton.vue'
import ImageTable from './ImageTable.vue'
import CollapsibleSection from './CollapsibleSection.vue'
import CollapsiblePanel from './CollapsiblePanel.vue'
import HeaderLaunchers from './HeaderLaunchers.vue'
import TeleportPopover from './TeleportPopover.vue'
import { useCopyFlash } from '../composables/useCopyFlash'
import { moduleKeyFromFun } from '../utils/taskModule'
import { resultLine, resultVerb, resultSkipped } from '../utils/resultLine'
import { formatAgo } from '../utils/formatAgo'
import { TASK_STATUS } from '../lib/taskStatus'
import HandCheckButton from './HandCheckButton.vue'
import { useSettingsStore } from '../stores/settings'

const props = withDefaults(defineProps<{
  module?:      string
  allowManage?: boolean
  showAttrs?:   boolean
  editableMeta?: boolean
  showFilter?:  boolean
  singleSelect?: boolean   // radio-style image selection (e.g. gating works on one image)
  plotsLabel?:  string
  noSetHint?:   string
  // The #right panel's width bounds. These used to live inside the panels themselves, back when each
  // owned its own width — TaskRunner 200/600/280, MetadataPanel 260/520/280. The host owns the width
  // now (one panel, one handle), so the numbers have to come from here or they are silently lost:
  // the default 280 is what both pinned themselves to, and the min/max are what each CHOSE.
  // A floor is content-driven — the metadata panel's labelled fields stop being usable below ~260.
  rightDefaultWidth?: number
  rightMinWidth?: number
  rightMaxWidth?: number
  cohortFuns?:  string[]  // explicit cohort funs for the "Check cohort" button (custom pages); overrides COHORT_STAGES
}>(), {
  allowManage: false,
  showAttrs:   false,
  editableMeta: false,
  showFilter:  true,
  singleSelect: false,
  plotsLabel:  'Plots',
  noSetHint:   'Select a set to get started.',
})

// The two persisted sections — named once, used by the template and by `revealPlots`: something
// pointing at a plot on this page (Kiwi) asks for the plots to be the first thing in view, so the
// image table folds away and the plots open (`utils/sectionOpen.ts`).
const imagesOpenKey = computed(() => `cc-images-open:${props.module ?? 'default'}`)
const plotsOpenKey  = computed(() => `cc-plots-open:${props.module ?? 'default'}`)
onBeforeUnmount(onRevealPlots(() => {
  setSectionOpen(imagesOpenKey.value, false)
  setSectionOpen(plotsOpenKey.value, true)
}))

// Plot-canvas fullscreen — one app-wide flag (per-profile), reachable from every module page's
// set row (⋯ menu). When maximised, the whole image panel (set row + result line + filters + Images +
// plots) covers the viewport — the image table stays so images can still be selected and filtered;
// only the app shell and the right panel go. Force the plots open on maximise (and on mount) so switching
// pages while maximised does not land in a closed section.
const { maximised: plotsMaximised, toggle: togglePlotsMaximised } = usePlotFullscreen()
watch(plotsMaximised, (v) => { if (v) setSectionOpen(plotsOpenKey.value, true) }, { immediate: true })

const emit = defineEmits<{
  selectionChange: [uids: string[]]
}>()

// #right panel width — persisted per module, so a page's runner keeps the width the user gave IT.
// The panel itself (handle + collapse + resize) is `CollapsiblePanel`; this only names the key.
// Width stays per module, collapse is the one shared flag — see that component.
const rightWidthKey = computed(() => props.module ? `cc.rightw.${props.module}` : 'cc.rightw.default')

const project    = useProjectStore()
const taskDefs   = useTaskDefsStore()
const settings   = useSettingsStore()
const activeSet  = computed(() => project.activeSet())
// The flag is app-wide and persisted; THIS page is only maximised when it has plots and a set. One
// predicate for the class, the launcher strip and the floating-panel lift (reported out).
// `useSlots()` is not reactive (utils/slotsReactivity.test.ts), so slot presence is copied into a ref
// after each render rather than read inside the computed.
const slots = useSlots()
const hasPlots = ref(!!slots.plots)   // seeded at setup, so a reload while maximised does not flash
const syncHasPlots = () => { hasPlots.value = !!slots.plots }
onMounted(syncHasPlots)
onUpdated(syncHasPlots)
const isMaximised = computed(() => plotsMaximised.value && hasPlots.value && !!activeSet.value)
reportCanvasMaximised(isMaximised)
// namespace remembered selections per module so they don't bleed across pages (docs/UI.md)
const selScope   = computed(() => props.module ?? 'default')
const selectedUids = ref<string[]>(
  activeSet.value ? project.getImageSelection(selScope.value, activeSet.value.uid) : []
)

const selectedNames = computed(() =>
  selectedUids.value.map(uid =>
    activeSet.value?.images.find(i => i.uid === uid)?.name ?? uid
  )
)

// ── Attr filter ────────────────────────────────────────────────────────────────

// The chips, the draft/applied split and the matching rule are `utils/attrFilter.ts` +
// `AttrFilterPanel.vue` — shared with the Movies list, which asks the same question of rows joined
// back to their image. This holds the state and decides what it narrows.
const attrFilter = ref<AttrFilterState>(emptyAttrFilter())

// Attributes and processing-history are two separate dropdowns off the action bar (Filter / Task),
// each COLLAPSED by default with its own open-state persisted per module (UI.md) — and following
// `setSectionOpen` on that key (`utils/sectionOpen.ts`).
const filtersOpen = useStoredSectionOpen(`cc-filters-open:${props.module ?? 'default'}`, false)
const taskOpen = useStoredSectionOpen(`cc-task-open:${props.module ?? 'default'}`, false)

// ── Row filters (Excluded / Imported / Scored) ──────────────────────────────────
// One persisted toggle per filter (Scored steps off → good → use with care), declared as data in utils/rowFilters.ts and rendered by a
// single v-for below — see that file for why they aren't three hand-written blocks. Excluded images
// are shown greyed by DEFAULT (not hidden); each toggle hides its rows only when switched on.
const rowFilterActive = ref<RowFilterState>(Object.fromEntries(
  ROW_FILTERS.map(f => [f.id, parseRowFilterValue(f, profileStorage.getItem(rowFilterKey(f.id, props.module)))])))
watch(rowFilterActive, v => {
  for (const f of ROW_FILTERS) {
    try { profileStorage.setItem(rowFilterKey(f.id, props.module), serializeRowFilterValue(v[f.id])) } catch { /* ignore */ }
  }
}, { deep: true })
// the filters worth showing, with their current count resolved once for the button + its tooltip
const rowFilters = computed(() => {
  const imgs = activeSet.value?.images ?? []
  // a hosted one is drawn by its host; an ON one is always drawn, or a stale saved filter is stuck on
  return ROW_FILTERS.filter(f => !f.host && rowFilterShown(f, rowFilterActive.value[f.id], imgs))
    .map(f => ({ def: f, btn: rowFilterButton(f, rowFilterActive.value[f.id], imgs) }))
})
// separate from the filter toggle above: the set header always states how many images are excluded,
// whether or not the Excluded filter is being used to hide them
const excludedCount = computed(() => (activeSet.value?.images ?? []).filter(isExcluded).length)

// ── Processed-with filter ────────────────────────────────────────────────────────
// "Which images have been processed with function X?" — derived from each image's automatic run log
// (the single source of truth), so no separate status attribute to keep in sync. Pick a function
// (only funs that have actually been run across the set are offered) + a mode: 'ever' (any run) or
// 'last' (the most recent run). Persisted per module alongside the other filter toggles.
const procFunKey  = computed(() => `cc-proc-fun:${props.module ?? 'default'}`)
const procModeKey = computed(() => `cc-proc-mode:${props.module ?? 'default'}`)
const procFun  = ref(profileStorage.getItem(`cc-proc-fun:${props.module ?? 'default'}`) ?? '')
const procMode = ref<ProcMode>(
  (profileStorage.getItem(`cc-proc-mode:${props.module ?? 'default'}`) as ProcMode) || 'ever')
watch(procFun,  v => { try { profileStorage.setItem(procFunKey.value, v) } catch { /* ignore */ } })
watch(procMode, v => { try { profileStorage.setItem(procModeKey.value, v) } catch { /* ignore */ } })
onMounted(() => { taskDefs.ensureLoaded() })   // for pretty function labels in the dropdown

// funs that have actually been run across the set — the candidate list for the "processed with" filter
const runFuns = computed(() =>
  funsRunAcross((activeSet.value?.images ?? []).map(i => i.runLog)))
const procFunLabel = (fun: string) => `${funModuleLabel(fun)} · ${taskDefs.labelFor(fun)}`
// the picked fun is only active as a filter while it's still a real candidate (a set switch may drop it)
const procActive = computed(() => !!procFun.value && runFuns.value.includes(procFun.value))

// Still needed here for the Filter button (nothing to offer without them) and the CSV export's
// one-column-per-attribute layout; the chips themselves are the panel's.
const attrKeys = computed(() => attrKeysOf(activeSet.value?.images ?? []))

// Search: find one image by uid or name (every word, `matchesImageSearch`) — the first row of the Filter
// pane, filtering as you type. Not persisted: it is a lookup, not a standing view of the set.
// The box updates at once; the TABLE follows once typing pauses (`appliedQuery`) — each table
// re-render is the whole cost (measured: up to ~2 ms per row brought back), so a word typed quickly
// re-renders it once, not per letter.
const imageQuery = ref('')
const appliedQuery = ref('')
const applyQuery = debouncedSave(() => { appliedQuery.value = imageQuery.value }, { wait: APPLY_WAIT })
watch(imageQuery, () => applyQuery.schedule())
onBeforeUnmount(() => applyQuery.cancel())
const searchActive = computed(() => props.showFilter && appliedQuery.value.trim() !== '')
const searchSuggestions = computed(() =>
  imageSearchSuggestions(activeSet.value?.images ?? [], imageQuery.value))

const hasApplied = computed(() => attrFilterActive(attrFilter.value))
// Returns the PREVIOUS array when the visible uids did not change (`prev`, Vue ≥3.4): every new array
// re-renders the whole table, which on a 2000-image set is ~1 s even when no row came or went — and
// typing a search ("M", "Mo", "Mou" … all matching every image) would pay that on every keystroke.
const filteredUids = computed<string[] | undefined>(prev => {
  const next = computeFilteredUids()
  return next && prev && next.length === prev.length && next.every((u, i) => u === prev[i]) ? prev : next
})
function computeFilteredUids(): string[] | undefined {
  const attrActive = props.showFilter && hasApplied.value
  const procOn     = props.showFilter && procActive.value
  const searchOn   = searchActive.value
  // Nothing narrowing the list → let ImageTable show everything (excluded still render, greyed).
  if (!attrActive && !procOn && !searchOn && !anyRowFilterActive(rowFilterActive.value)) return undefined
  const imgs = activeSet.value?.images ?? []
  const kept = imgs
    .filter(img => {
      if (hiddenByRowFilters(img, rowFilterActive.value)) return false
      if (procOn && !wasProcessedWith(img.runLog, procFun.value, procMode.value)) return false
      if (searchOn && !matchesImageSearch(img, appliedQuery.value)) return false
      return !attrActive || matchesAttrFilter(img.attr, attrFilter.value)
    })
  // A filter that keeps every image is no filter: `undefined` leaves the table untouched, where a full
  // uid list re-renders all of it (a search's first letters usually match everything).
  return kept.length === imgs.length ? undefined : kept.map(img => img.uid)
}

// "Show all" from the table's filtered-empty state: every row filter, the attribute filter, the
// processed-with filter and the search off — whichever of them hid the rows.
function clearFilters() {
  rowFilterActive.value = rowFiltersOff()
  attrFilter.value = emptyAttrFilter()
  procFun.value = ''
  applyQuery.cancel()
  imageQuery.value = ''
  appliedQuery.value = ''
}

// Drop out-of-view selections when filter changes. With "Select shown" on, the settled re-pick below
// does this too — dropping here as well would fetch every plot for the half-built filter at once.
watch(filteredUids, (uids) => {
  if (uids == null || followsShown.value) return
  const keep = new Set(uids)
  const next = selectedUids.value.filter(uid => keep.has(uid))
  if (next.length !== selectedUids.value.length) {
    selectedUids.value = next
    emit('selectionChange', next)
  }
})

// Visible images in table order (filtered list when a filter/hide-excluded is active, else all).
// Exposed to #plots so a canvas can step selection through the list (gating prev/next navigation).
const visibleUids = computed<string[]>(() =>
  filteredUids.value ?? (activeSet.value?.images ?? []).map(i => i.uid))

// "Select shown": while on, the selection follows the filters — every image they leave shown is
// selected, re-picked whenever what is shown changes (a manual tick in between stands until then).
// Persisted per module like the other filter toggles; not offered on single-select pages.
// The re-pick waits until the filters have been still for SELECT_SHOWN_WAIT: every selection change
// refetches each plot on the page over all selected images (seconds on a big set), and a filter is
// often built in steps — a few chips, a toggle — each of which would otherwise start that fetch.
const selectShownKey = `cc-select-shown:${props.module ?? 'default'}`
const selectShown = ref(profileStorage.getItem(selectShownKey) === '1')
watch(selectShown, v => { try { profileStorage.setItem(selectShownKey, v ? '1' : '') } catch { /* ignore */ } })
const followsShown = computed(() => selectShown.value && !props.singleSelect)
const shownUids = computed(() => canSelectExcluded(props.module)
  ? visibleUids.value : dropExcluded(visibleUids.value, activeSet.value?.images ?? []))
const selectShownSoon = debouncedSave(() => { if (followsShown.value) selectUids(shownUids.value) },
                                      { wait: SELECT_SHOWN_WAIT })
onBeforeUnmount(() => selectShownSoon.cancel())
// switching it on selects at once; only a change to what is shown waits
watch(followsShown, on => { selectShownSoon.cancel(); if (on) selectUids(shownUids.value) })
watch(() => shownUids.value.join(','), () => { if (followsShown.value) selectShownSoon.schedule() })

// Reset filters on set switch, but restore that set's remembered selection (ImageTable reseeds
// and emits too; reading the store here keeps the slot props correct without an intermediate empty)
watch(activeSet, (s) => {
  attrFilter.value   = emptyAttrFilter()
  imageQuery.value   = ''
  appliedQuery.value = ''
  selectedUids.value = s ? project.getImageSelection(selScope.value, s.uid) : []
  emit('selectionChange', selectedUids.value)
})

function onSelectionChange(uids: string[]) {
  selectedUids.value = uids
  emit('selectionChange', uids)
}

// Let below-table content drive the image selection (e.g. the cluster page's "select clustered
// images"). Writes the shared selection store; ImageTable watches it and re-seeds its checkboxes,
// which emits back through onSelectionChange to keep selectedUids in sync.
function selectUids(uids: string[]) {
  if (activeSet.value) project.setImageSelection(selScope.value, activeSet.value.uid, uids)
}

// Export the whole image table to CSV — EVERY image including excluded ones (flagged + their note),
// one column per attr. Row-building is a pure util (tested); rowsToCsv/downloadBlob are the shared
// export plumbing (plots/export.ts).
function exportCsv() {
  const imgs = activeSet.value?.images ?? []
  if (!imgs.length) return
  const rows = imageTableCsvRows(imgs, attrKeys.value)
  const name = `${activeSet.value?.name ?? 'images'}.csv`.replace(/[^\w.-]+/g, '_')
  downloadBlob(name, new Blob([rowsToCsv(rows)], { type: 'text/csv' }))
}

// ── Set row ⋯ menu + result line (docs/todo/GUI_LAYOUT_PLAN.md, M3; mock frame 1) ──────────────
// The ⋯ menu holds the episodic set-wide actions: CSV, the processed-with filter, maximise, and the
// set's ID. What a user toggles while reading the table —
// the checks, the row filters, the attribute filter — stays in the row.
const checks = useTemplateRef<InstanceType<typeof ChecksCluster>>('checks')
const moreOpen = ref(false)
const moreAnchor = ref<HTMLElement | null>(null)
const { isCopied: copiedSetUid, copy: copySetUid } = useCopyFlash()
function more(fn: () => void) { moreOpen.value = false; fn() }

// "Did my last run on this page work?" — derived from the run logs (utils/resultLine.ts).
const result = computed(() => props.module
  ? resultLine(activeSet.value?.images ?? [], fun => moduleKeyFromFun(fun) === props.module)
  : null)
const resultStyle = computed(() => result.value ? TASK_STATUS[result.value.status] : null)

</script>

<template>
  <div class="module-root">

    <div class="module-body">

      <!-- ── Left: image panel ─────────────────────────────────────── -->
      <!-- no #right panel (e.g. the Analysis page) → the panel runs flush to the viewport edge, jamming
           the right-aligned controls (filter toggle, board export, pop picker) + their tooltips against
           it. `no-right` adds a small right gutter so they have room. -->
      <!-- `is-plots-maximised` pins the panel to the viewport (see the CSS) -->
      <div class="image-panel"
        :class="{ 'no-right': !$slots.right, 'is-plots-maximised': isMaximised }">

        <!-- Set row (mock frame 1): the set and its recipe, the counts, the checks, the row filters and
             a ⋯ menu for the episodic actions. It lives in the image panel, so the right panel runs the
             page's full height. -->
        <div class="action-bar set-row">
          <SetBar inline :allow-manage="allowManage" />
          <span class="image-count cc-muted" v-if="activeSet">
            <template v-if="showFilter && filteredUids">
              {{ filteredUids.length }} / {{ activeSet.images.length }}
            </template>
            <template v-else>
              {{ activeSet.images.length }}
            </template>
            image{{ activeSet.images.length !== 1 ? 's' : '' }}
            <!-- an excluded image is still a "done" set member — call it out so the count isn't silently
                 over (excluded images drop out of analysis / cohort denominators). -->
            <span v-if="excludedCount > 0" class="cc-muted-warn"
                  v-tooltip.top="`${excludedCount} image(s) excluded from analysis — not counted downstream`">
              &nbsp;({{ excludedCount }} excluded)
            </span>
            <template v-if="selectedUids.length">
              &nbsp;·&nbsp;{{ selectedUids.length }} selected
            </template>
          </span>
          <span class="no-set-hint cc-muted" v-else>{{ noSetHint }}</span>
          <!-- a plain click REPLACES the selection; name the multi-pick gestures while one or none is
               picked (docs/UI.md → *Hidden gestures need a visible surface*) -->
          <span v-if="activeSet && !singleSelect && activeSet.images.length > 1 && selectedUids.length <= 1"
                class="cc-gesture-line"><kbd>Ctrl</kbd>-click adds · <kbd>Shift</kbd>-click a range</span>
          <div class="table-tools" v-if="activeSet && activeSet.images.length > 0">
            <!-- Checks: Acquisition, Design, QC (its click is the qcFlagged row filter), Cohort -->
            <ChecksCluster ref="checks" :set-uid="activeSet.uid" :module="module" :cohort-funs="cohortFuns"
              :qc-filter-on="!!rowFilterActive.qcFlagged"
              @toggle-qc-filter="rowFilterActive.qcFlagged = !rowFilterActive.qcFlagged" />
            <!-- beside the checks, not one of them: it has no pass or fail -->
            <FindLeadsButton :set-uid="activeSet.uid" @open-design="checks?.openDesign()" />
            <!-- Row filters (Excluded / Imported / Scored) — declared in utils/rowFilters.ts -->
            <button v-for="f in rowFilters" :key="f.def.id"
              class="filter-toggle" :class="{ active: f.btn.on }"
              @click="rowFilterActive[f.def.id] = nextRowFilterValue(f.def, rowFilterActive[f.def.id])"
              v-tooltip.left="f.btn.tip">
              <i :class="['pi', f.btn.icon]" />
              <span class="filter-label">{{ f.def.label }} {{ f.btn.count }}</span>
            </button>
            <!-- Filter: filter to images by attribute value (own dropdown) -->
            <button v-if="showFilter"
              class="filter-toggle" :class="{ active: hasApplied || searchActive || filtersOpen }"
              @click="filtersOpen = !filtersOpen"
              v-tooltip.left="filtersOpen ? 'Hide filters' : attrKeys.length ? 'Search images, filter by attribute' : 'Search images by name or ID'">
              <i class="pi pi-filter" />
              <span class="filter-label">Filter{{ hasApplied || searchActive ? ' •' : '' }}</span>
              <i :class="['pi', filtersOpen ? 'pi-chevron-up' : 'pi-chevron-down']" class="filter-caret" />
            </button>
            <!-- an active processed-with filter stays visible after its toggle moved into ⋯ -->
            <button v-if="showFilter && procActive && !taskOpen" class="filter-toggle active"
              @click="taskOpen = true" v-tooltip.left="'Filtered by processing history — click to change'">
              <i class="pi pi-list-check" /><span class="filter-label">Task •</span>
            </button>
            <!-- Maximised, the header is covered — so its launchers (Viewer / Lab log / Help / Ask Kiwi)
                 ride along here, the same component; the panels lift above the maximised canvas
                 (PANEL_Z_LIFTED, utils/panelStack.ts). Restore stays a button while maximised (Esc too). -->
            <HeaderLaunchers v-if="isMaximised" />
            <button v-if="plotsMaximised && $slots.plots" class="filter-toggle active"
              @click="togglePlotsMaximised" v-tooltip.left="'Restore layout (Esc)'" aria-label="Restore layout">
              <i class="pi pi-window-minimize" /><span class="filter-label">Restore</span>
            </button>
            <button ref="moreAnchor" class="cc-btn cc-btn-ghost cc-btn-icon" :class="{ 'cc-btn-on': moreOpen }" data-guide="set.more"
              @click="moreOpen = !moreOpen" v-tooltip.left="'Export, processing filter, maximise, set ID'"
              aria-label="More set actions" aria-haspopup="menu">
              <i class="pi pi-ellipsis-h" />
            </button>
            <TeleportPopover v-model="moreOpen" :anchor="moreAnchor" placement="bottom-end" flush>
              <div class="cc-actions-menu" role="menu">
                <!-- the whole table, including excluded images + their notes -->
                <button class="cc-actions-item" role="menuitem" @click="more(exportCsv)">
                  <i class="pi pi-download" /> Export table (CSV)
                </button>
                <button v-if="showFilter && runFuns.length > 0" class="cc-actions-item" role="menuitem"
                  @click="more(() => { taskOpen = !taskOpen })">
                  <i class="pi pi-list-check" /> {{ taskOpen ? 'Hide processing filter' : 'Filter by processing history' }}
                </button>
                <button v-if="$slots.plots && !plotsMaximised" class="cc-actions-item" role="menuitem"
                  @click="more(togglePlotsMaximised)">
                  <i class="pi pi-window-maximize" /> Maximise images + plots
                </button>
                <button class="cc-actions-item" role="menuitem" @click="copySetUid(activeSet.uid)">
                  <i :class="copiedSetUid() ? 'pi pi-check' : 'pi pi-copy'" />
                  {{ copiedSetUid() ? 'Copied' : 'Copy set ID' }}
                  <span class="cc-muted cc-fs-xs set-uid">{{ activeSet.uid }}</span>
                </button>
              </div>
            </TeleportPopover>
          </div>
        </div>
        <!-- Result line: the last run on this page and its outcome, then the page's own actions
             (#actions — Correct labels / tracks, Import's copy/move/remove …). -->
        <div v-if="activeSet && (result || $slots.actions)" class="result-row cc-row cc-row-loose">
          <span v-if="result && resultStyle" class="result-line" data-guide="layout.resultLine">
            <i :class="['pi', resultStyle.icon]" :style="{ color: resultStyle.color }" />
            {{ taskDefs.labelFor(result.fun) }} {{ resultVerb(result) }}
            <span v-if="result.skipped" class="cc-muted-warn"
              v-tooltip.bottom="result.skipped.reason">· {{ resultSkipped(result) }}</span>
            <span v-if="formatAgo(result.at)" class="cc-muted">· {{ formatAgo(result.at) }}</span>
            <RouterLink to="/tasks" class="result-log cc-fs-xs"
              v-tooltip.bottom="'Logs and history on the Tasks page'">Log</RouterLink>
            <HandCheckButton v-if="settings.recordHandChecks && result.status === 'done'"
              :fun="result.fun" :images="activeSet.images" />
          </span>
          <span class="spacer" />
          <!-- the page's actions are ONE wrap unit (like the Checks box): in a narrow panel they drop
               below the result line together, never split Add images from Import / Copy / Move / Delete -->
          <div v-if="$slots.actions" class="result-actions cc-row-group">
            <slot name="actions" :has-set="!!activeSet" :set-uid="activeSet?.uid"
              :selected-uids="selectedUids" :select-uids="selectUids" />
          </div>
        </div>
        <!-- Task dropdown: filter to images a given function has been run on (ever / on last run) -->
        <div v-if="showFilter && activeSet && runFuns.length > 0 && taskOpen" class="cc-filter-panel">
          <div class="cc-filter-row proc-row">
            <span class="cc-filter-key cc-eyebrow cc-fs-sm" v-tooltip.right="'Filter to images processed with a function'">Processed with</span>
            <div class="proc-controls cc-row">
              <select v-model="procFun" class="proc-select"
                v-tooltip.bottom="'Only show images this function has been run on'">
                <option value="">any function…</option>
                <option v-for="fun in runFuns" :key="fun" :value="fun">{{ procFunLabel(fun) }}</option>
              </select>
              <div class="proc-mode cc-muted" :class="{ disabled: !procFun }">
                <label v-tooltip.bottom="'Match images the function has EVER been run on'">
                  <input type="radio" value="ever" v-model="procMode" :disabled="!procFun" /> ever
                </label>
                <label v-tooltip.bottom="'Match only images whose most recent run was this function'">
                  <input type="radio" value="last" v-model="procMode" :disabled="!procFun" /> last run
                </label>
              </div>
            </div>
          </div>
        </div>

        <!-- Filter dropdown: the search box, then attribute-value chips — only when open. -->
        <AttrFilterPanel v-if="showFilter && activeSet && filtersOpen" noun="images"
          :rows="activeSet.images" v-model="attrFilter">
          <template #lead>
            <div class="cc-filter-row">
              <span class="cc-filter-key cc-eyebrow cc-fs-sm">Search</span>
              <span class="image-search">
                <SuggestInput v-model="imageQuery" :groups="searchSuggestions"
                  placeholder="Name or ID…" tip="Show only images whose name or ID contains these words" />
              </span>
              <button v-if="imageQuery" class="cc-btn cc-btn-ghost cc-btn-icon" aria-label="Clear search"
                @click="imageQuery = ''" v-tooltip.top="'Clear search'"><i class="pi pi-times" /></button>
            </div>
          </template>
          <template v-if="!singleSelect" #actions>
            <CcToggle class="filter-select-shown" v-model="selectShown" label="Select shown"
              v-tooltip.top="'Select every image the filters show'" />
          </template>
        </AttrFilterPanel>

        <!-- scrollable body: image table + below-table content -->
        <div class="panel-scroll">
          <!-- maximised: the table scrolls in its own capped box so the plots keep the viewport -->
          <!-- sticky: the Images bar stays in view while a long set scrolls, so it collapses from anywhere -->
          <CollapsibleSection label="Images" :max-height="isMaximised ? '35vh' : 'none'"
            :storage-key="imagesOpenKey" sticky>
            <div v-if="!activeSet" class="no-set cc-empty">
              <i class="pi pi-folder-open" style="font-size:2rem; opacity:0.2" />
              <p>No set selected.</p>
            </div>
            <ImageTable
              v-else
              :setUid="activeSet.uid"
              :module="module"
              :selection-scope="selScope"
              :show-attrs="showAttrs"
              :editable-meta="editableMeta"
              :single-select="singleSelect"
              :filter-uids="filteredUids"
              @selectionChange="onSelectionChange"
              @clear-filters="clearFilters"
            />
          </CollapsibleSection>

          <!-- Plot canvas — ONE consistent, collapse-persisted section for every module page.
               ModuleLayout owns the wrapper so no module can forget it or diverge.
               `plots-section` rides Vue's fallthrough onto the child's root, so the maximised rule
               below reaches it without touching the CollapsibleSection primitive. -->
          <CollapsibleSection v-if="$slots.plots && activeSet"
            data-guide="layout.plotsSection" class="plots-section"
            :label="plotsLabel" max-height="none" :fill="isMaximised"
            :storage-key="plotsOpenKey">
            <slot name="plots"
              :set-uid="activeSet.uid"
              :selected-uids="selectedUids"
              :selected-names="selectedNames"
              :select-uids="selectUids"
              :ordered-uids="visibleUids"
            />
          </CollapsibleSection>

          <slot name="below-table"
            :set-uid="activeSet?.uid"
            :selected-uids="selectedUids"
            :selected-names="selectedNames"
            :select-uids="selectUids"
          />
        </div>
      </div>

      <!-- ── Right: module-specific panel (collapsible + resizable) ── -->
      <CollapsiblePanel v-if="$slots.right" :storage-key="rightWidthKey" label="functions panel"
                        :min="rightMinWidth ?? 200" :max="rightMaxWidth ?? 680"
                        :default-width="rightDefaultWidth ?? 280">
        <!-- the module's panel (the recipe's next step is the sidebar flow's arrow, FLOW_RAIL_PLAN N) -->
        <div class="right-stack">
          <slot
            name="right"
            :set-uid="activeSet?.uid"
            :selected-uids="selectedUids"
            :selected-names="selectedNames"
          />
        </div>
      </CollapsiblePanel>

    </div>
  </div>
</template>

<style scoped>
/* next to the filter pane's Invert, spaced like it */
.filter-select-shown { margin-left: var(--cc-space-2xs); }
/* the Filter pane's search box: fills its row up to a readable width (the input is SuggestInput's) */
.image-search { flex: 1; min-width: 0; max-width: 22rem; display: flex; }
.image-search :deep(input) { flex: 1; min-width: 0; }
.module-root {
  display: flex;
  flex-direction: column;
  height: 100%;
  overflow: hidden;
}

.right-stack {
  flex: 1;
  min-width: 0;
  min-height: 0;
  display: flex;
  flex-direction: column;
}
.right-stack > :first-child { min-height: 0; }

.module-body {
  flex: 1;
  display: flex;
  overflow: hidden;
}

/* ── Image panel ──────────────────────────────────────────────────────────── */

.image-panel {
  position: relative;   /* anchors the Next footer on pages with no right panel */
  flex: 1;
  display: flex;
  flex-direction: column;
  overflow: hidden;
  min-width: 0;
}
/* Right gutter when there's no #right panel to provide one — inset the content of the toolbar + plot
   area so the right-aligned controls (and their tooltips/floating pickers) aren't flush to the edge.
   Padding on the inner boxes (not image-panel) keeps the action-bar divider spanning full width. */
.image-panel.no-right > .action-bar { padding-right: var(--cc-space-lg); }
.image-panel.no-right > .cc-filter-panel,
.image-panel.no-right > .panel-scroll { padding-right: var(--cc-space-lg); }

/* The right panel's own chrome (handle / resizer / slot) lives in CollapsiblePanel.vue */

.action-bar {
  display: flex;
  align-items: center;
  gap: var(--cc-space-md);
  padding: var(--cc-bar-pad);
  border-bottom: 1px solid var(--cc-border);
  background: var(--cc-bg);
  flex-shrink: 0;
}

.image-count { display: flex; align-items: center; gap: var(--cc-space-xs); white-space: nowrap; }
/* the set row wraps rather than letting its parts overlap on a narrow page */
.set-row { flex-wrap: wrap; row-gap: var(--cc-space-xs); }

/* the set row's ⋯ menu shows the set ID beside its copy item */
.set-uid { font-family: var(--cc-mono); margin-left: auto; }

/* Result line: the last run here and its outcome, then the page's own actions. It wraps (`.cc-row`): in
   a narrow panel the result line takes its own line and the buttons drop below it, whole. */
.result-row {
  flex-shrink: 0;
  padding: var(--cc-bar-pad); border-bottom: 1px solid var(--cc-border); background: var(--cc-bg);
}
.image-panel.no-right > .result-row { padding-right: var(--cc-space-lg); }
.result-line { display: inline-flex; align-items: center; gap: var(--cc-space-xs); font-size: var(--cc-fs-sm); min-width: 0; }
.result-log { margin-left: var(--cc-space-xs); color: var(--cc-text-dim); }
.result-log:hover { color: var(--cc-text); }
.spacer { flex: 1; }
/* keep the row's own spacing between the buttons inside the unit */
.result-actions { gap: inherit; }

.filter-badge {
  font-size: var(--cc-fs-2xs);
  font-weight: 600;
  text-transform: uppercase;
  letter-spacing: 0.05em;
  padding: var(--cc-space-3xs) var(--cc-space-sm);
  border-radius: var(--cc-radius-pill);
  background: var(--cc-accent-tint);
  color: var(--cc-accent-soft);
}

.no-set-hint { font-style: italic; }

/* ── Attr filter ──────────────────────────────────────────────────────────── */


/* filter/excluded toggles: grouped, pushed to the right edge of the action bar */
.table-tools {
  margin-left: auto;
  display: flex;
  align-items: center;
  gap: var(--cc-space-xs);
  flex-shrink: 0;
}

.filter-toggle {
  display: inline-flex;
  align-items: center;
  gap: var(--cc-space-2xs);
  padding: var(--cc-space-2xs) var(--cc-space-sm);
  border: 1px solid var(--cc-border);
  border-radius: var(--cc-radius-sm);
  background: var(--cc-surface-1);
  cursor: pointer;
  color: var(--cc-text-dim);
  flex-shrink: 0;
}
.filter-toggle:hover { color: var(--cc-text); border-color: var(--cc-border-hover); }
.filter-toggle.active { color: var(--cc-accent-soft); border-color: var(--cc-accent-strong); }
.filter-toggle .pi { font-size: var(--cc-fs-xs); }
.filter-toggle .filter-caret { font-size: var(--cc-fs-3xs); opacity: 0.7; }

.filter-label {
  font-size: var(--cc-fs-xs);
  font-weight: 600;
  text-transform: uppercase;
  letter-spacing: 0.06em;
  color: inherit;
}


/* processed-with filter row (function picker + ever/last mode) — its own dropdown, no divider */
.proc-row .cc-filter-key { min-width: 104px; }

.proc-select {
  padding: var(--cc-space-3xs) var(--cc-space-xs);
  border-radius: var(--cc-radius-sm);
  background: var(--cc-surface-1);
  max-width: 240px;
}
.proc-mode { display: flex; align-items: center; gap: var(--cc-space-sm); }
.proc-mode label { display: inline-flex; align-items: center; gap: var(--cc-space-2xs); cursor: pointer; }
.proc-mode.disabled { opacity: 0.4; }
.proc-mode input { cursor: pointer; }


/* ── Scrollable panel body (image table + below-table) ────────────────────── */

.panel-scroll {
  flex: 1;
  overflow-y: auto;
  display: flex;
  flex-direction: column;
  min-height: 0;
}

.no-set p { margin: 0; }

/* ── Plot canvas maximise ─────────────────────────────────────────────────
   The whole image panel covers the viewport when maximised, so the image table (select, filter)
   comes along. z: 200 sits above AppHeader (100) and the normal floating-panel stack (PANEL_Z_BASE
   = 60 + open count) but BELOW BaseModal (500), TeleportPopover (1000) and the guide bubbles (1500) —
   a modal or popover opened from inside the maximised panel must still paint on top of it. Floating
   panels (Viewer, Lab log, Kiwi, …) lift to PANEL_Z_LIFTED = 210 while this is up, so they float
   over it rather than hide under it — keep 200 between those two numbers.
   The plots section takes the space left under the (capped) Images section via CollapsibleSection's
   `fill` (bound to isMaximised); flex-basis 0 in a definite-height column gives it a definite height,
   so plots that ask for `height: 100%` (TabbedCanvas, SummaryCanvas) fill it. The min-height keeps
   them usable on a short screen with Images open — .panel-scroll scrolls instead. It names `.cs-fill`
   so it outranks the primitive's own `min-height: 0` (same specificity otherwise). */
.image-panel.is-plots-maximised {
  position: fixed;
  inset: 0;
  z-index: 200;
  background: var(--cc-bg);
}
.is-plots-maximised .plots-section.cs-fill {
  min-height: 50vh;
}
</style>
