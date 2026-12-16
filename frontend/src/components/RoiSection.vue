<!--
  The viewer's ROI list (docs/todo/ROI_TRIAGE_PLAN.md §7) — the body of the viewer window's "ROIs"
  side-rail section. Lists the ROIs a "Find ROIs" run wrote for this image, steps through them with
  prev/next (reviewPager), and moves the viewer to each one: seek t/z + fit the box
  (buildFocusViewState) + outline its objects (pick highlight). Accept / reject / flag / label / note
  go through POST /api/rois/review — the same surface Claude writes through, attributed server-side.
-->
<script setup lang="ts">
import { computed, onBeforeUnmount, onMounted, ref, watch } from 'vue'
import { awaitIdle } from '../utils/awaitIdle'
import SelectionTable, { type SelectionColumn } from './SelectionTable.vue'
import ChipSelect, { type ChipOption } from './ChipSelect.vue'
import { useViewerStore } from '../stores/viewer'
import { useSettingsStore } from '../stores/settings'
import { useWsStore } from '../stores/ws'
import { useToast } from '../composables/useToast'
import { useFieldDraft } from '../composables/useFieldDraft'
import { buildFocusViewState } from '../utils/viewer/focusOnCell'
import { nextIndex, prevIndex, clampIndex, pageSummary } from '../utils/reviewPager'
import {
  fetchRois, postRoiReview, filterRois, roiFocusTarget, roiKeyAction, nextRoiId, claudeLabelText, disagrees, roiRowTip, roiSetByClaude,
  ROI_STATUSES, type RoiChange, type RoiList, type RoiRow, type RoiSpot, type RoiStatus,
} from '../utils/rois'

const props = defineProps<{ projectUid: string, imageUid: string }>()
// the ROI under review, for the viewer's spotlight; null when none is (or the section closes)
const emit = defineEmits<{ focus: [spot: RoiSpot | null] }>()

const viewer = useViewerStore()
const settings = useSettingsStore()
const ws = useWsStore()
const toast = useToast()

const list = ref<RoiList | null>(null)
const loading = ref(false)
const activeId = ref('')

// the latest load wins: a set picked (or asked for by `gotoId`) while the mount's load is in flight
let loadSeq = 0
async function load() {
  if (!props.projectUid || !props.imageUid) return
  const seq = ++loadSeq
  loading.value = true
  const l = await fetchRois(props.projectUid, props.imageUid, settings.viewerRoiSuffix)
  if (seq !== loadSeq) return
  list.value = l
  loading.value = false
}

// the ticked ROIs — what Record → ROIs in the control panel takes (settings syncs them across windows)
const checked = computed<string[]>({
  get: () => settings.getRoiChecked(props.imageUid, list.value?.suffix ?? settings.viewerRoiSuffix),
  set: ids => settings.setRoiChecked(props.imageUid, list.value?.suffix ?? settings.viewerRoiSuffix, ids) })

const rows = computed(() =>
  filterRois(list.value?.rois ?? [], settings.viewerRoiStatus as RoiStatus | 'all'))
const index = computed(() => clampIndex(rows.value.findIndex(r => r.id === activeId.value), rows.value.length))
const active = computed<RoiRow | null>(() => {
  const i = rows.value.findIndex(r => r.id === activeId.value)
  return i >= 0 ? rows.value[i] : null
})

function goto(r: RoiRow) {
  activeId.value = r.id
  const next = buildFocusViewState(viewer.viewState, roiFocusTarget(r))
  if (next) viewer.setPendingViewState({ viewState: next, imageUid: props.imageUid })
  const vn = list.value?.valueName
  if (vn) {
    viewer.setPickHighlight({ imageUid: props.imageUid, valueName: vn, labels: r.objectLabels,
                              focusId: 0, label: `ROI ${r.rank}`, origin: 'user' })
  }
}
watch(active, r => emit('focus', r ? { rank: r.rank, box: r.box, t0: r.t0, t1: r.t1 } : null))
onBeforeUnmount(() => emit('focus', null))

function step(dir: 1 | -1) {
  const n = rows.value.length
  if (!n) return
  const cur = active.value ? index.value : (dir === 1 ? -1 : 0)
  const i = dir === 1 ? nextIndex(cur, n) : prevIndex(cur, n)
  if (i >= 0) goto(rows.value[i])
}

async function review(r: RoiRow, change: RoiChange) {
  const err = await postRoiReview(props.projectUid, props.imageUid, list.value?.suffix ?? '', r.id, change)
  if (err) toast.add({ severity: 'error', summary: 'ROI not updated', detail: err, life: 5000 })
  await load()
}
async function setStatus(r: RoiRow, s: 'accepted' | 'rejected' | 'flagged' | 'pending') {
  const to = r.status === s ? 'pending' : s
  // picked BEFORE the review: a status filter can drop the reviewed row from the reloaded list
  const next = settings.viewerRoiAutoNext && to !== 'pending' ? nextRoiId(rows.value, r.id) : null
  await review(r, { status: to })
  const n = next ? rows.value.find(x => x.id === next) : null
  if (n) goto(n)
}

const COLUMNS: SelectionColumn[] = [
  { key: 'rank', label: '#', sortable: true, width: 34 },
  { key: 'site', label: 'Site', sortable: true, width: 40 },
  { key: 'nObjects', label: 'Objects', sortable: true, width: 56 },
  { key: 'frames', label: 't', sortKey: 't0', sortable: true, width: 56 },
  { key: 'status', label: 'Status', sortable: true, width: 70 },
  { key: 'label', label: 'Label', sortable: true, width: 80, ellipsis: true },
  { key: 'claude', label: 'Claude', ellipsis: true },
]
// The Claude column only when some ROI carries a Claude label: stored labels stay visible with AI
// off, but an empty column is noise.
const columns = computed(() => rows.value.some(r => r.review?.claudeLabel) ? COLUMNS : COLUMNS.filter(c => c.key !== 'claude'))
const tableRows = computed(() => rows.value.map(r => ({
  id: r.id, rank: r.rank, site: r.site ?? r.rank, t0: r.t0, status: r.status,
  nObjects: r.nObjects, frames: `${r.t0}–${r.t1}`, label: r.review?.userLabel ?? '',
  claude: claudeLabelText(r.review) + (disagrees(r.review) ? ' ≠' : ''),
})))
const rowTooltip = (row: Record<string, unknown>) => roiRowTip(rows.value.find(x => x.id === row.id))

const STATUS_LABEL: Record<RoiStatus, string> = {
  'pending': 'pending', 'claude-labelled': 'Claude', 'accepted': 'accepted', 'rejected': 'rejected', 'flagged': 'flagged',
}
const statusOptions = computed<ChipOption[]>(() => [
  { value: 'all', label: 'all', tip: 'Every ROI', badge: list.value?.rois.length ?? 0 },
  ...ROI_STATUSES.map(s => ({ value: s, label: STATUS_LABEL[s], tip: `ROIs that are ${s}`,
                               badge: (list.value?.rois ?? []).filter(r => r.status === s).length })),
])
const labelOptions = computed<ChipOption[]>(() =>
  (list.value?.labels ?? []).map((l, i) => ({ value: l, label: l, tip: i < 9 ? `Label as ${l} (${i + 1})` : `Label as ${l}` })))
const setLabel = (r: RoiRow, l: string) => review(r, { userLabel: r.review?.userLabel === l ? '' : l })
// the committed note is the source; a list reload while typing leaves the draft alone (useFieldDraft)
const noteDraft = useFieldDraft(() => active.value?.review?.note ?? '')
function commitNote() {
  const r = active.value
  if (r && noteDraft.value !== (r.review?.note ?? '')) review(r, { note: noteDraft.value })
}

function onChanged(data: Record<string, unknown>) {
  if (String(data.imageUid ?? '') === props.imageUid) load()
}
onMounted(() => { load(); ws.on('rois:changed', onChanged) })
onBeforeUnmount(() => ws.off('rois:changed', onChanged))
watch(() => settings.viewerRoiSuffix, load)

/** The viewer's keys while this section is open (`roiKeyAction`): true when the key was a review. */
function onKey(e: KeyboardEvent): boolean {
  const r = active.value
  const act = r ? roiKeyAction(e, list.value?.labels.length ?? 0) : null
  if (!r || !act) return false
  if (act.kind === 'status') setStatus(r, act.status)
  else if (act.kind === 'undo') review(r, { undo: true })
  else setLabel(r, list.value!.labels[act.index])
  return true
}
/** MCP `seek_roi`: show set `suffix` and select ROI `id` as a click on its row does — the status filter
 *  goes to all when it hides that ROI. An error names a set or ROI the image does not have. */
async function gotoId(suffix: string, id: string): Promise<{ roi?: Record<string, unknown>; error?: string }> {
  const was = settings.viewerRoiSuffix
  if (was !== suffix) settings.viewerRoiSuffix = suffix
  await load()
  await awaitIdle(() => loading.value, { timeoutMs: 10000, settleMs: 0 })   // a later load (the suffix watch) wins
  const l = list.value
  if (!l || l.suffix !== suffix) {
    if (was !== suffix) settings.viewerRoiSuffix = was
    return { error: `no ROI set "${suffix}" on this image` + (l?.suffixes.length ? ` (there are ${l.suffixes.join(', ')})` : '') }
  }
  const r = l.rois.find(x => x.id === id)
  if (!r) return { error: `no ROI ${id} in set "${suffix}"` }
  if (!rows.value.some(x => x.id === id)) settings.viewerRoiStatus = 'all'
  goto(r)
  return { roi: { id: r.id, rank: r.rank, t0: r.t0, t1: r.t1, box: r.box } }
}
// the viewer's Up / Down step through the list, and its review keys land here, while this section is open
defineExpose({ step, onKey, gotoId })
</script>

<template>
  <div class="roi-sec">
    <template v-if="list && list.rois.length">
      <!-- fixed above the list, which scrolls on its own, so the review controls never leave the screen -->
      <div class="roi-head">
      <div class="cc-row cc-row-tight">
        <select v-if="list.suffixes.length > 1" v-model="settings.viewerRoiSuffix" class="cc-input-2xs"
                v-tooltip.bottom="'Which ROI set'">
          <option v-for="s in list.suffixes" :key="s" :value="s">{{ s }}</option>
        </select>
        <!-- on/off icon toggles in the viewer's View-row style: ghost, tinted when on -->
        <button :class="['cc-btn cc-btn-ghost cc-btn-icon', { 'cc-btn-on cc-btn-on-tint': settings.viewerRoiSpotlight }]"
                :aria-pressed="settings.viewerRoiSpotlight" aria-label="Spotlight"
                v-tooltip.bottom="'Spotlight — dim everything outside the ROI'"
                @click="settings.viewerRoiSpotlight = !settings.viewerRoiSpotlight"><i class="pi pi-dot-circle" /></button>
        <button :class="['cc-btn cc-btn-ghost cc-btn-icon', { 'cc-btn-on cc-btn-on-tint': settings.viewerRoiAutoNext }]"
                :aria-pressed="settings.viewerRoiAutoNext" aria-label="Auto-next"
                v-tooltip.bottom="'Next ROI after accept, reject or flag'"
                @click="settings.viewerRoiAutoNext = !settings.viewerRoiAutoNext"><i class="pi pi-step-forward" /></button>
        <span v-if="roiSetByClaude(list)" class="cc-muted cc-fs-2xs"
              v-tooltip.bottom="list.note || 'Claude added this set — review it like any other'">✦ Claude</span>
        <span class="roi-grow" />
        <button class="cc-btn cc-btn-ghost cc-btn-icon" v-tooltip.bottom="'Previous ROI (↑)'"
                aria-label="Previous ROI" @click="step(-1)"><i class="pi pi-chevron-left" /></button>
        <span class="cc-readout cc-fs-2xs">{{ pageSummary(index, rows.length) }}</span>
        <button class="cc-btn cc-btn-ghost cc-btn-icon" v-tooltip.bottom="'Next ROI (↓)'"
                aria-label="Next ROI" @click="step(1)"><i class="pi pi-chevron-right" /></button>
      </div>

      <div v-if="active" class="roi-detail">
        <div class="cc-row cc-row-tight">
          <span class="cc-eyebrow cc-fs-2xs">ROI {{ active.rank }}</span>
          <span class="cc-muted cc-fs-3xs">{{ active.nObjects }} objects · z {{ active.box.z0 }}–{{ active.box.z1 }}</span>
          <span class="roi-grow" />
          <button class="cc-btn cc-btn-ghost cc-btn-icon" :class="{ 'cc-btn-on cc-btn-on-tint': active.status === 'accepted' }"
                  :aria-pressed="active.status === 'accepted'"
                  v-tooltip.bottom="'Accept (A)'" aria-label="Accept" @click="setStatus(active, 'accepted')"><i class="pi pi-check" /></button>
          <button class="cc-btn cc-btn-ghost cc-btn-icon" :class="{ 'cc-btn-on cc-btn-on-tint': active.status === 'rejected' }"
                  :aria-pressed="active.status === 'rejected'"
                  v-tooltip.bottom="'Reject (R)'" aria-label="Reject" @click="setStatus(active, 'rejected')"><i class="pi pi-times" /></button>
          <button class="cc-btn cc-btn-ghost cc-btn-icon" :class="{ 'cc-btn-on cc-btn-on-tint': active.status === 'flagged' }"
                  :aria-pressed="active.status === 'flagged'"
                  v-tooltip.bottom="'Flag for a second look (F)'" aria-label="Flag" @click="setStatus(active, 'flagged')"><i class="pi pi-flag" /></button>
          <button class="cc-btn cc-btn-ghost cc-btn-icon" v-tooltip.bottom="'Undo the last change (U)'"
                  aria-label="Undo" @click="review(active, { undo: true })"><i class="pi pi-undo" /></button>
        </div>
        <div v-if="active.review?.claudeLabel" class="cc-muted cc-fs-3xs">
          Claude: {{ claudeLabelText(active.review) }} — {{ active.review.claudeLabel.reason }}
        </div>
        <div v-else-if="active.reason" class="cc-muted cc-fs-3xs">✦ {{ active.reason }}</div>
        <!-- one click per label, all in view — re-click the active one to clear it -->
        <ChipSelect :model-value="active.review?.userLabel ?? ''" :options="labelOptions" variant="pill"
                    allow-empty aria-label="Your label for this ROI"
                    @update:model-value="v => review(active!, { userLabel: String(v ?? '') })" />
        <div class="cc-row cc-row-tight">
          <span class="cc-muted cc-fs-2xs cc-lbl-col">Note</span>
          <input v-model="noteDraft" class="cc-input-2xs roi-grow" v-tooltip.bottom="'Saved when you leave the field'"
                 @change="commitNote">
        </div>
      </div>
      <ChipSelect v-model="settings.viewerRoiStatus" :options="statusOptions" variant="pill" />
      </div>
      <div class="roi-list">
        <SelectionTable :columns="columns" :rows="tableRows" id-key="id" :model-value="activeId"
                        selection-mode="multi" pick-by="box" v-model:selected="checked"
                        density="compact" sticky-header follow-selection column-width-key="cc.vw.rois.colw" :row-tooltip="rowTooltip"
                        @update:model-value="(id: string) => { const r = rows.find(x => x.id === id); if (r) goto(r) }">
          <!-- the label as a pill, like a movie's tags -->
          <template #cell-label="{ row }">
            <span v-if="row.label" class="cc-tag cc-fs-2xs">{{ row.label }}</span>
          </template>
        </SelectionTable>
      </div>

    </template>
    <div v-else-if="!loading" class="cc-empty-inline cc-fs-2xs">
      No ROIs yet — run Find ROIs, or ask Claude for a set
    </div>
  </div>
</template>

<style scoped>
.roi-sec { display: flex; flex-direction: column; gap: 0.3rem; min-width: 0; height: 100%; }
.roi-grow { flex: 1; min-width: 0; }
.roi-detail { display: flex; flex-direction: column; gap: 0.25rem; }
.roi-head { flex: none; display: flex; flex-direction: column; gap: 0.3rem; }
/* the section body is sized by the accordion (fill), so the list takes what the head leaves and scrolls */
.roi-list { flex: 1 1 0; min-height: 0; overflow-y: auto; }
</style>
