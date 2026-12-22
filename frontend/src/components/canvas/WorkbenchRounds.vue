<!--
  The Workbench's Rounds view (docs/todo/WORKBENCH_ROUNDS_PLAN.md → P1, P2): the agent's units in the
  order it added them, one round per add call, newest first (utils/workbenchRounds.ts). A round whose add
  named a Blackboard entry and section sits in that entry's thread, under the section it answers: the
  question, verdict and outcome are the entry's own text and marks, read here and marked here through the
  Blackboard's routes (a Claude mark shows as a proposal, SectionVerdict). Open threads come first, then
  parked, then resolved, which fold to their conclusion; the rest are Loose. Pin puts a unit on the
  canvas; Compare shows the picked stills with one zoom. Opening, folding and hiding are layout, kept in
  the canvas's `shared` bag through `patch`; nothing here removes a unit.
-->
<script setup lang="ts">
import { computed, ref, watch } from 'vue'
import CollapsibleSection from '../CollapsibleSection.vue'
import BaseModal from '../BaseModal.vue'
import ChipSelect from '../ChipSelect.vue'
import ZoomableImage from '../ZoomableImage.vue'
import WorkbenchRound from './WorkbenchRound.vue'
import SectionVerdictControl from '../blackboard/SectionVerdict.vue'
import { scratchFileUrl } from '../../utils/keptAnalysis'
import { fetchCaptureFrame } from '../../utils/kiwiCaptures'
import { toggleSelected } from '../../utils/selection'
import { NORM_FIT, type NormView } from '../../utils/imagePanZoom'
import { renderBlackboardMarkdown } from '../../utils/blackboardMd'
import { listBlackboardEntries, getBlackboardEntry, setBlackboardStatus, setSectionOutcome,
  type BlackboardStatus, type SectionVerdict, type SectionCause } from '../../utils/blackboardApi'
import { useBlackboardStore } from '../../stores/blackboard'
import { roundsOf, shownRounds, roundOpen, setRoundOpen, unitTitle, threadsOf, threadOpen, setThreadOpen, threadConclusion,
  HIDDEN_KEY, type Round, type Thread, type ThreadEntry } from '../../utils/workbenchRounds'
import type { WorkbenchUnit } from '../../utils/workbenchUnits'

const props = defineProps<{ units: WorkbenchUnit[]; projectUid: string; shared: Record<string, unknown>
                            pinned: ReadonlySet<string> }>()
const emit = defineEmits<{ patch: [Record<string, unknown>]; pin: [WorkbenchUnit] }>()

// ── the entries the units name, re-read when the Blackboard changes ──
const entries = ref<Map<string, ThreadEntry>>(new Map())
async function loadEntries() {
  const uid = props.projectUid
  const ids = [...new Set(props.units.flatMap(u => (u.entry ? [u.entry] : [])))]
  if (!uid || !ids.length) { entries.value = new Map(); return }
  const live = new Set((await listBlackboardEntries(uid)).map(e => e.entryId))
  const got = await Promise.all(ids.filter(id => live.has(id)).map(id => getBlackboardEntry(uid, id)))
  if (uid !== props.projectUid) return                       // the project changed while reading
  entries.value = new Map(got.flatMap(e => (e ? [[e.entryId, {
    entryId: e.entryId, title: e.title, status: e.status, updatedAt: e.updatedAt, content: e.content,
    sectionOutcomes: e.sectionOutcomes, agentRun: !!e.agentRun }] as [string, ThreadEntry]] : [])))
}
watch([() => props.units, () => props.projectUid], () => { void loadEntries() }, { immediate: true })
const bb = useBlackboardStore()
watch(() => bb.tick, () => { if (bb.lastProjectUid === props.projectUid) void loadEntries() })

// ── threads, loose rounds, folding ──
const hidden = computed(() => new Set(Array.isArray(props.shared[HIDDEN_KEY]) ? (props.shared[HIDDEN_KEY] as string[]) : []))
const all = computed(() => roundsOf(props.units))
const grouped = computed(() => threadsOf(props.units, entries.value))
const shown = (rs: readonly Round[]) => shownRounds(rs, props.shared)
const hiddenCount = computed(() => all.value.length - shownRounds(all.value, props.shared).length)
// open by position among ALL rounds, so hiding one does not open an older one
const isOpen = (r: Round) => roundOpen(all.value.findIndex(x => x.key === r.key), r.key, props.shared)
const hide = (r: Round) => emit('patch', { [HIDDEN_KEY]: [...hidden.value, r.key] })
const showHidden = () => emit('patch', { [HIDDEN_KEY]: [] })
const newestFirst = (th: Thread) => [...th.sections].reverse()

// ── marks, through the Blackboard's own routes ──
const titleById = computed(() => new Map([...entries.value.values()].map(e => [e.entryId, e.title])))
const md = (s: string) => renderBlackboardMarkdown(s, titleById.value)
const headOf = (s: string) => { const nl = s.indexOf('\n'); return nl < 0 ? s : s.slice(0, nl) }
const bodyOf = (s: string) => { const nl = s.indexOf('\n'); return nl < 0 ? '' : s.slice(nl + 1) }
const STATUS_OPTIONS = [{ value: 'open', label: 'Open' }, { value: 'parked', label: 'Parked' }, { value: 'resolved', label: 'Resolved' }]
const saving = ref(false)
async function setStatus(th: Thread, s: BlackboardStatus) {
  if (saving.value || s === th.entry.status) return
  saving.value = true
  try { if (await setBlackboardStatus(props.projectUid, th.entry.entryId, s)) await loadEntries() } finally { saving.value = false }
}
async function mark(th: Thread, sectionId: string, v: SectionVerdict | '', note: string, cause?: SectionCause) {
  if (saving.value) return
  saving.value = true
  try { if (await setSectionOutcome(props.projectUid, th.entry.entryId, sectionId, v, note, cause)) await loadEntries() } finally { saving.value = false }
}

// ── Compare: transient, writes no layout ──
const picked = ref<string[]>([])
const togglePick = (id: string) => { picked.value = toggleSelected(picked.value, id) }
const comparing = ref(false)
const compareView = ref<NormView>(NORM_FIT)
const compareUnits = computed(() => picked.value.map(id => props.units.find(u => u.id === id))
  .filter((u): u is WorkbenchUnit => !!u))
// a kept figure compares as its capture, which outlives the scratch file (Decision 9)
const keptFrames = ref<Record<string, string>>({})
async function openCompare() {
  compareView.value = NORM_FIT
  const ids = compareUnits.value.flatMap(u => (u.kept?.captureId && !keptFrames.value[u.kept.captureId] ? [u.kept.captureId] : []))
  const got = await Promise.all(ids.map(id => fetchCaptureFrame(props.projectUid, id)))
  keptFrames.value = { ...keptFrames.value, ...Object.fromEntries(ids.map((id, i) => [id, got[i]!])) }
  comparing.value = true
}
const stillSrc = (u: WorkbenchUnit) => (u.kept?.captureId && keptFrames.value[u.kept.captureId]) ||
  scratchFileUrl(props.projectUid, String(u.state?.file ?? ''), typeof u.state?.sha256 === 'string' ? u.state.sha256 : undefined)
</script>

<template>
  <div class="wbr">
    <div v-if="picked.length || hiddenCount" class="wbr-bar cc-row cc-row-tight">
      <button v-if="picked.length" class="cc-btn cc-btn-sm" :disabled="picked.length < 2" @click="openCompare">
        <i class="pi pi-clone" /> Compare {{ picked.length }}
      </button>
      <button v-if="picked.length" class="cc-btn cc-btn-sm cc-btn-bare" @click="picked = []">Clear</button>
      <button v-if="hiddenCount" class="cc-btn cc-btn-sm cc-btn-bare" @click="showHidden">
        Show {{ hiddenCount }} hidden
      </button>
    </div>
    <div v-if="!all.length" class="cc-empty">No figures from the agent yet</div>

    <!-- threads: one Blackboard entry each, its rounds under the sections they answer -->
    <CollapsibleSection v-for="th in grouped.threads" :key="th.entry.entryId" class="wbr-thread"
                        :label="th.entry.title || th.entry.entryId" tip="A Blackboard entry and its rounds"
                        :open="threadOpen(th, shared)"
                        @update:open="o => emit('patch', setThreadOpen(shared, th.entry.entryId, o))">
      <template #after-label>
        <span class="cc-label-chip" :class="{ 'cc-label-chip-blue': th.entry.status === 'open',
              'cc-label-chip-amber': th.entry.status === 'parked', 'cc-label-chip-green': th.entry.status === 'resolved' }">
          {{ th.entry.status }}</span>
        <span v-if="!threadOpen(th, shared)" class="wbr-sum cc-muted cc-fs-xs">{{ threadConclusion(th) }}</span>
      </template>
      <template #actions>
        <ChipSelect variant="segmented" :options="STATUS_OPTIONS" :model-value="th.entry.status" :disabled="saving"
                    aria-label="Entry status" v-tooltip.top="'Open, parked or resolved: the Blackboard entry status'"
                    @update:model-value="s => setStatus(th, s as BlackboardStatus)" />
      </template>
      <template v-if="threadOpen(th, shared)">
        <div v-if="th.intro" class="wbr-md" v-html="md(th.intro)" />
        <div v-for="sec in newestFirst(th)" :key="sec.id" class="wbr-sec">
          <div class="wbr-md" v-html="md(headOf(sec.md))" />
          <SectionVerdictControl :outcome="th.entry.sectionOutcomes?.[sec.id]" :busy="saving"
                                 :needs-cause="!!th.entry.agentRun" @save="(v, n, c) => mark(th, sec.id, v, n, c)" />
          <div class="wbr-md" v-html="md(bodyOf(sec.md))" />
          <WorkbenchRound v-for="r in shown(sec.rounds)" :key="r.key" :round="r" :open="isOpen(r)"
                          :project-uid="projectUid" :picked="picked" :pinned="pinned"
                          @update:open="o => emit('patch', setRoundOpen(shared, r.key, o))"
                          @hide="hide(r)" @pick="togglePick" @pin="u => emit('pin', u)" />
          <div v-if="!sec.rounds.length" class="cc-muted cc-fs-xs">No figures reached the Workbench</div>
        </div>
        <WorkbenchRound v-for="r in shown(th.stray)" :key="r.key" :round="r" :open="isOpen(r)"
                        :project-uid="projectUid" :picked="picked" :pinned="pinned"
                        @update:open="o => emit('patch', setRoundOpen(shared, r.key, o))"
                        @hide="hide(r)" @pick="togglePick" @pin="u => emit('pin', u)" />
      </template>
    </CollapsibleSection>

    <!-- loose: rounds that named no entry -->
    <div v-if="grouped.threads.length && shown(grouped.loose).length" class="wbr-loose cc-eyebrow cc-fs-2xs">Loose</div>
    <WorkbenchRound v-for="r in shown(grouped.loose)" :key="r.key" :round="r" :open="isOpen(r)"
                    :project-uid="projectUid" :picked="picked" :pinned="pinned"
                    @update:open="o => emit('patch', setRoundOpen(shared, r.key, o))"
                    @hide="hide(r)" @pick="togglePick" @pin="u => emit('pin', u)" />

    <BaseModal v-if="comparing" title="Compare" width="min(1400px, 94vw)" height="80vh" @close="comparing = false">
      <div class="wbr-compare" :style="{ gridTemplateColumns: `repeat(${Math.min(compareUnits.length, 3)}, 1fr)` }">
        <div v-for="u in compareUnits" :key="u.id" class="wbr-cmp-cell">
          <div class="wbr-title cc-fs-sm">{{ unitTitle(u) }}</div>
          <ZoomableImage :src="stillSrc(u)" :alt="unitTitle(u)" v-model:shared="compareView" />
        </div>
      </div>
    </BaseModal>
  </div>
</template>

<style scoped>
.wbr { display: flex; flex-direction: column; min-height: 0; overflow: auto; padding: 6px; height: 100%; }
.wbr-bar { padding: 2px 0 6px; }
.wbr-sum { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; min-width: 0; }
.wbr-sec { padding: 6px 0 6px 10px; border-left: 2px solid var(--cc-border); margin: 6px 0; }
.wbr-md :deep(p), .wbr-md :deep(ul) { margin: 2px 0; }
.wbr-md :deep(h3) { margin: 0; font-size: var(--cc-fs-sm, 0.85rem); }
.wbr-loose { padding: 10px 0 2px; }
.wbr-title { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.wbr-compare { display: grid; gap: 8px; height: 100%; min-height: 0; }
.wbr-cmp-cell { display: flex; flex-direction: column; min-height: 0; }
</style>
