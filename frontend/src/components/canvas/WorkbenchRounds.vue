<!--
  The Workbench's Rounds view (docs/todo/WORKBENCH_ROUNDS_PLAN.md → P1): the agent's units in the order it
  added them, one round per add call, newest first. The newest two rounds are open; older ones fold to one
  line and open on click (utils/workbenchRounds.ts). Pin puts a unit on the Canvas view as a panel; Compare
  shows the ticked stills side by side with one zoom. Opening, folding and hiding are layout, kept in the
  canvas's `shared` bag through `patch`; nothing here removes a unit.
-->
<script setup lang="ts">
import { computed, ref } from 'vue'
import CollapsibleSection from '../CollapsibleSection.vue'
import BaseModal from '../BaseModal.vue'
import ZoomableImage from '../ZoomableImage.vue'
import ScratchFileView from '../plots/ScratchFileView.vue'
import { scratchFileUrl } from '../../utils/keptAnalysis'
import { toggleSelected } from '../../utils/selection'
import { NORM_FIT, type NormView } from '../../utils/imagePanZoom'
import { roundsOf, shownRounds, roundOpen, setRoundOpen, unitTitle, isStill, roundTime, HIDDEN_KEY,
  type Round } from '../../utils/workbenchRounds'
import type { WorkbenchUnit } from '../../utils/workbenchUnits'

const props = defineProps<{ units: WorkbenchUnit[]; projectUid: string; shared: Record<string, unknown>
                            pinned: ReadonlySet<string> }>()
const emit = defineEmits<{ patch: [Record<string, unknown>]; pin: [WorkbenchUnit] }>()

const all = computed(() => roundsOf(props.units))
const rounds = computed(() => shownRounds(all.value, props.shared))
const hiddenCount = computed(() => all.value.length - rounds.value.length)
// open by position among ALL rounds, so hiding one does not open an older one
const isOpen = (r: Round) => roundOpen(all.value.indexOf(r), r.key, props.shared)

const label = (r: Round) => {
  const n = r.units.length
  return `${roundTime(r.key)} · ${n} ${n === 1 ? 'figure' : 'figures'}`
}
const summary = (r: Round) => r.units.map(unitTitle).join(' · ')
const hide = (r: Round) => {
  const h = Array.isArray(props.shared[HIDDEN_KEY]) ? props.shared[HIDDEN_KEY] as string[] : []
  emit('patch', { [HIDDEN_KEY]: [...h, r.key] })
}
const showHidden = () => emit('patch', { [HIDDEN_KEY]: [] })

// Compare: transient, writes no layout
const picked = ref<string[]>([])
const togglePick = (id: string) => { picked.value = toggleSelected(picked.value, id) }
const comparing = ref(false)
const compareView = ref<NormView>(NORM_FIT)
const compareUnits = computed(() => picked.value.map(id => props.units.find(u => u.id === id))
  .filter((u): u is WorkbenchUnit => !!u))
function openCompare() { compareView.value = NORM_FIT; comparing.value = true }
const stillSrc = (u: WorkbenchUnit) =>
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
    <div v-if="!rounds.length" class="cc-empty">No figures from the agent yet</div>
    <CollapsibleSection v-for="r in rounds" :key="r.key" :label="label(r)" :tip="summary(r)"
                        :open="isOpen(r)"
                        @update:open="o => emit('patch', setRoundOpen(shared, r.key, o))">
      <template #after-label>
        <span v-if="!isOpen(r)" class="wbr-sum cc-muted cc-fs-xs">{{ summary(r) }}</span>
      </template>
      <template #actions>
        <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro" v-tooltip.top="'Hide this round'"
                @click="hide(r)"><i class="pi pi-eye-slash" /></button>
      </template>
      <!-- a folded round mounts nothing: its figures load when it opens -->
      <div v-if="isOpen(r)" class="wbr-grid">
        <div v-for="u in r.units" :key="u.id" class="wbr-card cc-card">
          <div class="wbr-head cc-row cc-row-tight">
            <input v-if="isStill(u)" type="checkbox" :checked="picked.includes(u.id)"
                   v-tooltip.top="'Select to compare'" @change="togglePick(u.id)" />
            <span class="wbr-title cc-fs-sm" v-tooltip.top="unitTitle(u)">{{ unitTitle(u) }}</span>
            <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro" :class="{ 'cc-btn-on cc-btn-on-tint': pinned.has(u.id) }"
                    v-tooltip.top="pinned.has(u.id) ? 'On the canvas' : 'Pin to the canvas'"
                    @click="emit('pin', u)"><i class="pi pi-thumbtack" /></button>
          </div>
          <div class="wbr-body">
            <ScratchFileView v-if="u.ref === 'scratch'" :project-uid="projectUid"
                             :state="(u.state ?? {}) as { file?: string; sha256?: string }" />
            <div v-else class="cc-empty">Pin to open it on the canvas</div>
          </div>
        </div>
      </div>
    </CollapsibleSection>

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
.wbr-grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(340px, 1fr)); gap: 8px; padding: 6px 0; }
.wbr-card { display: flex; flex-direction: column; height: 340px; min-width: 0; overflow: hidden; }
.wbr-head { padding: 3px 6px; }
.wbr-title { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.wbr-body { flex: 1; min-height: 0; display: flex; flex-direction: column; }
.wbr-compare { display: grid; gap: 8px; height: 100%; min-height: 0; }
.wbr-cmp-cell { display: flex; flex-direction: column; min-height: 0; }
</style>
