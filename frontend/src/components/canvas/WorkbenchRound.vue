<!--
  One round of the Workbench's Rounds view (WorkbenchRounds.vue): the units one add call put on the
  Workbench, under a fold line of its time and titles. A folded round mounts nothing, so its figures load
  when it opens. Each still can be picked for Compare; any unit can be pinned to the canvas. A figure its
  parked or resolved thread could not keep says why.
-->
<script setup lang="ts">
import CollapsibleSection from '../CollapsibleSection.vue'
import ScratchFileView from '../plots/ScratchFileView.vue'
import { unitTitle, isStill, roundTime, type Round } from '../../utils/workbenchRounds'
import type { WorkbenchUnit } from '../../utils/workbenchUnits'

defineProps<{ round: Round; open: boolean; projectUid: string; picked: readonly string[]; pinned: ReadonlySet<string> }>()
const emit = defineEmits<{ 'update:open': [boolean]; hide: []; pick: [string]; pin: [WorkbenchUnit] }>()

const label = (r: Round) => `${roundTime(r.key)} · ${r.units.length} ${r.units.length === 1 ? 'figure' : 'figures'}`
const summary = (r: Round) => r.units.map(unitTitle).join(' · ')
</script>

<template>
  <CollapsibleSection class="wbr-round" :label="label(round)" :tip="summary(round)" :open="open" @update:open="o => emit('update:open', o)">
    <template #after-label>
      <span v-if="!open" class="wbr-sum cc-muted cc-fs-xs">{{ summary(round) }}</span>
    </template>
    <template #actions>
      <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro" v-tooltip.top="'Hide this round'"
              @click="emit('hide')"><i class="pi pi-eye-slash" /></button>
    </template>
    <div v-if="open" class="wbr-grid">
      <div v-for="u in round.units" :key="u.id" class="wbr-card cc-card">
        <div class="wbr-head cc-row cc-row-tight">
          <input v-if="isStill(u)" type="checkbox" :checked="picked.includes(u.id)"
                 v-tooltip.top="'Select to compare'" @change="emit('pick', u.id)" />
          <span class="wbr-title cc-fs-sm" v-tooltip.top="unitTitle(u)">{{ unitTitle(u) }}</span>
          <span v-if="u.kept?.reason" class="cc-label-chip cc-label-chip-amber" v-tooltip.top="'Not kept: ' + u.kept.reason">Not kept</span>
          <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro" :class="{ 'cc-btn-on cc-btn-on-tint': pinned.has(u.id) }"
                  v-tooltip.top="pinned.has(u.id) ? 'On the canvas' : 'Pin to the canvas'"
                  @click="emit('pin', u)"><i class="pi pi-thumbtack" /></button>
        </div>
        <div class="wbr-body">
          <ScratchFileView v-if="u.ref === 'scratch'" :project-uid="projectUid"
                           :state="{ ...(u.state ?? {}), unitId: u.id } as { file?: string; sha256?: string; unitId: string }" />
          <div v-else class="cc-empty">Pin to open it on the canvas</div>
        </div>
      </div>
    </div>
  </CollapsibleSection>
</template>

<style scoped>
.wbr-sum { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; min-width: 0; }
.wbr-grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(340px, 1fr)); gap: 8px; padding: 6px 0; }
.wbr-card { display: flex; flex-direction: column; height: 340px; min-width: 0; overflow: hidden; }
.wbr-head { padding: 3px 6px; }
.wbr-title { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.wbr-body { flex: 1; min-height: 0; display: flex; flex-direction: column; }
</style>
