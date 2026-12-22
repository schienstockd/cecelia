<!--
  One row of the Workbench's Rounds view (WorkbenchRounds.vue, utils/workbenchRounds.ts → RoundRow): a
  loose round, or a thread's section with the rounds that answer it. Folded, it is one line: the time, mini
  thumbnails, the question (the section's heading, else the figures' titles), the figure count and the
  outcome (WORKBENCH_ROUNDS_PLAN Decision 2). Open: the `question` slot, the figures, then the default slot
  (the verdict). A folded row mounts no figure, so its figures load when it opens; the slots stay mounted
  (hidden), so a half-typed verdict survives a fold. Each still can be
  picked for Compare; any unit can be pinned to the canvas. A figure its parked or resolved thread could
  not keep says why.
-->
<script setup lang="ts">
import { computed, inject, ref, watch } from 'vue'
import CollapsibleSection from '../CollapsibleSection.vue'
import ScratchFileView from '../plots/ScratchFileView.vue'
import { scratchFileUrl } from '../../utils/keptAnalysis'
import { unitTitle, isStill, roundTime, type RoundRow } from '../../utils/workbenchRounds'
import type { SectionOutcome } from '../../utils/blackboardApi'
import { fetchCaptureFrame } from '../../utils/kiwiCaptures'
import { KEPT_CAPTURES_KEY, keptCaptureId, type WorkbenchUnit } from '../../utils/workbenchUnits'

// shown: false in a folded thread, where the row stays mounted (a draft verdict survives) but loads nothing
const props = withDefaults(defineProps<{ row: RoundRow; open: boolean; projectUid: string; picked: readonly string[]
                            pinned: ReadonlySet<string>; outcome?: SectionOutcome; shown?: boolean }>(), { shown: true })
const emit = defineEmits<{ 'update:open': [boolean]; hide: []; pick: [string]; pin: [WorkbenchUnit] }>()

const units = computed(() => props.row.rounds.flatMap(r => r.units))
const count = computed(() => units.value.length)
const minis = computed(() => units.value.filter(isStill).slice(0, 4))
// a kept unit (its thread parked or resolved) shows its capture, as ScratchFileView does
const keptMap = inject(KEPT_CAPTURES_KEY, ref(new Map<string, string>()))
const keptId = (u: WorkbenchUnit) => keptCaptureId(keptMap.value, u.id, u.state ?? {})
const keptSrc = ref(new Map<string, string>())
watch([() => (props.shown ? minis.value.map(keptId).filter(Boolean).join() : ''), () => props.projectUid], async ([ids, pu]) => {
  for (const id of ids ? ids.split(',') : []) {
    if (!pu || keptSrc.value.has(id)) continue
    const frame = await fetchCaptureFrame(pu, id)
    keptSrc.value = new Map(keptSrc.value).set(id, frame)
  }
}, { immediate: true })
const miniSrc = (u: WorkbenchUnit) => {
  const id = keptId(u)
  if (id) return keptSrc.value.get(id) || undefined
  return scratchFileUrl(props.projectUid, String(u.state?.file ?? ''),
    typeof u.state?.sha256 === 'string' ? u.state.sha256 : undefined)
}
const when = computed(() => (props.row.when ? roundTime(props.row.when) : 'No figures'))
const TONE: Record<string, string> = { good: 'cc-label-chip-green', bad: 'cc-label-chip-red', unsure: 'cc-label-chip-amber' }
// a Claude mark is a proposal, never the verdict (Decision 4)
const proposal = computed(() => props.outcome?.by?.via === 'claude')
</script>

<template>
  <CollapsibleSection class="wbr-round" :label="when" :tip="row.title" :open="open" max-height="none"
                      @update:open="o => emit('update:open', o)">
    <template #after-label>
      <span v-if="!open" class="wbr-minis">
        <img v-for="u in minis" :key="u.id" class="wbr-mini" :src="miniSrc(u)" alt="" loading="lazy"
             @error="e => ((e.target as HTMLElement).style.visibility = 'hidden')" />
      </span>
      <span v-if="!open" class="wbr-sum cc-fs-xs">{{ row.title }}</span>
      <span class="wbr-count cc-muted cc-fs-2xs">{{ count ? `${count} fig` : '' }}</span>
      <span v-if="outcome" class="cc-label-chip" :class="TONE[outcome.verdict]"
            v-tooltip.top="proposal ? 'Proposed by Claude, not yet marked' : 'Your mark'">
        {{ proposal ? `✦ ${outcome.verdict}` : outcome.verdict }}</span>
    </template>
    <template #actions>
      <button v-if="row.rounds.length" class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro" v-tooltip.top="'Hide this round'"
              @click="emit('hide')"><i class="pi pi-eye-slash" /></button>
    </template>
    <slot name="question" />
    <template v-if="open">
      <template v-for="r in row.rounds" :key="r.key">
        <div v-if="row.rounds.length > 1" class="cc-muted cc-fs-2xs">{{ roundTime(r.key) }}</div>
        <div class="wbr-grid">
          <div v-for="u in r.units" :key="u.id" class="wbr-card cc-card">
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
      </template>
    </template>
    <slot />
  </CollapsibleSection>
</template>

<style scoped>
.wbr-minis { display: inline-flex; gap: 3px; flex: none; width: calc(4 * 34px + 3 * 3px); }
.wbr-mini { width: 34px; height: 22px; object-fit: cover; border-radius: var(--cc-radius-xs); background: var(--cc-paper); }
.wbr-sum { flex: 1; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; min-width: 0; color: var(--cc-text); }
.wbr-count { flex: none; }
.wbr-grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(340px, 1fr)); gap: 8px; padding: 6px 0; }
.wbr-card { display: flex; flex-direction: column; height: 340px; min-width: 0; overflow: hidden; }
.wbr-head { padding: 3px 6px; flex: none; }
.wbr-title { flex: 1; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.wbr-body { flex: 1; min-height: 0; display: flex; flex-direction: column; }
</style>
