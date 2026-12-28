<script setup lang="ts">
// Find leads (docs/todo/FIND_LEADS_PLAN.md): the button beside the Checks cluster and its popover. Claude looks through
// the set for differences nobody has asked about; the result is a Blackboard entry (blackboard/LeadsEntry.vue).
// Not a check: no pass or fail state. Hidden while AI is off. States and wording: utils/leads.ts; data: stores/leads.ts.
import { computed, ref, useTemplateRef, watch } from 'vue'
import { useRouter } from 'vue-router'
import TeleportPopover from './TeleportPopover.vue'
import InlineNote from './InlineNote.vue'
import { useLeadsStore } from '../stores/leads'
import { useKiwiStore } from '../stores/kiwi'
import { useObserverStore } from '../stores/observer'
import { useProjectMetaStore } from '../stores/projectMeta'
import { useSettingsStore } from '../stores/settings'
import { useNowTick } from '../composables/useNowTick'
import { designSaves } from '../utils/experimentDesignApi'
import { errorMessage } from '../utils/api'
import { formatAgo } from '../utils/formatAgo'
import { formatTaskDuration } from '../utils/taskElapsed'
import { leadsCountText, leadsFix, leadsGroupText, leadsLastProblem, leadsSteps, leadsView } from '../utils/leads'

const props = defineProps<{ setUid: string }>()
const emit = defineEmits<{ openDesign: [] }>()

const leads = useLeadsStore()
const kiwi = useKiwiStore()
const observer = useObserverStore()
const settings = useSettingsStore()
const pm = useProjectMetaStore()
const router = useRouter()
const now = useNowTick()

const btn = useTemplateRef<HTMLElement>('btn')
const open = ref(false)
const warningsOpen = ref(false)
const working = ref(false)      // a start or stop on its way
const problem = ref('')
const unread = ref(false)       // the status could not be read

const st = computed(() => leads.statuses[props.setUid] ?? null)
const view = computed(() => st.value ? leadsView(st.value, props.setUid) : null)
const fix = computed(() => leadsFix(st.value?.reason ?? null))
const last = computed(() => st.value ? leadsLastProblem(st.value) : null)
const elapsed = computed(() => st.value?.running ? formatTaskDuration(now.value - leads.startedMs) : '')

async function load() {
  if (observer.ai.enabled && props.setUid) unread.value = await leads.load(props.setUid) === null
}
// once per set for the button's own state; again whenever the popover opens or something it depends on changes
watch([() => props.setUid, () => pm.current?.uid, () => observer.ai.enabled], () => {
  problem.value = ''
  if (!st.value) void load()
}, { immediate: true })
watch(open, o => { leads.openSet = o ? props.setUid : ''; if (o) { problem.value = ''; warningsOpen.value = false; void load() } })
watch([designSaves, () => kiwi.busy], () => { if (open.value) void load() })

async function act(f: () => Promise<void>) {
  working.value = true; problem.value = ''
  try { await f() } catch (e) { problem.value = errorMessage(e) } finally { working.value = false }
}
const start = () => act(() => leads.start(props.setUid, settings.kiwiModel))
const stop = () => act(() => leads.stop())

function onFix() {
  open.value = false
  if (fix.value?.action === 'design') emit('openDesign')
  else if (fix.value?.action === 'kiwi') settings.kiwiOpen = true
}
function openEntry(entryId: string) {
  open.value = false
  void router.push({ path: '/blackboard', query: { entry: entryId } })
}
</script>

<template>
  <template v-if="observer.ai.enabled">
    <button ref="btn" class="cc-btn cc-btn-ghost leads-btn" type="button" :class="[view === 'running' ? 'cc-btn-dense cc-fs-sm' : 'cc-btn-icon', { 'cc-btn-on': open }]"
            data-guide="set.findLeads" :aria-expanded="open" aria-haspopup="dialog" :aria-label="view === 'running' ? 'Finding leads' : 'Find leads'"
            v-tooltip.bottom="view === 'running' ? 'Finding leads' : 'Find leads: differences you haven’t asked about'" @click="open = !open">
      <template v-if="view === 'running'"><i class="pi pi-spin pi-spinner" /> {{ elapsed }}</template>
      <i v-else class="pi pi-lightbulb" />
    </button>
    <TeleportPopover v-model="open" :anchor="btn" placement="bottom-end">
      <div class="leads-pop cc-fs-sm" role="dialog" aria-label="Find leads">
        <div v-if="!st" class="cc-muted">{{ unread ? 'The status can’t be read: close this and try again' : 'Loading…' }}</div>

        <!-- running, here or on another set of the project -->
        <template v-else-if="(view === 'running' || view === 'elsewhere') && st.running">
          <strong>Finding leads{{ view === 'elsewhere' ? ` in ${st.running.setName}` : '' }}</strong>
          <span v-if="view === 'elsewhere'" class="cc-muted">One run at a time in a project</span>
          <ul class="leads-steps">
            <li v-for="s in leadsSteps(st.running.stage)" :key="s.label" :class="`step-${s.state}`">
              <i class="pi" :class="s.state === 'done' ? 'pi-check' : s.state === 'now' ? 'pi-spin pi-spinner' : 'pi-minus'" />
              {{ s.label }}
            </li>
          </ul>
          <dl class="leads-facts">
            <dt>Compared so far</dt><dd class="cc-readout">{{ st.running.count }}</dd>
            <dt>Time</dt><dd class="cc-readout">{{ elapsed }}</dd>
          </dl>
          <div class="cc-row leads-foot">
            <span class="cc-muted cc-fs-xs">Carry on working; Kiwi is busy until it ends</span>
            <button class="cc-btn cc-btn-ghost cc-btn-dense" type="button" :disabled="working || st.running.stopping" @click="stop"
                    v-tooltip.bottom="'Ends the run; no entry is written'">
              <i class="pi pi-times" /> {{ st.running.stopping ? 'Stopping…' : 'Stop' }}
            </button>
          </div>
        </template>

        <template v-else>
          <strong>Find leads</strong>
          <!-- how the last run ended, and what it left to decide -->
          <InlineNote v-if="last" :severity="last.severity" :short="last.text"
                      :lines="last.detail ? [{ label: 'Reason', text: last.detail }] : undefined" />
          <div v-if="st.lastEntry" class="cc-row leads-last">
            <span>
              {{ leadsCountText(st.lastEntry.leads, st.lastEntry.maybes) }}
              <span class="cc-muted cc-fs-xs">
                <template v-if="st.lastEntry.undecided">· {{ st.lastEntry.undecided }} to decide</template>
                <template v-if="formatAgo(st.lastEntry.at)"> · {{ formatAgo(st.lastEntry.at) }}</template></span>
            </span>
            <button class="cc-btn cc-btn-ghost cc-btn-dense" type="button" @click="openEntry(st.lastEntry.entryId)"
                    v-tooltip.bottom="'Open the entry on the Blackboard'">
              <i class="pi pi-align-left" /> Open
            </button>
          </div>

          <template v-if="view === 'blocked'">
            <InlineNote severity="warn" :short="st.message" />
            <div class="cc-row leads-foot">
              <span v-if="fix && !fix.action" class="cc-muted">{{ fix.label }}</span>
              <button v-else-if="fix" class="cc-btn cc-btn-primary cc-btn-dense" type="button" @click="onFix">{{ fix.label }}</button>
            </div>
          </template>

          <template v-else>
            <dl class="leads-facts">
              <dt>Compares</dt>
              <dd>Populations<template v-if="leadsGroupText(st)"><br />{{ leadsGroupText(st) }}</template></dd>
              <dt v-tooltip.bottom="'What counts as one independent sample, from the design'">n</dt>
              <dd>{{ st.replicate.n }} {{ st.replicate.many }}<span class="cc-muted cc-fs-xs"> · {{ st.replicate.name }}</span></dd>
              <dt v-tooltip.bottom="'The Kiwi model, set in Preferences'">Takes</dt><dd>a few minutes · {{ settings.kiwiModel }}</dd>
            </dl>
            <template v-if="st.warnings.length">
              <button class="cc-section-toggle cc-fs-xs" type="button" :aria-expanded="warningsOpen" @click="warningsOpen = !warningsOpen"
                      v-tooltip.bottom="'They don’t stop a run; Claude reads them too'">
                <i class="pi" :class="warningsOpen ? 'pi-chevron-down' : 'pi-chevron-right'" />
                {{ st.warnings.length }} open warning{{ st.warnings.length === 1 ? '' : 's' }}
              </button>
              <div v-if="warningsOpen" class="leads-warnings cc-fs-xs">
                <InlineNote v-for="w in st.warnings" :key="`${w.source}:${w.code}:${w.text}`" severity="warn" :short="w.text"
                            :detail="w.images.length ? w.images.join('\n') : undefined"
                            :lines="w.action ? [{ label: 'Next', text: w.action }] : undefined" />
              </div>
            </template>
            <div class="cc-row leads-foot">
              <span class="cc-muted cc-fs-xs">Changes nothing in your set</span>
              <button class="cc-btn cc-btn-primary cc-btn-dense" type="button" :disabled="working" @click="start">
                <i v-if="working" class="pi pi-spin pi-spinner" /> {{ st.runs ? 'Look again' : 'Start' }}
              </button>
            </div>
          </template>
        </template>
        <span v-if="problem" class="cc-muted-error cc-fs-xs">{{ problem }}</span>
      </div>
    </TeleportPopover>
  </template>
</template>

<style scoped>
.leads-btn { gap: var(--cc-space-2xs); white-space: nowrap; font-variant-numeric: tabular-nums; }
.leads-pop { display: flex; flex-direction: column; gap: var(--cc-space-sm); width: 21rem; max-width: calc(100vw - 3rem); max-height: 70vh; overflow-y: auto; }
.leads-facts { display: grid; grid-template-columns: max-content 1fr; gap: var(--cc-space-2xs) var(--cc-space-md); margin: 0; align-items: baseline; }
.leads-facts dt { color: var(--cc-text-dim); }
.leads-facts dd { margin: 0; min-width: 0; overflow-wrap: anywhere; }
.leads-steps { list-style: none; margin: 0; padding: 0; display: flex; flex-direction: column; gap: var(--cc-space-2xs); }
.leads-steps li { color: var(--cc-text-dim); }
.leads-steps .step-now { color: var(--cc-text); font-weight: 600; }
.leads-foot { justify-content: space-between; }
.leads-foot > .cc-btn:only-child { margin-left: auto; }
.leads-last { justify-content: space-between; padding: var(--cc-space-xs) var(--cc-space-sm); background: var(--cc-surface-2); border-radius: var(--cc-radius-sm); }
.leads-warnings { display: flex; flex-direction: column; gap: var(--cc-space-xs); max-height: 14rem; overflow-y: auto; }
</style>
