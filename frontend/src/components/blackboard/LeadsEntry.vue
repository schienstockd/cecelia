<script setup lang="ts">
// A Find leads entry on the Blackboard (docs/todo/FIND_LEADS_PLAN.md): leads, then maybes ("could be chance"), then what
// did not hold up, what could not be tested and what was compared, folded. The analyst claims or drops each lead and maybe; both can be undone. Numbers are the
// server's, from the run's ledger (utils/leadsApi.ts); wording in utils/leads.ts. The slot is the entry's text, which
// holds the same findings with every check that passed, and any edit made to it since.
import { computed, ref, watch } from 'vue'
import ChipSelect from '../ChipSelect.vue'
import CollapsibleSection from '../CollapsibleSection.vue'
import InlineNote from '../InlineNote.vue'
import ScratchPlotBody from '../plots/ScratchPlotBody.vue'
import { useRouter } from 'vue-router'
import { useLeadsStore } from '../../stores/leads'
import { useProjectStore } from '../../stores/project'
import { pickBoardTab } from '../../utils/boardNav'
import { includedUids } from '../../utils/inclusion'
import { revealPlots } from '../../utils/sectionOpen'
import { useToast } from '../../composables/useToast'
import { errorMessage } from '../../utils/api'
import { profileStorage } from '../../utils/profileStorage'
import { decideLead, openLeadPlot, type LeadDecision, type LeadDropReason, type LeadItem, type LeadsMeta } from '../../utils/leadsApi'
import { DROP_REASONS, dropReasonLabel, leadNumbers, leadPlotSpec, leadsFilterOptions, leadsRunLine, leadsSections, noPlotText, type LeadsFilter } from '../../utils/leads'

const props = defineProps<{ projectUid: string; entryId: string; leads: LeadsMeta }>()
const emit = defineEmits<{ decided: [] }>()
const toast = useToast()
const router = useRouter()
const project = useProjectStore()
const store = useLeadsStore()

const FILTER_KEY = 'cc.blackboard.leadsFilter'
const NOTE_MAX = 500             // the server's cap (leads_decide!)
const stored = profileStorage.getItem(FILTER_KEY)
const filter = ref<LeadsFilter>(stored === 'open' || stored === 'claim' || stored === 'dropped' ? stored : 'all')
watch(filter, v => profileStorage.setItem(FILTER_KEY, v))
const filters = computed(() => leadsFilterOptions(props.leads.leads))
const sections = computed(() => leadsSections(props.leads.leads, filter.value))
const plots = computed(() => new Map(props.leads.leads.map(x => [x.id, leadPlotSpec(x)])))

const busy = ref(false)
const dropping = ref('')         // the lead whose reason is being picked
const reason = ref<LeadDropReason | null>(null)
const note = ref('')
watch(() => props.entryId, () => { dropping.value = '' })

async function decide(x: LeadItem, d: Pick<LeadDecision, 'value' | 'reason' | 'note'>): Promise<boolean> {
  busy.value = true
  try {
    await decideLead(props.projectUid, props.entryId, x.id, d)
    dropping.value = ''
    emit('decided')
    return true
  } catch (e) {
    toast.add({ severity: 'error', life: 6000, summary: 'The decision was not saved: try again', detail: errorMessage(e) })
    return false
  } finally { busy.value = false }
}
// The lead's own plot on its board, over the images of the leads' set, with the claim box open on it (ClaimStrip.vue).
async function openPlot(x: LeadItem) {
  busy.value = true
  try {
    const { board } = await openLeadPlot(props.projectUid, props.entryId, x.id)
    const images = project.sets.find(s => s.uid === props.leads.setUid)?.images ?? []
    project.focusImages('analysis', props.leads.setUid, includedUids(images))
    await router.push('/analysis')
    if (!await pickBoardTab(props.projectUid, board)) throw new Error(`No board “${board}” on the Analysis page`)
    revealPlots()          // below the image table, which folds away
    store.claiming = { entryId: props.entryId, leadId: x.id }
  } catch (e) {
    toast.add({ severity: 'error', life: 6000, summary: 'The plot did not open: try again', detail: errorMessage(e) })
  } finally { busy.value = false }
}
async function claim(x: LeadItem) {
  if (await decide(x, { value: 'claim' }) && x.plot) await openPlot(x)
}
const openClaim = (entryId: string) => router.push({ path: '/blackboard', query: { entry: entryId } })
const undo = (x: LeadItem) => decide(x, { value: 'open' })
function beginDrop(x: LeadItem) { dropping.value = x.id; reason.value = null; note.value = '' }
function drop(x: LeadItem) {
  if (reason.value) void decide(x, { value: 'dropped', reason: reason.value, note: note.value.trim() })
}
const numbers = (x: LeadItem) => leadNumbers(x, props.leads.replicate)
</script>

<template>
  <div class="le">
    <div class="cc-row">
      <ChipSelect v-if="leads.leads.length" variant="pill" aria-label="Show by decision" :options="filters" :model-value="filter"
                  @update:model-value="v => filter = v as LeadsFilter" v-tooltip.top="'Show the findings with this decision'" />
      <span class="cc-muted cc-fs-xs">{{ leadsRunLine(leads) }}</span>
    </div>
    <InlineNote v-if="leads.leads.length && !leads.secondLook.done" severity="warn"
                short="No second look: nobody checked what else could explain these" :detail="leads.secondLook.error || undefined" />

    <div v-if="!leads.leads.length" class="cc-empty"><i class="pi pi-check-circle" /> Nothing held up</div>
    <div v-else-if="!sections.length" class="cc-empty-inline">None here</div>

    <section v-for="s in sections" :key="s.verdict" class="le-kind">
      <h3 class="cc-eyebrow">{{ s.verdict === 'lead' ? 'Leads' : 'Maybes: could be chance' }}</h3>
      <article v-for="x in s.items" :key="x.id" class="le-item" :class="[`le-${x.verdict}`, `le-is-${x.decision.value}`]" :data-lead="x.id">
        <h4 class="le-sentence">{{ x.sentence }}</h4>
        <div class="cc-row le-numbers cc-fs-sm">
          <span v-if="numbers(x).percent">{{ numbers(x).percent }}</span>
          <span>{{ numbers(x).agree }}</span>
          <span v-if="numbers(x).p" v-tooltip.top="`Corrected for all ${leads.distinct} comparisons made on this set`">{{ numbers(x).p }}</span>
        </div>
        <div class="cc-row le-body">
          <div class="le-plot"><ScratchPlotBody :given="plots.get(x.id)" :file="`${x.id}.plot.json`" /></div>
          <div class="le-notes cc-fs-sm">
            <span v-if="x.why" class="cc-muted">{{ x.why }}</span>
            <InlineNote v-for="q in x.openQuestions" :key="q.source + q.at + q.text" icon="pi-question-circle" :short="q.text" />
            <span v-if="x.replicatesLeftOut.length" class="cc-muted">Left out, one side only: {{ x.replicatesLeftOut.join(', ') }}</span>
            <span v-for="t in x.fewerImages" :key="t" class="cc-muted">{{ t }}</span>
            <InlineNote v-if="noPlotText(x)" :short="noPlotText(x)" />
            <span class="cc-muted">Found and checked on the same {{ x.nReplicates }} {{ leads.replicate.many }}</span>
          </div>
        </div>

        <div v-if="x.claim" class="cc-row">
          <button class="cc-btn cc-btn-ghost cc-btn-dense le-claim" type="button" @click="openClaim(x.claim.entryId)" v-tooltip.top="'Open the claim'">
            <i class="pi pi-verified" /> <span>Your claim: {{ x.claim.title }}</span>
          </button>
        </div>
        <div v-if="x.decision.value !== 'open'" class="cc-row le-decision">
          <span class="cc-tag cc-fs-xs">
            <i class="pi" :class="x.decision.value === 'claim' ? 'pi-verified' : 'pi-times'" />
            {{ x.decision.value === 'claim' ? (x.claim ? 'Claimed' : 'To claim') : dropReasonLabel(x.decision.reason) }}
          </span>
          <span v-if="x.decision.note" class="cc-muted cc-fs-sm le-note">{{ x.decision.note }}</span>
          <button v-if="x.decision.value === 'claim' && x.plot" class="cc-btn cc-btn-ghost cc-btn-dense" type="button" :disabled="busy" @click="openPlot(x)"
                  v-tooltip.top="'Its plot, with the claim box'"><i class="pi pi-chart-bar" /> Open plot</button>
          <button class="cc-btn cc-btn-ghost cc-btn-dense le-undo" type="button" :disabled="busy" @click="undo(x)"
                  v-tooltip.top="'Back to undecided'">Undo</button>
        </div>
        <div v-else-if="dropping === x.id" class="cc-row le-drop">
          <ChipSelect :options="DROP_REASONS" :model-value="reason" :disabled="busy" aria-label="Why drop it"
                      @update:model-value="v => reason = v as LeadDropReason" v-tooltip.top="'Why drop it'" />
          <input v-model="note" class="le-note-input" type="text" :maxlength="NOTE_MAX" placeholder="Note (optional)" aria-label="Note"
                 v-tooltip.top="'Later runs on this set read it'" @keydown.enter="drop(x)" />
          <span class="cc-row-group">
            <button class="cc-btn cc-btn-primary cc-btn-dense" type="button" :disabled="busy || !reason" @click="drop(x)"
                    v-tooltip.top="reason ? 'Later runs won’t bring it again' : 'Select a reason first'">Drop</button>
            <button class="cc-btn cc-btn-ghost cc-btn-dense" type="button" :disabled="busy" @click="dropping = ''">Cancel</button>
          </span>
        </div>
        <div v-else class="cc-row">
          <button class="cc-btn cc-btn-primary cc-btn-dense" type="button" :disabled="busy" @click="claim(x)" v-tooltip.top="x.plot ? 'Open its plot and write your claim' : 'Mark it as one to claim'">
            <i class="pi pi-verified" /> Claim
          </button>
          <button class="cc-btn cc-btn-ghost cc-btn-dense" type="button" :disabled="busy" @click="beginDrop(x)" v-tooltip.top="'Set it aside, with a reason'">
            <i class="pi pi-times" /> Drop
          </button>
        </div>
      </article>
    </section>

    <InlineNote v-if="leads.note" icon="pi-sparkles" :short="leads.note" />

    <div class="le-more">
      <CollapsibleSection v-if="leads.notHeld.length" accordion="cc.blackboard.leadsSection" section="notHeld" max-height="none"
                          :label="`Did not hold up · ${leads.notHeld.length}`" tip="Looked different, but failed a check">
        <ul class="le-failed cc-fs-sm">
          <li v-for="x in leads.notHeld" :key="x.id">
            {{ x.sentence }}
            <span class="cc-muted">{{ [numbers(x).agree, ...x.notHeldBecause, ...(x.fewerImages ?? [])].join(' · ') }}</span>
          </li>
        </ul>
      </CollapsibleSection>
      <CollapsibleSection v-if="leads.couldNotTest" accordion="cc.blackboard.leadsSection" section="couldNotTest" max-height="none"
                          :label="leads.couldNotTest.length ? `Couldn’t test · ${leads.couldNotTest.length}` : 'Couldn’t test'" tip="What this set has no data for">
        <ul v-if="leads.couldNotTest.length" class="le-failed cc-fs-sm">
          <li v-for="t in leads.couldNotTest" :key="t">{{ t }}</li>
        </ul>
        <div v-else class="cc-empty-inline">No missing data reported</div>
        <InlineNote v-if="leads.gapsAsked && !leads.gapsAsked.done" severity="warn" short="Claude’s own list is missing"
                    :detail="leads.gapsAsked.error || undefined" />
      </CollapsibleSection>
      <CollapsibleSection v-if="leads.lookedAt?.length" accordion="cc.blackboard.leadsSection" section="lookedAt" max-height="none"
                          label="Looked at" tip="Everything this run compared">
        <ul class="le-failed cc-fs-sm">
          <li v-for="x in leads.lookedAt" :key="x.of">{{ x.of }} <span class="cc-muted">{{ x.measures.join(', ') }}</span></li>
        </ul>
      </CollapsibleSection>
      <CollapsibleSection accordion="cc.blackboard.leadsSection" section="text" max-height="none" label="Full text"
                          tip="Every check on each finding, as written">
        <slot />
      </CollapsibleSection>
    </div>
  </div>
</template>

<style scoped>
.le { display: flex; flex-direction: column; gap: var(--cc-space-md); }
.le .le-item > h4 { margin: 0; }
/* the Blackboard body styles the headings of rendered text; these are labels, not text */
.le .le-kind > h3 { margin: var(--cc-space-xs) 0 0; font-size: var(--cc-fs-xs); }
.le-kind { display: flex; flex-direction: column; gap: var(--cc-space-md); }
.le-item { display: flex; flex-direction: column; gap: var(--cc-space-xs); padding-left: var(--cc-space-md); border-left: 3px solid var(--cc-border); }
/* a lead's rule is solid, a maybe's dashed: the heading says which, the rule repeats it */
.le-lead { border-left-color: var(--cc-accent); }
.le-maybe { border-left-style: dashed; }
.le-is-dropped { border-left-color: var(--cc-border); }
.le-is-dropped .le-sentence { text-decoration: line-through; color: var(--cc-text-dim); }
.le-sentence { font-size: var(--cc-fs-md); font-weight: 600; }
.le-numbers { column-gap: var(--cc-space-md); font-variant-numeric: tabular-nums; }
.le-body { align-items: flex-start; gap: var(--cc-space-md); }
.le-plot { flex: 0 0 15rem; height: 9.5rem; display: flex; }
.le-notes { flex: 1 1 14rem; min-width: 0; display: flex; flex-direction: column; gap: var(--cc-space-2xs); overflow-wrap: anywhere; }
/* a question can run over several lines: its icon stays by the first */
.le-notes :deep(.inline-note) { align-items: flex-start; }
.le-notes :deep(.inline-note > .pi) { margin-top: 0.4em; }
.le-note { min-width: 0; overflow-wrap: anywhere; }
.le-claim { max-width: 100%; }
.le-claim > span { min-width: 0; overflow: hidden; text-overflow: ellipsis; }
.le-undo { margin-left: auto; }
.le-note-input { flex: 1 1 10rem; min-width: 0; }
.le-failed { margin: 0; padding-left: 1.2rem; }
.le-failed li > span { display: block; }
</style>
