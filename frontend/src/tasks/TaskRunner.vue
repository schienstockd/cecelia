<!--
  Generic task runner panel used by every module page.
  Props:
    - defs: TaskDef[]       — available functions for this module (from JSON)
    - module: string        — module key ('manageImages' | 'segment' | ...)
    - selectedUids: string[] — image UIDs to run on (from the module's image table)
    - selectedNames: string[] — matching display names (for task labels)

  Two halves — the function runner (function + params + run + pool) as the TOP half, the module's task
  list as the BOTTOM — and only ever ONE of them showing: the shared `PaneExpandBar` (`utils/paneExpand.ts`)
  switches between them. A split view gave neither half usable height once the
  param lists grew; the runner keeps a one-line task summary under Run instead. The halves are hidden by the `pane-<mode>` rules in this file's CSS, never `v-if`: unmounting the
  params would throw away what each ParamRenderer has loaded (population lists, model lists) and refetch
  it on the way back.
-->
<script setup lang="ts">
import { ref, computed, watch, nextTick, onMounted, onUnmounted } from 'vue'
import { confirmTrackEdits } from '../lib/trackEditsGuard'
import { fetchHpcSettings, fetchHpcEnv, installHpcEnv, onHpcEnvChanged, hpcTestBlocker,
  type HpcSettings, type HpcEnvStatus } from '../utils/hpcSettings'
import { isPreferencesOpen } from '../lib/preferencesOpen'
import { profileStorage } from '../utils/profileStorage'
import { hpcEligible, hpcDefaults, parseRunTargetChoice, hpcRunFields, runTargetKey, HPC_RESOURCE_FIELDS, hpcRuleCpus,
  hpcRunDestination, hpcRunEnvNote, hpcFieldsFor, hpcSteps, formatResource, hpcMemoryHint, type FrameSize,
  hpcShownStatus, type RunTargetChoice, type HpcResourcesForm } from '../utils/hpcRun'
import type { TaskDef, ParamValues } from './types'
import { framesKeysOf } from './timeParams'
import { buildParamValues, flattenParams, resolveInitialParams, afterSubmit, withoutOneOff, rescaleUmDefaults, draftValues, type UmDefaulted, missingRequired, findParamByKey,
         pruneChannelSelections, sharedChannels, trimmedChannelsNote } from './paramValues'
import { cachedPyramidRecommendation } from './pyramidPeek'
import { useSettingsStore } from '../stores/settings'
import { vaultManifestParams } from '../utils/vaultManifest'
import { syncGroupOrder } from '../utils/chipSelect'
import { usePaneExpand } from '../composables/usePaneExpand'
import { useActiveInterval } from '../composables/useKeepAlive'
import PaneExpandBar from '../components/PaneExpandBar.vue'
import { useTaskDraftsStore, taskDraftKey, taskDraftScope } from '../stores/taskDrafts'
import { useParamHandoffStore } from '../stores/paramHandoff'
import ParamRenderer, { type ParamContext } from './ParamRenderer.vue'
import { UM_SCALES, autoUmScale, finestPixelUm, hasUmParam, umAutoReason, umScaleKey, umScaleLabel,
         parseUmScale } from './umRange'
import TaskList from './TaskList.vue'
import TaskSummaryLine from './TaskSummaryLine.vue'
import { taskGatingReason } from '../utils/taskGating'
import { taskMaturity, taskOptionSuffix } from '../utils/maturity'
import MaturityIndicator from '../components/MaturityIndicator.vue'
import { frameGeometry, activeGeometryOpts } from './paramAdvisors'
import { groupTaskDefs } from '../utils/taskGroups'
import { checkLine, linkTaskMentions, type MentionTarget } from '../utils/taskDiscovery'
import { mentionTargets } from '../utils/kiwiTurn'
import { useTaskDefsStore } from '../stores/taskDefs'
import { useRoute, useRouter } from 'vue-router'
import { useStoredSectionOpen } from '../utils/sectionOpen'
import InlineNote from '../components/InlineNote.vue'
import PhysicalSizeDialog from '../components/PhysicalSizeDialog.vue'
import { calibrationCheckpoint, checkpointCoversGate, type CheckpointLine } from '../utils/calibrationCheckpoint'
import CcToggle from '../components/CcToggle.vue'
import { useFieldDraft } from '../composables/useFieldDraft'
import { debouncedLatest } from '../utils/debouncedLatest'
import TeleportPopover from '../components/TeleportPopover.vue'
import PoolThrottle from '../components/PoolThrottle.vue'
import ChipSelect, { type ChipOption } from '../components/ChipSelect.vue'
import TaskPreviewControls from '../components/TaskPreviewControls.vue'
import { previewValueName } from '../utils/taskPreview'
import { compareOptions, modelLabels, modelSource, withModel } from '../utils/modelCompare'
import { liveGroups, queueAfterLabel, queueAfterTarget, queueAfterTemplate, type LiveGroup } from '../utils/queueAfter'
import { taskParamsName, namesParamsRecord, taskReads } from '../utils/taskOutput'
import { staleReadNote } from '../lib/staleOutputs'
import { useStaleOutputsStore } from '../stores/staleOutputs'
import { useTaskStore } from '../stores/tasks'
import { useLogStore } from '../stores/log'
import { useWsStore } from '../stores/ws'
import { useProjectMetaStore } from '../stores/projectMeta'
import { useProjectStore } from '../stores/project'
import CopyFunParamsModal, { type CopyFunParamsRow } from '../components/CopyFunParamsModal.vue'
import AddToKiwiButton from '../components/kiwi/AddToKiwiButton.vue'
import { isLiveStatus } from '../lib/taskStatus'
import { expandSweep, parseSweepState, sweepStateKey, sweepableParams, type SweepState } from '../utils/paramSweep'
import { pinSweepTarget, runSweepInSequence, type SweepTarget } from '../utils/sweepSequence'
import { getJson, postJson, tryApi } from '../utils/api'
import { rememberTaskFn, taskFnKey } from '../utils/taskModule'

const props = defineProps<{
  defs: TaskDef[]
  module: string
  selectedUids: string[]
  selectedNames: string[]
  // `form` (optional) re-resolves param options against the current form — see optionRefetch.
  onReloadDefs?: (form?: Record<string, unknown>) => Promise<void>
}>()

const taskStore    = useTaskStore()
const log          = useLogStore()
const ws           = useWsStore()
const projectMeta  = useProjectMetaStore()
const projectStore = useProjectStore()
const drafts       = useTaskDraftsStore()

// Selected image objects — looked up from the store so ParamRenderer gets filepath metadata
const contextImages = computed(() => props.selectedUids.flatMap(uid => {
  for (const set of projectStore.sets) {
    const img = set.images.find(i => i.uid === uid)
    if (img) return [img]
  }
  return []
}))
const paramContext = computed<ParamContext>(() => ({
  images: contextImages.value,
  projectUid: projectMeta.current?.uid ?? '',
  values: paramValues.value,     // showIf conditions + sibling lookups read these
  params: taskDef.value?.params, // so a widget finds its sibling by TYPE, not by a hardcoded key
  funName: taskDef.value?.fun_name, // which task a backend param advisory is asked about
  umScale: umScaleShown.value,      // µm slider factor — picked, else auto (tasks/umRange.ts)
}))

// The µm slider factor: auto from the finest selected pixel size, or one the user picked for this
// project (kept per profile, so it survives a reload). Shown only on a form with a `unit` param.
const umScaleStore = computed(() => umScaleKey(projectMeta.current?.uid ?? ''))
const umScalePicked = ref<number | null>(null)
watch(umScaleStore, k => {
  try { umScalePicked.value = parseUmScale(profileStorage.getItem(k)) } catch { umScalePicked.value = null }
}, { immediate: true })
function setUmScale(raw: string) {
  umScalePicked.value = parseUmScale(raw)
  try {
    if (umScalePicked.value == null) profileStorage.removeItem(umScaleStore.value)
    else profileStorage.setItem(umScaleStore.value, String(umScalePicked.value))
  } catch { /* storage unavailable: the pick lasts this session */ }
}
const umScaleAuto = computed(() => autoUmScale(finestPixelUm(contextImages.value)?.um))
const umScaleShown = computed(() => umScalePicked.value ?? umScaleAuto.value)
const showUmScale = computed(() => hasUmParam(taskDef.value?.params))

// The µm values the form filled from (scaled) spec defaults — not saved, not typed — so a change of
// factor (selection, or the *µm ×* pick) moves exactly those (`rescaleUmDefaults`). Reset on every
// fill of the form; a value the user then edits drops out by no longer matching.
let umDefaulted: UmDefaulted = new Map()
function freshUmDefaulted(): UmDefaulted { umDefaulted = new Map(); return umDefaulted }
// A draft leaves out the µm values still at their filled default, so its restore scales them anew.
function saveDraft() {
  const def = taskDef.value
  drafts.set(currentDraftKey.value, def ? draftValues(def, paramValues.value, umDefaulted) : paramValues.value)
}
watch(umScaleShown, scale => {
  const def = taskDef.value
  if (!def) return
  const next = rescaleUmDefaults(def, paramValues.value, umDefaulted, scale)
  if (next) paramValues.value = next
})

// selected function — starts empty; resolved reactively when defs load from the API
const selectedTask = ref<string>('')
const taskDef = computed(() => props.defs.find(d => d.task === selectedTask.value))
// the picked task's maturity, drawn exactly as the sidebar draws the open page's (`MaturityIndicator`);
// docs/todo/FEATURE_MATURITY_PLAN.md → P2, `utils/maturity.ts` → taskMaturity
const taskMat = computed(() => taskDef.value ? taskMaturity(taskDef.value, props.defs) : null)
// picker sub-headings (Segment / Measure / Correct …); null = render the flat list
const fnGroups = computed(() => groupTaskDefs(props.defs))

// what the task PRODUCES on disk, for the one-line note under the picker. Server-stamped from
// `task_output_effect` (Julia); absent when the output isn't an image (segment / measure / cluster).
// One-line each, per docs/ui/COPY.md — no "each image" plural boilerplate; the picker's row of images
// above already establishes that.
const OUTPUT_EFFECT_LABEL: Record<string, string> = {
  'new-image':   'Creates a new image',
  'new-version': 'Adds a new image version',
  'in-place':    'Modifies in place',
}
const OUTPUT_EFFECT_TIP: Record<string, string> = {
  'new-image':   'A new image is added to the set; the source is untouched',
  'new-version': 'A new version is written on each image; other versions are untouched',
  'in-place':    'Overwrites the selected image data; not undoable',
}
const outputEffectLabel = computed(() =>
  OUTPUT_EFFECT_LABEL[taskDef.value?.outputEffect ?? ''] ?? '')
const outputEffectTip = computed(() =>
  OUTPUT_EFFECT_TIP[taskDef.value?.outputEffect ?? ''] ?? '')

// resource profile — auto-selected from task def default; user can override. We only need the pool
// NAMES here (the chip labels); live limits are the throttle popover's concern, not this picker's.
const pools = ref<string[]>([])
const selectedPool = ref('cpu')
const poolOptions = computed<ChipOption[]>(() => pools.value.map(name => ({ value: name, label: name })))

async function loadPools() {
  const r = await tryApi(getJson<{ name: string }[]>('/api/pools'))
  if (r.ok) pools.value = (r.data ?? []).map(p => p.name)   // else: backend may not be ready
}
onMounted(loadPools)

// live throttle popover (same PoolThrottle component as the Task Manager)
const throttleBtn  = ref<HTMLElement | null>(null)
const throttleOpen = ref(false)

watch(taskDef, (def) => {
  if (def) selectedPool.value = def.resource_pool ?? 'cpu'
})

// Where the run goes: the env chip is the local ⇄ hpc switch for a task that lists "hpc" in `env`
// (docs/todo/HPC_PLAN.md P3). Remembered per function, with the resources the user changed.
const runChoice = ref<RunTargetChoice>({ target: 'local', resources: {} })
const canHpc = computed(() => hpcEligible(taskDef.value))
const onHpc = computed(() => canHpc.value && runChoice.value.target === 'hpc')
const hpcForm = computed<HpcResourcesForm | null>(() =>
  taskDef.value ? { ...hpcDefaults(taskDef.value), ...runChoice.value.resources } : null)
// a fixed env other than this computer (e.g. a custom module's) is still worth naming
const otherEnvs = computed(() => (taskDef.value?.env ?? []).filter(e => e !== 'local'))
const TARGET_OPTIONS: ChipOption[] = [
  { value: 'local', label: 'local', tip: 'Run on this computer' },
  { value: 'hpc',   label: 'hpc',   tip: 'Run on the cluster: for many or large images; this computer stays free' },
]
watch(() => taskDef.value?.fun_name, (fn) => {
  runChoice.value = parseRunTargetChoice(fn ? profileStorage.getItem(runTargetKey(fn)) : null)
}, { immediate: true })
function saveRunChoice(next: RunTargetChoice) {
  runChoice.value = next
  if (taskDef.value) profileStorage.setItem(runTargetKey(taskDef.value.fun_name), JSON.stringify(next))
}
// ── Parameter sweep (docs/todo/PARAM_SWEEP_PLAN.md) ── one task, N runs, one param varied. Persisted per
// task like the run target; expanded into ordinary runs by `utils/paramSweep.ts`.
const sweep = ref<SweepState>(parseSweepState(null, null))
watch(taskDef, (def) => {
  sweep.value = parseSweepState(def ? profileStorage.getItem(sweepStateKey(def.fun_name)) : null, def)
}, { immediate: true })
function setSweep(patch: Partial<SweepState>) {
  sweep.value = { ...sweep.value, ...patch }
  if (taskDef.value) profileStorage.setItem(sweepStateKey(taskDef.value.fun_name), JSON.stringify(sweep.value))
}
// text fields commit on change; the drafts keep a re-render from reverting what is being typed
const sweepValuesDraft = useFieldDraft(() => sweep.value.values)
const sweepNamesDraft  = useFieldDraft(() => sweep.value.names)
const sweepParams = computed(() => sweepableParams(taskDef.value))
// What a run sends: the form's values with each channel picker cut to the chips on show. A channel the
// selected images don't all have is not drawn, so it is not sent either — kept from other images, it
// failed the run on the first image lacking it. Not written back: until the picker is edited, the form
// keeps the full selection, so moving back to the images that have those channels finds it intact.
const channelPrune = computed(() => pruneChannelSelections(
  taskDef.value?.params, paramValues.value, sharedChannels(paramContext.value.images),
  paramContext.value.images))
const runValues = computed(() => channelPrune.value.values)
// A picker whose every channel is missing would be sent empty, which several tasks read as "all".
const hiddenChannelsReason = computed(() => channelPrune.value.emptied.length
  ? `${channelPrune.value.emptied[0]}: none on these images` : '')
// A picker cut in PART still runs, on fewer channels (with mixed panels possibly AF alone) — said beside Run.
const trimmedChannels = computed(() => trimmedChannelsNote(channelPrune.value.trimmed))

const sweepPlan = computed(() => (sweep.value.on && taskDef.value)
  ? expandSweep(taskDef.value, flattenParams(taskDef.value, runValues.value), sweep.value,
                paramContext.value.images ?? [])
  : null)
const sweepSummary = computed(() => {
  const plan = sweepPlan.value
  if (!plan || plan.error) return ''
  const names = plan.runs.map(r => r.name)
  return `${names.length} runs: ${names.length > 4 ? `${names.slice(0, 3).join(', ')} … ${names.at(-1)}` : names.join(', ')}`
})
const sweepOnGpu = computed(() => taskDef.value?.resource_pool === 'gpu')
const sweepSequential = computed(() => !!taskDef.value?.sweep?.sequential)

function setTarget(v: string | string[]) {
  saveRunChoice({ ...runChoice.value, target: v === 'hpc' ? 'hpc' : 'local' })
}
// One stepped slider per field (HPC_STEPS, with the default and the current size kept as stops). A
// drag only moves `hpcDrag`; the choice is saved once, on release.
const hpcFields = computed(() => taskDef.value ? hpcFieldsFor(taskDef.value) : [])
const hpcDefaultsNow = computed(() => taskDef.value ? hpcDefaults(taskDef.value) : null)
const hpcDrag = ref<Partial<HpcResourcesForm>>({})
const hpcRaw = (key: keyof HpcResourcesForm) => hpcDrag.value[key] ?? hpcForm.value?.[key] ?? 0
// A site rule (CPUs per GPU, Preferences → HPC) fixes the CPUs of a GPU job: shown, not slidable.
const hpcRuleCpusNow = computed(() => taskDef.value ? hpcRuleCpus(hpcSettings.value, taskDef.value, hpcRaw('gpus')) : null)
const hpcRuled = (key: keyof HpcResourcesForm) => key === 'cpus' && hpcRuleCpusNow.value !== null
const hpcValue = (key: keyof HpcResourcesForm) => hpcRuled(key) ? hpcRuleCpusNow.value! : hpcRaw(key)
const hpcStops = computed(() => Object.fromEntries(HPC_RESOURCE_FIELDS.map(f =>
  [f.key, hpcSteps(f.key, hpcDefaultsNow.value?.[f.key] ?? NaN, hpcForm.value?.[f.key] ?? NaN,
                   f.key === 'cpus' ? hpcRuleCpusNow.value ?? NaN : NaN)])) as
  Record<keyof HpcResourcesForm, number[]>)
function commitResource(key: keyof HpcResourcesForm) {
  const n = hpcDrag.value[key]
  hpcDrag.value = {}
  if (n !== undefined) saveRunChoice({ ...runChoice.value, resources: { ...runChoice.value.resources, [key]: n } })
}
const hpcChanged = computed(() => !!hpcForm.value && !!hpcDefaultsNow.value &&
  hpcFields.value.some(f => hpcForm.value![f.key] !== hpcDefaultsNow.value![f.key]))
const hpcResetTip = computed(() => hpcDefaultsNow.value
  ? `Back to this task's size: ${hpcFields.value.map(f => `${f.label} ${formatResource(f.key, hpcDefaultsNow.value![f.key])}`).join(', ')}` : '')
function resetResources() { saveRunChoice({ ...runChoice.value, resources: {} }) }
function setMemory(gb: number) { saveRunChoice({ ...runChoice.value, resources: { ...runChoice.value.resources, memGb: gb } }) }

// The memory the largest selected image needs (the spec's measured model): frame sizes come from the
// cached `/api/images/geometry` reads the param advisors already make.
const hpcFrames = ref<FrameSize[]>([])
// Keyed by each image's ACTIVE version + data revision: a crop or drift correction changes the
// frame size without changing the uid.
const hpcGeomOpts = (u: string) => {
  const img = projectStore.imageByUid(u)
  return activeGeometryOpts(img ?? {}, projectStore.dataVersion[u])
}
watch([onHpc, () => props.selectedUids.map(u => JSON.stringify(hpcGeomOpts(u))).join(',')], async ([on]) => {
  if (!on) return
  const uids = props.selectedUids
  const pu = projectMeta.current?.uid ?? ''
  const got = (await Promise.all(uids.map(u => frameGeometry(pu, u, undefined, hpcGeomOpts(u)))))
    .filter((g): g is NonNullable<typeof g> => !!g)
  if (uids.join(',') === props.selectedUids.join(',')) hpcFrames.value = got   // a newer selection wins
}, { immediate: true })
const hpcMemory = computed(() => onHpc.value && taskDef.value && hpcForm.value
  ? hpcMemoryHint(taskDef.value, hpcFrames.value, hpcForm.value) : null)
// Where the cluster run goes (class → queue → host), or what is missing: read when hpc is picked and
// again when Preferences closes, since that is where the login and queues are edited.
const hpcSettings = ref<HpcSettings | null>(null)
const hpcSettingsError = ref('')
async function loadHpcSettings() {
  if (!onHpc.value) return
  try { hpcSettings.value = await fetchHpcSettings(projectMeta.current?.uid ?? ''); hpcSettingsError.value = '' }
  catch (e) { hpcSettingsError.value = e instanceof Error ? e.message : String(e) }
  void loadHpcEnv()
}
// Whether this version's Python env is on the cluster (one ssh call): asked when hpc is picked, once
// the settings are complete, and again when an install job ends. Out of date → warn with Install.
const hpcEnv = ref<HpcEnvStatus | null>(null)
async function loadHpcEnv() {
  if (!onHpc.value || hpcSettingsError.value || hpcTestBlocker(hpcSettings.value, 'run')) { hpcEnv.value = null; return }
  try { hpcEnv.value = await fetchHpcEnv() }
  catch { hpcEnv.value = null }   // the run itself refuses a missing env, naming the fix
}
const hpcEnvNote = computed(() => onHpc.value ? hpcRunEnvNote(hpcEnv.value) : null)
async function installClusterEnv() {
  try {
    await installHpcEnv()
    if (hpcEnv.value) hpcEnv.value = { ...hpcEnv.value, installing: true, error: '' }
  } catch (e) { log.error(e instanceof Error ? e.message : String(e), { source: 'hpc' }) }
}
const offHpcEnv = onHpcEnvChanged(() => void loadHpcEnv())
onUnmounted(offHpcEnv)
watch(onHpc, on => { if (on) void loadHpcSettings() }, { immediate: true })
watch(isPreferencesOpen, open => { if (!open) void loadHpcSettings() })
const hpcDestination = computed(() => {
  if (hpcSettingsError.value) return { short: 'Cluster settings could not be read', detail: hpcSettingsError.value, severity: 'warn' as const }
  return taskDef.value ? hpcRunDestination(hpcSettings.value, taskDef.value) : null
})

// param values — populated from the object's remembered funParams (image → set → task-defaults),
// mirroring the old R moduleFunParams. Persistence is server-side (saved on run, to each processed
// image and to the set — see api/src/sockets.jl _remember_fun_params), so there is NO localStorage
// for params here: ccid.json is the single source of truth, which is also why params never leak
// across projects.
const paramValues = ref<ParamValues>({})

// Which image's remembered params drive the form: the one selected image, else none. The form is a
// single config applied to ALL selected images, so with several selected we show the set-level
// last-used default rather than any single image's record.
const drivingImageUid = computed(() => props.selectedUids.length === 1 ? props.selectedUids[0] : '')

// The preview gets what `run()` sends: FLATTENED. A `section` is a UI grouping, so `paramValues` keeps
// its sub-params nested, and everything downstream reads them flat — the run flattens on the way out
// (`run()` below) and the preview did not. Nothing errors; the value is just absent, so each reader
// quietly uses its own default. It made the preview claim "Run would tile this" on a run configured
// for 4096 px (`blockSize` fell back to 512) and made the base-model warning always show its milder
// wording (`removeUnmatched` read as undefined). A computed, so the identity is stable until the
// params actually change — the preview re-runs on any change to this, debounced.
const previewParams = computed<Record<string, unknown> | null>(() =>
  taskDef.value ? flattenParams(taskDef.value, runValues.value) as Record<string, unknown> : null)

// Can this task be previewed? The task DECLARES it (`task_previewable` in app/src/tasks/task.jl,
// stamped onto the spec by the definitions route), so a new previewable backend lights up by adding one
// line beside its struct — no list here to go stale. Composites resolve through their own overload, so
// `segment.cellposeMeasure` reports true from its first previewable step.
//
// One live condition on top of that: exactly one image selected, because the preview shows ONE region
// of ONE image. Deliberately NOT "are the params ready" — that check used to be here as
// `hasPreviewableModel`, which asks a cellpose question ("is there a base model?") of every task, so AF
// correction (no `models`, it has `afCombinations`) never showed a button at all despite the backend
// declaring it previewable. Readiness is now a blocker with a MESSAGE (`paramsBlocker`): a control that
// explains why it cannot run beats one that silently isn't there.
// Not while a channel picker has none of its channels on the image — the run is refused for it too.
const canPreview = computed(() =>
  (taskDef.value?.previewable ?? false) && drivingImageUid.value !== '' && !hiddenChannelsReason.value)
const setUid = computed(() => projectStore.activeSet()?.uid ?? '')

// Draft key mirrors how funParams are scoped (image → set): per driving image when exactly one is
// selected, else per set. Empty until project/fun/scope are known (→ no draft).
const currentDraftKey = computed(() => taskDraftKey(
  projectMeta.current?.uid ?? '', taskDef.value?.fun_name ?? '',
  taskDraftScope(drivingImageUid.value, setUid.value)))

const projectUid = computed(() => projectMeta.current?.uid ?? '')

// `null` = the load did NOT happen (no project uid yet, a non-OK response, a throw). `{}` = the server
// answered and there is nothing saved. Collapsing the two into `{}` is what reset filled-in forms:
// `buildParamValues(def, {})` answers every param with its default, so a load that never happened was
// indistinguishable from a first run and silently overwrote the form. See `resolveInitialParams`.
async function fetchSavedParams(
  def: TaskDef, valueName = '',
): Promise<{ params: ParamValues; matched: boolean } | null> {
  if (!projectUid.value) return null
  const qs = new URLSearchParams({ projectUid: projectUid.value, fun: def.fun_name })
  if (drivingImageUid.value) qs.set('imageUid', drivingImageUid.value)
  if (setUid.value) qs.set('setUid', setUid.value)
  // ALL selected images, for the by-name lookup only. `imageUid` is empty unless exactly one is
  // selected (that is what "driving" means), and a batch segmentation is normally several — so
  // without this, asking for `Neutrophil`'s params asked only the set, which holds no run log.
  if (props.selectedUids.length) qs.set('imageUids', props.selectedUids.join(','))
  // The OUTPUT name being named, so the server can prefer what was last run UNDER it. `matched` says
  // it found one rather than falling back — the difference decides whether it is safe to replace a
  // form the user may have edited.
  if (valueName) qs.set('valueName', valueName)
  const r = await tryApi(getJson<{ params?: ParamValues | null; matched?: boolean }>(`/api/tasks/funparams?${qs.toString()}`))
  if (!r.ok) return null
  return { params: r.data?.params ?? {}, matched: r.data?.matched === true }
}

// Saved params are fetched from the server, so guard against a slower earlier request landing after
// a newer one (function/selection changed mid-flight).
let paramReqSeq = 0
async function initParams(def: TaskDef | undefined) {
  if (!def) return
  // Restore an in-progress draft for this exact scope first; only then fall back to server-saved
  // params + defaults. (Drafts are written on user edits only, so this never masks a newer save.)
  const draft = drafts.get(currentDraftKey.value)
  // Draft first, reconciled against the CURRENT spec instead of restored raw — a draft outlives a param
  // set change, and `undefined` is dropped by JSON.stringify, so a raw restore made new params vanish
  // from the run payload AND from the funParams record. All of that decision is `resolveInitialParams`.
  // Early-returned rather than folded into the call below so a draft costs no request — but the
  // DECISION is still the one helper, so the draft path cannot drift from the saved-record path.
  if (draft) {
    paramValues.value = resolveInitialParams(def, draft, null, umScaleShown.value, freshUmDefaulted()) as ParamValues
    refreshOptionsForForm(def)
    return
  }
  const seq = ++paramReqSeq
  // The name the form is about to show — its own defaults on a first render, or whatever the last
  // scope change left. Asking WITH it means a form that opens on "Tcell" opens with Tcell's params.
  const got = await fetchSavedParams(def, taskParamsName(def, paramValues.value) ?? '')
  const saved = got?.params ?? null
  if (seq !== paramReqSeq) return
  // `null` → the load did not happen, so LEAVE THE FORM ALONE rather than stamping defaults over it.
  // The watches below re-run this once the project/set/selection is known, which is the case that used
  // to arrive too late and find the form already reset.
  const filled: UmDefaulted = new Map()
  const next = resolveInitialParams(def, undefined, applyImportPrefills(def, saved), umScaleShown.value, filled)
  if (next !== null) { paramValues.value = next; umDefaulted = filled; refreshOptionsForForm(def) }
}

// Per-image seeds injected on TOP of `saved` before it hits `resolveInitialParams`. One case
// today: the OME-ZARR importer's `pyramidLevels` gets pre-filled from the shape-aware peek
// recommendation (`tasks/pyramidPeek.ts`), primed on add in `ManageImagesModule`. Seeding into
// `saved` — not mutating the spec default — means a user's previously-saved value wins, and a
// user's edit persists (drafts write on edit and load first).
function applyImportPrefills(def: TaskDef, saved: ParamValues | null): ParamValues | null {
  if (def.fun_name !== 'importImages.omezarr') return saved
  if (!useSettingsStore().importPyramidAdvisor) return saved
  const img = paramContext.value.images[0]
  if (!img?.oriPath) return saved
  const rec = cachedPyramidRecommendation(img.oriPath)
  if (typeof rec !== 'number') return saved      // undefined (not yet primed) OR null (nothing to say)
  if (saved && saved.pyramidLevels !== undefined && saved.pyramidLevels !== null) return saved
  return { ...(saved ?? {}), pyramidLevels: rec }
}

// Options were re-resolved only when the user EDITED a `triggersOptions` param, so a form POPULATED
// with one — restored from the last run, or from a draft — carried whatever the un-resolved spec had:
// an importer's column dropdowns came back empty for a file whose headers were read fine a minute
// earlier. Anything the form can decide for itself belongs in `showIf` and needs no request; this is
// only for what genuinely requires the server to look at something.
function refreshOptionsForForm(def: TaskDef) {
  const keys = collectTriggerKeys(def.params ?? [])
  const armed = keys.some(k => {
    const v = paramValues.value[k]
    return v !== undefined && v !== null && v !== '' && !(Array.isArray(v) && v.length === 0)
  })
  if (armed) optionRefetch.schedule(null)
}

// A `valueNameInput` the user has FINISHED entering (blur, or picking a suggestion) — the moment to
// restore that output's parameters. This is the point of the feature: naming `Tcell` again brings
// back the settings Tcell was segmented with, instead of whatever ran last.
//
// Only on COMMIT, never per keystroke: typing toward "Tcell2" passes through "Tcell", and swapping
// every other field mid-word would be worse than not having this at all.
//
// Only when the record was MATCHED. Without that guard the fallback (the last run's params) would be
// stamped over a form the user had just edited — the same bug class as the "my params go back to
// default" report below, arriving by a different route.
//
// Two-layer lookup for the same reason there are two writers:
//   1. `/api/tasks/funparams` — this project's ccid.json (image → set), the primary path.
//   2. Global-vault manifest — for a picker whose `optionsFrom` names a vault (`flowModels` today,
//      custom-cellpose training next). The record there is shared across sets and projects, so a
//      model trained under a different set silently didn't restore before this: the vault UI worked
//      (`FlowModelVault` → *Apply settings*), the picker didn't, and the two paths disagreed on the
//      same input. Dispatched in `utils/vaultManifest.ts` so a new vault plugs in with one entry.
//
// A NOTE either way. The old code was silent when nothing matched, so a user picking a name with
// no known record couldn't tell "reload skipped" from "reload didn't happen" from "no params exist".
async function onParamCommit(key: string, value: unknown) {
  const def = taskDef.value
  if (!def || typeof value !== 'string' || !value) return
  // Only a param that NAMES a params record restores one (the output name, or tracking's segmentation).
  if (!namesParamsRecord(def, key)) return
  const seq = ++paramReqSeq

  let saved: ParamValues | null = null
  let source = ''

  const got = await fetchSavedParams(def, value)
  if (seq !== paramReqSeq) return
  if (got?.matched) { saved = got.params; source = value }

  if (!saved) {
    saved = await vaultManifestParams(findParamByKey(def.params, key), def.params, value)
    if (seq !== paramReqSeq) return
    if (saved) source = `${value} (vault manifest)`
  }

  if (!saved) {
    handoffNote.value = `No saved settings for "${value}"`
    return
  }
  const filled: UmDefaulted = new Map()
  const next = resolveInitialParams(def, undefined, saved, umScaleShown.value, filled)
  if (next === null) return
  umDefaulted = filled
  // Keep the name the user just entered. A restored record carries the output name it was saved
  // with, which is normally the same string — but the fallback path (and a record saved before a
  // rename) is not, and silently rewriting the field the user just typed in is never right.
  paramValues.value = { ...next, [key]: value } as ParamValues
  saveDraft()
  handoffNote.value = `Settings restored from ${source}`
}

// ── an offer of params from elsewhere ────────────────────────────────────────
// Something that knows a param set (today: the flow-model vault, whose manifest IS the form that
// produced the model) hands it over through `paramHandoff`. Applied here rather than pushed by the
// sender, because reconciling a param bag against the CURRENT spec is `resolveInitialParams`' job and
// there must not be a second answer to it.
//
// `take` consumes, so an offer is applied once: a remount or a selection change cannot re-apply it
// over edits the user has since made. It is also checked against the function on screen, so clicking
// in the vault while a different task is selected leaves the offer for the form that can use it —
// which is why the watcher covers `taskDef` as well as the offer itself.
const handoff = useParamHandoffStore()
const handoffNote = ref('')

function applyOffer() {
  const def = taskDef.value
  if (!def) return
  const offer = handoff.take(def.fun_name)
  if (!offer) return
  const filled: UmDefaulted = new Map()
  const next = resolveInitialParams(def, undefined, offer.values, umScaleShown.value, filled)
  if (next === null) return
  umDefaulted = filled
  paramValues.value = next
  // A draft, because this is now an un-run edit like any other — navigating away must not lose it.
  saveDraft()
  refreshOptionsForForm(def)
  handoffNote.value = offer.missing?.length
    ? `Settings from ${offer.source} — ${offer.missing.join(', ')} left unchanged`
    : `Settings from ${offer.source}`
}

watch([() => handoff.pending, taskDef], applyOffer, { immediate: true })

// Persist a param edit as a draft (USER edits only — never on programmatic init) so navigating away
// and back keeps it. Keyed to the current image→set scope.
function onParamEdit(key: string, value: unknown) {
  handoffNote.value = ''          // the form has moved on; the note described where it started
  const before = paramValues.value[key]
  paramValues.value[key] = value
  // an edit is what runs from now on, over a value still saved in frames (`withStoredValue`)
  for (const k of framesKeysOf(findParamByKey(taskDef.value?.params, key), before, value)) delete paramValues.value[k]
  syncGroupOrders(key, before, value)
  saveDraft()
  if (optionTriggerKeys.value.has(key)) optionRefetch.schedule(null)
}

// Reset every param to its spec default — the same values `buildParamValues(def, {})` produces on a
// first render. Persists as a draft so the reset is remembered across a navigation, and refreshes
// server-fed dropdowns for the same reason `onParamCommit` does (a defaulted `triggersOptions` key
// still owes its options a look). No confirmation dialog — a form reset writes nothing to disk.
function resetParamsToDefaults() {
  const def = taskDef.value
  if (!def) return
  handoffNote.value = ''
  paramValues.value = buildParamValues(def, {}, umScaleShown.value, freshUmDefaulted()) as ParamValues
  saveDraft()
  refreshOptionsForForm(def)
}

// Which entries of a repeatable group run, and in what order. A sibling key of the group's own —
// `<groupKey>Order` — resolved away server-side by `_apply_group_order`, so no runner sees it.
function onGroupOrderEdit(key: string, value: string[]) {
  paramValues.value[key] = value
  saveDraft()
}

// ── Copy settings from a previous run on another image ───────────────────────
// The user has segmented image A with a tuned config; now they want the SAME config on image B.
// funParams are banked per (image, value_name), so B's own "default" is B's settings, not A's — the
// only way to reach A's settings is to name A as the source. The picker (CopyFunParamsModal) surfaces
// the set's (image, value_name) records for the current fun; on pick we fetch the params using the
// existing image+valueName endpoint and route them through the SAME hand-off path the flow-model
// vault uses (`paramHandoff` → `applyOffer`), so reconciliation and the "Settings from …" note
// happen exactly once, in one place.
const copyOpen = ref(false)
async function onCopyPick(row: CopyFunParamsRow) {
  const def = taskDef.value
  if (!def || !projectUid.value) return
  const qs = new URLSearchParams({
    projectUid: projectUid.value, fun: def.fun_name,
    imageUid: row.imageUid, valueName: row.valueName,
  })
  try {
    const d = await getJson<{ params?: ParamValues | null; matched?: boolean }>(`/api/tasks/funparams?${qs.toString()}`)
    if (!d?.params) { handoffNote.value = `No saved settings for "${row.valueName}" on ${row.imageName}`; return }
    handoff.offer({
      funName: def.fun_name, values: d.params,
      source: `"${row.valueName}" on ${row.imageName}`,
    })
    // `applyOffer` is watching handoff.pending; it fills the form and sets the note.
  } catch {
    handoffNote.value = `Could not read settings from ${row.imageName}`
  }
}

// Editing a repeatable GROUP has to move its order with it. Reconciled here, with the group's keys
// from both before and after the edit, because those two are what tell the cases apart: a key
// missing from the selection is either an entry just added or one deliberately switched off, and
// from the new value alone they are identical — guessing switches a pass back on the moment another
// is added.
//
// Only an EXPLICIT order is reconciled. An unset one means "every entry, in order" (see
// `groupOrderKeys`), which stays true however many entries there are, so a group nobody has
// reordered never acquires a stored order at all.
function syncGroupOrders(editedKey: string, before: unknown, after: unknown) {
  const key = `${editedKey}Order`
  const current = paramValues.value[key]
  if (!Array.isArray(current)) return
  const keysOf = (v: unknown) =>
    Object.keys((v ?? {}) as Record<string, unknown>).sort((a, b) => Number(a) - Number(b))
  paramValues.value[key] = syncGroupOrder(keysOf(before), keysOf(after), current.map(String))
}

// ── Options that depend on the form ───────────────────────────────────────────────────────────────
// A param marked `triggersOptions` re-resolves the task's options server-side against the current
// form — an importer's file path, whose columns become the mapping fields' suggestions.
//
// Coalesced at the SINK, not the call site (docs/UI.md → Continuous controls): a path is TYPED, so a
// per-keystroke refetch would fire a request per character and land them out of order. `debouncedLatest`
// is the canonical scheduler for a request; the `isCurrent` guard means a superseded response is
// discarded rather than overwriting the options for the path the user has since finished typing.
function collectTriggerKeys(ps: TaskDef['params']): string[] {
  const out: string[] = []
  for (const p of ps ?? []) {
    if (p.triggersOptions) out.push(p.key)
    if (p.params) out.push(...collectTriggerKeys(p.params))   // sections nest
  }
  return out
}

const optionTriggerKeys = computed(
  () => new Set(taskDef.value ? collectTriggerKeys(taskDef.value.params ?? []) : []))

const optionRefetch = debouncedLatest<null>(async () => {
  const def = taskDef.value
  if (!def || !props.onReloadDefs) return
  // Read the form INSIDE the run, not at schedule time: the debounce means several keystrokes collapse
  // into one run, and it must resolve against the value the user ended on, not the one that first
  // triggered it.
  await props.onReloadDefs(flattenParams(def, paramValues.value) as Record<string, unknown>)
}, { wait: 400 })

onUnmounted(() => optionRefetch.cancel())

// Remember the last function the user PICKED per module. The fallback below is not a pick: saving it
// would pin the page to whatever happened to be first, and a later reorder could never reach it.
let fallbackPick = false
watch(selectedTask, (task) => {
  if (fallbackPick) { fallbackPick = false; return }
  rememberTaskFn(props.module, task)
})
// Another window picked a function on this page (the viewer's lens chip → "Cluster regions",
// `openTaskInMainWindow`): select it here too — selected, never run.
function onFnPicked(e: StorageEvent) {
  if (e.key !== taskFnKey(props.module) || !e.newValue || e.newValue === selectedTask.value) return
  if (props.defs.some(d => d.task === e.newValue)) selectedTask.value = e.newValue
}
window.addEventListener('storage', onFnPicked)
onUnmounted(() => window.removeEventListener('storage', onFnPicked))

// Populate the form from remembered funParams: on function change, and on project/set switch
// (setUid changes when the active set/project changes — this is what stops one project's params
// leaking into another). Narrowing the selection to a single image reloads that image's record.
//
// **`projectUid` is in here because it lands AFTER the sets.** `projectMeta.openProject` writes `sets`
// first and `current` second, on purpose (see that store) — so `setUid` goes non-empty while
// `projectMeta.current` is still null, this watch fires, and the load runs with no project uid. It
// used to answer `{}` for that, which `buildParamValues` turns into every param's default: the form
// was stamped with defaults and nothing re-ran the load once the project arrived, so the params
// stayed reset. That is the "my params go back to default when I navigate away" report, and it was
// never AF-specific. The load now reports `null` for "did not happen" (`fetchSavedParams`) and this
// re-runs it when the uid appears.
watch([taskDef, setUid, projectUid], () => initParams(taskDef.value), { immediate: true })
watch(drivingImageUid, (uid) => { if (uid) initParams(taskDef.value) })

// When defs load from the API (async), pick the saved function or fall back to the first.
watch(() => props.defs, (defs) => {
  if (!defs.length) return
  if (selectedTask.value && defs.some(d => d.task === selectedTask.value)) return
  const saved = profileStorage.getItem(taskFnKey(props.module))
  if (saved && defs.some(d => d.task === saved)) { selectedTask.value = saved; return }
  // fall back to the TOP row as displayed — under headings that is the first group's first def.
  // The flag is cleared after this flush either way, so it can never swallow a later real pick.
  const top = (groupTaskDefs(defs)?.[0].defs[0] ?? defs[0]).task
  if (selectedTask.value !== top) {
    fallbackPick = true
    selectedTask.value = top
    void nextTick(() => { fallbackPick = false })
  }
}, { immediate: true })

// Axis gating — the frontend twin of the Julia gate. A task with `requires.axes` (e.g. tracking
// on ["T"]) is disabled in the picker + Run button unless every selected image carries those axes.
// The backend refuses to run anyway (TaskApplicabilityError); this removes the surprise.
const selectedImages = computed(() => paramContext.value.images)
// What the selected task is for, and when it fits, straight under the picker (task spec fields,
// docs/MODULES.md → `purpose`). A line naming a check is run over the selected images — ADVISORY,
// never a gate on Run (utils/taskDiscovery.ts). The lines fold under their own toggle whose
// open/closed state is remembered per user (open by default) and follows `setSectionOpen`.
const useLines = computed(() => (taskDef.value?.useWhen ?? []).map(l => checkLine(l, 'use', selectedImages.value)))
const notLines = computed(() => (taskDef.value?.notWhen ?? []).map(l => checkLine(l, 'not', selectedImages.value)))

// A line that names a task on another page links to it, with that page's name (utils/taskDiscovery.ts).
const route = useRoute()
const router = useRouter()
const taskCatalogue = useTaskDefsStore()
void taskCatalogue.ensureLoaded()
const mentionList = computed(() => mentionTargets(taskCatalogue.all()))
const lineSegments = (text: string) => linkTaskMentions(text, route.path, mentionList.value)
function goToTask(to: MentionTarget) {
  rememberTaskFn(to.module, to.task)
  void router.push(to.path)
}
// Closed by default (mock frame 1): the purpose line says what it is for; "when to use" is a second
// read. A fresh key, so the default reaches everyone once; the choice persists after that.
const whenOpen = useStoredSectionOpen('cc-task-about-open-v2', false)
// ── Task runner down ──────────────────────────────────────────────────────────
// Only when it is ENABLED but not answering — you turned it on, so a run silently falling back to the
// backend is a surprise: it works, but it dies with the next Restart, which is the one thing you
// enabled it to avoid. Nothing else surfaces that on this page.
// Polled slowly: it changes when a process starts or stops, not continuously, and this panel is on
// every module page.
const runnerDown = ref(false)
async function pollRunner() {
  try {
    const d = await getJson<{ enabled?: boolean; running?: boolean }>('/api/runner/status', { quiet: true })
    runnerDown.value = d?.enabled === true && d?.running !== true
  } catch { runnerDown.value = false }   // can't ask → don't cry wolf
}
// only while the page is visible — every kept-alive module page has one of these
useActiveInterval(pollRunner, 20000)

async function startRunner() {
  runnerDown.value = false                       // optimistic: the row shows the truth in a moment
  await tryApi(postJson('/api/runner/restart', {}))   // a failure is logged; the poll below re-asserts reality
  setTimeout(pollRunner, 2000)
}

const gatingReasonFor = (def: TaskDef) => taskGatingReason(def, selectedImages.value)
const activeTaskGatingReason = computed(() =>
  taskDef.value ? gatingReasonFor(taskDef.value) : ''
)
// The picked task reads an output an upstream re-run made stale, on a selected image. Advisory only.
const staleStore = useStaleOutputsStore()
const taskDefsStore = useTaskDefsStore()
onMounted(() => { taskDefsStore.ensureLoaded() })
const staleNote = computed(() => staleReadNote(
  taskReads(taskDef.value, paramValues.value), props.selectedUids, staleStore.byImage, taskDefsStore.labelFor))

// ── Pre-run checkpoint ────────────────────────────────────────────────────────
// A task that measures in physical units (`requires.scale`) gets one line per calibration finding on
// the selected images, each with a Fix that opens the size & timing editor for the images it covers.
// Advisory: nothing here touches `canRun` (utils/calibrationCheckpoint.ts). When the only gate is a
// missing scale and these lines name every image it blocks, the generic gate note steps aside.
const checkpoint = computed(() => calibrationCheckpoint(taskDef.value, selectedImages.value))
const showGatingNote = computed(() => !!activeTaskGatingReason.value &&
  !checkpointCoversGate(taskDef.value, selectedImages.value, checkpoint.value))
// Fix opens the editor on the line's FIRST image only. The images sharing a finding can have
// different true calibrations, so writing one form to all of them would overwrite the right values;
// the dialog's own "Fill flagged" / "Copy to selected" are the explicit wide-reaching actions.
const fixing = ref<{ setUid: string; uid: string } | null>(null)
function fixCalibration(line: CheckpointLine) {
  const uid = line.uids[0]
  const set = projectStore.sets.find(s => s.images.some(i => i.uid === uid))
  if (set) fixing.value = { setUid: set.uid, uid }
}

// A `required` param left empty, checked HERE rather than after the run. The server refuses these
// too, but only once the task has been queued and given a pool slot — so the user learned they had
// picked nothing from a log line, minutes later. First message only: the button is one line, and
// fixing the first usually reveals whether the rest matter.
const missingRequiredReason = computed(() =>
  taskDef.value ? (missingRequired(taskDef.value, paramValues.value, selectedImages.value)[0] ?? '') : '')

// run
const canRun = computed(() =>
  props.selectedUids.length > 0 && !!taskDef.value &&
  !activeTaskGatingReason.value && !missingRequiredReason.value && !hiddenChannelsReason.value &&
  !(sweepPlan.value && (sweepPlan.value.error || !sweepPlan.value.runs.length))
)

// After a submit: the form and its draft hold what was sent, less the `oneOff` params. The selected images'
// drafts and the set's lose theirs too: edits typed on one selection and run on another would still wait
// there, and the ids they name are out of date now.
function settleDrafts(def: TaskDef) {
  paramValues.value = afterSubmit(def, paramValues.value)
  saveDraft()
  for (const uid of [...props.selectedUids, setUid.value]) {
    const key = taskDraftKey(projectUid.value, def.fun_name, uid)
    const own = drafts.get(key)
    if (own) drafts.set(key, withoutOneOff(def, own))
  }
}

async function run() {
  if (!canRun.value || !taskDef.value) return

  const def = taskDef.value
  const params = flattenParams(def, runValues.value)
  // a sweep is the same Run, once per value — each run's params differ only in the swept param + name
  const paramSets = sweepPlan.value ? sweepPlan.value.runs.map(r => r.params) : [params]
  const sequential = !!sweepPlan.value && !!def.sweep?.sequential
  // pinned NOW: the question below waits for an answer, and a sequential sweep sends its later runs minutes
  // from now, after the selection may have moved
  const at = pinSweepTarget({
    uids: props.selectedUids, names: props.selectedNames, projectUid: projectUid.value, setUid: setUid.value,
    pool: selectedPool.value, onHpc: onHpc.value, hpcFields: hpcRunFields(def, runChoice.value),
  })
  if (!await confirmTrackEdits(paramSets.map(ps => ({
    funName: def.fun_name, params: ps, projectUid: at.projectUid, imageUids: at.uids })))) return

  // params are persisted server-side on run (per image + set); just remember the last-used function
  rememberTaskFn(props.module, def.task)
  // KEEP the draft, as exactly what was submitted — do not clear it.
  //
  // THE "my params revert to default after I start a task" bug. Clearing it here assumed the
  // server-side record replaces it, but that record is not written synchronously, and starting or
  // finishing a run mutates the project store (`bumpDataVersion`, `refreshImageMeta` in `stores/ws`),
  // which re-fires the watches below and re-runs `initParams`. In that window there was no draft AND
  // no record, so the load answered `{"params":null}` — `{}` after `fetchSavedParams` — and
  // `buildParamValues(def, {})` is every param's spec DEFAULT. The form reset itself, on every task,
  // seconds after the user pressed Run.
  //
  // Writing the submitted values rather than leaving the previous draft: they are the same thing here
  // (the draft is what was just submitted), and being explicit means this stays correct if a future
  // caller transforms params on the way out. It converges with the server record — same values — and
  // the next edit replaces it as before. Only `oneOff` params (a correction's edits) go back to empty:
  // they are applied now, and a second Run would apply them again.
  settleDrafts(def)

  // runs that write into one shared file go one after another; the rest go out together
  if (sequential) runSweepInSequence(paramSets.map(ps => () => dispatch(def, ps, at)))
  else for (const ps of paramSets) dispatch(def, ps, at)
}

// Sends one run (one task per image, or one for a set-scope task) and answers the task ids it created.
function dispatch(def: TaskDef, params: ParamValues, at: SweepTarget): string[] {
  log.info(
    `Submitting "${def.label}" for ${at.uids.length} image(s)`,
    { source: props.module, detail: JSON.stringify(params, null, 2) }
  )

  // Set-scope tasks (def.scope === 'set', e.g. behaviour.hmm) run ONCE over all selected images
  // (the fit/compute spans the set). Send a single task:run carrying the full imageUids vector,
  // with the first image as the representative for status/labelling.
  if (def.scope === 'set') {
    const uids = at.uids
    const rep  = uids[0]
    const repName = at.names[0] ?? rep
    const label = uids.length > 1 ? `${def.label} (${uids.length} images)` : def.label
    const t = taskStore.add({
      module: props.module, label, imageUid: rep, imageName: repName, imageUids: [...uids],
      status: 'queued', taskName: def.task, funName: def.fun_name,
      params: params as Record<string, unknown>, projectUid: at.projectUid,
      pool: at.pool,
    })
    ws.send({
      type: 'task:run', taskId: t.id, funName: def.fun_name, params,
      imageUid: rep, imageUids: uids, projectUid: at.projectUid,
      setUid: at.setUid, poolName: at.pool,
    })
    return [t.id]
  }

  const ids: string[] = []

  for (let i = 0; i < at.uids.length; i++) {
    const uid  = at.uids[i]
    const name = at.names[i] ?? uid

    const t = taskStore.add({
      module:     props.module,
      label:      def.label,
      imageUid:   uid,
      imageName:  name,
      status:     'queued',
      taskName:   def.task,
      funName:    def.fun_name,
      params:     params as Record<string, unknown>,
      projectUid: at.projectUid,
      // what was ASKED for, shown while it waits; the first `task:status` replaces it with the pool
      // the scheduler actually queued it in (an unconfigured name falls back to cpu)
      pool:       at.onHpc ? 'hpc' : at.pool,
    })

    ws.send({
      type:       'task:run',
      taskId:     t.id,
      funName:    def.fun_name,
      params:     params,
      imageUid:   uid,
      projectUid: at.projectUid,
      setUid:     at.setUid,
      poolName:   at.pool,
      ...at.hpcFields,
    })
    ids.push(t.id)
    // Status is driven by the backend: 'running' if a slot was free, 'queued' otherwise.
  }
  return ids
}

const runLabel = computed(() => {
  const n = props.selectedUids.length
  if (n === 0) return 'Select images to run'
  if (activeTaskGatingReason.value) return activeTaskGatingReason.value
  if (missingRequiredReason.value) return missingRequiredReason.value
  if (hiddenChannelsReason.value) return hiddenChannelsReason.value
  if (sweepPlan.value?.error) return sweepPlan.value.error
  // ready: the play icon says "run", so the label is just the count (the tooltip spells it out)
  const k = sweepPlan.value?.runs.length
  return `${k ? `${k}× ` : ''}${n}`
})

// ── Queue after: run this once what is already going on the selection finishes (utils/queueAfter.ts) ──
// Not offered for a sweep (one chain per value is not what the user asked for) or a cluster run (chains
// run on this computer).
const queueAfterGroups = computed<LiveGroup[]>(() =>
  (sweepPlan.value || onHpc.value) ? [] :
    liveGroups(taskStore.tasks, props.selectedUids, projectUid.value))

// ONE control however many functions are live: a picker when there's a choice, and no guess — Queue
// after waits for the run picked. The pick names a run in progress, not a setting, so it isn't persisted.
const queueAfterPick = ref<string | null>(null)
const queueAfterLive = computed(() => queueAfterTarget(queueAfterGroups.value, queueAfterPick.value))

async function queueAfter(live: LiveGroup | null) {
  if (!live || !canRun.value || !taskDef.value) return
  const def = taskDef.value
  const params = flattenParams(def, runValues.value) as Record<string, unknown>
  const at = { projectUid: projectUid.value, imageUids: [...props.selectedUids] }
  if (!await confirmTrackEdits([{ funName: def.fun_name, params, ...at }])) return
  rememberTaskFn(props.module, def.task)
  const template = queueAfterTemplate(live, {
    funName: def.fun_name, label: def.label, scope: def.scope === 'set' ? 'set' : 'image',
    params, pool: selectedPool.value,
  })
  settleDrafts(def)   // as `run()`: keep what was submitted
  log.info(`Queued "${def.label}" after "${live.label}" on ${at.imageUids.length} image(s)`,
           { source: props.module, detail: JSON.stringify(template, null, 2) })
  ws.send({ type: 'chain:run', ...at, template })
}

// ── Cancel all running/queued tasks for this module ────────────────────────
const activeTasks = computed(() =>
  taskStore.forModule(props.module, projectMeta.current?.uid)
    .filter(t => isLiveStatus(t.status))
)

// What the collapsed task list would have shown. Rendered in the toggle bar ONLY while that half is
// hidden — with the list visible it would just restate it — so expanding the runner doesn't mean losing
// track of whether anything is still going.
const hiddenTaskNote = computed(() => {
  if (pane.value !== 'top') return ''
  const running = activeTasks.value.filter(t => hpcShownStatus(t.status, t.hpcStage) === 'running').length
  const queued  = activeTasks.value.length - running
  if (!activeTasks.value.length) return ''
  return queued ? `${running} running · ${queued} queued` : `${running} running`
})

// This panel does NOT own its width — `CollapsiblePanel` (its host, via ModuleLayout's `#right`) does.
// It used to have its own `usePanelResize` + drag handle, which meant two widths and two stacked
// handles on the same edge: dragging the host's handle widened the host while this stayed pinned at
// its own stored 280px, so the content shifted instead of reflowing.
// `CollapsiblePanel`'s header already recorded this as the half-finished consolidation.

// ── Which half is showing — the shared two-half panel primitive (utils/paneExpand.ts) ──
// Vertical space is the scarce one here: a long param list and a busy task list can't both fit, so it is
// one or the other, never a split. Top half = this runner, bottom half = the module's task list.
// The function runner has the panel by default; the task list is one click away through the
// "Last run" line under Run, or the bar above (GUI_LAYOUT_PLAN M4). A `split` stored by the older
// three-state version falls back to the runner.
const { pane, toggle: togglePane } = usePaneExpand('cc-taskrunner-pane-v2')
function showTaskList() { if (pane.value !== 'bottom') togglePane('bottom') }
</script>

<template>
  <aside class="task-runner cc-side-panel" :class="'pane-' + pane">

    <!-- ── Expand one half ── always visible, so whichever half is hidden can be brought back -->
    <PaneExpandBar
      :pane="pane"
      top-label="function runner" bottom-label="task list"
      top-icon="pi-cog" bottom-icon="pi-bars"
      @toggle="togglePane"
    >
      <span v-if="hiddenTaskNote" class="cc-readout"
            v-tooltip.right="'Tasks still running in this module — show the task list to see them'">
        {{ hiddenTaskNote }}
      </span>
      <template #actions><slot name="bar-actions" /></template>
    </PaneExpandBar>

    <!-- ── Empty state (server not ready / JSON parse error) ── -->
    <section v-if="!defs.length" class="runner-section cc-panel-section defs-empty">
      <p class="defs-empty-msg cc-muted">No functions available — the server may still be starting.</p>
      <!-- Called with NO argument on purpose: `onReloadDefs(form?)` treats an argument as form state
           to resolve options against, and `@click="onReloadDefs"` would hand it the PointerEvent. -->
      <button v-if="onReloadDefs" class="cc-btn cc-btn-secondary" @click="() => onReloadDefs?.()">
        <i class="pi pi-refresh" /> Reload
      </button>
    </section>

    <!-- ── Function selector ── -->
    <section v-if="defs.length" class="runner-section cc-panel-section fn-section">
      <!-- the heading row carries what the function IS (Kiwi ref, maturity, report); WHERE it runs
           is its own labelled row below, only when there is a choice — a fixed "local" says nothing. -->
      <div class="cc-panel-heading">
        <h3 class="cc-eyebrow cc-fs-2xs">Function</h3>
        <div v-if="taskDef" class="cc-panel-heading-actions">
          <AddToKiwiButton :kiwi-ref="{ kind: 'task', funName: taskDef.fun_name }" tip="Add this function to Kiwi" />
          <MaturityIndicator :maturity="taskMat" :page="$route.path" />
        </div>
      </div>
      <select
        class="fn-select"
        data-guide="task.fun"
        v-model="selectedTask"
        v-tooltip.bottom="'Select which analysis function to run on the selected images'"
      >
        <template v-if="fnGroups">
          <optgroup v-for="grp in fnGroups" :key="grp.title" :label="grp.title">
            <option
              v-for="d in grp.defs"
              :key="d.task"
              :value="d.task"
              :disabled="!!gatingReasonFor(d)"
              :title="gatingReasonFor(d) || d.purpose || undefined"
            >
              {{ d.label }}{{ gatingReasonFor(d) ? ` — ${gatingReasonFor(d)}` : taskOptionSuffix(d, defs) }}
            </option>
          </optgroup>
        </template>
        <template v-else>
          <option
            v-for="d in defs"
            :key="d.task"
            :value="d.task"
            :disabled="!!gatingReasonFor(d)"
            :title="gatingReasonFor(d) || d.purpose || undefined"
          >
            {{ d.label }}{{ gatingReasonFor(d) ? ` — ${gatingReasonFor(d)}` : taskOptionSuffix(d, defs) }}
          </option>
        </template>
      </select>

      <!-- what it is for, then when it fits: directly under the picker, above the Kiwi/env row. The
           fold is a bare inline toggle (.cc-section-toggle, no band), not
           CollapsibleSection: that one carries panel-rail chrome (a surface bar, its own padding) that
           does not sit inside a padded runner section. A check's finding gets its own row under its
           line, so a long line never shares its width with the finding. -->
      <div v-if="taskDef?.purpose" class="fn-about" data-guide="task.about">
        <p class="fn-purpose cc-muted cc-fs-xs">{{ taskDef.purpose }}</p>
        <template v-if="useLines.length || notLines.length">
          <button class="fn-when-toggle cc-section-toggle cc-eyebrow cc-fs-2xs" data-guide="task.whenToggle"
                  :aria-expanded="whenOpen" @click="whenOpen = !whenOpen"
                  v-tooltip.right="whenOpen ? 'Hide when this task fits' : 'Show when this task fits'">
            <i :class="['pi', whenOpen ? 'pi-chevron-down' : 'pi-chevron-right']" />
            When to use
          </button>
          <div v-if="whenOpen" class="fn-when-body">
            <template v-for="block in [{ head: 'Use when', lines: useLines }, { head: 'Not when', lines: notLines }]"
                      :key="block.head">
              <div v-if="block.lines.length" class="fn-lines">
                <span class="fn-lines-head cc-muted cc-fs-2xs">{{ block.head }}</span>
                <ul class="fn-line-list cc-fs-xs">
                  <li v-for="l in block.lines" :key="l.text">
                    <span class="fn-line-text"><template v-for="(seg, i) in lineSegments(l.text)" :key="i"><template v-if="!seg.to">{{ seg.text }}</template><a v-else class="fn-line-link" href="#" v-tooltip.top="`Open ${seg.to.page}`" @click.prevent="goToTask(seg.to)">{{ seg.text }}</a><span v-if="seg.to && seg.to.page !== seg.text" class="cc-muted"> ({{ seg.to.page }})</span></template></span>
                    <InlineNote v-if="l.severity && l.summary" class="fn-line-check cc-fs-2xs"
                                :short="l.summary" :severity="l.severity" />
                    <span v-else-if="l.summary" class="fn-line-check cc-muted cc-fs-2xs">{{ l.summary }}</span>
                  </li>
                </ul>
              </div>
            </template>
          </div>
        </template>
      </div>

      <!-- pre-run checkpoint: calibration the picked task's maths reads, per finding, with its Fix -->
      <div v-if="checkpoint.length" class="fn-checkpoint">
        <InlineNote v-for="l in checkpoint" :key="l.code" class="cc-fs-xs" severity="warn"
                    :short="l.short" :detail="l.detail">
          <button class="cc-btn cc-btn-ghost cc-btn-dense cc-fs-xs" @click="fixCalibration(l)"
                  v-tooltip.bottom="l.uids.length > 1 ? 'Open size & timing, first of these images' : 'Open size & timing'">Fix</button>
        </InlineNote>
      </div>
      <PhysicalSizeDialog v-if="fixing" :set-uid="fixing.setUid" :focus-uid="fixing.uid"
                          :selected-uids="[]" @close="fixing = null" />

      <div v-if="taskDef && (canHpc || otherEnvs.length)" class="cc-row fn-run-on">
        <span class="cc-muted cc-fs-xs">Run on</span>
        <ChipSelect v-if="canHpc" class="env-switch" variant="segmented" :options="TARGET_OPTIONS"
          :model-value="runChoice.target" aria-label="Where to run" @update:model-value="setTarget" />
        <template v-else>
          <span class="env-badge" v-for="env in otherEnvs" :key="env"
                v-tooltip.right="`Runs in the ${env} environment`">{{ env }}</span>
        </template>
      </div>
      <InlineNote v-if="showGatingNote" class="fn-gating cc-fs-xs" severity="warn"
                  :short="activeTaskGatingReason" detail="Selected images do not carry the axes this task needs" />
      <InlineNote v-if="staleNote" class="fn-gating cc-fs-xs" severity="warn"
                  :short="staleNote.short" :detail="staleNote.detail" />
      <InlineNote v-if="trimmedChannels" class="fn-gating cc-fs-xs" severity="warn"
                  :short="trimmedChannels.short" :detail="trimmedChannels.detail" />
      <div v-if="onHpc && hpcForm" class="hpc-res cc-fs-xs">
        <label v-for="f in hpcFields" :key="f.key" class="hpc-res-cell">
          <span class="hpc-res-head">
            <span class="cc-muted">{{ f.label }}</span>
            <span class="hpc-res-val">{{ formatResource(f.key, hpcValue(f.key)) }}</span>
          </span>
          <input type="range" min="0" :max="hpcStops[f.key].length - 1" step="1" :aria-label="f.label"
                 :value="hpcStops[f.key].indexOf(hpcValue(f.key))"
                 @input="hpcDrag[f.key] = hpcStops[f.key][+($event.target as HTMLInputElement).value]"
                 @change="commitResource(f.key)" :disabled="hpcRuled(f.key)"
                 v-tooltip.bottom="hpcRuled(f.key)
                   ? `${hpcSettings?.site.gpu.cpusPerGpu} per GPU on this cluster (Preferences → HPC)`
                   : `${f.tip}; default ${formatResource(f.key, hpcDefaultsNow?.[f.key] ?? 0)}`" />
        </label>
      </div>
      <div v-if="hpcMemory" class="cc-row hpc-res-foot">
        <InlineNote class="hpc-note hpc-grow" :short="hpcMemory.short" :detail="hpcMemory.detail" :severity="hpcMemory.severity" />
        <button v-if="hpcMemory.suggestGb" class="cc-btn cc-btn-ghost cc-btn-micro" @click="setMemory(hpcMemory.suggestGb)"
                v-tooltip.bottom="'Set memory to the smallest size that fits'">Use {{ hpcMemory.suggestGb }} GB</button>
      </div>
      <div v-if="onHpc && hpcForm" class="cc-row hpc-res-foot">
        <InlineNote class="hpc-note hpc-grow" short="Per image; too small fails, too big queues longer" />
        <button v-if="hpcChanged" class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro" @click="resetResources"
                v-tooltip.bottom="hpcResetTip"><i class="pi pi-undo" /></button>
      </div>
      <InlineNote v-if="onHpc && hpcDestination" class="hpc-note" :icon="hpcDestination.severity ? undefined : 'pi-server'"
                  :short="hpcDestination.short" :detail="hpcDestination.detail" :severity="hpcDestination.severity" />
      <div v-if="hpcEnvNote" class="cc-row hpc-res-foot">
        <InlineNote class="hpc-note hpc-grow" :short="hpcEnvNote.short" :detail="hpcEnvNote.detail" :severity="hpcEnvNote.severity" />
        <button v-if="hpcEnvNote.canInstall" class="cc-btn cc-btn-ghost cc-btn-micro" @click="installClusterEnv"
                v-tooltip.bottom="'Install this version\'s Python environment on the cluster, as a job'">Install on cluster</button>
      </div>
      <p v-if="outputEffectLabel" class="fn-effect cc-muted cc-fs-xs"
         v-tooltip.right="outputEffectTip">
        <i class="pi pi-info-circle" />
        <span>{{ outputEffectLabel }}</span>
      </p>
    </section>

    <!-- ── Parameters ── -->
    <section class="runner-section cc-panel-section params-section" v-if="taskDef">
      <!-- what the form was just filled from, and what could not be filled. Dismissible because it
           describes an action, not a state — and cleared by the first edit. -->
      <p v-if="handoffNote" class="handoff-note cc-fs-xs">
        <i class="pi pi-sliders-h" />
        <span>{{ handoffNote }}</span>
        <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro" v-tooltip.left="'Dismiss'"
                @click="handoffNote = ''"><i class="pi pi-times" /></button>
      </p>
      <!-- Heading + a bare icon-button to zero the form back to spec defaults. The button follows
           the heading on the same row so a user reaching for it does not have to hunt — a common
           ask when a chain node was tuned once and the next run wants a clean slate. -->
      <div class="cc-panel-heading">
        <h3 class="cc-eyebrow cc-fs-2xs">Parameters</h3>
        <div class="cc-panel-heading-actions">
          <button class="cc-btn cc-btn-bare cc-fs-2xs copy-from"
                  v-tooltip.left="'Copy settings from a previous run on another image'"
                  @click="copyOpen = true"><i class="pi pi-copy" /> Copy…</button>
          <select v-if="showUmScale" class="cc-input-2xs um-scale" aria-label="µm slider scale"
                  :value="umScalePicked ?? ''"
                  v-tooltip.bottom="`µm sliders ${umScaleLabel(umScaleShown)} · ${umAutoReason(contextImages)}`"
                  @change="setUmScale(($event.target as HTMLSelectElement).value)">
            <option value="">µm {{ umScaleLabel(umScaleAuto) }} auto</option>
            <option v-for="s in UM_SCALES" :key="s" :value="String(s)">µm {{ umScaleLabel(s) }}</option>
          </select>
          <button class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro"
                  v-tooltip.left="'Reset to defaults'"
                  @click="resetParamsToDefaults"><i class="pi pi-refresh" /></button>
        </div>
      </div>
      <div class="params-list" data-guide="task.params">
        <ParamRenderer
          v-for="p in taskDef.params"
          :key="p.key"
          :param="p"
          :modelValue="paramValues[p.key]"
          @update:modelValue="onParamEdit(p.key, $event)"
          @commit="onParamCommit"
          @update:groupOrder="onGroupOrderEdit"
          :context="paramContext"
        />
      </div>
      <!-- Sweep: run once per value of one param, each run under its own name. Laid out as param rows
           (label above, control below — ParamRenderer's `.param-row`) so it reads as part of the form. -->
      <div v-if="sweepParams.length" class="sweep-block">
        <div class="sweep-row">
          <label class="cc-muted sweep-label" v-tooltip.top="'Run once per value of one parameter'">
            Sweep <i class="pi pi-info-circle sweep-tip" />
          </label>
          <CcToggle aria-label="Sweep" :modelValue="sweep.on" @update:modelValue="setSweep({ on: $event })" />
        </div>
        <template v-if="sweep.on">
          <div class="sweep-row">
            <label class="cc-muted sweep-label">Vary</label>
            <select class="sweep-input" :value="sweep.param" aria-label="Swept parameter"
                    v-tooltip.bottom="'Parameter to vary'"
                    @change="setSweep({ param: ($event.target as HTMLSelectElement).value })">
              <option v-for="p in sweepParams" :key="p.key" :value="p.key">{{ p.label }}</option>
            </select>
          </div>
          <div class="sweep-row">
            <label class="cc-muted sweep-label">Values</label>
            <input type="text" class="sweep-input" v-model="sweepValuesDraft" placeholder="2, 3, 4 or 2:5"
                   aria-label="Values" v-tooltip.bottom="'A list, or a range a:b or a:b:step'"
                   @change="setSweep({ values: sweepValuesDraft })" />
          </div>
          <div class="sweep-row">
            <label class="cc-muted sweep-label">Names</label>
            <input type="text" class="sweep-input" v-model="sweepNamesDraft" aria-label="Run names"
                   v-tooltip.bottom="'{v} is the value, {name} the output name above'"
                   @change="setSweep({ names: sweepNamesDraft })" />
            <p v-if="sweepPlan?.error" class="cc-muted-warn cc-fs-xs">{{ sweepPlan.error }}</p>
            <p v-else-if="sweepSummary" class="cc-muted cc-fs-xs">{{ sweepSummary }}</p>
            <p v-if="sweepPlan?.replaces && !sweepPlan.error" class="cc-muted cc-fs-xs">Replaces runs of the same name</p>
            <p v-if="sweepOnGpu" class="cc-muted-warn cc-fs-xs">GPU: runs one after another</p>
            <p v-else-if="sweepSequential" class="cc-muted cc-fs-xs">Runs one after another</p>
          </div>
        </template>
      </div>
    </section>

    <!-- ── Run + Concurrency ── -->
    <section class="runner-section cc-panel-section run-section">
      <!-- Run and Preview share a row: Preview is the choice Run informs, and as a small ghost icon
           BELOW a full-width primary it was invisible. Same height, so it reads as a peer. -->
      <!-- Short = the problem, the action lives in the tooltip and the button beside it. -->
      <div v-if="runnerDown" class="runner-down cc-muted-warn cc-fs-xs">
        <i class="pi pi-exclamation-triangle" />
        <span v-tooltip.left="'Runs in the backend instead — this one stops if you restart'">Task runner down</span>
        <button class="cc-btn cc-btn-bare cc-fs-xs" @click="startRunner"
                v-tooltip.left="'Start the task runner'">Start</button>
      </div>

      <div class="run-row">
        <button
          class="run-btn cc-btn cc-btn-primary cc-btn-run"
          data-guide="task.run"
          :disabled="!canRun"
          @click="run"
          v-tooltip.left="canRun
            ? `Run '${taskDef?.label}'${sweepPlan?.runs.length ? ` ${sweepPlan.runs.length}×` : ''} on ${selectedUids.length} selected image${selectedUids.length > 1 ? 's' : ''}`
            : (activeTaskGatingReason || 'Select at least one image from the list to enable run')"
        >
          <i class="pi pi-play" />
          {{ runLabel }}
        </button>

        <!-- Preview: run these params on the region viewer is showing, before committing to a full run -->
        <TaskPreviewControls
          :project-uid="projectMeta.current?.uid ?? ''"
          :image-uid="drivingImageUid"
          :value-name="previewValueName(taskDef, previewParams)"
          :fun-name="taskDef?.fun_name ?? ''"
          :params="previewParams"
          :previewable="canPreview"
          :models="compareOptions(taskDef, previewParams)"
          :labels="modelLabels(taskDef)"
          :model-source="modelSource(taskDef)"
          @use-model="m => onParamEdit('models', withModel(paramValues, m).models)"
        />

        <!-- Pool: which queue this run joins, as a peer of Run (same height, end of the row), not a row
             of its own. Changing it is rare, so the chips and the throttle sit in its popover. -->
        <button v-if="pools.length > 0" ref="throttleBtn" class="pool-btn cc-btn cc-btn-ghost"
          :class="{ 'cc-btn-on': throttleOpen }"
          @click="throttleOpen = !throttleOpen"
          v-tooltip.left="`Pool: ${selectedPool} — which queue this run joins, how many run at once`">
          <span class="cc-pool-tag"><i class="pi pi-server" />{{ selectedPool }}</span>
          <i :class="['pi', throttleOpen ? 'pi-chevron-up' : 'pi-chevron-down']" />
        </button>
        <TeleportPopover v-model="throttleOpen" :anchor="throttleBtn" placement="bottom-end">
          <div class="pool-pop">
            <span class="cc-eyebrow cc-fs-2xs">Pool for this run</span>
            <ChipSelect class="pool-chips" v-model="selectedPool" :options="poolOptions" aria-label="Resource pool"
              v-tooltip.bottom="'Which resource pool this run queues in; GPU tasks use the gpu pool'" />
            <PoolThrottle />
          </div>
        </TeleportPopover>
      </div>

      <!-- Queue after: the same run, started when what is already going on these images finishes -->
      <div v-if="queueAfterGroups.length" class="queue-after-row cc-row cc-row-tight">
        <button class="cc-btn cc-btn-ghost cc-fs-xs queue-after-btn"
          :disabled="!canRun || !queueAfterLive"
          @click="queueAfter(queueAfterLive)"
          v-tooltip.left="queueAfterLive ? `Run on the selected images once ${queueAfterLive.label} finishes`
                                         : 'Select the running task to wait for'">
          <i class="pi pi-forward" />
          {{ queueAfterLabel(queueAfterGroups) }}
        </button>
        <select v-if="queueAfterGroups.length > 1" class="queue-after-pick cc-fs-xs"
          :value="queueAfterLive?.funName ?? ''" @change="queueAfterPick = ($event.target as HTMLSelectElement).value"
          v-tooltip.bottom="'Which running task to wait for'">
          <option value="" disabled>Wait for…</option>
          <option v-for="g in queueAfterGroups" :key="g.funName" :value="g.funName">{{ g.label }}</option>
        </select>
      </div>

      <!-- what the hidden task list would say; its "Tasks" link switches the panel to it -->
      <TaskSummaryLine :module="module" @show="showTaskList" />
    </section>

    <!-- ── Task list ── (its heading + the two list-wide actions belong to TaskList itself, so the
         other host of this list — BatchMoviesPanel — gets them too) -->
    <section class="runner-section cc-panel-section tasks-section" data-guide="task.list">
      <div class="tasks-scroll">
        <TaskList :module="module" />
      </div>
    </section>

    <CopyFunParamsModal v-if="copyOpen && taskDef && projectUid && setUid"
      :projectUid="projectUid" :setUid="setUid"
      :fun="taskDef.fun_name" :funLabel="taskDef.label"
      :currentImageUid="drivingImageUid"
      @pick="onCopyPick" @close="copyOpen = false" />

  </aside>
</template>

<style scoped>
.handoff-note {
  display: flex; align-items: center; gap: 0.4rem;
  margin: 0 0 0.5rem; padding: 0.3rem 0.45rem;
  border-radius: var(--cc-radius-sm);
  background: var(--cc-surface-2); color: var(--cc-text-dim);
}
.handoff-note span { flex: 1; }
/* Heading, Copy…, µm scale and Reset share one row at the panel's default width */
.copy-from { padding-inline: var(--cc-space-2xs); }
.params-section .cc-panel-heading-actions { min-width: 0; }
.um-scale { width: auto; min-width: 0; }
.task-runner {
  /* + .cc-side-panel: fills the host panel, which owns the width — see the note by the `pane` setup */
  overflow: hidden;
  position: relative;
}


/* Which half is showing is one CSS concern, not a guard on every element: each half-member is a direct
   `.runner-section` child of the panel, so two rules cover both halves — including a section added later,
   which per-element guards would miss. Same mechanism as BatchMoviesPanel; `display:none` either way. */
.task-runner.pane-bottom > .runner-section:not(.tasks-section) { display: none; }
.task-runner.pane-top    > .tasks-section                      { display: none; }

/* each `.runner-section` is a `.cc-panel-section` (style.css): padding + divider come from there */

.tasks-section {
  flex: 1;
  min-height: 0;
  display: flex;
  flex-direction: column;
  border-bottom: none;
  overflow: hidden;
  /* padding-bottom handled by tasks-scroll so items flush with edge */
  padding-bottom: 0;
}

.tasks-scroll {
  flex: 1;
  min-height: 0;
  overflow-y: auto;
  padding-bottom: 0.5rem;
}

/* pool: a ghost peer at the end of the Run row; `stretch` matches Run's height like the preview buttons */
.pool-btn { flex: 0 0 auto; align-self: stretch; height: auto; gap: 0.3rem; padding-inline: 0.55rem; }   /* + .cc-pool-tag inside */
.pool-pop { display: flex; flex-direction: column; gap: 0.5rem; }


/* function selector */
/* The other section that gives way on a short panel: once the params are down to nothing, a tall
   Function section (the purpose, the When-to-use lists, the HPC rows) scrolls rather than pushing Run
   past the panel's clipped bottom. The params still shrink first — they have no height of their own. */
.fn-section { flex-shrink: 1; min-height: 0; overflow-y: auto; }
.fn-select {
  width: 100%;
  border-radius: var(--cc-radius-sm);
  padding: 0.35rem 1.4rem 0.35rem 0.5rem;
  cursor: pointer;
}
.fn-select:focus { outline: 1px solid var(--cc-accent); }

.defs-empty { display: flex; flex-direction: column; align-items: flex-start; gap: 0.6rem; }
.defs-empty-msg { margin: 0; }   /* + .cc-muted (was undefined --cc-text-muted) */

.fn-run-on { margin-top: 0.3rem; }
.fn-gating { margin-top: 0.3rem; }
.fn-effect {
  display: flex;
  align-items: center;
  gap: 0.3rem;
  margin: 0.3rem 0 0;
}
.fn-effect .pi { font-size: var(--cc-fs-2xs); }
.fn-about { margin-top: 0.3rem; min-width: 0; }
.fn-checkpoint { display: flex; flex-direction: column; gap: var(--cc-space-3xs); margin-top: var(--cc-space-2xs); min-width: 0; }
.fn-purpose { margin: 0; overflow-wrap: anywhere; }
/* + cc-section-toggle (row) + cc-eyebrow (label tier); only the inset is ours */
.fn-when-toggle { padding: 0.3rem 0 0.1rem; }
/* the same indented rule as ParamRenderer's .group-section-body */
.fn-when-body {
  padding-left: 0.4rem;
  border-left: 2px solid var(--cc-accent-soft);
  margin-left: 0.1rem;
}
.fn-lines + .fn-lines { margin-top: 0.3rem; }
.fn-lines-head { display: block; }
.fn-line-list { margin: 0.1rem 0 0; padding-left: 0.9rem; line-height: 1.35; }
.fn-line-list li { min-width: 0; overflow-wrap: anywhere; }
.fn-line-list li + li { margin-top: 0.1rem; }
.fn-line-text { display: block; }
.fn-line-link { color: var(--cc-accent); text-decoration: none; }
.fn-line-link:hover { text-decoration: underline; }
.fn-line-check { display: flex; margin-top: 0.05rem; }
.runner-down {
  display: flex;
  align-items: center;
  gap: 0.35rem;
  margin-bottom: 0.35rem;
}

.env-badge {
  font-size: var(--cc-fs-2xs);
  font-weight: 600;
  text-transform: uppercase;
  padding: 0.1rem 0.4rem;
  border-radius: var(--cc-radius-xs);
  background: var(--cc-surface-2);
  color: var(--cc-text-dim);
  border: 1px solid var(--cc-border);
}

.hpc-res {
  display: grid;
  grid-template-columns: 1fr 1fr;
  gap: 0.35rem 1rem;
  margin-top: 0.4rem;
  max-width: 22rem;
}
.hpc-res input[type="range"] { width: 100%; min-width: 0; }
.hpc-res-cell { display: flex; flex-direction: column; gap: 0.1rem; min-width: 0; }
.hpc-res-head { display: flex; justify-content: space-between; gap: 0.4rem; }
.hpc-res-val { font-family: var(--cc-mono); }
.hpc-res-foot { margin-top: 0.35rem; max-width: 22rem; align-items: flex-start; }
.hpc-grow { flex: 1; min-width: 0; }
/* the same shape as a param advisory (ParamRenderer `.param-advisory`): the panel's text size, icon on the first line */
.hpc-note { display: flex; align-items: flex-start; margin-top: 0.35rem; }
.hpc-res-foot .hpc-note { margin-top: 0; }

/* params */
/* The params have the runner's space to themselves (the task list is never beside them), so they grow
   to fill it — and are also the first section to give way when the panel is short (a small window, or
   the Next footer under the runner): it already scrolls, so shrinking it keeps Run in view. The Function
   section (`.fn-section`) gives way after it. */
.params-section {
  overflow-y: auto;
  flex: 1;
  min-height: 0;
}
.params-list { display: flex; flex-direction: column; }
/* mirrors ParamRenderer's `.param-row` / `.param-label` so the sweep reads as more params */
.sweep-block { border-top: 1px solid var(--cc-border); }
.sweep-row { display: flex; flex-direction: column; gap: 0.35rem; padding: 0.5rem 0;
             border-bottom: 1px solid var(--cc-border); }
.sweep-row:last-child { border-bottom: none; }
.sweep-label { font-weight: 500; display: flex; align-items: center; gap: 0.3rem; cursor: default; }
.sweep-tip { font-size: var(--cc-fs-2xs); opacity: 0.6; }
.sweep-input { width: 100%; }

/* run */
.run-section { flex-shrink: 0; }
/* Run + Preview on one line. `stretch` is what makes the preview buttons match Run's height without
   either side hardcoding a number — so a change to Run's padding can't silently desync them. */
.run-row { display: flex; align-items: stretch; gap: 0.4rem; flex-wrap: wrap; }
.run-btn { flex: 1 1 auto; width: auto; min-width: 0; }
.queue-after-row { margin-top: 0.3rem; flex-wrap: nowrap; }
.queue-after-btn { flex: 1 1 auto; justify-content: center; }
.queue-after-pick { flex: 1 1 0; min-width: 0; }
</style>
