<!--
  Renders a single parameter from a TaskDef params array.
  The parent owns the values object and passes it as modelValue.
  Supports nested section (collapsible box) with recursive rendering.
-->
<script setup lang="ts">
import { calibratedPixelSizesUm } from '../utils/physicalSize'
import { autoTimeScale } from './timeParams'
import { isUmParam, isUnitParam, umSliderRange, formUmScale, badLength, scaledDefault, umScaleLabel } from './umRange'
import { useFieldDraft } from '../composables/useFieldDraft'
import { usePopTreeRefresh } from '../composables/usePopTreeRefresh'
import { computed, ref, watch, onUnmounted, onDeactivated } from 'vue'
import type { ParamDef, ParamValues } from './types'
import { useProjectStore, type CciaImage } from '../stores/project'
import { SEVERITY } from '../lib/severity'
import { paramAdvisor, type ParamAdvisor, type ParamAdvisory, type AdvisorContext,
         type AdvisorParam, advisoryReloadKey } from './paramAdvisors'
import { debouncedLatest, latestRun } from '../utils/debouncedLatest'
import { requestEnvInstall, onSystemEnvsChanged } from '../utils/systemEnvs'
import { useLogStore } from '../stores/log'
import InlineNote from '../components/InlineNote.vue'
import SuggestInput from '../components/SuggestInput.vue'
import { selectedOptionHelp, selectedOptionValue } from '../utils/optionHelp'
import { spanAnchorRate, withDurationLabels } from '../utils/frameDuration'
import { autoValueName, preselectVersion, valueNameOptions, paramApplies,
         resolveParamTip,
         scopeValueName, scopeValueNames, siblingKeyOfType, popReloadSources, colsReloadSources, valueNameAutoPickSources, versionsReloadSources, popChipValues, groupOrderKeys, newEntryDefaults, sharedChannels, scaledParamDefault, clampToSpec } from './paramValues'
import { useViewerStore } from '../stores/viewer'
import { useSettingsStore } from '../stores/settings'
import { openViewerWindow } from '../utils/viewerWindow'
import { cropPickFromValue } from '../utils/viewer/cropPick'
import { profileStorage } from '../utils/profileStorage'
import { groupPopulations, singlePopType, filterGroupRuns, type PopGroupDef, type RawGroup } from '../utils/popGroups'
import { usePopRunFilter } from '../utils/popRuns'
import { singlePopOptions, prospectivePopGroups, type ProspectivePop } from '../utils/chainProspective'
import SearchSelect from '../components/SearchSelect.vue'
import { popPickGroups } from '../utils/searchSelect'
import { measureGroups, isTrackPopType, isDefaultObsMeasure } from '../utils/measureGroups'
import { cellMeasureLabel, rawNameTip } from '../utils/cellMeasureLabel'
import { boutGroup, popFractionGroup } from '../utils/trackAxis'
import { channelLabel, channelColumnName, migrateColumnSelection } from '../utils/channelNames'
import { consumerField, type ValueNameNamespace } from '../utils/taskOutput'
import ChipSelect, { type ChipOption } from '../components/ChipSelect.vue'
import ChipInput from '../components/ChipInput.vue'
import { parseChips, joinChips } from '../utils/chipInput'
import { asRoleMap, setChannelRole } from '../utils/channelRoles'
import { fetchVersions, versionChipOptions, VERSION_LATEST_CHIP } from '../utils/versions'
import ParamFigure from '../components/ParamFigure.vue'
import { paramVisColumns, uniformWarning } from './paramVis'
import { paramFigure } from './paramFigures'
import CcToggle from '../components/CcToggle.vue'
import FileBrowser from '../components/FileBrowser.vue'
import VaultModelSelect from '../components/VaultModelSelect.vue'
import VaultNameInput from '../components/VaultNameInput.vue'
import { vaultKindForSource } from '../utils/modelVaultKinds'
import { getJson } from '../utils/api'

type GroupValues = Record<string, ParamValues>

export interface ParamContext {
  images: CciaImage[]
  projectUid?: string        // popSelection: needed to query the gating pop tree
  values?: ParamValues       // sibling param values (popSelection reads valueName)
  params?: ParamDef[]        // the WHOLE task's params, so a widget can find a sibling by TYPE rather
                             // than by a hardcoded key. See `scopeValueName` in paramValues.ts —
                             // resolving by name silently scoped two specs to the wrong segmentation.
  funName?: string           // the task (`TaskDef.fun_name`) — backend param advisories are keyed on it
  extraValueNames?: string[] // valueNameSelection: value_names not (yet) on disk — e.g. the output
                             // of an upstream whiteboard node ("driftCorrected") that only exists once
                             // the chain runs. Merged into the option list so it can be selected.
  extraPops?: ProspectivePop[] // popSelection: populations upstream chain steps will make (a gate
                               // step's gates, tracking's `/_tracked`) — offered beside the image's
  keepChosenNames?: boolean    // valueNameSelection: never replace a chosen name (the chain editor —
                               // the node's name is the plan; see `autoValueName`)
  umScale?: number             // a `unit` param's slider factor (`tasks/umRange.ts`); absent = auto
                               // from the finest selected pixel size
}

const props = defineProps<{
  param: ParamDef
  modelValue: unknown
  context?: ParamContext
}>()

const emit = defineEmits<{
  (e: 'update:modelValue', v: unknown): void
  // A `valueNameInput` the user has FINISHED entering — blur, or picking a suggestion (SuggestInput
  // dispatches a native `change` on accept). Deliberately NOT `update:modelValue`, which fires per
  // keystroke: reloading the form from a half-typed name would swap every other field while the user
  // is still deciding, and typing "Tcell2" passes through "Tcell" on the way.
  (e: 'commit', key: string, v: unknown): void
  // Which entries of a repeatable group run, and in what order — a SIBLING key (`<groupKey>Order`),
  // not this param's own value, so it cannot go through `update:modelValue`. Bubbled to the form
  // like `commit` is, because a repeatable group can sit inside a section and the renderer recurses.
  (e: 'update:groupOrder', key: string, v: string[]): void
}>()

// Three ways a param can not apply, and they are deliberately separate:
//   `hidden`         — the SERVER ruled it out, from something only it can see (the file you picked
//                       is an XML export, which has no columns). Set by `_inject_dynamic_options!`.
//   `showIf`         — the SPEC ruled it out, from the form alone (`{ "mode": "attach" }`).
//   `requires.axes`  — the SPEC ruled it out, from the IMAGE alone (temporal window on a static
//                       image). Same shape as `TaskDef.requires` — `paramValues.paramAppliesToImages`.
// Any one true means it renders nowhere rather than sitting there empty and looking broken. The
// server-side twin filters these out of the effective run in `params_for_image`, so the handler's
// `get(params, key, default)` returns the "off" default.
// A section with every child ruled out counts as not applicable too — `paramApplies` recurses.
const notApplicable = computed(() =>
  !paramApplies(props.param, props.context?.values, props.context?.images))

// Which tip text to actually show. A plain `tip: "..."` is a constant; a `tips: [{text, requires}]`
// array picks by image axes (first match wins). Callers still bind `v-tooltip.*` on the resolved
// value — no per-widget branching, and no Vue file "sniffing" image axes for a string swap.
const shownTip = computed(() => resolveParamTip(props.param, props.context?.images))

// imageSelection — any image of the open project, "Set / image" so two sets' "img-1" stay apart
const projectStore = useProjectStore()
const projectImageOptions = computed(() => props.param.type !== 'imageSelection' ? [] :
  projectStore.sets.flatMap(s => s.images.map(i => ({ uid: i.uid, label: `${s.name} / ${i.name}` }))))
// setSelection — a set of the open project; '' = the image's own set
const projectSetOptions = computed(() => props.param.type !== 'setSelection' ? [] :
  projectStore.sets.map(s => ({ uid: s.uid, label: s.name })))
// a select listing a model vault gets origin headings + the vault's View toggles (VaultModelSelect);
// a name box over one gets the same scope + toggles on its suggestions (VaultNameInput)
const vaultKind = computed(() => vaultKindForSource(props.param.optionsFrom))

// section (collapsible box) state
const sectionOpen = ref(!props.param.collapsed)

// dirPath: the folder picker modal. Opened per param row, so each destination field owns its own.
const showDirBrowser = ref(false)
const showFileBrowser = ref(false)
// teleported to <body> (below), so it would outlive a page hidden under <KeepAlive> — close it
onDeactivated(() => { showDirBrowser.value = false; showFileBrowser.value = false })


const val = computed({
  // no value (a chain node's µm param, which the server fills per image): its default at this scale
  get: () => props.modelValue ?? scaledParamDefault(props.param, umScale.value),
  set: (v) => emit('update:modelValue', v),
})

// int/float slider range. A `unit` param's range follows the image scale (`umRange.ts`), and a typed
// value outside it is kept — the slider just sits at its end.
const umParam = computed(() => isUmParam(props.param))
// any unit role (µm, min, µm/min): a typed value past the slider is kept, only its sign is checked
const unitParam = computed(() => isUnitParam(props.param))
const umScale = computed(() => formUmScale(props.context))
// a duration's span follows the selected images' frame interval instead (`timeParams.ts`)
const sliderRange = computed(() => umSliderRange(props.param,
  props.param.unit === 'min' ? autoTimeScale(props.context?.images) : umScale.value))
// A µm value sitting at its scaled default says where it came from (the form fills it: `scaledDefault`)
// Every int/float gets the box (a slider alone can't land on 0.32 with a 0.05 step). A plain number's
// `min`/`max` ARE bounds (`_validate_range`), so a typed value is clamped into them and the tip says so.
const numTip = computed(() => {
  const p = props.param
  if (!unitParam.value) {
    return p.min !== undefined && p.max !== undefined ? `Range ${p.min}–${p.max}` : 'Type a value'
  }
  if (!umParam.value) return 'Type a value outside the slider range'
  const d = p.default
  if (umScale.value === 1 || typeof d !== 'number' || val.value !== scaledDefault(props.param, d, umScale.value)) {
    return 'Type a value outside the slider range'
  }
  return `Default ${d} at µm ${umScaleLabel(umScale.value)}`
})
const numDraft = useFieldDraft(() => val.value as number | undefined)
function commitNumber() {
  // an int is rounded, not truncated: parseInt cut a typed `2.7` to 2
  const f = parseFloat(numDraft.value)
  const n = props.param.type === 'int' ? Math.round(f) : f
  if (Number.isFinite(n) && !(unitParam.value && badLength(props.param, n))) {
    val.value = clampToSpec(props.param, n)
  }
  // resync: a clamp to the value already held, or a refused entry, does not move `val`
  numDraft.value = String(val.value ?? '')
}

// valueNameSelection: intersection of available names across selected images.
// Which field is used depends on param.field:
//   'labels'   → img.labels keys  (segmentation label sets)
//   'filepath' or absent → img.filepaths keys  (image versions)
// `field` names a CciaImage field (stores/project.ts): 'filepaths' (image versions, the default),
// 'labels' (segmentation label sets), 'spatialGraphs'. See `VALUE_NAME_FIELDS` in paramValues.ts —
// an unrecognised name used to degrade silently, and the suite now rejects one.

// Which image field the NAME LIST comes from. A `valueNameSelection` says so directly (`field`); a
// `valueNameInput` says which namespace it writes into and the field follows from that, so a spec
// never states the same thing twice. `null` = a namespace with no image-payload field yet (clusters,
// stats, models, obsCols) — the input still works, it just offers no suggestions. See
// docs/todo/VALUE_NAME_INPUT_PLAN.md → Phase 3.
// THREE-valued, and the difference matters. `undefined` means image VERSIONS — most task JSON omits
// `field`, so that is the common case — while `null` means there is genuinely no source, which only a
// `valueNameInput` whose namespace has no image field can be. Collapsing the two emptied the version
// picker on six specs; `valueNameOptions` is where that distinction is now enforced and tested.
const nameSourceField = computed<string | null | undefined>(() =>
  props.param.type === 'valueNameInput'
    ? consumerField(props.param.namespace as ValueNameNamespace)
    : props.param.field)

// A GLOBAL namespace has no image to read from — `models` is the vault, shared across projects — so
// its suggestions ride the spec's OPTIONS, injected by the definitions route the same way the coastal
// model picker's are. `null` field + no options = a plain input, which is the honest fallback for a
// namespace nothing can enumerate yet.
const globalNameOptions = computed<string[]>(() =>
  props.param.type === 'valueNameInput' && nameSourceField.value === null
    ? (props.param.options ?? []).map(o => String(o.value)).filter(Boolean)
    : [])

const availableValueNames = computed(() => valueNameOptions(
  props.context?.images ?? [],
  nameSourceField.value,
  // chain-propagated names (an upstream node's output, not on disk yet) + a GLOBAL namespace's
  // injected spec options, which is how `models` gets its list without an image to read from
  [...globalNameOptions.value, ...(props.context?.extraValueNames ?? [])]))

// When images change, auto-select an appropriate value name (`autoValueName`: the active version for
// image versions, the first option otherwise; a chosen name is kept while valid or while nothing is
// offered). Keyed on the image uids and the option list, not the `images` array: the chain editor
// rebuilds that array on every param write, so watching it by reference re-fired after each emit.
watch(valueNameAutoPickSources(() => props.context, () => availableValueNames.value, () => props.modelValue),
  () => {
    if (props.param.type !== 'valueNameSelection') return
    const images = props.context?.images
    if (!images || images.length === 0) return
    const pick = autoValueName(props.modelValue, props.param.default, availableValueNames.value,
                               props.param.field, preselectVersion(props.param, images),
                               props.context?.keepChosenNames === true)
    if (pick !== null) emit('update:modelValue', pick)
  }, { immediate: true })

// ── P6 — Inner-version chip strip (docs/todo/VN_VERSIONING_PLAN.md → P6) ─────────
// The `valueNameSelection` widget offers a value_name; this chip strip offers the *inner* version
// (`v1`/`v2`/…) that value_name resolves to on disk. Union across the selected images (same as the
// chain-designer picker P3 uses, backed by `GET /api/versions`). Empty when a value_name has fewer
// than two versions — the strip hides. Selecting a `vN` writes `params.version = "vN"`; picking
// `_latest` writes `null` (the chain reader + task reader treat both the same as "follow _latest").
// The write goes to a WELL-KNOWN key (`version`) — the same one the P3 chain node uses — so a
// module-page task launch and a chain-node run drive the same task reader through one convention.
const availableVersions = ref<string[]>([])
// latest-wins: a late reply must not offer the previous selection's versions. A failure (no versions
// endpoint) hides the strip silently.
const versionsLoader = latestRun<Parameters<typeof fetchVersions>[0]>(async (q, isCurrent, signal) => {
  const r = await fetchVersions(q, signal)
  if (isCurrent()) availableVersions.value = r.versions
}, () => { availableVersions.value = [] })
function reloadVersions() {
  const none = () => { versionsLoader.cancel(); availableVersions.value = [] }
  if (props.param.type !== 'valueNameSelection') return none()
  const projectUid = props.context?.projectUid
  const imageUids = (props.context?.images ?? []).map(i => i.uid).filter(Boolean)
  const valueName = typeof val.value === 'string' ? val.value : ''
  if (!projectUid || imageUids.length === 0 || !valueName) return none()
  void versionsLoader.run({ projectUid, imageUids, valueName })
}
// Re-fetch when the value_name selection, the image set, or the project changes — and on nothing else:
// separate sources (`versionsReloadSources`), so an unrelated param write doesn't refetch.
watch(versionsReloadSources(() => props.context, () => val.value), () => { reloadVersions() }, { immediate: true })
const versionChips = computed(() => versionChipOptions(availableVersions.value))
// Read current pin off the sibling `version` key (well-known, matches P3). A missing/absent value
// ⇒ `_latest` chip highlighted; a `vN` string ⇒ that chip. The chip's INTERNAL value uses the
// sentinel `_latest` (ChipSelect options are typed `string`), and we translate at the boundary:
// `_latest` chip → `null` in `params.version`. Backend + chain reader treat null == missing.
const currentVersionPin = computed<string>(() => {
  const v = props.context?.values?.version
  return typeof v === 'string' && v ? v : VERSION_LATEST_CHIP
})
function setVersionPin(v: string) {
  emit('commit', 'version', v === VERSION_LATEST_CHIP ? null : v)
}

// channelSelection: intersection of channel names across selected images
const availableChannels = computed(() => sharedChannels(props.context?.images))

// imagePicker — a task param whose value is a spatial selection on ONE image (v1: `box3d` for crop).
// Drawn ON THE VIEWER: Draw opens the viewer window on image[0] at the version the task will read
// (the sibling valueNameSelection) and asks it for a crop area through `viewerStore.cropPick`
// (`utils/viewer/cropPick.ts`); the viewer's Use answers with the task's box. A task that runs
// against N images uses the same box for all of them.
const viewerStore = useViewerStore()
const settingsStore = useSettingsStore()
// `cc.cropSquare`: the Square choice carries to the next crop — per person, so profile storage.
const K_CROP_SQUARE = 'cc.cropSquare'
const pickerRequestId = ref<string | null>(null)
const pickerWaiting = computed(() => {
  const p = viewerStore.cropPick
  return !!pickerRequestId.value && p?.requestId === pickerRequestId.value && p.status === 'drawing'
})
function openPickerOnViewer() {
  const img = pickerImage.value, projectUid = props.context?.projectUid
  if (!img || !projectUid) return
  const id = `${img.uid}:${Date.now()}`
  pickerRequestId.value = id
  // the viewer shows the version the task reads — the box is in that version's pixels
  settingsStore.setImageVersion(img.uid, pickerValueName.value)
  viewerStore.setCropPick(cropPickFromValue(id, img.uid, pickerValueName.value,
    val.value as Record<string, number> | null, profileStorage.getItem(K_CROP_SQUARE) === 'true'))
  openViewerWindow({ projectUid, imageUid: img.uid, valueName: pickerValueName.value })
}
watch(() => viewerStore.cropPick, p => {
  const id = pickerRequestId.value
  if (!id) return
  if (!p || p.requestId !== id) { pickerRequestId.value = null; return }   // cancelled / superseded
  if (p.status !== 'done' || !p.result) return
  val.value = p.result
  profileStorage.setItem(K_CROP_SQUARE, String(p.square))
  pickerRequestId.value = null
  viewerStore.setCropPick(null)
})
function cancelPicker() {
  if (pickerWaiting.value) viewerStore.setCropPick(null)
  pickerRequestId.value = null
}
onUnmounted(cancelPicker)
const pickerImage = computed(() => props.context?.images?.[0])
const pickerValueName = computed(() => {
  const vnKey = siblingKeyOfType(props.context?.params, 'valueNameSelection')
  const vn = vnKey ? props.context?.values?.[vnKey] : undefined
  return typeof vn === 'string' && vn ? vn : 'default'
})
const pickerExtra = computed(() => Math.max(0, (props.context?.images?.length ?? 0) - 1))
const pickerCanDraw = computed(() =>
  props.param.type === 'imagePicker' && !!pickerImage.value && !!props.context?.projectUid)
const pickerSummary = computed(() => {
  if (props.param.type !== 'imagePicker') return ''
  const v = val.value as Record<string, number> | null | undefined
  if (!v || typeof v !== 'object') return 'not set'
  const w = (v.x1 ?? 0) - (v.x0 ?? 0)
  const h = (v.y1 ?? 0) - (v.y0 ?? 0)
  const parts = [`${w}×${h} px`]
  if ((v.z0 ?? -1) >= 0 && (v.z1 ?? -1) >= 0) parts.push(`z:${v.z0}–${v.z1 - 1}`)
  if ((v.t0 ?? -1) >= 0 && (v.t1 ?? -1) >= 0) parts.push(`t:${v.t0}–${v.t1 - 1}`)
  return parts.join(', ')
})

// popSelection — two modes:
//  • single (default): a dropdown of ONE pop tree's populations for ONE segmentation (the sibling
//    `valueName`), plus "NONE (whole segmentation)" — the map named by the single `accepts` token
//    (`singlePopType`; `live` → the flow gates). Used by e.g. tracking.bayesianTracking.
//  • multi / acrossSegmentations: a chip multi-select listing populations from EVERY segmentation,
//    each value prefixed with its value_name ("A/_tracked", "B/_tracked", …). `pop_df` pools these
//    (the prefix names the segmentation), so behaviour/HMM fits tracked A, B, C across images at once.
//    Source: /api/plots/populations (popType=live) — the same cross-segmentation picker the summary
//    canvas uses, which injects the DERIVED `/_tracked` pop (track_id>0, not stored in a gating file)
//    alongside the stored gates. The flat pop tree endpoint would miss `_tracked`.
interface PopNode { name: string; children?: PopNode[]; transient?: boolean }
const popOptions = ref<{ label: string; value: string }[]>([{ label: 'NONE (whole segmentation)', value: 'NONE' }])
// grouped chip list (Decision 14): [{ title: "Cells · Gated", opts: [...] }]. Legacy/ungrouped
// callers get a single untitled group. `popMultiOptions` is the flat union, for the count guard.
const popMultiGroups = ref<PopGroupDef[]>([])
const popMultiOptions = computed(() => popMultiGroupsShown.value.flatMap(g => g.opts))

const popAcross = computed(() => props.param.type === 'popSelection'
  && (props.param.multiple === true || props.param.acrossSegmentations === true))

function flattenPopTree(nodes: PopNode[] | undefined, parent: string, out: string[]) {
  for (const n of nodes ?? []) {
    if (n.transient) continue                // the viewer's pick selection: not saved, no run can read it
    const path = parent === '' ? `/${n.name}` : `${parent}/${n.name}`
    out.push(path)
    flattenPopTree(n.children, path, out)
  }
}

async function fetchPopPaths(img: CciaImage, projectUid: string, vn: string, popType: string,
                             signal?: AbortSignal): Promise<string[] | null> {
  try {
    const d = await getJson<{ tree?: { populations?: PopNode[] } }>('/api/gating/pop-tree',
      { query: { projectUid, imageUid: img.uid, valueName: vn, popType }, signal })
    const paths: string[] = []
    flattenPopTree(d?.tree?.populations, '', paths)
    return paths
  } catch { return null }
}

interface PopGroup { valueName: string; populations: { path: string; name: string; colour?: string; popType?: string; granularity?: string; category?: string }[] }

// `inPlace`: the same image and segmentation read again — the list stays up until a reply replaces it
async function readPops(inPlace: boolean, isCurrent: () => boolean, signal: AbortSignal) {
  if (props.param.type !== 'popSelection') return
  const img = props.context?.images?.[0]
  const projectUid = props.context?.projectUid
  // accepts (explicit pop_type allow-list, Decision 14) is what every built-in declares; the backend
  // resolves the sources + cell/track tagging + existence-checked roots server-side. popScope
  // (cells|tracks) is the legacy shim over it, kept for user custom modules. popType is the raw path.
  const accepts = props.param.accepts
  const popScope = props.param.popScope
  const popType = singlePopType(props.param)
  if (popAcross.value) {
    // populations across every segmentation, value_name-prefixed (incl. the derived /_tracked),
    // grouped by "<granularity> · <category>" (the tags the backend now sends).
    if (!inPlace) popMultiGroups.value = []
    if (!img || !projectUid) return
    try {
      const query: Record<string, string> = { projectUid, imageUid: img.uid }
      let structured = true
      if (accepts && accepts.length) {
        query.accepts = accepts.join(',')
      } else if (popScope) {
        query.popScope = popScope
        if (props.param.includeClusters === false) query.includeClusters = 'false'
      } else {
        query.popType = popType; structured = false
      }
      const groups = await getJson<PopGroup[]>('/api/plots/populations', { query, signal }) ?? []
      if (!isCurrent()) return
      if (structured) {
        // accepts / popScope: backend tags each pop (granularity/category) AND returns existence-checked
        // roots (all-cells "/" for cells, the guarded "/_tracked" for tracks) — group them under headers.
        popMultiGroups.value = groupPopulations(groups as RawGroup[])
      } else {
        // legacy popType path: fabricate the whole-segmentation root client-side, one untitled group.
        const opts: { label: string; value: string }[] = []
        for (const g of groups) {
          if (props.param.includeRoot) opts.push({ label: `${g.valueName} · all`, value: `${g.valueName}/` })
          for (const p of g.populations) opts.push({ label: `${g.valueName}${p.path}`, value: `${g.valueName}${p.path}` })
        }
        popMultiGroups.value = opts.length ? [{ title: '', opts }] : []
      }
    } catch { /* gating may not exist yet */ }
    return
  }
  // single mode — scoped to the sibling segmentation, found by TYPE (a spec may call it anything)
  const valueName = scopeValueName(props.context?.params, props.context?.values,
                                   Object.keys(img?.labels ?? {}))
  if (!inPlace) popOptions.value = [{ label: 'NONE (whole segmentation)', value: 'NONE' }]
  if (!img || !projectUid) return
  const paths = await fetchPopPaths(img, projectUid, valueName, popType, signal)
  if (!isCurrent() || !paths) return
  popOptions.value = [{ label: 'NONE (whole segmentation)', value: 'NONE' }, ...paths.map(p => ({ label: p, value: p }))]
}
// latest-wins: an image or segmentation switch whose earlier reply lands last must not list the
// previous image's populations
const popsLoader = latestRun<boolean>((inPlace, isCurrent, signal) => readPops(inPlace, isCurrent, signal))
function loadPops() { void popsLoader.run(false) }
// The image's populations + what upstream chain steps will make + the saved value(s) — so a chain
// run on images not gated yet still shows (and keeps) the population it was built with.
const popOptionsShown = computed(() => singlePopOptions(popOptions.value, props.context?.extraPops ?? [],
  scopeValueName(props.context?.params, props.context?.values, Object.keys(props.context?.images?.[0]?.labels ?? {})),
  val.value === 'NONE' ? null : val.value))
// …as the tree every population dropdown is (`popPickGroups`): the image's populations indented under
// NONE; what upstream steps will make, and a saved value not on this image, after them by full name
const popPickShown = computed(() => {
  const onImage = new Set(popOptions.value.map(o => o.value))
  const pops = popOptionsShown.value.filter(o => o.value !== 'NONE')
  const rows = pops.filter(o => onImage.has(o.value)).map(o => {
    const segs = o.value.split('/').filter(Boolean)
    return { path: o.value, name: segs[segs.length - 1] ?? o.value, depth: Math.max(0, segs.length - 1) }
  })
  const [tree] = popPickGroups(rows, { root: { value: 'NONE', label: popOptions.value[0]?.label ?? 'NONE' } })
  return [{ options: [...tree.options, ...pops.filter(o => !onImage.has(o.value)).map(o => ({ ...o, depth: 0 }))] }]
})
// Which clustering runs each group lists (`utils/popRuns.ts`) — the newest until picked, shared per project
// with the viewer and the canvas picker; a chosen population stays listed whatever its run.
const popRunFilter = usePopRunFilter(() => props.context?.projectUid ?? '')
const popMultiGroupsShown = computed(() => filterGroupRuns(prospectivePopGroups(popMultiGroups.value,
  props.context?.extraPops ?? [], props.param.accepts, chipArr()),   // a legacy one-string value as its chip
  popRunFilter.picks.value, chipArr()))
const popRunChips = (all: string[]) => all.map(r => ({ value: r, label: r, tip: `Clustering run ${r}` }))

// reload when the image or the chosen segmentation changes — `popReloadSources` says why it's per source
watch(popReloadSources(() => props.context), () => { loadPops() }, { immediate: true })
// …and when a population of it is added, renamed or deleted elsewhere (Gate page, another tab, an agent)
usePopTreeRefresh(() => props.param.type !== 'popSelection' ? null : {
  imageUid: props.context?.images?.[0]?.uid,
  valueName: popAcross.value ? undefined
    : scopeValueName(props.context?.params, props.context?.values, Object.keys(props.context?.images?.[0]?.labels ?? {})),
}, () => { void popsLoader.run(true) })

// Multi-select chip lists (pops / measure cols / channels) all edit the same flat string[] `val`.
// A GROUPED list edits only its own slice, so on update merge the group's new selection back with the
// other groups' selections, reconstructed in the full option order so the array stays stable.
function chipArr(): string[] {
  if (props.param.type === 'popSelection')   // an old single-picker value reads as its chip
    return popChipValues(props.context?.params, props.context?.values, val.value)
  return Array.isArray(val.value) ? (val.value as string[]) : []
}
function chipGroupSel(groupValues: string[]): string[] { const cur = chipArr(); return groupValues.filter(v => cur.includes(v)) }
function chipGroupUpdate(allValues: string[], groupValues: string[], next: string[]) {
  const keep = new Set([...chipArr().filter(v => !groupValues.includes(v)), ...next])
  emit('update:modelValue', allValues.filter(v => keep.has(v)))
}
const popAllValues = computed(() => popMultiOptions.value.map(o => o.value))

// The value_name a measure picker reads from: the segmentation of the first SELECTED population
// (pops carry it as a prefix, "A/_tracked" → "A"); falls back to a sibling valueName, else the
// image's first segmentation. This is why the picker now lists A/B/C measures (and HMM-state
// columns) correctly — previously it was hardcoded to "default", which the tracked sets don't have.
function resolveColValueName(): string {
  return scopeValueName(props.context?.params, props.context?.values,
                        Object.keys(props.context?.images?.[0]?.labels ?? {}))
}

// labelPropsColsSelection: multi-select of per-cell measure columns for the chosen image +
// segmentation. Source: /api/gating/channels. Grouped by family via the shared `measureGroups`
// (utils/measureGroups.ts — also the gate axis pickers and the population manager): whole-track
// motility, then Morphology and Channels (the intensities, by CHANNEL NAME), then the obs measures:
// behaviour and contacts & distances (`isDefaultObsMeasure`). The one "Object measures" heading used to
// hold the shape descriptors AND the markers. `trimPrefix` collapses to one flat group filtered to that
// prefix with the label trimmed (the transitions HMM-state picker shows just the suffix). `allObs`
// offers every obs measure (clusters, regions… too) — for a task that ranks by any measure.
const COL_DENYLIST = new Set(['label', 'track_id', 'track_parent', 'track_root', 'track_state',
  'track_generation', 'cell_id', 'pop', 'value_name'])
const colGroups = ref<{ title: string; opts: { label: string; value: string; tip?: string }[] }[]>([])

let colsScope = ''   // image + segmentation the shown measure chips belong to
async function loadCols() {
  if (props.param.type !== 'labelPropsColsSelection') return
  const img = props.context?.images?.[0]
  const projectUid = props.context?.projectUid
  const valueName = resolveColValueName()
  // Multi-VN scope: when the selected pops span more than one segmentation, the backend
  // INTERSECTS the column lists so a `clustTracks.cluster` (contract B) only offers features
  // present on EVERY selected VN — otherwise a per-VN track_props read would KeyError on the
  // absent col. Single-VN selection falls through to the classic `valueName` path.
  const scopedVns = scopeValueNames(props.context?.params, props.context?.values)
  // popType matters: 'track'/'trackclust' returns the PER-TRACK feature universe (whole-track
  // motility + aggregatable cell measures), not the cell columns. Was hardcoded to flow, so the
  // track-clustering picker never showed the whole-track measures.
  const popType = props.param.popType ?? 'flow'
  // A new image/segmentation clears the chips; a new pop selection on the same one keeps them until
  // the refetch lands (clearing flashed "No measures" on every pop pick).
  const scope = `${img?.uid ?? ''}\u0000${JSON.stringify(scopedVns)}\u0000${valueName}`
  if (scope !== colsScope) colGroups.value = []
  colsScope = scope
  if (!img || !projectUid) { colGroups.value = []; return }
  try {
    const d = await getJson<{ columns?: string[]; obsColumns?: string[]; channelNames?: string[]
      channels?: string[]; cellMeasures?: string[]; cellObsMeasures?: string[]; trackAggregates?: string[]
      popFractions?: string[]; boutFeatures?: string[] }>(
      '/api/gating/channels', { query: { projectUid, imageUid: img.uid, valueName, popType,
                                        valueNames: scopedVns.length >= 2 ? scopedVns.join(',') : undefined } }) ?? {}
    // latest-wins: `scope` covers every query arg, so a reply for any other scope is the previous
    // image's / segmentation's and must not set the chips (or migrate the selection against them)
    if (scope !== colsScope) return
    const vars = (d.columns ?? []).filter(c => !COL_DENYLIST.has(c))
    const obs = (d.obsColumns ?? []).filter(c => !COL_DENYLIST.has(c))
    const chans = d.channelNames ?? []
    const trim = props.param.trimPrefix ?? ''
    if (trim) {
      const seen = new Set<string>()
      const opts = [...obs, ...vars].filter(c => c.startsWith(trim) && !seen.has(c) && seen.add(c))
        .map(c => ({ label: c.slice(trim.length), value: c }))
      colGroups.value = opts.length ? [{ title: '', opts }] : []
      return
    }
    // Both branches pick BASE measures (like old R); for tracks the task aggregates each to ALL
    // per-track stats (mean/median/…; categorical → frequencies) automatically — so we DON'T list
    // *.mean/*.median. The FAMILIES and their order come from the shared `measureGroups`, so Cluster
    // cells and Cluster tracks read consistently: the only difference is that Cluster tracks
    // additionally has a "Track measures" (whole-track motility) group.
    //  • track: motility in `columns`, the per-track-aggregatable cell vars in `cellMeasures`
    //  • flow:  the cell vars are `columns`; behaviour + contacts/distances are the cell obs
    const track = isTrackPopType(popType)
    const groups = measureGroups(track
      ? { trackColumns: vars, columns: (d.cellMeasures ?? []).filter(c => !COL_DENYLIST.has(c)),
          channels: d.channels,
          obsColumns: (d.cellObsMeasures ?? []).filter(c => !COL_DENYLIST.has(c)
            && (props.param.allObs || isDefaultObsMeasure(c))) }
      : { columns: vars, channels: d.channels,
          obsColumns: obs.filter(c => props.param.allObs || isDefaultObsMeasure(c)) })
    // the stored value of an intensity column is its CHANNEL NAME (each image resolves it to its own
    // column — docs/todo/CHANNEL_NAMES_PLAN.md); a selection saved as raw columns migrates on load
    const shadow = [...vars, ...obs, ...(d.cellMeasures ?? []), ...(d.cellObsMeasures ?? [])]
    const rename: Record<string, string> = {}
    colGroups.value = [...groups.map(grp => ({
      title: grp.title, opts: grp.cols.map(c => {
        const value = channelColumnName(c, chans, shadow.filter(x => x !== c))
        rename[c] = value
        // a marker by its channel name; a per-cell obs measure in words, its stored name on hover
        const name = channelLabel(c, chans)
        if (name !== c) return { label: name, value }
        const label = cellMeasureLabel(c)
        return { label, value, tip: rawNameTip(c, label) || undefined }
      }) })),
      // Cluster tracks: a track's share of cells in a population (`popfrac:<path>`)
      ...(track ? popFractionGroup(d.popFractions) : []),
      // …and how often and how long it was in contact or in a state (`bouts:<measure>`)
      ...(track ? boutGroup(d.boutFeatures) : [])]
    const migrated = migrateColumnSelection(chipArr(), rename)
    if (migrated) emit('update:modelValue', migrated)
  } catch { /* no columns available yet */ }
}

// reload when the image, its channel names, the segmentation or the selected populations change
watch(colsReloadSources(() => props.context), () => { loadCols() }, { immediate: true })

const colAllValues = computed(() => colGroups.value.flatMap(g => g.opts).map(o => o.value))

// ── param advisory (generic) ───────────────────────────────────────────────────────────────────
// A one-line "know this before you run" readout under the control, for params that are easy to set
// wrongly. The judgement lives in `paramAdvisors.ts` (pure + unit-tested); this only fetches when the
// advisor needs the backend, and renders. Was hand-rolled per-param for motionDimsSelection; adding
// the anisotropy grid-size readout would have been a second copy, so it is one mechanism now.
const advisor = computed(() => paramAdvisor(props.param))
const advisory = ref<ParamAdvisory | null>(null)
const advisoryLoading = ref(false)

const advisoryCtx = computed<AdvisorContext>(() => ({
  projectUid: props.context?.projectUid,
  images: props.context?.images,
  values: props.context?.values,
  funName: props.context?.funName,
  params: props.context?.params,
  umScale: umScale.value,
  dataVersion: projectStore.dataVersion,
}))

// Coalesced, latest-wins (docs/UI.md → "Continuous controls"): an advisor may hit the backend
// (`/api/tracking/motion-dims`, `/api/images/geometry`) and its trigger is a SLIDER, which emits an
// event per pixel of travel. The old hand-rolled sequence token discarded the stale REPLIES but still
// sent every request, so a drag fired a request per step at the API. `debouncedLatest` collapses the
// burst into one, never runs two at once, and hands the run an `isCurrent()` for the same stale guard.
const advisoryRun = debouncedLatest<{
  advisor: ParamAdvisor | undefined; value: unknown; ctx: AdvisorContext; param: AdvisorParam
}>(
  async ({ advisor: a, value, ctx, param }, isCurrent, signal) => {
    if (!a) return
    advisoryLoading.value = true
    try {
      const r = await a.advise(value, ctx, param, signal)
      if (isCurrent()) advisory.value = r
    } finally {
      if (isCurrent()) advisoryLoading.value = false
    }
  },
  { wait: 200, onError: () => { advisoryLoading.value = false } },
)
function loadAdvisory() {
  advisory.value = null           // clear immediately — a stale readout is worse than none
  advisoryRun.cancel()            // …and stop an in-flight run applying its (now older) answer over it
  advisoryLoading.value = false   // a cancelled run skips its own `finally`, so reset the flag here
  if (!advisor.value) return
  // the param goes WITH the run, not read at apply time: a type-registered advisor behaves
  // differently per param (`valueNameSelection`'s `field`), so a stale reply must not be shaped by
  // whichever param the renderer happens to be on when it lands
  advisoryRun.schedule({
    advisor: advisor.value, value: val.value, ctx: advisoryCtx.value, param: props.param,
  })
}
// `val` is in the key list on purpose: an async advisor still depends on the CURRENT value (the grid
// estimate changes as the slider moves), and `reloadOn` only covers the context. The fetch itself is
// the expensive part, so advisors whose fetch does not depend on the value should cache — today both
// are cheap enough (one metadata read) that correctness wins over a caching layer nobody needs yet.
// One string key (`advisoryReloadKey`), not a fresh array under `deep`: a deep watch fires whenever its
// getter re-runs, and `advisoryCtx` is rebuilt on every param write — which cleared the advisory and
// re-asked the advisor on each keystroke in an unrelated field.
watch(() => advisoryReloadKey(props.param.key, val.value, advisor.value?.reloadOn?.(advisoryCtx.value, props.param),
                              advisoryCtx.value),
  () => { loadAdvisory() }, { immediate: true })
onUnmounted(() => { advisoryRun.cancel(); popsLoader.cancel(); versionsLoader.cancel() })

// Advisory trailing action — today the one kind is `install-env`, which shells `pixi install -e
// <env>` in a jobs.jl-tracked background job. When the env state changes — the job ends (ws.ts), or
// the env was there already — `onSystemEnvsChanged` frees the button and re-runs the advisor, so the
// note updates in place. A refused request shows its error under the button and in the log.
const advisoryActionBusy = ref(false)
const advisoryActionError = ref('')
const offEnvsChanged = onSystemEnvsChanged(() => {
  advisoryActionBusy.value = false
  loadAdvisory()
})
onUnmounted(offEnvsChanged)
async function onAdvisoryAction() {
  const a = advisory.value?.action
  if (!a || advisoryActionBusy.value) return
  if (a.kind === 'install-env') {
    advisoryActionBusy.value = true
    advisoryActionError.value = ''
    const r = await requestEnvInstall(a.env)
    if (r.status === 'error') {
      advisoryActionBusy.value = false
      advisoryActionError.value = r.error
      useLogStore().error(`Couldn't install ${a.env}`, { source: 'system', detail: r.error })
    }
  }
}

// The order row over this group's own entries. Its value does NOT live in `val` — that is the
// group's entries — but in a sibling key, `<groupKey>Order`, which `_apply_group_order` (Julia)
// resolves away before any runner sees it. An unset value means "all of them, in entry order": a
// task saved before this control existed, a chain node and a REPL call all carry nothing, and each
// must keep running everything (see `groupOrderKeys`).
const orderKey = computed(() => `${props.param.key}Order`)

const groupOrderOptions = computed(() => groupEntries.value.map((e, i) => {
  const raw = props.param.labelKey ? e.vals[props.param.labelKey] : undefined
  const named = Array.isArray(raw) ? raw[0] : raw
  return { value: e.key, label: named ? String(named) : `${i + 1}` }
}))

// µm per pixel for the strip's pixel captions — only when every selected image AGREES on it. A batch
// spanning two objectives has no single answer, and printing one of them would state a scale that is
// wrong for the others; the strip falls back to form units and says so.
const groupPxSize = computed<number | null>(() => {
  const sizes = calibratedPixelSizesUm(props.context?.images)
  if (!sizes.length) return null
  return sizes.every(v => v === sizes[0]) ? sizes[0] : null
})

// A figure this PARAM asks for by name (`paramFigures.ts`), as opposed to the strip a repeatable
// group gets for free below. Rebuilt whenever the form changes, because that is the point: the window
// row and the cost row are the user's current settings, not defaults.
const figureBuilder = computed(() => paramFigure(props.param))
const paramFig = computed(() => figureBuilder.value?.(advisoryCtx.value) ?? null)

// WHAT the group figure holds. Whether it is on screen belongs to `ParamFigure`, which owns the button
// and the float; this side only has to produce a `VisColumns`, which is testable without mounting.
const groupVis = computed(() =>
  paramVisColumns(props.param, (val.value as GroupValues) ?? {}, groupOrderValue.value,
                  groupPxSize.value))
const groupVisNote = computed(() => uniformWarning(groupVis.value))

const groupVisHeadings = computed<string[]>(() =>
  groupOrderValue.value.map(k => {
    const raw = props.param.labelKey ? (val.value as GroupValues)?.[k]?.[props.param.labelKey] : undefined
    const named = Array.isArray(raw) ? raw[0] : raw
    // The same heading the entry itself carries, so the strip and the list cannot disagree about
    // which column is which.
    return named ? String(named) : String(Number(k) + 1)
  }))

const groupOrderValue = computed<string[]>(() =>
  groupOrderKeys(Object.fromEntries(groupEntries.value.map(e => [e.key, e.vals])),
                 props.context?.values?.[orderKey.value]))

// group helpers — value is Record<string, ParamValues> keyed by "0", "1", ...
const groupEntries = computed(() => {
  if (props.param.type !== 'group') return []
  const v = (val.value ?? {}) as GroupValues
  return Object.keys(v).sort((a, b) => Number(a) - Number(b)).map(k => ({ key: k, vals: v[k] ?? {} }))
})

function addGroupEntry() {
  const v = { ...((val.value ?? {}) as GroupValues) }
  const nextKey = String(groupEntries.value.length === 0
    ? 0
    : Math.max(...groupEntries.value.map(e => Number(e.key))) + 1)
  // POSITION, not key: what a new entry should start as depends on where it sits in the run order,
  // and after a removal the next key is not the next position. See `newEntryDefaults` for why a
  // second entry must not be born as a copy of the first.
  v[nextKey] = newEntryDefaults(props.param, groupEntries.value.length,
                                groupEntries.value[0]?.vals, umScale.value)
  val.value = v
}

// Section open/close state inside group entries — keyed [entryKey][sectionKey]
const groupSectionStates = ref<Record<string, Record<string, boolean>>>({})

function isGroupSectionOpen(entryKey: string, sectionKey: string, collapsed: boolean): boolean {
  return groupSectionStates.value[entryKey]?.[sectionKey] ?? !collapsed
}

function toggleGroupSection(entryKey: string, sectionKey: string, collapsed: boolean) {
  const cur = isGroupSectionOpen(entryKey, sectionKey, collapsed)
  groupSectionStates.value = {
    ...groupSectionStates.value,
    [entryKey]: { ...(groupSectionStates.value[entryKey] ?? {}), [sectionKey]: !cur },
  }
}

function removeGroupEntry(key: string) {
  const v = { ...((val.value ?? {}) as GroupValues) }
  delete v[key]
  val.value = v
}

// Copy an existing entry verbatim — the shortcut for "same again with one thing changed", which is
// how a segmentation-model group is typically tuned. Deliberately bypasses `newEntryDefaults`: that
// helper exists to make a FRESH entry start somewhere sensible for its position, but duplicate is an
// explicit user request to reproduce THIS entry as-is (the user then edits the one or two things
// they want different). New key is highest+1, same rule as `addGroupEntry`.
function duplicateGroupEntry(key: string) {
  const v = { ...((val.value ?? {}) as GroupValues) }
  const src = v[key]
  if (!src) return
  const nextKey = String(Math.max(...groupEntries.value.map(e => Number(e.key))) + 1)
  v[nextKey] = { ...src }
  val.value = v
}

// A group entry's params see the ENTRY's values over the form's — so a sub-param's `showIf`, figure
// or `exclude` reads its own entry, as `_validate_params_against_spec` already does server-side.
function entryContext(vals: ParamValues | undefined) {
  return props.context ? { ...props.context, values: { ...(props.context.values ?? {}), ...(vals ?? {}) } }
                       : props.context
}

function updateGroupEntry(entryKey: string, paramKey: string, newVal: unknown) {
  const v = (val.value ?? {}) as GroupValues
  val.value = { ...v, [entryKey]: { ...(v[entryKey] ?? {}), [paramKey]: newVal } }
}

// channelSelection toggle helpers
const channelOptions = computed<ChipOption[]>(() => availableChannels.value.map(ch => ({ value: ch, label: ch })))

// `labelUnit` — a chipSelect's options relabelled with a physical quantity read off the selected
// images. Declarative rather than a branch on the param KEY, so the next param that wants it says so
// in its spec instead of editing this file. The VALUES are untouched, which is what keeps the
// submitted params and `validate_params`' option check unaffected.
const frameRate = computed(() => spanAnchorRate(props.context?.images))
const chipOptions = computed<ChipOption[]>(() => {
  const opts = (props.param.options ?? []).map(o => ({ value: String(o.value), label: o.label }))
  return props.param.labelUnit === 'frameDuration'
    ? withDurationLabels(opts, frameRate.value)
    : opts
})
// Per-option guidance for a `select` — see `utils/optionHelp.ts` for why this is not a `tip` and not
// an advisory.
const optionHelp = computed(() =>
  props.param.type === 'select' ? selectedOptionHelp(props.param.options, val.value) : '')

// channelRoles: one row per channel, one role each — `utils/channelRoles.ts` owns the map. '—' (value
// '') is an explicit chip rather than a re-click on the active one, so "takes no part" is visible.
const roleOptions = computed<ChipOption[]>(() => [
  { value: '', label: '—', tip: 'Not used' },
  ...(props.param.options ?? []).map(o => ({ value: String(o.value), label: o.label })),
])
const roleMap = computed(() => asRoleMap(val.value))
// `exclude` names a sibling channelSelection whose channels get no row (a target is not its own
// competitor) — and, through `setChannelRole`, lose any role they held
const roleChannels = computed(() => {
  const ex = props.param.exclude ? props.context?.values?.[props.param.exclude] : undefined
  const skip = new Set((Array.isArray(ex) ? ex : ex == null ? [] : [ex]).map(String))
  return availableChannels.value.filter(c => !skip.has(c))
})
function onRoleUpdate(channel: string, role: string) {
  val.value = setChannelRole(val.value, channel, role, roleChannels.value)
}

// Only the channels on show: a stored name the selected images lack is never drawn, so it must not
// count in the All badge or survive a click either. TaskRunner prunes the same names before a run.
function channelArr(): string[] {
  const shown = new Set(availableChannels.value)
  return chipArr().filter(c => shown.has(c))
}
// channelSelection stores an array even when single (`multiple === false`) — so route through a handler
// that keeps only the newly-added value in the single case, preserving the old replace-on-click behaviour.
function onChannelUpdate(next: string[]) {
  if (props.param.multiple === false) {
    const added = next.find(v => !channelArr().includes(v))
    val.value = added ? [added] : []
  } else {
    val.value = next
  }
}

</script>

<template>
  <!-- `hidden` — a param the task itself has ruled out for the CURRENT form state, so it renders
       nowhere rather than sitting there empty and looking broken. Set by `_inject_dynamic_options!`,
       which already re-runs on every `triggersOptions` edit and already sees the form, so nothing new
       has to reach the frontend. The driving case: pick a TrackMate XML and the "Column mapping"
       section had no columns to offer — because that export has none — but still drew five empty
       dropdowns. "Not applicable" and "failed to load" looked identical.

       Guarded here, at the component root, so it holds for every caller at once: TaskRunner's list,
       ChainModule's list, and section/group sub-params, which each iterate separately. -->
  <template v-if="notApplicable" />

  <!-- Not for `section`/`group`: each renders its own heading below (the collapsible's toggle, the
       group's title), so the generic row put the label on screen TWICE — a plain "Advanced" sitting
       above a collapsible headed "ADVANCED". They are siblings of this row, not children of it, so
       the row was contributing a duplicate label and an empty body. -->
  <div v-else-if="param.type !== 'section' && param.type !== 'group'" class="param-row">
    <label class="param-label" v-tooltip.top="shownTip">
      {{ param.label }}
      <i v-if="shownTip" class="pi pi-info-circle tip-icon" />
    </label>

    <!-- int / float → slider + number display -->
    <div v-if="param.type === 'int' || param.type === 'float'" class="slider-wrap">
      <input
        type="range"
        class="slider"
        :min="sliderRange.min"
        :max="sliderRange.max"
        :step="sliderRange.step"
        :value="val as number"
        @input="val = param.type === 'int'
          ? parseInt(($event.target as HTMLInputElement).value)
          : parseFloat(($event.target as HTMLInputElement).value)"
        v-tooltip.bottom="`${val} (range ${sliderRange.min}–${sliderRange.max})`"
      />
      <!-- typed value: a length/area may go past the slider (its range is only the usual span at this
           scale); a plain number is clamped to its spec range -->
      <input type="number" class="cc-input-xs slider-num"
        :min="unitParam ? 0 : param.min" :max="unitParam ? undefined : param.max"
        :step="sliderRange.step" v-model="numDraft" :aria-label="param.label"
        v-tooltip.bottom="numTip"
        @change="commitNumber" />
    </div>

    <!-- bool → shared toggle switch. No `v-tooltip`: `param-label` above already carries `param.tip`
         on its info icon, and repeating it here renders the tooltip ON TOP of the switch you were
         about to click. See `HEADING_COVERED` / `duplicateTooltips` in utils/uiCopy.ts. -->
    <CcToggle v-else-if="param.type === 'bool'" :aria-label="param.label"
      :model-value="val as boolean" @update:model-value="val = $event" />

    <!-- text — with SUGGESTIONS when the spec carries options (a datalist, so the field stays free
         text). Deliberately not a `select`/`chipSelect`: those validate the value against the spec's
         options (task.jl), and options injected from the current form are absent at validation time
         (`_task_spec` resolves without form state), so a picked value would fail to validate. This is
         the same shape as `valueNameInput`'s suggestions — offer, never constrain. -->
    <!-- text + `variant: "chips"` — a list of words you invent, typed as chips; still ONE stored string
         (comma-separated, utils/chipInput.ts), so the backend param and its validation are plain text.
         `max` caps the chips. -->
    <ChipInput v-else-if="param.type === 'text' && param.variant === 'chips'"
      :model-value="parseChips(val as string)" :max="param.max" :aria-label="param.label"
      :placeholder="param.placeholder" @update:model-value="val = joinChips($event)" />

    <template v-else-if="param.type === 'text'">
      <input
        type="text" class="text-input"
        :value="val as string"
        :list="param.options?.length ? `dl-${param.key}` : undefined"
        @input="val = ($event.target as HTMLInputElement).value"
        v-tooltip.bottom="shownTip"
      />
      <datalist v-if="param.options?.length" :id="`dl-${param.key}`">
        <option v-for="o in param.options" :key="o.value" :value="o.value" />
      </datalist>
    </template>

    <!-- valueNameInput: the name this task WRITES under. Free text, with the names already in that
         namespace offered as you type. `valueNameSelection` (a strict <select>) is the INPUT-side
         twin: correct where the name must already exist, wrong here because you could never name a
         new one. -->
    <VaultNameInput v-else-if="param.type === 'valueNameInput' && vaultKind"
      :kind="vaultKind"
      :model-value="(val as string) ?? ''"
      :options="availableValueNames"
      :placeholder="param.placeholder"
      :tip="shownTip"
      @update:model-value="val = $event"
      @change="emit('commit', param.key, ($event.target as HTMLInputElement).value)"
    />
    <SuggestInput v-else-if="param.type === 'valueNameInput'"
      :model-value="(val as string) ?? ''"
      :options="availableValueNames"
      :placeholder="param.placeholder"
      :tip="shownTip"
      mark-existing
      @update:model-value="val = $event"
      @change="emit('commit', param.key, ($event.target as HTMLInputElement).value)"
    />

    <!-- dirPath: a folder on the machine running the server. Still typeable — a remembered path is
         faster to paste than to browse to — but Browse opens the shared FileBrowser in dir mode, the
         same picker the .ccbundle project export uses. A destination that has to be typed exactly is
         a task that fails after doing all its work. -->
    <div v-else-if="param.type === 'dirPath'" class="cc-row cc-row-tight dir-path">
      <input type="text" class="text-input" :value="val as string" :placeholder="param.placeholder"
        @input="val = ($event.target as HTMLInputElement).value"
        v-tooltip.bottom="shownTip" />
      <button type="button" class="cc-btn cc-btn-ghost" @click="showDirBrowser = true"
        v-tooltip.top="'Browse for a folder'">
        <i class="pi pi-folder-open" />
      </button>
    </div>

    <!-- filePath: one file on the machine running the server. Same shape as dirPath — still typeable,
         because a remembered path is faster to paste than to browse to — but Browse opens the shared
         FileBrowser in file mode, filtered to the param's `extensions`. A path that has to be typed
         exactly is a task that fails after the user has filled in everything else. -->
    <div v-else-if="param.type === 'filePath'" class="cc-row cc-row-tight dir-path">
      <input type="text" class="text-input" :value="val as string" :placeholder="param.placeholder"
        @input="val = ($event.target as HTMLInputElement).value"
        v-tooltip.bottom="shownTip" />
      <button type="button" class="cc-btn cc-btn-ghost" @click="showFileBrowser = true"
        v-tooltip.top="'Browse for a file'">
        <i class="pi pi-folder-open" />
      </button>
    </div>

    <!-- chipSelect: multi-pick from a fixed set. A raw text field for something like "1,2,4,8" is a
         parse error waiting to happen and reads as unfinished; ChipSelect is the canonical primitive
         for "pick from a set" (docs/UI.md). -->
    <ChipSelect v-else-if="param.type === 'chipSelect'"
      :options="chipOptions"
      :model-value="(Array.isArray(val) ? val : []).map(String)"
      multiple select-all
      :aria-label="param.label"
      @update:model-value="v => val = v as string[]"
    />

    <!-- select, as a segmented control. Same param type and so the SAME validation (value ∈ options)
         — only the rendering differs, opted into per param with `variant: "chips"`. For a short,
         closed set the chips show every choice at once, where a dropdown hides all but one and makes
         a binary look like a list that might be long. Kept opt-in rather than auto-applied by option
         count, so no existing dropdown silently changes shape. -->
    <ChipSelect v-else-if="param.type === 'select' && param.variant === 'chips'"
      variant="segmented"
      :options="(param.options ?? []).map(o => ({ value: String(o.value), label: o.label }))"
      :model-value="String(val ?? '')"
      :aria-label="param.label"
      @update:model-value="v => val = selectedOptionValue(param.options, v as string)"
    />

    <!-- select over a model vault: grouped by origin, scoped like the Model vault -->
    <VaultModelSelect v-else-if="param.type === 'select' && vaultKind"
      :kind="vaultKind" :options="param.options ?? []" :tip="shownTip"
      :model-value="String(val ?? '')" @update:model-value="v => val = v"
    />

    <!-- select -->
    <select v-else-if="param.type === 'select'"
      class="select-input"
      :value="val as string"
      @change="val = selectedOptionValue(param.options, ($event.target as HTMLSelectElement).value)"
      v-tooltip.bottom="shownTip"
    >
      <option v-for="opt in param.options" :key="opt.value" :value="opt.value">
        {{ opt.label }}
      </option>
    </select>

    <!-- imageSelection: one image of the project, or none -->
    <select v-else-if="param.type === 'imageSelection'"
      class="select-input"
      :value="(val as string) ?? ''"
      @change="val = ($event.target as HTMLSelectElement).value"
      v-tooltip.bottom="shownTip"
    >
      <option value="">None</option>
      <option v-for="o in projectImageOptions" :key="o.uid" :value="o.uid">{{ o.label }}</option>
    </select>

    <!-- setSelection: one set of the project, or the image's own -->
    <select v-else-if="param.type === 'setSelection'"
      class="select-input"
      :value="(val as string) ?? ''"
      @change="val = ($event.target as HTMLSelectElement).value"
      v-tooltip.bottom="shownTip"
    >
      <option value="">Same set</option>
      <option v-for="o in projectSetOptions" :key="o.uid" :value="o.uid">{{ o.label }}</option>
    </select>

    <!-- valueNameSelection: dropdown of available filepath keys from selected images -->
    <template v-else-if="param.type === 'valueNameSelection'">
      <select
        class="select-input"
        :value="val as string"
        @change="val = ($event.target as HTMLSelectElement).value; emit('commit', param.key, ($event.target as HTMLSelectElement).value)"
        v-tooltip.bottom="shownTip"
      >
        <option v-for="name in availableValueNames" :key="name" :value="name">{{ name }}</option>
        <option v-if="availableValueNames.length === 0" value="" disabled>— no versions available —</option>
      </select>
      <!-- P6 version chip strip (docs/todo/VN_VERSIONING_PLAN.md → P6). Hidden when the value_name
           resolves to fewer than two versions on disk; when shown, `_latest` is the default and
           writes `null` to `params.version` (backend + chain reader treat null == missing == follow
           _latest). Same well-known key P3 chain nodes use, so one convention drives both. -->
      <div v-if="versionChips.length > 0" class="version-chip-row"
           v-tooltip.bottom="'Pin input to a specific vN — _latest follows the pointer'">
        <ChipSelect :options="versionChips as ChipOption[]"
                    :model-value="currentVersionPin"
                    @update:model-value="v => setVersionPin(v as string)" />
      </div>
    </template>

    <!-- popSelection (multi / across segmentations): chip list of value_name-prefixed populations -->
    <div v-else-if="param.type === 'popSelection' && popAcross" class="channel-select-wrap"
      v-tooltip.top="shownTip">
      <div v-if="popMultiOptions.length === 0" class="channel-empty cc-muted">
        No populations — select an image first.
      </div>
      <div v-for="grp in popMultiGroupsShown" v-else :key="grp.title" class="col-group">
        <div v-if="grp.title" class="col-group-title cc-eyebrow cc-fs-2xs">{{ grp.title }}</div>
        <div v-for="r in grp.runs ?? []" :key="'runs' + r.vn + r.popType" class="cc-row cc-row-tight pop-runs">
          <span class="cc-muted cc-fs-2xs">runs{{ (grp.runs?.length ?? 0) > 1 ? ` · ${r.vn}` : '' }}</span>
          <ChipSelect multiple :options="popRunChips(r.all)" :model-value="r.shown" aria-label="Clustering runs to list"
                      @update:model-value="v => popRunFilter.setShown(r.vn, r.popType, r.pops, v as string[])" />
        </div>
        <ChipSelect multiple select-all :options="grp.opts"
          :model-value="chipGroupSel(grp.opts.map(o => o.value))"
          @update:model-value="v => chipGroupUpdate(popAllValues, grp.opts.map(o => o.value), v as string[])" />
      </div>
    </div>

    <!-- popSelection (single): NONE (whole segmentation) + flow population paths for this image -->
    <SearchSelect v-else-if="param.type === 'popSelection'"
      class="select-input" :groups="popPickShown" aria-label="Population"
      :model-value="(val as string) ?? 'NONE'"
      @update:model-value="v => val = v"
      v-tooltip.bottom="shownTip"
    />

    <!-- labelPropsColsSelection: grouped (Tracking / Object) multi-select chip lists -->
    <div v-else-if="param.type === 'labelPropsColsSelection'" class="channel-select-wrap"
      v-tooltip.top="shownTip">
      <div v-if="colGroups.length === 0" class="channel-empty cc-muted">
        No measures — select a population first.
      </div>
      <div v-for="g in colGroups" :key="g.title" class="col-group">
        <div v-if="g.title" class="col-group-title cc-eyebrow cc-fs-2xs">{{ g.title }}</div>
        <ChipSelect multiple select-all :options="g.opts"
          :model-value="chipGroupSel(g.opts.map(o => o.value))"
          @update:model-value="v => chipGroupUpdate(colAllValues, g.opts.map(o => o.value), v as string[])" />
      </div>
    </div>

    <!-- motionDimsSelection: auto/2D/3D + the auto recommendation & warning -->
    <div v-else-if="param.type === 'motionDimsSelection'" class="motion-dims">
      <select class="select-input" :value="(val as string) ?? 'auto'"
              @change="val = ($event.target as HTMLSelectElement).value"
              v-tooltip.bottom="shownTip">
        <option value="auto">Auto (recommended)</option>
        <option value="2D">2D (in-plane)</option>
        <option value="3D">3D</option>
      </select>
    </div>

    <!-- channelSelection: togglable chip list from image context -->
    <!-- No tooltip on the wrapper: it anchors over the CHIPS, hiding the things you are about to
         click, and `param-label` above already carries the same tip on its info icon. See
         `HEADING_COVERED` in utils/uiCopy.ts. -->
    <div v-else-if="param.type === 'channelSelection'" class="channel-select-wrap">
      <div v-if="availableChannels.length === 0" class="channel-empty cc-muted">
        No channels — select images first.
      </div>
      <ChipSelect v-else multiple select-all :options="channelOptions"
        :model-value="channelArr()" @update:model-value="v => onChannelUpdate(v as string[])" />
    </div>

    <!-- channelRoles: one row per channel of the selected images, a segmented role choice each. -->
    <div v-else-if="param.type === 'channelRoles'" class="channel-roles">
      <div v-if="availableChannels.length === 0" class="channel-empty cc-muted">
        No channels — select images first.
      </div>
      <template v-else>
        <template v-for="ch in roleChannels" :key="ch">
          <span class="channel-role-name cc-fs-xs">{{ ch }}</span>
          <ChipSelect variant="segmented" :options="roleOptions" :aria-label="`Role of ${ch}`"
            :model-value="roleMap[ch] ?? ''" @update:model-value="v => onRoleUpdate(ch, v as string)" />
        </template>
      </template>
    </div>

    <!-- imagePicker — visual spatial selection (crop box today; box2d/point/line/polygon later).
         The row shows a summary + Draw button; the modal owns preview + drawing. -->
    <div v-else-if="param.type === 'imagePicker'" class="cc-row cc-row-tight image-picker">
      <span class="image-picker-summary cc-muted cc-fs-xs">
        {{ pickerWaiting ? 'Drawing on the viewer…' : pickerSummary }}
        <template v-if="pickerExtra > 0 && !pickerWaiting"> · all {{ pickerExtra + 1 }} images</template>
      </span>
      <button v-if="pickerWaiting" class="cc-btn cc-btn-ghost cc-btn-sm" @click="cancelPicker">Cancel</button>
      <button v-else class="cc-btn cc-btn-primary cc-btn-sm" :disabled="!pickerCanDraw"
              @click="openPickerOnViewer"
              v-tooltip.top="pickerCanDraw
                ? 'Draw the region on the viewer'
                : 'Select one image first'">
        <i class="pi pi-image" /> {{ val ? 'Redraw…' : 'Draw…' }}
      </button>
      <button v-if="val && !pickerWaiting" class="cc-btn cc-btn-ghost cc-btn-sm" @click="val = null"
              v-tooltip.top="'Clear the picked region'">Clear</button>
    </div>

    <!-- fallback -->
    <div v-else class="picker-placeholder"
      v-tooltip.top="`${param.type} — populated from image metadata`">
      <i class="pi pi-spinner pi-spin" style="font-size:var(--cc-fs-xs)" />
      {{ param.type }}
    </div>


    <!-- The figure this param offers, if the spec named one. Below the control rather than beside the
         label, for a reason the layout does not show: a wrapper around the label moves it a level
         deeper, and a heading only covers the controls that are its SIBLINGS — every toggle and chip
         row in the panel would have been reported as having no hover help (`HEADING_COVERED` in
         utils/uiCopy.ts). It also reads well here, next to the per-option line that says what the
         choice means. Same `v-if`-after-the-chain rule as the advisory below. -->
    <div v-if="paramFig" class="param-fig-row">
      <ParamFigure v-bind="paramFig" />
    </div>

    <!-- ONE advisory block for every param that registers an advisor (paramAdvisors.ts). A note
         under the control, whatever the control is.
         MUST sit AFTER the widget chain closes, never inside it: a `v-if` placed mid-chain starts a
         NEW chain, so every `v-else-if`/`v-else` below it re-parents onto this condition — which is
         exactly what happened, and the `v-else` fallback above then rendered its "unsupported type"
         spinner under every param on the page. -->
    <div v-if="advisoryLoading" class="param-advisory cc-muted">checking…</div>
    <!-- `InlineNote` hangs the tooltip off the TEXT, not the row, which is what the data-quality flag
         in the slot needs: a row-level tip fires on top of the flag's own (docs/UI.md → nested tooltips) -->
    <template v-else-if="advisory">
      <InlineNote class="param-advisory"
                  :severity="advisory.severity" :short="advisory.message" :detail="advisory.tip">
        <!-- optional second signal: how good the DATA is, as distinct from how concerning the
             recommendation is. Own colour + own tooltip; colour is never the only cue. -->
        <i v-if="advisory.flag" class="pi param-advisory-flag" :class="SEVERITY[advisory.flag.severity].icon"
           :style="{ color: SEVERITY[advisory.flag.severity].color }"
           v-tooltip.right="advisory.flag.tip" />
      </InlineNote>
      <!-- Optional action for the advisory, on its OWN row below the note — a full-width primary
           button next to a narrow control (a select) squeezes the note's text to two/three words per
           line. Today one kind (`install-env`) → shells `pixi install -e <env>` via
           `/api/system/envs/install`. -->
      <div v-if="advisory.action?.kind === 'install-env'" class="param-advisory-action-row">
        <button class="cc-btn cc-btn-primary cc-btn-sm"
                :disabled="advisoryActionBusy"
                @click.stop="onAdvisoryAction"
                v-tooltip.top="`Runs pixi install -e ${advisory.action.env} in the background`">
          {{ advisoryActionBusy ? 'Installing…' : advisory.action.label }}
        </button>
      </div>
      <InlineNote v-if="advisoryActionError" class="param-advisory" severity="fail"
                  short="Install failed" :detail="advisoryActionError" />
    </template>
    <!-- Per-OPTION guidance for a select: what this choice means and when to pick it. Deliberately NOT
         an advisory — nothing about the user's data was consulted, and borrowing `severity: ok` would
         render a green check claiming a verdict nobody reached. -->
    <InlineNote v-if="optionHelp" class="param-advisory" :short="optionHelp" />
  </div>

  <!-- section rendered outside .param-row so it spans full width -->
  <div v-if="param.type === 'section' && !notApplicable" class="param-section">
    <button class="section-toggle cc-section-toggle cc-eyebrow cc-fs-sm" @click="sectionOpen = !sectionOpen"
      v-tooltip.left="sectionOpen ? 'Collapse advanced parameters' : 'Expand advanced parameters'">
      <i :class="['pi', sectionOpen ? 'pi-chevron-down' : 'pi-chevron-right']" />
      {{ param.label }}
    </button>
    <div v-if="sectionOpen" class="section-body">
      <ParamRenderer
        v-for="p in param.params"
        :key="p.key"
        :param="p"
        :modelValue="(val as ParamValues)?.[p.key]"
        @update:modelValue="val = { ...(val as ParamValues ?? {}), [p.key]: $event }"
        :context="context"
        @commit="(k, v) => emit('commit', k, v)"
        @update:groupOrder="(k, v) => emit('update:groupOrder', k, v)"
      />
    </div>
  </div>

  <!-- group: repeatable set of sub-params keyed by string index -->
  <div v-if="param.type === 'group' && !notApplicable" class="param-group">
    <div class="group-header">
      <span class="group-title cc-eyebrow cc-fs-sm">{{ param.label }}</span>
      <!-- Both buttons in ONE right-aligned group. The header is `space-between`, so as separate
           children a second button parked the first in the middle of the row — reading as a label
           with a stray control after it. `+` stays rightmost, where it was when it was alone. -->
      <span class="group-actions cc-row cc-row-tight">
        <!-- A floating figure of what these numbers MEAN, one column per entry. Off by default:
             it is a reference you consult while tuning, so it belongs beside the controls rather
             than wedged between them. `ParamFigure` shows no button when the spec gives no param a
             `vis` role, so a task with none is unaffected. -->
        <ParamFigure :vis="groupVis" :title="`${param.label} — at a glance`"
          :headings="groupVisHeadings" :note="groupVisNote" note-severity="warn"
          storage-key="param-figure" />
        <button v-if="param.repeatable" class="group-add-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-micro" type="button"
          @click="addGroupEntry()"
          v-tooltip.left="'Add another entry'">
          <i class="pi pi-plus" />
        </button>
      </span>
    </div>

    <!-- Which entries run, and in what order. Every `repeatable` group gets this — it is not a
         spec-authored field, because the reason it exists is a property of repeatable groups
         themselves: entries are applied in turn and each fills only what an earlier one left, so
         the order is semantic and "run this one but not that one" is a per-run choice, not a
         reason to delete an entry and retype its parameters.
         Only from two entries up: with one there is nothing to order, and a lone chip that can be
         switched off is a worse way to say "don't run this task".
         The control is the shared ChipSelect in its multi-select + reorderable mode, which already
         means exactly "an ordered pick". -->
    <!-- The tip is on the LABEL, not on the chips. `docs/ui/COPY.md` has this exact case: a tooltip
         anchored to a `ChipSelect` renders on top of the control, so the hover help hides the thing
         you were about to click — and in a narrow column `.right` flips upward onto the chips, which
         is what observed. A tipped label preceding it in the same row is how chips are covered. -->
    <div v-if="param.repeatable && groupEntries.length > 1" class="group-order-row cc-row cc-row-tight">
      <span class="group-order-label cc-muted cc-fs-2xs"
        v-tooltip.right="param.entriesTip
          ? `${param.entriesTip}; drag to reorder`
          : 'Drag to reorder'">Order</span>
      <ChipSelect
        class="group-order"
        :options="groupOrderOptions"
        :model-value="groupOrderValue"
        multiple reorderable
        :aria-label="`Order of ${param.label}`"
        @update:model-value="v => emit('update:groupOrder', orderKey, v as string[])"
      />
    </div>

    <!-- HOW the entries combine. Shown, not tucked into a tooltip: a user who adds a second entry has
         no way to guess that the entries are not independent — that the first one claims pixels and
         the second only fills what it left — and the consequence of not knowing is a second pass
         configured like the first, which costs double and contributes almost nothing. Same condition
         as the order row, because with one entry there is nothing to combine. Text comes from the
         spec (`entriesTip`); a task whose entries ARE independent simply omits it and shows no line.
         `InlineNote` is the canonical short-line-plus-reasoning primitive (docs/ui/PRIMITIVES.md);
         an icon plus a span plus a tooltip by hand is the variant it exists to delete. -->
    <InlineNote v-if="param.repeatable && groupEntries.length > 1 && param.entriesTip"
      class="group-entries-note cc-fs-2xs"
      :short="param.entriesTip"
      detail="Entries are applied in turn, so the first has first claim on every pixel and later ones
              fill only what it left. Two entries configured alike therefore do the same work twice." />

    <div v-if="groupEntries.length === 0" class="group-empty cc-muted">
      No entries — click + to add one.
    </div>

    <div v-for="entry in groupEntries" :key="entry.key" class="group-entry cc-card">
      <div class="group-entry-hdr">
        <span class="group-entry-num">
          {{ param.labelKey && (entry.vals[param.labelKey] as string[])?.[0]
             ? (entry.vals[param.labelKey] as string[])[0]
             : Number(entry.key) + 1 }}
        </span>
        <span class="group-entry-actions cc-row cc-row-tight">
          <!-- Duplicate: shown for every entry (including a lone one), because the point is to copy
               a tuned entry and tweak one or two params — a fresh add starts from `newEntryDefaults`,
               which is not what "same again, but…" wants. -->
          <button v-if="param.repeatable"
            class="group-dup-btn cc-btn cc-btn-bare cc-btn-icon cc-btn-micro" type="button"
            @click="duplicateGroupEntry(entry.key)"
            v-tooltip.right="'Duplicate this entry'">
            <i class="pi pi-copy" />
          </button>
          <button v-if="param.repeatable && groupEntries.length > 1"
            class="group-remove-btn" type="button"
            @click="removeGroupEntry(entry.key)"
            v-tooltip.right="'Remove this entry'">
            <i class="pi pi-times" />
          </button>
        </span>
      </div>
      <div class="group-entry-body">
        <template v-for="p in param.params" :key="p.key">
          <!-- Section inside group: collapsible visual box, flat data storage. Not drawn when it
               does not apply to THIS entry — incl. every child ruled out (`paramApplies`). -->
          <template v-if="p.type === 'section'">
            <template v-if="paramApplies(p, entryContext(entry.vals)?.values, context?.images)">
            <button
              class="group-section-toggle cc-section-toggle cc-eyebrow"
              @click="toggleGroupSection(entry.key, p.key, p.collapsed ?? false)"
            >
              <i :class="['pi', isGroupSectionOpen(entry.key, p.key, p.collapsed ?? false)
                ? 'pi-chevron-down' : 'pi-chevron-right']" />
              {{ p.label }}
            </button>
            <div
              v-if="isGroupSectionOpen(entry.key, p.key, p.collapsed ?? false)"
              class="group-section-body"
            >
              <ParamRenderer
                v-for="sp in p.params"
                :key="sp.key"
                :param="sp"
                :modelValue="entry.vals[sp.key]"
                @update:modelValue="updateGroupEntry(entry.key, sp.key, $event)"
                :context="entryContext(entry.vals)"
        @commit="(k, v) => emit('commit', k, v)"
        @update:groupOrder="(k, v) => emit('update:groupOrder', k, v)"
              />
            </div>
            </template>
          </template>
          <ParamRenderer
            v-else
            :param="p"
            :modelValue="entry.vals[p.key]"
            @update:modelValue="updateGroupEntry(entry.key, p.key, $event)"
            :context="entryContext(entry.vals)"
        @commit="(k, v) => emit('commit', k, v)"
        @update:groupOrder="(k, v) => emit('update:groupOrder', k, v)"
          />
        </template>
      </div>
    </div>
  </div>

  <!-- dirPath: teleported to <body>. BaseModal is `position: fixed`, which is enough at the page
       level (ManageImagesModule mounts its browser outside ModuleLayout for exactly this reason) but
       NOT from here: a param row sits deep inside the scrolled task form, and any ancestor with a
       transform/filter/will-change becomes the containing block for a fixed child and traps it.
       Teleport removes the dependency on what happens to be above this row. -->
  <Teleport to="body">
    <FileBrowser v-if="showFileBrowser" mode="file" :extensions="param.extensions ?? []"
      :dir-extensions="param.dirExtensions ?? []"
      :title="param.label ? `Select ${param.label.toLowerCase()}` : ''"
      @select="(paths: string[]) => { if (paths[0]) val = paths[0]; showFileBrowser = false }"
      @close="showFileBrowser = false" />
    <FileBrowser v-if="showDirBrowser" mode="dir"
      @select="(paths: string[]) => { if (paths[0]) val = paths[0]; showDirBrowser = false }"
      @close="showDirBrowser = false" />
  </Teleport>

</template>

<style scoped>
/* The order chips sat flush against the group heading above and the first entry below, with no rule
   of their own — they read as part of whichever neighbour you looked at first. */
.group-order-row { margin: 0.35rem 0 0.5rem; }
.group-order-label { flex: 0 0 auto; }
.group-entries-note { margin: 0 0 0.4rem; }
.param-row {
  display: flex;
  flex-direction: column;
  gap: 0.35rem;
  padding: 0.5rem 0;
  border-bottom: 1px solid var(--cc-border);
  /* so the figure button can ride on the label's line — see `.param-fig-row` */
  position: relative;
}
.param-row:last-child { border-bottom: none; }

.param-label {
  font-size: var(--cc-fs-sm);
  font-weight: 500;
  color: var(--cc-text-dim);
  display: flex;
  align-items: center;
  gap: 0.3rem;
  cursor: default;
}
.tip-icon { font-size: var(--cc-fs-2xs); opacity: 0.6; }

/* slider */
.slider-wrap {
  display: flex;
  align-items: center;
  gap: 0.5rem;
}
/* the look is the global slider base (style.css → Sliders) */
.slider { flex: 1; }
.slider-num { width: 5.5em; text-align: right; }

/* bool → shared CcToggle switch (see components/CcToggle.vue) */

/* text / select — visual styling comes from the global form base (style.css) */
.text-input, .select-input { width: 100%; }

/* placeholder */
/* section */
.param-section { border-bottom: 1px solid var(--cc-border); padding-bottom: 0.25rem; }
/* + cc-section-toggle (row) + cc-eyebrow (label tier). The band (tinted bar, rounded) is this site's:
   as a bare uppercase line the header read as one more param label, so a collapsed section went
   unnoticed between two rows. A bar reads as "a heading you can open". */
.section-toggle {
  padding: 0.35rem 0.45rem;
  margin: 0.35rem 0 0.15rem;
  background: var(--cc-surface-2);
  border-radius: var(--cc-radius-sm);
}
.section-body { padding-left: 0.5rem; border-left: 2px solid var(--cc-accent-soft); margin-left: 0.25rem; }

.picker-placeholder {
  display: flex;
  align-items: center;
  gap: 0.4rem;
  font-size: var(--cc-fs-sm);
  color: var(--cc-text-dim);
  background: var(--cc-surface-2);
  border: 1px dashed var(--cc-border);
  border-radius: var(--cc-radius-sm);
  padding: 0.35rem 0.5rem;
}

/* channel selection */
.channel-select-wrap { width: 100%; }
.channel-roles {
  width: 100%;
  display: grid;
  grid-template-columns: minmax(3rem, max-content) 1fr;
  align-items: center;
  gap: 0.3rem 0.5rem;
}
.channel-roles > .channel-empty { grid-column: 1 / -1; }
.channel-role-name { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
/* P6 — the version chip strip sits directly under the valueNameSelection <select>; the small top
   margin keeps it visually attached but distinct. Auto width so a strip with three chips doesn't
   claim a whole column. */
.version-chip-row { margin-top: 0.25rem; }
.channel-empty { font-style: italic; padding: 0.2rem 0; }
/* Generic param advisory note. Colour comes from the validated severity palette and is never the
   sole cue — a shape-distinct icon rides along (see lib/severity.ts). */
/* no font-size here: `.cc-muted` on the element already sets --cc-fs-sm, and repeating it is a
   no-op the cssScenarios shadowing detector (rightly) fails on. */
/* layout only — `InlineNote` owns the icon/text/gap and the severity colour */
.param-advisory { display: flex; }
/* InlineNote centres the severity icon against the whole text block; for a message with a `\n`
   in it (see `paramAdvisors.ts::pyramidLevelsAdvisory`) that puts the tick between the two
   lines. Anchor to the first line instead — same rendering as before for single-line messages
   (top and centre coincide). InlineNote's own scoped style enables `white-space: pre-line`. */
.param-advisory { align-items: flex-start; }
.param-advisory-flag { margin-left: 0.1rem; }
.param-advisory-action-row { margin-top: 0.25rem; }

/* Top-right of the row, where a repeatable group's own figure button sits — and OUT OF FLOW, so it
   costs no height. In flow it took a full row of the form to hold one 20px icon, directly under the
   control it belongs to. Absolute rather than moved up the template because the label cannot be
   wrapped: nesting it one level deeper stops it covering the row's control, and every toggle and chip
   row in the panel gets reported as having no hover help (`HEADING_COVERED`, utils/uiCopy.ts). */
.param-fig-row { position: absolute; top: 0.4rem; right: 0; }

/* motion-dims selector + recommendation note (gap keeps the note off the dropdown) */
.motion-dims { display: flex; flex-direction: column; gap: 0.4rem; width: 100%; }
.md-note { display: inline-flex; align-items: center; gap: 0.3rem; }
.md-note .pi { font-size: var(--cc-fs-sm); }
.md-note.warn { color: var(--cc-ink-amber); }
/* traffic-light flag: how usable is the z-axis (ok real 3D · warn borderline · fail jitter). A
   shape-distinct severity icon (canonical severity model) — colour is never the sole cue. */
.md-flag { font-size: var(--cc-fs-sm); flex: none; }

.col-group { margin-bottom: 0.4rem; }
.col-group:last-child { margin-bottom: 0; }
.col-group-title { margin: 0.15rem 0 0.25rem; }
.pop-runs { margin-bottom: 0.25rem; }
/* group */
.param-group {
  border-bottom: 1px solid var(--cc-border);
  padding-bottom: 0.35rem;
}
.group-header {
  display: flex;
  align-items: center;
  justify-content: space-between;
  padding: 0.45rem 0 0.3rem;
}

.group-actions { flex: 0 0 auto; }
.group-add-btn { transition: background 0.1s, border-color 0.1s; }   /* + cc-btn cc-btn-ghost cc-btn-icon cc-btn-micro */
.group-add-btn:hover { background: var(--cc-accent-fill); border-color: var(--cc-accent-fill); color: var(--cc-on-solid); }
.group-empty { font-style: italic; padding: 0.3rem 0; }
/* Each entry is a card: a border, an accent spine and a tinted header, with a real gap
   between cards. With a hairline border and a surface-2 header alone, two entries ran together into
   one long form and the boundary between "pass 1" and "pass 2" was easy to scroll past.
   + cc-card (surface, border, radius) — the spine and the gap are this site's. Base surface, not
   `-2`: in the light theme surface-2 turned the whole card grey against the panel. */
.group-entry {
  margin-bottom: 0.7rem;
  border-left: 3px solid var(--cc-accent-soft);
  overflow: hidden;
}
.group-entry:last-child { margin-bottom: 0.35rem; }
.group-entry-hdr {
  display: flex;
  align-items: center;
  justify-content: space-between;
  padding: 0.25rem 0.4rem;
  background: var(--cc-accent-tint);
  border-bottom: 1px solid var(--cc-border);
}
/* A filled badge, the same shape as the Order chips above (a selected ChipSelect chip, solid
   accent), so "2" here visibly IS chip "2" there — not the tinted, uppercased `.cc-label-chip`. */
.group-entry-num {
  font-size: var(--cc-fs-xs);
  font-weight: 700;
  font-family: var(--cc-mono);
  color: var(--cc-on-solid);
  background: var(--cc-accent-fill);
  border-radius: var(--cc-radius-pill);
  min-width: 1.25rem;
  padding: 0 0.4rem;
  text-align: center;
}
.group-remove-btn {
  display: flex;
  align-items: center;
  justify-content: center;
  width: 14px; height: 14px;
  border-radius: var(--cc-radius-pill);
  border: none;
  background: none;
  color: var(--cc-text-dim);
  cursor: pointer;
  font-size: var(--cc-fs-3xs);
  transition: color 0.1s;
}
.group-remove-btn:hover { color: var(--cc-ink-red); }
/* + cc-btn cc-btn-bare cc-btn-icon cc-btn-micro — accent tone on hover is the site-specific bit */
.group-dup-btn:hover:not(:disabled) { color: var(--cc-accent); }
.group-entry-body { padding: 0 0.4rem; }
.group-entry-body .param-row:last-child { border-bottom: none; }

/* + cc-section-toggle (row) + cc-eyebrow (label tier) — the band is this site's own, the same bar
   as a top-level section so "Advanced" reads as a heading in both places. */
.group-section-toggle {
  padding: 0.3rem 0.4rem;
  margin: 0.25rem 0;
  background: var(--cc-surface-2);
  border-radius: var(--cc-radius-sm);
}

.group-section-body {
  padding-left: 0.4rem;
  border-left: 2px solid var(--cc-accent-soft);
  margin-left: 0.1rem;
  margin-bottom: 0.2rem;
}

/* + cc-row cc-row-tight (the flex row) — this site owns only the field/button split.
   `.text-input` is width:100%, and cc-row wraps, so a flex-basis of `auto` made the field claim the
   whole line and pushed the Browse button onto a second row. Basis 0 + width auto lets the field
   take the leftover space instead; nowrap because a field and its own button are one control. */
.dir-path { flex-wrap: nowrap; }
.dir-path .text-input { flex: 1 1 0; width: auto; min-width: 0; }
.dir-path .cc-btn { flex: 0 0 auto; }
</style>
