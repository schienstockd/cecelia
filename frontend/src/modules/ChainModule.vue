<script setup lang="ts">
import { ref, computed, watch, onMounted, onUnmounted, onActivated, markRaw, nextTick } from 'vue'
import { useRouter } from 'vue-router'
defineOptions({ name: 'ChainModule' })
import {
  VueFlow, useVueFlow,
  type Node, type Edge, type Connection,
  type NodeMouseEvent,
  type NodeTypesObject,
} from '@vue-flow/core'
import { Background } from '@vue-flow/background'
import '@vue-flow/core/dist/style.css'
import '@vue-flow/core/dist/theme-default.css'
import ChainTaskNode from '../components/ChainTaskNode.vue'
import ChainStartNode from '../components/ChainStartNode.vue'
import ChainPicnicNode from '../components/ChainPicnicNode.vue'
import { useCopyFlash } from '../composables/useCopyFlash'
import ChainLiveNode from '../components/ChainLiveNode.vue'
import PlotSpinner from '../components/plots/PlotSpinner.vue'
import { useDelayedLoading } from '../composables/useDelayedLoading'
import ChainLiveLabel from '../components/ChainLiveLabel.vue'
import ChainQcNode from '../components/ChainQcNode.vue'
import ComingSoonBadge from '../components/ComingSoonBadge.vue'
import SummaryCanvas from '../components/canvas/SummaryCanvas.vue'
import ConfirmDeleteButton from '../components/ConfirmDeleteButton.vue'
import ParamRenderer from '../tasks/ParamRenderer.vue'
import { clampParamsToSpec, storedValueFor, topLevelDefaults, withStoredValue,
         withoutEntryUmDefaults } from '../tasks/paramValues'
import { autoUmScale, finestPixelUm } from '../tasks/umRange'
import CollapsibleSection from '../components/CollapsibleSection.vue'
import CollapsiblePanel from '../components/CollapsiblePanel.vue'
import SplitPage from '../components/SplitPage.vue'
import SelectionTable, { type SelectionColumn } from '../components/SelectionTable.vue'
import TeleportPopover from '../components/TeleportPopover.vue'
import SearchSelect from '../components/SearchSelect.vue'
import ChainFromHistoryModal from '../components/ChainFromHistoryModal.vue'
import MethodsReportModal from '../components/MethodsReportModal.vue'
import { downloadRoCrate } from '../utils/methodsReport'
import PoolThrottle from '../components/PoolThrottle.vue'
import ChipSelect, { type ChipOption } from '../components/ChipSelect.vue'
import { debouncedLatest, latestRun } from '../utils/debouncedLatest'
import { useProjectMetaStore } from '../stores/projectMeta'
import { useProjectStore } from '../stores/project'
import { useSettingsStore } from '../stores/settings'
import { tokenColour } from '../utils/colour'
import { useTaskStore, type TaskStatus } from '../stores/tasks'
import { useWsStore } from '../stores/ws'
import { useLogStore } from '../stores/log'
import type { TaskDef, ChainTemplate } from '../tasks/types'
import { taskRequiresAxes } from '../utils/taskGating'
import { assertNoAfterLive } from '../utils/queueAfter'
import { runOutputLabel, taskHandsOn, taskOutput, consumerField, acceptingParams, type ConsumerField } from '../utils/taskOutput'
import { isExcluded, includedUids, excludedReason } from '../utils/inclusion'
import type { CciaImage } from '../stores/project'
import { START_ID, isStartId, startTargetsOf, touchesStart, buildStartGraph, startDotPosition, DEFAULT_START_POS, clearCanvas } from '../utils/startDot'
import { layerLanes, layoutDag, LAYOUT_VARIANTS, EDITOR_GRID, ancestorsOf, type LayoutVariant } from '../utils/dagLayout'
import { createUndoStack } from '../utils/undoStack'
import { prospectivePops } from '../utils/chainProspective'
import { nudgesSelection } from '../utils/typingTarget'
import { undoKey } from '../utils/undoKey'
import { useWindowListener } from '../composables/useKeepAlive'
import { withChainProducedModels } from '../utils/chainModelOptions'
import { waitingByNode, continueFrame } from '../utils/chainManual'
import { chainRunsToCheck, continuedSteps, groupByImage, type PastChainRun, type PreflightProblem } from '../utils/chainPreflight'
import { chainNameTaken } from '../utils/chainFromHistory'
import BaseModal from '../components/BaseModal.vue'
import CcToggle from '../components/CcToggle.vue'
import { profileStorage } from '../utils/profileStorage'
import { confirmTrackEdits } from '../lib/trackEditsGuard'
import { REUSE_PREF_KEY, readReusePref, reusedOf, withReuse } from '../utils/chainReuse'
import InlineNote from '../components/InlineNote.vue'
import { isLiveStatus } from '../lib/taskStatus'
import { moduleRouteFor } from '../utils/moduleRoute'
import { NAV_GROUPS, navItemFor } from '../lib/navGroups'
import { stepPages, nextStepGroups } from '../utils/chainNextStep'
import { fetchVersions } from '../utils/versions'
import { parseAuthorStamp, authorSummary, profileLabel } from '../utils/authorStamp'
import { NEUTRAL } from '../plots/fixedColours'
import { getJson, postJson, tryApi } from '../utils/api'
import { runQcPass, type QcCount } from '../utils/chainQcCounts'

// ── Stores & composables ─────────────────────────────────────────────────────

const projectMeta = useProjectMetaStore()
const project     = useProjectStore()
const taskStore   = useTaskStore()
const ws          = useWsStore()
const log         = useLogStore()

// ── Tab: "edit" | "live" ─────────────────────────────────────────────────────
const activeTab = ref<'edit' | 'live'>('edit')
const tabOptions = computed<ChipOption[]>(() => {
  const running = chainTasks.value.filter(t => t.status === 'running').length
  // a step waiting for the user is the thing to go and look at, so it takes the badge
  const waiting = chainTasks.value.filter(t => t.status === 'waiting').length
  return [
    { value: 'edit', label: 'Edit', icon: 'pi pi-pencil' },
    { value: 'live', label: 'Live', icon: 'pi pi-bolt', badge: (waiting || running) || undefined },
  ]
})

// live scheduler throttle — same PoolThrottle popover as the Task Manager / module pages,
// off the live toolbar so pool limits can be nudged while a chain run is in flight
const throttleBtn  = ref<HTMLElement | null>(null)
const throttleOpen = ref(false)

// Same popover next to the Resource pool select in the edit-side node config, so a user picking
// `gpu` for a segmentation node can nudge its pool's limit right there without hopping over to the
// Live tab. Separate anchor + state so switching tabs cannot leave a stale-anchored popover open.
const poolThrottleBtn  = ref<HTMLElement | null>(null)
const poolThrottleOpen = ref(false)

const {
  nodes, edges,
  addNodes, addEdges, removeNodes, removeEdges,
  findNode, updateNode, toObject,
  onConnect, onConnectStart, onConnectEnd, onEdgeDoubleClick, onNodeDragStart, onSelectionDragStart, getSelectedNodes, getSelectedEdges,
  screenToFlowCoordinate, setCenter, fitView, onNodesInitialized,
} = useVueFlow({ id: 'chain-whiteboard' })

// eslint-disable-next-line @typescript-eslint/no-explicit-any
const nodeTypes: NodeTypesObject = {
  task:      markRaw(ChainTaskNode)   as any,
  start:     markRaw(ChainStartNode)  as any,
  picnic:    markRaw(ChainPicnicNode) as any,
  live:      markRaw(ChainLiveNode)   as any,
  liveLabel: markRaw(ChainLiveLabel)  as any,
  qc:        markRaw(ChainQcNode)      as any,
}

// ── Live view ─────────────────────────────────────────────────────────────────

const selectedRunId = ref<string>('')
// the run whose draft Methods is open (`MethodsReportModal`); '' = closed
const methodsRunId = ref<string>('')
// a run's RO-Crate download in flight (`downloadRoCrate`, docs/ANALYSIS.md → *RO-Crate export*)
const crateBusy = ref(false)
const exportRoCrate = (runId: string) => projectMeta.current?.uid && downloadRoCrate(projectMeta.current.uid, runId, crateBusy)

// A run's tasks come from ONE of two sources: the in-memory task store (a run happening/just
// happened this session) OR a persisted run.json loaded from disk (a past run — survives reload).
// Both are normalised to this shape so the layout/nodes/edges code is source-agnostic.
interface LiveTaskLike {
  id: string; chainRunId: string; chainNodeId: string; imageUid: string
  funName: string; label?: string; status: TaskStatus
  startedAt?: number; finishedAt?: number; chainName?: string
  reused?: string        // the past run's task id when this node reused it ("Reuse unchanged steps")
}

// Live tasks (from WS events) for this project.
const chainTasks = computed(() =>
  taskStore.tasks.filter(t => !!t.chainRunId && t.projectUid === projectMeta.current?.uid)
)
const liveRunIds = computed(() => [...new Set(chainTasks.value.map(t => t.chainRunId!))])

// Persisted runs listed from disk (GET /api/chains/runs) + a cache of fully-loaded ones.
interface RunMeta { runId: string; chainName: string; createdAt: number; imageCount: number; by?: string; resumedBy?: string }
interface LoadedRun { chainName: string; createdAt: number; nodes: LiveTemplateNode[]; edges: { from: string; to: string }[]; tasks: LiveTaskLike[] }
const persistedRuns = ref<RunMeta[]>([])
const loadedRuns = ref<Map<string, LoadedRun>>(new Map())
// What the Live view is waiting for, so an empty view can tell "loading" and "failed" from "nothing here"
const runListLoading = ref(false)
const runListFailed = ref(false)
const loadingRunId = ref('')
const failedRunId = ref('')
// A new run between Run and its first event. No run is selected meanwhile, so the view can't pass off the
// previous one as the one just started. `error` set = it never started; that stays until a run is picked.
const startingRun = ref<{ chain: string; known: Set<string>; error?: string } | null>(null)

async function loadRunList() {
  const uid = projectMeta.current?.uid
  if (!uid) { persistedRuns.value = []; return }
  runListLoading.value = true
  try {
    const res = await tryApi(getJson<{ runs?: RunMeta[] } | null>('/api/chains/runs', { query: { projectUid: uid } }))
    runListFailed.value = !res.ok
    if (res.ok) persistedRuns.value = res.data?.runs ?? []
  } catch { runListFailed.value = true } finally { runListLoading.value = false }
}

// Load a persisted run's frozen template + per-node status, synthesising task-like entries.
async function loadRun(runId: string) {
  if (loadedRuns.value.has(runId)) return
  const uid = projectMeta.current?.uid
  if (!uid) return
  loadingRunId.value = runId
  failedRunId.value = ''
  try {
    const res = await tryApi(getJson<PastChainRun & { chainName: string; createdAt: number
      nodes: LiveTemplateNode[]; edges: { from: string; to: string }[]
      reused?: Record<string, Record<string, string>> }>('/api/chains/run', { query: { projectUid: uid, runId } }))
    if (!res.ok) { failedRunId.value = runId; return }
    const r = res.data
    const nodeFn = new Map(r.nodes.map(n => [n.id, n.fn]))
    const labelOf = (fn: string) => allTaskDefs.value.find(d => d.fun_name === fn)?.label ?? fn.split('.').pop() ?? fn
    const tasks: LiveTaskLike[] = []
    for (const [uid2, nm] of Object.entries(r.imageStates)) {
      for (const [nid, status] of Object.entries(nm)) {
        const fn = nodeFn.get(nid) ?? nid
        tasks.push({ id: `${runId}:${nid}:${uid2}`, chainRunId: runId, chainNodeId: nid,
          imageUid: uid2, funName: fn, label: labelOf(fn), status: status as TaskStatus, chainName: r.chainName,
          reused: reusedOf(r.reused, uid2, nid) })
      }
    }
    const m = new Map(loadedRuns.value)
    m.set(runId, { chainName: r.chainName, createdAt: r.createdAt, nodes: r.nodes, edges: r.edges, tasks })
    loadedRuns.value = m
  } catch { failedRunId.value = runId } finally {
    if (loadingRunId.value === runId) loadingRunId.value = ''     // a later pick may be loading by now
  }
}

// Dropdown options: persisted runs ∪ live runs, newest first, each with a timestamp for context.
interface RunOption { runId: string; chainName: string; createdAt: number; live: boolean; by?: string; resumedBy?: string }
const runOptions = computed<RunOption[]>(() => {
  const map = new Map<string, RunOption>()
  for (const r of persistedRuns.value)
    map.set(r.runId, { runId: r.runId, chainName: r.chainName, createdAt: r.createdAt, live: false,
                       by: r.by, resumedBy: r.resumedBy })
  for (const id of liveRunIds.value) {
    const t = chainTasks.value.find(t => t.chainRunId === id)
    const created = map.get(id)?.createdAt ?? (t?.startedAt ? t.startedAt.getTime() / 1000 : 0)
    // a run this session saw launch isn't persisted-listed yet — its rows carry who started it
    map.set(id, { by: t?.by, ...map.get(id), runId: id, chainName: t?.chainName ?? map.get(id)?.chainName ?? '',
                  createdAt: created, live: true })
  }
  return [...map.values()].sort((a, b) => b.createdAt - a.createdAt)
})

function fmtRunTime(sec: number): string {
  if (!sec) return ''
  return new Date(sec * 1000).toLocaleString(undefined,
    { month: 'short', day: 'numeric', hour: '2-digit', minute: '2-digit' })
}
function runLabel(o: RunOption): string {
  const base = o.chainName ? `${o.chainName} / ${o.runId}` : o.runId
  const ts = fmtRunTime(o.createdAt)
  const by = profileLabel(o.by)
  const re = profileLabel(o.resumedBy)
  const who = `${by ? ` · by ${by}` : ''}${re && re !== by ? ` · resumed by ${re}` : ''}`
  return `${base}${ts ? ` · ${ts}` : ''}${who}${o.live ? ' · live' : ''}`
}

// Tasks for the selected run. Persisted (run.json) is the full frozen graph; live (task store) is
// this session's in-flight nodes. On a RESUME both exist: only the re-run nodes emit live events, so
// we OVERLAY live status onto the persisted snapshot (by node+image) rather than replacing it — else
// the skipped :done nodes would vanish from the graph while the resumed section runs.
const selectedRunTasks = computed<LiveTaskLike[]>(() => {
  const rid = selectedRunId.value
  if (!rid) return []
  const live = chainTasks.value.filter(t => t.chainRunId === rid).map(t => ({
    id: t.id, chainRunId: t.chainRunId!, chainNodeId: t.chainNodeId!, imageUid: t.imageUid,
    funName: t.funName, label: t.label, status: t.status,
    startedAt: t.startedAt?.getTime(), finishedAt: t.finishedAt?.getTime(), chainName: t.chainName,
    reused: t.reusedFrom,
  } as LiveTaskLike))
  const persisted = loadedRuns.value.get(rid)?.tasks ?? []
  if (!live.length) return persisted
  if (!persisted.length) return live
  const key = (t: LiveTaskLike) => `${t.chainNodeId}::${t.imageUid}`
  const liveByKey = new Map(live.map(t => [key(t), t]))
  const persistedKeys = new Set(persisted.map(key))
  const merged = persisted.map(t => liveByKey.get(key(t)) ?? t)     // live wins where present
  for (const t of live) if (!persistedKeys.has(key(t))) merged.push(t)   // + any brand-new node
  return merged
})

// Auto-select: focus a newly-appeared live run; else keep a valid selection, else newest.
watch(runOptions, (opts, old) => {
  if (!opts.length) return
  const starting = startingRun.value
  if (starting) {
    const mine = opts.find(o => o.live && !starting.known.has(o.runId) && o.chainName === starting.chain)
    if (mine) { startingRun.value = null; selectedRunId.value = mine.runId }
    return
  }
  const fresh = opts.find(o => o.live && !(old ?? []).some(p => p.runId === o.runId))
  if (fresh) { selectedRunId.value = fresh.runId; return }
  if (!opts.some(o => o.runId === selectedRunId.value)) selectedRunId.value = opts[0].runId
}, { immediate: true })

// Call before sending `chain:run` for a NEW run (a resume keeps its run). Offline, `ws.send` drops the message.
function awaitNewRun(chain: string) {
  startingRun.value = { chain, known: new Set(runOptions.value.map(o => o.runId)),
                        error: ws.status === 'connected' ? undefined : 'not connected to Cecelia' }
  selectedRunId.value = ''
}
function pickRun(runId: string) { startingRun.value = null; selectedRunId.value = runId }

// A refusal before the run exists names no chain. `done` with no run seen = nothing was left to run.
function onNewRunEnded(data: Record<string, unknown>) {
  const s = startingRun.value
  if (!s || (data.chain && data.chain !== s.chain)) return
  if (data.type === 'chain:run:failed') startingRun.value = { ...s, error: String(data.error || 'unknown error') }
  else { startingRun.value = null; void loadRunList() }
}
const offNewRun = ['chain:run:failed', 'chain:run:done'].map(t => { ws.on(t, onNewRunEnded); return () => ws.off(t, onNewRunEnded) })
onUnmounted(() => offNewRun.forEach(off => off()))

// ── Live-run layout: rows = images, columns = tasks in execution order ──────────
// The run reads left→right along the chain (import → … → segment), one row per image, with edges
// linking each row's tasks so fan-out (one node → two branches) is visible. Node order and edges
// come from the run's chain template; fetched by name (falls back to a task-derived layout if the
// template is gone). Copy run ID lets you reference a run in logs / REPL (load_chain_run).

interface LiveTemplateNode { id: string; fn: string; params?: Record<string, unknown>; scope?: string }
interface LiveTemplate { nodes: LiveTemplateNode[]; edges: { from: string; to: string }[] }
const liveTemplate = ref<LiveTemplate | null>(null)

// topoOrder + the layer/lane maths live in utils/dagLayout.ts — one geometry for the Live grid and the
// Edit canvas. See its header for why the editor needs it at all.

// Template (column order + edges) for the selected run. A persisted run carries its own FROZEN
// template (nodes/edges from run.json); a live run fetches the current template by chain name.
watch(selectedRunId, async (runId) => {
  liveTemplate.value = null
  if (!runId) return
  const uid = projectMeta.current?.uid
  if (!uid) return
  const isLive = liveRunIds.value.includes(runId)
  if (!isLive) await loadRun(runId)                 // persisted → load template + states from disk
  const loaded = loadedRuns.value.get(runId)
  if (loaded) { liveTemplate.value = { nodes: loaded.nodes, edges: loaded.edges }; return }
  const chain = chainTasks.value.find(t => t.chainRunId === runId)?.chainName
  if (!chain) return
  try {
    // quiet 404: a past run keeps its chain's old name after a rename or delete
    const res = await tryApi(getJson<LiveTemplate>('/api/chains/get', { query: { projectUid: uid, name: chain }, quiet: [404] }))
    if (!res.ok) return
    const t = res.data
    liveTemplate.value = { nodes: t.nodes ?? [], edges: t.edges ?? [] }
  } catch { /* fall back to task-derived layout (no edges) */ }
}, { immediate: true })

const LIVE = { colW: 190, laneH: 84, bandGap: 30, padX: 150, padY: 40 }

function imageName(uid: string): string {
  for (const s of project.sets) {
    const img = s.images.find(i => i.uid === uid)
    if (img) return img.name
  }
  return uid.slice(0, 8)
}

// A distinguishing suffix for a node — the value_name it produces (or consumes), so the two
// branches of a fan-out (same fn, different output like "T" vs "default") are told apart.
function nodeVariant(nodeId: string): string {
  const n = liveTemplate.value?.nodes.find(x => x.id === nodeId)
  const p = (n?.params ?? {}) as Record<string, unknown>
  return runOutputLabel(defFor(n?.fn ?? ''), p) || String(p.valueName ?? '')
}

// Layered layout of the run's DAG (shared by nodes + edges):
//   layer = longest path from a root  → the X column (execution depth)
//   lane  = index of the node within its layer → the Y offset inside an image's band
// Fan-out siblings share a layer (same column) but get different lanes, so a branch visibly
// splits into parallel tracks. Each image is one band; a band is `bandLanes` tall.
const liveLayout = computed(() => {
  const tasks = selectedRunTasks.value
  const taskNodeIds = new Set(tasks.map(t => t.chainNodeId))
  const tmpl = liveTemplate.value
  let nodes: LiveTemplateNode[] = tmpl?.nodes.filter(n => taskNodeIds.has(n.id)) ?? []
  let edges = tmpl?.edges.filter(e => taskNodeIds.has(e.from) && taskNodeIds.has(e.to)) ?? []
  if (!nodes.length) {   // fallback: no template → linear, no edges
    nodes = [...taskNodeIds].map(id => ({ id, fn: '' }))
    edges = []
  }
  const { layer, lane, maxLane: bandLanes } = layerLanes(nodes, edges)
  const imageIds = [...new Set(tasks.map(t => t.imageUid))]
    .sort((a, b) => imageName(a).localeCompare(imageName(b)))
  return { tasks, edges, layer, lane, bandLanes, imageIds }
})

const liveNodes = computed<Node[]>(() => {
  const { tasks, layer, lane, bandLanes, imageIds } = liveLayout.value
  if (!tasks.length) return []
  const rowOf   = new Map(imageIds.map((id, i) => [id, i]))
  const bandH   = bandLanes * LIVE.laneH
  const gridTop = LIVE.padY + qcBandH.value        // leave room for the QC band above the grid
  const bandY   = (r: number) => gridTop + r * (bandH + LIVE.bandGap)
  const nodes: Node[] = []

  // QC band: for each QC-producing column, one thumbnail per value_name (B, T, …) stacked vertically,
  // aligned to the column, above the grid.
  if (showQc.value) {
    for (const col of qcColumns.value) {
      qcValueNames.value.forEach((vn, i) => {
        const s = qcData.value.get(qcKey(col.nodeId, vn)) ?? {}
        nodes.push({
          id: `qc:${col.nodeId}::${vn}`, type: 'qc',
          position: { x: LIVE.padX + col.layer * LIVE.colW, y: 10 + i * QC_THUMB_H },
          data: { label: col.label, valueName: vn,
                  total: s.total, values: s.values, imageCount: s.imageCount, loading: s.loading },
          draggable: false, selectable: false, connectable: false,
        })
      })
    }
  }

  // Row header (image name), vertically centred in the band.
  imageIds.forEach(uid => nodes.push({
    id: `row:${uid}`, type: 'liveLabel',
    position: { x: 8, y: bandY(rowOf.get(uid)!) + (bandH - 20) / 2 },
    data: { text: imageName(uid), sub: uid.slice(0, 6), kind: 'row' },
    draggable: false, selectable: false, connectable: false,
  }))
  // Task nodes, placed at (layer → x, lane → y within band).
  for (const t of tasks) {
    const L = layer.get(t.chainNodeId)
    const K = lane.get(t.chainNodeId)
    const r = rowOf.get(t.imageUid)
    if (L === undefined || K === undefined || r === undefined) continue
    nodes.push({
      id: t.id, type: 'live',
      position: { x: LIVE.padX + L * LIVE.colW, y: bandY(r) + K * LIVE.laneH },
      data: {
        fn: t.funName, label: t.label, variant: nodeVariant(t.chainNodeId),
        imageUid: t.imageUid, status: t.status, reused: t.reused,
        startedAt: t.startedAt, finishedAt: t.finishedAt,
        nodeId: t.chainNodeId,                       // template node id — for "resume from here"
        // a parked manual step: its prompt, and a Continue for this image (or the whole set)
        ...(t.status === 'waiting' ? {
          prompt:     manualOf(t.funName)?.prompt,
          onContinue: () => continueStep(t.chainNodeId, isSetNode(t.chainNodeId) ? undefined : t.imageUid),
          // …and where to do the work: the spec's `manual.open` page, with this image selected
          ...(manualRoute(t.funName) ? {
            onOpen:    () => openManualTarget(t.funName, t.imageUid),
            openLabel: navItemFor(NAV_GROUPS, manualRoute(t.funName)!)?.label,
            openIcon:  navItemFor(NAV_GROUPS, manualRoute(t.funName)!)?.icon,
          } : {}),
        } : {}),
        restart: t.chainNodeId === restartNodeId.value ? 'start'
               : rerunNodeIds.value.has(t.chainNodeId) ? 'rerun' : undefined,
      },
      draggable: false, selectable: false, connectable: false,
    })
  }
  return nodes
})

// Nothing drawn yet and a request is out: the wheel, after the usual delay (docs/UI.md → Plot loading state)
const liveLoading = computed(() => activeTab.value === 'live' && !liveNodes.value.length
  && !startingRun.value?.error
  && (!!startingRun.value || runListLoading.value || (!!selectedRunId.value && loadingRunId.value === selectedRunId.value)))
const showLiveSpinner = useDelayedLoading(liveLoading)
const liveEmptyText = computed(() =>
  startingRun.value?.error ? `${startingRun.value.chain} did not start: ${startingRun.value.error}`
    : !selectedRunId.value ? (runListFailed.value ? 'The run history could not be loaded.' : 'No runs yet — start a chain run to see progress.')
    : failedRunId.value === selectedRunId.value ? 'This run could not be loaded.'
      : 'No nodes for this run yet.')

// Edges: each DAG edge replicated per image band, linking that band's task nodes. A fan-out node
// (driftCorrect → two segmentations) has two outgoing edges to two lanes → a visible split.
const liveEdges = computed<Edge[]>(() => {
  const { tasks, edges, imageIds } = liveLayout.value
  if (!edges.length || !tasks.length) return []
  const idOf = new Map(tasks.map(t => [`${t.chainNodeId}::${t.imageUid}`, t.id]))
  const out: Edge[] = []
  for (const uid of imageIds) {
    for (const e of edges) {
      const s = idOf.get(`${e.from}::${uid}`)
      const d = idOf.get(`${e.to}::${uid}`)
      if (s && d) out.push({
        id: `${s}->${d}`, source: s, target: d,
        style: { stroke: 'var(--cc-border)', strokeWidth: 1.5 },
      })
    }
  }
  return out
})

const { isCopied: runIdCopied, copy: copyRun } = useCopyFlash()
async function copyRunId() {
  const id = selectedRunId.value
  if (id && await copyRun(id)) log.info(`Copied run ID ${id}`, { source: 'chains' })
}

// ── Live QC row ────────────────────────────────────────────────────────────────
// A task whose def declares `qcPlot` gets an aggregate QC thumbnail in a band above the grid,
// aligned to its column (segmentation → cell count over the run's images). Toggle to show/hide;
// click a thumbnail to expand the full QC panel. Refreshes as images clear the stage (incremental).
const showQc = ref(true)
const qcData = ref<Map<string, QcCount>>(new Map())          // keyed by `${nodeId}::${valueName}`
const qcExpand = ref<{ label: string; valueName: string; imageUids: string[] } | null>(null)
const qcKey = (nodeId: string, vn: string) => `${nodeId}::${vn}`

function defFor(fn: string) { return allTaskDefs.value.find(d => d.fun_name === fn) }

// The segmentations (value_names) produced in this run, discovered from the canonical populations
// picker (popType=labels → one entry per value_name). Segmentations are shared across the run's
// images (same pipeline), so the first image is representative. Drives one QC thumbnail per value_name.
const qcValueNames = ref<string[]>([])
// latest-wins: a run or image switch whose earlier reply lands last must not show that run's segmentations
const qcValueNamesLoader = latestRun<{ uid: string; first: string }>(async ({ uid, first }, isCurrent, signal) => {
  let names: string[] = []
  try {
    const res = await tryApi(getJson<{ valueName: string }[]>('/api/plots/populations',
      { query: { projectUid: uid, imageUid: first, popType: 'labels' }, signal }))
    names = (res.ok ? res.data ?? [] : []).map(g => g.valueName)
  } catch { names = [] }
  if (isCurrent()) qcValueNames.value = names
})
onUnmounted(() => qcValueNamesLoader.cancel())
function loadQcValueNames() {
  const uid = projectMeta.current?.uid
  const first = liveLayout.value.imageIds[0]
  if (!uid || !first) { qcValueNamesLoader.cancel(); qcValueNames.value = []; return }
  void qcValueNamesLoader.run({ uid, first })
}

// QC-producing columns in the selected run: distinct nodes whose task declares a qcPlot.
const qcColumns = computed(() => {
  const { tasks, layer } = liveLayout.value
  const seen = new Map<string, { nodeId: string; label: string; layer: number }>()
  for (const t of tasks) {
    if (seen.has(t.chainNodeId)) continue
    const def = defFor(t.funName)
    if (def?.qcPlot) seen.set(t.chainNodeId, {
      nodeId: t.chainNodeId, label: def.label ?? t.funName, layer: layer.get(t.chainNodeId) ?? 0,
    })
  }
  return [...seen.values()]
})
// Each QC column shows one thumbnail per value_name (B, T, …), stacked vertically. Band height fits
// the tallest stack.
const QC_THUMB_H = 92
const qcBandH = computed(() =>
  (showQc.value && qcColumns.value.length && qcValueNames.value.length)
    ? qcValueNames.value.length * QC_THUMB_H : 0)

// The QC cell count per image for each (QC column × value_name) of the selected run — one pass is
// `runQcPass` (utils/chainQcCounts). Debounced; re-runs as tasks complete so the count fills in during
// a live run.
// Coalesced (utils/debouncedLatest, docs/UI.md → *Continuous controls*): the triggers below arrive in
// bursts during a live run (a completed task bumps `doneCount`), and one pass is images × columns ×
// value_names requests — never two passes at once; `isCurrent()` drops a pass the next one replaced,
// and `signal` stops its requests.
const qcRun = debouncedLatest<void>((_a, isCurrent, signal) => fetchQcData(isCurrent, signal), { wait: 250 })
const scheduleQcFetch = () => qcRun.schedule()
onUnmounted(() => qcRun.cancel())

async function fetchQcData(isCurrent: () => boolean, signal: AbortSignal) {
  const uid = projectMeta.current?.uid
  const { imageIds } = liveLayout.value
  if (!uid || !showQc.value || !qcColumns.value.length || !imageIds.length || !qcValueNames.value.length) return
  const cells = qcColumns.value.flatMap(col => qcValueNames.value.map(vn => ({ key: qcKey(col.nodeId, vn), valueName: vn })))
  await runQcPass(uid, imageIds, cells, {
    isCurrent, signal,
    update: (key, f) => { const m = new Map(qcData.value); m.set(key, f(m.get(key))); qcData.value = m },
  })
}

// Refresh when the run, its completed-task count, the toggle, or the discovered value_names change.
const doneCount = computed(() => selectedRunTasks.value.filter(t => t.status === 'done').length)
watch([selectedRunId, () => liveLayout.value.imageIds.join(',')], loadQcValueNames, { immediate: true })
watch([selectedRunId, showQc, doneCount, qcColumns, qcValueNames],
      () => { qcData.value = new Map(); scheduleQcFetch() })

// A live-graph node click does one of two things by node type:
//  • a QC thumbnail (`qc:${nodeId}::${valueName}`) → expand the full segmentation QC canvas;
//  • a task node → pick/unpick it as the RESUME START NODE (re-run from here). The picked node and
//    everything downstream are then highlighted so it's obvious what a Resume will re-run.
function onLiveNodeClick(node: { id: string; data?: Record<string, unknown> }) {
  if (node.id.startsWith('qc:')) {
    const [, vn] = node.id.slice(3).split('::')
    if (!vn) return
    qcExpand.value = { label: 'Segmentation QC', valueName: vn, imageUids: liveLayout.value.imageIds }
    return
  }
  const nid = node.data?.nodeId as string | undefined
  if (!nid || resumeBusy.value) return                          // no picking a start node mid-run
  restartNodeId.value = restartNodeId.value === nid ? null : nid
}

// ── Resume ───────────────────────────────────────────────────────────────────
// The chosen "resume from here" node (a chain template node id), and everything downstream of it —
// what a Resume with a start node will re-run. Used to highlight the graph and label the button.
const restartNodeId = ref<string | null>(null)
const rerunNodeIds = computed<Set<string>>(() => {
  const start = restartNodeId.value
  const edges = liveTemplate.value?.edges
  if (!start || !edges) return new Set()
  const succ = new Map<string, string[]>()
  for (const e of edges) (succ.get(e.from) ?? succ.set(e.from, []).get(e.from)!).push(e.to)
  const out = new Set<string>([start]); const q = [start]
  while (q.length) { for (const c of succ.get(q.shift()!) ?? []) if (!out.has(c)) { out.add(c); q.push(c) } }
  return out
})
const restartLabel = computed(() => {
  if (!restartNodeId.value) return ''
  const n = liveTemplate.value?.nodes.find(nn => nn.id === restartNodeId.value)
  return n ? (allTaskDefs.value.find(d => d.fun_name === n.fn)?.label ?? n.fn.split('.').pop() ?? n.fn) : ''
})
// A run is busy (can't resume) while any of its nodes are running/queued — or parked: that run is still
// live, and a Continue (which resumes a run that is no longer live by itself) is the way on.
const resumeBusy = computed(() =>
  selectedRunTasks.value.some(t => isLiveStatus(t.status)))

// ── Manual steps (docs/SCHEDULER.md → Manual steps) ──────────────────────────
const manualOf = (fn: string) => allTaskDefs.value.find(d => d.fun_name === fn)?.manual
// a set-scope step parks once for all images, so its Continue never names one
const isSetNode = (nodeId: string) =>
  liveTemplate.value?.nodes.find(nn => nn.id === nodeId)?.scope === 'set'
const waitingSteps = computed(() => waitingByNode(selectedRunTasks.value))
const waitingCount = computed(() => [...waitingSteps.value.values()].reduce((n, u) => n + u.length, 0))
const continueStep = (nodeId: string, imageUid?: string) => continueSteps([nodeId], imageUid)
// A tracking step after the parked one replaces edits made while it waited, so this asks too.
async function continueSteps(nodeIds: string[], imageUid?: string) {
  const uid = projectMeta.current?.uid
  const rid = selectedRunId.value
  // a run no longer live is resumed by Continue: that runs everything unfinished, on every image
  const live = chainTasks.value.some(t => t.chainRunId === rid && isLiveStatus(t.status))
  if (!uid || !rid || !await okToRepeat(uid, rid, run =>
    live ? continuedSteps(run, nodeIds, imageUid) : (_, status) => status !== 'done')) return
  for (const nodeId of nodeIds) ws.send(continueFrame(uid, rid, nodeId, imageUid))
}
// The page a manual step's `open` names, or null when it names none this app can route to.
const router = useRouter()
function manualRoute(fn: string): string | null {
  const mod = manualOf(fn)?.open
  if (!mod) return null
  const path = moduleRouteFor(mod) ?? `/${mod}`
  return router.resolve(path).matched.length ? path : null
}
// Go there with this image selected (the page's ModuleLayout reads its per-module selection on mount).
function openManualTarget(fn: string, imageUid: string) {
  const path = manualRoute(fn)
  const mod  = manualOf(fn)?.open
  if (!path || !mod) return
  const setUid = project.setUidOfImage(imageUid)
  if (setUid) project.focusImages(mod, setUid, [imageUid])
  void router.push(path)
}
const continueAll = () => continueSteps([...waitingSteps.value.keys()])
// clear the start-node pick when switching runs (it refers to the selected run's template)
watch(selectedRunId, () => { restartNodeId.value = null })

// Replay, Resume and Continue run steps without the pre-flight, so they ask about hand edits themselves.
// Read from the run's own record: the graph on screen may show the chain as it is saved now.
async function okToRepeat(uid: string, runId: string, again: (run: PastChainRun) => Parameters<typeof chainRunsToCheck>[2]) {
  const res = await tryApi(getJson<PastChainRun>('/api/chains/run', { query: { projectUid: uid, runId } }))
  return !res.ok || confirmTrackEdits(chainRunsToCheck(uid, res.data, again(res.data)))
}

async function resumeRun() {
  const uid = projectMeta.current?.uid
  const rid = selectedRunId.value
  if (!uid || !rid || resumeBusy.value) return
  const start = restartNodeId.value, rerun = rerunNodeIds.value
  if (!await okToRepeat(uid, rid, () => (nodeId, status) => status !== 'done' || rerun.has(nodeId))) return
  ws.send({
    type:       'chain:run',
    projectUid: uid,
    runId:      rid,
    ...(start ? { startNode: start } : {}),
  })
  restartNodeId.value = null
}

// Replay: a NEW run of the selected run's frozen template + recorded overrides, on its images
// (`fromRun`, docs/SCHEDULER.md → Replay). The current template is not read.
async function replayRun() {
  const uid = projectMeta.current?.uid
  const rid = selectedRunId.value
  if (!uid || !rid || !await okToRepeat(uid, rid, () => () => true)) return
  awaitNewRun(runOptions.value.find(o => o.runId === rid)?.chainName ?? '')
  ws.send({ type: 'chain:run', projectUid: uid, fromRun: rid })
}

// ── Chain list & selection ───────────────────────────────────────────────────

const chainNames   = ref<string[]>([])
const chainListLoading = ref(false)
const chainListFailed = ref(false)
const showChainListSpinner = useDelayedLoading(chainListLoading)
const noChainsText = computed(() => chainListFailed.value ? 'Chains could not be loaded' : 'No chains yet')
const activeChain  = ref<string>('')
const newChainName = ref<string>('')
const showNewInput = ref(false)
// One inline name input serves BOTH create and rename — same field, same keys, different verb.
const nameMode = ref<'create' | 'rename'>('create')

// A rename is only unsafe for a run of THIS chain that is in flight: the Live view fetches the
// current template by name for its column layout. Persisted runs carry their own frozen template,
// so they are unaffected (and keep their original chainName — what they ran as).
const chainHasLiveRun = computed(() =>
  chainTasks.value.some(t => t.chainName === activeChain.value && isLiveStatus(t.status)))

function openNameInput(mode: 'create' | 'rename') {
  if (mode === 'rename' && (!activeChain.value || chainHasLiveRun.value)) return
  // Clicking the same button again closes it (it was a toggle before this served two modes).
  if (showNewInput.value && nameMode.value === mode) { closeNameInput(); return }
  nameMode.value = mode
  newChainName.value = mode === 'rename' ? activeChain.value : ''
  showNewInput.value = true
}

function closeNameInput() {
  showNewInput.value = false
  newChainName.value = ''
}

// never replace a chain the user already has — the server refuses one too (409)
const nameTaken = computed(() =>
  chainNameTaken(newChainName.value, chainNames.value, nameMode.value === 'rename' ? activeChain.value : ''))

const submitName = () => {
  if (nameTaken.value) return
  return nameMode.value === 'rename' ? renameChain() : createChain()
}
const saving       = ref(false)

async function loadChainList() {
  const uid = projectMeta.current?.uid
  if (!uid) { chainNames.value = []; return }
  chainListLoading.value = true
  chainListFailed.value = false
  try {
    // quiet: the catch below logs the failure itself
    const data = await getJson<{ chains: string[] }>('/api/chains', { query: { projectUid: uid }, quiet: true })
    chainNames.value = data.chains ?? []
    if (chainNames.value.length && !chainNames.value.includes(activeChain.value)) {
      await switchChain(chainNames.value[0])
    }
  } catch (e) {
    chainListFailed.value = true
    log.warn(`Could not load chain list: ${e}`, { source: 'chains' })
  } finally { chainListLoading.value = false }
}

async function switchChain(name: string) {
  if (!name) return
  activeChain.value = name
  await loadChain(name)
}

// "by alice · edited by bob" for the open chain — the server stamps it, so re-read after a save.
const chainAuthor = ref('')
async function refreshChainAuthor(name: string) {
  const uid = projectMeta.current?.uid
  if (!uid || !name) return
  try {
    const res = await tryApi(getJson<{ createdBy?: unknown; updatedBy?: unknown }>('/api/chains/get',
      { query: { projectUid: uid, name } }))
    if (!res.ok) return
    const raw = res.data
    if (activeChain.value === name)
      chainAuthor.value = authorSummary(parseAuthorStamp(raw.createdBy), parseAuthorStamp(raw.updatedBy))
  } catch { /* non-critical */ }
}

async function loadChain(name: string) {
  chainAuthor.value = ''
  const uid = projectMeta.current?.uid
  if (!uid) return
  try {
    // quiet: the catch below logs the failure itself
    const tmpl = await getJson<ChainTemplate & { positions?: Record<string, {x:number; y:number}>
                                                 createdBy?: unknown; updatedBy?: unknown }>('/api/chains/get',
      { query: { projectUid: uid, name }, quiet: true })
    await applyTemplate(tmpl, tmpl.positions ?? {})
    chainAuthor.value = authorSummary(parseAuthorStamp(tmpl.createdBy), parseAuthorStamp(tmpl.updatedBy))
  } catch (e) {
    log.warn(`Could not load chain "${name}": ${e}`, { source: 'chains' })
  }
}

// the single UML start dot (an initial node, not a task) — START_ID + pure round-trip in utils/startDot
const hasStartNode = computed(() => nodes.value.some(n => n.id === START_ID))

// Add the start dot once, near the top-left; the user drags it and links it to the first task(s).
function addStartNode() {
  if (hasStartNode.value) return
  recordEdit()
  addNodes([{ id: START_ID, type: 'start', position: DEFAULT_START_POS, data: {} }])
}

// Empty the canvas and wait for the unmount — the only way a full clear is done (see clearCanvas).
// Every path to an empty canvas (load, new chain, the last chain deleted) also starts a fresh undo
// history — except an undo/redo restoring through it.
function clearWhiteboard() {
  const done = clearCanvas({
    nodeIds: nodes.value.map(n => n.id), edgeIds: edges.value.map(e => e.id), removeNodes, removeEdges,
  }, nextTick)
  if (!restoring) { undo.clear(); undoTick.value++ }
  return done
}

async function applyTemplate(
  tmpl: ChainTemplate,
  positions: Record<string, { x: number; y: number }>,
) {
  // The canvas has no field for `after_live`, so a wait step saved from here would become a plain run.
  assertNoAfterLive(tmpl)
  chainUmLegacy.value = tmpl.umScaled !== true
  // Clear canvas — and let Vue unmount it before adding the next chain (why: clearCanvas in utils/startDot).
  selectedNodeId.value = null
  await clearWhiteboard()

  // Computed once for the whole template, and only consulted where a saved position is missing — a
  // chain the user has dragged is never re-laid-out. That's their spatial memory of their own pipeline.
  const autoPos = layoutDag(tmpl.nodes, tmpl.edges.map(e => ({ from: e.from, to: e.to })))

  const newNodes: Node[] = tmpl.nodes.map((n, i) => {
    const def = allTaskDefs.value.find(d => d.fun_name === n.fn)
    // Merge saved params over task-def defaults so nodes created before a param was added
    // (or with empty params) still get sensible defaults rather than running with nothing.
    // µm params left out: the server scales them to each image (`topLevelDefaults`)
    const defaults: Record<string, unknown> = def ? topLevelDefaults(def) : {}
    return {
      id:       n.id,
      type:     n.scope === 'set' ? 'picnic' : 'task',
      // A template authored outside the whiteboard has no `positions` — lay its DAG out rather than
      // stacking everything in one row, which hid a fan-out (see utils/dagLayout.ts). Per-node fallback
      // so a partially-positioned file still places the nodes it does know about.
      position: positions[n.id] ?? autoPos[n.id] ?? { x: 80 + i * 220, y: 120 },
      data: {
        fn:              n.fn,
        scope:           n.scope,
        manual:          !!def?.manual,   // a step the run waits at (docs/SCHEDULER.md → Manual steps)
        // Clamped: a stored value outside a since-tightened min/max would fail validation on every run.
        params:          def ? clampParamsToSpec(def, { ...defaults, ...n.params }) : { ...defaults, ...n.params },
        barrier_policy:  n.barrier_policy,
        // '' is a REAL value meaning "inherit from the task spec" (chain.jl ChainNode) — every chain in
        // a project stores '' unless the user overrode it. Do NOT invent a pool name here: this used to
        // fall back to 'default', a pool that no longer exists (they were renamed cpu/gpu/io/hpc),
        // so the config select got a value matching no option and rendered BLANK.
        resource_pool:   n.resource_pool || def?.resource_pool || '',
        label:           def?.label ?? n.fn.split('.').pop() ?? n.fn,
      },
    }
  })

  const newEdges: Edge[] = tmpl.edges.map(e => ({
    id:     `${e.from}->${e.to}`,
    source: e.from,
    target: e.to,
    style:  { stroke: 'var(--cc-accent)' },
  }))

  // Reconstruct the UML start dot + its edges (pure logic in utils/startDot): links restored from the
  // persisted startTargets (dropping any since-deleted), position from the reserved '__start__' key —
  // and the dot is kept even when unlinked if a position was saved (so the default dot survives reload).
  const start = buildStartGraph(
    tmpl.startTargets,
    new Set(tmpl.nodes.map(n => n.id)),
    positions[START_ID] ?? startDotPosition(tmpl.startTargets, autoPos, EDITOR_GRID.depth),
    START_ID in positions,
  )
  if (start) { newNodes.push(start.node); newEdges.push(...start.edges) }

  fitOnInit = true
  addNodes(newNodes)
  addEdges(newEdges)
}

// ── Undo / redo ─────────────────────────────────────────────────────────────
// The whiteboard's nodes + edges live only in Vue Flow until Save, so a deleted node was gone unless
// the user reloaded from disk (losing every other edit). Every structural edit, param change and node
// drag pushes a snapshot of the canvas first; typing in one param is one step (`coalesce`). Emptying
// the canvas (`clearWhiteboard`) clears the history. Restore goes through the same clear + add path
// as a load.
type WbSnap = { nodes: Node[]; edges: Edge[] }
const undo = createUndoStack<WbSnap>()
const undoTick = ref(0)                  // the stack is plain; this makes the buttons' disabled state react
const canUndo = computed(() => (undoTick.value, undo.canUndo))
const canRedo = computed(() => (undoTick.value, undo.canRedo))
let restoring = false
function snapshot(): WbSnap {
  return JSON.parse(JSON.stringify({
    nodes: nodes.value.map(n => ({ id: n.id, type: n.type, position: { ...n.position }, data: n.data })),
    edges: edges.value.map(e => ({ id: e.id, source: e.source, target: e.target, sourceHandle: e.sourceHandle,
                                   targetHandle: e.targetHandle, style: e.style })),
  }))
}
function recordEdit(coalesce?: string) {
  if (restoring) return
  undo.push(snapshot(), coalesce)
  undoTick.value++
}
async function restore(snap: WbSnap | null) {
  if (!snap) return
  restoring = true
  try {
    const keep = selectedNodeId.value
    selectedNodeId.value = null
    await clearWhiteboard()
    addNodes(snap.nodes)
    addEdges(snap.edges)
    if (keep && snap.nodes.some(n => n.id === keep)) selectedNodeId.value = keep
  } finally { restoring = false; undoTick.value++ }
}
onNodeDragStart(() => recordEdit())
onSelectionDragStart(() => recordEdit())      // a box-selected group dragged by its rectangle
// Arrow keys on a selected node / the selection rectangle move nodes via Vue Flow's keyboard nudge,
// which fires no drag-start: record here, in the capture phase (before the move). A held key or a run
// of presses on one selection is one undo step.
function onCanvasKeydownCapture(e: KeyboardEvent) {
  const sel = getSelectedNodes.value
  if (!nudgesSelection(e, sel.length > 0)) return
  recordEdit(`nudge:${sel.map(n => n.id).sort().join(',')}`)
}
const undoEdit = () => restore(undo.undo(snapshot()))
const redoEdit = () => restore(undo.redo(snapshot()))
// The undo keys (`utils/undoKey.ts`) on the window, so they work with focus on the canvas.
// useWindowListener: only while the page is shown.
useWindowListener('keydown', (e: KeyboardEvent) => {
  const step = activeTab.value === 'edit' ? undoKey(e) : null
  if (!step) return
  e.preventDefault()
  if (step === 'undo') { if (undo.canUndo) void undoEdit() }
  else if (undo.canRedo) void redoEdit()
})

// Frame each loaded chain once Vue Flow has MEASURED its nodes — fitting before that frames nothing.
// An authored chain's dot sits one column left of the first task, off the left edge of the default
// viewport, so without this the start edge ran off-screen. Only after a load, not on every palette drop.
let fitOnInit = false
onNodesInitialized(() => {
  if (!fitOnInit) return
  fitOnInit = false
  fitChain(0)
})

/** Zoom/pan so the whole chain is on screen (the toolbar's Fit button, and every chain load). */
function fitChain(duration = 300) {
  fitView({ padding: 0.2, maxZoom: 1, duration })
}

function currentTemplate(): ChainTemplate & { positions: Record<string, {x:number; y:number}> } {
  const obj = toObject()
  // The UML start dot is not a task: exclude it from nodes/edges and instead record the tasks it
  // links to as `startTargets` (pure logic in utils/startDot). Its position is still persisted
  // (positions['__start__']) so it reappears where the user left it — even when unlinked.
  return {
    name:  activeChain.value,
    nodes: obj.nodes.filter(n => n.id !== START_ID).map(n => ({
      id:             n.id,
      fn:             n.data.fn,
      scope:          n.data.scope,
      params:         n.data.params,
      barrier_policy: n.data.barrier_policy,
      resource_pool:  n.data.resource_pool,
    })),
    edges: obj.edges
      .filter(e => !touchesStart(e))
      .map(e => ({ from: e.source, to: e.target })),
    startTargets: startTargetsOf(obj.edges),
    positions: Object.fromEntries(obj.nodes.map(n => [n.id, n.position])),
  }
}

async function saveChain() {
  const uid = projectMeta.current?.uid
  if (!uid || !activeChain.value) return
  saving.value = true
  try {
    const tmpl = currentTemplate()
    // quiet: the catch below logs the failure itself
    await postJson('/api/chains/save', { projectUid: uid, template: tmpl }, { quiet: true })
    // the server stamps an empty chain (`umScaled`) — unless another chain was opened meanwhile
    if (!tmpl.nodes.length && activeChain.value === tmpl.name) chainUmLegacy.value = false
    log.info(`Chain "${activeChain.value}" saved.`, { source: 'chains' })
    void refreshChainAuthor(activeChain.value)
  } catch (e) {
    log.error(`Save failed: ${e}`, { source: 'chains' })
  } finally {
    saving.value = false
  }
}

async function removeChain() {
  const name = activeChain.value
  const uid  = projectMeta.current?.uid
  if (!name || !uid) return
  try {
    // quiet: the catch below logs the failure itself
    await postJson('/api/chains/delete', { projectUid: uid, name }, { quiet: true })
    chainNames.value = chainNames.value.filter(n => n !== name)
    selectedNodeId.value = null
    await clearWhiteboard()
    if (chainNames.value.length) {
      await switchChain(chainNames.value[0])
    } else {
      activeChain.value = ''
    }
    log.info(`Chain "${name}" deleted.`, { source: 'chains' })
  } catch (e) {
    log.error(`Delete failed: ${e}`, { source: 'chains' })
  }
}

// Rename the active chain: one atomic server-side move (never save-as + delete, which leaves both
// copies behind if the second call fails). Past runs deliberately keep the old name — see
// api_chains_rename in api/src/routes.jl.
async function renameChain() {
  const from = activeChain.value
  const to   = newChainName.value.trim()
  const uid  = projectMeta.current?.uid
  if (!uid || !from || !to) return
  if (to === from) { closeNameInput(); return }
  try {
    // quiet: the catch below logs the failure itself
    const detail = (await postJson<{ name?: string } | null>('/api/chains/rename',
      { projectUid: uid, name: from, newName: to }, { quiet: true })) ?? {}
    // The server REPAIRS a name its filename guard refuses ("a + b" → "a b") and returns the stored one.
    const stored = detail.name ?? to
    chainNames.value = chainNames.value.filter(n => n !== from).concat(stored).sort()
    activeChain.value = stored
    closeNameInput()
    // Reload from disk so the canvas reflects the stored template (whose `name` field moved too)
    // rather than the pre-rename copy still in memory.
    await loadChain(stored)
    log.info(`Chain renamed to "${stored}".`, { source: 'chains' })
  } catch (e) {
    log.error(`Rename failed: ${e instanceof Error ? e.message : e}`, { source: 'chains' })
  }
}

// Create an empty template under `name` so it appears in the list, and make it the active chain. Returns
// the STORED name — the server repairs one its filename guard refuses ("a + b" → "a b"). The create
// route, not save: it refuses (409) a name that exists, so a new chain never replaces an old one.
async function createEmptyChain(uid: string, name: string): Promise<string> {
  // quiet: both callers log the failure themselves
  const saved = await postJson<{ name?: string } | null>('/api/chains/create',
    { projectUid: uid, template: { name, nodes: [], edges: [] } }, { quiet: true })
  const stored = saved?.name ?? name
  if (!chainNames.value.includes(stored)) chainNames.value.push(stored)
  chainNames.value.sort()
  activeChain.value = stored
  return stored
}

async function createChain() {
  const name = newChainName.value.trim()
  if (!name) return
  const uid = projectMeta.current?.uid
  if (!uid) return
  try {
    const stored = await createEmptyChain(uid, name)
    chainUmLegacy.value = false          // a new file is stamped (`umScaled`, api_chains_create)
    selectedNodeId.value = null
    await clearWhiteboard()              // unmount the old `__start__` first, or the new dot reuses its element
    addStartNode()                       // new chains get a UML start dot by default — link it to the first task
    closeNameInput()
    // Center + zoom on the start dot (which sits at ~20,40) so it's obviously visible on an otherwise
    // empty canvas — "here's the start, drop your first task to the right" — instead of parked
    // off-screen at the origin. Offset right so there's room for tasks.
    await nextTick()
    setCenter(230, 60, { zoom: 1, duration: 350 })
    log.info(`Chain "${stored}" created.`, { source: 'chains' })
  } catch (e) {
    log.error(`Create failed: ${e}`, { source: 'chains' })
  }
}

// ── Chain from history (docs/todo/CHAIN_FROM_HISTORY_PLAN.md, Part B) ─────────
const historyOpen = ref(false)
// The suggestion becomes a new chain on the canvas. Saved straight away when it validates; otherwise it
// stays unsaved on the canvas with the reason in the log, for the user to fix and Save.
async function openFromHistory(p: { name: string; template: ChainTemplate; valid: boolean; error: string }) {
  const uid = projectMeta.current?.uid
  if (!uid) return
  try {
    const stored = await createEmptyChain(uid, p.name)
    historyOpen.value = false
    await applyTemplate({ ...p.template, name: stored }, {})
    if (p.valid) await saveChain()
    else log.warn(`Chain "${stored}" needs a fix before it can be saved: ${p.error}`, { source: 'whiteboard' })
  } catch (e) {
    log.error(`Could not create the chain: ${e}`, { source: 'whiteboard' })
  }
}

// ── Resource pools ────────────────────────────────────────────────────────────

interface PoolInfo { name: string; limit: number }
const pools = ref<PoolInfo[]>([])

// Populates the node config's Resource pool picker. A silent failure here is NOT cosmetic: the picker
// then renders its inherit option and nothing else, so the pool looks unchangeable — which is what a
// page that loaded while the backend was still restarting actually showed. Warn (so it's diagnosable)
// and let onActivated retry, the same way task defs already do.
async function loadPools() {
  try {
    // quiet: the catch below logs the failure itself
    pools.value = await getJson<PoolInfo[]>('/api/pools', { quiet: true })
  } catch (e) {
    log.warn(`Could not load resource pools: ${e}`, { source: 'chains' })
  }
}

// ── Task defs — palette ───────────────────────────────────────────────────────

const allTaskDefs = ref<TaskDef[]>([])

async function loadAllTaskDefs() {
  try {
    // quiet: the catch below logs the failure itself
    const data = await getJson<Record<string, TaskDef[]>>('/api/tasks/definitions', { quiet: true })
    const flat: TaskDef[] = []
    for (const cat of Object.keys(data).sort()) {
      for (const def of data[cat]) flat.push({ ...def, category: cat })
    }
    allTaskDefs.value = flat
  } catch (e) {
    log.warn(`Could not load task definitions: ${e}`, { source: 'chains' })
  }
}

// Passive axis-requirement badge on palette items — a chain template can be built without a
// current image selection, so palette items aren't hard-gated; the runtime per-image skip in
// tasks/chain.jl is the real gate. This just tells the user which nodes need T (or later Z).
function requiredAxesFor(def: TaskDef): string[] {
  return [...taskRequiresAxes(def)].sort()
}
function paletteTooltip(def: TaskDef): string {
  const axes = requiredAxesFor(def)
  const base = `Drag to canvas to add a ${def.label} node.`
  return axes.length ? `${base}\nRequires ${axes.join(', ')}` : base
}

const paletteCategories = computed(() => stepPages(allTaskDefs.value))

// ── Drag-and-drop from palette ─────────────────────────────────────────────

const canvasEl = ref<HTMLElement | null>(null)
let dragDef: TaskDef | null = null

function onPaletteDragStart(event: DragEvent, def: TaskDef) {
  dragDef = def
  event.dataTransfer!.effectAllowed = 'copy'
  event.dataTransfer!.setData('text/plain', def.fun_name)
}

function onCanvasDrop(event: DragEvent) {
  event.preventDefault()
  if (!dragDef) return
  const def = dragDef
  dragDef = null
  recordEdit()
  addTaskNode(def, { x: event.clientX, y: event.clientY })
}

/** Add a step at a point on the SCREEN (client px); returns its node id. The caller records the edit. */
function addTaskNode(def: TaskDef, at: { x: number; y: number }): string {
  const id = `${def.fun_name}.${Date.now()}`
  // Scope defaults from the task spec: a set-scope task (behaviour.hmm, clustTracks.cluster)
  // drops in as a picnic node. The user can still change it in the config panel.
  const scope = def.scope ?? 'image'
  const initialParams: Record<string, unknown> = topLevelDefaults(def)
  addNodes([{
    id,
    type: scope === 'set' ? 'picnic' : 'task',
    position: screenToFlowCoordinate(at),
    data: {
      fn:             def.fun_name,
      scope,
      manual:         !!def.manual,
      params:         initialParams,
      barrier_policy: 'all',
      resource_pool:  def.resource_pool ?? '',   // '' = inherit from the task spec, not 'default'
      label:          def.label,
    },
  }])
  return id
}

// ── Value-name propagation ────────────────────────────────────────────────────
// A processing task's output value_name (e.g. afCorrect → "afCorrected") only exists on
// disk after the chain runs, so a downstream node's `valueNameSelection` can't offer it from the
// image. Instead we read the producer's declared output (TaskDef.outputValueName, or an
// `outputValueName` param for tasks whose output name is user-set) and, when an edge is drawn,
// prefill the downstream node's input valueName with it — auto-populated but still editable.

function taskDefFor(fn: string): TaskDef | undefined {
  return allTaskDefs.value.find(d => d.fun_name === fn)
}

// The value_name a node produces, or null if it declares none (import, plots, …).
//
// WHAT it hands on is `utils/taskOutput.taskHandsOn` — the ONE rule, shared with the task preview, plus
// the label set a correction changed in place.
// This wrapper only narrows the namespace to the field a downstream `valueNameSelection` can name.
// It used to answer both halves itself, and only for the `outputValueName` spelling, so a clustering
// or spatial node propagated nothing. `consumerField` also reports null for a namespace no consumer
// param can name (a cluster suffix, a model) — the old `normField` collapsed those to 'filepath',
// which offered a cluster suffix as an image version.
function nodeOutputValueName(node: Node): { name: string; field: ConsumerField } | null {
  const out = taskHandsOn(taskDefFor(node.data.fn), node.data.params)
  if (!out) return null
  const field = consumerField(out.namespace)
  return field ? { name: out.name, field } : null
}

// Prefill every field-compatible valueNameSelection param on `target` with `source`'s output.
function propagateValueName(sourceId: string, targetId: string) {
  const source = findNode(sourceId)
  const target = findNode(targetId)
  if (!source || !target) return
  const out = nodeOutputValueName(source)
  if (!out) return
  const patch = Object.fromEntries(acceptingParams(taskDefFor(target.data.fn), out.field).map(p => [p.key, out.name]))
  if (Object.keys(patch).length) {
    updateNode(targetId, {
      data: { ...target.data, params: { ...target.data.params, ...patch } },
    })
  }
}

// ── Edge connections ─────────────────────────────────────────────────────────

/** Join two steps and prefill the target's input. The caller records the edit. */
function connectSteps(params: Connection) {
  const fromStart = params.source === START_ID
  addEdges([{
    ...params,
    id: `${params.source}->${params.target}`,
    // start-dot edges are dashed (they mark the entry, not a data dependency)
    style: { stroke: 'var(--cc-accent)', ...(fromStart ? { strokeDasharray: '4 3' } : {}) },
  }])
  // value-name propagation is a task→task concern; the start dot has no output, so skip it there
  if (params.source && params.target && !fromStart) propagateValueName(params.source, params.target)
}

onConnect((params) => {
  connected = true
  recordEdit()
  connectSteps(params)
})

// ── Next step: a drag from an output dot onto empty canvas ───────────────────
// The list opens where the drag ended; picking adds the step there, connected, as one undo step.
let dragFrom: string | null = null       // the step an output drag started at
let connected = false                    // Vue Flow ends every drag with `connectEnd`, joined or not
const nextStep = ref<{ source: string; x: number; y: number } | null>(null)   // x / y: client px
const nextStepOpen = ref(false)
const nextStepAnchor = ref<HTMLElement | null>(null)
const nextStepOptions = computed(() => {
  const node = nextStep.value && findNode(nextStep.value.source)
  return node ? nextStepGroups(allTaskDefs.value, taskHandsOn(taskDefFor(node.data.fn), node.data.params)) : []
})
const nextStepAnchorStyle = computed(() => {
  const at = nextStep.value, box = canvasEl.value?.getBoundingClientRect()
  return at && box ? { left: `${at.x - box.left}px`, top: `${at.y - box.top}px` } : {}
})

onConnectStart(({ nodeId, handleType }) => {
  connected = false
  dragFrom = handleType === 'source' ? nodeId ?? null : null
})
onConnectEnd((e) => {
  const source = dragFrom
  dragFrom = null
  if (!e || !source || connected) return
  const p = 'changedTouches' in e ? e.changedTouches[0] : e
  if (!document.elementFromPoint(p.clientX, p.clientY)?.classList.contains('vue-flow__pane')) return
  nextStep.value = { source, x: p.clientX, y: p.clientY }
  nextStepOpen.value = true
})
function addNextStep(fun: string) {
  const at = nextStep.value, def = taskDefFor(fun)
  if (!at || !def || !findNode(at.source)) return
  recordEdit()
  connectSteps({ source: at.source, target: addTaskNode(def, at) })
}

// Double-click an edge to remove it.
onEdgeDoubleClick(({ edge }) => {
  recordEdit()
  removeEdges([edge.id])
})

// ── Node selection & config panel ────────────────────────────────────────────

const selectedNodeId = ref<string | null>(null)

const selectedNode = computed(() => {
  if (!selectedNodeId.value) return null
  return findNode(selectedNodeId.value) ?? null
})

// The models an UPSTREAM node of `id` will have trained by the time that node runs — stems, as
// `opticalFlow.train`'s `modelName` holds them. Ancestors only: a model trained later, or on a branch
// that has not joined yet, is not available here and offering it would wire a run that cannot work.
function upstreamNodes(id: string): Node[] {
  const ups = ancestorsOf(
    nodes.value.filter(n => !isStartId(n.id)).map(n => ({ id: n.id })),
    edges.value.filter(e => !touchesStart(e)).map(e => ({ from: e.source, to: e.target })),
    id,
  )
  return nodes.value.filter(n => ups.has(n.id))
}
function upstreamModelStems(id: string): string[] {
  const out: string[] = []
  for (const n of upstreamNodes(id)) {
    const out_ = taskOutput(taskDefFor(n.data.fn), n.data.params)
    if (out_?.namespace === 'models') out.push(out_.name)
  }
  return out
}

const selectedTaskDef = computed<TaskDef | null>(() => {
  if (!selectedNode.value) return null
  const def = allTaskDefs.value.find(d => d.fun_name === selectedNode.value!.data.fn) ?? null
  if (!def) return null
  // A `model` select is enumerated from the vault, which cannot see a model this very chain trains.
  // Extend it so the wiring is expressible; `validate_chain_template` accepts the same forward
  // reference server-side (`_chain_produced_names`).
  return withChainProducedModels(def, upstreamModelStems(selectedNode.value!.id))
})

// The config panel follows Vue Flow's own selection — the same state that draws the node's highlight.
// It used to toggle on `node-click`, a second state that diverged: a click with ≥1px of mouse travel
// is a drag to Vue Flow (selects + highlights, no click event), so the node lit up and the panel stayed
// shut; clicking the selected node again closed the panel but kept the highlight; clicking the canvas
// cleared the highlight but kept the panel.
watch(() => getSelectedNodes.value.map(n => n.id), ids => {
  selectedNodeId.value = ids.length === 1 ? ids[0] : null
})

function updateSelectedNodeData(patch: Record<string, unknown>) {
  if (!selectedNodeId.value) return
  const node = findNode(selectedNodeId.value)
  if (!node) return
  recordEdit(`${node.id}:data:${Object.keys(patch).sort().join(',')}`)
  const newData = { ...node.data, ...patch }
  updateNode(selectedNodeId.value, { data: newData })
  // Sync visual type when scope changes
  if ('scope' in patch) {
    updateNode(selectedNodeId.value, { type: patch.scope === 'set' ? 'picnic' : 'task' })
  }
}

function updateParam(key: string, value: unknown) {
  if (!selectedNodeId.value) return
  const node = findNode(selectedNodeId.value)
  if (!node) return
  // a group's untouched µm values stay the server's to fill per image (`withoutEntryUmDefaults`)
  const p = selectedTaskDef.value?.params.find(x => x.key === key)
  if (p) value = withoutEntryUmDefaults(p, value, chainUmScale.value, storedValueFor(p, node.data.params ?? {}))
  // a write of what is already stored changes nothing — no history step, and no new `data` object
  // for the panel to re-render on
  if (JSON.stringify(node.data.params?.[key]) === JSON.stringify(value)) return
  recordEdit(`${node.id}:${key}`)
  updateNode(selectedNodeId.value, {
    data: { ...node.data, params: withStoredValue(p, key, value, node.data.params ?? {}) },
  })
}

// Delete / Backspace on the canvas: the selected node (with its edges) and any selected edges. Vue
// Flow's own delete key is off (`:delete-key-code="null"`) so every delete goes through here and
// leaves an undo step.
function deleteSelectedNode() {
  const nodeId = selectedNodeId.value
  const selEdges = getSelectedEdges.value.map(e => e.id)
  if (!nodeId && !selEdges.length) return
  recordEdit()
  const toRemove = new Set(selEdges)
  if (nodeId) for (const e of edges.value) if (e.source === nodeId || e.target === nodeId) toRemove.add(e.id)
  removeEdges([...toRemove])
  if (nodeId) removeNodes([nodeId])
  selectedNodeId.value = null
}

// ── Run table ────────────────────────────────────────────────────────────────

const runSetUid       = ref('')
const runSelectedUids = ref<string[]>([])
const chainRunning    = ref(false)

const runImages = computed(() =>
  project.sets.find(s => s.uid === runSetUid.value)?.images ?? []
)
// Excluded images aren't runnable — select-all and the default selection use the included subset.
const includedRunUids = computed(() => includedUids(runImages.value))

// Context for ParamRenderer — use selected run images so channelSelection/valueNameSelection
// widgets reflect the actual images that will be run.
const paramContext = computed(() => {
  const imgs = runSelectedUids.value.length
    ? runImages.value.filter(i => runSelectedUids.value.includes(i.uid))
    : runImages.value
  // Value_names and populations produced by ANY ancestor of the selected node — offered in its
  // pickers even though they don't exist on the images until the chain runs. Ancestors, not only the
  // direct parents: tracking sits behind a gate step, and the label set it tracks is the
  // segmentation's, two edges back. Without it a set whose other images aren't segmented offered no
  // `Tcells` at all.
  const ups = selectedNodeId.value ? upstreamNodes(selectedNodeId.value) : []
  const extraValueNames = ups.map(n => nodeOutputValueName(n)?.name).filter((n): n is string => !!n)
  const extraPops = prospectivePops(ups.map(n => ({ fn: n.data.fn, params: n.data.params })), taskDefFor)
  // `values` — the node's own params. Without them a `showIf` condition can never be satisfied here,
  // so a conditional param would be permanently hidden in the chain editor while showing correctly in
  // the task runner: the same spec, two behaviours, no error. (TaskRunner has always passed them.)
  // `projectUid` — WITHOUT it `loadPops`/`loadCols` early-return, so every `popSelection` (13 specs)
  // and `labelPropsColsSelection` (4 specs) param rendered EMPTY in the chain editor while working in
  // the task runner: same spec, two behaviours, no error. `params` lets a widget find its sibling by
  // type rather than by a hardcoded key. `funName` — the task a backend advisory is asked about.
  return { images: imgs, extraValueNames, extraPops, keepChosenNames: true, values: selectedNode.value?.data.params,
           projectUid: projectMeta.current?.uid ?? '', params: selectedTaskDef.value?.params,
           funName: selectedTaskDef.value?.fun_name, umScale: chainUmLegacy.value ? 1 : undefined }
})

// A chain saved before µm defaults scaled (no `umScaled` stamp): the server fills its omitted µm values
// at ×1 (`legacy_um_params`), so its node form shows them at ×1 too.
const chainUmLegacy = ref(false)
// The µm factor the node form shows defaults at (ParamRenderer's auto, from the run images).
const chainUmScale = computed(() => chainUmLegacy.value ? 1 : autoUmScale(finestPixelUm(paramContext.value.images)?.um))

// ── VN versioning: per-node "Input version" picker ───────────────────────────
//
// The chain planner already threads `params.version` through to `versioned_get_field_at` (P3
// backend, PR #1060) — a concrete `vN` in `params.version` pins the input to that version, unset
// (the default) follows `_latest`. This section fetches the union of observed vN across the
// currently selected run images, for the (field="filepath", valueName=<node's input>), so the
// picker offers real choices instead of a free-text guess.
//
// **Freeze-all is deliberately not shipped here** — a chain runs against N images that may report
// different `_latest` for the same value_name, so "freeze to current latest" needs a per-image
// anchor decision that hasn't been designed. Follow-up.
const selectedNodeInputValueName = computed<string>(() => {
  const p = selectedNode.value?.data?.params as Record<string, unknown> | undefined
  const v = p?.valueName
  return typeof v === 'string' && v.length > 0 ? v : ''   // '' → backend uses active
})
const availableVersions = ref<string[]>([])
const versionsError = ref<string | null>(null)
// latest-wins: a late reply must not list another node's versions
const versionsLoader = latestRun<Parameters<typeof fetchVersions>[0]>(async (q, isCurrent, signal) => {
  const { versions } = await fetchVersions(q, signal)
  if (!isCurrent()) return
  availableVersions.value = versions
  versionsError.value = null
}, (e: any) => {
  availableVersions.value = []
  versionsError.value = String(e?.message ?? e)
})
onUnmounted(() => versionsLoader.cancel())
function reloadAvailableVersions() {
  const projUid = projectMeta.current?.uid
  const imgs = runSelectedUids.value.length ? runSelectedUids.value
                                             : includedRunUids.value
  if (!projUid || !imgs.length || !selectedNode.value) {
    versionsLoader.cancel(); availableVersions.value = []; versionsError.value = null; return
  }
  void versionsLoader.run({ projectUid: projUid, imageUids: imgs, valueName: selectedNodeInputValueName.value })
}
// Re-query when the target node, its input value_name, or the run image set changes.
watch(
  [selectedNodeId, selectedNodeInputValueName, runSelectedUids, includedRunUids,
   () => projectMeta.current?.uid],
  reloadAvailableVersions,
  { immediate: true },
)

// Auto-select all INCLUDED images when set changes (excluded ones start unselected)
watch(runSetUid, () => {
  runSelectedUids.value = includedRunUids.value
})

// Seed runSetUid from first available set
watch(() => project.sets, (sets) => {
  if (!runSetUid.value && sets.length) runSetUid.value = sets[0].uid
}, { immediate: true })

// The run picker is the shared SelectionTable (multi): excluded images are greyed and refuse the click,
// and its select-all skips them — the same rules the hand-rolled list had, from the canonical table.
const excludedRunUids = computed(() => runImages.value.filter(i => isExcluded(i)).map(i => i.uid))
const RUN_COLUMNS: SelectionColumn[] = [{ key: 'name', label: 'Image', ellipsis: true }]
const runRowTip = (img: CciaImage) => excludedReason(img) || 'Include in the run'

const runChainTip = computed(() =>
  !activeChain.value        ? 'Select or create a chain first.' :
  !runSelectedUids.value.length ? 'Select at least one image.' :
  `Run chain "${activeChain.value}" on ${runSelectedUids.value.length} image(s).`
)

// Pre-flight (docs/todo/CHAIN_FROM_HISTORY_PLAN.md → Pre-flight checks): Run first asks what the run
// will hit on each image; anything found is shown with Run anyway / Cancel, nothing → it just runs.
const preflight = ref<PreflightProblem[] | null>(null)
const preflightGroups = computed(() => groupByImage(preflight.value ?? [], imageName))

async function runChain() {
  const uid = projectMeta.current?.uid
  if (!uid || !activeChain.value || !runSelectedUids.value.length || chainRunning.value) return
  chainRunning.value = true
  // Save current params (defaults merged by applyTemplate) before backend loads the file.
  await saveChain()
  try {
    const res = await tryApi(postJson<{ problems?: PreflightProblem[] } | null>('/api/chains/preflight',
      { projectUid: uid, chain: activeChain.value, imageUids: runSelectedUids.value }))
    const problems = res.ok ? (res.data?.problems ?? []) : []
    if (problems.length) { preflight.value = problems; chainRunning.value = false; return }
  } catch { /* pre-flight is advice — never a reason not to run */ }
  startRun(uid)
}

function runAnyway() {
  const uid = projectMeta.current?.uid
  preflight.value = null
  if (uid) startRun(uid)
}

// "Reuse unchanged steps" (utils/chainReuse.ts): opt-in, remembered per profile, sent with a fresh run
const reuseUnchanged = ref(readReusePref(profileStorage.getItem(REUSE_PREF_KEY)))
watch(reuseUnchanged, v => profileStorage.setItem(REUSE_PREF_KEY, String(v)))

function startRun(uid: string) {
  chainRunning.value = true
  awaitNewRun(activeChain.value)
  ws.send(withReuse({
    type:       'chain:run',
    projectUid: uid,
    chain:      activeChain.value,
    imageUids:  runSelectedUids.value,
  }, reuseUnchanged.value))
  activeTab.value = 'live'
  setTimeout(() => { chainRunning.value = false }, 500)
}

// ── Lifecycle ────────────────────────────────────────────────────────────────

// Project switch: reload templates AND persisted run history (clear the loaded-run cache so a stale
// project's runs don't linger).
watch(() => projectMeta.current?.uid, () => { loadedRuns.value = new Map(); startingRun.value = null; loadChainList(); loadRunList() }, { immediate: true })

// Refresh the run list when opening the Live tab (a run may have finished since last look).
watch(activeTab, tab => { if (tab === 'live') loadRunList() })

onMounted(async () => {
  // Task defs + pools MUST land before the chain list: loadChainList() switches to a chain, which runs
  // applyTemplate, which reads allTaskDefs to merge each task's spec defaults into the node params and
  // to resolve its pool + label. Loading all four concurrently was a race — when the defs lost it, the
  // node params silently kept ONLY what the file stored (no defaults merged, which is exactly what a
  // sparsely-authored template relies on), the label fell back to the raw fn, and the pool select had
  // no options to match. Two awaits, and the ordering bug can't happen.
  await Promise.all([loadAllTaskDefs(), loadPools()])
  await Promise.all([loadChainList(), loadRunList()])
})

// A chain can appear WITHOUT this page doing anything — Claude authors one over the MCP
// (POST /api/chains/create), or the user writes one from the REPL. The picker is filled by
// loadChainList(), which runs on mount + project switch only, and this component lives under
// <KeepAlive>, so without a signal a new chain stays invisible until a full page reload. (The ↻ button
// does not help: it reloads the ACTIVE chain's content, not the list.) The backend broadcasts
// `chains_updated` whenever the chains dir changes — same pattern as `lab_log_updated` for an
// externally-appended lab log. Safe to call any time: loadChainList only switches chains if the active
// one vanished, so it never discards unsaved canvas edits.
// Which pool the selected node inherits when its resource_pool is '' — shown in the picker's inherit
// option so "from task (gpu)" is legible instead of leaving the user to guess what '' resolves to.
const selectedNodePoolFromTask = computed(() => {
  const fn = selectedNode.value?.data?.fn as string | undefined
  if (!fn) return ''
  return allTaskDefs.value.find(d => d.fun_name === fn)?.resource_pool ?? ''
})

// ── Auto-layout ───────────────────────────────────────────────────────────────
// Re-tidies the current canvas on demand. Distinct from the automatic layout in applyTemplate: that one
// only fills in positions a template never had, while this deliberately OVERWRITES what's there — so it
// stays a button the user presses, never something that happens to a canvas they arranged. Not saved
// either: ↻ (reload from disk) restores the previous arrangement as long as they haven't hit Save.
const layoutMenuOpen = ref(false)
const layoutBtnEl = ref<HTMLElement | null>(null)

function applyAutoLayout(variant: LayoutVariant) {
  layoutMenuOpen.value = false
  // The start dot isn't a task node and has no place in the DAG; keep it where the user put it.
  const taskNodes = nodes.value.filter(n => !isStartId(n.id))
  if (!taskNodes.length) return
  recordEdit()
  const pos = layoutDag(
    taskNodes.map(n => ({ id: n.id })),
    edges.value.filter(e => !touchesStart({ source: e.source, target: e.target }))
      .map(e => ({ from: e.source, to: e.target })),
    variant.direction,
    variant.spec,
  )
  for (const n of taskNodes) {
    const p = pos[n.id]
    if (p) updateNode(n.id, { position: p })
  }
  log.info(`Chain laid out (${variant.label.toLowerCase()}).`, { source: 'chains' })
}

// The ↻ button. It used to reload only the ACTIVE chain's content, which is not what its label says and
// not what someone reaching for it wants: the user who first hit a Claude-authored chain pressed this
// to make it appear and it couldn't, because the list was never re-read. Both, in list-then-content
// order, so the picker gains the new chain AND the canvas is honest about what's on disk.
async function reloadFromDisk() {
  await loadChainList()
  if (activeChain.value) await loadChain(activeChain.value)
}

function onChainsUpdated(data: Record<string, unknown>) {
  if (String(data.projectUid ?? '') !== projectMeta.current?.uid) return
  void loadChainList()
}
onMounted(() => ws.on('chains_updated', onChainsUpdated))
onUnmounted(() => ws.off('chains_updated', onChainsUpdated))

// onActivated fires when KeepAlive restores the component. Re-read the defs every time, not only
// when the first mount failed: their model pickers are resolved server-side from the vault
// (`optionsFrom`), so a model trained or renamed since the page first mounted was missing from a
// node's select until a reload. Same fix as `useTaskDefs`; the route costs ~5 ms.
onActivated(async () => {
  await loadAllTaskDefs()
  // Same retry for pools — without it a fetch that failed once (backend still starting) left the
  // Resource pool picker with only its inherit option, i.e. apparently frozen, until a page reload.
  if (!pools.value.length) await loadPools()
  // …and re-read the list, in case a `chains_updated` frame was missed (a dropped/reconnecting
  // socket): coming back to the page should never show a stale set of chains.
  void loadChainList()
})

// The canvas dot grid is an SVG attribute, so it takes a resolved colour, re-read when the scheme flips.
const schemeSettings = useSettingsStore()
const gridColour = computed(() => (schemeSettings.colourScheme, tokenColour('--cc-border', NEUTRAL)))
</script>

<template>
  <div class="chain-module">

    <!-- ── Tab bar ─────────────────────────────────────────────────────────── -->
    <div class="chain-tabs" data-guide="chain.tabs">
      <ChipSelect
        variant="segmented"
        :options="tabOptions"
        :model-value="activeTab"
        aria-label="Chain view"
        v-tooltip.bottom="'Edit the chain, or watch a run in progress'"
        @update:model-value="v => activeTab = v as 'edit' | 'live'"
      />
    </div>

    <BaseModal v-if="preflight" title="Before this run" icon="pi-exclamation-triangle" width="560px"
               @close="preflight = null">
      <div v-for="g in preflightGroups" :key="g.uid" class="preflight-image">
        <div class="cc-eyebrow">{{ g.name }}</div>
        <InlineNote v-for="(p, i) in g.problems" :key="i" :severity="p.level"
                    :short="`${allTaskDefs.find(d => d.fun_name === p.fn)?.label ?? p.fn}: ${p.message}`" />
      </div>
      <template #footer>
        <button class="cc-btn cc-btn-ghost" v-tooltip.top="'Change the chain or the images first'"
                @click="preflight = null">Cancel</button>
        <button class="cc-btn cc-btn-primary" v-tooltip.top="'Run on all the selected images regardless'"
                @click="runAnyway"><i class="pi pi-play" /> Run anyway</button>
      </template>
    </BaseModal>

    <MethodsReportModal v-if="methodsRunId && projectMeta.current?.uid" :project-uid="projectMeta.current.uid"
                        :scope="{ kind: 'chainRun', runId: methodsRunId }" :name="`run_${methodsRunId}`"
                        @close="methodsRunId = ''" />
    <ChainFromHistoryModal v-if="historyOpen && projectMeta.current?.uid" :project-uid="projectMeta.current.uid"
                           :set-uid="runSetUid" :chain-names="chainNames"
                           @close="historyOpen = false" @open="openFromHistory" />

    <!-- ── Live view ──────────────────────────────────────────────────────── -->
    <SplitPage v-if="activeTab === 'live'" class="chain-live">
      <template #toolbar>
      <div class="live-toolbar cc-row">
        <label class="live-label cc-eyebrow">Run</label>
        <select
          v-if="runOptions.length"
          class="chain-select live-run-select"
          v-tooltip.bottom="'Which run to show progress for'"
          :value="selectedRunId"
          @change="pickRun(($event.target as HTMLSelectElement).value)"
        >
          <option v-if="startingRun" value="">{{ startingRun.chain }} · {{ startingRun.error ? 'not started' : 'starting…' }}</option>
          <option v-for="o in runOptions" :key="o.runId" :value="o.runId">{{ runLabel(o) }}</option>
        </select>
        <button
          v-if="selectedRunId"
          class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense live-resume-btn"
          :disabled="resumeBusy"
          @click="resumeRun"
          v-tooltip.bottom="resumeBusy
            ? 'Run is still in progress'
            : restartLabel
              ? `Re-run from “${restartLabel}” and everything downstream (upstream stays done)`
              : 'Re-run failed, unfinished or changed nodes'"
        >
          <i class="pi pi-play" />
        </button>
        <button
          v-if="selectedRunId"
          class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense live-copy-btn"
          @click="replayRun"
          v-tooltip.bottom="'Re-run with these settings, as a new run'"
        >
          <i class="pi pi-replay" />
        </button>
        <button
          v-if="waitingCount"
          class="wb-btn cc-btn cc-btn-primary cc-btn-dense"
          @click="continueAll"
          v-tooltip.bottom="'Continue every step waiting for you'"
        >
          <i class="pi pi-step-forward" /> Continue {{ waitingCount }}
        </button>
        <button
          v-if="restartNodeId"
          class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense live-copy-btn"
          @click="restartNodeId = null"
          v-tooltip.bottom="'Clear the resume-from node'"
        >
          <i class="pi pi-times" />
        </button>
        <button
          v-if="selectedRunId"
          class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense live-copy-btn"
          @click="copyRunId"
          v-tooltip.bottom="`Copy run ID (${selectedRunId}) — e.g. for load_chain_run in the REPL`"
        >
          <i :class="['pi', runIdCopied() ? 'pi-check' : 'pi-copy']" />
        </button>
        <button
          v-if="selectedRunId"
          class="wb-btn cc-btn cc-btn-ghost cc-btn-dense"
          @click="methodsRunId = selectedRunId"
          v-tooltip.bottom="'Draft Methods for this run'"
        >Methods</button>
        <button
          v-if="selectedRunId"
          class="wb-btn cc-btn cc-btn-ghost cc-btn-dense"
          :disabled="crateBusy"
          @click="exportRoCrate(selectedRunId)"
          v-tooltip.bottom="'Export this run as an RO-Crate (.zip)'"
        >RO-Crate</button>
        <button
          class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense live-copy-btn"
          @click="loadRunList"
          v-tooltip.bottom="'Reload run history from disk'"
        >
          <i class="pi pi-refresh" />
        </button>
        <button
          class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense qc-toggle"
          :class="{ 'qc-on': showQc }"
          @click="showQc = !showQc"
          v-tooltip.bottom="'Show/hide the segmentation QC row'"
        >
          <i class="pi pi-chart-bar" />
        </button>
        <button
          ref="throttleBtn"
          class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense"
          :class="{ 'qc-on': throttleOpen }"
          @click="throttleOpen = !throttleOpen"
          v-tooltip.bottom="'Throttle — how many tasks run at once, and how wide each may go'"
        >
          <i class="pi pi-sliders-h" />
        </button>
        <TeleportPopover v-model="throttleOpen" :anchor="throttleBtn" placement="bottom-end">
          <PoolThrottle />
        </TeleportPopover>
      </div>
      </template>

      <div v-if="liveNodes.length" class="live-canvas-wrap">
        <VueFlow
          id="chain-live"
          :nodes="liveNodes"
          :edges="liveEdges"
          :node-types="nodeTypes"
          :nodes-draggable="false"
          :edges-updatable="false"
          :zoom-on-scroll="true"
          :pan-on-drag="true"
          :min-zoom="0.2"
          :max-zoom="2"
          fit-view-on-init
          class="vue-flow-canvas"
          @node-click="onLiveNodeClick(($event as NodeMouseEvent).node)"
        >
          <Background :pattern-color="gridColour" :gap="20" />
        </VueFlow>
        <div v-if="!restartNodeId && !resumeBusy" class="canvas-hints cc-gesture-line">Click a step to resume from it</div>

        <!-- QC expand overlay -->
        <div v-if="qcExpand" class="qc-expand-overlay" @click.self="qcExpand = null">
          <div class="qc-expand-card">
            <div class="qc-expand-head">
              <span>Segmentation QC · {{ qcExpand.valueName }}</span>
              <button class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" v-tooltip.left="'Close'" @click="qcExpand = null"><i class="pi pi-times" /></button>
            </div>
            <div class="qc-expand-body">
              <SummaryCanvas :image-uids="qcExpand.imageUids" module="segment" />
            </div>
          </div>
        </div>
      </div>
      <div v-else class="live-empty cc-empty">
        <PlotSpinner v-if="showLiveSpinner" :label="startingRun ? `Starting ${startingRun.chain}…` : 'Loading run…'" />
        <template v-else-if="!liveLoading">
          <i class="pi pi-hourglass" style="font-size:2rem; opacity:0.2" />
          <p>{{ liveEmptyText }}</p>
        </template>
      </div>
    </SplitPage>

    <!-- ── Edit content: v-show so VueFlow instance survives tab switches ──── -->
    <div v-show="activeTab === 'edit'" class="edit-content">
    <!-- ── Left: the chain and its steps (a CollapsiblePanel, mirrored) ─────────── -->
    <CollapsiblePanel side="left" storage-key="cc-chain-palette-width" label="step palette"
                      collapsed-key="chainPaletteCollapsed" :default-width="220" :min="180" :max="420">
    <aside class="wb-palette">

      <!-- Chain selector -->
      <div class="chain-bar" data-guide="chain.bar">
        <div class="chain-bar-select">
          <select
            v-if="chainNames.length"
            class="chain-select"
            :value="activeChain"
            @change="switchChain(($event.target as HTMLSelectElement).value)"
            v-tooltip.bottom="'Select a chain to edit'"
          >
            <option v-for="name in chainNames" :key="name" :value="name">{{ name }}</option>
          </select>
          <span v-else-if="!chainListLoading" class="no-chains-hint cc-muted">{{ noChainsText }}</span>
        </div>
        <span v-if="activeChain && chainAuthor" class="chain-author cc-muted cc-fs-2xs">{{ chainAuthor }}</span>
        <!-- One joined group for acting on the chain FILE (new / rename / delete)… -->
        <div class="chain-bar-actions cc-btn-group">
          <button
            class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense"
            @click="openNameInput('create')"
            v-tooltip.right="'Create a new chain template'"
          >
            <i class="pi pi-plus" />
          </button>
          <button
            class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense"
            :disabled="!projectMeta.current?.uid"
            @click="historyOpen = true"
            v-tooltip.right="'Create a chain from what ran on some images'"
          >
            <i class="pi pi-history" />
          </button>
          <button
            class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense"
            :disabled="!activeChain || chainHasLiveRun"
            @click="openNameInput('rename')"
            v-tooltip.right="chainHasLiveRun ? 'Cannot rename while this chain is running'
                                             : 'Rename this chain'"
          >
            <i class="pi pi-pencil" />
          </button>
          <ConfirmDeleteButton :disabled="!activeChain"
            title="Delete this chain template from disk."
            armed-title="Click again to permanently delete this chain"
            @confirm="removeChain" />
        </div>
        <!-- …and one for acting on THIS canvas. Two joined groups rather than seven free-floating
             icons: the palette is narrow, so a flat row of gapped buttons ran out of width the moment a
             seventh was added. Grouping also says which buttons belong together. -->
        <div class="chain-bar-actions cc-btn-group">
          <button
            class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense"
            :disabled="!activeChain || hasStartNode"
            @click="addStartNode"
            v-tooltip.right="'Add a start node — only tasks reachable from it run'"
          >
            <i class="pi pi-circle-fill" />
          </button>
          <button
            ref="layoutBtnEl"
            class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense"
            :class="{ 'qc-on': layoutMenuOpen }"
            :disabled="!activeChain || !nodes.length"
            @click="layoutMenuOpen = !layoutMenuOpen"
            v-tooltip.right="'Tidy the layout — re-positions the nodes (not saved until you Save)'"
          >
            <i class="pi pi-sitemap" />
          </button>
          <TeleportPopover v-model="layoutMenuOpen" :anchor="layoutBtnEl" placement="bottom-start">
            <div class="layout-menu">
              <button v-for="v in LAYOUT_VARIANTS" :key="v.id"
                class="cc-btn cc-btn-bare layout-menu-item"
                @click="applyAutoLayout(v)">
                <i :class="['pi', v.icon]" /> {{ v.label }}
              </button>
            </div>
          </TeleportPopover>
          <button
            class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense"
            :disabled="!activeChain || !nodes.length"
            @click="fitChain()"
            v-tooltip.right="'Fit the chain on screen'"
          >
            <i class="pi pi-reset-view" />
          </button>
          <button
            class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense"
            :disabled="!canUndo"
            @click="undoEdit"
            v-tooltip.right="'Undo (Ctrl+Z)'"
          >
            <i class="pi pi-undo" />
          </button>
          <button
            class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense"
            :disabled="!canRedo"
            @click="redoEdit"
            v-tooltip.right="'Redo (Ctrl+Shift+Z)'"
          >
            <i class="pi pi-undo cc-icon-redo" />
          </button>
          <button
            class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense"
            :disabled="!activeChain"
            @click="reloadFromDisk"
            v-tooltip.right="'Reload chains from disk — discards unsaved edits'"
          >
            <i class="pi pi-refresh" />
          </button>
          <button
            class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense"
            :disabled="!activeChain || saving"
            @click="saveChain"
            v-tooltip.right="'Save the current chain to disk'"
          >
            <i :class="['pi', saving ? 'pi-spinner pi-spin' : 'pi-save']" />
          </button>
        </div>
      </div>

      <!-- Chain name input — serves both create and rename (nameMode) -->
      <div v-if="showNewInput" class="new-chain-form">
        <input
          v-model="newChainName"
          class="new-chain-input"
          v-tooltip.bottom="nameMode === 'rename' ? 'New name for this chain' : 'Name for the new chain'"
          :placeholder="nameMode === 'rename' ? 'new name…' : 'chain name…'"
          @keydown.enter="submitName"
          @keydown.esc="closeNameInput"
          autofocus
        />
        <button class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense"
          v-tooltip.right="nameMode === 'rename' ? 'Rename the chain' : 'Create the chain'"
          @click="submitName" :disabled="!newChainName.trim() || nameTaken">
          <i class="pi pi-check" />
        </button>
        <button class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense"
          v-tooltip.right="'Cancel'" @click="closeNameInput">
          <i class="pi pi-times" />
        </button>
      </div>
      <InlineNote v-if="showNewInput && nameTaken" severity="warn" :short="`A chain called “${newChainName.trim()}” exists`" />

      <div v-if="!projectMeta.hasProject" class="palette-hint cc-muted">
        Open a project first.
      </div>

      <!-- Task palette -->
      <template v-else>
        <!-- Module functions (collapsible) — drag onto the canvas to add nodes -->
        <CollapsibleSection label="Module functions" fill data-guide="chain.palette">
          <div class="palette-scroll">
            <div
              v-for="cat in paletteCategories"
              :key="cat.name"
              class="palette-category"
            >
              <div class="palette-cat-heading cc-eyebrow cc-fs-2xs">{{ cat.name }}</div>
              <template v-for="sec in cat.sections" :key="sec.title">
                <div v-if="sec.title" class="palette-subheading cc-muted cc-fs-2xs">{{ sec.title }}</div>
                <div
                  v-for="def in sec.defs"
                  :key="def.fun_name"
                  class="palette-item"
                  draggable="true"
                  @dragstart="onPaletteDragStart($event, def)"
                  v-tooltip.top="paletteTooltip(def)"
                >
                  <i class="pi pi-ellipsis-v drag-grip" />
                  <span class="palette-item-label">{{ def.label }}</span>
                  <span
                    v-for="ax in requiredAxesFor(def)"
                    :key="ax"
                    class="palette-axis-badge"
                  >{{ ax }}</span>
                </div>
              </template>
            </div>

            <div v-if="!paletteCategories.length" class="palette-hint palette-hint-retry cc-muted">
              No task definitions found.
              <button class="wb-btn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense palette-retry-btn" @click="loadAllTaskDefs"
                v-tooltip.right="'Retry loading task definitions from the server'">
                <i class="pi pi-refresh" />
              </button>
            </div>
          </div>
        </CollapsibleSection>

        <!-- Plots (collapsible) — drag plot nodes onto the canvas; not built yet -->
        <CollapsibleSection label="Plots" :default-open="false" max-height="50vh">
          <div class="palette-soon cc-muted">
            Plot nodes — drop summary plots into the chain. <ComingSoonBadge />
          </div>
        </CollapsibleSection>

      </template>

    </aside>
    </CollapsiblePanel>

    <!-- ── Center: canvas ───────────────────────────────────────────────────── -->
    <div
      ref="canvasEl"
      class="wb-canvas"
      tabindex="0"
      @dragover.prevent
      @drop="onCanvasDrop"
      @keydown.capture="onCanvasKeydownCapture"
      @keydown.delete="deleteSelectedNode"
      @keydown.backspace="deleteSelectedNode"
    >
      <VueFlow
        id="chain-whiteboard"
        :delete-key-code="null"
        :node-types="nodeTypes"
        :default-viewport="{ zoom: 0.85, x: 60, y: 60 }"
        :min-zoom="0.2"
        :max-zoom="2"
        class="vue-flow-canvas"
      >
        <Background :pattern-color="gridColour" :gap="20" />

      </VueFlow>

      <!-- the next-step list, opened where a drag from an output dot ended -->
      <div ref="nextStepAnchor" class="next-step-anchor" :style="nextStepAnchorStyle">
        <SearchSelect v-model:open="nextStepOpen" :anchor="nextStepAnchor" model-value="" :groups="nextStepOptions"
                      @update:model-value="addNextStep" />
      </div>

      <!-- Empty state: the one next action (VueFlow has no #empty slot, so this sits over the canvas) -->
      <PlotSpinner v-if="showChainListSpinner && !activeChain" label="Loading chains…" />
      <div v-if="!activeChain && !chainListLoading && projectMeta.hasProject" class="canvas-empty cc-empty cc-empty-overlay">
        <i class="pi pi-sitemap" />
        <span>{{ chainNames.length ? 'Pick a chain on the left, or start a new one' : noChainsText }}</span>
        <div class="cc-row">
          <button class="cc-btn cc-btn-primary" @click="openNameInput('create')"
                  v-tooltip.bottom="'Name a new, empty chain'">
            <i class="pi pi-plus" /> New chain
          </button>
          <button class="cc-btn cc-btn-ghost" :disabled="!projectMeta.current?.uid" @click="historyOpen = true"
                  v-tooltip.bottom="'Build a chain from what already ran on some images'">
            <i class="pi pi-history" /> From past runs
          </button>
        </div>
      </div>

      <!-- the canvas's gestures; an empty chain names how to build one instead (docs/UI.md → *Hidden
           gestures need a visible surface*) -->
      <div v-if="activeChain" class="canvas-hints cc-gesture-line">
        {{ nodes.some(n => n.type !== 'start')
          ? 'Drag to pan · Scroll to zoom · Drag a dot to empty space to add a step · Double-click edge to remove'
          : 'Drag a step here from the left · drag a dot to another to connect, or to empty space to add a step' }}
      </div>
    </div>

    <!-- ── Right: the shared right panel — node config on top, Run at the bottom, as on module pages ── -->
    <CollapsiblePanel storage-key="cc-chain-side-width" label="chain panel" :default-width="280" :min="220" :max="560">
    <aside class="wb-side cc-side-panel">
    <div class="wb-config">
      <template v-if="selectedNode">

        <div class="cc-panel-section config-header">
          <div class="cc-panel-heading">
          <h3 class="cc-eyebrow cc-fs-2xs">{{ selectedNode.type === 'start' ? 'Start node' : 'Node' }}</h3>
          <div class="cc-panel-heading-actions">
          <ConfirmDeleteButton
            title="Remove this node and its connections from the chain."
            armed-title="Click again to remove this node"
            @confirm="deleteSelectedNode" />
          </div>
          </div>
        </div>

        <div v-if="selectedNode.type === 'start'" class="cc-panel-section config-section">
          <p class="no-params-hint cc-muted">Link this to the task(s) a run should begin from. Only tasks
          reachable from it will run — the rest stay in the editor as drafts.</p>
        </div>

        <template v-else>
        <!-- Identity -->
        <div class="cc-panel-section config-section">
          <label class="config-label cc-eyebrow">ID</label>
          <div class="config-value mono">{{ selectedNode.id }}</div>
          <label class="config-label cc-eyebrow" style="margin-top:0.5rem">Function</label>
          <div class="config-value mono">{{ selectedNode.data.fn }}</div>
        </div>

        <!-- Scope -->
        <div class="cc-panel-section config-section">
          <label class="config-label cc-eyebrow">Scope</label>
          <select
            class="config-select"
            :value="selectedNode.data.scope"
            @change="updateSelectedNodeData({ scope: ($event.target as HTMLSelectElement).value })"
            v-tooltip.bottom="'image = per image, set = synchronised, incremental = event-driven'"
          >
            <option value="image">image</option>
            <option value="set">set (picnic)</option>
            <!-- a manual step must hold the run, which an event-driven node can't (validate.jl refuses it) -->
            <option v-if="!selectedNode.data.manual" value="incremental">incremental</option>
          </select>

          <template v-if="selectedNode.data.scope === 'set'">
            <label class="config-label cc-eyebrow" style="margin-top:0.5rem">Barrier policy</label>
            <select
              class="config-select"
              :value="selectedNode.data.barrier_policy"
              @change="updateSelectedNodeData({ barrier_policy: ($event.target as HTMLSelectElement).value })"
              v-tooltip.bottom="'all = ignore failures, require_all = abort, successful_only = skip'"
            >
              <option value="all">all</option>
              <option value="require_all">require_all</option>
              <option value="successful_only">successful_only</option>
            </select>
          </template>

          <div class="cc-row cc-row-tight" style="margin-top:0.5rem; align-items:center">
            <label class="config-label cc-eyebrow" style="margin:0; flex:1">Resource pool</label>
            <!-- Same PoolThrottle popover as the Live-tab toolbar: same limits, so nudging `gpu` here
                 shows up the moment the run starts, without leaving the node config. Icon-only to
                 fit on the label row; the tooltip carries the affordance. -->
            <button
              ref="poolThrottleBtn"
              class="cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense"
              :class="{ 'qc-on': poolThrottleOpen }"
              @click="poolThrottleOpen = !poolThrottleOpen"
              v-tooltip.bottom="'Throttle — how many tasks run at once, and how wide each may go'"
            >
              <i class="pi pi-sliders-h" />
            </button>
            <TeleportPopover v-model="poolThrottleOpen" :anchor="poolThrottleBtn" placement="bottom-end">
              <PoolThrottle />
            </TeleportPopover>
          </div>
          <select
            class="config-select"
            :value="selectedNode.data.resource_pool"
            @change="updateSelectedNodeData({ resource_pool: ($event.target as HTMLSelectElement).value })"
            v-tooltip.bottom="pools.length
              ? 'How many nodes share a concurrency slot; GPU tasks use the gpu pool'
              : 'Pools unavailable — reopen this page to retry'"
          >
            <!-- '' means INHERIT from the task spec, never unbounded: chain.jl resolves '' → the task
                 JSON's resource_pool → 'cpu'. The old "none (unbounded)" label claimed the opposite,
                 and '' is what every chain stores unless the user overrode it, so it was the label
                 most nodes showed. -->
            <option value="">— from task{{ selectedNodePoolFromTask ? ` (${selectedNodePoolFromTask})` : '' }} —</option>
            <option v-for="p in pools" :key="p.name" :value="p.name">
              {{ p.name }} (max {{ p.limit }} concurrent)
            </option>
          </select>

          <!-- Input version pin — see the VN P3 comment above `selectedNodeInputValueName`. Empty
               ('') keeps the default follow-latest semantics; a concrete vN pins the read even if
               the image's `_latest` moves. Only surfaced for task nodes with params (a `start`
               node has no data-reading semantics; a QC/plot node is downstream-shaped). -->
          <template v-if="selectedTaskDef">
            <label class="config-label cc-eyebrow" style="margin-top:0.5rem">Input version</label>
            <select
              class="config-select"
              :value="(selectedNode.data.params as any).version ?? ''"
              @change="updateParam('version',
                                   ($event.target as HTMLSelectElement).value || null)"
              v-tooltip.bottom="'Pin input to a specific vN — empty follows _latest per image'"
            >
              <option value="">_latest (auto)</option>
              <option v-for="v in availableVersions" :key="v" :value="v">{{ v }}</option>
            </select>
            <div v-if="versionsError" class="cc-fs-3xs cc-muted" style="margin-top:0.2rem">
              versions unavailable — {{ versionsError }}
            </div>
          </template>
        </div>

        <!-- Params -->
        <div class="cc-panel-section config-section" v-if="selectedTaskDef && selectedTaskDef.params.length">
          <h3 class="cc-panel-heading cc-eyebrow cc-fs-2xs">Parameters</h3>
          <div class="config-params">
            <ParamRenderer
              v-for="p in selectedTaskDef.params"
              :key="p.key"
              :param="p"
              :modelValue="storedValueFor(p, selectedNode.data.params ?? {})"
              :context="paramContext"
              @update:modelValue="updateParam(p.key, $event)"
            />
          </div>
        </div>

        <div class="cc-panel-section config-section" v-else-if="selectedTaskDef && !selectedTaskDef.params.length">
          <span class="no-params-hint cc-muted">No parameters for this function.</span>
        </div>

        <div class="cc-panel-section config-section" v-else>
          <span class="no-params-hint cc-muted">Function not found in task definitions.</span>
        </div>
        </template>

      </template>

      <div v-else-if="activeChain" class="cc-empty-inline cc-empty-pane">Click a node to configure it.</div>
    </div>

    <!-- ── Run: set + images + the shared Run button ── -->
    <section v-if="projectMeta.hasProject" class="cc-panel-section run-table-section">
      <h3 class="cc-panel-heading cc-eyebrow cc-fs-2xs">Run</h3>
          <select
            v-if="project.sets.length"
            class="chain-select run-set-select"
            v-model="runSetUid"
            v-tooltip.bottom="'Select which set to run the chain on'"
          >
            <option v-for="s in project.sets" :key="s.uid" :value="s.uid">{{ s.name }}</option>
          </select>
          <span v-else class="palette-hint cc-muted">No sets in project.</span>

      <div v-if="runImages.length" class="run-image-list" data-guide="chain.runImages">
        <SelectionTable selection-mode="multi" id-key="uid" density="compact" fit="fill"
                        :columns="RUN_COLUMNS" :rows="runImages" v-model:selected="runSelectedUids"
                        :disabled-ids="excludedRunUids" :row-tooltip="runRowTip"
                        :row-class="img => ({ 'cc-row-excluded': isExcluded(img) })" />
      </div>

          <CcToggle v-model="reuseUnchanged" label="Reuse unchanged steps"
                    v-tooltip.top="'Skip steps whose identical run is still current'" />
          <button
            class="cc-btn cc-btn-primary cc-btn-run"
            data-guide="chain.run"
            :disabled="!activeChain || !runSelectedUids.length || chainRunning"
            @click="runChain"
            v-tooltip.left="runChainTip"
          >
            <i :class="['pi', chainRunning ? 'pi-spin pi-spinner' : 'pi-play']" />
            {{ chainRunning ? 'Starting…' : 'Run chain' }}
          </button>
    </section>
    </aside>
    </CollapsiblePanel>
    </div><!-- end edit-content -->

  </div>
</template>

<style scoped>
.preflight-image { margin-bottom: 0.5rem; }
.chain-module {
  display: flex;
  flex-direction: column;
  height: 100%;
  overflow: hidden;
  background: var(--cc-bg);
}

/* ── Tab bar ──────────────────────────────────────────────────────────────── */
.chain-tabs {
  display: flex;
  gap: 0;
  border-bottom: 1px solid var(--cc-border);
  background: var(--cc-surface-1);
  flex-shrink: 0;
}

/* ── Live view ────────────────────────────────────────────────────────────── */
.chain-live { flex: 1; min-height: 0; height: auto; }   /* SplitPage: toolbar + the live canvas, no list */
.live-toolbar { flex-wrap: nowrap; }   /* + .cc-row; the bar chrome is SplitPage's */

.live-label { flex-shrink: 0; }   /* + .cc-eyebrow */

/* Live toolbar: keep the run selector tight (it otherwise stretches full width via .chain-select
   flex:1) with the copy button right beside it. */
.live-run-select {
  flex: 0 0 auto;
  width: auto;
  max-width: 240px;
}

.live-copy-btn { flex: 0 0 auto; color: var(--cc-text-dim); }
.live-copy-btn:hover:not(:disabled) { color: var(--cc-text); }

/* QC row toggle — a square icon button like the others; accent tint when on */
.qc-toggle { color: var(--cc-text-dim); }
.qc-toggle:hover:not(:disabled) { color: var(--cc-text); }
.qc-toggle.qc-on { color: var(--cc-accent); border-color: var(--cc-accent); }

/* Resume — a square icon button (.wb-btn) accent-tinted as the Live tab's primary action.
   The play icon carries it; the "resume from X" detail lives in the tooltip. */
.live-resume-btn {
  color: var(--cc-accent);
  border-color: var(--cc-accent);
}
.live-resume-btn:hover:not(:disabled) { background: var(--cc-accent-fill); color: var(--cc-on-solid); }

.qc-expand-overlay {
  position: absolute; inset: 0; z-index: 20;
  background: var(--cc-backdrop);
  display: flex; align-items: center; justify-content: center;
}
.qc-expand-card {
  width: 96%; height: 94%;
  background: var(--cc-surface-1); border: 1px solid var(--cc-border); border-radius: var(--cc-radius-lg);
  display: flex; flex-direction: column; overflow: hidden;
}
.qc-expand-head {
  display: flex; align-items: center; justify-content: space-between;
  padding: 0.5rem 0.75rem; border-bottom: 1px solid var(--cc-border);
  font-size: var(--cc-fs-md); font-weight: 600; color: var(--cc-text);
}
.qc-expand-body { flex: 1; min-height: 0; overflow: auto; }


.live-canvas-wrap {
  flex: 1;
  overflow: hidden;
  position: relative;
}

.live-empty { flex: 1; font-style: italic; position: relative; }

/* Edit tab: flex row layout ─────────────────────────────────────────────── */
.edit-content {
  flex: 1;
  display: flex;
  overflow: hidden;
}

/* ── Palette ──────────────────────────────────────────────────────────────── */
/* fills the left CollapsiblePanel, which owns the width (and the fold) */
.wb-palette {
  flex: 1;
  min-width: 0;
  background: var(--cc-surface-1);
  display: flex;
  flex-direction: column;
  overflow: hidden;
}

.chain-bar {
  display: flex;
  flex-direction: column;
  gap: var(--cc-space-xs);
  padding: var(--cc-space-sm);
  border-bottom: 1px solid var(--cc-border);
  flex-shrink: 0;
}

.chain-author {
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
}

.chain-bar-select {
  display: flex;
  align-items: center;
}
.chain-bar-select .chain-select,
.chain-bar-select .no-chains-hint {
  flex: 1;
  width: 100%;
}

/* Two `.cc-btn-group` strips (chain-file actions | canvas actions), stacked by `.chain-bar`'s column.
   `.cc-btn-group` already supplies the joined border, zero gaps and `inline-flex`; all this adds is
   hugging the content instead of stretching to the full palette width. Seven gapped buttons on
   one line had run out of room. */
.chain-bar-actions {
  align-self: flex-start;
}

/* Layout menu — a short list of ACTIONS in a popover. Not a ChipSelect: each row fires an action and
   none of them persists as a selection (docs/ui/PRIMITIVES.md). */
.layout-menu { display: flex; flex-direction: column; min-width: 11rem; }
.layout-menu-item {
  justify-content: flex-start;
  gap: 0.5rem;
  width: 100%;
  padding: 0.4rem 0.6rem;
  border-radius: var(--cc-radius-md);
}
.layout-menu-item:hover { background: var(--cc-surface-2); }

.chain-select {
  flex: 1;
  min-width: 0;
  border-radius: var(--cc-radius-sm);
  padding: 0.25rem 1.4rem 0.25rem 0.4rem;
  cursor: pointer;
}
.chain-select:focus { outline: 1px solid var(--cc-accent); }

.no-chains-hint { flex: 1; font-style: italic; }

.wb-btn { transition: background 0.1s, color 0.1s; }   /* + cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense */
.wb-btn:hover:not(:disabled) { background: var(--cc-surface-2); color: var(--cc-text); border-color: var(--cc-accent); }
.wb-btn:disabled { opacity: 0.4; cursor: not-allowed; }

.new-chain-form {
  display: flex;
  gap: 0.3rem;
  padding: 0.4rem 0.55rem;
  border-bottom: 1px solid var(--cc-border);
  flex-shrink: 0;
}
.new-chain-input {
  flex: 1;
  min-width: 0;
  border: 1px solid var(--cc-accent);
  border-radius: var(--cc-radius-sm);
  padding: 0.2rem 0.4rem;
}

.palette-scroll {
  flex: 1;
  overflow-y: auto;
  padding: 0.25rem 0;
}

.palette-category { margin-bottom: 0.25rem; }

.palette-cat-heading { padding: 0.5rem 0.65rem 0.2rem; }   /* + .cc-eyebrow .cc-fs-2xs */
.palette-subheading { padding: 0.25rem 0.65rem 0.1rem 1rem; }   /* + .cc-muted .cc-fs-2xs */

.palette-item {
  display: flex;
  align-items: center;
  gap: 0.35rem;
  padding: 0.3rem 0.65rem;
  font-size: var(--cc-fs-sm);
  color: var(--cc-text-dim);
  cursor: grab;
  border-radius: var(--cc-radius-sm);
  margin: 0 0.3rem;
  transition: background 0.1s, color 0.1s;
  user-select: none;
}
.palette-item:hover {
  background: var(--cc-surface-2);
  color: var(--cc-text);
}
.palette-item:active { cursor: grabbing; }

.drag-grip {
  font-size: var(--cc-fs-2xs);
  opacity: 0.4;
  flex-shrink: 0;
}
.palette-item-label {
  white-space: nowrap;
  overflow: hidden;
  text-overflow: ellipsis;
  flex: 1;
}
.palette-axis-badge {
  font-size: var(--cc-fs-2xs);
  color: var(--cc-text-dim);
  padding: 0 0.3rem;
  border: 1px solid var(--cc-border);
  border-radius: var(--cc-radius-xs);
  flex-shrink: 0;
  line-height: 1.4;
}

.palette-hint { font-style: italic; padding: 0.75rem 0.65rem; }
.palette-soon { font-style: italic; padding: 0.75rem 0.65rem; opacity: 0.7; }
.palette-hint-retry {
  display: flex;
  align-items: center;
  gap: 0.4rem;
}
.palette-retry-btn {
  font-size: var(--cc-fs-xs);
  padding: 0.1rem 0.3rem;
  flex-shrink: 0;
}

/* ── Canvas ───────────────────────────────────────────────────────────────── */
.wb-canvas {
  flex: 1;
  min-width: 0;
  position: relative;
  background: var(--cc-bg);
}

.vue-flow-canvas {
  width: 100%;
  height: 100%;
}

.next-step-anchor { position: absolute; display: flex; pointer-events: none; }   /* a point, no size */

.canvas-empty i { font-size: var(--cc-fs-lg); opacity: 0.4; }   /* + .cc-empty .cc-empty-overlay */

.canvas-hints { position: absolute; bottom: 0.5rem; left: 50%; transform: translateX(-50%); white-space: nowrap; }

/* ── Right panel: node config + Run ─────────────────────────────────────────── */
/* fills the right CollapsiblePanel, which owns the width — the same frame as TaskRunner */
.wb-side { overflow: hidden; }   /* + .cc-side-panel */
.wb-config { flex: 1; min-height: 0; overflow-y: auto; }
/* .config-header / .config-section are .cc-panel-section (style.css) */
.config-header > .cc-panel-heading { margin: 0; }
.config-label { display: block; margin-bottom: 0.25rem; }   /* + .cc-eyebrow */
.config-value {
  font-size: var(--cc-fs-sm);
  color: var(--cc-text);
  word-break: break-all;
}
.config-value.mono { font-family: var(--cc-mono, monospace); font-size: var(--cc-fs-xs); }

.config-select, .config-input {
  width: 100%;
  border-radius: var(--cc-radius-sm);
}
.config-select { padding: 0.28rem 1.4rem 0.28rem 0.5rem; }
.config-input { padding: 0.28rem 0.5rem; }
.config-select:focus, .config-input:focus { outline: 1px solid var(--cc-accent); border-color: var(--cc-accent); }
.config-input::placeholder { color: var(--cc-text-dim); font-style: italic; }

.config-params { display: flex; flex-direction: column; }
.no-params-hint { font-style: italic; }

/* ── Run ─────────────────────────────────────────────────────────────────────── */
/* the last block of the panel, pinned under the scrolling config: divider above, not below */
.run-table-section {
  border-top: 1px solid var(--cc-border);
  border-bottom: none;
  display: flex;
  flex-direction: column;
  gap: var(--cc-space-sm);
}
.run-table-section > .cc-panel-heading { margin: 0; }
.run-image-list { max-height: 30vh; overflow-y: auto; }
</style>
