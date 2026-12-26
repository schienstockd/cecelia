<script setup lang="ts">
import { ref, computed, watch, nextTick, onMounted, onUnmounted } from 'vue'
import { useTaskStore, type TaskEntry } from '../stores/tasks'
import { TASK_STATUS, isLiveStatus, isTerminalStatus } from '../lib/taskStatus'
import { hpcShownStatus } from '../utils/hpcRun'
import { openPopoutWindow } from '../lib/popout'
import { useCopyFlash } from '../composables/useCopyFlash'
import { useWsStore } from '../stores/ws'
import { useSettingsStore, TASK_VIEW_DEFAULTS } from '../stores/settings'
import { useProjectMetaStore } from '../stores/projectMeta'
import { useProjectStore } from '../stores/project'
import { useTaskDefsStore } from '../stores/taskDefs'
import { taskHistoryEntries, liveSchedulerIds } from '../utils/taskHistoryRows'
import TeleportPopover from '../components/TeleportPopover.vue'
import PoolThrottle from '../components/PoolThrottle.vue'
import ChipSelect, { type ChipOption } from '../components/ChipSelect.vue'
import CcToggle from '../components/CcToggle.vue'
import CcProgressBar from '../components/CcProgressBar.vue'
import SelectionTable, { type SelectionColumn } from '../components/SelectionTable.vue'
import { taskRows, taskMatchesQuery, taskPoolOptions } from '../utils/taskRows'
import SplitPage from '../components/SplitPage.vue'
import { moduleTagStyle, rememberTaskFn } from '../utils/taskModule'
import { fetchLogBackfill } from '../utils/taskLogBackfill'
import { useNowTick } from '../composables/useNowTick'
import { taskElapsed } from '../utils/taskElapsed'
import { canCancelTask, canRerunTask } from '../utils/taskRerun'
import { confirmTrackEdits } from '../lib/trackEditsGuard'
// the foreign-project LABEL now comes off the row (utils/taskRows.ts); the scope predicate stays here
import { taskInScope } from '../utils/taskScope'
import { profileLabel } from '../utils/authorStamp'
import { useQueueReasons } from '../composables/useQueueReasons'
import { useRouter } from 'vue-router'
import { useCustomModulesStore } from '../stores/customModules'
import { allNavGroups, navItemFor } from '../lib/navGroups'
import { taskHome, taskImageFocus } from '../utils/kiwiTurn'

// `standalone` = this is the pop-out window (modules/TasksView.vue), not the /tasks page. The only
// thing it changes is the pop-out button itself, which would otherwise offer to open the window you
// are already looking at.
const props = defineProps<{ standalone?: boolean }>()

const tasks    = useTaskStore()
const ws       = useWsStore()
const settings = useSettingsStore()
const projectMeta = useProjectMetaStore()
const project     = useProjectStore()
const taskDefs    = useTaskDefsStore()

// ── The project's durable run history in the list ──────────────────────────────
// The store only ever holds what this tab watched happen, plus the backend's in-flight set on connect
// — so a window opened after the work finished (a reload, or the pop-out task window) showed an empty
// manager for a project with hundreds of runs on disk. Those runs are already HERE, in each image's
// `runLog` shipped with the project; `utils/taskHistoryRows.ts` turns them into the same rows, and the
// store keeps them apart from the session's (`history`), so every other surface is unaffected.
//
// Re-read wholesale on each trigger rather than accumulated: the source is a file, not a stream. The
// `sets.length` trigger is the pop-out's: it mounts, asks for the project, and the images arrive after.
async function hydrateHistory() {
  const uid = projectMeta.current?.uid
  if (!settings.tasksShowHistory || !uid) { tasks.clearHistory(); return }
  await taskDefs.ensureLoaded()             // so a row is labelled "Cellpose", not "cellpose"
  // A live row always wins over its own record — matched on the SCHEDULER id, which for a chain row
  // lives on `backendTaskId` rather than `id` (same rule as `utils/taskReconcile.ts`).
  const live = liveSchedulerIds(tasks.tasks)
  tasks.setHistory(taskHistoryEntries(project.sets.flatMap(s => s.images), {
    projectUid: uid,
    labelFor:   (f: string) => taskDefs.labelFor(f),
    hasId:      id => live.has(id),
  }))
}
watch([() => projectMeta.current?.uid, () => settings.tasksShowHistory, () => project.sets.length],
      () => void hydrateHistory(), { immediate: true })

// live scheduler throttle — a quick popover off the toolbar (not buried in Settings)
const throttleBtn  = ref<HTMLElement | null>(null)
const throttleOpen = ref(false)
// the view-preferences popover (History / This project / Auto-follow)
const viewBtn  = ref<HTMLElement | null>(null)
const viewOpen = ref(false)

const selectedId   = ref<string | null>(null)
const statusFilter = ref<'all' | 'active' | 'done' | 'failed' | 'cancelled'>('all')
// '' = every pool. Transient like the status chips: a filter is a lookup, not a setting.
const poolFilter   = ref('')
// free-text narrowing — with History on the list is hundreds of rows, and "that run on THIS image" is
// the usual question. The rule is `taskMatchesQuery` (utils/taskRows.ts). Transient, like the status
// chips beside it: a search is a lookup, not a setting to come back to.
const query        = ref('')
const logEl        = ref<HTMLElement | null>(null)
// shared copy+flash helper (docs/ui/PRIMITIVES.md)
const { isCopied: copied, copy } = useCopyFlash()

const selected = computed(() => tasks.tasks.find(t => t.id === selectedId.value) ?? null)

// Scoped to the open project by default — the rule, its two exceptions and why they exist live in
// `utils/taskScope.ts`. In short: the task store is not cleared when a project is opened (a run keeps
// reporting into the tab that launched it), so after a switch this list was showing the previous
// project's rows with nothing on them to say so.
const inScope = (t: TaskEntry) =>
  taskInScope(t, projectMeta.current?.uid, settings.tasksThisProjectOnly)

// Offered from what is in scope (before the status/pool/search narrowing), so picking a status never
// makes a pool chip vanish. Shown as soon as ONE pool is known: even a single chip filters, because
// run-log rows written before pools were recorded have none, and picking the pool hides them.
const poolOptions = computed<ChipOption[]>(() => {
  const pools = taskPoolOptions(tasks.tasks.filter(inScope))
  return pools.length ? [{ value: '', label: 'All' }, ...pools.map(p => ({ value: p, label: p }))] : []
})
// a chosen pool whose last task left the list (dismissed, project switch) must not keep hiding everything
watch(poolOptions, opts => { if (poolFilter.value && !opts.some(o => o.value === poolFilter.value)) poolFilter.value = '' })

const filtered = computed(() => {
  return tasks.tasks.filter(t => {
    if (!inScope(t)) return false
    if (!taskMatchesQuery(t, query.value)) return false
    if (poolFilter.value && t.pool !== poolFilter.value) return false
    if (statusFilter.value === 'all')    return true
    if (statusFilter.value === 'active') return isLiveStatus(t.status)
    return t.status === statusFilter.value
  })
})

// shared formatter + shared 1s clock, so a running task's elapsed advances without a frame arriving.
// Declared ABOVE `rows`, which reads it — see utils/setupOrder.ts for why order matters here.
const now = useNowTick()
const elapsed = (t: TaskEntry) => taskElapsed(t.startedAt, t.finishedAt, now.value)
// who launched it — '' for the default profile (a one-person install names nobody) and for this tab's own
const launcher = (t: TaskEntry) => profileLabel(t.by)
// what a queued row is waiting behind — possibly another profile's or project's run (utils/queueReason.ts)
const reasonFor = useQueueReasons(filtered, now)

// The table reads row FIELDS (and sorts by them), so the entries are flattened by the shared mapper —
// the same one the per-module list uses, so the two lists can't drift again. Where the two surfaces
// genuinely differ they differ in their `#cell-*` slots, not here (utils/taskRows.ts).
const rows = computed(() => taskRows(filtered.value, {
  currentProjectUid: projectMeta.current?.uid,
  thisProjectOnly:   settings.tasksThisProjectOnly,
  nameOfProject:     uid => projectMeta.recent.find(p => p.uid === uid)?.name,
  now:               now.value,
  queueReason:       reasonFor,
}))

// Starting widths, not minimums: the table is `fit="fill"` (the default), so it is exactly the pane's
// width and the leftover is shared out. `fit="content"` was wrong here — it makes the declared sum a
// MIN width, which overflowed this pane by 184px and pushed Time and the progress bar off-screen.
// The list/log divider is SplitPage's (the shared page frame); 440px by default because the list
// carries six columns.

// Any view preference off its default? Lights the View button.
const viewChanged = computed(() =>
  (Object.keys(TASK_VIEW_DEFAULTS) as (keyof typeof TASK_VIEW_DEFAULTS)[])
    .some(k => settings[k] !== TASK_VIEW_DEFAULTS[k]))

// The Date column only appears with History on: a session-only list is already in start order, and
// its rows are seconds apart — a per-row timestamp is noise. Once history is folded in, the same
// list spans weeks and the run's date IS the thing you want to see, hence conditional.
const TM_COLUMNS = computed<SelectionColumn[]>(() => [
  // no label, and out of the resize path: an icon and a bar are their own width
  { key: 'status',   label: '',       fixed: true, width: 24 },
  { key: 'module',   label: 'Module', sortable: true, ellipsis: true, width: 70 },
  { key: 'task',     label: 'Task',   sortable: true, ellipsis: true, width: 130 },
  // where it ran — so "what's on the GPU" is a sort away. Blank for an older run-log row with no pool.
  { key: 'pool',     label: 'Pool',   sortable: true, ellipsis: true, width: 52 },
  { key: 'image',    label: 'Image',  sortable: true, ellipsis: true, width: 100 },
  { key: 'progress', label: '',       fixed: true, width: 36 },
  // `elapsed` is `4m 12s`, which sorts BEFORE `59s` as text — hence the raw-ms sort key
  { key: 'elapsed',  label: 'Time',   sortable: true, sortKey: 'elapsedMs', width: 44 },
  ...(settings.tasksShowHistory
    ? [{ key: 'startedAtLabel', label: 'Date', sortable: true, sortKey: 'startedAtMs',
         ellipsis: true, width: 92 } as SelectionColumn]
    : []),
])

// A row that has just gone out of scope must not stay open in the detail pane — the log below would
// then belong to a task the list no longer shows.
watch(() => filtered.value.some(t => t.id === selectedId.value), inList => {
  if (!inList) selectedId.value = null
})

// Honour jump requests from sidebar
onMounted(() => {
  if (tasks.jumpToId) {
    selectedId.value = tasks.jumpToId
    tasks.jumpToId   = null
  }
})

// Listen directly to the WS event — no reactive tracking edge cases
function onTaskStatus(data: Record<string, unknown>) {
  if (!settings.taskListAutoFollow) return
  const s = String(data.status ?? '')
  if (s === 'running' || s === 'queued')
    selectedId.value = String(data.taskId ?? '')
}
onMounted(() => ws.on('task:status', onTaskStatus))
onUnmounted(() => ws.off('task:status', onTaskStatus))

// Auto-scroll log on new lines
watch(
  () => selected.value?.log.length,
  () => nextTick(() => { if (logEl.value) logEl.value.scrollTop = logEl.value.scrollHeight })
)

// Pull the whole run's output from `{img}/logs/{fun}.log` and put it in place of what this tab has.
// The file is the complete record; the store's copy is only whatever frames this tab was awake for.
// Per ROW, not per panel: the fetch outlives the selection (a big log over a slow link), so a
// panel-wide flag spun on whichever row you switched to and disabled its button.
const syncingId = ref<string | null>(null)
const syncing = (t: TaskEntry) => syncingId.value === t.id
async function syncLogFromDisk(t: TaskEntry) {
  syncingId.value = t.id
  try {
    const lines = await fetchLogBackfill({
      projectUid: t.projectUid, imageUid: t.imageUid, funName: t.funName,
      startedAt: t.startedAt, until: t.logSliceUntil,
    })
    if (lines.length) tasks.setLog(t.id, lines)
  } finally { if (syncingId.value === t.id) syncingId.value = null }
}

function select(t: TaskEntry) {
  selectedId.value = t.id
  // An adopted row (rebuilt after a reconnect) only has lines from the moment this tab connected — the
  // rest is on disk. Fetched when the row is actually opened rather than on adoption, so twenty rows
  // don't fire twenty requests for output nobody looked at.
  //
  // Gated on `logSynced`, NOT on the log being empty. A backend restart adopts rows that are already
  // producing output, so live lines land within the second and the empty-log test then declined to
  // fetch — which is why opening the row after a restart showed only the last few minutes of a
  // two-hour run. A still-running row re-syncs on each open, since the file has grown since the last.
  if (t.adopted && (!t.logSynced || t.status === 'running')) void syncLogFromDisk(t)
}

function cancelTask(t: TaskEntry) {
  if (t.chainRunId) {
    tasks.cancelChainRun(t.chainRunId)
    ws.send({ type: 'chain:cancel', runId: t.chainRunId })
  } else {
    tasks.cancel(t.id)
    ws.send({ type: 'task:cancel', taskId: t.id })
  }
}

async function rerun(t: TaskEntry) {
  if (!await confirmTrackEdits([{ funName: t.funName, params: t.params, projectUid: t.projectUid ?? '',
                                  imageUids: [t.imageUid] }])) return
  const oldId = t.id
  const newId = tasks.restart(oldId)       // a FRESH id — see `restart` in stores/tasks.ts
  if (!newId) return
  if (selectedId.value === oldId) selectedId.value = newId
  ws.send({ type: 'task:restart', taskId: newId, funName: t.funName,
            params: t.params, imageUid: t.imageUid, projectUid: t.projectUid })
}

// Shared with the per-module task list — one predicate, in utils/taskRerun.ts (see its header).
const canRerun = (t: TaskEntry) => canRerunTask(t)

// The way back from the green arrow on a module page's task list: each task has a home page, so the
// task manager offers it beside Rerun — one click back, with the task's function pre-selected there,
// without remembering which page you came from. Not in the pop-out: it has no pages to go to.
const router = useRouter()
const customModules = useCustomModulesStore()
const homePage = computed(() => {
  const t = selected.value
  if (!t || props.standalone) return null
  const home = taskHome(t.funName, taskDefs.byFn.get(t.funName))
  const item = home && navItemFor(allNavGroups(customModules.categories), home.path)
  return home && item ? { ...home, label: item.label } : null
})
function goHome() {
  const home = homePage.value
  if (!home) return
  if (home.rememberFn) rememberTaskFn(home.rememberFn.module, home.rememberFn.task)
  // land with the run's images selected, not just the page
  const t = selected.value
  const focus = t && taskImageFocus(t.funName, t.imageUids?.length ? t.imageUids : [t.imageUid])
  const setUid = focus && project.setUidOfImage(focus.imageUids[0])
  if (focus && setUid) project.focusImages(focus.scope, setUid, focus.imageUids)
  void router.push(home.path)
}

async function copyLog() {
  if (!selected.value?.log.length) return
  await copy(selected.value.log.join('\n'))
}

// status icon/colour/label come from the ONE canonical map (lib/taskStatus.ts)


// Pop the Task Manager out into its own browser window — the same idiom as the console's ↗, through
// the same helper. The open project rides in the query: the popup is a fresh app instance with none
// open, and this list is scoped to one (see modules/TasksView.vue).
function openTaskWindow() {
  const uid = projectMeta.current?.uid
  openPopoutWindow('/tasks-window', 1100, 700,
                   uid ? `?project=${encodeURIComponent(uid)}` : '')
}

const FILTERS: ChipOption[] = [
  { value: 'all',       label: 'All' },
  { value: 'active',    label: 'Active' },
  { value: 'done',      label: 'Done' },
  { value: 'failed',    label: 'Failed' },
  { value: 'cancelled', label: 'Cancelled' },
]
</script>

<template>
  <SplitPage storage-key="cc-tasks-list-width" :min="280" :max="760" :default-width="440">

    <!-- ── Toolbar ─────────────────────────────────────────────────────── -->
    <template #toolbar>
    <div class="tm-toolbar cc-row">
      <!-- The pop-out window has no header and no sidebar, so nothing else in it names the project —
           and it FOLLOWS switches made in the main window, silently rebuilding the list. Naming the
           project here is what makes that legible (and is how you can see the follow working at all).
           On /tasks the sidebar already says it, so it would be a second copy. -->
      <span class="tm-title">Task Manager<template v-if="props.standalone && projectMeta.current">
        <span class="tm-title-proj cc-muted"> · {{ projectMeta.current.name }}</span></template></span>

      <input v-model="query" class="tm-search cc-input-xs" type="search" placeholder="Search"
        aria-label="Search tasks"
        v-tooltip.bottom="'Filter by image, task, module or pool'" />

      <!-- The three VIEW preferences live behind one button: they are persisted settings you set once,
           unlike the filters below, which are per-lookup and so stay in sight. Lit while any is off its
           default, so a list narrowed by "This project" or widened by History never looks unexplained. -->
      <button ref="viewBtn" class="tm-icon cc-btn cc-btn-bare cc-btn-icon"
        :class="{ 'cc-btn-on cc-btn-on-solid': viewOpen, 'tm-icon-set': viewChanged }"
        @click="viewOpen = !viewOpen"
        v-tooltip.left="'View: history, project scope, auto-follow'">
        <i class="pi pi-eye" />
      </button>
      <TeleportPopover v-model="viewOpen" :anchor="viewBtn" placement="bottom-end">
        <div class="tm-view">
          <CcToggle v-model="settings.tasksShowHistory" label="History"
            v-tooltip.bottom="'Include runs recorded before this session'" />
          <CcToggle v-model="settings.tasksThisProjectOnly" label="This project"
            v-tooltip.bottom="'Hide tasks from other projects'" />
          <CcToggle v-model="settings.taskListAutoFollow" label="Auto-follow"
            v-tooltip.bottom="'Automatically select the newest running task'" />
        </div>
      </TeleportPopover>

      <button ref="throttleBtn" class="tm-icon cc-btn cc-btn-bare cc-btn-icon"
        :class="{ 'cc-btn-on cc-btn-on-solid': throttleOpen }"
        @click="throttleOpen = !throttleOpen"
        v-tooltip.left="'Throttle — how many tasks run at once, and how wide each may go'">
        <i class="pi pi-sliders-h" />
      </button>
      <TeleportPopover v-model="throttleOpen" :anchor="throttleBtn" placement="bottom-end">
        <PoolThrottle />
      </TeleportPopover>

      <button v-if="!props.standalone" class="tm-icon cc-btn cc-btn-bare cc-btn-icon"
        @click="openTaskWindow"
        v-tooltip.left="'Open the Task Manager in a separate window'">
        <i class="pi pi-external-link" />
      </button>
    </div>

    <!-- ── Filters — status and pool, two groups so they combine (failed AND gpu) ── -->
    <div class="cc-row cc-row-loose">
      <ChipSelect variant="segmented"
        :options="FILTERS" :model-value="statusFilter"
        aria-label="Filter tasks by status"
        v-tooltip.bottom="'Show only tasks in this state'"
        @update:model-value="v => statusFilter = v as typeof statusFilter" />
      <!-- a wrap unit: the label must not end a line with its chips on the next -->
      <span v-if="poolOptions.length" class="cc-row-group">
        <span class="cc-eyebrow cc-fs-2xs">Pool</span>
        <ChipSelect variant="segmented"
          :options="poolOptions" :model-value="poolFilter"
          aria-label="Filter tasks by resource pool"
          v-tooltip.bottom="'Show only tasks run in this pool'"
          @update:model-value="v => poolFilter = String(v)" />
      </span>
    </div>

    </template>

    <!-- ── Body ───────────────────────────────────────────────────────── -->

      <!-- Task list — the canonical table (docs/UI.md). `single`: a row IS selected here, and what it
           selects is what the log pane shows. The selected-row highlight is the table's own
           `--cc-selected`; this page used to hand-roll the same left-rule idiom in `--cc-accent`
           (purple = form-control chrome). See docs/todo/TASK_LIST_UNIFICATION_PLAN.md.
           `@row-click` rather than `@update:model-value` — clicking the row that is already selected
           emits no model change, and re-opening a row is what triggers its log backfill. -->
      <template #list>
        <SelectionTable
          class="tm-table" selection-mode="single" density="compact"
          :columns="TM_COLUMNS" :rows="rows"
          id-key="id" :model-value="selectedId ?? undefined"
          sort-storage-key="cc.tasks.sort" column-width-key="cc.tasks.colw"
          actions-width="3.9rem"
          :row-tooltip="r => r.projectLabel ? `${r.task} — from ${r.projectLabel}` : r.task"
          @row-click="r => select(r.entry)">

          <template #cell-status="{ row: r }">
            <i :class="['pi', TASK_STATUS[r.shownStatus].icon, 'row-icon']"
              :style="{ color: TASK_STATUS[r.shownStatus].color }"
              v-tooltip.right="r.hpcTip || r.queuedTip || TASK_STATUS[r.shownStatus].label" />
          </template>

          <template #cell-module="{ row: r }">
            <span class="cc-module-tag" :style="moduleTagStyle(r.module)">
              <span class="cc-module-tag-mod">{{ r.module }}</span>
            </span>
          </template>

          <template #cell-task="{ row: r }">
            <!-- the `#N` counter numbers THIS session's work; a row read back from the run log has none -->
            <span v-if="!r.history" class="row-seq cc-muted cc-fs-2xs">#{{ r.seq }}</span>
            <span v-if="r.chainLabel" class="chain-pill" v-tooltip.right="r.chainTip">
              <i class="pi pi-sitemap" />{{ r.chainLabel }}
            </span>
            {{ r.task }}
            <span v-if="r.queuedReason" class="cc-muted cc-fs-2xs" v-tooltip.right="r.queuedTip">· {{ r.queuedReason }}</span>
          </template>

          <template #cell-pool="{ row: r }">
            <!-- name only: the column header already says what it is, the icon would just crowd it -->
            <span v-if="r.pool" class="cc-pool-tag" v-tooltip.right="`Resource pool: ${r.pool}`">{{ r.pool }}</span>
          </template>

          <template #cell-image="{ row: r }">
            <span class="tm-image">
              <span v-if="r.projectLabel" class="cc-muted"
                v-tooltip.right="'From another project'">{{ r.projectLabel }} ·</span>
              <span class="cc-uid tm-uid">{{ r.imageUid }}</span>{{ r.image }}
            </span>
          </template>

          <!-- blank unless there is a fraction to show — an empty cell says "no reading", a 0% bar
               would claim one. Same column on the per-module list. -->
          <template #cell-progress="{ row: r }">
            <CcProgressBar v-if="r.hasProgress" :value="r.progress" :aria-label="`${r.task} progress`" />
            <span v-else />
          </template>

          <template #cell-elapsed="{ row: r }">
            <span class="row-elapsed cc-muted cc-fs-2xs">{{ r.elapsed }}</span>
          </template>

          <template #cell-startedAtLabel="{ row: r }">
            <span class="row-when cc-muted cc-fs-2xs"
              v-tooltip.left="r.entry.startedAt ? r.entry.startedAt.toLocaleString() : ''">{{ r.startedAtLabel }}</span>
          </template>

          <template #actions="{ row: r }">
            <button v-if="r.canCancel || r.cancelling" :disabled="r.cancelling"
              class="ra-btn cc-btn cc-btn-bare cc-btn-icon danger" @click="cancelTask(r.entry)"
              v-tooltip.left="r.cancelling ? 'Cancelling…' : r.chainLabel ? 'Stop chain run' : 'Cancel task'">
              <i :class="['pi', r.cancelling ? 'pi-spin pi-spinner' : 'pi-times']" />
            </button>
            <button v-if="r.canRerun"
              class="ra-btn cc-btn cc-btn-bare cc-btn-icon" @click="rerun(r.entry)" v-tooltip.left="'Rerun'">
              <i class="pi pi-replay" />
            </button>
            <button v-if="!r.history && (isTerminalStatus(r.status))"
              class="ra-btn cc-btn cc-btn-bare cc-btn-icon" @click="tasks.remove(r.id)" v-tooltip.left="'Dismiss'">
              <i class="pi pi-trash" />
            </button>
          </template>

          <template #empty>No tasks.</template>
        </SelectionTable>
      </template>

      <!-- Log panel -->
      <div class="tm-log-panel">
        <template v-if="selected">
          <div class="log-header">
            <i :class="['pi', TASK_STATUS[hpcShownStatus(selected.status, selected.hpcStage)].icon, 'log-status-icon']"
               :style="{ color: TASK_STATUS[hpcShownStatus(selected.status, selected.hpcStage)].color }" />
            <div class="log-title-block">
              <div class="log-title-row">
                <span class="log-title">#{{ selected.seq }} — {{ selected.label }}</span>
                <span v-if="selected.chainRunId" class="chain-pill sm"
                  v-tooltip.right="`Chain: ${selected.chainName ?? selected.chainRunId} / ${selected.chainRunId}`">
                  <i class="pi pi-sitemap" />{{ selected.chainName || selected.chainRunId }}
                </span>
              </div>
              <span class="log-image cc-muted cc-fs-xs">{{ selected.imageName }}<template
                v-if="launcher(selected)"> · by {{ launcher(selected) }}</template></span>
            </div>
            <span v-if="elapsed(selected)" class="log-elapsed cc-muted cc-fs-xs">{{ elapsed(selected) }}</span>
            <div class="log-actions">
              <button class="ra-btn cc-btn cc-btn-bare cc-btn-icon" @click="copyLog" v-tooltip.left="copied() ? 'Copied!' : 'Copy log'">
                <i :class="['pi', copied() ? 'pi-check' : 'pi-copy']" />
              </button>
              <!-- The tab's copy of a log has holes wherever the socket was down; the file on disk does
                   not. Offered for any row with a start (an adopted one syncs on open anyway) so a run
                   this tab launched and then lost the backend under can still be read in full. -->
              <button v-if="selected.startedAt" class="ra-btn cc-btn cc-btn-bare cc-btn-icon"
                :disabled="syncing(selected)" @click="syncLogFromDisk(selected)"
                v-tooltip.left="'Reload log from disk'">
                <i :class="['pi', syncing(selected) ? 'pi-spin pi-spinner' : 'pi-refresh']" />
              </button>
              <button v-if="homePage" class="ra-btn home-btn cc-btn cc-btn-bare cc-btn-icon" @click="goHome"
                v-tooltip.left="`Back to ${homePage.label}`">
                <i class="pi pi-arrow-right" />
              </button>
              <button v-if="canCancelTask(selected) || selected.cancelling" :disabled="selected.cancelling"
                class="ra-btn cc-btn cc-btn-bare cc-btn-icon danger" @click="cancelTask(selected)"
                v-tooltip.left="selected.cancelling ? 'Cancelling…' : selected.chainRunId ? 'Stop chain run' : 'Cancel task'">
                <i :class="['pi', selected.cancelling ? 'pi-spin pi-spinner' : 'pi-times']" />
              </button>
              <button v-if="canRerun(selected)"
                class="ra-btn cc-btn cc-btn-bare cc-btn-icon" @click="rerun(selected)" v-tooltip.left="'Rerun'">
                <i class="pi pi-replay" />
              </button>
            </div>
          </div>

          <CcProgressBar v-if="hpcShownStatus(selected.status, selected.hpcStage) === 'running' && selected.progress !== undefined"
            class="log-progress" :value="selected.progress"
            :aria-label="`${selected.label} progress`" />

          <pre ref="logEl" class="log-body">{{ selected.log.join('\n') || '— no output yet —' }}</pre>
        </template>

        <div v-else class="log-empty cc-empty">
          <i class="pi pi-list-check" />
          <span>Select a task to view its log.</span>
        </div>
      </div>
  </SplitPage>
</template>

<style scoped>
/* the page frame (toolbar, list | log split, divider) is SplitPage's */
/* ── Toolbar ──────────────────────────────────────────────────────────── */
.tm-toolbar { flex-wrap: nowrap; }   /* + .cc-row; the bar chrome is SplitPage's */
.tm-title-proj { font-weight: 400; }
.tm-title {
  font-size: var(--cc-fs-md);
  font-weight: 600;
  color: var(--cc-text);
  flex-shrink: 0;
  margin-right: auto;       /* everything else sits right: search, then the icon buttons */
}
.tm-search { width: 12rem; flex-shrink: 1; min-width: 6rem; }


.tm-view { display: flex; flex-direction: column; gap: 0.45rem; }

/* view / throttle / pop-out — one bare-icon treatment */
.tm-icon { transition: background 0.1s, color 0.1s; }   /* + cc-btn cc-btn-bare cc-btn-icon */
.tm-icon:hover { background: var(--cc-surface-2); color: var(--cc-text); }
.tm-icon-set { color: var(--cc-accent); }               /* a view preference is off its default */

.row-icon { font-size: var(--cc-fs-md); flex-shrink: 0; }
/* status icon colour is inline from TASK_STATUS (lib/taskStatus.ts) */

.row-seq { font-family: var(--cc-mono); margin-right: 0.2rem; }
.chain-pill {
  display: inline-flex;
  align-items: center;
  gap: 0.2rem;
  font-size: var(--cc-fs-3xs);
  font-weight: 700;
  padding: 0.05rem 0.3rem;
  border-radius: var(--cc-radius-xs);
  /* purple is right here — this is a BADGE (form/control chrome), not a row selection */
  background: color-mix(in srgb, var(--cc-accent) 13%, transparent);
  color: var(--cc-accent);
  flex-shrink: 0;
  max-width: 7rem;
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
  text-transform: uppercase;
  letter-spacing: 0.03em;
}
.chain-pill .pi { font-size: var(--cc-fs-3xs); flex-shrink: 0; }
.chain-pill.sm { font-size: var(--cc-fs-2xs); padding: 0.1rem 0.4rem; max-width: 10rem; }
.log-title-row { display: flex; align-items: center; gap: 0.4rem; min-width: 0; }
.row-elapsed { font-family: var(--cc-mono); flex-shrink: 0; }
.row-when    { font-family: var(--cc-mono); flex-shrink: 0; white-space: nowrap; }

/* the image cell: uid chip then name, the name taking the leftover */
.tm-image { display: flex; align-items: center; gap: 0.25rem; min-width: 0; }
/* + .cc-uid — this site's own half is only the chip (see TaskList's twin) */
.tm-uid {
  flex-shrink: 0;
  background: var(--cc-surface-2);
  padding: 0 0.2rem;
  border-radius: var(--cc-radius-xs);
}

/* Row actions were hover-revealed here (`opacity: 0`) and always visible in the per-module list — a
   difference nobody chose. `#actions` has no hover-reveal, so adopting the table settles it toward
   always visible on both (docs/todo/TASK_LIST_UNIFICATION_PLAN.md → Decision 8). */
/* `actions-width` is sized to what can appear AT ONCE, not to the number of buttons declared: cancel
   shows only while running/queued and rerun/dismiss only once terminal, so the most a row ever shows
   is two: 2 × 1.5rem + the compact 0.15rem gap + 2 × 0.3rem cell padding = 3.75rem, plus slack. The
   table is sized, so its cells clip — an undersized column hides a button behind a "…". Reserving
   for three left a running row's lone ✕ floating at the far edge of an empty column. */
.tm-table :deep(.sel-actions) .cc-btn { padding: 0.15rem 0.25rem; }
/* the mirror of the per-module list's green "open in task manager" arrow (TaskList .jump-btn) */
.home-btn { color: var(--cc-ink-green); -webkit-text-stroke: 0.4px var(--cc-ink-green); }

/* ── Log panel ────────────────────────────────────────────────────────── */
.tm-log-panel {
  flex: 1;
  display: flex;
  flex-direction: column;
  overflow: hidden;
  background: var(--cc-bg);
}
.log-empty { flex: 1; }
.log-empty .pi { font-size: 1.5rem; opacity: 0.3; }

.log-header {
  display: flex;
  align-items: center;
  gap: 0.5rem;
  padding: 0.55rem 0.9rem;
  border-bottom: 1px solid var(--cc-border);
  flex-shrink: 0;
  background: var(--cc-surface-1);
}
.log-status-icon { font-size: var(--cc-fs-lg); flex-shrink: 0; }
/* log-status-icon colour is inline from TASK_STATUS (lib/taskStatus.ts) */

.log-title-block { flex: 1; min-width: 0; display: flex; flex-direction: column; }
.log-title { font-size: var(--cc-fs-md); font-weight: 600; color: var(--cc-text); white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.log-image { white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
.log-elapsed { font-family: var(--cc-mono); flex-shrink: 0; }
.log-actions { display: flex; gap: 0.15rem; flex-shrink: 0; }

/* geometry only — the bar itself is CcProgressBar */
.log-progress { flex-shrink: 0; }

.log-body {
  flex: 1;
  overflow-y: auto;
  margin: 0;
  padding: 0.75rem 1rem;
  font-family: var(--cc-mono);
  font-size: var(--cc-fs-sm);
  color: var(--cc-text-dim);
  background: var(--cc-console-bg, var(--cc-bg));
  white-space: pre-wrap;
  word-break: break-all;
  line-height: 1.55;
}

/* ── Shared button style ──────────────────────────────────────────────── */
/* .ra-btn → cc-btn cc-btn-bare cc-btn-icon */
.ra-btn:hover { background: var(--cc-surface-2); color: var(--cc-text); }
.ra-btn.danger:hover { background: var(--cc-tint-red); color: var(--cc-ink-red); }
</style>
