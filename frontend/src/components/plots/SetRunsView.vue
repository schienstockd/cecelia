<!--
  The set's runs on a canvas (docs/todo/WORKBENCH_PLAN.md → Units): the Task Manager's rows for this
  set's images — this session's live runs, then each image's run log. A record, not a handle: no
  rerun, cancel or dismiss here; the Task Manager does those. Rows are built locally
  (`utils/setRuns.ts`), never written to the task store, whose history belongs to the Task Manager.
-->
<script setup lang="ts">
import { computed, onMounted } from 'vue'
import { useProjectStore } from '../../stores/project'
import { useTaskStore } from '../../stores/tasks'
import { useTaskDefsStore } from '../../stores/taskDefs'
import { TASK_STATUS } from '../../lib/taskStatus'
import { setRunEntries } from '../../utils/setRuns'
import { taskRows } from '../../utils/taskRows'
import { moduleTagStyle } from '../../utils/taskModule'
import { useNowTick } from '../../composables/useNowTick'
import SelectionTable, { type SelectionColumn } from '../SelectionTable.vue'
import CcProgressBar from '../CcProgressBar.vue'

const props = defineProps<{ projectUid: string; setUid: string | null }>()

const project = useProjectStore()
const tasks = useTaskStore()
const taskDefs = useTaskDefsStore()
const now = useNowTick()
onMounted(() => void taskDefs.ensureLoaded())   // so a row reads "Cellpose", not "cellpose"

const images = computed(() => project.sets.find(s => s.uid === props.setUid)?.images ?? [])
const rows = computed(() => taskRows(
  setRunEntries(images.value, tasks.tasks, { projectUid: props.projectUid, labelFor: f => taskDefs.labelFor(f) }),
  { currentProjectUid: props.projectUid, thisProjectOnly: true, nameOfProject: () => undefined, now: now.value }))

const COLUMNS: SelectionColumn[] = [
  { key: 'status',   label: '',       fixed: true, width: 24 },
  { key: 'module',   label: 'Module', sortable: true, ellipsis: true, width: 70 },
  { key: 'task',     label: 'Task',   sortable: true, ellipsis: true, width: 120 },
  { key: 'image',    label: 'Image',  sortable: true, ellipsis: true, width: 100 },
  { key: 'progress', label: '',       fixed: true, width: 36 },
  { key: 'startedAtLabel', label: 'Date', sortable: true, sortKey: 'startedAtMs', ellipsis: true, width: 92 },
]
</script>

<template>
  <div class="srv">
    <SelectionTable selection-mode="none" density="compact" :columns="COLUMNS" :rows="rows" id-key="id"
                    sort-storage-key="cc.workbench.runs.sort"
                    :row-tooltip="r => `${r.task} · ${r.image}`">
      <template #cell-status="{ row: r }">
        <i :class="['pi', TASK_STATUS[r.shownStatus].icon]" :style="{ color: TASK_STATUS[r.shownStatus].color }"
           v-tooltip.right="TASK_STATUS[r.shownStatus].label" />
      </template>
      <template #cell-module="{ row: r }">
        <span class="cc-module-tag" :style="moduleTagStyle(r.module)"><span class="cc-module-tag-mod">{{ r.module }}</span></span>
      </template>
      <template #cell-progress="{ row: r }">
        <CcProgressBar v-if="r.hasProgress" :value="r.progress" :aria-label="`${r.task} progress`" />
        <span v-else />
      </template>
      <template #cell-startedAtLabel="{ row: r }">
        <span class="cc-muted cc-fs-2xs" v-tooltip.left="r.entry.startedAt ? r.entry.startedAt.toLocaleString() : ''">{{ r.startedAtLabel }}</span>
      </template>
      <template #empty>No runs on this set yet.</template>
    </SelectionTable>
  </div>
</template>

<style scoped>
.srv { height: 100%; min-height: 0; overflow: auto; }
</style>
