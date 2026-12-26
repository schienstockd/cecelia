<!-- Flags as rows, each with one answer: "Fine" takes a flag off the list, "Flag again" puts it back.
     Knows nothing of the timeline, so the viewer can show the same rows. -->
<script setup lang="ts">
import { computed } from 'vue'
import SelectionTable, { type SelectionColumn } from '../SelectionTable.vue'
import { KIND_LABEL, type TrackIssue } from '../../lib/trackCorrection'

const props = defineProps<{ flags: readonly TrackIssue[]; fine?: boolean; busy?: boolean }>()
const emit = defineEmits<{ answer: [flag: TrackIssue] }>()

const COLUMNS: SelectionColumn[] = [
  { key: 'kind', label: 'Flag' }, { key: 'tracks', label: 'Tracks' }, { key: 'reason', label: 'Why', ellipsis: true },
]
const rows = computed(() => props.flags.map((f, i) => ({
  id: `${f.key}#${i}`, flag: f, kind: KIND_LABEL[f.kind] ?? f.kind, tracks: f.trackIds.join(', '),
  reason: f.reason, advice: f.advice || f.reason,
})))
</script>

<template>
  <SelectionTable :columns="COLUMNS" :rows="rows" id-key="id" selection-mode="none" density="compact" :row-tooltip="r => r.advice">
    <template #actions="{ row }">
      <button class="cc-btn cc-btn-ghost cc-btn-dense" :disabled="busy || !row.flag.key"
              v-tooltip.left="fine ? 'Put it back on the list' : 'Nothing to fix here: take it off the list'"
              @click="emit('answer', row.flag)">{{ fine ? 'Flag again' : 'Fine' }}</button>
    </template>
  </SelectionTable>
</template>
