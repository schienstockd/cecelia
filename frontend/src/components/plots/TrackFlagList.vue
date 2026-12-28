<!-- Flags as rows, each with one answer: "Fine" takes a flag off the list, "Flag again" puts it back.
     Knows nothing of the timeline. -->
<script setup lang="ts">
import { computed } from 'vue'
import TrackFlagAnswer from './TrackFlagAnswer.vue'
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
      <TrackFlagAnswer :fine="fine" :disabled="busy || !row.flag.key" @answer="emit('answer', row.flag)" />
    </template>
  </SelectionTable>
</template>
