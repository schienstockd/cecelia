<!-- "This run replaces track edits made by hand": the question `lib/trackEditsGuard.ts` asks before a
     tracking run. One mount in App.vue. -->
<script setup lang="ts">
import { computed } from 'vue'
import BaseModal from './BaseModal.vue'
import InlineNote from './InlineNote.vue'
import SelectionTable, { type SelectionColumn } from './SelectionTable.vue'
import { trackEditsQuestion } from '../lib/trackEditsGuard'
import { useProjectStore } from '../stores/project'

const COLUMNS: SelectionColumn[] = [{ key: 'name', label: 'Image', ellipsis: true }, { key: 'n', label: 'Edits' }]
const project = useProjectStore()
const rows = computed(() => Object.entries(trackEditsQuestion.value?.edits ?? {})
  .map(([uid, n]) => ({ uid, n, name: project.imageByUid(uid)?.name || uid }))
  .sort((a, b) => a.name.localeCompare(b.name)))
const total = computed(() => rows.value.reduce((s, r) => s + r.n, 0))
const answer = (run: boolean) => trackEditsQuestion.value?.answer(run)
</script>

<template>
  <BaseModal title="Replace track edits?" icon="pi-exclamation-triangle" width="460px" @close="answer(false)">
    <InlineNote severity="warn"
                :short="`Tracking again replaces ${total} track edit${total === 1 ? '' : 's'} made by hand.`" />
    <SelectionTable class="edits-table" :columns="COLUMNS" :rows="rows" id-key="uid" selection-mode="none"
                    :row-tooltip="r => r.name" />
    <template #footer>
      <button class="cc-btn cc-btn-ghost" v-tooltip.top="'Keep the edits, don\'t run'"
              @click="answer(false)">Cancel</button>
      <button class="cc-btn cc-btn-danger" v-tooltip.top="'Run tracking and lose these edits'"
              @click="answer(true)"><i class="pi pi-play" /> Replace edits</button>
    </template>
  </BaseModal>
</template>

<style scoped>
.edits-table { margin-top: 0.5rem; }
</style>
