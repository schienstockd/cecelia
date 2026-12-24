<!--
  The viewer window's Edit panel: the selected cells and the edits not in the measures yet
  (docs/todo/CORRECTION_DIRECT_PLAN.md → P2; layout: docs/todo/correction-draw/mock.html). It takes the
  place of the other sections while Edit is on. State and requests are `composables/useVwLabelEdit.ts`.
-->
<script setup lang="ts">
import CcToggle from '../CcToggle.vue'
import ConfirmButton from '../ConfirmButton.vue'
import { planesText, type EditCell, type LabelEditState } from '../../utils/viewer/labelEdit'

defineProps<{
  valueName: string; keepNeighbours: boolean
  state: LabelEditState | null; blocked: string
  selected: number[]; cell: EditCell | null; stack: boolean
  note: { text: string; bad?: boolean } | null
}>()
defineEmits<{ 'update:keepNeighbours': [boolean]; merge: []; remove: []; clear: []; discard: [] }>()
</script>

<template>
  <div class="vw-edit">
    <span class="vw-edit-name">{{ valueName || 'No segmentation' }}</span>

    <p v-if="blocked" class="cc-muted-warn cc-fs-xs vw-edit-line">{{ blocked }}</p>
    <div v-else-if="state?.foreign" class="cc-card cc-card-2 vw-edit-box">
      <span class="cc-muted-warn cc-fs-xs">{{ state.foreign }} edit{{ state.foreign === 1 ? '' : 's' }} drawn on an older mask</span>
      <ConfirmButton v-slot="{ armed, press }" @confirm="$emit('discard')">
        <button class="cc-btn" :class="armed ? 'cc-btn-danger' : 'cc-btn-danger-ghost'" @click="press"
                v-tooltip.bottom="armed ? 'Click again to remove them' : 'Remove them and edit the mask as it is now'">
          <i class="pi" :class="armed ? 'pi-exclamation-triangle' : 'pi-trash'" /> Remove
        </button>
      </ConfirmButton>
    </div>

    <template v-else>
      <div class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-xs" v-tooltip.bottom="'Drawing never takes pixels from another cell'">Keep neighbours intact</span>
        <CcToggle class="vw-edit-end" :model-value="keepNeighbours" aria-label="Keep neighbours intact"
                  @update:model-value="(v: boolean) => $emit('update:keepNeighbours', v)" />
      </div>

      <div class="cc-card cc-card-2 vw-edit-box">
        <template v-if="selected.length">
          <div class="cc-row cc-row-tight">
            <b>{{ selected.length === 1 ? `Cell ${selected[0]}` : `${selected.length} cells` }}</b>
            <span v-if="stack && cell" class="cc-muted cc-fs-2xs vw-edit-end">{{ planesText(cell) }}</span>
          </div>
          <div class="cc-row cc-row-tight">
            <button v-if="selected.length > 1" class="cc-btn cc-btn-ghost" v-tooltip.bottom="'Into the first cell selected (M)'"
                    @click="$emit('merge')">Merge</button>
            <button class="cc-btn cc-btn-danger-ghost" v-tooltip.bottom="'On every plane of this timepoint (Delete)'"
                    @click="$emit('remove')">Delete</button>
            <button class="cc-btn cc-btn-ghost" v-tooltip.bottom="'Clear the selection (Esc)'" @click="$emit('clear')">Deselect</button>
          </div>
        </template>
        <span v-else class="cc-muted cc-fs-xs">No cell selected</span>
      </div>
      <p v-if="state?.pending" class="cc-muted cc-fs-xs vw-edit-line">
        {{ state.pending }} edit{{ state.pending === 1 ? '' : 's' }} not in the measures yet</p>
    </template>
    <p v-if="note" class="cc-fs-xs vw-edit-line" :class="note.bad ? 'cc-muted-error' : 'cc-muted'" role="status">{{ note.text }}</p>
  </div>
</template>

<style scoped>
.vw-edit { display: flex; flex-direction: column; gap: 0.5rem; }
.vw-edit-name { font-weight: 600; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; min-width: 0; }
.vw-edit-end { margin-left: auto; }
.vw-edit-box { display: flex; flex-direction: column; gap: 0.35rem; padding: 0.5rem; }
.vw-edit-line { margin: 0; }
</style>
