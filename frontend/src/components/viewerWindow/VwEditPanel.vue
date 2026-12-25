<!--
  The viewer window's Edit panel: the selected cells and the edits not in the measures yet
  (docs/todo/CORRECTION_DIRECT_PLAN.md → P2; layout: docs/todo/correction-draw/mock.html). It takes the
  place of the other sections while Edit is on. State and requests are `composables/useVwLabelEdit.ts`.
-->
<script setup lang="ts">
import { ref } from 'vue'
import CcToggle from '../CcToggle.vue'
import ConfirmButton from '../ConfirmButton.vue'
import VwMeasureSettings from './VwMeasureSettings.vue'
import { BRUSH, hasGap, planesText, type EditCell, type LabelEditState, type MeasureSettings } from '../../utils/viewer/labelEdit'

defineProps<{
  valueName: string; keepNeighbours: boolean
  /** the brush's width in pixels, null for a tool without one */
  brush: number | null
  state: LabelEditState | null; blocked: string
  selected: number[]; cell: EditCell | null; stack: boolean
  note: { text: string; bad?: boolean } | null
  /** the image's versions, and the one on screen: what to measure from, when it has to ask */
  images: string[]; image: string
  updating: boolean; saving: boolean
}>()
/** Asked for only when the server has no record (`state.measured` is null). */
const asked = ref<MeasureSettings>()
defineEmits<{ 'update:keepNeighbours': [boolean]; 'update:brush': [number]; fill: []; merge: []; remove: []; clear: []; discard: []; update: [MeasureSettings?] }>()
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

      <div v-if="brush !== null" class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-xs">Brush</span>
        <input type="range" class="vw-edit-grow" :min="BRUSH.min" :max="BRUSH.max" :step="1" :value="brush" aria-label="Brush size"
               v-tooltip.bottom="'Brush width in image pixels ([ and ])'"
               @input="$emit('update:brush', Number(($event.target as HTMLInputElement).value))">
        <span class="cc-readout cc-fs-2xs">{{ brush }} px</span>
      </div>

      <div class="cc-card cc-card-2 vw-edit-box">
        <template v-if="selected.length">
          <div class="cc-row cc-row-tight">
            <b>{{ selected.length === 1 ? `Cell ${selected[0]}` : `${selected.length} cells` }}</b>
            <span v-if="stack && cell" class="cc-muted cc-fs-2xs vw-edit-end">{{ planesText(cell) }}</span>
          </div>
          <button v-if="cell && hasGap(cell)" class="cc-btn cc-btn-ghost" v-tooltip.bottom="'In shapes between those above and below (F)'"
                  @click="$emit('fill')">Fill planes between</button>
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
      <p v-if="updating" class="cc-muted cc-fs-xs vw-edit-line" role="status">
        <i class="pi pi-spin pi-spinner" /> Updating the measures. You can edit again when it's done.</p>
      <div v-else-if="state?.pending" class="cc-card cc-card-2 vw-edit-box">
        <span class="cc-muted cc-fs-xs">{{ state.pending }} edit{{ state.pending === 1 ? '' : 's' }} not in the measures yet</span>
        <span v-if="state.alsoMasks.length" class="cc-muted cc-fs-xs">Nucleus and halo outlines follow with the update</span>
        <VwMeasureSettings v-if="state.measured === null" :images="images" :image="image" :stack="stack"
                           :intensity="state.tableIntensity ?? 'mean'"
                           @change="(v: MeasureSettings) => asked = v" />
        <button class="cc-btn cc-btn-primary" :disabled="saving"
                v-tooltip.bottom="'Keeps tracks and clusters; edits can\'t be undone after'"
                @click="$emit('update', state.measured === null ? asked : undefined)">Update measures</button>
      </div>
    </template>
    <p v-if="note" class="cc-fs-xs vw-edit-line" :class="note.bad ? 'cc-muted-error' : 'cc-muted'" role="status">{{ note.text }}</p>
  </div>
</template>

<style scoped>
.vw-edit { display: flex; flex-direction: column; gap: 0.5rem; }
.vw-edit-name { font-weight: 600; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; min-width: 0; }
.vw-edit-end { margin-left: auto; }
.vw-edit-grow { flex: 1; min-width: 0; }
.vw-edit-box { display: flex; flex-direction: column; gap: 0.35rem; padding: 0.5rem; }
.vw-edit-box > .cc-btn { align-self: flex-start; }
.vw-edit-line { margin: 0; }
</style>
