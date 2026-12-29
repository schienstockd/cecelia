<!--
  The viewer window's Edit panel: the selected cells and the edits not in the measures yet
  (docs/todo/CORRECTION_DIRECT_PLAN.md → P2; layout: docs/todo/correction-draw/mock.html). It takes the
  place of the other sections while Edit is on. State and requests are `composables/useVwLabelEdit.ts`; with the
  Tracks strip on, the selected track takes the selected cells' place (the default slot, `VwTrackBox.vue`).
-->
<script setup lang="ts">
import { computed, ref } from 'vue'
import CcToggle from '../CcToggle.vue'
import ConfirmButton from '../ConfirmButton.vue'
import VwMeasureSettings from './VwMeasureSettings.vue'
import VwTrackMeasureSettings from './VwTrackMeasureSettings.vue'
import { BRUSH, hasGap, planesText, type EditCell, type LabelEditState, type MeasureSettings, type TrackMeasureSettings } from '../../utils/viewer/labelEdit'
import { lostText, type FlagsLost } from '../../utils/viewer/trackFlags'
import { UPDATE_TRACKS_FUN, updateFun } from '../../utils/viewer/trackEdit'

const props = defineProps<{
  valueName: string; keepNeighbours: boolean
  /** the mask is drawn filled, not as outlines */
  filled: boolean
  /** the brush's width in pixels, null for a tool without one */
  brush: number | null
  state: LabelEditState | null; blocked: string
  selected: number[]; cell: EditCell | null; stack: boolean
  note: { text: string; bad?: boolean } | null
  /** the image's versions, and the one on screen: what to measure from, when it has to ask */
  images: string[]; image: string
  updating: boolean; saving: boolean
  /** the Tracks strip is on, and a new outline is being drawn there */
  tracks?: boolean; drawing?: boolean
  /** some waiting track edits can only be taken off */
  canRetire?: boolean
  /** *Update measures* would lose this many flags, or that isn't known: ask first. null = nothing to ask */
  question?: FlagsLost | null
}>()
/** Asked for only when the server has no record (`measured`, `trackMeasured` null). */
const asked = ref<MeasureSettings>()
const askedTracks = ref<TrackMeasureSettings>()
const ofTracks = computed(() => !!props.state && updateFun(props.state) === UPDATE_TRACKS_FUN)
const askCells = computed(() => !ofTracks.value && props.state?.measured === null)
const askTracks = computed(() => !!props.state?.tracks?.toMeasure && props.state.trackMeasured === null)
/** what *Update measures* is sent: only what the server has no record of */
const settings = () => askCells.value || askTracks.value
  ? { ...(askCells.value ? asked.value : {}), ...(askTracks.value ? askedTracks.value : {}) } : undefined
defineEmits<{ 'update:keepNeighbours': [boolean]; 'update:filled': [boolean]; 'update:brush': [number]; fill: []; merge: []; remove: []; clear: []; discard: []; retire: []; update: [Partial<MeasureSettings & TrackMeasureSettings>?]
              updateAnyway: [Partial<MeasureSettings & TrackMeasureSettings>?]; goBack: [] }>()
</script>

<template>
  <div class="vw-edit">
    <span class="vw-edit-name">{{ valueName || 'No segmentation' }}</span>

    <p v-if="blocked" class="cc-muted-warn cc-fs-xs vw-edit-line">{{ blocked }}</p>
    <div v-else-if="state?.foreign" class="cc-card cc-card-2 cc-card-stack">
      <span class="cc-muted-warn cc-fs-xs">{{ state.foreign }} edit{{ state.foreign === 1 ? '' : 's' }} drawn on an older mask</span>
      <ConfirmButton v-slot="{ armed, press }" @confirm="$emit('discard')">
        <button class="cc-btn" :class="armed ? 'cc-btn-danger' : 'cc-btn-danger-ghost'" @click="press"
                v-tooltip.bottom="armed ? 'Click again to remove them' : 'Remove them and edit the mask as it is now'">
          <i class="pi" :class="armed ? 'pi-exclamation-triangle' : 'pi-trash'" /> Remove
        </button>
      </ConfirmButton>
    </div>

    <template v-else>
      <p v-if="tracks && state?.tracks?.blocked" class="cc-muted-warn cc-fs-xs vw-edit-line">{{ state.tracks.blocked }}</p>
      <div v-if="canRetire" class="cc-card cc-card-2 cc-card-stack">
        <span v-if="state?.tracks?.stale" class="cc-muted-warn cc-fs-xs">{{ state.tracks.stale }} edit{{ state.tracks.stale === 1 ? '' : 's' }} made on older tracks</span>
        <ConfirmButton v-slot="{ armed, press }" @confirm="$emit('retire')">
          <button class="cc-btn" :class="armed ? 'cc-btn-danger' : 'cc-btn-danger-ghost'" :disabled="saving" @click="press"
                  v-tooltip.bottom="armed ? 'Click again to remove them' : 'Outlines you drew stay'">
            <i class="pi" :class="armed ? 'pi-exclamation-triangle' : 'pi-trash'" /> Remove track edits
          </button>
        </ConfirmButton>
      </div>
      <div class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-xs">Fill cells</span>
        <CcToggle class="vw-edit-end" :model-value="filled" aria-label="Fill cells" v-tooltip.bottom="'Off: outlines only, so the image shows'"
                  @update:model-value="(v: boolean) => $emit('update:filled', v)" />
      </div>
      <div v-if="!tracks || drawing" class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-xs" v-tooltip.bottom="'Drawing never takes pixels from another cell'">Keep neighbours intact</span>
        <CcToggle class="vw-edit-end" :model-value="keepNeighbours" aria-label="Keep neighbours intact"
                  @update:model-value="(v: boolean) => $emit('update:keepNeighbours', v)" />
      </div>

      <div v-if="brush !== null && !tracks" class="cc-row cc-row-tight">
        <span class="cc-muted cc-fs-xs">Brush</span>
        <input type="range" class="vw-edit-grow" :min="BRUSH.min" :max="BRUSH.max" :step="1" :value="brush" aria-label="Brush size"
               v-tooltip.bottom="'Brush width in image pixels ([ and ])'"
               @input="$emit('update:brush', Number(($event.target as HTMLInputElement).value))">
        <span class="cc-readout cc-fs-2xs">{{ brush }} px</span>
      </div>

      <slot v-if="tracks" />
      <div v-else class="cc-card cc-card-2 cc-card-stack">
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
      <div v-else-if="state?.pending" class="cc-card cc-card-2 cc-card-stack">
        <span class="cc-muted cc-fs-xs">{{ state.pending }} edit{{ state.pending === 1 ? '' : 's' }} not in the measures yet</span>
        <span v-if="state.alsoMasks.length && !ofTracks" class="cc-muted cc-fs-xs">Nucleus and halo outlines follow with the update</span>
        <VwTrackMeasureSettings v-if="askTracks" @change="v => askedTracks = v" />
        <VwMeasureSettings v-if="askCells" :images="images" :image="image" :stack="stack"
                           :intensity="state.tableIntensity ?? 'mean'"
                           @change="(v: MeasureSettings) => asked = v" />
        <!-- not a ConfirmButton: this stays up through checking, a count or a failed scan -->
        <template v-if="question != null">
          <span class="cc-muted-warn cc-fs-xs" role="status">{{ lostText(question) }}</span>
          <div class="cc-row cc-row-tight">
            <button class="cc-btn cc-btn-primary" :disabled="saving || !!canRetire" @click="$emit('updateAnyway', settings())">Update anyway</button>
            <button class="cc-btn cc-btn-ghost" @click="$emit('goBack')">Go back</button>
          </div>
        </template>
        <button v-else class="cc-btn cc-btn-primary" :disabled="saving || !!canRetire"
                v-tooltip.bottom="canRetire ? 'Remove the old track edits first' : ofTracks ? 'Writes and measures the tracks; edits can\'t be undone after' : 'Keeps tracks and clusters; edits can\'t be undone after'"
                @click="$emit('update', settings())">Update measures</button>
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
.vw-edit-line { margin: 0; }
</style>
