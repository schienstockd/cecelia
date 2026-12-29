<!--
  Edit's *Update measures*, in the Edit bar: how many edits wait, the button, and in a popover at it what has to be
  settled first (the measure settings when none are on record, the flags the update would lose).
  Runs through `composables/useVwMeasureUpdate.ts`.
-->
<script setup lang="ts">
import { computed, ref, watch } from 'vue'
import TeleportPopover from '../TeleportPopover.vue'
import VwMeasureSettings from './VwMeasureSettings.vue'
import VwTrackMeasureSettings from './VwTrackMeasureSettings.vue'
import type { LabelEditState, MeasureSettings, TrackMeasureSettings } from '../../utils/viewer/labelEdit'
import { lostText, type FlagsLost } from '../../utils/viewer/trackFlags'
import { UPDATE_TRACKS_FUN, updateFun } from '../../utils/viewer/trackEdit'

type Settings = Partial<MeasureSettings & TrackMeasureSettings>
const props = defineProps<{
  state: LabelEditState | null; updating: boolean; saving: boolean
  /** some waiting track edits can only be taken off, and hold the update until then */
  canRetire: boolean
  /** it would lose this many flags, or that isn't known: ask first. null = nothing to ask */
  question: FlagsLost | null
  /** the image's versions, and the one on screen: what to measure from, when it has to ask */
  images: string[]; image: string; stack: boolean
}>()
const emit = defineEmits<{ update: [Settings?]; updateAnyway: [Settings?]; goBack: [] }>()

/** Asked for only when the server has no record (`measured`, `trackMeasured` null). */
const asked = ref<MeasureSettings>()
const askedTracks = ref<TrackMeasureSettings>()
const ofTracks = computed(() => !!props.state && updateFun(props.state) === UPDATE_TRACKS_FUN)
const askCells = computed(() => !ofTracks.value && props.state?.measured === null)
const askTracks = computed(() => !!props.state?.tracks?.toMeasure && props.state.trackMeasured === null)
const asks = computed(() => askCells.value || askTracks.value)
/** what is sent: only what the server has no record of */
const settings = (): Settings | undefined => asks.value
  ? { ...(askCells.value ? asked.value : {}), ...(askTracks.value ? askedTracks.value : {}) } : undefined

const button = ref<HTMLElement | null>(null)
const asking = ref(false)
const pending = computed(() => props.state?.pending ?? 0)
const off = computed(() => props.saving || props.canRetire)
const shown = computed(() => !!pending.value && !props.updating && (props.question !== null || (asking.value && asks.value)))
watch(() => pending.value && !props.updating, on => { if (!on) asking.value = false })
function press() { if (asks.value) asking.value = !asking.value; else emit('update', settings()) }
function go() { asking.value = false; emit('update', settings()) }
/** Clicked elsewhere: that is Go back, but the check goes on. */
function dismiss() {
  if (props.question === 'checking') return
  asking.value = false
  if (props.question !== null) emit('goBack')
}
const tip = computed(() => props.canRetire ? 'Remove the old track edits first'
  : ofTracks.value ? 'Writes and measures the tracks; edits can\'t be undone after'
  : `Keeps tracks and clusters; edits can't be undone after${props.state?.alsoMasks.length ? '. Nucleus and halo outlines follow' : ''}`)
</script>

<template>
  <span v-if="updating" class="cc-muted cc-fs-xs" role="status">
    <i class="pi pi-spin pi-spinner" /> Updating the measures. You can edit again when it's done.</span>
  <template v-else>
    <span class="cc-muted cc-fs-xs" role="status">{{ saving ? 'Saving…' : pending ? `${pending} edit${pending === 1 ? '' : 's'} not in the measures yet` : '' }}</span>
    <button v-if="pending" ref="button" class="cc-btn cc-btn-primary cc-btn-dense" :disabled="off" v-tooltip.bottom="tip"
            @click="press">Update measures</button>
  </template>
  <TeleportPopover :model-value="shown" :anchor="button" placement="bottom-end" @update:model-value="dismiss">
    <div class="vw-update">
      <!-- not a ConfirmButton: this stays up through checking, a count or a failed scan -->
      <template v-if="question !== null">
        <span class="cc-muted-warn cc-fs-xs" role="status">{{ lostText(question) }}</span>
        <div class="cc-row cc-row-tight">
          <button class="cc-btn cc-btn-primary" :disabled="off" v-tooltip.bottom="'The flags left are gone after it'"
                  @click="$emit('updateAnyway', settings())">Update anyway</button>
          <button class="cc-btn cc-btn-ghost" v-tooltip.bottom="'Keep editing'" @click="$emit('goBack')">Go back</button>
        </div>
      </template>
      <template v-else>
        <VwTrackMeasureSettings v-if="askTracks" @change="v => askedTracks = v" />
        <VwMeasureSettings v-if="askCells" :images="images" :image="image" :stack="stack"
                           :intensity="state?.tableIntensity ?? 'mean'" @change="(v: MeasureSettings) => asked = v" />
        <button class="cc-btn cc-btn-primary" :disabled="off" v-tooltip.bottom="tip" @click="go">Update now</button>
      </template>
    </div>
  </TeleportPopover>
</template>

<style scoped>
.vw-update { display: flex; flex-direction: column; gap: 0.5rem; width: 17rem; }
</style>
