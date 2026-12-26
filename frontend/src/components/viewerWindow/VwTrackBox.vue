<!--
  The Edit panel's box for the selected track: its frames, Take out cell, Remove track, and the offers after a Link
  or a wrong outline. Layout: docs/todo/track-direct/mock.html. State is `composables/useVwTrackEdit.ts`.
-->
<script setup lang="ts">
import { framesText, trackNameColour } from '../../utils/viewer/trackEdit'

defineProps<{
  /** 0 for none */
  track: number; colour: string; cells: { t: number }[]
  /** it has a cell in this frame */
  here: boolean
  /** the end a Link cut off, and the track to give it to */
  offer: { trackId: number; other: number } | null
}>()
defineEmits<{ giveBack: []; takeOut: []; remove: []; split: [] }>()
</script>

<template>
  <div class="cc-card cc-card-2 vw-edit-box">
    <template v-if="track">
      <b :style="{ color: trackNameColour(colour) }">Track {{ track }}</b>
      <span class="cc-muted cc-fs-xs">{{ framesText(cells) }}</span>
      <button v-if="offer" class="cc-btn cc-btn-ghost" v-tooltip.bottom="'The two tracks then trade cells from the link on'"
              @click="$emit('giveBack')">Give track {{ offer.trackId }} to track {{ offer.other }}</button>
      <div class="cc-row cc-row-tight vw-track-row">
        <button class="cc-btn cc-btn-ghost" :disabled="!here" v-tooltip.bottom="'The cell stays, without a track'"
                @click="$emit('takeOut')">Take out cell</button>
        <button class="cc-btn cc-btn-ghost" v-tooltip.bottom="'Its cells stay, without a track'"
                @click="$emit('remove')">Remove track</button>
        <button v-if="here" class="cc-btn cc-btn-ghost" v-tooltip.bottom="'Two cells in one outline: cut it with the Cells tools'"
                @click="$emit('split')">Split outline</button>
      </div>
    </template>
    <b v-else>No track selected</b>
  </div>
</template>

<style scoped>
.vw-edit-box { display: flex; flex-direction: column; gap: 0.35rem; padding: 0.5rem; }
.vw-edit-box > .cc-btn { align-self: flex-start; }
.vw-track-row { flex-wrap: wrap; }
</style>
