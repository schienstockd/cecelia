<!--
  The Edit panel's box for the selected track: its frames, Take out cell, Remove track, and the offers after a Link
  or a wrong outline. A cell in no track: start one from it, or add it to the track selected before. Layout: docs/todo/track-direct/mock.html. State is `composables/useVwTrackEdit.ts`.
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
  /** the cell in no track, and the track it can go to (0 for none). `taken`: that one has a cell in this frame */
  loose: { label: number; track: number; taken: boolean; warns: string } | null
}>()
defineEmits<{ giveBack: []; takeOut: []; remove: []; split: []; start: []; add: [] }>()
</script>

<template>
  <div class="cc-card cc-card-2 cc-card-stack">
    <template v-if="track">
      <b :style="{ color: trackNameColour(colour) }">Track {{ track }}</b>
      <span class="cc-muted cc-fs-xs">{{ framesText(cells) }}</span>
      <button v-if="offer" class="cc-btn cc-btn-ghost" v-tooltip.bottom="'The two tracks then trade cells from the link on'"
              @click="$emit('giveBack')">Give track {{ offer.trackId }} to track {{ offer.other }}</button>
      <div class="cc-row cc-row-tight">
        <button class="cc-btn cc-btn-ghost" :disabled="!here" v-tooltip.bottom="'The cell stays, without a track'"
                @click="$emit('takeOut')">Take out cell</button>
        <button class="cc-btn cc-btn-ghost" v-tooltip.bottom="'Its cells stay, without a track'"
                @click="$emit('remove')">Remove track</button>
        <button v-if="here" class="cc-btn cc-btn-ghost" v-tooltip.bottom="'Two cells in one outline: cut it with the Cells tools'"
                @click="$emit('split')">Split outline</button>
      </div>
    </template>
    <b v-else-if="!loose">No track selected</b>
    <template v-if="loose">
      <b>Cell {{ loose.label }} is in no track</b>
      <span v-if="loose.taken" class="cc-muted cc-fs-xs">Track {{ loose.track }} already has a cell in this frame. Take that one out first.</span>
      <span v-else-if="loose.warns" class="cc-muted cc-fs-xs">{{ loose.warns }}</span>
      <div class="cc-row cc-row-tight">
        <button v-if="loose.track && !loose.taken" class="cc-btn cc-btn-ghost" v-tooltip.bottom="'The track keeps its other cells and its mother'"
                @click="$emit('add')">Add to track {{ loose.track }}</button>
        <button class="cc-btn cc-btn-ghost" v-tooltip.bottom="'A new track with this cell, to link on from'"
                @click="$emit('start')">Start a track</button>
      </div>
    </template>
  </div>
</template>
