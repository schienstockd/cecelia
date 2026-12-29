<!--
  The Edit panel's box for the track flags: how many are left, the one on screen, Previous / Next, and Fine or, right after it, Flag again.
  Layout: docs/todo/track-direct/mock.html. State is `composables/useVwTrackFlags.ts`.
-->
<script setup lang="ts">
import TrackFlagAnswer from '../plots/TrackFlagAnswer.vue'

defineProps<{
  state: 'checking' | 'failed' | 'known'
  left: number; text: string; tip: string
  canStep: boolean; canFine: boolean; answering: boolean
  /** the flag was called fine just now */
  canTakeBack: boolean
}>()
defineEmits<{ go: [by: 1 | -1]; answer: []; again: [] }>()
</script>

<template>
  <div class="cc-card cc-card-2 cc-card-stack">
    <div class="cc-row cc-row-tight" role="status">
      <b v-if="state === 'known'">{{ left ? `${left} to check` : 'Nothing left to check' }}</b>
      <span v-else-if="state === 'checking'" class="cc-muted">Checking the tracks…</span>
      <span v-else class="cc-muted-warn cc-fs-xs">Couldn't look for flags</span>
    </div>
    <span v-if="text" class="cc-muted cc-fs-xs" v-tooltip.bottom="tip">{{ text }}</span>
    <button v-if="state === 'failed'" class="cc-btn cc-btn-ghost" @click="$emit('again')">Try again</button>
    <div v-else class="cc-row cc-row-tight">
      <button class="cc-btn cc-btn-ghost" :disabled="!canStep" @click="$emit('go', -1)">‹ Previous <kbd class="cc-fs-2xs">,</kbd></button>
      <button class="cc-btn cc-btn-ghost" :disabled="!canStep" @click="$emit('go', 1)">Next <kbd class="cc-fs-2xs">.</kbd> ›</button>
      <TrackFlagAnswer v-if="canFine || canTakeBack" :fine="canTakeBack" :disabled="answering" @answer="$emit('answer')" />
    </div>
  </div>
</template>

<style scoped>
kbd { color: inherit; opacity: 0.65; }
</style>
