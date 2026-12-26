<!--
  How to measure tracks, asked by Edit's *Update measures* when no run on record says how these were measured last
  time. The two settings of the Track measures task (`track_measures.json`).
-->
<script setup lang="ts">
import { ref, watch } from 'vue'
import type { TrackMeasureSettings } from '../../utils/viewer/labelEdit'

const emit = defineEmits<{ change: [TrackMeasureSettings] }>()
const s = ref<TrackMeasureSettings>({ dims: 'auto', windowMinutes: 0 })
watch(s, v => emit('change', { ...v, windowMinutes: Math.min(Math.max(Number(v.windowMinutes) || 0, 0), 600) }),
      { deep: true, immediate: true })
</script>

<template>
  <div class="vw-measure">
    <span class="cc-muted-warn cc-fs-xs">No record of how these tracks were measured. Pick the same settings.</span>
    <label class="cc-row cc-row-tight cc-fs-xs">Motion dimensions
      <select v-model="s.dims" class="cc-input-xs vw-measure-in" v-tooltip.bottom="'Auto judges the image by its Z steps'">
        <option value="auto">Auto</option>
        <option value="2D">2D</option>
        <option value="3D">3D</option>
      </select></label>
    <label class="cc-row cc-row-tight cc-fs-xs">Window (min)
      <input v-model="s.windowMinutes" type="number" min="0" max="600" step="0.5" class="cc-input-xs vw-measure-in"
             v-tooltip.bottom="'Speed and straightness over a fixed span (0 = off)'" /></label>
  </div>
</template>

<style scoped>
.vw-measure { display: flex; flex-direction: column; gap: 0.3rem; }
.vw-measure-in { margin-left: auto; min-width: 0; max-width: 60%; }
</style>
