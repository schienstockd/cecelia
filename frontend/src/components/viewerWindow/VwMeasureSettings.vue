<!--
  How to measure, asked by Edit's *Update measures* when no run on record says how this segmentation was
  measured last time. The same four settings as the Measure labels task (`measure_labels.json`).
-->
<script setup lang="ts">
import { ref, watch } from 'vue'
import CcToggle from '../CcToggle.vue'
import type { MeasureSettings } from '../../utils/viewer/labelEdit'

const props = defineProps<{ images: string[]; image: string; stack: boolean; intensity: 'mean' | 'median' }>()
const emit = defineEmits<{ change: [MeasureSettings] }>()

const s = ref<MeasureSettings>({
  intensityValueName: props.image, intensityMeasure: props.intensity, gaussianFilter: 0, extendedMeasures: false })
watch(s, v => emit('change', { ...v, gaussianFilter: Math.min(Math.max(Number(v.gaussianFilter) || 0, 0), 10) }),
      { deep: true, immediate: true })
</script>

<template>
  <div class="vw-measure">
    <span class="cc-muted-warn cc-fs-xs">No record of how these cells were measured. Pick the same settings.</span>
    <label class="cc-row cc-row-tight cc-fs-xs">Image
      <select v-model="s.intensityValueName" class="cc-input-xs vw-measure-in"
              v-tooltip.bottom="'Which image version the intensities are read from'">
        <option v-for="n in images" :key="n" :value="n">{{ n }}</option>
      </select></label>
    <label class="cc-row cc-row-tight cc-fs-xs">Intensity
      <select v-model="s.intensityMeasure" class="cc-input-xs vw-measure-in"
              v-tooltip.bottom="'Each cell\'s mean or median per channel'">
        <option value="mean">Mean</option>
        <option value="median">Median</option>
      </select></label>
    <label class="cc-row cc-row-tight cc-fs-xs">Smoothing σ
      <input v-model="s.gaussianFilter" type="number" min="0" max="10" step="0.5" class="cc-input-xs vw-measure-in"
             v-tooltip.bottom="'Blur before measuring intensities (0 = off)'" /></label>
    <div v-if="stack" class="cc-row cc-row-tight cc-fs-xs">Extended 3D measures
      <CcToggle v-model="s.extendedMeasures" class="vw-measure-in" aria-label="Extended 3D measures"
                v-tooltip.bottom="'Surface area, sphericity and more; slow'" /></div>
  </div>
</template>

<style scoped>
.vw-measure { display: flex; flex-direction: column; gap: 0.3rem; }
.vw-measure-in { margin-left: auto; min-width: 0; max-width: 60%; }
</style>
