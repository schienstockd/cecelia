<!--
  The canvas's "dots" field: what each point on its plots is — each cell/track, each image, or the
  level the set's experiment design names (its unit, e.g. location; its replicate, e.g. mouse). The
  test runs on the points drawn, so this is also what n counts. Sits in the compare row of both canvas
  hosts (SummaryCanvas, LayoutCanvas) beside "pool to groups"; a plot can override it in its options,
  and its footer line says so. Levels: `dotLevels` (utils/experimentDesign.ts).
-->
<script setup lang="ts">
import { computed } from 'vue'
import type { DotLevel } from '../../utils/experimentDesign'
import type { StatUnit } from '../../utils/statUnitState'

// labelClass: a GLOBAL label class the host's "compare" uses (cc-eyebrow), so "dots" reads like it;
// none = the small dim label SummaryCanvas's scoped .sc-lbl draws (a scoped class can't reach in here)
const props = defineProps<{ levels: DotLevel[]; designN?: string; labelClass?: string }>()
const model = defineModel<StatUnit>({ required: true })
const tip = computed(() => props.designN
  ? `Each point; the test runs on these (design n: ${props.designN})`
  : 'Each point; the test runs on these')
</script>

<template>
  <label class="dots-sel">
    <span :class="labelClass ?? 'dots-lbl'">dots</span>
    <select v-model="model" v-tooltip.bottom="tip">
      <option v-for="l in levels" :key="l.value" :value="l.value">{{ l.label }}</option>
    </select>
  </label>
</template>

<style scoped>
.dots-sel { display: flex; align-items: center; gap: 6px;
             margin-left: 4px; padding-left: 10px; border-left: 1px solid var(--cc-border); }   /* its own field inside the compare box */
.dots-lbl { font-size: var(--cc-fs-xs); opacity: 0.8; }
</style>
