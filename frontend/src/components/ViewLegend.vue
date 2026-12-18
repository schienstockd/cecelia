<script setup lang="ts">
// Presentational legend for a viewer view — renders LegendSection[] (see utils/viewLegend.ts) as
// grouped colour swatches. Style-light: text inherits `color`, size scales with the parent font-size,
// so each host (the image-strip overlay) styles it via its own container.
// Section headings show only when there's more than one section (a lone group needs no title).
// An item with no colour (tracks coloured by track id / speed) shows its label without a swatch.
// A section with a `ramp` (a continuous colour-by) draws the shared colour bar instead of swatches.
import type { LegendSection } from '../utils/viewLegend'
import ColourBarLegend from './plots/ColourBarLegend.vue'

// `vertical` stacks the items in each section in a column (one per line) instead of a wrapping row —
// used by the image-strip overlay where the channel names read bottom-left, one under the other.
withDefaults(defineProps<{ sections: LegendSection[]; swatch?: number; vertical?: boolean }>(),
  { swatch: 10, vertical: false })
</script>

<template>
  <div class="view-legend">
    <div v-for="sec in sections" :key="sec.title" class="vl-section">
      <div v-if="sections.length > 1" class="vl-title">{{ sec.title }}</div>
      <ColourBarLegend v-if="sec.ramp" class="vl-ramp" :extent="sec.ramp.extent" :ticks="sec.ramp.ticks"
                       :label="sections.length > 1 ? undefined : sec.title" :width="110" />
      <div v-else class="vl-items cc-row" :class="{ vertical }">
        <span v-for="it in sec.items" :key="it.label" class="vl-item">
          <span v-if="it.colour" class="vl-swatch" :style="{ background: it.colour, width: swatch + 'px', height: swatch + 'px' }" />
          {{ it.label }}
        </span>
      </div>
    </div>
  </div>
</template>

<style scoped>
.view-legend { display: flex; flex-direction: column; gap: 3px; }
.vl-section { display: flex; flex-direction: column; gap: 1px; }
.vl-title { font-size: 0.82em; font-weight: 700; opacity: 0.65; text-transform: uppercase; letter-spacing: 0.04em; }

/* the bar's frame + labels in the legend's own text colour (it sits on the image, not the panel) */
.vl-section .vl-ramp { color: inherit; }

/* vertical: one item per line (channel names stacked), left-aligned */
.vl-items.vertical { flex-direction: column; flex-wrap: nowrap; align-items: flex-start; gap: 1px; }
.vl-item { display: inline-flex; align-items: center; gap: 4px; font-size: 0.9em; white-space: nowrap; }
.vl-swatch { border-radius: var(--cc-radius-xs); flex-shrink: 0; border: 1px solid var(--cc-swatch-edge); }
</style>
