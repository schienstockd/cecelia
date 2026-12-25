<script setup lang="ts">
/**
 * The bar over the viewer while the task preview compares models: how to show them, and one header per
 * model (cells, size, and what differs from the model in the form). In the side-by-side layout a header
 * sits over its own pane.
 */
import ChipSelect from '../ChipSelect.vue'
import CcToggle from '../CcToggle.vue'
import InlineNote from '../InlineNote.vue'
import { cellsLabel, sizeLabel, type ModelCompare } from '../../utils/modelCompare'

defineProps<{ compare: ModelCompare; side: boolean; colours: string[] }>()
const layout = defineModel<'side' | 'overlay'>('layout', { required: true })
const diff = defineModel<boolean>('diff', { required: true })
defineEmits<{ use: [string]; close: [] }>()

const LAYOUTS = [{ value: 'side', label: 'Side by side' }, { value: 'overlay', label: 'Overlay' }]
</script>

<template>
  <div class="vwcb" role="group" aria-label="Compare models">
    <div class="cc-row cc-row-tight vwcb-tools">
      <ChipSelect :options="LAYOUTS" :model-value="layout" variant="segmented" aria-label="Layout"
                  v-tooltip.bottom="'A pane per model, or every outline on one image'"
                  @update:model-value="v => { layout = v as 'side' | 'overlay' }" />
      <CcToggle v-model="diff" label="Highlight differences"
                v-tooltip.bottom="'Extra cells in colour, missing cells dashed'" />
      <span class="vwcb-grow" />
      <span class="cc-muted cc-fs-2xs">Nothing is saved</span>
      <button class="cc-btn cc-btn-ghost cc-btn-dense" @click="$emit('close')">Close compare</button>
    </div>
    <div class="vwcb-heads" :class="{ 'vwcb-side': side }">
      <div v-for="(p, i) in compare.panes" :key="i" class="vwcb-head">
        <div class="cc-row cc-row-tight vwcb-title">
          <span v-if="i && !side && diff" class="cc-dot" :style="{ background: colours[i - 1] }" />
          <b class="vwcb-name" :title="p.model">{{ p.label ?? p.model }}</b>
          <span v-if="i === 0" class="cc-muted cc-fs-2xs vwcb-end">in the form</span>
          <button v-else-if="p.state === 'done'" class="cc-btn cc-btn-ghost cc-btn-dense vwcb-end"
                  v-tooltip.bottom="'Put this model in the form'" @click="$emit('use', p.model)">Use this model</button>
        </div>
        <div class="cc-fs-xs vwcb-facts">
          <span v-if="p.state === 'running'" class="cc-muted">Running…</span>
          <InlineNote v-else-if="p.state === 'failed'" severity="warn" :short="p.error ?? 'Preview failed'"
                      :detail="p.errorDetail || undefined" />
          <template v-else>
            <span>{{ cellsLabel(p.cells) }}</span>
            <span v-if="sizeLabel(p)" class="cc-muted">{{ sizeLabel(p) }}</span>
            <span v-if="i" class="cc-muted"
                  v-tooltip.bottom="'Against the model in the form; the same cell overlaps by more than half'">
              {{ p.extra }} extra, {{ p.missing }} missing</span>
          </template>
        </div>
      </div>
    </div>
  </div>
</template>

<style scoped>
.vwcb { background: var(--cc-surface-1); border-bottom: 1px solid var(--cc-border); flex: none; }
.vwcb-tools { padding: 0.3rem 0.6rem; }
.vwcb-grow { flex: 1; }
.vwcb-heads { display: flex; flex-wrap: wrap; border-top: 1px solid var(--cc-border); }
.vwcb-head { padding: 0.3rem 0.6rem; min-width: 0; }
.vwcb-side { flex-wrap: nowrap; }
.vwcb-side .vwcb-head { flex: 1 1 0; }
/* the panes' own divider (VwCompareMirrors), so a header and its pane share both edges */
.vwcb-head + .vwcb-head { border-left: 2px solid var(--cc-border); }
.vwcb-title { min-height: 1.6rem; }   /* the button's height, so the names line up without one */
.vwcb-name { min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.vwcb-end { margin-left: auto; flex: none; white-space: nowrap; }
.vwcb-facts { display: flex; flex-wrap: wrap; column-gap: 0.6rem; min-height: 1.3rem; align-items: center; }
</style>
