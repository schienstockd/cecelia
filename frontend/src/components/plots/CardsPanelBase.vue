<!--
  Cards panel base — the CanvasPanel-wrapping spine for `cellCards` (mounted bare from
  `CLUSTER_PANELS` by LayoutCanvas, so the wrap has to come from inside the family view). The
  fetch / grid / statScales / PDF export live in `CardsPanelInner.vue`; this file adds the
  CanvasPanel chrome (title, activate/remove/duplicate) and forwards the inner's `exportImage`.

  Motif and HMM card wrappers do NOT go through this file — they mount `CardsPanelInner` directly,
  since `InteractivePanel` already draws its own CanvasPanel.

  Design source: docs/todo/BEHAVIOUR_CARDS_PLAN.md — Decisions 1, 2, 5, 8.
-->
<script setup lang="ts">
import { computed, useTemplateRef } from 'vue'
import CanvasPanel from '../canvas/CanvasPanel.vue'
import CardsPanelInner from './CardsPanelInner.vue'
import type { ArrangeCmd } from '../../composables/useFloatingPanel'
import type { Card, CardFamily, ShownPop } from './cardsPanel'
import type { Frame } from '../../plots/frame'
import { usePanelExport } from '../../stores/canvasPanelExports'
import PlotNotice from '../canvas/PlotNotice.vue'
import { shownPopsStale } from '../../utils/clusterMeasure'
import { stalePopsCaption, stalePopsNote } from '../../utils/statUnitState'
import { imageUrlWithCaption } from '../../plots/export'

const props = defineProps<{
  index: number; active: boolean; arrange?: ArrangeCmd | null; persistKey?: string
  projectUid: string; setUid: string | null; imageUids: string[]
  popType: 'clust' | 'trackclust' | 'region'; suffix: string
  shownPops?: ShownPop[]
  state: { maxPx?: number; padPx?: number; seeds?: Record<string, number> }
  docked?: boolean
  family: CardFamily
  // BIDIR PR #4b — forwarded to CardsPanelInner so its StripCells render point-out marks.
  pointOutFamily?: string
  reloadToken?: number
}>()
const emit = defineEmits<{ activate: [number]; remove: []; duplicate: []; cardSelect: [Card] }>()

// the carded populations picked before their clustering was re-run
const stalePops = computed(() => shownPopsStale(props.shownPops))
const staleNote = computed(() => stalePopsNote(stalePops.value))

const innerRef = useTemplateRef<InstanceType<typeof CardsPanelInner>>('innerRef')
async function exportImage(): Promise<string | null> {
  return imageUrlWithCaption(await innerRef.value?.exportImage() ?? null, stalePopsCaption(stalePops.value),
                             innerRef.value?.exportWidth() ?? 0)
}
// Forward the inner's Frame for (soon) point-out. Empty subFrames when the inner isn't mounted
// yet so a caller can distinguish "not ready" (empty) from "no cards" (also empty — same shape).
const proxyFrame: Frame = {
  toNorm: () => null, fromNorm: () => null,
  subFrames() { return innerRef.value?.getFrame?.().subFrames?.() ?? [] },
}
defineExpose({ exportImage, stalePops: () => stalePops.value, getFrame: (): Frame => proxyFrame })
// Register for the plot canvas's figure export and Share, as every other panel kind does. Here, not in
// CardsPanelInner: motif / HMM cards mount the inner inside InteractivePanel, which registers that key.
if (props.persistKey) usePanelExport(() => props.persistKey ?? '', exportImage, { name: () => props.family.title })
</script>

<template>
  <CanvasPanel :index="index" :active="active" :arrange="arrange" :persist-key="persistKey"
               :title="family.title" :docked="docked"
               @activate="emit('activate', $event)" @remove="emit('remove')">
    <CardsPanelInner ref="innerRef" :family="family"
                     :project-uid="projectUid" :image-uids="imageUids" :set-uid="setUid"
                     :suffix="suffix" :shown-pops="shownPops" :state="state"
                     :point-out-family="pointOutFamily" :plot-id="persistKey"
                     :reload-token="reloadToken"
                     @card-select="emit('cardSelect', $event)">
      <template #detail="{ cards, statScales }">
        <slot name="detail" :cards="cards" :stat-scales="statScales" />
      </template>
    </CardsPanelInner>
    <template #footer>
      <button class="ccv-iconbtn cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" type="button"
              @click="emit('duplicate')" v-tooltip.top="'Duplicate this plot'">
        <i class="pi pi-copy" />
      </button>
      <PlotNotice v-if="staleNote" icon-only :text="staleNote.text" :tip="staleNote.tip" />
    </template>
  </CanvasPanel>
</template>
