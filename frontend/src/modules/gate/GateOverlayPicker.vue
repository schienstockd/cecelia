<!--
  The gating plot's Overlay "+": pick a population of THIS image, another image of the set, and any of
  that image's segmentations, to draw on the plot as a layer (docs/POPULATION.md → *Overlays on a gating
  plot*). The populations come from the summary canvas's read (`plots/populations.ts`) and its picker
  rows (`plots/series.ts` `pickerRows`) — not a new picker. Picking a population adds the layer and closes.
  A layer from another image is marked so: its cells are not the plot's cells (a crop has a subset).
  "All images where <attribute> = <value>" pools a population over every image of that group
  (plots/gateOverlays.ts `poolImages`), equal cells per image unless switched off.
-->
<script setup lang="ts">
import { ref, computed, watch } from 'vue'
import TeleportPopover from '../../components/TeleportPopover.vue'
import SearchSelect from '../../components/SearchSelect.vue'
import CcToggle from '../../components/CcToggle.vue'
import { fetchSegmentationPops } from '../../plots/populations'
import { pickerRows } from '../../plots/series'
import { popPickGroups } from '../../utils/searchSelect'
import { rootLabel } from '../../utils/popName'
import type { SegmentationPops } from '../../plots/types'
import { poolImages, type OverlayBase } from '../../plots/gateOverlays'
import { useProjectStore } from '../../stores/project'

const props = defineProps<{
  modelValue: boolean
  anchor: HTMLElement | null
  projectUid: string
  base: OverlayBase
  images: { uid: string; name: string; attr?: Record<string, string> }[]   // the set's images, this one among them
  setUid: string
  tracks: boolean                               // a track gating page: track populations
}>()
const emit = defineEmits<{
  'update:modelValue': [boolean]
  add: [layer: { imageUid: string; valueName: string; popType: string; pop: string
                 attr?: { name: string; value: string }; equal?: boolean }]
}>()
const proj = useProjectStore()

const open = computed({ get: () => props.modelValue, set: v => emit('update:modelValue', v) })
const from = ref(props.base.imageUid)
const vn = ref(props.base.valueName)
const groups = ref<SegmentationPops[]>([])
// this image first, then the set's others
const imageOptions = computed(() => [
  { uid: props.base.imageUid, name: 'this image' },
  ...props.images.filter(i => i.uid !== props.base.imageUid),
])
// … and, after the images, every attribute value of the set: a pooled layer (`ATTR` + JSON [name, value])
const ATTR = 'attr:'
const attrOptions = computed(() => proj.imageAttrsFor(props.images.map(i => i.uid))
  .flatMap(a => a.values.map(v => ({ value: ATTR + JSON.stringify([a.name, v]), label: `${a.name} = ${v}` }))))
const imageGroups = computed(() => [{ title: 'Image', options: imageOptions.value.map(i => ({ value: i.uid, label: i.name })) },
  ...(attrOptions.value.length ? [{ title: 'All images where', options: attrOptions.value }] : [])])
const attr = computed(() => {
  if (!from.value.startsWith(ATTR)) return null
  const [name, value] = JSON.parse(from.value.slice(ATTR.length)) as [string, string]
  return { name, value }
})
const pooled = computed(() => attr.value ? poolImages(props.images, attr.value) : [from.value])
const otherImage = computed(() => !attr.value && from.value !== props.base.imageUid)
const equal = ref(true)

async function load() {
  const key = from.value, uids = pooled.value
  const g = await fetchSegmentationPops({ projectUid: props.projectUid, imageUids: uids, popType: props.base.popType,
                                         granularity: props.tracks ? 'track' : 'cell',
                                         ...(attr.value ? { setUid: props.setUid } : {}) })
  if (key !== from.value) return                    // the pick moved on while this was in flight
  groups.value = g
  // the base's segmentation where this image has it, else its first
  if (!g.some(x => x.valueName === vn.value)) vn.value = g.find(x => x.valueName === props.base.valueName)?.valueName ?? g[0]?.valueName ?? ''
}
watch(open, o => { if (o) { from.value = props.base.imageUid; vn.value = props.base.valueName; equal.value = true; load() } })
watch(from, () => { if (open.value) load() })

// `<popType>|<path>`: a population, under the pop type the listing reports for it
const popGroups = computed(() => {
  const g = groups.value.find(x => x.valueName === vn.value)
  const rows = g ? pickerRows(g.populations, props.tracks).filter(r => !r.inert) : []
  return popPickGroups(rows, { root: { value: `${props.base.popType}|root`, label: rootLabel(props.tracks) },
                               value: r => `${r.popType}|${r.path}` })
})
function pick(v: string) {
  const i = v.indexOf('|')
  const at = { valueName: vn.value, popType: v.slice(0, i), pop: v.slice(i + 1) }
  emit('add', attr.value ? { ...at, imageUid: '', attr: attr.value, equal: equal.value } : { ...at, imageUid: from.value })
  open.value = false
}
</script>

<template>
  <TeleportPopover v-model="open" :anchor="anchor" placement="bottom-start">
    <div class="op-body">
      <div class="op-row cc-muted"><span class="op-lbl">From</span>
        <SearchSelect v-model="from" :groups="imageGroups" aria-label="Image to take the population from" /></div>
      <span v-if="otherImage" class="op-note cc-muted-warn" v-tooltip.bottom="'Not this plot’s cells'">different image</span>
      <div v-if="attr" class="op-note">
        <span class="cc-muted">{{ pooled.length }} image{{ pooled.length === 1 ? '' : 's' }}</span>
        <CcToggle v-model="equal" label="equal cells per image"
                  v-tooltip.bottom="'Each image capped at the smallest one’s count'" /></div>
      <label class="op-row cc-muted"><span class="op-lbl">Segmentation</span>
        <select v-model="vn" aria-label="Segmentation" v-tooltip.bottom="'Segmentation to take it from'">
          <option v-for="g in groups" :key="g.valueName" :value="g.valueName">{{ g.valueName }}</option>
        </select></label>
      <div class="op-row cc-muted"><span class="op-lbl">Population</span>
        <SearchSelect model-value="" placeholder="Select…" :groups="popGroups" :disabled="!vn"
                      aria-label="Population to overlay" @update:model-value="pick" /></div>
    </div>
  </TeleportPopover>
</template>

<style scoped>
.op-body { display: flex; flex-direction: column; gap: 6px; min-width: 16rem; font-size: var(--cc-fs-sm); }
.op-row { display: flex; align-items: center; gap: 6px; }
.op-lbl { width: 6rem; flex-shrink: 0; }
.op-row select, .op-row :deep(.cc-select) { flex: 1; min-width: 0; }
.op-note { margin-left: 6rem; padding-left: 6px; display: flex; align-items: center; gap: 8px; }
</style>
