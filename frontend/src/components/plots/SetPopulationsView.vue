<!--
  One image's population tree on a canvas (docs/todo/WORKBENCH_PLAN.md → Units): the Gate / Track pages'
  population manager, read-only — the tree, gates and counts, no add / delete / rename / recolour. The
  image and the family (gated cells or tracks) are the panel's state. It owns a gating store of its own
  (`provideGatingStore`), as each gating canvas does, so it never moves the Gate page's document.
-->
<script setup lang="ts">
import { computed, watch } from 'vue'
import { useProjectStore } from '../../stores/project'
import { provideGatingStore } from '../../stores/gating'
import { popTypeInfo, GATING_POP_TYPES } from '../../plots/popTypeRegistry'
import PopulationManager from '../canvas/PopulationManager.vue'

const props = defineProps<{ projectUid: string; setUid: string | null; state: { imageUid?: string; popType?: string } }>()

// the families a hand-drawn tree lives in: gated cells and gated tracks
const POP_TYPES = GATING_POP_TYPES
const project = useProjectStore()
const set = computed(() => project.sets.find(s => s.uid === props.setUid))
const images = computed(() => set.value?.images ?? [])
// a new unit shows the set's first image; a saved image no longer in the set is GONE — said so, never
// replaced by another image's tree, even when it was the set's last (WORKBENCH_PLAN Decision 9)
const goneImage = computed(() => !!props.state.imageUid && !!set.value &&
  !images.value.some(i => i.uid === props.state.imageUid))
const imageUid = computed(() => goneImage.value ? '' : props.state.imageUid || (images.value[0]?.uid ?? ''))
const popType = computed(() => POP_TYPES.includes(props.state.popType ?? '') ? props.state.popType! : POP_TYPES[0] ?? '')

const g = provideGatingStore(popType.value)
watch([imageUid, popType], ([uid, pt]) => { if (uid) void g.selectImage(uid, undefined, pt) }, { immediate: true })
</script>

<template>
  <div class="spv">
    <div class="spv-ctrl cc-panel-controls cc-row cc-row-tight">
      <select class="select-input" :value="imageUid" v-tooltip.top="'Which image'"
              @change="state.imageUid = ($event.target as HTMLSelectElement).value">
        <option v-if="goneImage" value="" disabled>{{ state.imageUid }} (gone)</option>
        <option v-for="i in images" :key="i.uid" :value="i.uid">{{ i.name }}</option>
      </select>
      <select class="select-input" :value="popType" v-tooltip.top="'Which populations'"
              @change="state.popType = ($event.target as HTMLSelectElement).value">
        <option v-for="pt in POP_TYPES" :key="pt" :value="pt">{{ popTypeInfo(pt)?.label ?? pt }}</option>
      </select>
    </div>
    <div v-if="goneImage" class="spv-empty cc-muted cc-fs-sm">Image {{ state.imageUid }} is gone from this set</div>
    <div v-else-if="!images.length" class="spv-empty cc-muted cc-fs-sm">No images in this set</div>
    <PopulationManager v-else class="spv-pm" :docked="true" :readonly="true" :pop-type="popType"
                       selected="" :highlighted="[]" scope="global" :line-width="1" :gate-labels="false"
                       :axis-from-zero="false" />
  </div>
</template>

<style scoped>
.spv { display: flex; flex-direction: column; height: 100%; min-height: 0; }
.spv-ctrl { padding: 4px 6px; }
.spv-pm { flex: 1; min-height: 0; }
.spv-empty { padding: 1rem; text-align: center; }
</style>
