<!--
  The set's images on a canvas (docs/todo/WORKBENCH_PLAN.md → Units): the image table every module
  page shows, for the canvas's set, with its attributes. Read-only — metadata is edited on the
  Metadata page. Its row selection is remembered under its own scope and drives nothing else yet
  (whether other units follow it is an open question in the plan).
-->
<script setup lang="ts">
import ImageTable from '../ImageTable.vue'

defineProps<{ setUid: string | null }>()
</script>

<template>
  <div class="siv">
    <ImageTable v-if="setUid" :set-uid="setUid" selection-scope="workbench" :show-attrs="true" />
    <div v-else class="cc-empty-inline cc-muted cc-fs-sm">No set</div>
  </div>
</template>

<style scoped>
.siv { height: 100%; min-height: 0; overflow: auto; }
</style>
