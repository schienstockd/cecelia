<script setup lang="ts">
import ModuleLayout from '../components/ModuleLayout.vue'
import TaskRunner from '../tasks/TaskRunner.vue'
import SummaryCanvas from '../components/canvas/SummaryCanvas.vue'
import { useTaskDefs } from '../composables/useTaskDefs'
import { useProjectStore } from '../stores/project'
import { useProjectMetaStore } from '../stores/projectMeta'
import { editImage } from '../utils/correctionSelections'
import { openViewerWindow } from '../utils/viewerWindow'

const { defs: segmentDefs, reload: reloadDefs } = useTaskDefs('segment')
const project = useProjectStore()
const projectMeta = useProjectMetaStore()

// The viewer's Edit mode, reachable from the page whose results it fixes
const toEdit = (selectedUids: string[]) => editImage(selectedUids, project.openImageUid)
function openCorrection(selectedUids: string[]) {
  const imageUid = toEdit(selectedUids)
  if (imageUid) openViewerWindow({ projectUid: projectMeta.current?.uid ?? '', imageUid, edit: 'cells' })
}
</script>

<template>
  <ModuleLayout module="segment" :show-attrs="true" :show-filter="true">
    <template #actions="{ selectedUids }">
      <button class="cc-btn cc-btn-ghost cc-btn-dense" data-guide="segment.correct"
              :disabled="!toEdit(selectedUids)"
              v-tooltip.bottom="toEdit(selectedUids) ? 'Fix cell outlines by hand in the viewer' : 'Select one image first'"
              @click="openCorrection(selectedUids)">
        <i class="pi pi-wrench" /> Correct labels
      </button>
    </template>
    <template #right="{ selectedUids, selectedNames }">
      <TaskRunner
        :defs="segmentDefs"
        :on-reload-defs="reloadDefs"
        module="segment"
        :selected-uids="selectedUids"
        :selected-names="selectedNames"
      />
    </template>

    <!-- Segmentation integrity (QC) plots: the canonical summary canvas, filtered to `segment` plot
         specs (segmentation_qc.json — cell count / morphology over the `labels` popType). One
         selectable population per segmentation value_name, so B/T plot side by side. -->
    <template #plots="{ selectedUids }">
      <SummaryCanvas :image-uids="selectedUids" module="segment" />
    </template>
  </ModuleLayout>
</template>
