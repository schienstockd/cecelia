<!--
  "Clear selection · N" for the pages whose plots select dots: the button, Esc, and clearing on leaving
  the page. In the toolbar of `SummaryCanvas`, `TabbedCanvas` and the Track page's canvas (`GatingPlots`). NOT in `LayoutCanvas`: that remounts
  per board tab, on every board of an export and in the headless render, and each would clear.

  Leaving drops only what was picked on a plot (`pickedOnPlot`); a mark from Claude or a *Show* stays.
  The viewer's highlight follows by itself (`utils/viewer/selectionMirror.ts`).
-->
<script setup lang="ts">
import { computed, onBeforeUnmount, onDeactivated } from 'vue'
import { useWindowListener } from '../../composables/useKeepAlive'
import { useLinkedSelectionStore } from '../../stores/linkedSelection'
import { selectedCount } from '../../utils/brushSelection'
import { anySurfaceOpen } from '../../utils/topmostSurface'
import { escapeClearsSelection } from '../../utils/typingTarget'

const selection = useLinkedSelectionStore()
const count = computed(() => selectedCount(selection.bag))

useWindowListener('keydown', e => {
  if (!escapeClearsSelection(e, !selection.isEmpty) || anySurfaceOpen()) return
  selection.clear()
  e.preventDefault()   // used: the maximised-layout Esc (usePlotFullscreen) yields to it
})
// a kept-alive page is left by deactivation, not unmount
function onLeave() { if (selection.bag?.pickedOnPlot) selection.clear() }
onDeactivated(onLeave)
onBeforeUnmount(onLeave)
</script>

<template>
  <button v-if="!selection.isEmpty" type="button" class="cc-btn cc-btn-dense cc-btn-on cc-btn-on-tint"
          v-tooltip.bottom="'Show every dot again (Esc)'" @click="selection.clear()">
    Clear selection · {{ count }}
  </button>
</template>
