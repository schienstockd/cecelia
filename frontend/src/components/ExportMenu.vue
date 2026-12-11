<!--
  THE export control on a plot, a plot canvas and the Analysis board: a compact download icon that
  opens the formats as a menu (TeleportPopover + `.cc-actions-*`), and turns into a spinning wheel
  while the export runs. `run(value)` may return a promise — the wheel stays until it settles, and the
  control is disabled meanwhile, so a second click can't start a second export. Before `run` is
  called the wheel gets a frame to paint, so even work that blocks briefly shows it.
-->
<script setup lang="ts">
import { computed, ref } from 'vue'
import TeleportPopover from './TeleportPopover.vue'
import { nextFrame } from '../utils/yieldToPage'

// two roots (button + popover): a host's `data-guide` / class go on the button
defineOptions({ inheritAttrs: false })

export interface ExportOption { value: string; label: string }
const props = withDefaults(defineProps<{
  options: ExportOption[]
  run: (value: string) => unknown
  /** busy from outside (an export the host started some other way) */
  busy?: boolean
  disabled?: boolean
  tooltip?: string
  tooltipPlacement?: 'top' | 'bottom' | 'left'
}>(), { busy: false, disabled: false, tooltip: 'Export', tooltipPlacement: 'top' })

const open = ref(false)
const btn = ref<HTMLElement | null>(null)
const running = ref(false)
const working = computed(() => running.value || props.busy)

async function pick(value: string) {
  open.value = false
  if (working.value) return
  running.value = true
  try {
    await nextFrame(); await nextFrame()   // let the wheel paint before any synchronous work
    await props.run(value)
  } finally { running.value = false }
}
const tip = computed(() => (working.value ? 'Exporting…' : props.tooltip))
</script>

<template>
  <button ref="btn" type="button" v-bind="$attrs" class="cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense cc-export-menu"
          :disabled="disabled || working" :aria-busy="working" :aria-label="tip" aria-haspopup="menu"
          v-tooltip="{ value: tip, side: tooltipPlacement }" @click="open = !open">
    <i :class="['pi', working ? 'pi-spin pi-spinner' : 'pi-download']" />
  </button>
  <TeleportPopover v-model="open" :anchor="btn" placement="bottom-end" flush>
    <div class="cc-actions-menu" role="menu">
      <button v-for="o in options" :key="o.value" type="button" role="menuitem" class="cc-actions-item"
              @click.stop="pick(o.value)">{{ o.label }}</button>
    </div>
  </TeleportPopover>
</template>
