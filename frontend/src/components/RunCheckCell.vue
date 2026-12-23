<script setup lang="ts">
// The image table's Status cell on Cleanup and Segment: what is left to check on this image, and on click
// the list to tick it in, one line per output (docs/todo/CHECKED_TICK_PLAN.md → *Layout*). The slot is the
// table's own badge for a run that is not simply done (Active, Queued, Failed, …), shown above one line.
// Words and rules: utils/checkedRuns.ts; data and the write: stores/staleOutputs.ts.
import { computed, ref } from 'vue'
import type { CciaImage } from '../stores/project'
import { useStaleOutputsStore } from '../stores/staleOutputs'
import { useTaskDefsStore } from '../stores/taskDefs'
import { useToast } from '../composables/useToast'
import { checkCell, checkItems, pageRuns, type CheckableRun } from '../utils/checkedRuns'
import { formatWhen } from '../utils/formatWhen'
import TeleportPopover from './TeleportPopover.vue'

const props = defineProps<{ image: CciaImage; scope: string; badge?: boolean }>()   // badge = show the slot
const store = useStaleOutputsStore()
const taskDefs = useTaskDefsStore()
const toast = useToast()
const open = ref(false)
const busy = ref(false)
const anchor = ref<HTMLElement | null>(null)

const checks = computed(() => store.checksByImage[props.image.uid])
const cell = computed(() => checkCell(checks.value, props.scope, taskDefs.labelFor))
const lines = computed(() => cell.value.kind === 'lines' ? cell.value.lines.slice(0, props.badge ? 1 : 2) : [])
const items = computed(() => checkItems(pageRuns(checks.value, props.scope), taskDefs.labelFor,
                                        iso => formatWhen(new Date(iso))))

async function toggle(r: CheckableRun) {
  busy.value = true
  try {
    await store.setChecked(props.image.uid, r, r.state !== 'checked')
  } catch (e) {
    toast.add({ severity: 'error', summary: 'Check not saved', life: 4000,
                detail: e instanceof Error ? e.message : String(e) })
  } finally {
    busy.value = false
  }
}
</script>

<template>
  <div class="check-cell">
    <slot v-if="badge || !checks" />
    <span v-else-if="cell.kind === 'ran'" class="cc-label-chip cc-label-chip-green">Done</span>
    <span v-else-if="cell.kind === 'none'" class="cc-muted">—</span>
    <template v-if="lines.length">
      <button ref="anchor" type="button" class="cc-btn cc-btn-bare check-open" :aria-expanded="open"
              v-tooltip.left="'Mark results as checked'" @click.stop="open = !open">
        <span v-for="(l, i) in lines" :key="i" class="check-line" :class="{ second: i > 0 }">
          <i v-if="l.checked" class="pi pi-check check-tick" aria-label="checked" />
          <span v-else class="check-ring" aria-label="not checked" />
          <span class="check-text">{{ l.text }}</span>
          <span v-if="l.more" class="check-more">{{ l.more }}</span>
        </span>
      </button>
      <TeleportPopover v-model="open" :anchor="anchor" flush>
        <div class="cc-actions-menu" @click.stop>
          <button v-for="it in items" :key="`${it.run.ns}/${it.run.name}`" type="button" class="cc-actions-item"
                  role="menuitemcheckbox" :aria-checked="it.run.state === 'checked'"
                  :aria-disabled="busy || !!it.run.active" v-tooltip.left="it.tip"
                  @click="busy || it.run.active || toggle(it.run)">
            <i v-if="it.run.state === 'checked'" class="pi pi-check check-tick" />
            <span v-else class="check-slot"><span class="check-ring" /></span>
            <span>{{ it.label }}</span>
            <span v-if="it.output" class="cc-muted cc-fs-xs">{{ it.output }}</span>
            <span class="check-note cc-muted cc-fs-xs">{{ it.note }}</span>
          </button>
        </div>
      </TeleportPopover>
    </template>
  </div>
</template>

<style scoped>
.check-cell { display: flex; flex-direction: column; align-items: flex-start; gap: var(--cc-space-2xs); min-width: 0; }
.check-open {
  flex-direction: column; align-items: flex-start; gap: var(--cc-space-2xs);
  max-width: 100%; padding: 0; font-family: inherit; font-size: var(--cc-fs-sm); font-weight: 400;
}
.check-line { display: flex; align-items: center; gap: 0.4rem; max-width: 100%; color: var(--cc-text); }
.check-line.second, .check-more { color: var(--cc-text-dim); }
.check-more { flex-shrink: 0; }
.check-text { min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
/* tick and ring share one box, so names line up down the column */
.check-tick { width: 0.8rem; flex-shrink: 0; text-align: center; font-size: var(--cc-fs-md); }   /* below 13px the icon draws one pixel thin and reads grey */
.cc-actions-item { font-family: inherit; }
.cc-actions-item .check-tick { width: 1rem; }
.check-tick, .cc-actions-item .check-tick { color: var(--cc-sev-ok); }
.check-ring {
  box-sizing: border-box; width: 0.65rem; height: 0.65rem; margin: 0 0.075rem; flex-shrink: 0;
  border: 1px solid var(--cc-text-dim); border-radius: var(--cc-radius-pill);
}
.check-slot { display: flex; justify-content: center; width: 1rem; flex-shrink: 0; }
.check-note { margin-left: auto; padding-left: 1rem; white-space: nowrap; }
</style>
