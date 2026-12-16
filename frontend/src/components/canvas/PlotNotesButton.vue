<script setup lang="ts">
// The notes on one canvas plot ("stickies", docs/todo/WORKBENCH_PLAN.md → Step 3): a count on the panel
// header, a popover listing them (Claude's marked), a line to add one, ✓ to resolve. Notes are Blackboard
// entries; the list comes from stores/plotNotes.ts, the rules from api/src/blackboard_plot_notes.jl.
import { computed, ref } from 'vue'
import TeleportPopover from '../TeleportPopover.vue'
import { usePlotNotesStore } from '../../stores/plotNotes'
import { PLOT_NOTE_MAX, isClaudeNote, noteToSend } from '../../utils/plotNotes'

// Two roots (the button and the teleported popover): the host's class goes on the button.
defineOptions({ inheritAttrs: false })
const props = defineProps<{ plotId: string }>()
const store = usePlotNotesStore()
store.ensure()

const notes = computed(() => store.forPanel(props.plotId))
const openCount = computed(() => notes.value.filter(n => n.status === 'open').length)
const open = ref(false)
const anchor = ref<HTMLElement | null>(null)
const draft = ref('')
const busy = ref(false)
const err = ref('')

async function run(fn: () => Promise<void>) {
  busy.value = true; err.value = ''
  try { await fn() } catch (e) { err.value = e instanceof Error ? e.message : String(e) } finally { busy.value = false }
}
function submit() {
  const text = noteToSend(draft.value)
  if (!text) return
  void run(async () => { await store.add(props.plotId, text); draft.value = '' })
}
</script>

<template>
  <button ref="anchor" v-bind="$attrs" class="cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense plot-notes-btn"
          :class="{ 'has-open': openCount > 0 }"
          v-tooltip.bottom="openCount ? `${openCount} open note${openCount === 1 ? '' : 's'}` : 'Notes'"
          @mousedown.stop @click.stop="open = !open">
    <i class="pi pi-comment" /><span v-if="openCount" class="cc-fs-3xs">{{ openCount }}</span>
  </button>
  <TeleportPopover v-model="open" :anchor="anchor" placement="bottom-end">
    <div class="plot-notes">
      <div v-for="n in notes" :key="n.entryId" class="plot-note" :class="{ done: n.status !== 'open' }">
        <span v-if="isClaudeNote(n)" class="cc-claude-badge" v-tooltip.bottom="'Claude'">C</span>
        <span class="plot-note-text">{{ n.text }}</span>
        <button v-if="n.status === 'open'" class="cc-btn cc-btn-ghost cc-btn-icon cc-btn-dense" :disabled="busy"
                v-tooltip.bottom="'Resolve'" @click="run(() => store.resolve(n.entryId))">
          <i class="pi pi-check" />
        </button>
      </div>
      <form class="cc-row cc-row-tight" @submit.prevent="submit">
        <input v-model="draft" class="cc-input-xs plot-note-input" :maxlength="PLOT_NOTE_MAX"
               placeholder="Add a note" :disabled="busy"
               v-tooltip.bottom="`Enter to add · ${PLOT_NOTE_MAX} characters max`" />
      </form>
      <div v-if="err" class="cc-muted-error">{{ err }}</div>
    </div>
  </TeleportPopover>
</template>

<style scoped>
.plot-notes-btn { gap: 2px; }
.plot-notes-btn.has-open { color: var(--cc-text); }
.plot-notes { display: flex; flex-direction: column; gap: 4px; width: 16rem; }
.plot-note { display: flex; align-items: flex-start; gap: 4px; }
.plot-note.done .plot-note-text { color: var(--cc-text-dim); text-decoration: line-through; }
.plot-note-text { flex: 1; overflow-wrap: anywhere; }
.plot-note-input { flex: 1; }
</style>
