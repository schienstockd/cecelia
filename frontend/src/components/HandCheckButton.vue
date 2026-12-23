<script setup lang="ts">
// "Looks right" on a module page's result line: records a hand check of a run of `fun` on the image
// open in the viewer (`set_hand_check!` via POST /api/images/handcheck), or withdraws it. Shown only
// with Preferences → Record hand checks on. The check is evidence for the feature's maturity tier; the
// release sweep reads it (docs/todo/FEATURE_MATURITY_PLAN.md → *Hand checks*).
// One output of `fun` on the image = one click. Several (`handCheckRuns`: the newest run per output) =
// the click opens a list of them, so the stamp goes on the output the user actually looked at.
import { computed, ref } from 'vue'
import { useProjectStore, type CciaImage } from '../stores/project'
import { useProjectMetaStore } from '../stores/projectMeta'
import { useToast } from '../composables/useToast'
import { postJson } from '../utils/api'
import { handCheckRuns, type RunLogEntry } from '../utils/runLog'
import { formatWhen } from '../utils/formatWhen'
import TeleportPopover from './TeleportPopover.vue'

const props = defineProps<{ fun: string; images: readonly CciaImage[] }>()
const project = useProjectStore()
const projectMeta = useProjectMetaStore()
const toast = useToast()
const busy = ref(false)
const menuOpen = ref(false)
const anchor = ref<HTMLElement | null>(null)

const img = computed(() => props.images.find(i => i.uid === project.openImageUid))
const runs = computed(() => img.value ? handCheckRuns(img.value.runLog, props.fun) : [])
const anyChecked = computed(() => runs.value.some(r => r.handChecked))

const output = (r: RunLogEntry) => r.outputValueName ?? r.valueName ?? ''
const when = (r: RunLogEntry) => formatWhen(new Date(r.finishedAt ?? r.at))
const what = (r: RunLogEntry) => [output(r), when(r)].filter(Boolean).join(', ')
const tip = computed(() => {
  const name = img.value?.name ?? 'this image'
  if (runs.value.length > 1) return `Record which output on ${name} looks right`
  const r = runs.value[0]
  return r?.handChecked ? `Checked by ${r.handChecked.by} — click to withdraw`
                        : `Record that ${name} looks right (${r ? what(r) : ''})`
})

function click() {
  if (runs.value.length > 1) menuOpen.value = !menuOpen.value
  else if (runs.value[0]) toggle(runs.value[0])
}

async function toggle(r: RunLogEntry) {
  const projectUid = projectMeta.current?.uid
  if (!projectUid || !img.value) return
  busy.value = true
  try {
    const body = await postJson<{ image?: unknown }>('/api/images/handcheck',
      { projectUid, imageUid: img.value.uid, fun: props.fun, checked: !r.handChecked,
        runAt: r.at, ...(r.taskId ? { taskId: r.taskId } : {}) })   // a restarted task keeps its id
    if (body?.image) project.updateImageMeta(img.value.uid, body.image as Partial<CciaImage>)
  } catch (e) {
    toast.add({ severity: 'error', summary: 'Hand check not saved', life: 4000,
                detail: e instanceof Error ? e.message : String(e) })
  } finally {
    busy.value = false
  }
}
</script>

<template>
  <template v-if="runs.length">
    <button ref="anchor" :class="['cc-btn', 'cc-btn-ghost', 'cc-fs-xs', { 'cc-btn-on': anyChecked }]"
            :disabled="busy" v-tooltip.bottom="tip" @click="click">
      <i class="pi pi-check" /> {{ anyChecked ? 'Checked' : 'Looks right' }}
      <i v-if="runs.length > 1" class="pi pi-chevron-down" />
    </button>
    <TeleportPopover v-if="runs.length > 1" v-model="menuOpen" :anchor="anchor" flush>
      <div class="cc-actions-menu">
        <button v-for="r in runs" :key="r.taskId ?? r.at" class="cc-actions-item" :disabled="busy"
                v-tooltip.right="r.handChecked ? `Checked by ${r.handChecked.by} — click to withdraw` : 'Record that this output looks right'"
                @click="toggle(r)">
          <span>{{ output(r) || 'Output' }}</span>
          <span class="cc-muted cc-fs-2xs">{{ when(r) }}</span>
          <i v-if="r.handChecked" class="pi pi-check cc-actions-check" />
        </button>
      </div>
    </TeleportPopover>
  </template>
</template>
