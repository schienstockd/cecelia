<script setup lang="ts">
// "Looks right" on a module page's result line: records a hand check of the last run of `fun` on the
// image open in the viewer (`set_hand_check!` via POST /api/images/handcheck), or withdraws it. Shown
// only with Preferences → Record hand checks on. The check is evidence for the feature's maturity
// tier; the release sweep reads it (docs/todo/FEATURE_MATURITY_PLAN.md → *Hand checks*).
import { computed, ref } from 'vue'
import { useProjectStore, type CciaImage } from '../stores/project'
import { useProjectMetaStore } from '../stores/projectMeta'
import { useToast } from '../composables/useToast'
import { postJson } from '../utils/api'
import { handCheckRun } from '../utils/runLog'
import { formatWhen } from '../utils/formatWhen'

const props = defineProps<{ fun: string; images: readonly CciaImage[] }>()
const project = useProjectStore()
const projectMeta = useProjectMetaStore()
const toast = useToast()
const busy = ref(false)

const img = computed(() => props.images.find(i => i.uid === project.openImageUid))
const run = computed(() => img.value ? handCheckRun(img.value.runLog, props.fun) : undefined)
// Names the run the stamp lands on (its output and date): the newest done run of `fun`, which may not
// be the output the viewer is showing when the image holds several.
const what = computed(() => {
  const r = run.value
  if (!r) return ''
  const name = r.outputValueName ?? r.valueName
  return [name, formatWhen(new Date(r.finishedAt ?? r.at))].filter(Boolean).join(', ')
})
const tip = computed(() => run.value?.handChecked
  ? `Checked by ${run.value.handChecked.by} — click to withdraw`
  : `Record that ${img.value?.name ?? 'this image'} looks right (${what.value})`)

async function toggle() {
  const projectUid = projectMeta.current?.uid
  if (!projectUid || !img.value || !run.value) return
  busy.value = true
  try {
    const body = await postJson<{ image?: unknown }>('/api/images/handcheck',
      { projectUid, imageUid: img.value.uid, fun: props.fun, checked: !run.value.handChecked })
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
  <button v-if="run" :class="['cc-btn', 'cc-btn-ghost', 'cc-fs-xs', { 'cc-btn-on': run.handChecked }]"
          :disabled="busy" v-tooltip.bottom="tip" @click="toggle">
    <i class="pi pi-check" /> {{ run.handChecked ? 'Checked' : 'Looks right' }}
  </button>
</template>
