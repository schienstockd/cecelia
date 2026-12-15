<!--
  One kept analysis run on a canvas (docs/todo/WORKBENCH_PLAN.md → Units): its figures and tables as the
  run wrote them to `<project>/analyses/<name>/<run>/` (utils/keptAnalysis.ts). A record, not a handle:
  rerun goes through the analysis's own module page, and only while its module is installed (after an
  import it is not — bundles are untrusted, docs/CUSTOM_MODULES.md → *Kept analyses*).
-->
<script setup lang="ts">
import { ref, computed, watch, useTemplateRef } from 'vue'
import { useRouter } from 'vue-router'
import { getJson, tryApi } from '../../utils/api'
import { useTaskDefsStore } from '../../stores/taskDefs'
import { taskHome } from '../../utils/kiwiTurn'
import { rememberTaskFn } from '../../utils/taskModule'
import { formatWhen } from '../../utils/formatWhen'
import { keptFileKind, keptFileUrl, keptShownFiles, type KeptRun } from '../../utils/keptAnalysis'
import MethodsReportModal from '../MethodsReportModal.vue'
import ResultFileBody from './ResultFileBody.vue'

const props = defineProps<{ projectUid: string; state: { name?: string; run?: string; file?: string } }>()

const runs = ref<KeptRun[]>([])
const loaded = ref(false)
const failed = ref(false)
async function refresh() {
  if (!props.projectUid) { runs.value = []; return }
  const r = await tryApi(getJson<{ keptAnalyses?: KeptRun[] }>('/api/notebooks', { query: { projectUid: props.projectUid } }))
  failed.value = !r.ok
  runs.value = ((r.ok ? r.data?.keptAnalyses : undefined) ?? []).filter(k => k.finished)
  loaded.value = true
}
watch(() => props.projectUid, refresh, { immediate: true })

const runKey = (k: { name: string; run: string }) => `${k.name}/${k.run}`
const current = computed(() => runs.value.find(k => k.name === props.state.name && k.run === props.state.run))
// a new unit shows the newest run rather than an empty picker
watch(runs, rs => {
  if (props.state.name || !rs.length) return
  const newest = [...rs].sort((a, b) => (b.at ?? '').localeCompare(a.at ?? ''))[0]
  props.state.name = newest.name; props.state.run = newest.run
})
function pickRun(key: string) {
  const k = runs.value.find(r => runKey(r) === key)
  if (k) { props.state.name = k.name; props.state.run = k.run; props.state.file = undefined }
}

const files = computed(() => keptShownFiles(current.value?.files ?? []).filter(f => keptFileKind(f) !== 'other'))
const file = computed(() => files.value.includes(props.state.file ?? '') ? props.state.file! : files.value[0] ?? '')
const src = computed(() => current.value && file.value ? keptFileUrl(props.projectUid, current.value, file.value) : '')

// rerun: the analysis's module page, only while its module is installed here
const taskDefs = useTaskDefsStore()
void taskDefs.ensureLoaded()
const fn = computed(() => current.value ? `analysis.${current.value.name}` : '')
const installed = computed(() => !!fn.value && taskDefs.byFn.has(fn.value))
const router = useRouter()
function rerun() {
  const home = installed.value ? taskHome(fn.value, taskDefs.byFn.get(fn.value)) : null
  if (!home) return
  if (home.rememberFn) rememberTaskFn(home.rememberFn.module, home.rememberFn.task)
  void router.push(home.path)
}
const methodsOpen = ref(false)

// a Plot spec's export (png / svg / csv) reaches the panel's footer through the view
const body = useTemplateRef<InstanceType<typeof ResultFileBody>>('body')
const exportFormats = computed(() => body.value?.exportFormats ?? [])
const exportAs = (k: string) => body.value?.exportAs(k)
const exportImage = () => body.value?.exportImage() ?? Promise.resolve(null)
const exportSvg = () => body.value?.exportSvg() ?? Promise.resolve(null)
defineExpose({ exportFormats, exportAs, exportImage, exportSvg })
</script>

<template>
  <div class="kav">
    <div class="kav-ctrl cc-panel-controls cc-row cc-row-tight">
      <select v-if="runs.length" class="select-input" :value="current ? runKey(current) : ''" v-tooltip.top="'Which kept analysis run'"
              @change="pickRun(($event.target as HTMLSelectElement).value)">
        <option v-if="!current" value="" disabled>{{ state.name ? `${state.name}/${state.run} (gone)` : 'Pick a run' }}</option>
        <option v-for="k in runs" :key="runKey(k)" :value="runKey(k)">{{ k.name }} · {{ k.run }}</option>
      </select>
      <select v-if="files.length > 1" class="select-input" :value="file" v-tooltip.top="'Which table or figure'"
              @change="state.file = ($event.target as HTMLSelectElement).value">
        <option v-for="f in files" :key="f" :value="f">{{ f }}</option>
      </select>
      <span v-if="current?.at" class="kav-when cc-muted cc-fs-2xs" v-tooltip.top="`${current.images?.length ?? 0} images`">{{ formatWhen(new Date(current.at)) }}</span>
      <code v-if="current?.sha256" class="cc-muted cc-fs-2xs" v-tooltip.top="`Code sha256 ${current.sha256}`">{{ current.sha256.slice(0, 8) }}</code>
      <button v-if="current" class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro" :disabled="!current.images?.length"
              v-tooltip.top="'Methods for its images'" @click="methodsOpen = true"><i class="pi pi-file" /></button>
      <button v-if="current" class="cc-btn cc-btn-bare cc-btn-icon cc-btn-micro" :disabled="!installed"
              v-tooltip.top="installed ? 'Rerun from its page' : 'Its module is not installed'" @click="rerun"><i class="pi pi-replay" /></button>
    </div>
    <ResultFileBody ref="body" v-if="src" :src="src" :file="file" />
    <div v-else-if="loaded" class="kav-empty cc-muted cc-fs-sm">
      {{ failed ? 'Could not list kept analyses' : current ? 'No tables or figures in this run'
        : state.name ? `${state.name}/${state.run} is gone` : !runs.length ? 'No kept analyses yet' : 'Pick a run' }}
    </div>
    <MethodsReportModal v-if="methodsOpen && current?.images?.length" :project-uid="projectUid"
                        :scope="{ kind: 'images', imageUids: current.images }" :name="`${current.name}_${current.run}`"
                        @close="methodsOpen = false" />
  </div>
</template>

<style scoped>
.kav { display: flex; flex-direction: column; height: 100%; min-height: 0; }
.kav-ctrl { padding: 4px 6px; }
.kav-when { margin-left: auto; }
.kav-empty { padding: 1rem; text-align: center; }
</style>
