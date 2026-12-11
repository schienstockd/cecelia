<!--
  The viewer window's Debug section body (docs/todo/VIEWER_SPLIT_PLAN.md S4): render knobs, live perf, the
  GPU classification, play health, cache / brick state, the shader's last uniforms, the cache maps and
  the bench Save / Reset. Every value is the window's (`useVwRendererConfig` and the render core); this
  renders it and asks the window to redraw, reallocate or save. Multi-root on purpose: the rows stay
  direct children of the section, as they were before the move.
-->
<script setup lang="ts">
import CcToggle from '../CcToggle.vue'
import { useSettingsStore } from '../../stores/settings'
import type { OrbitCamera, ViewerMeta } from '../../utils/volumeViewer'
import type { UniformState, FrameSample, AdapterReport } from '../../lib/webgpu/volumeRenderer'
import type { CanvasSample } from '../../utils/canvasSample'
import type { GpuAdapterRow, GpuDiagnostics } from '../../utils/webgpuProbe'
import type { PlayHealthSummary } from '../../utils/playHealth'
import type { BenchSummary } from '../../utils/benchRecorder'
import type { TileCellState } from '../../utils/tileViewer'

defineProps<{
  mode: 'plane' | 'volume'
  nT: number
  bricksEnabled: boolean
  opaqueCanvas: boolean
  testPattern: boolean
  benchLive: BenchSummary
  /** rolling-window size when Bench is off */
  perfRing: number
  benchFirstFrameMs: number | null
  benchBytes: number
  stableAdapterReport: AdapterReport | null
  classifiedByLabel: string
  adapterRows: GpuAdapterRow[]
  gpuDiag: GpuDiagnostics | null
  playHealth: PlayHealthSummary
  playing: boolean
  effectiveSchedulerBias: number
  brickCurrentLevel: number | undefined
  cam: OrbitCamera
  brickResidentsAtLevel: number
  brickInflightAtLevel: number
  brickMissing: number
  brickMissingAtBoundT: number
  brickDisplayT: number
  brickBoundT: number
  effectiveMaxIntersect: number
  brickKnobThrFromUrl: boolean
  brickKnobBias: number
  brickKnobHold: boolean
  brickAtlasSummary: string
  resident: number[]
  gpu: { capacity: number; bytesPerTimepoint: number; zDepth: number; capped: boolean }
  hits: number
  misses: number
  lastMissMs: number
  timing: { fetchMs: number; uploadMs: number; serverMs: number } | null
  meta: ViewerMeta | null
  slabLevel: number
  renderNX: number
  renderNY: number
  shader: UniformState | null
  probe: FrameSample | null
  canvasProbe: CanvasSample | null
  tileMapGrid: { nTx: number; nTy: number; level: number } | null
  tileMapCellsView: { key: string; state: TileCellState }[]
  /** only its presence is read here; the slices below are what draws */
  brickMapGrid: object | null
  brickMapSlices: {
    displayNBx: number; displayNBy: number; gridCols: number
    slices: { z: number; cells: { key: string; state: TileCellState }[] }[]
  }
  overviewSize: { w: number; h: number }
}>()
const benchEnabled = defineModel<boolean>('benchEnabled', { required: true })
const tilesMapShown = defineModel<boolean>('tilesMapShown', { required: true })
const bricksMapShown = defineModel<boolean>('bricksMapShown', { required: true })
const emit = defineEmits<{
  redraw: []; reallocate: []; opaque: [on: boolean]; testFill: [on: boolean]; benchReset: []; benchSave: []
}>()
const settings = useSettingsStore()
</script>

<template>
  <!-- ── Controls (throttles first): the knobs that shape everything the readouts below
       measure. Steps + Keep for volume mode, then three toggles. Eyebrow matches the
       readouts below so the whole panel reads as one column of labelled sub-blocks. -->
  <div class="cc-eyebrow cc-fs-2xs vw-debug-head">Render</div>
  <div class="cc-row cc-row-tight" v-if="mode === 'volume'">
    <span class="cc-muted cc-fs-2xs cc-lbl-col">Steps</span>
    <input
      type="range" class="vw-grow" :min="64" :max="512" :step="64"
      v-model.number="settings.viewerSteps" @input="emit('redraw')"
      v-tooltip.bottom="'Ray steps per pixel — higher is sharper and slower'"
    >
    <span class="cc-readout cc-fs-2xs vw-num">{{ settings.viewerSteps }}</span>
  </div>
  <div class="cc-row cc-row-tight">
    <span class="cc-muted cc-fs-2xs cc-lbl-col">Keep</span>
    <input
      type="range" class="vw-grow" :min="0" :max="Math.max(nT, 1)" :step="1"
      v-model.number="settings.viewerCacheFrames" @change="emit('reallocate')"
      v-tooltip.bottom="'How many timepoints stay instant — 0 keeps as many as fit'"
    >
    <span class="cc-readout cc-fs-2xs vw-num">
      {{ settings.viewerCacheFrames || 'all' }}
    </span>
  </div>
  <div class="cc-row cc-row-tight">
    <span class="cc-muted cc-fs-2xs cc-lbl-col"
          v-tooltip.right="'Compress slabs on the wire — a win remotely, a cost locally'">Compress</span>
    <CcToggle v-model="settings.viewerCompress" aria-label="Compress slabs on the wire" />
  </div>
  <div class="cc-row cc-row-tight">
    <span class="cc-muted cc-fs-2xs cc-lbl-col"
          v-tooltip.right="'Composite the canvas as opaque — same pixels, different browser path'">Opaque</span>
    <CcToggle :model-value="opaqueCanvas" aria-label="Composite the canvas as opaque"
              @update:modelValue="v => emit('opaque', v)" />
  </div>
  <div class="cc-row cc-row-tight">
    <span class="cc-muted cc-fs-2xs cc-lbl-col"
          v-tooltip.right="'Fill the canvas with one colour and draw nothing — is the canvas shown at all?'">Test fill</span>
    <CcToggle :model-value="testPattern" aria-label="Fill the canvas with a test colour"
              @update:modelValue="v => emit('testFill', v)" />
  </div>
  <div class="cc-row cc-row-tight">
    <span class="cc-muted cc-fs-2xs cc-lbl-col"
          v-tooltip.right="'Uncap perf arrays for a full-session Save (default is a 200-frame rolling snapshot)'">Bench</span>
    <CcToggle v-model="benchEnabled" aria-label="Bench harness — uncap perf arrays" />
  </div>

  <!-- ── Perf — always-on p50/p95 for CPU draw + GPU render pass (brick only for GPU).
       Under `?bench=1` the arrays grow unbounded (Save covers the full session); otherwise
       they roll over a fixed window. -->
  <div class="cc-eyebrow cc-fs-2xs vw-debug-head">
    Perf <span class="cc-muted cc-fs-3xs">· {{ bricksEnabled ? 'brick' : 'flat' }}</span>
    <span v-if="benchEnabled" class="vw-rec-pill cc-fs-3xs"
          v-tooltip.top="'Bench on: uncapped arrays, Save covers the whole session'">● REC</span>
  </div>
  <div class="vw-bench-grid cc-fs-3xs">
    <span class="cc-muted">First frame</span>
    <span>{{ benchFirstFrameMs !== null ? benchFirstFrameMs.toFixed(0) + ' ms' : '—' }}</span>
    <span class="cc-muted">Frames</span>
    <span>{{ benchLive.nFrames }}
      <span v-if="benchEnabled" class="vw-rec cc-fs-3xs">(session)</span>
      <span v-else class="cc-muted cc-fs-3xs">(rolling {{ perfRing }})</span>
    </span>
    <span class="cc-muted" v-tooltip.left="'CPU-side draw() submission — GPU still runs after we return'">Draw p50/p95</span>
    <span>
      <template v-if="benchLive.drawMedianMs !== null">
        {{ benchLive.drawMedianMs.toFixed(2) }} / {{ benchLive.drawP95Ms!.toFixed(2) }} ms
      </template>
      <template v-else>—</template>
    </span>
    <template v-if="bricksEnabled">
      <span class="cc-muted" v-tooltip.left="'GPU render pass p50/p95 (raycast + overlays)'">GPU p50/p95</span>
      <span :class="benchLive.gpuSummary?.gpuFrameMs95 != null
          ? (benchLive.gpuSummary.gpuFrameMs95 > 33 ? 'vw-gpu-fail'
            : benchLive.gpuSummary.gpuFrameMs95 > 16 ? 'vw-gpu-warn' : '')
          : ''">{{ benchLive.gpuSummary?.gpuFrameMs50 != null ? benchLive.gpuSummary.gpuFrameMs50.toFixed(2) + ' / ' + benchLive.gpuSummary.gpuFrameMs95!.toFixed(2) + ' ms' : (benchLive.gpuSummary ? 'n/a' : '—') }}</span>
      <span class="cc-muted" v-tooltip.left="'CPU split p50·p95: scheduler tick / page-table upload / encoder+submit'">CPU tick/pt/es</span>
      <span>
        <template v-if="benchLive.gpuSummary">
          {{ benchLive.gpuSummary.tickSchedulerCpuMs50.toFixed(2) }}·{{ benchLive.gpuSummary.tickSchedulerCpuMs95.toFixed(2) }}
          / {{ benchLive.gpuSummary.writePageTableCpuMs50.toFixed(2) }}·{{ benchLive.gpuSummary.writePageTableCpuMs95.toFixed(2) }}
          / {{ benchLive.gpuSummary.encoderSubmitCpuMs50.toFixed(2) }}·{{ benchLive.gpuSummary.encoderSubmitCpuMs95.toFixed(2) }} ms
        </template>
        <template v-else>—</template>
      </span>
    </template>
    <span class="cc-muted">Bytes</span>
    <span>{{ (benchBytes / 1e6).toFixed(1) }} MB</span>
  </div>

  <!-- ── GPU — what the viewer classified this adapter as, and the raw readout behind it. -->
  <div class="cc-eyebrow cc-fs-2xs vw-debug-head">GPU</div>
  <div class="vw-bench-grid cc-fs-3xs">
    <template v-if="stableAdapterReport">
      <span class="cc-muted" v-tooltip.left="'Name first; subgroup size, then the 3D texture limit, when the name is blank'">Classified</span>
      <span>{{ stableAdapterReport.looksDiscrete ? 'discrete' : 'integrated' }} ({{ classifiedByLabel }})</span>
    </template>
    <template v-for="row in adapterRows" :key="row.prefs.join()">
      <span class="cc-muted" v-tooltip.left="row.prefs.join(' · ')">{{ adapterRows.length === 1 ? 'Adapter' : row.prefs.join(' · ') }}</span>
      <span>{{ row.text }}</span>
    </template>
    <template v-if="gpuDiag">
      <span class="cc-muted">Page</span>
      <span>{{ gpuDiag.page.origin }} · {{ gpuDiag.page.isSecureContext ? 'secure' : 'insecure' }}{{ gpuDiag.page.hasOpener ? ' · popup' : '' }}</span>
    </template>
  </div>

  <!-- ── Play health — shown when the rolling window has samples, whether or not playback
       is still running. Left visible after stop so the numbers can be read before Save;
       a fresh play START clears the samples (watch on `playing`). See `utils/playHealth.ts`. -->
  <template v-if="bricksEnabled && playHealth.count > 0">
    <div class="cc-eyebrow cc-fs-2xs vw-debug-head">Play{{ playing ? '' : ' (last)' }}</div>
    <div class="vw-bench-grid cc-fs-3xs">
      <span class="cc-muted" v-tooltip.left="'missing bricks at displayT — avg · p95 over the 2 s window'">Hole-fill</span>
      <span>{{ playHealth.avgMissingAtDisplay.toFixed(1) }} avg · {{ playHealth.p95MissingAtDisplay }} p95</span>
      <span class="cc-muted" v-tooltip.left="'boundT − displayT p95 — frames the scheduler is chasing that the shader has not drawn'">Lag p95</span>
      <span>{{ playHealth.p95BoundTLag }} frames</span>
      <span class="cc-muted" v-tooltip.left="'displayT advances per second vs the requested fps'">Fps</span>
      <span>{{ Number.isFinite(playHealth.achievedFps) ? playHealth.achievedFps.toFixed(1) : '—' }} / {{ settings.viewerFps }}</span>
      <span class="cc-muted" v-tooltip.left="'effective LOD bias applied by the scheduler for this session'">Knobs</span>
      <span>bias {{ effectiveSchedulerBias }}</span>
    </div>
  </template>

  <!-- ── Cache / bricks — mode-conditional state. -->
  <template v-if="bricksEnabled">
    <div class="cc-eyebrow cc-fs-2xs vw-debug-head">Bricks</div>
    <div class="vw-bench-grid cc-fs-3xs">
      <span class="cc-muted">Level</span>
      <span>{{ brickCurrentLevel !== undefined ? 'L' + brickCurrentLevel : '—' }}</span>
      <span class="cc-muted">Cam</span>
      <span>d {{ cam.dist.toFixed(0) }} / p {{ cam.panX.toFixed(0) }},{{ cam.panY.toFixed(0) }}</span>
      <span class="cc-muted" v-tooltip.left="'missing@dis: bricks the shader wants at displayT · missing@bnd: bricks needed at boundT'">Bricks</span>
      <span>{{ brickResidentsAtLevel }} res / {{ brickInflightAtLevel }} inflight / {{ brickMissing }}@dis / {{ brickMissingAtBoundT }}@bnd</span>
      <span class="cc-muted" v-tooltip.left="'displayT (drawn) → boundT (scheduler target); divergence = hold-on-cold'">t</span>
      <span>{{ brickDisplayT }} → {{ brickBoundT }}</span>
      <span class="cc-muted" v-tooltip.left="'?brickThr=N · ?brickBias=N · ?brickHold=0|1'">Knobs</span>
      <span>thr {{ effectiveMaxIntersect }}{{ brickKnobThrFromUrl ? '' : ` (${settings.viewerBrickTier})` }} · bias {{ brickKnobBias }} · hold {{ brickKnobHold ? 'on' : 'off' }}</span>
      <span class="cc-muted"
            v-tooltip.left="'N × slots per atlas · VRAM allocated · ?maxAtlases=N pins the picker'">Atlas</span>
      <span>{{ brickAtlasSummary }}</span>
    </div>
  </template>
  <template v-else>
    <div class="cc-eyebrow cc-fs-2xs vw-debug-head">Cache</div>
    <div class="vw-bench-grid cc-fs-3xs">
      <span class="cc-muted">Timepoints</span>
      <span>{{ resident.length }} / {{ gpu.capacity }}{{ gpu.capped ? ' (GPU limit)' : '' }}</span>
      <span class="cc-muted">Per-t</span>
      <span>{{ (gpu.bytesPerTimepoint / 1e6).toFixed(1) }} MB</span>
      <span class="cc-muted" v-tooltip.left="'Cache hits / misses / last miss cost'">Hits</span>
      <span>{{ hits }} / {{ misses }}<template v-if="lastMissMs"> · miss {{ lastMissMs }} ms</template></span>
      <template v-if="timing">
        <span class="cc-muted">Last fetch</span>
        <span>{{ timing.fetchMs }} ms (server {{ timing.serverMs }}) · upload {{ timing.uploadMs }} ms</span>
      </template>
    </div>
  </template>

  <!-- ── Image — dims, level, MB/channel, contrast. -->
  <div class="cc-eyebrow cc-fs-2xs vw-debug-head">Image</div>
  <div class="vw-bench-grid cc-fs-3xs">
    <span class="cc-muted">Dims</span>
    <span>{{ meta!.nX }} × {{ meta!.nY }} × {{ meta!.nZ }} · {{ meta!.nT }} t · {{ meta!.nC }} ch</span>
    <span class="cc-muted">Level</span>
    <span>
      <template v-if="slabLevel > 0">L{{ slabLevel }} @ {{ renderNX }}×{{ renderNY }}</template>
      <template v-else>L0</template>
      · {{ (renderNX * renderNY * gpu.zDepth * meta!.bytesPerVoxel / 1e6).toFixed(1) }} MB/ch
    </span>
    <span class="cc-muted">Contrast</span>
    <span>{{ meta!.contrastSource }}</span>
  </div>

  <!-- ── Shader — what the WGSL saw on the last frame. -->
  <div v-if="shader" class="cc-eyebrow cc-fs-2xs vw-debug-head">Shader</div>
  <div v-if="shader" class="vw-bench-grid cc-fs-3xs">
    <span class="cc-muted">Box</span>
    <span>{{ shader.ext[0].toFixed(0) }} × {{ shader.ext[1].toFixed(0) }} × {{ shader.ext[2].toFixed(1) }} µm · {{ shader.nch }} ch</span>
    <span class="cc-muted">Camera</span>
    <span>{{ shader.dist.toFixed(0) }} µm · pan {{ shader.pan[0].toFixed(0) }},{{ shader.pan[1].toFixed(0) }} · {{ shader.steps }} step{{ shader.steps === 1 ? '' : 's' }} · {{ shader.ortho ? 'ortho' : 'perspective' }}</span>
    <span class="cc-muted">Canvas</span>
    <span>{{ shader.canvas[0] }} × {{ shader.canvas[1] }}</span>
    <template v-if="probe">
      <span class="cc-muted">Shader probe</span>
      <span>{{ (probe.lit * 100).toFixed(1) }}% lit · {{ (probe.max * 100).toFixed(1) }}% max</span>
    </template>
    <template v-if="canvasProbe">
      <span class="cc-muted">Canvas probe</span>
      <span>{{ (canvasProbe.lit * 100).toFixed(1) }}% lit · {{ (canvasProbe.max * 100).toFixed(1) }}% max</span>
    </template>
  </div>

  <!-- ── Cache maps: which tiles / bricks the renderer holds (blue) or is fetching (amber). A
       renderer diagnostic, so it lives here, off by default, not on the image. -->
  <template v-if="tileMapGrid || brickMapGrid">
    <div class="cc-eyebrow cc-fs-2xs vw-debug-head">Cache map</div>
    <div v-if="tileMapGrid || brickMapGrid" class="cc-row cc-row-tight">
      <span class="cc-muted cc-fs-2xs cc-lbl-col">Show</span>
      <button v-if="tileMapGrid" :class="['cc-btn cc-btn-ghost cc-btn-icon', { 'cc-btn-on cc-btn-on-tint': tilesMapShown }]"
              @click="tilesMapShown = !tilesMapShown" :aria-pressed="tilesMapShown"
              v-tooltip.top="'Tile cache map — blue is loaded, amber is fetching'" aria-label="Show the tile cache map">
        <i class="pi pi-tiles" />
      </button>
      <button v-if="brickMapGrid" :class="['cc-btn cc-btn-ghost cc-btn-icon', { 'cc-btn-on cc-btn-on-tint': bricksMapShown }]"
              @click="bricksMapShown = !bricksMapShown" :aria-pressed="bricksMapShown"
              v-tooltip.top="'Brick cache map — blue is loaded, amber is fetching'" aria-label="Show the brick cache map">
        <i class="pi pi-bricks" />
      </button>
    </div>
    <div v-if="tileMapGrid && tilesMapShown" class="vw-tilemap vw-cachemap"
     
         :style="{ gridTemplateColumns: `repeat(${tileMapGrid.nTx}, 1fr)`,
                   gridTemplateRows: `repeat(${tileMapGrid.nTy}, 1fr)`,
                   width: overviewSize.w + 'px', height: overviewSize.h + 'px' }">
      <span v-for="c in tileMapCellsView" :key="c.key"
            class="vw-tilemap-cell" :class="'is-' + c.state" />
    </div>
    <div v-if="brickMapGrid && bricksMapShown" class="vw-brickmapgrid vw-cachemap"
     
         :style="{ gridTemplateColumns: `repeat(${brickMapSlices.gridCols}, 1fr)`,
                   width: Math.min(overviewSize.w, overviewSize.h * brickMapSlices.gridCols * brickMapSlices.displayNBx
                     / (Math.ceil(brickMapSlices.slices.length / brickMapSlices.gridCols) * brickMapSlices.displayNBy)) + 'px' }">
      <div v-for="s in brickMapSlices.slices" :key="s.z" class="vw-brickmap-col">
        <div class="vw-tilemap vw-brickmap-slice"
             :style="{ gridTemplateColumns: `repeat(${brickMapSlices.displayNBx}, 1fr)`,
                       gridTemplateRows: `repeat(${brickMapSlices.displayNBy}, 1fr)`,
                       aspectRatio: `${brickMapSlices.displayNBx} / ${brickMapSlices.displayNBy}` }">
          <span v-for="c in s.cells" :key="c.key"
                class="vw-tilemap-cell" :class="'is-' + c.state" />
        </div>
        <!-- Only meaningful when there are MULTIPLE Z slices to disambiguate — in 2D
             plane mode `nBz === 1` so a single "z0" label just added a row of vertical
             space under the grid with nothing to compare it against. -->
        <span v-if="brickMapSlices.slices.length > 1"
              class="cc-muted cc-fs-3xs vw-brickmap-zlabel">z{{ s.z }}</span>
      </div>
    </div>
  </template>

  <!-- ── Save / Reset — always visible. Save downloads the current perf arrays plus the
       shader/bricks/image/knobs snapshot; when Bench is off that's the 200-frame rolling
       window, when Bench is on it's the full session. Reset clears the arrays either way. -->
  <div class="cc-row cc-row-tight vw-bench-btns">
    <button class="cc-btn cc-btn-bare cc-btn-micro" @click="emit('benchReset')"
            v-tooltip.top="benchEnabled ? 'Restart the session capture' : 'Clear the rolling window'">Reset</button>
    <button class="cc-btn cc-btn-primary cc-btn-micro" @click="emit('benchSave')"
            v-tooltip.top="benchEnabled ? 'Download the full session as JSON' : 'Download the rolling snapshot as JSON'">Save</button>
  </div>
</template>

<style scoped>
/* the same two rules as the window's: a slider that takes the row, a fixed-width readout */
.vw-grow { flex: 1; min-width: 0; }
.vw-num { flex: none; min-width: 4.5rem; text-align: right; }
/* Tile residency mini map — spatial analog of the timecourse strip. Same visual language: cells on
   `--cc-surface-2`, filled `--cc-accent` when resident. Loading is amber (`--cc-sev-warn`) rather
   than the strip's `--cc-accent-tint`, per "just blue dots and amber for loading"
   (2026-08-26) — a loading tile in flight has a different meaning from a queued next timepoint. */
.vw-tilemap {
  display: grid; gap: 1px; flex: 1; min-width: 0;
  background: var(--cc-surface-2);
  padding: 1px; border-radius: var(--cc-radius-xs);
}
.vw-tilemap-cell { background: var(--cc-surface-2); border-radius: var(--cc-radius-xs); }
.vw-tilemap-cell.is-resident { background: var(--cc-accent); }
.vw-tilemap-cell.is-loading { background: var(--cc-sev-warn); }
/* Bench-chip GPU-cost budget hints — color only, no font-size change (the chip uses `cc-fs-3xs`,
   and `cc-muted-warn`/`cc-muted-error` also bump size). Thresholds: p95 > 16 ms = 60 Hz budget
   slipped; p95 > 33 ms = 30 Hz too. Standard fps split. */
.vw-gpu-warn { color: var(--cc-sev-warn); }
.vw-gpu-fail { color: var(--cc-sev-fail); }
/* Brick residency map: `gridCols` per row so multi-Z stacks look square-ish rather than a long
   horizontal strip. Each cell wraps one Z slice with a small z label below. Same cell language as
   the tile map (blue = resident, amber = fetching). */
.vw-brickmapgrid { display: grid; gap: 0.25rem; }
.vw-brickmap-col { display: flex; flex-direction: column; align-items: center; gap: 2px; min-width: 0; }
.vw-brickmap-slice { min-width: 0; width: 100%; }
.vw-brickmap-zlabel { line-height: 1; }
/* Cache map in the Debug section: the tile map takes the overview's size (same image extent); the
   brick grid fits that box by its own aspect. `flex: none` so `.vw-tilemap`'s `flex: 1` cannot stretch it. */
.vw-cachemap {
  flex: none;
  background: var(--cc-hud-bg); border: 1px solid var(--cc-border);
  border-radius: var(--cc-radius-xs); padding: 2px;
}
/* Debug panel readout — two-column grid so labels and values line up without a table. Flush
   with the controls above (no horizontal inset), consistent vertical rhythm. `align-items:
   center` keeps the value baselines centered against the taller label text — grid's default
   `start` alignment left values crowded to the top of each row. */
.vw-bench-grid {
  display: grid; grid-template-columns: auto 1fr;
  align-items: center;
  column-gap: 0.5rem; row-gap: 0.15rem;
  padding: 0.1rem 0 0.2rem;
}
/* Every eyebrow inside the Debug section gets the same top rhythm. Scoped via `.vw-debug-head`
   so it doesn't reach the other sidebar sections. The first eyebrow inside CollapsibleSection
   drops its top gap so the section header isn't followed by dead space. */
.vw-debug-head { margin-top: 0.55rem; }
.vw-debug-head:first-child { margin-top: 0.2rem; }
.vw-bench-btns { justify-content: flex-end; gap: 0.3rem; margin-top: 0.55rem; }
/* Bench-recording state visibility. `.vw-rec-pill` sits inline in the Perf eyebrow — a small
   amber dot + "REC" that's hard to miss without stealing space. `.vw-rec` tints the "(session)"
   suffix on the Frames row so the mode is legible from the number itself. */
.vw-rec-pill {
  color: var(--cc-sev-warn); font-weight: 700; letter-spacing: 0.04em;
  margin-left: 0.4rem;
}
.vw-rec { color: var(--cc-sev-warn); }
</style>
