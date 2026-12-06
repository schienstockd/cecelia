<!--
  WhatNewCard — one card in the What's New modal. Used for both release-notes ("update") and
  tips. Content is driven by `frontend/src/lib/whatsNew.ts`; layout follows the ClaudeOverviewDialog
  card pattern.

  `shot.id` is a real screenshot (lib/docShots.ts) in the user's colour scheme and wins over the sketch.
  `sketchAnimation.id` resolves against feijoa's `sketches` catalogue; unknown ids fall through to
  the grey "coming soon" placeholder. `statsAnnotation` is a typed slot still awaiting content
  (STATS_ANNOTATIONS_PLAN.md).
-->
<script setup lang="ts">
import { computed } from 'vue'
import { SketchCanvas, sketches, type SketchDefinition } from 'feijoa'
import { formatCardDate, renderMarkdown, type WhatNewCard, CECELIA_NEW_ISSUE_URL, closeWhatsNew } from '../lib/whatsNew'
import { useSettingsStore } from '../stores/settings'
import { useGuideStore } from '../stores/guide'
import { guideById } from '../lib/guides'
import { docShot } from '../lib/docShots'
import CcToggle from './CcToggle.vue'
import ComingSoonBadge from './ComingSoonBadge.vue'

const props = defineProps<{ card: WhatNewCard; navigable?: boolean }>()
const emit = defineEmits<{ 'nav-prev': []; 'nav-next': [] }>()

const kindLabel = computed(() => (
  props.card.kind === 'update' ? 'NEW' :
  props.card.kind === 'fix'    ? 'FIX' :
  props.card.kind === 'about'  ? 'ABOUT' :
                                 'TIP'
))
// Tone per kind (`.cc-label-chip-*`): a tint + ink pair, so the word reads in either scheme.
const kindTone = computed(() => (
  props.card.kind === 'update' ? 'cc-label-chip-accent' :
  props.card.kind === 'fix'    ? 'cc-label-chip-green' :
  props.card.kind === 'about'  ? '' :
                                 'cc-label-chip-amber'
))
const dateLabel = computed(() => formatCardDate(props.card.publishedAt))
// Straight to the form, not the issues list: the user is on a card about a specific thing, so they
// already know what they would be reporting. The header's GitHub icon is the browse-first one.
const issueUrl = computed(() => props.card.issueUrl ?? CECELIA_NEW_ISSUE_URL)
const bodyHtml = computed(() => renderMarkdown(props.card.bodyMd))
const isTip = computed(() => props.card.kind === 'tip')

// "Show me" — hand this card's topic to the interactive guide (plan D7). Only offered when the id
// actually resolves, so a card naming a guide that has been removed degrades to no button rather than
// a dead one.
const guide = useGuideStore()
const cardGuide = computed(() => (props.card.guideId ? guideById(props.card.guideId) ?? null : null))
function showMe() {
  if (!cardGuide.value) return
  guide.start(cardGuide.value.id)
  closeWhatsNew()
}

const settings = useSettingsStore()
// The card's screenshot in the scheme the user has; none (or not composed) → the sketch as before.
const shot = computed(() => (props.card.shot ? docShot(props.card.shot.id, settings.colourScheme) : null))
const shotUrl = computed(() => shot.value?.url ?? null)

// Resolve `sketchAnimation.id` → feijoa's catalogue; unknown id (or none) → null → placeholder.
const sketch = computed<SketchDefinition | null>(() => {
  if (shotUrl.value) return null
  const id = props.card.sketchAnimation?.id
  if (!id) return null
  return sketches[id] ?? null
})

// The "show tips on launch" opt-out is a store toggle bound to a checkbox on every tip card.
// Bound as `!tipsOnLaunch` so the checkbox reads "Don't show tips on launch" (opt-out language).
const tipsOptOut = computed({
  get: () => !settings.tipsOnLaunch,
  set: (v: boolean) => { settings.tipsOnLaunch = !v },
})
</script>

<template>
  <article class="wn-card cc-card cc-card-2">
    <header class="wn-head">
      <span class="cc-label-chip" :class="kindTone">{{ kindLabel }}</span>
      <h3 class="wn-title">{{ card.title }}</h3>
      <span v-if="card.releaseVersion" class="wn-version cc-fs-xs">{{ card.releaseVersion }}</span>
    </header>

    <div v-if="dateLabel" class="wn-date cc-muted cc-fs-2xs">{{ dateLabel }}</div>

    <!-- The card's picture: its screenshot of real data (a tip's fills the same 2:1 frame as a sketch,
         so the card keeps its height while the user pages tips), else its feijoa sketch. One frame,
         so the edge-click nav is written once. -->
    <div v-if="shotUrl || sketch" :class="shotUrl ? ['wn-shot', { 'wn-shot-tip': isTip }] : 'wn-sketch wn-sketch-render'">
      <img v-if="shotUrl" :src="shotUrl" :width="shot?.width ?? undefined" :alt="card.title" />
      <!-- Explicit 100% h/w — SketchCanvas defaults to `height: auto` (inline), which would win
           over the container's aspect-ratio and overflow the card. -->
      <SketchCanvas v-else-if="sketch" :definition="sketch" width="100%" height="100%" />
      <template v-if="navigable">
        <button type="button" class="wn-nav wn-nav-prev" aria-label="Previous tip" v-tooltip.right="'Previous tip'" @click.stop="emit('nav-prev')">
          <i class="pi pi-chevron-left" />
        </button>
        <button type="button" class="wn-nav wn-nav-next" aria-label="Next tip" v-tooltip.left="'Next tip'" @click.stop="emit('nav-next')">
          <i class="pi pi-chevron-right" />
        </button>
      </template>
    </div>
    <div v-else-if="card.sketchAnimation" class="wn-sketch">
      <ComingSoonBadge label="Animation coming soon" />
    </div>

    <p v-if="card.description" class="wn-description">{{ card.description }}</p>

    <!-- Client-rendered markdown via marked (GFM). Trusted source: our own release bodies. -->
    <div v-if="bodyHtml" class="wn-body" v-html="bodyHtml" />

    <div v-if="card.steps?.length" class="wn-steps">
      <div class="wn-steps-label cc-eyebrow cc-fs-2xs">Try it</div>
      <ol>
        <li v-for="(step, i) in card.steps" :key="i">{{ step }}</li>
      </ol>
    </div>

    <footer class="wn-foot">
      <button v-if="cardGuide" class="cc-btn cc-btn-primary cc-btn-dense cc-fs-xs" @click="showMe"
              v-tooltip.top="`Walk through this in the app — ${guide.stepCount(cardGuide)} steps`">
        <i class="pi pi-compass" /> Show me
      </button>
      <a v-if="card.releaseUrl" :href="card.releaseUrl" target="_blank" rel="noopener" class="wn-link cc-muted">
        View on GitHub <i class="pi pi-external-link" />
      </a>
      <CcToggle v-if="isTip" v-model="tipsOptOut" label="Don't show tips on launch" class="wn-optout cc-muted cc-fs-xs"
                v-tooltip.top="'Stop opening this dialog at startup'" />
      <a :href="issueUrl" target="_blank" rel="noopener" class="wn-link wn-link-right cc-muted">
        Report a problem <i class="pi pi-external-link" />
      </a>
    </footer>
  </article>
</template>

<style scoped>
.wn-card { padding: var(--cc-space-md) var(--cc-space-lg); }

.wn-head { display: flex; align-items: center; gap: var(--cc-space-sm); }
.wn-title { flex: 1; margin: 0; font-size: var(--cc-fs-lg); font-weight: 600; color: var(--cc-text); }
.wn-version {
  font-family: var(--cc-mono);
  color: var(--cc-text-dim);
  padding: var(--cc-space-3xs) var(--cc-space-xs);
  background: var(--cc-surface-1);
  border-radius: var(--cc-radius-xs);
}

.wn-date { margin-top: var(--cc-space-3xs); }

.wn-sketch {
  margin-top: var(--cc-space-md);
  height: 170px;
  border-radius: var(--cc-radius-md);
  background: var(--cc-surface-2);
  border: 1px dashed var(--cc-border);
  display: flex;
  align-items: center;
  justify-content: center;
  color: var(--cc-text-dim);
  font-size: var(--cc-fs-sm);
}
/* Real sketch — fix the container aspect ratio so the card height stays STABLE when the user
   cycles tips (sketches otherwise vary in native aspect — logo is ~3.8:1, gating is 1:1). The
   SVG's own preserveAspectRatio="xMidYMid meet" letterboxes narrower sketches; nav zones stretch
   the full container so clicks in the letterbox still page. Container background matches
   feijoa's own SVG paper (#fafaf7) so a letterboxed square sketch reads as a single canvas
   rather than sitting on the dark card. */
.wn-sketch.wn-sketch-render {
  aspect-ratio: 2 / 1;
  height: auto;
  border: none;
  background: #fafaf7;   /* COLOUR-OK: the feijoa sketch's own SVG paper, matched so the letterbox disappears */
  border-radius: var(--cc-radius-md);
  padding: 0;
  position: relative;
  overflow: hidden;
}
.wn-sketch.wn-sketch-render :deep(.feijoa-sketch) { width: 100%; height: 100%; display: block; }

/* A screenshot: the app's own size (its composed width, docShot) up to the card's width (a feature),
   or filling the tip's 2:1 frame (the in-app shots are cropped to it). */
.wn-shot { margin-top: var(--cc-space-md); position: relative; border-radius: var(--cc-radius-md); overflow: hidden; }
.wn-shot img { display: block; max-width: 100%; height: auto; }
.wn-shot-tip { aspect-ratio: 2 / 1; }
.wn-shot-tip img { width: 100%; height: 100%; object-fit: cover; }

/* Edge-click nav — invisible zones on the sketch's left/right edges; chevron fades in on hover. */
.wn-nav {
  position: absolute;
  top: 0; bottom: 0;
  width: 15%;
  border: none;
  background: transparent;
  cursor: pointer;
  display: flex;
  align-items: center;
  padding: 0 6px;
  color: transparent;
  transition: color 150ms ease, background 150ms ease;
}
.wn-nav .pi { font-size: 1.5rem; }
.wn-nav-prev { left: 0; justify-content: flex-start; }
.wn-nav-next { right: 0; justify-content: flex-end; }
.wn-nav-prev:hover { color: var(--cc-text-dim); background: linear-gradient(to right, color-mix(in srgb, var(--cc-paper-ink) 6%, transparent), transparent); }
.wn-nav-next:hover { color: var(--cc-text-dim); background: linear-gradient(to left,  color-mix(in srgb, var(--cc-paper-ink) 6%, transparent), transparent); }

.wn-description { margin: var(--cc-space-md) 0 var(--cc-space-xs); color: var(--cc-text); font-size: var(--cc-fs-md); line-height: 1.5; }

.wn-body {
  margin: var(--cc-space-sm) 0 0;
  color: var(--cc-text);
  font-size: var(--cc-fs-md);
  line-height: 1.55;
}
.wn-body :deep(h1),
.wn-body :deep(h2),
.wn-body :deep(h3) { font-size: var(--cc-fs-md); font-weight: 600; margin: 12px 0 4px; }
.wn-body :deep(p) { margin: 6px 0; }
.wn-body :deep(ul),
.wn-body :deep(ol) { margin: 6px 0; padding-left: 20px; }
.wn-body :deep(li) { margin: 2px 0; }
.wn-body :deep(a) { color: var(--cc-accent); }
.wn-body :deep(code) {
  font-family: var(--cc-mono);
  font-size: 0.9em;
  background: var(--cc-surface-1);
  padding: 0 4px;
  border-radius: var(--cc-radius-xs);
}
.wn-body :deep(pre) {
  background: var(--cc-surface-1);
  padding: var(--cc-space-sm) var(--cc-space-md);
  border-radius: var(--cc-radius-sm);
  overflow-x: auto;
}

.wn-steps { margin-top: var(--cc-space-md); }
.wn-steps-label { margin-bottom: var(--cc-space-2xs); }
.wn-steps ol { margin: 0; padding-left: 20px; color: var(--cc-text); font-size: var(--cc-fs-md); line-height: 1.55; }

.wn-foot {
  display: flex;
  align-items: center;
  gap: var(--cc-space-md);
  margin-top: var(--cc-space-md);
  padding-top: var(--cc-space-sm);
  border-top: 1px solid var(--cc-border);
}
.wn-link {
  text-decoration: none;
  display: inline-flex;
  align-items: center;
  gap: var(--cc-space-2xs);
}
.wn-link:hover { color: var(--cc-accent); }
.wn-link .pi { font-size: 0.85em; }
.wn-link-right { margin-left: auto; }
</style>
