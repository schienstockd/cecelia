<!--
  A page's or a function's maturity, and "Something wrong?" beside it — ONE look for both, so a picked
  function reads the same as the page it runs on (docs/todo/FEATURE_MATURITY_PLAN.md → P2).

    any tier                     its dot alone (`ComingSoonBadge tier dot`, `chipDot`'s colour per tier;
                                 the tooltip names it), opens the map row — Beta gets one too, so an
                                 unmarked page never reads as "fine"
    beside it                    "Something wrong?" (`ReportProblemButton`)
    `maturity` null              nothing — exempt (no scientific result), no row to open

  Hosts: TaskRunner's Function heading (`taskMaturity`), with the report; the open page's row in the
  sidebar's page list (`AppSidebar`, `pageMaturity`), dot only (`noReport`: the row is too narrow, and
  the maturity dialog the dot opens has "Something wrong?" per row). Flow rail rows carry none: their
  dot is progress, and two dots on one row read as one.
  Which tier and which row: `utils/maturity.ts` (tested).

    <MaturityIndicator :maturity="pageMaturity(route.path)" :page="route.path" />
-->
<script setup lang="ts">
import ComingSoonBadge from './ComingSoonBadge.vue'
import ReportProblemButton from './ReportProblemButton.vue'
import type { MaturityRef } from '../utils/maturity'
import { tierTip } from '../lib/guides/tiers'
import { openMaturityRow } from '../lib/maturityOpen'

// `micro`: sized to sit inside a text row without making it taller (the sidebar's open-page row)
// `noReport`: the dot only (the sidebar) — the dialog it opens carries the report
defineProps<{ maturity: MaturityRef | null; page: string; micro?: boolean; noReport?: boolean }>()
</script>

<template>
  <span v-if="maturity" class="mi cc-row cc-row-tight">
    <button class="cc-btn cc-btn-bare" :class="micro ? 'cc-btn-micro' : 'cc-btn-dense'" @click="openMaturityRow(maturity.rowId)"
            v-tooltip.bottom="`${tierTip(maturity.tier)} — show why`">
      <ComingSoonBadge :tier="maturity.tier" dot />
    </button>
    <ReportProblemButton v-if="!noReport" :feature="maturity.title" :tier="maturity.tier" :page="page" :micro="micro" />
  </span>
</template>

<style scoped>
.mi { gap: 0.1rem; }
</style>
