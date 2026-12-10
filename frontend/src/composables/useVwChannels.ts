// The viewer window's channels: per-channel colour, contrast window (with Reset / Auto and the
// slider ceiling), visibility, one-at-a-time mode, the channel lens set, and compact cards
// (docs/todo/VIEWER_SPLIT_PLAN.md, S1).
//
// The window keeps owning `meta` and `seenMax` (the render core reads and writes them); this takes them
// as refs and the rest as getters, so nothing here holds a second copy — the `useVwPlayback` pattern.
import { ref, computed, watch, shallowRef, type Ref } from 'vue'
import { useSettingsStore } from '../stores/settings'
import { profileStorage } from '../utils/profileStorage'
import { bulkTurnsOn } from '../utils/tableSelection'
import { soloVisibility, stepChannel } from '../utils/viewer/channelSolo'
import { nextAllCompact, defaultCompact } from '../utils/viewer/channelCards'
import { distinctChannelHexes } from '../utils/viewerColormap'
import {
  contrastFromSlab, slabView, contrastCeiling, stridedSamples, lutFromHex, MAX_CHANNELS,
  type ViewerMeta,
} from '../utils/volumeViewer'

export interface VwChannelsDeps {
  meta: Ref<ViewerMeta | null>
  /** per-channel max seen across loaded frames — the render core grows it */
  seenMax: Ref<number[]>
  imageUid: string
  nChannels: () => number
  /** the renderers that are up (volume, tile); each gets the channels on every change */
  renderers: () => ({ setChannels(chs: ViewerMeta['channels']): void } | null)[]
  redraw: () => void
  /** the overview thumbnail follows the main view's LUT and contrast */
  renderOverview: () => void
}

export function useVwChannels(d: VwChannelsDeps) {
  const { meta, seenMax, imageUid } = d
  const settings = useSettingsStore()
  const nChannels = computed(d.nChannels)

  /**
   * Per-channel monotone ceiling of `ch.hi` values the user (or Reset) has actually asked for.
   *
   * Why it exists: the slider's `max` used to be `max(chMax, ch.hi, 1)`. When `hi > chMax` — the
   * usual state right after "Reset to full bit range", which sets `hi = dtypeMax` on data whose
   * `seenMax` is a fraction of that — every drag of `hi` downward pulled the slider's ceiling down
   * with it, so the handle appeared pinned at the right edge and the whole travel range collapsed
   * under the pointer, with no way to drag `hi` back up.
   *
   * `hiCeiling` grows monotonically to include every `ch.hi` ever set — via slider drag, Reset, or
   * a restored autosave — so the slider max never shrinks under a value the user has seen. Auto is
   * the ONE deliberate exception: it explicitly shrinks the ceiling back to `autoWin.max` (via
   * `shrinkHiCeilingToAuto`) because Auto's semantics are "put me at a smart window on the data",
   * pair to Reset's "put me at the raw sensor range". Reset to meta change (with `seenMax`) so a
   * fresh image doesn't inherit the previous one's range.
   */
  const hiCeiling = ref<number[]>([])
  const chMax = computed(() =>
    seenMax.value.map(v => contrastCeiling(v, meta.value?.bytesPerVoxel ?? 2)))
  /** Per-channel percentile window of the first timepoint loaded, behind the "Auto" button. Taken ONCE
   *  per image, like the server's: recomputed per timepoint, playback flickers as the window chases each
   *  frame's own distribution (WEB_VIEWER_PLAN.md decision 5). */
  const autoWin = ref<({ lo: number; hi: number; max: number } | undefined)[]>([])
  /** Stash of the LAST fetch's raw per-channel buffers + the row length + bytes-per-voxel needed to
   *  interpret them. Kept so `viewerAutoContrastPercent` can recompute `autoWin` in place without
   *  waiting for the next scrub — the reason the previous "just clear it" approach silently no-op'd
   *  the Auto button. `shallowRef` because the elements are big ArrayBuffers
   *  we never mutate, only replace whole. */
  const lastFetchedBufs = shallowRef<(ArrayBuffer | undefined)[] | null>(null)
  const lastFetchedRowLen = ref(1)
  const lastFetchedBpv = ref(2)
  /** Per-channel strided subsample of the last-fetched slab, drawn as the histogram behind each
   *  contrast slider's rail. `shallowRef` because the elements are big typed arrays we never mutate.
   *  Populated in the same place as `lastFetchedBufs` so the histogram lands the moment the pixels
   *  do; null while nothing has landed yet (brick renderer path never populates — see the
   *  `setOnBrickLoaded` callback, which only sees per-channel maxima, not the pixels). */
  const channelSamples = shallowRef<((Uint16Array | Uint8Array) | undefined)[] | null>(null)
  /** `bufs` may have holes — a tile fetch brings only the visible channels. A hole keeps the channel's
   *  previous buffer when it has the same row length (same geometry), so a hidden channel's histogram
   *  survives the next tile; otherwise it stays empty until that channel is fetched. */
  function stashForAutoRecompute(bufs: readonly (ArrayBuffer | undefined)[], rowLength: number, bpv: number) {
    const prev = lastFetchedRowLen.value === rowLength && lastFetchedBpv.value === bpv
      ? lastFetchedBufs.value : null
    const merged = Array.from({ length: Math.max(bufs.length, prev?.length ?? 0) },
                              (_, c) => bufs[c] ?? prev?.[c])
    lastFetchedBufs.value = merged
    lastFetchedRowLen.value = rowLength
    lastFetchedBpv.value = bpv
    channelSamples.value = merged.map(b => (b ? stridedSamples(slabView(b, bpv), rowLength) : undefined))
  }
  function recomputeAutoWin() {
    const bufs = lastFetchedBufs.value
    if (!bufs) { autoWin.value = []; return }
    autoWin.value = bufs.map(b => (b
      ? contrastFromSlab(slabView(b, lastFetchedBpv.value), lastFetchedRowLen.value,
                         undefined, settings.viewerAutoContrastPercent)
      : undefined))
  }
  /** The channels' `lo`/`hi` as the SERVER shipped them (autosaved or first-load percentile) — the
   *  reset target. Snapshot once at meta load; a drag on the slider only changes the live values, so
   *  restoring these gets the user back to a picture they know worked. */
  const initialContrast = ref<{ lo: number; hi: number }[]>([])
  /** Same snapshot for the per-channel LUT (the colour), so the "Distinct colours" toggle can be
   *  turned OFF and put every channel back to the server default. Deep-copied — the toggle mutates
   *  `channels[c].lut` in place. */
  const initialLUTs = ref<number[][][]>([])
  /**
   * Assign each channel its `distinctChannelHexes` hue (utils/viewerColormap.ts — the house `distinctColors`
   *  golden-angle helper, as hex; the movie picker reads the same list). Same idiom as `randomcoloR::distinctColorPalette`
   *  in the old R viewer. Toggle off restores the server-shipped colours.
   *
   * A preference (`settings.viewerDistinctColours`, default ON), so a fresh image opens in distinct hues —
   *  `loadVersion` applies it before the first frame. Saved view state still wins for a colour the user
   *  PICKED; see `isToggleChannelHex` (utils/viewerProps.ts).
   */
  const distinctChannelColours = computed({
    get: () => settings.viewerDistinctColours,
    set: (on: boolean) => { settings.viewerDistinctColours = on },
  })
  function applyChannelColours(m: ViewerMeta, on: boolean) {
    if (on) {
      const nch = Math.min(m.nC, MAX_CHANNELS)
      distinctChannelHexes(nch).forEach((hex, c) => { m.channels[c].lut = lutFromHex(hex) })
    } else {
      m.channels.forEach((ch, c) => {
        const init = initialLUTs.value[c]
        if (init) ch.lut = init.map(stop => [...stop])
      })
    }
  }
  watch(distinctChannelColours, on => {
    const m = meta.value
    if (!m) return
    applyChannelColours(m, on)
    pushChannels()
  })

  /** A contrast window edit from the Channels section. */
  function setChannelRange(c: number, lo: number, hi: number) {
    const ch = meta.value?.channels[c]
    if (!ch) return
    ch.lo = lo; ch.hi = hi
    pushChannels()
  }
  /**
   * Channel colour, through the shared `ColourPicker` — the pop manager's design (a swatch you click,
   * not a labelled dropdown; `SwatchSelect` spells the option out in text and had squeezed the channel
   * names to one character each) with the CHANNEL colours rather than the population palette. Both halves
   * are the call (2026-08-24): the house palette is tuned for telling populations apart on a plot,
   * whereas these are the colormaps a channel is actually rendered in, and the batch-movie panel already
   * offers exactly this set.
   *
   * A picked colour becomes a two-stop black→colour LUT, which is EXACT for a channel: `image_render.jl`
   * verified every channel colormap is a linear ramp from black. It is a SESSION-LOCAL override — the
   * server still ships the real stops on load (`resolved_display_specs`, which handles the perceptual maps
   * a two-stop ramp cannot).
   */
  function setChannelColour(c: number, hex: string) {
    const m = meta.value
    if (!m) return
    m.channels[c].lut = lutFromHex(hex)
    pushChannels()
  }


  function pushChannels() {
    const m = meta.value
    if (!m) return
    for (const r of d.renderers()) r?.setChannels(m.channels)
    d.redraw()
    // Same LUT + contrast on the thumbnail so it moves with the main view — a background image the
    // main viewer disagrees with reads as broken.
    d.renderOverview()
  }

  /** Flip every channel's visibility in one go — a 24-channel image would otherwise want 23 toggle
   *  clicks to hide-then-solo a marker. */
  function setAllChannels(visible: boolean) {
    const m = meta.value
    if (!m) return
    // "All on" is an explicit ask for more than one channel, so it ends one-at-a-time mode.
    if (visible) soloChannel.value = false
    for (const ch of m.channels) ch.visible = visible
    pushChannels()
  }
  /** One-at-a-time mode: switching a channel ON switches every other one OFF, so stepping through
   *  markers is one click each instead of on-this-then-off-that. Turning the mode on keeps the first
   *  visible channel (or the first channel, if none is) and hides the rest. */
  const soloChannel = ref(false)
  /** Compact channel cards (name, colour, toggle — no histogram), so a 38-channel panel fits on screen.
   *  The section-wide mode starts from the channel count (`defaultCompact`); once the user picks one with
   *  the compact-all button it persists for THIS image. One-card flips are session-local. */
  const chCompactKey = `cc.vw.chCompact.${imageUid}`
  const storedCompact = profileStorage.getItem(chCompactKey)
  const channelsCompactPick = ref<boolean | null>(storedCompact === null ? null : storedCompact === 'true')
  const channelsCompact = computed(() => channelsCompactPick.value ?? defaultCompact(nChannels.value))
  const channelFlips = ref<Set<number>>(new Set())
  const allCardsCompact = computed(() => !nextAllCompact(channelsCompact.value, channelFlips.value, nChannels.value))
  function toggleAllCards() {
    const next = nextAllCompact(channelsCompact.value, channelFlips.value, nChannels.value)
    channelsCompactPick.value = next
    profileStorage.setItem(chCompactKey, String(next))
    channelFlips.value = new Set()
  }
  /** Put a channel in (or take it out of) the channel lens — its own set, independent of `visible`. */
  function setChannelLens(c: number, inLens: boolean) {
    const ch = meta.value?.channels[c]
    if (!ch) return
    ch.lens = inLens
    pushChannels()
  }
  /** Every shown channel in the lens, or none (the spotlight lens — `shaders/lens.wgsl`). */
  function setAllChannelsLens(inLens: boolean) {
    const m = meta.value
    if (!m) return
    for (const ch of m.channels.slice(0, MAX_CHANNELS)) ch.lens = inLens
    pushChannels()
  }
  function setChannelVisible(c: number, visible: boolean) {
    const m = meta.value
    if (!m) return
    if (visible && soloChannel.value) m.channels.forEach((ch, i) => { ch.visible = i === c })
    else m.channels[c].visible = visible
    pushChannels()
  }
  function applySolo(m: ViewerMeta, keep = m.channels.findIndex(ch => ch.visible)) {
    if (!soloChannel.value) return
    const vis = soloVisibility(m.channels.length, keep)
    m.channels.forEach((ch, i) => { ch.visible = vis[i] })
  }
  /** Step the shown channel up/down the list (wraps) — the canvas chip's arrows and ↑/↓. */
  function stepSolo(dir: 1 | -1) {
    const m = meta.value
    if (!m) return
    const next = stepChannel(m.channels.findIndex(ch => ch.visible), dir, Math.min(m.channels.length, MAX_CHANNELS))
    if (next >= 0) setChannelVisible(next, true)
  }
  /** Index of the channel on screen in one-at-a-time mode, for the canvas chip; -1 when none is. */
  const soloIndex = computed(() =>
    (meta.value?.channels.slice(0, MAX_CHANNELS) ?? []).findIndex(ch => ch.visible))
  watch(soloChannel, on => {
    const m = meta.value
    if (!on || !m) return
    applySolo(m)
    pushChannels()
  })
  /** True when every channel is on — the every-eye's lit state. Which way its next click goes from a
   *  mixed state is the user's preference (`bulkTurnsOn`), as for every other bulk toggle. */
  const allChannelsVisible = computed(() =>
    (meta.value?.channels ?? []).every(ch => ch.visible))
  const channelsTurnOn = computed(() => {
    const chs = meta.value?.channels ?? []
    return bulkTurnsOn(chs.filter(ch => ch.visible).length, chs.length, settings.bulkToggleClearsFirst)
  })

  /**
   * Reset a channel to the FULL bit range of the image — `[0, dtype_max]`. Deliberately not a
   * percentile / server-default restore: the semantics that make Reset useful is "put me back to
   * the raw sensor range so I can see what's actually there, unclipped". If a
   * user wants a smart window they hit Auto instead; Reset now can never LAND at Auto's numbers,
   * which was the redundancy that made both buttons look broken.
   */
  function dtypeMax(): number {
    return (meta.value?.bytesPerVoxel ?? 2) >= 2 ? 65535 : 255
  }
  function resetContrast(c: number) {
    const m = meta.value
    if (!m) return
    m.channels[c].lo = 0
    m.channels[c].hi = dtypeMax()
    pushChannels()
  }
  /** Reset every channel to the raw bit range in one click — master pair to the per-channel button. */
  function resetAllContrast() {
    const m = meta.value
    if (!m) return
    const hi = dtypeMax()
    for (let i = 0; i < m.channels.length; i++) {
      m.channels[i].lo = 0
      m.channels[i].hi = hi
    }
    pushChannels()
  }
  /** Auto-window a channel on the percentiles of the first frame/tile loaded — the ImageJ-style
   *  quick adjust. Feeds off `autoWin`, which is a one-shot per image (see `fetchTile` /
   *  `fetchTimepoint`) so consecutive presses land at the same place. Free — no refetch. */
  function autoContrast(c: number) {
    const w = autoWin.value[c], m = meta.value
    if (!w || !m) return
    m.channels[c].lo = w.lo
    m.channels[c].hi = w.hi
    shrinkHiCeilingToAuto(c, w.max)
    pushChannels()
  }
  function autoAllContrast() {
    const m = meta.value
    if (!m) return
    const next = hiCeiling.value.slice()
    autoWin.value.forEach((w, c) => {
      if (!w || !m.channels[c]) return
      m.channels[c].lo = w.lo
      m.channels[c].hi = w.hi
      next[c] = Math.max(w.max, 1)
    })
    hiCeiling.value = next
    pushChannels()
  }
  /**
   * Auto is the pair to Reset — Reset grows the slider ceiling to the raw dtype range, Auto shrinks
   * it back to a data-appropriate range. Without this, after a Reset the ceiling stays at
   * dtypeMax forever and Auto's tight window (typically hi < 1% of dtypeMax on sparse microscopy)
   * lives in the leftmost sliver of the slider with no way back.
   * The `hiCeiling` monotone-grow watch would immediately raise this to the new `hi` if the shrink
   * target were smaller — but `w.max` is `>= w.hi` by construction, so this settles as written.
   */
  function shrinkHiCeilingToAuto(c: number, wMax: number) {
    const next = hiCeiling.value.slice()
    next[c] = Math.max(wMax, 1)
    hiCeiling.value = next
  }

  // The top-percentile knob for Auto is a fetch-time computation. On change, recompute IN PLACE
  // from the last-fetched buffers so pressing Auto right after picking a chip lands at the new
  // percentile — the earlier "just clear it" approach silently no-op'd the button until the next
  // scrub.
  watch(() => settings.viewerAutoContrastPercent, () => { recomputeAutoWin() })

  // Grow `hiCeiling` from every `ch.hi` we see — see the ref's docstring. All hi-writing paths
  // (slider drag, Reset, Auto, autosave restore, undo) flow through `ch.hi = …`, so a single
  // watch catches them and callers don't need to remember to grow the ceiling themselves.
  watch(() => meta.value?.channels.map(c => c.hi) ?? [], his => {
    if (his.length === 0) return
    const cur = hiCeiling.value
    let changed = cur.length !== his.length
    const next = new Array<number>(his.length)
    for (let c = 0; c < his.length; c++) {
      const nv = Math.max(cur[c] ?? 0, his[c] ?? 0)
      next[c] = nv
      if (nv !== cur[c]) changed = true
    }
    if (changed) hiCeiling.value = next
  }, { immediate: true })

  return {
    hiCeiling,
    chMax,
    autoWin,
    lastFetchedBufs,
    channelSamples,
    stashForAutoRecompute,
    initialContrast,
    initialLUTs,
    distinctChannelColours,
    applyChannelColours,
    setChannelRange,
    setChannelColour,
    pushChannels,
    setAllChannels,
    soloChannel,
    channelsCompact,
    channelFlips,
    allCardsCompact,
    toggleAllCards,
    setChannelLens,
    setAllChannelsLens,
    setChannelVisible,
    applySolo,
    stepSolo,
    soloIndex,
    allChannelsVisible,
    channelsTurnOn,
    resetContrast,
    resetAllContrast,
    autoContrast,
    autoAllContrast,
  }
}
