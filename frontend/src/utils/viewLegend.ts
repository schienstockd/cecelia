// The shared "view legend" model — the backbone for describing what a viewer view shows, as
// colour swatches: image channels (by colormap), populations, and a categorical colour-by. One model
// feeds every legend: the analysis-board image strip, the animation page, and (later) movie overlays.
// Pure + unit-tested; the presentational <ViewLegend> component renders a LegendSection[].
// See docs/todo/ANIMATION_PLAN.md (Phase C — the legend derives from the view snapshot).
import { channelColourHex } from './viewerColormap'
import { channelHexFrom } from './viewerProps'
import { fmtCompact } from './compactNumber'

/** `colour` null = no swatch (tracks coloured by track id / speed: no one colour is true). */
export interface LegendItem { label: string; colour: string | null }
/** A continuous colour-by: the house ramp over `extent`, ticked at its ends (no swatches to list). */
export interface LegendRamp { extent: [number, number]; ticks: { pos: number; label: string }[] }
export interface LegendSection { title: string; items: LegendItem[]; ramp?: LegendRamp }

/**
 * Channel legend from a view snapshot's viewer layers: visible layers whose colormap is a single-hue
 * channel colour (continuous maps / labels / tracks return no colour and are skipped). Ported from
 * `ImageStripView.legendFor` so the strip and everything else derive channels the same way.
 */
export function channelLegend(
  layers: Record<string, { colormap?: string; visible?: boolean }> | undefined | null,
): LegendItem[] {
  const out: LegendItem[] = []
  for (const [name, l] of Object.entries(layers ?? {})) {
    if (l?.visible === false) continue
    const colour = channelColourHex(l?.colormap)
    if (colour) out.push({ label: name, colour })
  }
  return out
}

/**
 * Assemble the non-empty legend sections in a stable order (channels → populations → colour-by) for
 * `<ViewLegend>`. Empty groups are dropped so a legend never shows a bare heading.
 */
export function viewLegendSections(parts: {
  channels?: LegendItem[]
  populations?: LegendItem[]
  colourBy?: LegendItem[]
}): LegendSection[] {
  const sections: LegendSection[] = []
  if (parts.channels?.length)    sections.push({ title: 'Channels', items: parts.channels })
  if (parts.populations?.length) sections.push({ title: 'Populations', items: parts.populations })
  if (parts.colourBy?.length)    sections.push({ title: 'Colour by', items: parts.colourBy })
  return sections
}

/**
 * The channel key a saved viewer still carries: each visible channel by name in its LUT colour, so a
 * figure built from the PNG names what each colour is (QUAREP-LiMi image checklist, Minimal: channel
 * annotation visible — Schmied et al. 2024, doi:10.1038/s41592-023-01987-9).
 */
export function stillChannelKey(channels: { name: string; visible: boolean; lut: number[][] }[] | undefined | null): LegendSection[] {
  const items = (channels ?? []).filter(c => c.visible)
    .map(c => ({ label: c.name, colour: channelHexFrom(c.lut) || null }))
  return viewLegendSections({ channels: items })
}

/**
 * A continuous colour-by as a colour-bar section: the ramp over the range the overlays were shaded on
 * (the server's `colourBy.range`), with its two ends labelled. `null` without a finite range.
 */
export function rampSection(title: string, range: readonly number[] | null | undefined): LegendSection | null {
  if (!range || range.length !== 2 || !range.every(Number.isFinite)) return null
  const [lo, hi] = range as [number, number]
  const label = (n: number) => fmtCompact(Math.abs(n) >= 1000 ? Math.round(n) : Number(n.toPrecision(3)))
  const ticks = lo === hi ? [{ pos: lo, label: label(lo) }] : [{ pos: lo, label: label(lo) }, { pos: hi, label: label(hi) }]
  return { title, items: [], ramp: { extent: [lo, hi], ticks } }
}
