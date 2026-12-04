import { describe, it, expect } from 'vitest'
import { ICON_LEGEND, filterIconLegend } from './iconLegend'
import { COLOR_LEGEND, filterColorLegend } from './colorLegend'

// The two glossary dialogs' searches answer like every other list search (`textQuery.matchesQuery`):
// each word must be in the name or the meaning, not the whole query as one phrase in one field.

describe('filterIconLegend', () => {
  const glyphs = (q: string) => filterIconLegend(q).flatMap(f => f.icons.map(i => i.icon))

  it('a blank query shows the whole legend', () => {
    expect(filterIconLegend('  ')).toBe(ICON_LEGEND)
  })
  it('matches words across the name and the meaning, in any order and case', () => {
    expect(glyphs('trash delete')).toContain('pi-trash')
    expect(glyphs('DELETE   trash')).toContain('pi-trash')
    expect(glyphs('hidden eye-slash')).toContain('pi-eye-slash')
  })
  it('every word must match, and an emptied family is dropped', () => {
    expect(glyphs('trash zzqx')).toEqual([])
    expect(filterIconLegend('zzqx')).toEqual([])
    expect(filterIconLegend('trash delete').every(f => f.icons.length > 0)).toBe(true)
  })
})

describe('filterColorLegend', () => {
  const tokens = (q: string) => filterColorLegend(q).flatMap(f => f.entries.map(e => e.token))

  it('a blank query shows the whole legend', () => {
    expect(filterColorLegend('  ')).toBe(COLOR_LEGEND)
  })
  it('matches words across the token and the meaning, in any order and case', () => {
    expect(tokens('sev-warn warning')).toContain('--cc-sev-warn')
    expect(tokens('WARNING  sev-warn')).toContain('--cc-sev-warn')
    expect(tokens('hud-fail error')).toContain('--cc-hud-fail')
  })
  it('every word must match, and an emptied family is dropped', () => {
    expect(tokens('sev-warn zzqx')).toEqual([])
    expect(filterColorLegend('zzqx')).toEqual([])
    expect(filterColorLegend('sev-warn warning').every(f => f.entries.length > 0)).toBe(true)
  })
})
