import { describe, it, expect } from 'vitest'
import { styleBlocks, cssRules } from './cssScenarios'

// Claude's ✦ (`pi-sparkles`) on Claude's work is teal (`--cc-kiwi`): style.css reserves that hue for
// "AI is involved" (docs/todo/KIWI_PLAN.md → Decision 2). Two ways it went wrong:
//  - the ✦ had no class of its own and took its parent's dim colour (a section's "Claude proposes"
//    line), so the same mark was grey there and teal everywhere else;
//  - the teal went on a class the ✦ SHARES with other icons (the Blackboard list's thumbtack, book
//    and list-check), so entries that are not Claude's work looked AI-marked.
const SOURCES = import.meta.glob('/src/**/*.vue', {
  query: '?raw', import: 'default', eager: true,
}) as Record<string, string>

const KIWI = /(?:^|[;\s{])color:\s*var\(--cc-kiwi\)/

/** The SFCs whose ✦ marks something Claude made or proposed. */
const CLAUDE_MARKS = [
  '/src/components/blackboard/SectionVerdict.vue',
  '/src/modules/BlackboardModule.vue',
  '/src/components/canvas/CanvasPanel.vue',
  '/src/components/canvas/PopulationManager.vue',
  '/src/components/viewerWindow/VwScratchLayerChip.vue',
]

/** Static class lists of every `<i>` in the template. */
function iconClasses(text: string): string[][] {
  const tpl = text.replace(/<style[\s\S]*?<\/style>/g, '').replace(/<script[\s\S]*?<\/script>/g, '')
  return [...tpl.matchAll(/<i\b[^>]*?\sclass="([^"]*)"/g)].map(m => m[1].split(/\s+/).filter(Boolean))
}

/** Classes whose own single-class rule sets the text colour to teal. */
function kiwiClasses(text: string): Set<string> {
  const out = new Set<string>()
  for (const r of styleBlocks(text).flatMap(b => cssRules(b))) {
    if (!KIWI.test(r.body)) continue
    for (const sel of r.selector.split(',')) {
      const m = /^\.([\w-]+)$/.exec(sel.trim())
      if (m) out.add(m[1])
    }
  }
  return out
}

describe("Claude's ✦ is teal, and only it", () => {
  it('found the sources', () => {
    for (const p of CLAUDE_MARKS) expect(SOURCES[p], p).toBeTruthy()
  })

  it('every ✦ in a Claude-mark SFC carries a class of its own coloured --cc-kiwi', () => {
    const bad: string[] = []
    for (const p of CLAUDE_MARKS) {
      const kiwi = kiwiClasses(SOURCES[p])
      for (const cls of iconClasses(SOURCES[p])) {
        if (cls.includes('pi-sparkles') && !cls.some(c => kiwi.has(c))) bad.push(`${p}: ${cls.join(' ')}`)
      }
    }
    expect(bad).toEqual([])
  })

  it('a teal icon class is not shared between a ✦ and an icon that is not one', () => {
    const bad: string[] = []
    for (const [p, text] of Object.entries(SOURCES)) {
      const kiwi = kiwiClasses(text)
      if (!kiwi.size) continue
      const icons = iconClasses(text)
      for (const k of kiwi) {
        const on = icons.filter(cls => cls.includes(k))
        if (on.some(cls => cls.includes('pi-sparkles')) && on.some(cls => !cls.includes('pi-sparkles')))
          bad.push(`${p}: .${k} is on ${on.map(cls => cls.find(c => c.startsWith('pi-') && c !== 'pi-spin')).join(', ')}`)
      }
    }
    expect(bad).toEqual([])
  })
})
