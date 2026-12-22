import { describe, it, expect } from 'vitest'
import {
  styleBlocks, cssRules, scenarioFor, findReimplementedScenarios, findRawValues, findRawSpacing,
  findHandRolledIconButtons, findColourLiterals, findScriptColourLiterals, findRestatedInputBase, inputBase, findCoveredSelectArrows,
  findScopedUtilityOverride, utilityRules, SCENARIO_HINT, findShadowedUtilities, findDeepFillOverrides,
  findBoxedPanelSections,
} from './cssScenarios'

describe('styleBlocks', () => {
  it('extracts every style block of an SFC, and passes plain CSS through', () => {
    expect(styleBlocks('<template>x</template><style scoped>.a{}</style>')).toEqual(['.a{}'])
    expect(styleBlocks('<style>.a{}</style><style scoped>.b{}</style>')).toEqual(['.a{}', '.b{}'])
    expect(styleBlocks('.plain { color: red }')).toEqual(['.plain { color: red }'])
  })
})

describe('cssRules', () => {
  it('splits selectors from bodies', () => {
    expect(cssRules('.a { color: red; } .b, .c { top: 0 }')).toEqual([
      { selector: '.a', body: ' color: red; ' },
      { selector: '.b, .c', body: ' top: 0 ' },
    ])
  })

  it('does not let a comment leak into the next selector', () => {
    expect(cssRules('/* note */ .a { top: 0 }').map(r => r.selector)).toEqual(['.a'])
  })

  it('descends into at-rules instead of treating them as one rule', () => {
    expect(cssRules('@media (max-width: 5px) { .a { top: 0 } }').map(r => r.selector)).toEqual(['.a'])
  })
})

describe('scenarioFor', () => {
  const of = (selector: string, body: string) => scenarioFor({ selector, body })

  it('names the canonical utility a rule re-implements', () => {
    expect(of('.x-hint', 'color: var(--cc-text-dim); font-size: 0.7rem;')).toBe('muted')
    expect(of('.x-empty', 'color: var(--cc-text-dim); padding: 1rem;')).toBe('empty')
    expect(of('.x-head', 'text-transform: uppercase; letter-spacing: 0.06em; color: var(--cc-text-dim);'))
      .toBe('eyebrow')
  })

  it('names a hand-drawn status dot, whatever it is called', () => {
    expect(of('.lvl-dot', 'width: 6px; height: 6px; border-radius: var(--cc-radius-pill);')).toBe('dot')
    expect(of('.svc-pill .dot', 'width: 7px; height: 7px; border-radius: 50%; background: red')).toBe('dot')
    expect(of('.pt-out', 'width: 4px; height: 4px; border-radius: 50%')).toBeNull()      // a plot mark
    expect(of('.node', 'width: 34px; height: 34px; border-radius: 50%')).toBeNull()      // a node
    expect(of('.box', 'width: 7px; height: 7px')).toBeNull()                             // not round
    expect(of('.vw-dot', 'flex: none; width: 0.4rem; height: 0.4rem; border-radius: var(--cc-radius-pill)'))
      .toBe('dot')                                                                       // rem-sized
    expect(of('.cl-dot', 'width: 0.55rem; height: 0.55rem; border-radius: var(--cc-radius-pill)'))
      .toBeNull()                                                                        // a legend swatch
    expect(of('.spinner', 'width: 8px; height: 8px; border-radius: 50%; animation: spin 1s linear infinite'))
      .toBeNull()                                                                        // a spinner
  })

  it('names a hand-rolled wrapping control row', () => {
    expect(of('.x-bar', 'display: flex; align-items: center; flex-wrap: wrap; gap: 8px;')).toBe('row')
    // a toolbar's own chrome is not disqualifying — only the LAYOUT half moves to the utility
    expect(of('.x-bar', 'display: flex; align-items: center; flex-wrap: wrap; gap: 8px; padding: 6px; background: #000;'))
      .toBe('row')
  })

  // The three exclusions are not hypothetical: each is a real rule that was inspected and left alone
  // (`.log-entry`, `.tab-bar`, `.mp-head`). Requiring all four declarations is what lets the ratchet
  // stay an exact empty list instead of growing an allow-list.
  it('leaves rows that are a different scenario alone', () => {
    expect(of('.x-log', 'display: flex; align-items: baseline; flex-wrap: wrap; gap: 0.5rem;')).toBeNull()
    expect(of('.x-tabs', 'display: flex; align-items: stretch; flex-wrap: wrap; gap: 2px;')).toBeNull()
    expect(of('.x-head', 'display: flex; align-items: flex-start; flex-wrap: wrap; gap: 1rem; justify-content: space-between;'))
      .toBeNull()
    expect(of('.x-plain', 'display: flex; align-items: center; gap: 8px;')).toBeNull()   // never wraps
    expect(of('.x-solo', 'display: flex; align-items: center; flex-wrap: wrap;')).toBeNull()   // no items
  })

  // `row-gap`/`column-gap` longhand and `grid-gap` must not be mistaken for the shorthand this keys on.
  it('does not fire on a gap-like property name', () => {
    expect(of('.x', 'display: flex; align-items: center; flex-wrap: wrap; row-gap: 4px;')).toBeNull()
  })

  it('ignores rules that already take colour from a utility', () => {
    expect(of('.x-hint', 'font-size: var(--cc-fs-xs); font-style: italic;')).toBeNull()
    expect(of('.x-empty p', 'margin: 0; font-size: 0.8rem;')).toBeNull()
  })

  // Using the scale tokens is necessary but not sufficient: this rule is still `.cc-muted` longhand.
  it('still flags a re-declaration built from tokens', () => {
    expect(of('.x', 'color: var(--cc-text-dim); font-size: var(--cc-fs-sm);')).toBe('muted')
  })

  // A dim colour + a size also describes every ghost/icon button, whose canonical form is
  // `.cc-btn-ghost` rather than `.cc-muted`. Flagging those would send readers to the wrong utility.
  it('does not flag controls', () => {
    expect(of('.x-btn', 'color: var(--cc-text-dim); font-size: 0.7rem;')).toBeNull()
    expect(of('.x-thing', 'color: var(--cc-text-dim); font-size: 0.7rem; cursor: pointer;')).toBeNull()
    expect(of('.x-thing', 'color: var(--cc-text-dim); font-size: 0.7rem; background: #000;')).toBeNull()
  })

  // On an <i>, `font-size` is the GLYPH size, not a step on the text scale — so a dim icon is not
  // muted text, and there is no utility to send it to.
  it('does not flag an icon', () => {
    expect(of('.expand-icon', 'color: var(--cc-text-dim); font-size: var(--cc-fs-2xs);')).toBeNull()
    expect(of('.search-wrap .pi-search', 'color: var(--cc-text-dim); font-size: var(--cc-fs-sm);')).toBeNull()
  })

  // Nothing in the CSS separates a hint from a readout that never got `tabular-nums`, so the hint
  // names both rather than talking a migrator out of the tabular figures.
  it('offers .cc-readout alongside .cc-muted, because the matcher cannot tell them apart', () => {
    expect(SCENARIO_HINT.muted).toContain('.cc-readout')
  })
})

describe('findScopedUtilityOverride', () => {
  const utils = { 'cc-muted': new Set(['color', 'font-size']) }
  const find = (css: string) =>
    findScopedUtilityOverride([{ path: 'x.vue', text: `<style scoped>${css}</style>` }], utils)
      .map(r => `${r.selector} | ${r.decl}`)

  it('flags a scoped rule re-declaring the global utility', () => {
    expect(find('.cc-muted { color: var(--cc-text-dim); font-size: var(--cc-fs-sm) }'))
      .toEqual(['.cc-muted | color: var(--cc-text-dim)', '.cc-muted | font-size: var(--cc-fs-sm)'])
  })

  // docs/UI.md explicitly asks sites to compose the utility and add their own layout, so all three of
  // these have to stay legal or the check would forbid the documented pattern.
  it('allows per-site layout, descendants, and a modifier compound', () => {
    expect(find('.cc-muted { margin-top: 0.3rem; flex: 1 }')).toEqual([])
    expect(find('.panel .cc-muted { color: var(--cc-text-dim) }')).toEqual([])
    expect(find('.cc-btn-bare.viewer-green { color: var(--cc-text-dim) }')).toEqual([])
  })

  it('reads each selector in a comma list on its own', () => {
    expect(find('.lm-name, .cc-muted { font-size: var(--cc-fs-sm) }'))
      .toEqual(['.cc-muted | font-size: var(--cc-fs-sm)'])
  })
})

describe('utilityRules', () => {
  it('indexes bare .cc-* rules only — a compound is not a utility declaration', () => {
    const u = utilityRules('.cc-muted { color: red; font-size: 1px } .cc-btn.on { outline: 0 }')
    expect([...u['cc-muted']]).toEqual(['color', 'font-size'])
    expect(u['cc-btn']).toBeUndefined()
  })
})

describe('findColourLiterals', () => {
  const find = (text: string, path = 'x.vue') =>
    findColourLiterals([{ path, text }]).map(r => `${r.line}:${r.literal}`)

  it('flags hex, rgb/hsl and white/black in a style block, by line', () => {
    expect(find('<style scoped>\n.a { color: #a78bfa }\n.b { background: rgba(0, 0, 0, 0.5) }\n.c { fill: white }\n</style>'))
      .toEqual(['2:#a78bfa', '3:rgba(…)', '4:white'])
  })

  it('flags plain #fff too — white on a fill is --cc-on-solid, not a literal', () => {
    expect(find('<style>.a { color: #fff }</style>')).toEqual(['1:#fff'])
  })

  it('flags a hex fallback — the token is proven declared, so the fallback is dead', () => {
    expect(find('<style>.a { color: var(--cc-accent, #a855f7) }</style>')).toEqual(['1:#a855f7'])
  })

  it('passes tokens, color-mix over tokens, selectors and property names', () => {
    expect(find('<style>\n#app .white-space { white-space: nowrap; background: color-mix(in srgb, var(--cc-warn) 14%, transparent) }\n</style>'))
      .toEqual([])
  })

  it('reads a value continued on the next line, and ignores comments', () => {
    expect(find('<style>\n.a { text-shadow:\n  0 0 2px rgba(0,0,0,.9); }\n/* was #123456 */\n</style>')).toEqual(['3:rgba(…)'])
  })

  it('keeps a COLOUR-OK line, or the line under a marker-only comment', () => {
    expect(find('<style>\n.a { background: #fafaf7; /* COLOUR-OK: external paper */ }\n</style>')).toEqual([])
    expect(find('<style>\n/* COLOUR-OK: a data ramp */\n.r { background: linear-gradient(#ffffcc, #b10026) }\n.s { color: #111 }\n</style>'))
      .toEqual(['4:#111'])
  })

  it('checks inline style attributes in the template, not script code', () => {
    expect(find('<template><div :style="{ color: \'#111\' }" /></template>\n<script>const c = \'#222\'</script>'))
      .toEqual(['1:#111'])
  })

  it('lets style.css define tokens, but not use a literal in a rule', () => {
    expect(find(':root {\n  --cc-x: #123456;\n}\n.a { color: #654321 }', 'style.css')).toEqual(['4:#654321'])
  })
})

describe('findRestatedInputBase', () => {
  const base = { color: 'var(--cc-text)', border: '1px solid var(--cc-border)' }
  const find = (text: string) =>
    findRestatedInputBase([{ path: 'x.vue', text }], base).map(r => `${r.selector} | ${r.decl}`)

  it('flags a declaration equal to the base, and leaves a different value alone', () => {
    expect(find('<template><input class="a"></template><style>.a { color: var(--cc-text) }</style>'))
      .toEqual(['.a | color: var(--cc-text)'])
    expect(find('<template><input class="a"></template><style>.a { color: var(--cc-accent) }</style>'))
      .toEqual([])
  })

  // `\b(select)\b` matches inside `.chip-select` — a hyphen is a word boundary. That swept a chip
  // wrapper and a plain button into the first run of this check.
  it('does not mistake an element name inside a class name for the element', () => {
    expect(find('<style>.chip-select { color: var(--cc-text) }</style>')).toEqual([])
    expect(find('<style>.select-flagged-btn { color: var(--cc-text) }</style>')).toEqual([])
    expect(find('<style>select { color: var(--cc-text) }</style>')).toEqual(['select | color: var(--cc-text)'])
  })

  // The rule's SUBJECT is its last compound. A sibling/descendant of an input is not the input.
  it('judges the subject, not any part of the selector', () => {
    const t = '<template><input class="ci"></template><style>.ci:checked ~ .track { color: var(--cc-text) }</style>'
    expect(find(t)).toEqual([])
  })
})

describe('inputBase', () => {
  it('takes the resting rule only — folding in :focus would flag every focus rule in the app', () => {
    const css = `
      select, input[type="text"], textarea { color: var(--cc-text); background: var(--cc-surface-2); }
      select:focus, input[type="text"]:focus, textarea:focus { border-color: var(--cc-accent); }`
    const b = inputBase(css)
    expect(b['color']).toBe('var(--cc-text)')
    expect(b['border-color']).toBeUndefined()
  })
})

// ── Hand-rolled scenarios: an exact list, and it is down to one ───────────────────────────────────
//
// This was a per-file BASELINE of ~310 rules that "may shrink and must never grow", because migrating
// them all at once would have been a churn diff across 45 files. It is now empty except for one
// genuinely un-adoptable site, so the ratchet has become what it was always converging on: an exact
// list. That is a stronger bar — a count-based baseline silently permits swapping one violation for
// another within a file, and it stops meaning anything once it reaches zero.
//
// It is now EMPTY. The last survivor was `AnimationModule`'s `.tl-group .tl-rowhead`, exempted on the
// grounds that the base `.tl-rowhead` set both `color` and `font-size` so no global utility could win.
// That was true but it was the wrong conclusion: the base had no business owning either — the colour
// was redundant (nothing above the timeline dims) and the size belonged on the cells. Asking "why is
// this one different?" was enough to dissolve it. Treat a new entry here the same way: "the utility
// cannot apply" is usually a fact about the *base* rule, and the base rule is yours to change.
const ALLOWED_SCENARIOS: string[] = []

const RAW = import.meta.glob('/src/**/*.{vue,css}', {
  query: '?raw', import: 'default', eager: true,
}) as Record<string, string>

describe('hand-rolled UX scenarios', () => {
  it('do not exist — every one is migrated', () => {
    const sources = Object.entries(RAW)
      .filter(([path]) => path !== '/src/style.css')          // style.css DEFINES the utilities
      .map(([path, text]) => ({ path: path.replace('/src/', ''), text }))

    expect(sources.length).toBeGreaterThan(100)               // the glob resolved

    // Name the rule AND the utility it wants: a file and a count leave the next reader re-deriving
    // which rule moved and where it should go — by grep, which got a wrong number every time.
    const found = findReimplementedScenarios(sources)
      .map(h => `${h.path} :: ${h.scenario} :: ${h.selector}`)
    const extra = found.filter(f => !ALLOWED_SCENARIOS.includes(f))
      .map(f => `${f}  → use ${SCENARIO_HINT[findReimplementedScenarios(sources)
        .find(h => `${h.path} :: ${h.scenario} :: ${h.selector}` === f)!.scenario]}`)

    expect(extra).toEqual([])
    // Fails on improvement too: if the survivor is ever restructured, drop it from the list.
    expect(found.sort()).toEqual([...ALLOWED_SCENARIOS].sort())
  })
})

describe('scoped overrides of a global utility', () => {
  // The purest form of the thing this whole area exists to prevent, and it got past every other check:
  // `LegacyMigrateDialog` adopted `class="cc-muted"` in its template — correctly — and then carried a
  // byte-identical `.cc-muted { … }` in its scoped CSS, because the migration renamed the old `.lm-sub`
  // rule alongside the class instead of deleting it. Scoping adds `[data-v-…]`, so the copy outranks the
  // global and that one component silently stops tracking the utility.
  //
  // Must be EMPTY, with no allow-list: composition (`.panel .cc-muted`), per-site layout
  // (`.cc-muted { margin-top }`) and modifier compounds (`.cc-btn-bare.viewer-green`) are all legal by
  // construction, so anything this reports is the bug itself.
  it('never exist — compose the utility, add only layout', () => {
    const utils = utilityRules(RAW['/src/style.css'] ?? '')
    expect(Object.keys(utils).length).toBeGreaterThan(10)     // style.css resolved with its utilities

    const sources = Object.entries(RAW)
      .filter(([path]) => path !== '/src/style.css')           // style.css DECLARES them
      .map(([path, text]) => ({ path: path.replace('/src/', ''), text }))

    const found = findScopedUtilityOverride(sources, utils)
      .map(r => `${r.path} | ${r.selector} | ${r.decl}`)
    expect(found.sort()).toEqual([])
  })
})

describe('the shared size ladder', () => {
  // Two classes of equal specificity are decided by SOURCE ORDER, and `.cc-muted`, `.cc-empty`,
  // `.cc-readout` and `.cc-eyebrow` each set a font-size of their own. So `.cc-fs-*` only wins if it
  // is declared after all of them. The first cut of the collapse put the ladder above them: markup
  // right, class names right, and every `.cc-eyebrow .cc-fs-2xs` silently rendering at the eyebrow's
  // 11px. Nothing caught it — the classes were all present and correct, which is all the other checks
  // look at. Hence an explicit ordering assertion.
  it('is declared after every scenario that sets a font-size of its own', () => {
    const css = RAW['/src/style.css'] ?? ''
    const at = (sel: string) => {
      const i = css.search(new RegExp(`^\\${sel}\\s*\\{`, 'm'))
      expect(i, `${sel} not found in style.css`).toBeGreaterThan(-1)
      return i
    }
    const firstStep = at('.cc-fs-lg')
    for (const scenario of ['.cc-muted', '.cc-empty', '.cc-readout', '.cc-eyebrow']) {
      expect(at(scenario), `${scenario} must be declared BEFORE the .cc-fs-* ladder, or it wins the ` +
        'equal-specificity tie and the size modifier silently does nothing').toBeLessThan(firstStep)
    }
  })
})

describe('shadowed utilities', () => {
  // The failure mode that adopting a utility INTRODUCES. Scoped CSS weighs (0,2,0) with Vue's
  // [data-v-…]; a global utility weighs (0,1,0). So a scoped class that used to win a same-specificity
  // tie on source order starts winning outright — and the utility you just added does nothing.
  // `TaskList`'s log placeholder hit this during the migration that emptied the list above.
  //
  // An exact list: the check cannot distinguish a deliberate override from an accident, so each
  // survivor says which it is. All of these deliberately set a DIFFERENT value.
  // Only entries that CANNOT be expressed as a utility. Six of the nine that used to sit here could
  // be, and were carrying a reason that read as settled — "a tier down", "muted layout, danger
  // colour" — when each was a scenario the axis already had room for. A reason is not an exemption:
  //   - four size shadows became `.cc-muted` + the `.cc-fs-*` tier that was already there;
  //   - one was the SAME value as the utility's base, a pure no-op;
  //   - the error line became `.cc-muted-error`, the severity family's missing member (`-warn`
  //     shipped alone, so "this failed" was hand-rolled — once here as a scoped rule, and once in
  //     `SettingsModal` as an inline style, which this ratchet cannot see at all).
  // Before adding an entry, check the utility does not already exist, or is not one modifier away.
  const ALLOWED = [
    // Tick labels size off `--gate-font`, a per-panel CSS var driven by the vis Font size slider, so
    // there is no static tier to name — only the colour can come from the utility.
    'components/plots/GateScatterCell.vue | cc-muted shadowed by xtick-lbl on font-size',
    'components/plots/GateScatterCell.vue | cc-muted shadowed by ytick-lbl on font-size',
    // `color: inherit` on purpose — the label follows the section header's colour, which changes on
    // hover and when open, rather than sitting at the eyebrow's fixed dim.
    'components/CollapsibleSection.vue | cc-eyebrow shadowed by cs-label on color',
  ]

  it('are all deliberate — a utility that loses to its own element is a no-op', () => {
    const utils = utilityRules(RAW['/src/style.css'] ?? '')
    const sources = Object.entries(RAW)
      .filter(([path]) => path !== '/src/style.css')
      .map(([path, text]) => ({ path: path.replace('/src/', ''), text }))

    const found = findShadowedUtilities(sources, utils)
      .map(s => `${s.path} | ${s.utility} shadowed by ${s.by} on ${s.props.join(',')}`)
    expect(found.sort()).toEqual([...ALLOWED].sort())
  })
})

describe('icon-only buttons', () => {
  // 116 sites carried 60 distinct class names — but only TWO shapes and four size steps, so they are
  // all `.cc-btn` + `-bare`|`-ghost` + `-icon` now.
  //
  // The ten hand-rolled `.seg` buttons that used to sit here are gone: they were a joined button
  // STRIP, not a segmented select, so they became `.cc-btn-group` + ordinary `.cc-btn` children
  // rather than the `ChipSelect` swap the plan had prescribed (there was no value to v-model).
  //
  // What remains is two FULL-HEIGHT STRIP controls. In markup these look exactly like icon-only
  // buttons — one <i> and nothing else — but their rule sets a width and NO height, so they stretch
  // as a flex child to fill the panel edge / tab strip. `.cc-btn-icon`'s fixed square collapsed both
  // to a chip at the top. Markup alone cannot distinguish them, so they are exempt by name: a
  // <button> that stretches is not a square icon button.
  //
  // Pinned explicitly, path and all: deriving the allow-list from the findings would make the check
  // tautological, catching a new hand-rolled button only via the total count.
  const SEG_BUTTONS = [
    'components/CollapsiblePanel.vue | cc-panel-handle', // full-height side-panel collapse strip
    'components/CollapsiblePanel.vue | cc-panel-handle', // …its side="left" twin (tooltip side is a modifier)
    'components/canvas/TabbedCanvas.vue | tab-add',     // full-height "+" cell in the tab strip
    'components/WhatNewCard.vue | wn-nav wn-nav-prev',  // full-height left-edge tip-nav overlay
    'components/WhatNewCard.vue | wn-nav wn-nav-next',  // full-height right-edge tip-nav overlay
  ]

  it('are built from .cc-btn', () => {
    const sources = Object.entries(RAW).map(([path, text]) => ({ path: path.replace('/src/', ''), text }))
    const found = findHandRolledIconButtons(sources).map(b => `${b.path} | ${b.classAttr}`)
    expect(found.sort()).toEqual([...SEG_BUTTONS].sort())
  })
})

describe('colour literals', () => {
  // A colour scheme restyles what reads a token, and nothing else: each literal colour in component CSS
  // is a spot where a light scheme would leave the dark value behind (white text on white, a dark
  // shadow on paper). So component CSS is literal-free — chrome reads a --cc-* token, a colour that is
  // NOT the app's to theme (a data ramp, a figure ground) says so with `COLOUR-OK: <reason>`.
  // Tokens live in style.css — scheme-following ones (surfaces, ink, tints, wash, shadow) and fixed
  // ones (--cc-hud-*, --cc-paper*, --cc-on-solid). docs/UI.md → *Colour schemes*.
  //
  // An exact list, not a ratchet. The two files below are whole-file exemptions, each with its reason.
  const EXEMPT: Record<string, string> = {
    // a print sheet: black ink on white paper, by definition, in every scheme
    'components/AcquisitionCardSheet.vue': 'print',
  }

  it('are never written in component CSS — read a token, or mark the line COLOUR-OK', () => {
    const sources = Object.entries(RAW)
      .map(([path, text]) => ({ path: path.replace('/src/', ''), text }))
      .filter(({ path }) => (path.endsWith('.vue') || path.endsWith('.css'))
        && !EXEMPT[path])
    expect(sources.length).toBeGreaterThan(100)   // the glob resolved

    const found = findColourLiterals(sources).map(r => `${r.path}:${r.line} ${r.literal}`)
    expect(found).toEqual([])
  })
})

describe('HUD chips', () => {
  // A HUD chip is fixed dark (--cc-hud-bg) in every scheme, so its ink must be fixed too: --cc-sev-*
  // darken in light mode (#941328) and the viewer's error chip went unreadable on black. Severity on a
  // chip reads --cc-hud-fail / --cc-hud-warn.
  it('never colour with a scheme-following severity token', () => {
    const hits: string[] = []
    for (const [path, text] of Object.entries(RAW)) {
      const css = path.endsWith('.vue')
        ? [...text.matchAll(/<style[^>]*>([\s\S]*?)<\/style>/g)].map(m => m[1]).join('\n')
        : path.endsWith('.css') ? text : ''
      for (const [, sel, body] of css.matchAll(/([^{}]+)\{([^{}]*)\}/g)) {
        if (/hud-chip|status-chip/.test(sel) && /--cc-sev-/.test(body)) hits.push(`${path}: ${sel.trim()}`)
      }
    }
    expect(hits).toEqual([])
  })
})

describe('colour literals in script code', () => {
  // Canvas and SVG drawn from script can't read CSS, so the guard above can't see them. Chrome there
  // reads the scheme (`tokenColour`, an inline `var(--cc-*)`, `plotTheme`); a colour that is rightly
  // FIXED — export paper, a mark over the image, a data palette, a neutral fallback — is a named
  // constant in one of the homes below, never a literal at the call site. `COLOUR-OK: <reason>` marks
  // a computed colour (a ramp stop, a tint of a token). docs/UI.md → *Colour schemes*.
  const SCRIPT = import.meta.glob('/src/**/*.{ts,vue}', { query: '?raw', import: 'default', eager: true }) as Record<string, string>
  const HOMES: Record<string, string> = {
    'plots/fixedColours.ts':                 'paper, over-image, track tones, fallbacks',
    'plots/overlays.ts':                     'plot ink + ground (plotTheme)',
    'utils/viewerColormap.ts':               'channel LUT colours',
    'utils/overlayCompose.ts':               'the annotation palette',
    'utils/taskModule.ts':                   'module identity colours',
    'utils/landscape.ts':                    'landscape swatches, pinned to the server',
    'lib/colorLegend.ts':                    'the legend\'s ramp swatches',
  }

  it('finds quoted colours in scripts, not in templates, comments or COLOUR-OK lines', () => {
    const hits = findScriptColourLiterals([{ path: 'a.vue', text: [
      '<template><div style="color:#fff" /></template>', '<script setup lang="ts">',
      "const a = '#e8a33d'", '// const b = "#123456"', "const c = 'rgba(0,0,0,0.5)'",
      "const d = '#abcdef'   // COLOUR-OK: a data ramp", "const e = 'black'", "const f = 'blackbird'", '</script>',
    ].join('\n') }])
    expect(hits.map(h => h.literal)).toEqual(['#e8a33d', 'rgba(…)', 'black'])
  })

  it('live only in the colour homes — anywhere else, name a constant or read a token', () => {
    const sources = Object.entries(SCRIPT).filter(([p]) => !p.endsWith('.test.ts'))
      .map(([path, text]) => ({ path: path.replace('/src/', ''), text }))
    expect(sources.length).toBeGreaterThan(100)
    const stray = findScriptColourLiterals(sources).filter(h => !HOMES[h.path]).map(h => `${h.path}:${h.line} ${h.literal}`)
    expect(stray).toEqual([])
  })

  it('every home still holds colours (else drop it from the list)', () => {
    const sources = Object.keys(HOMES).map(path => ({ path, text: SCRIPT[`/src/${path}`] ?? '' }))
    const held = new Set(findScriptColourLiterals(sources).map(h => h.path))
    expect(Object.keys(HOMES).filter(p => !held.has(p))).toEqual([])
  })
})

describe('form controls', () => {
  // The input/select/textarea base is one size, and until the density steps existed there was
  // no way to make a control smaller except to write a class — at which point sites re-typed the base's
  // border/colour/background too. 67 such declarations across 19 files were removed; they were no-ops
  // by the cascade, so the removal is provably neutral.
  //
  // An exact list, not a ratchet: a value match makes a declaration redundant with ONE real exception —
  // re-stating the base defensively to beat a more specific rule, or because the class is shared with a
  // non-input element. Each survivor says which.
  const ALLOWED = [
    // .mono is on the REPL <input> and on plain <span>s. The span inherits body size, so
    // dropping this would push those spans up a tier. (`.field-input.mono` needs both classes and is
    // input-only, so that one was removed.)
    'components/SettingsModal.vue | .mono | font-size: var(--cc-fs-sm)',
  ]

  // `[type="text"]` matches the ATTRIBUTE, not the field: a bare `<input v-model>` has no type, is a
  // text field all the same, and fell through every base rule to the browser's grey default box — 40+
  // fields app-wide, a whole settings page of them at once. So each base state (rest, :hover, :focus)
  // must name the untyped input alongside the typed one.
  it('covers the untyped <input> in every base state', () => {
    const rules = cssRules(RAW['/src/style.css'] ?? '').filter(r => r.selector.includes('input[type="text"]'))
    expect(rules.length).toBeGreaterThanOrEqual(3)
    for (const r of rules) {
      const state = r.selector.match(/input\[type="text"\](:\w+)?/)?.[1] ?? ''
      // :hover/:focus go through :where() — kept below a component's single-class rule
      expect(r.selector, r.selector).toContain(state ? `input:where(:not([type]))${state}` : 'input:not([type])')
    }
  })

  it('finds a select whose padding shorthand leaves no room for the arrow', () => {
    const at = (css: string) => findCoveredSelectArrows([{ path: 'X.vue',
      text: `<template><select class="a" /><input class="b" /></template><style scoped>${css}</style>` }], 18).map(r => r.selector)
    expect(at('.a { padding: 2px 4px; }')).toEqual(['.a'])
    expect(at('.row select { padding: 0.5rem; }')).toEqual(['.row select'])
    expect(at('.a { padding: 2px 1.4rem 2px 4px; }')).toEqual([])
    expect(at('.a { padding: 2px 4px; padding-right: 1.4rem; }')).toEqual([])
    expect(at('.a { background: none; padding: 2px 4px; }')).toEqual([])   // no arrow drawn
    expect(at('.b { padding: 2px 4px; } .a .x { padding: 2px; }')).toEqual([])
  })

  // style.css's own density steps: components/smallSelect.browser.test.ts
  it("never take a select's arrow room away with a padding shorthand", () => {
    const sources = Object.entries(RAW).filter(([path]) => path !== '/src/style.css').map(([path, text]) => ({ path, text }))
    expect(findCoveredSelectArrows(sources, (0.55 + 0.62) * 16)).toEqual([])
  })

  it('never re-state what the global input base already gives', () => {
    const base = inputBase(RAW['/src/style.css'] ?? '')
    expect(base['background']).toBeTruthy()          // the base rule was found and parsed
    expect(base['border-color']).toBeUndefined()     // ...and the :focus rule was NOT folded into it

    const sources = Object.entries(RAW)
      .filter(([path]) => path !== '/src/style.css')
      .map(([path, text]) => ({ path: path.replace('/src/', ''), text }))

    const found = findRestatedInputBase(sources, base)
      .map(r => `${r.path} | ${r.selector} | ${r.decl}`)
    expect(found.sort()).toEqual([...ALLOWED].sort())
  })
})

describe('raw sizes and radii', () => {
  // Unlike the scenario backlog above, this one is DONE: the ~770 literal font-sizes and radii are all
  // on the scales now, so the bar is an exact list rather than a shrinking count. One documented
  // exception survives — see the inline comment at that line for why it is genuinely off-scale.
  const ALLOWED = [
    'components/ChainQcNode.vue | .qc-bar | border-radius: 1px',
  ]

  it('are always scale tokens', () => {
    const sources = Object.entries(RAW).map(([path, text]) => ({ path: path.replace('/src/', ''), text }))
    const found = findRawValues(sources).map(r => `${r.path} | ${r.selector} | ${r.decl}`)
    expect(found.sort()).toEqual(ALLOWED.sort())
  })
})

describe('raw spacing', () => {
  it('flags px/rem padding, margin and gap, and lets tokens, zero and calc over tokens through', () => {
    const src = (body: string) => [{ path: 'x.vue', text: `<style>.a { ${body} }</style>` }]
    expect(findRawSpacing(src('padding: 0.5rem 1rem;'))).toHaveLength(1)
    expect(findRawSpacing(src('gap: 8px;'))).toHaveLength(1)
    expect(findRawSpacing(src('margin: -2px 0;'))).toHaveLength(1)
    expect(findRawSpacing(src('padding: var(--cc-bar-pad); gap: var(--cc-space-sm);'))).toHaveLength(0)
    expect(findRawSpacing(src('margin: 0; padding: 0 var(--cc-space-sm);'))).toHaveLength(0)
    expect(findRawSpacing(src('margin: calc(-1 * var(--cc-space-3xs)) 0;'))).toHaveLength(0)
  })

  // The shared shells every page is built from. Their spacing is the default feel of the app, so it
  // comes from the ladder only (GUI_CLARITY_PLAN Decision 11) — retuning a token retunes every page.
  const SHELLS = ['components/SetBar.vue', 'components/ModuleLayout.vue', 'components/CollapsibleSection.vue',
    'components/CollapsiblePanel.vue', 'components/FloatingPanel.vue', 'components/canvas/CanvasPanel.vue',
    'components/ModulePage.vue']
  it('the shared shells use the spacing ladder only', () => {
    const sources = SHELLS.map(p => ({ path: p, text: RAW['/src/' + p] ?? '' }))
    expect(sources.every(s => s.text.length > 0)).toBe(true)   // every shell resolved
    expect(findRawSpacing(sources).map(r => `${r.path} | ${r.selector} | ${r.decl}`)).toEqual([])
  })
})

describe('tooltip sizing', () => {
  // The positioner (directives/tooltip.ts → utils/anchorPosition.ts) measures the `.cc-tooltip` ROOT. Widening the
  // inner `.cc-tooltip-text` instead makes the text overflow a box still measured narrower, and every
  // placement is then off by the difference — with PrimeVue that put a 280px `.left` tip 80px PAST its
  // target's left edge, swallowing the module pages' CSV button.
  //
  // Nothing else could see this. `misplacedTooltips` reads templates and would call that CSV button
  // correctly placed — `.left` on a narrow target is the right SIDE. The bug is entirely in which
  // element carries the width, which only the stylesheet knows.
  const sizing = /^(width|max-width)\s*:/

  it('is declared on the element that gets measured, not on the text inside it', () => {
    const rules = cssRules(RAW['/src/style.css'] ?? '')
    expect(rules.length).toBeGreaterThan(100)                  // style.css resolved

    const onText = rules
      .filter(r => /\.cc-tooltip-text\b/.test(r.selector))
      .flatMap(r => r.body.split(';').map(d => d.trim()).filter(d => sizing.test(d))
        .map(d => `${r.selector} | ${d}`))
    expect(onText).toEqual([])

    // …and the root actually carries it, so this can't pass by deleting the cap altogether.
    const root = rules.find(r => r.selector.trim() === '.cc-tooltip')?.body ?? ''
    expect(root).toMatch(/width:\s*max-content/)
    expect(root).toMatch(/max-width:\s*min\(/)
  })

  it('keeps every per-tooltip width override on the root too', () => {
    const rules = cssRules(RAW['/src/style.css'] ?? '')
    const widened = rules.filter(r => sizing.test(r.body.trim()) || /;\s*(max-)?width\s*:/.test(r.body))
      .filter(r => /\.cc-tooltip/.test(r.selector))
      .map(r => r.selector.trim())
    // Every selector that sizes a tooltip must anchor on `.cc-tooltip` itself (`.cc-tooltip.qc-tip`),
    // never on a descendant — a descendant is not the box that gets measured.
    for (const sel of widened) expect(sel).toMatch(/^\.cc-tooltip(\.[\w-]+)*$/)
  })
})

describe('CollapsibleSection fill', () => {
  // A section that should take the rest of its flex-column parent uses the `fill` prop, never a
  // `:deep(.cs-body)` sizing override (docs/ui/PRIMITIVES.md → Collapsible section).
  const src = (text: string) => [{ path: 'components/X.vue', text: `<style scoped>${text}</style>` }]

  it('the detector flags the fill shape and passes a padding tweak or a comment', () => {
    expect(findDeepFillOverrides(src('.x :deep(.cs-body) {\n  flex: 1;\n  min-height: 0;\n}'))).toHaveLength(1)
    expect(findDeepFillOverrides(src('.x :deep(.cs-body) { max-height: none !important; }'))).toHaveLength(1)
    expect(findDeepFillOverrides(src('.x :deep(.cs-body) { padding: 0.35rem; background: red; }'))).toEqual([])
    expect(findDeepFillOverrides(src('/* :deep(.cs-body) { flex: 1 } */ .y { top: 0 }'))).toEqual([])
  })

  it('no component hand-rolls it', () => {
    const sources = Object.entries(RAW).map(([path, text]) => ({ path: path.replace('/src/', ''), text }))
    expect(findDeepFillOverrides(sources).map(h => `${h.path} | ${h.selector}`)).toEqual([])
  })

  it('the primitive covers what the override did: section + body flex to fill, inline maxHeight dropped', () => {
    const cs = RAW['/src/components/CollapsibleSection.vue']
    const rules = styleBlocks(cs).flatMap(cssRules)
    const body = (sel: string) => rules.find(r => r.selector === sel)?.body ?? ''
    for (const sel of ['.collapsible-section.cs-fill', '.collapsible-section.cs-fill > .cs-body']) {
      expect(body(sel)).toMatch(/flex:\s*1 1 0;/)
      expect(body(sel)).toMatch(/min-height:\s*0;/)
    }
    expect(cs).toMatch(/:style="fill \? undefined :/)
  })

  it('the maximised plots section fills via the prop and keeps its floor above .cs-fill', () => {
    const ml = RAW['/src/components/ModuleLayout.vue']
    expect(ml).toMatch(/class="plots-section"[\s\S]*?:fill="isMaximised"/)
    // `.collapsible-section.cs-fill` sets min-height: 0 at equal specificity — naming .cs-fill outranks it
    const floor = styleBlocks(ml).flatMap(cssRules).find(r => r.selector === '.is-plots-maximised .plots-section.cs-fill')
    expect(floor?.body).toMatch(/min-height:\s*50vh/)
  })
})

describe('panel sections', () => {
  // Inside a panel, sections are separated by dividers, never boxed (docs/ui/PRIMITIVES.md → Panel section).
  const src = (text: string) => [{ path: 'components/X.vue', text: `<style scoped>${text}</style>` }]

  it('the detector flags a boxed section and passes a divider or a radius-less border', () => {
    expect(findBoxedPanelSections(src('.ap-sec { border: 1px solid var(--cc-border); border-radius: var(--cc-radius-md); }'))).toHaveLength(1)
    expect(findBoxedPanelSections(src('.x-section { border-bottom: 1px solid var(--cc-border); }'))).toEqual([])
    expect(findBoxedPanelSections(src('.x-section { border: 1px solid red; }'))).toEqual([])
    expect(findBoxedPanelSections(src('.secret { border: 1px solid red; border-radius: 2px; }'))).toEqual([])
  })

  const PANELS = ['tasks/TaskRunner.vue', 'modules/metadata/MetadataPanel.vue',
    'modules/animation/AnimationPanel.vue', 'modules/batchmovies/BatchMoviesPanel.vue']

  it('no section anywhere is boxed', () => {
    const sources = Object.entries(RAW).map(([path, text]) => ({ path: path.replace('/src/', ''), text }))
    expect(findBoxedPanelSections(sources).map(h => `${h.path} | ${h.selector}`)).toEqual([])
  })

  it('every right panel builds its sections from .cc-panel-section', () => {
    for (const p of PANELS) expect(RAW['/src/' + p], p).toMatch(/class="[^"]*\bcc-panel-section\b/)
  })
})

describe('split pages', () => {
  // Tasks, Blackboard and the Chains Live tab are SplitPage (toolbar + resizable list | detail). A
  // module page drawing its own col-resize divider is a fourth copy of that frame.
  it('no module page hand-rolls a list divider', () => {
    const hits = Object.entries(RAW)
      .filter(([path]) => /\/src\/modules\/[^/]+\.vue$/.test(path))
      .filter(([, text]) => styleBlocks(text).flatMap(cssRules).some(r => /cursor:\s*col-resize/.test(r.body)))
      .map(([path]) => path)
    expect(hits).toEqual([])
  })

  it('the three pages are built on it', () => {
    for (const p of ['modules/TasksModule.vue', 'modules/BlackboardModule.vue', 'modules/ChainModule.vue'])
      expect(RAW['/src/' + p], p).toMatch(/<SplitPage\b/)
  })
})

describe('the markup scans read the template only, not a <script> string', () => {
  const sfc = (script: string) => `<template><div /></template>\n<script setup lang="ts">${script}</script>`
  it('findHandRolledIconButtons', () => {
    expect(findHandRolledIconButtons([{ path: 'x.vue', text: sfc("const h = '<button class=\"x\"><i class=\"pi pi-x\" /></button>'") }]))
      .toEqual([])
  })
  it('findRestatedInputBase', () => {
    const text = sfc("const h = '<input class=\"a\">'") + '<style>.a { color: var(--cc-text) }</style>'
    expect(findRestatedInputBase([{ path: 'x.vue', text }], { color: 'var(--cc-text)' })).toEqual([])
  })
  it('findRawValues (inline style)', () => {
    expect(findRawValues([{ path: 'x.vue', text: sfc("const css = 'font-size: 0.7rem'") }])).toEqual([])
    // still found in the template
    expect(findRawValues([{ path: 'x.vue', text: '<template><i style="font-size: 0.7rem" /></template>' }])
      .map(r => r.selector)).toEqual(['(inline style)'])
  })
})
