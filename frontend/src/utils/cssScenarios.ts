// Re-implemented-scenario detector.
//
// `docs/UI.md` says: use `.cc-muted` / `.cc-empty` / `.cc-eyebrow` / `.cc-card` rather than declaring
// the same role again in scoped CSS. That rule was only ever enforced by review — and review across
// fresh context windows is exactly what kept failing (see docs/todo/UX_PRIMITIVES_PLAN.md). So the
// scenarios are detectable here instead: a scoped rule that spells out the *defining* declarations of
// a canonical utility IS that utility, hand-rolled.
//
// Deliberately narrow. Each matcher keys on the combination that makes the role unambiguous, not on a
// single property — plenty of rules legitimately set only a colour or only a size. False positives are
// worse than misses here, because the allow-list they'd force is where this kind of check rots.

// NOT linted: `card`. Measured it — `surface + 1px border + radius` is the shape of at least five
// different roles (card, input, chip, badge, icon-button), and scoped CSS carries nothing that tells
// them apart; ~60% of the matches wanted `.cc-btn`/`ChipSelect`/the global input base rather than
// `.cc-card`. A check that wrong either gets ignored or grows an allow-list that stops meaning
// anything, so card chrome stays a review-time rule in docs/UI.md.
// The template of an SFC (a plain .css file passes through whole): markup in a <script> string or a
// <style> block is not a call site.
import { templateBlock } from './continuousControls'

export type Scenario = 'muted' | 'empty' | 'eyebrow' | 'row' | 'dot'

export interface CssRule {
  selector: string
  body:     string
}

/** Contents of every `<style>` block in an SFC (or the whole text for a plain .css file). */
export function styleBlocks(text: string): string[] {
  if (!text.includes('<style')) return [text]
  const out: string[] = []
  for (const m of text.matchAll(/<style[^>]*>([\s\S]*?)<\/style>/g)) out.push(m[1])
  return out
}

/**
 * Split CSS into `{selector, body}` rules. Bodies that themselves contain a block (`@media`,
 * `@supports`) are recursed into, so rules nested in an at-rule are still seen.
 */
export function cssRules(css: string): CssRule[] {
  const out: CssRule[] = []
  // Block comments only — `//` is not a CSS comment, and stripping it would eat `url(//…)`.
  css = css.replace(/\/\*[\s\S]*?\*\//g, ' ')
  let selStart = 0, depth = 0, bodyStart = -1

  for (let i = 0; i < css.length; i++) {
    const ch = css[i]
    if (ch === '{') {
      if (depth === 0) bodyStart = i
      depth++
    } else if (ch === '}') {
      depth--
      if (depth === 0) {
        const selector = css.slice(selStart, bodyStart).trim()
        const body     = css.slice(bodyStart + 1, i)
        if (body.includes('{')) out.push(...cssRules(body))   // at-rule wrapper
        else if (selector && !selector.startsWith('@')) out.push({ selector, body })
        selStart = i + 1
      }
    }
  }
  return out
}

const has = (body: string, re: RegExp) => re.test(body)

const DIM_COLOUR   = /color:\s*var\(--cc-text-dim\)/
// ANY font-size, token-valued included: `color: dim` + `font-size: var(--cc-fs-sm)` is still
// `.cc-muted` spelled out longhand. Using the scale tokens is necessary, not sufficient.
const ANY_SIZE     = /font-size:/
const UPPERCASE    = /text-transform:\s*uppercase/
const TRACKING     = /letter-spacing:/

// A dim colour + a size also describes every ghost/icon BUTTON in the app — whose canonical form is
// `.cc-btn-ghost`, not `.cc-muted`. So the text scenarios only fire on rules that are purely text:
// nothing interactive, no box chrome, and not a control-shaped selector.
//
// `icon`/`pi-` are in that list for a different reason than the controls: on an `<i>`, `font-size` IS
// the glyph size, not a step on the text scale, so a dim icon is not muted TEXT and has no utility to
// migrate to. Three rules (`.expand-icon`, `.fb-sc-icon`, `.search-wrap .pi-search`) were being flagged
// with no correct answer to give them.
const INTERACTIVE  = /cursor:|background(-color)?:|border(-\w+)?:|transition:|:hover|appearance:/

// ── The wrapping control row ──────────────────────────────────────────────────────────────────────
//
// `display:flex` + `align-items:center` + `flex-wrap:wrap` + a gap IS `.cc-row`, spelled out. Measured
// across the app before extracting: 19 rules, 14 different gap values, 2.4px to 14.4px — nobody chose
// those against each other, they were each chosen once, alone.
//
// One family, and the membership rule is what keeps it narrow enough not to need an allow-list:
//   • `flex-wrap: wrap` excludes every plain flex row in the app (by far the commoner shape).
//   • a `gap` is what makes it a row of ITEMS rather than a single child.
//   • alignment must be `center` or UNSTATED. Chip lists, legends and button rows never said
//     `align-items` — their items are uniform height, so it read as "not needed" rather than as a
//     decision, and they are the same scenario. A rule that deliberately aligns otherwise is not:
//     `.log-entry` on `baseline`, `.tab-bar`/`.run-row` on `stretch`, `.mp-head` laying a page header
//     out with `space-between`. Those four are excluded BY THEIR OWN declaration, so the exclusion
//     cannot rot the way a path allow-list does.
//   • `flex-direction: column` is a stack, not a row.
// Chrome (padding/border/background) is deliberately NOT disqualifying: a toolbar composes
// `class="ll-toolbar cc-row"` and keeps its own surface — only the layout half moves.
const FLEX_ROW     = /display:\s*flex/
const WRAPS        = /flex-wrap:\s*wrap/
const OTHER_ALIGN  = /align-items:\s*(?!center)[\w-]+/
const SPREAD       = /justify-content:\s*space-/
const COLUMN       = /flex-direction:\s*column/
const HAS_GAP      = /(^|[^-\w])gap:/
const CONTROL_NAME = /(btn|button|toggle|tab|chip|input|select|gear|caret|swatch|icon|pi-)\b/i
// A dot: a 5–9px (0.3–0.49rem) square made round — the shape `.cc-dot` owns. Smaller is a plot mark,
// larger a swatch or a node (legend swatches start at 0.55rem).
const DOT_SIDE     = '(?:[5-9]px|0?\\.[34]\\d*rem)'
const DOT_WIDTH    = new RegExp(`(^|[;\\s{])width:\\s*${DOT_SIDE}`)
const DOT_HEIGHT   = new RegExp(`(^|[;\\s{])height:\\s*${DOT_SIDE}`)
const ROUND        = /border-radius:\s*(50%|var\(--cc-radius-pill\))/
const ANIMATED     = /(^|[;\s{])animation:/          // a spinner, not a light

const isTextOnly = (rule: CssRule) =>
  !INTERACTIVE.test(rule.body) && !CONTROL_NAME.test(rule.selector)

/**
 * Which canonical utility this rule re-implements, if any.
 *
 * - row     flex + wrap + a gap, aligned centre or not at all = `.cc-row` (+ a density modifier)
 * - muted   dim colour + a hard-coded size = `.cc-muted` (+ a density modifier)
 * - empty   an `*-empty*` selector re-declaring the dim colour = `.cc-empty*`
 * - eyebrow uppercase + tracking + dim = `.cc-eyebrow`
 * - dot     a 5–9px square with a round radius = `.cc-dot` (+ a `cc-dot-<tone>` modifier)
 *
 * All three key on the dim colour, because that is what actually marks a rule as *owning* the role.
 * A child rule inside an adopted empty (`.foo-empty p { margin: 0; font-size: 0.8rem }`) is styling
 * its own contents, not re-implementing the scenario, and must not be flagged.
 */
export function scenarioFor(rule: CssRule): Scenario | null {
  const { selector, body } = rule

  // Shape, like layout: checked before the text scenarios.
  if (has(body, DOT_WIDTH) && has(body, DOT_HEIGHT) && has(body, ROUND) && !has(body, ANIMATED)) return 'dot'

  // Layout, so it is checked before the text scenarios and does not care about `isTextOnly`.
  if (has(body, FLEX_ROW) && has(body, WRAPS) && has(body, HAS_GAP) &&
      !has(body, OTHER_ALIGN) && !has(body, SPREAD) && !has(body, COLUMN)) return 'row'

  if (!isTextOnly(rule) || !has(body, DIM_COLOUR)) return null

  if (has(body, UPPERCASE) && has(body, TRACKING)) return 'eyebrow'
  if (/-empty|empty-/.test(selector))              return 'empty'
  if (has(body, ANY_SIZE))                         return 'muted'
  return null
}

/**
 * What to migrate a hit to. Surfaced in the ratchet's failure message, because a file name and a count
 * don't tell you which rule moved or where it should go.
 *
 * `muted` is deliberately not stated as a single answer. `.cc-readout` is `dim + font-size` **plus**
 * `tabular-nums`, so its defining declarations are a strict superset of the `muted` matcher's and every
 * hand-rolled numeric readout in the app (`.row-elapsed`, `.tl-time`, `.anim-fps`, `.pm-opt-val`, …)
 * lands here labelled `muted`. Nothing in the CSS distinguishes them — a readout that never got
 * `tabular-nums` is byte-identical to a hint — so the check names both candidates and the migrator
 * picks. Asserting `.cc-muted` there would silently talk people out of the tabular figures.
 */
export const SCENARIO_HINT: Record<Scenario, string> = {
  muted:   '.cc-muted + the step (-lg/-md/-xs/-2xs/-3xs), or .cc-readout for a numeric value',
  empty:   '.cc-empty (+ -inline / -overlay / -lg)',
  eyebrow: '.cc-eyebrow (+ -2xs / -3xs)',
  row:     '.cc-row (+ -tight / -loose), composed with the rule\'s own chrome; .cc-row-group for a label+input that must not split',
  dot:     '.cc-dot + a cc-dot-ok/-warn/-fail/-idle/-info tone (utils/statusDot.ts), or its own background for a category',
}

// ── Scoped overrides of a global utility ──────────────────────────────────────────────────────────

/** A scoped rule that re-declares a property the global utility of the same name already sets. */
export interface UtilityOverride {
  path:     string
  selector: string
  decl:     string
}

/**
 * Every `.cc-*` utility `style.css` declares, as class name → the properties it sets.
 *
 * Only a BARE single-class rule counts as declaring the utility (`.cc-muted { … }`), because that is
 * the shape a scoped copy shadows.
 */
export function utilityRules(styleCss: string): Record<string, Set<string>> {
  const out: Record<string, Set<string>> = {}
  for (const rule of cssRules(styleCss)) {
    for (const part of rule.selector.split(',')) {
      const m = /^\.(cc-[\w-]+)$/.exec(part.trim())
      if (!m) continue
      const props = (out[m[1]] ??= new Set<string>())
      for (const d of rule.body.split(';')) {
        const i = d.indexOf(':')
        if (i > 0) props.add(d.slice(0, i).trim())
      }
    }
  }
  return out
}

/**
 * A component that re-declares a global utility inside its own `<style scoped>`.
 *
 * This is the trap of this whole area in its purest form, and it got past every existing check:
 * `LegacyMigrateDialog` adopted `class="cc-muted"` correctly in its template and then carried
 * `.cc-muted { color: var(--cc-text-dim); font-size: var(--cc-fs-sm) }` in scoped CSS — the migration
 * had *renamed* the old `.lm-sub` rule along with the class instead of deleting it. Scoping adds a
 * `[data-v-…]` attribute, so the copy wins on specificity and the utility silently stops being the
 * thing that renders: change the global and this one component doesn't follow.
 *
 * Deliberately the narrowest form that has no judgement in it — the subject must be a bare `.cc-*`
 * class, and the property must be one the global rule for that same class already sets. So
 * composition stays legal, which matters because `docs/UI.md` explicitly asks for it:
 *   - `.cc-muted { margin-top: 0.3rem }`   per-site LAYOUT on a utility — allowed, margin isn't a
 *                                          property `.cc-muted` declares
 *   - `.panel .cc-muted { … }`             a descendant, not the utility itself
 *   - `.cc-btn-bare.viewer-green { … }`    a documented one-off tone on a modifier compound
 */
export function findScopedUtilityOverride(
  sources: Array<{ path: string, text: string }>,
  utils: Record<string, Set<string>>,
): UtilityOverride[] {
  const out: UtilityOverride[] = []
  for (const { path, text } of sources) {
    for (const block of styleBlocks(text)) {
      for (const rule of cssRules(block)) {
        for (const part of rule.selector.split(',')) {
          const m = /^\.(cc-[\w-]+)$/.exec(part.trim())
          const props = m && utils[m[1]]
          if (!props) continue
          for (const d of rule.body.split(';')) {
            const i = d.indexOf(':')
            if (i < 0) continue
            const prop = d.slice(0, i).trim()
            if (props.has(prop)) {
              out.push({ path, selector: part.trim(), decl: `${prop}: ${d.slice(i + 1).trim()}` })
            }
          }
        }
      }
    }
  }
  return out
}

// ── Icon-only buttons ─────────────────────────────────────────────────────────────────────────────

/** A `<button>` whose entire content is one icon, and which isn't using the `.cc-btn` family. */
export interface IconButton {
  path:      string
  classAttr: string
}

// A button whose whole content is a single <i>. Only the template is scanned, HTML comments removed — a
// usage example inside a doc comment is not a call site (ConfirmButton's docs read as one).
const ICON_BUTTON = /<button\b([^>]*)>\s*<i\b[^>]*\/>\s*<\/button>/g

/**
 * Icon-only buttons not built from `.cc-btn`. Measured before unifying: 116 sites carried 60 distinct
 * class names, but only TWO shapes (boxed / bare) and four size steps — so the canonical form is
 * `.cc-btn` + `-bare`|`-ghost` + `-icon` (+ a size step), not a per-file class.
 */
export function findHandRolledIconButtons(
  sources: Array<{ path: string, text: string }>,
): IconButton[] {
  const out: IconButton[] = []
  for (const { path, text } of sources) {
    const template = templateBlock(text).replace(/<!--[\s\S]*?-->/g, ' ')
    for (const m of template.matchAll(ICON_BUTTON)) {
      const cls = /\bclass="([^"]*)"/.exec(m[1])
      // no class at all is also hand-rolled — it renders as a raw browser button
      if (!cls || !/\bcc-btn\b/.test(cls[1])) out.push({ path, classAttr: cls?.[1] ?? '(no class)' })
    }
  }
  return out
}

// ── Hand-rolled CollapsibleSection fill ───────────────────────────────────────────────────────────

/** A scoped rule that reaches into CollapsibleSection's body to make it fill — the `fill` prop's job. */
export interface DeepFillOverride {
  path:     string
  selector: string
}

// The sizing properties that make up fill-to-height. Padding/background tweaks on the body are fine.
const FILL_SIZING = /(?:^|[;\s])(?:flex(?:-grow|-basis)?|min-height|max-height)\s*:/

/**
 * `:deep(.cs-body) { flex / min-height / max-height }` outside CollapsibleSection — a private copy of
 * the `fill` prop's rules (docs/ui/PRIMITIVES.md → Collapsible section), which drifts from the
 * primitive's own.
 */
export function findDeepFillOverrides(
  sources: Array<{ path: string, text: string }>,
): DeepFillOverride[] {
  const out: DeepFillOverride[] = []
  for (const { path, text } of sources) {
    if (path.endsWith('CollapsibleSection.vue')) continue
    for (const block of styleBlocks(text)) {
      for (const rule of cssRules(block)) {
        if (/:deep\(\s*\.cs-body\s*\)/.test(rule.selector) && FILL_SIZING.test(rule.body))
          out.push({ path, selector: rule.selector })
      }
    }
  }
  return out
}

// ── Utilities shadowed by a scoped class on the same element ──────────────────────────────────────

/** A global utility that another class on the same element overrides, so it does nothing. */
export interface ShadowedUtility {
  path:     string
  utility:  string
  by:       string
  props:    string[]
}

/**
 * A utility class that a scoped class on the SAME element beats on the utility's own properties.
 *
 * This is the failure mode adopting a utility *introduces*, and it is invisible: scoped CSS weighs
 * (0,2,0) once Vue adds `[data-v-…]`, a global utility weighs (0,1,0). So a rule that used to win a
 * same-specificity tie on SOURCE ORDER starts losing outright the moment the class it was tying with
 * becomes a utility. `TaskList`'s log placeholder did exactly this — `.dim` sat after `.task-log` and
 * won; migrating `.dim` to `.cc-muted` silently handed the property back to `.task-log`.
 *
 * The check cannot tell a deliberate override from an accidental one — both are "a scoped class sets
 * the same property" — so it pins an exact list and each survivor states why it is intentional. That
 * is the same shape as the icon-button and input-base lists, and those have held.
 *
 * Deliberately narrow, and the first cut of it was not: run across every utility it flagged ~30 sites,
 * nearly all `.cc-btn` overridden on `padding`/`transition`/`gap`. That is not a defect — composing a
 * button and adjusting its geometry is exactly what the button vocabulary is for. Only the TEXT
 * scenarios have a role that a shadow silently cancels, and only on the properties that ARE the role.
 * Same precision-over-recall call that dropped the `card` matcher.
 */
const SHADOW_UTILS = new Set(['cc-muted', 'cc-eyebrow', 'cc-readout', 'cc-empty'])
const SHADOW_PROPS = new Set([
  'color', 'font-size', 'font-weight', 'text-transform', 'letter-spacing', 'font-variant-numeric',
])

export function findShadowedUtilities(
  sources: Array<{ path: string, text: string }>,
  utilProps: Record<string, Set<string>>,
): ShadowedUtility[] {
  const out: ShadowedUtility[] = []
  for (const { path, text } of sources) {
    const si = text.indexOf('<style')
    if (si < 0) continue
    const template = text.slice(0, si)

    // scoped rules keyed by a BARE single class → the properties they set
    const scoped: Record<string, Set<string>> = {}
    for (const rule of cssRules(text.slice(si))) {
      for (const part of rule.selector.split(',')) {
        const m = /^\.([\w-]+)$/.exec(part.trim())
        if (!m) continue
        const props = (scoped[m[1]] ??= new Set<string>())
        for (const d of rule.body.split(';')) {
          const i = d.indexOf(':')
          if (i > 0) props.add(d.slice(0, i).trim())
        }
      }
    }

    const seen = new Set<string>()
    for (const m of template.matchAll(/\bclass="([^"]*)"/g)) {
      const names = m[1].split(/\s+/).filter(Boolean)
      for (const util of names) {
        // only the BASE utility carries declarations worth shadowing; a modifier sets one property
        // and is meant to be overridden by the site
        if (!SHADOW_UTILS.has(util)) continue
        const own = utilProps[util]
        if (!own) continue
        for (const other of names) {
          if (other === util || other.startsWith('cc-')) continue
          const clash = [...(scoped[other] ?? [])]
            .filter(p => own.has(p) && SHADOW_PROPS.has(p)).sort()
          if (!clash.length) continue
          const key = `${util}|${other}|${clash.join(',')}`
          if (seen.has(key)) continue
          seen.add(key)
          out.push({ path, utility: util, by: other, props: clash })
        }
      }
    }
  }
  return out
}

// ── Form controls ─────────────────────────────────────────────────────────────────────────────────

/** A scoped declaration on an input/select/textarea that re-states what the global base already gives. */
export interface RestatedBase {
  path:     string
  selector: string
  decl:     string
}

// The element name as a SELECTOR, not as a fragment of a class name. `\b(select)\b` alone matches
// inside `.chip-select` and `.select-flagged-btn`, because a hyphen is a word boundary — which
// silently swept a chip wrapper and a plain button into the first run of this check.
const controlEl = (tags: string[]) => new RegExp(`(?<![\\w.#-])(${tags.join('|')})\\b`)

// The SUBJECT of a selector is its last compound — what the rule actually styles. Without this,
// `.cc-toggle-input:checked ~ .cc-toggle-track` counts as targeting an input when it styles the track.
const subjects = (selector: string) =>
  selector.split(',').map(part => part.trim().split(/[\s>+~]+/).filter(Boolean).pop() ?? '')

/** The scoped rules whose SUBJECT is one of these controls, or a class this file's template puts on one. */
function controlRules(text: string, tags: string[]): CssRule[] {
  const el = controlEl(tags), onEl = new Set<string>()
  for (const m of templateBlock(text).matchAll(new RegExp(`<(?:${tags.join('|')})\\b[^>]*?\\bclass="([^"]*)"`, 'g'))) {
    for (const c of m[1].split(/\s+/)) if (c) onEl.add(c)
  }
  return styleBlocks(text).flatMap(cssRules).filter(rule => subjects(rule.selector).some(s =>
    el.test(s) || [...s.matchAll(/\.([\w-]+)/g)].some(m => onEl.has(m[1]))))
}

/**
 * The global `input`/`select`/`textarea` base rule in `style.css`, as property → value.
 * Parsed rather than hard-coded, so the check can't drift from the thing it checks against.
 *
 * Resting state only: the `:focus`/`:hover` rules share the same selector list, and folding them in
 * would put `border-color: var(--cc-accent)` in the "base", flagging every legitimate focus rule in
 * the app as redundant.
 */
export function inputBase(styleCss: string): Record<string, string> {
  const out: Record<string, string> = {}
  for (const rule of cssRules(styleCss)) {
    // the base is the one rule that covers BOTH a typed text input and textarea
    if (!/input\[type="text"\]/.test(rule.selector) || !/\btextarea\b/.test(rule.selector)) continue
    if (/:(focus|hover|active|disabled)/.test(rule.selector)) continue
    for (const d of rule.body.split(';')) {
      const i = d.indexOf(':')
      if (i < 0) continue
      out[d.slice(0, i).trim()] = d.slice(i + 1).trim()
    }
  }
  return out
}

/**
 * Declarations on a form control that the global base already provides, identically.
 *
 * These are provable no-ops, and they are the *mechanism* behind the form-control divergence rather
 * than a side effect of it: the base is one size, so making an input smaller means writing a class,
 * and once you are writing a class you re-type everything you can see. Measured before adding the
 * density steps — of ~112 rules touching a form control, 67 declarations across 19 files were pure
 * re-statement (`color`, `border`, `background` dominating), while font-size used only 5 values (all
 * already tokens) and padding's 23 spellings collapsed to two tiers once sorted, because padding
 * TRACKS the size rather than varying independently. Hence `.cc-input-xs`/`-2xs` set both.
 *
 * A rule counts as targeting a form control when its SUBJECT names one, or names a class this file's
 * template puts on one — the same markup-informed test the icon-button check uses.
 *
 * Precision: an exact value match makes the declaration redundant by the cascade, with one real
 * exception — re-stating the base defensively, or on a class shared with a non-input element. So this
 * pins an exact list rather than ratcheting a count, and each survivor carries its reason.
 */
export function findRestatedInputBase(
  sources: Array<{ path: string, text: string }>,
  base: Record<string, string>,
): RestatedBase[] {
  const out: RestatedBase[] = []
  for (const { path, text } of sources) {
    for (const rule of controlRules(text, ['input', 'select', 'textarea'])) {
      for (const d of rule.body.split(';')) {
        const i = d.indexOf(':')
        if (i < 0) continue
        const prop = d.slice(0, i).trim()
        const val  = d.slice(i + 1).trim()
        if (base[prop] && base[prop] === val) {
          out.push({ path, selector: rule.selector.replace(/\s+/g, ' '), decl: `${prop}: ${val}` })
        }
      }
    }
  }
  return out
}

/**
 * Scoped `padding` shorthands on a `<select>` that leave less room on the right than its arrow takes, so
 * the words run under it. `room` = the arrow's px from the right edge (style.css → `select, .cc-select`).
 * A rule that resets `background` draws no arrow.
 */
export function findCoveredSelectArrows(sources: Array<{ path: string, text: string }>, room: number): RestatedBase[] {
  const out: RestatedBase[] = []
  for (const { path, text } of sources) {
    for (const { selector, body } of controlRules(text, ['select'])) {
      const pad = body.match(/(?:^|[;\s])padding:\s*([^;]+)/)?.[1].trim().split(/\s+/)
      if (!pad || /(?:^|[;\s])background:/.test(body)) continue
      const right = body.match(/padding-right:\s*([^;]+)/)?.[1].trim() ?? pad[1] ?? pad[0]
      if (toPx(parseFloat(right), right.replace(/[\d.]+/, '')) < room) {
        out.push({ path, selector: selector.replace(/\s+/g, ' '), decl: `padding: ${pad.join(' ')}` })
      }
    }
  }
  return out
}

// ── Raw values ────────────────────────────────────────────────────────────────────────────────────

/** A literal `font-size` / `border-radius` where a scale token exists. */
export interface RawValue {
  path:     string
  selector: string
  decl:     string
}

// Above this the value is display type / a bespoke geometry, not a step on the small-text scale.
const DISPLAY_PX = 15.0

const toPx = (v: number, unit: string) => (unit === 'rem' ? v * 16 : v)

/**
 * Literal sizes and radii still hand-written in scoped CSS. The scales in `style.css` carry every tier
 * the app actually uses, so a literal here is a value that won't track the system — the same class of
 * defect as a dead token, just silent instead of broken.
 *
 * Exempt: display type (> 15px), pill radii (>= 100), `0`, and `em` — an `em` size is deliberately
 * relative to its container (a legend that scales with the export), which is the opposite of a
 * hand-written constant, and a fixed token would break it.
 */
export function findRawValues(sources: Array<{ path: string, text: string }>): RawValue[] {
  const out: RawValue[] = []
  const LITERAL = /(font-size|border-radius):\s*([0-9.]+)(rem|px|em|%)/g

  const keep = (prop: string, num: number, unit: string) =>
    !(num === 0 || unit === '%' || unit === 'em' || num >= 100) &&
    !(prop === 'font-size' && toPx(num, unit) > DISPLAY_PX)

  for (const { path, text } of sources) {
    for (const block of styleBlocks(text)) {
      for (const rule of cssRules(block)) {
        for (const m of rule.body.matchAll(LITERAL)) {
          if (keep(m[1], parseFloat(m[2]), m[3])) out.push({ path, selector: rule.selector, decl: m[0] })
        }
      }
    }
    // Inline `style="font-size:0.7rem"` in the TEMPLATE is just as hand-rolled, and lives outside every
    // <style> block — a blind spot that hid four icon sizes. Inline declarations can reference the
    // tokens too (they inherit from :root), so there's no reason to exempt them.
    const template = templateBlock(text)
    for (const m of template.matchAll(LITERAL)) {
      if (keep(m[1], parseFloat(m[2]), m[3])) out.push({ path, selector: '(inline style)', decl: m[0] })
    }
  }
  return out
}

export interface ColourLiteral {
  path:    string
  line:    number   // 1-based, in the whole file
  literal: string
}

/** The marker that keeps a deliberate fixed colour: on the literal's line, or alone on the line above. */
export const COLOUR_OK = 'COLOUR-OK:'

/**
 * Every literal colour in component CSS — a hex, an `rgb()`/`hsl()`, or `white`/`black` — in a `<style>`
 * block or an inline `style=` / `:style=` attribute. A colour scheme can only restyle what reads a
 * token, so each literal is a spot where a light (or any other) scheme would leave the dark colour
 * behind. `var(--x, #hex)` fallbacks count too: the token is proven declared (`cssTokens.test.ts`), so
 * the fallback is dead code that misreports the colour.
 *
 * Not flagged:
 *   * custom-property declarations in `style.css` — that is where the tokens are DEFINED;
 *   * a line carrying `COLOUR-OK: <reason>`, or the line after a comment that is only that marker —
 *     a colour that is not the app's to theme (a data ramp, a figure ground, an external asset's paper);
 *   * `color-mix()` over tokens, which is how a tint is derived (its `transparent` is not a colour).
 */
export function findColourLiterals(sources: Array<{ path: string, text: string }>): ColourLiteral[] {
  const LITERAL = /#[0-9a-fA-F]{3,8}\b|\b(?:rgba?|hsla?)\(|(?<![\w-])(?:white|black)(?![\w-])/g
  const out: ColourLiteral[] = []
  for (const { path, text } of sources) {
    const lines = text.split('\n')
    const isCss = !text.includes('<template') && !text.includes('<script') && !text.includes('<style')
    const isStyleCss = path.endsWith('style.css')
    let inStyle = isCss, inComment = false
    lines.forEach((raw, i) => {
      if (/<style[^>]*>/.test(raw)) inStyle = true
      const wasStyle = inStyle
      if (raw.includes('</style>')) inStyle = false
      const markedAbove = i > 0 && new RegExp(`^\\s*(/\\*|<!--|//)\\s*${COLOUR_OK}`).test(lines[i - 1])
      if (raw.includes(COLOUR_OK) || markedAbove) { inComment = inComment && !raw.includes('*/'); return }
      // strip comments, carrying an open /* across lines
      let s = raw
      if (inComment) {
        const end = s.indexOf('*/')
        if (end < 0) return
        s = s.slice(end + 2); inComment = false
      }
      s = s.replace(/\/\*.*?\*\//g, ' ')
      const open = s.indexOf('/*')
      if (open >= 0) { s = s.slice(0, open); inComment = true }
      let scan: string
      if (wasStyle) {
        if (isStyleCss && /^\s*(:root\s*\{\s*)?--[\w-]+\s*:/.test(s)) return   // a token definition
        // drop a selector (`#id`, `.white`) and property names; what is left is values, including a
        // value continued from the line above (a multi-line text-shadow or gradient)
        scan = s.replace(/^[^{}]*\{/, ' ').replace(/[\w-]+\s*:(?!:)/g, ' ')
      } else {
        scan = [...s.matchAll(/(?::style|\bstyle)="([^"]*)"/g)].map(m => m[1]).join(' ; ')
      }
      for (const m of scan.matchAll(LITERAL)) out.push({ path, line: i + 1, literal: m[0].replace(/\($/, '(…)') })
    })
  }
  return out
}

/**
 * Every literal colour in SCRIPT code — a quoted hex (`'#e8a33d'`), an `rgb()`/`hsl()` string, or a
 * quoted `'white'`/`'black'` — in a `.ts` file or a `.vue` `<script>` block, comments stripped. The CSS
 * guard above cannot see these, so a canvas- or SVG-drawn colour bypasses the scheme unnoticed; most are
 * legitimately fixed (data palettes, exports, over-image marks), so the test holds them to a per-file
 * baseline rather than to zero. `COLOUR-OK: <reason>` on the line (or the one above) exempts one.
 */
export function findScriptColourLiterals(sources: Array<{ path: string, text: string }>): ColourLiteral[] {
  const LITERAL = /(['"`])(#[0-9a-fA-F]{3,8}\b|(?:rgba?|hsla?)\(|(?:white|black)(?=\1))/g
  const out: ColourLiteral[] = []
  for (const { path, text } of sources) {
    const lines = text.split('\n')
    const isVue = path.endsWith('.vue')
    let inScript = !isVue, inComment = false
    lines.forEach((raw, i) => {
      if (isVue && /<script[^>]*>/.test(raw)) { inScript = true; return }
      if (isVue && raw.includes('</script>')) { inScript = false; return }
      if (!inScript) return
      const markedAbove = i > 0 && new RegExp(`^\\s*(/\\*|//)\\s*${COLOUR_OK}`).test(lines[i - 1])
      let s = raw
      if (inComment) {
        const end = s.indexOf('*/')
        if (end < 0) return
        s = s.slice(end + 2); inComment = false
      }
      s = s.replace(/\/\*.*?\*\//g, ' ')
      const open = s.indexOf('/*')
      if (open >= 0) { s = s.slice(0, open); inComment = true }
      s = s.replace(/(^|[^:'"`])\/\/.*$/, '$1')
      if (raw.includes(COLOUR_OK) || markedAbove) return
      for (const m of s.matchAll(LITERAL)) out.push({ path, line: i + 1, literal: m[2].replace(/\($/, '(…)') })
    })
  }
  return out
}

export interface ScenarioHit {
  path:     string
  selector: string
  scenario: Scenario
}

/** Every rule across the given sources that re-implements a canonical scenario. */
export function findReimplementedScenarios(
  sources: Array<{ path: string, text: string }>,
): ScenarioHit[] {
  const out: ScenarioHit[] = []
  for (const { path, text } of sources) {
    for (const block of styleBlocks(text)) {
      for (const rule of cssRules(block)) {
        const scenario = scenarioFor(rule)
        if (scenario) out.push({ path, selector: rule.selector, scenario })
      }
    }
  }
  return out
}

/** Stable `path::selector` key, for comparing against an allow-list. */
export const hitKey = (h: ScenarioHit) => `${h.path}::${h.selector}`

/**
 * Raw padding / margin / gap values (px or rem) in the given sources' `<style>` blocks. The spacing
 * ladder (`--cc-space-*` and the role tokens built on it, style.css) is the one scale; this is how a
 * file is held to it. Zero and `auto` are fine, and so is a `calc()` over tokens.
 */
export function findRawSpacing(sources: Array<{ path: string, text: string }>): RawValue[] {
  const out: RawValue[] = []
  const DECL = /\b(padding(?:-[a-z]+)?|margin(?:-[a-z]+)?|gap|row-gap|column-gap)\s*:\s*([^;]+)/g
  for (const { path, text } of sources) {
    for (const block of styleBlocks(text)) {
      for (const rule of cssRules(block)) {
        for (const m of rule.body.matchAll(DECL)) {
          const value = m[2].replace(/var\([^)]*\)/g, '')
          if (/(^|[^\w.-])-?(?:\d*\.)?\d+(px|rem)\b/.test(value) && !/^\s*0(px|rem)?\s*$/.test(value))
            out.push({ path, selector: rule.selector, decl: `${m[1]}: ${m[2].trim()}` })
        }
      }
    }
  }
  return out
}

/**
 * A panel section drawn as a BOX: a rule for a `*-sec` / `*-section` class that gives it a full border
 * and a radius. Inside a panel, sections are separated by a divider (`.cc-panel-section`, style.css)
 * and never boxed — a card inside a bordered panel is the box-in-a-box that made two right panels read
 * like a different app (GUI_CLARITY_AUDIT §6).
 */
export function findBoxedPanelSections(sources: Array<{ path: string, text: string }>): Array<{ path: string, selector: string }> {
  const out: Array<{ path: string, selector: string }> = []
  for (const { path, text } of sources) {
    for (const block of styleBlocks(text)) {
      for (const rule of cssRules(block)) {
        if (!/[\w-](sec|section)\b(?![\w-])/.test(rule.selector)) continue
        const border = /(^|[;{\s])border\s*:\s*(?!none|0\b)[^;]+/.test(rule.body)
        const radius = /border-radius\s*:\s*(?!0\b)[^;]+/.test(rule.body)
        if (border && radius) out.push({ path, selector: rule.selector })
      }
    }
  }
  return out
}
