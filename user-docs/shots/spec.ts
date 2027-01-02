// The screenshots of the user docs (user-docs/*.md): one `ShotSet` per page, each the shots that page
// shows and the fixture they run on. scripts/docshots/ captures them from an ISOLATED instance
// (capture.mjs, after fixture.mjs) and composes each into `user-docs/images/<id>.png` (compose.mjs). How
// to write a shot: README.md beside this file.
//
// Plain TypeScript with no TS-only runtime syntax (no enums, no namespaces), so Node loads it
// directly (type stripping) — the scripts need no bundler.

import type { Side } from '../../frontend/src/utils/anchorPosition.ts'
import type { SectionVerdict } from '../../frontend/src/utils/blackboardApi.ts'
import { COLOUR_SCHEMES, type ColourScheme } from '../../frontend/src/utils/colourScheme.ts'
import type { MaskColour } from '../../frontend/src/utils/maskPopTable.ts'
import type { TrackColorMode } from '../../frontend/src/utils/viewerOverlays.ts'

/** The facts a page may cite, measured by doc-fixture on the copy (`<set>.facts.json` beside the
 *  captures): `{{<project>.<image>.name}}` (the name the copy shows), `.planes`, `.channels`,
 *  `.timepoints`, `.interval` (seconds per frame), `.citation` and `.doi` (where the data came from: the
 *  image's data source, else its set's); per fixture gate `.<gate>.count` / `.<gate>.pct` (`gateKey`); per tracked segmentation
 *  `.<seg>.tracks`. A shot's `expect` may cite one, so the page's number is the one in the pixels. */
export const FACT_TOKEN = /\{\{([\w-]+)\.([\w-]+)\.([\w-]+)(?:\.(count|pct|tracks))?\}\}/g
const IMAGE_FACTS = ['name', 'planes', 'channels', 'timepoints', 'interval', 'citation', 'doi']

/** A fixture gate's fact name: its name, prefixed by its segmentation when that is not `cells`
 *  (every population's segmentation has its own `qc`). */
export const gateKey = (g: FixtureGate): string => (g.segmentation && g.segmentation !== 'cells' ? `${g.segmentation}_${g.name}` : g.name)

/** Where on the page: a `data-guide` id (`prefs.aiFeatures`), `nav:/route` (a sidebar item) — both
 *  through the app's own `anchorSelector` (utils/guideAnchor.ts) — or `css:<selector>` for an element
 *  with no anchor (a modal box). `@@n` picks the n-th match (0-based). Prefer a data-guide id: the
 *  test asserts those exist in the source, so a renamed control fails CI, not the capture. */
export type Anchor = string

/** A user action, run in order before the capture. `text:` clicks the element showing that text. */
export type Action =
  | { click: Anchor | `text:${string}` }
  | { fill: Anchor; text: string }
  | { hover: Anchor }
  | { press: string }
  /** Wait for an anchor to appear (a dialog opening), not a timer. */
  | { waitFor: Anchor }
  /** Size a floating panel (its `storage-key`) before it opens: a reply taller than the default panel
   *  would be cut off. Written where FloatingPanel keeps its geometry. */
  | { panel: string; w: number; h: number; y?: number }
  /** Scroll the anchor's own scroll container until the anchor's bottom is in view. */
  | { scroll: Anchor }
  /** Unfold a fold toggle (`aria-expanded`): clicked only when folded, as a fold's state persists per
   *  profile and a plain click would close one the last shot left open. */
  | { open: Anchor }
  /** Fold a page's section (CollapsibleSection): clicked only when open, for the same reason. */
  | { fold: Anchor }
  /** Switch a pressed toggle button off (`cc-btn-on`): clicked only when on, for the same reason. */
  | { unpress: Anchor }
  /** A view setting the page reads (`stores/settings.ts`), set for this shot. */
  | { setting: string; value: boolean | number | string }
  /** Pick an option of a `<select>` by its label (a page's segmentation). */
  | { select: Anchor; option: string }
  /** Drag a loop round every dot the anchor matches, on a plot that takes a lasso. */
  | { lasso: Anchor }

/** One screenshot, taken by scripts/docshots/capture.mjs from an ISOLATED instance and composed into a
 *  page's image by scripts/docshots/compose.mjs (crop + pointer drawn on top, so the look can change
 *  without recapturing). */
export interface Shot {
  id: string
  /** The Cecelia profile it runs as (a `fixture.profiles` name); none = `default`. */
  profile?: string
  /** A `fixture.projects` key; none = no project open. */
  project?: string
  /** Image to focus, by its SOURCE uid in the fixture (the copy's uid is looked up), in the page's
   *  selection scope (its ModuleLayout `module`). */
  image?: string
  scope?: string
  route?: string
  /** Shoot the image in the pop-out viewer (a headed browser on a hidden display: WebGPU needs one).
   *  `plane` = a z-plane with cells; outlines on unless `outlines: false`; `zoom` = wheel steps in at
   *  `at` (fractions of the canvas), so single cells read on the page; `channels` = the ones shown (by
   *  name), every other switched off; `gated` = the gated populations drawn; `mask` = the segmentation
   *  outlined (default `cells`); `tracks` = the segmentations whose tracks are drawn; `time` = the
   *  timepoint (0-based) of a time-lapse; `tail` = how many frames of each track are drawn behind it.
   *  With a `route`, the page comes first and `actions` run there: what was picked on it shows in the viewer. */
  viewer?: { plane?: number; outlines?: boolean; gated?: boolean; zoom?: number; at?: [number, number]; channels?: string[];
             mask?: string; tracks?: string[]; time?: number; tail?: number
             /** The 3D view, square on: the whole stack, no plane. */
             volume?: boolean
             /** Each shown channel's floor raised by this fraction of its Auto window (a 3D view's background). */
             lift?: number
             /** Auto's top percentile (the channel panel's Auto range: 99 Tight, 99.8, 99.99 Wide). */
             top?: 99 | 99.8 | 99.99
             /** Both boxes over the image (On the image, How it looks) folded: the picture clear. */
             folded?: boolean
             /** The channel cards compact, whichever way the last shot left them. */
             compact?: boolean
             /** The population dots' size (the Populations section's point size, kept per set). */
             pointSize?: number
             /** What the tracks are coloured by (the Tracks section's colour, kept per set): `pop` = each
              *  track in its population's colour. */
             trackColour?: TrackColorMode
             /** The cell clusters drawn (On the image → Cell clusters): what a lens's chip counts. */
             clusters?: boolean
             /** What the mask is coloured by (Segmentation → Colour): `pops` = each cell by its deepest
              *  shown population. Default `id`, a colour per cell. */
             maskColour?: MaskColour
             /** The gated populations' cell-track ribbons (On the image → Cell-track ribbons). */
             ribbons?: boolean
             /** The channel lens pinned at level-0 px `x`, `y`, radius `r` px, showing `channels` inside
              *  it, none = a spotlight (2D only): the same lens MCP `set_viewer_view` pins. */
             lens?: { x: number; y: number; r: number; channels: string[] }
             /** false: the playback bar folded to a pill, the picture clear. */
             playback?: false
             /** The window's height in the picture, when lower than setting up the view needs (`Shot.height`). */
             windowHeight?: number
             /** Edit → Tracks, stepped through its flags to the flag that track `flag` jumps.
              *  `removed`: a track removed before, so an edit waits (once: a copy keeps its edits). */
             edit?: { removed: number; flag: number }
             /** The camera on level-0 px `x`, `y` at `zoom`, set
              *  with the lens through the same route; `zoom` above is wheel steps instead. `zoom` is canvas
              *  px per level-0 px (not the minimap's fit-relative ×). No `x`, `y`: about the view's centre. */
             camera?: { x?: number; y?: number; zoom: number }
             /** Each named channel's contrast limits `[lo, hi]`, set last over Auto: a look tuned by hand
              *  on the source image (its saved view), so the picture matches it. */
             contrast?: Record<string, [number, number]> }
  /** The shape its slot needs, width / height (a What's new card's picture is 2): the crop is trimmed
   *  about its centre to it. */
  aspect?: number
  /** Its slot's width in CSS px, when narrower than the set's `column` (one of two side by side). */
  width?: number
  /** The crop pulled in this many CSS px on every side: chrome the canvas runs under (the viewer's
   *  status bar) or the image's own edge. Set (0 too) on a page's shot, it drops the default margin, and
   *  with it the frame around what is cropped. */
  inset?: number
  /** The plot panels on the page's canvas, laid out left to right in rows before the page opens: what a
   *  person leaves by adding each from "+ Plot…". */
  canvas?: ShotCanvas
  /** The whole window shown small, beside another (a README's overview of the app): its text is not
   *  meant to be read at that size, so compose does not refuse it as too wide. */
  overview?: boolean
  /** Drawn to the right of shot `beside` of its set, into that shot's image: one figure under its
   *  caption (the app's page and the viewer window on the same image). `width`s are the two halves'. */
  beside?: string
  /** In the README's top row beside the first shot, with its own caption (one figure per sample: a
   *  multiplex section beside the intravital pair). Only the README reads it. */
  heroRow?: boolean
  /** Window width in CSS px when narrower than the default 1440 (the viewer window beside the app). */
  windowWidth?: number
  /** Window height in CSS px when the target is taller than the default 900 (a gate plot). */
  height?: number
  /** View choices the browser keeps (localStorage key → value: a column's or a panel's width), set before
   *  the page opens. The app's own keys, so a shot shows a layout a user can make. */
  stored?: Record<string, string>
  /** What the user does first. A shot shows the state BEFORE the action it illustrates, unless the result is the point. */
  actions?: Action[]
  /** The file this item of the analysis board's Export menu makes, shown on its own instead of the page
   *  (an SVG): the crop's anchors are found in the file. */
  exported?: string
  /** The control the reader acts on, drawn as the pointer with this label. */
  /** No `label` = the ring alone, for a narrow panel where any label would cover its text. */
  point?: { anchor: Anchor; label?: string; side?: Side }
  /** The figure is the union of these boxes (and the pointer's target). */
  crop: Anchor[]
  /** Where on the image these controls sit, recorded with a poster's image: its numbered pins. */
  marks?: Anchor[]
  /** Text blanked before capture: names, ids, times. */
  masks?: Anchor[]
  /** Text the crop shows that reads like a time but is a fact of the image (its duration, its frame
   *  interval), so the check for times that go stale between captures passes over it. Facts allowed. */
  stable?: string[]
  /** Parts whose times are recorded, not counted from now (the task list's run times and dates): the
   *  same check passes over everything in them. */
  recorded?: Anchor[]
  /** The app's labels the page cites: the capture fails when an anchor's text lacks one. `text` may be a
   *  fixture fact (`{{project.image.fact}}`), so a number on the page is the number in the pixels. No
   *  `text` = the control only has to be there; a poster's must also sit whole inside the crop. */
  expect?: { anchor: Anchor; text?: string }[]
  /** The line under the image where a page captions it (the README). Names the sample and its numbers
   *  by fact token (`{{project.image.name}}`), never typed: the caption says what the pixels show. */
  caption?: string
}

/** A plot canvas as the app keeps it (stores/canvasPanels.ts): its key without the set's uid, or with
 *  `{image}` where an image's uid stands (the gating plots keep one canvas an image), the state
 *  its panels share, and each panel's size and own state. */
export interface ShotCanvas {
  key: string
  shared?: Record<string, unknown>
  /** `x`, `y` place every panel by hand; none = left to right in rows. */
  panels: { w: number; h: number; x?: number; y?: number; state: Record<string, unknown> }[]
}

/** Where doc-fixture records fixture key → the copy's uids, in the instance's config dir. */
export const FIXTURE_RECORD = 'docshot-fixtures.json'

/** What `pixi run doc-fixture` sets up on the capture instance before any shot: lab images copied
 *  as fresh projects (raw only: no segmentation, gates or tracks; the source is never written) and
 *  profiles. Shots name these by key, never by the copy's random uid. */
export interface Fixture {
  projects?: Record<string, {
    /** Source project uid in the lab's projects dir; '' for a made-up one. */
    source: string
    /** A made-up project instead of a copy: the script in scripts/docshots/ that makes it, and its argument. Its poster says what is made up. */
    made?: [script: string, arg: string]
    /** Source image uid → the name the copy shows (no sample ids in the pixels). */
    images: Record<string, string>
    name: string
    /** One Kiwi question about one of these images, asked once on the `default` profile (which uses
     *  the terminal's Claude login) and saved to the Blackboard; asked again only when the copy has
     *  no reply. AI output varies between runs, so shots show this saved reply, never a live turn. */
    kiwi?: { image: string; question: string }
    /** Also copy what segmenting and measuring left (labels, cell table, QC). Never gates. */
    results?: boolean
    /** Keep each image's attributes (mouse, panel, day): the columns a set is grouped by. */
    attributes?: boolean
    /** Functions whose newest run each copy's history shows (with `results`), without who ran it. */
    history?: string[]
    /** Chains made through the app's own route, as a person's New chain would be. */
    chains?: { name: string; nodes: { id: string; fn: string; params?: Record<string, unknown> }[]; edges: { from: string; to: string }[]
      /** Where each step stands on the whiteboard, as dragging it there would leave it. */
      positions?: Record<string, { x: number; y: number }> }[]
    /** The copy's set, as a person would name it, and the recipe it follows (`lib/guides/recipes.ts`). */
    set?: { name: string; recipe?: string }
    /** A conversation with Claude Code on the set's Workbench, and the project's one analysis board. */
    conversation?: FixtureConversation
    board?: FixtureBoard
    /** Source image uid → its channel names, set through the app as a person would. */
    channels?: Record<string, string[]>
    /** Gates recreated through the app's own route (a person's gate, not a ✦ proposal). */
    gates?: FixtureGate[]
  }>
  /** Profiles created on the instance, each owning every fixture project. `ai` turns AI on for it. */
  profiles?: { name: string; ai: boolean }[]
}

/** A Workbench conversation: a thread, a round for each question. `figure` = the picture Claude drew for it
 *  (user-docs/shots/figures/); `suggested` = the verdict is Claude's proposal, not yet the person's. */
export interface FixtureConversation {
  title: string
  about: string
  rounds: { question: string; answer: string; figure: string; title: string; verdict: SectionVerdict; suggested?: boolean; note?: string }[]
}

/** An analysis board tab as the app keeps it (stores/analysisLayout.ts): its page, its slots, and each
 *  slot's plot state in order. */
export interface FixtureBoard {
  name: string
  sheet: string
  cols: number
  rows: number
  slotAreas: string[]
  shared: Record<string, unknown>
  plots: ({ specId: string; title: string } & Record<string, unknown>)[]
}

/** A gate the fixture recreates on a copy, on segmentation `segmentation` (default `cells`). Either a
 *  box in RAW channel values on logicle axes (`null` = the axis' own end), or `fromSource`: the source
 *  image's own population of that name, its gate, filter or combination as stored, from
 *  `gating/<seg>.json` (or `<seg>__<popType>.json`). `parent` (a path, `/qc`) puts it under a gate listed
 *  before it. Recreated, never copied as a file: a copy carries no one's authorship. */
export type FixtureGate = { image: string; name: string; segmentation?: string; parent?: string } & (
  | { x: string; y: string; xRange: [number | null, number | null]; yRange: [number | null, number | null]; fromSource?: never }
  | { fromSource: true; popType?: 'flow' | 'clust' | 'trackclust'
      /** Its colour on the copy, instead of the source's. */
      colour?: string }
)

/** The shots one page shows, and the fixture they run on. */
export interface ShotSet {
  /** Stable id; also where the fixture's copies are recorded. */
  id: string
  /** Where these shots are shown: a page relative to user-docs/ (it links `images/<file>`), or `app`
   *  (What's new cards and tips, lib/docShots.ts). */
  page: string
  /** The colour schemes every shot is captured in: set on the app before each capture and read back,
   *  never inherited from the instance. One image never mixes schemes with another on a page. The
   *  first is the page's default. A README page uses one (a `<picture>` follows the reader's OS scheme,
   *  not GitHub's theme); an `app` set needs every scheme, so the app shows the one its user has. */
  themes: ColourScheme[]
  /** The width its images are shown at, CSS px: a crop wider is scaled down to it (default the GitHub
   *  page column, figure.ts → COLUMN_PX). */
  column?: number
  fixture?: Fixture
  shots: Shot[]
}

/** A shot's capture (and a screenshot's image) in one scheme: `<id>.png` in light, `<id>.<scheme>.png`
 *  otherwise. */
export const shotFile = (id: string, theme: ColourScheme): string => (theme === 'light' ? `${id}.png` : `${id}.${theme}.png`)

/** A picture of the image: a viewer shot, cropped to the canvas. Its pixels are the image's, the same in
 *  every scheme, so it is captured once (the set's first scheme) and composed as one JPEG
 *  (`<id>.jpg`): a lossless 2× microscopy picture is megabytes. A viewer shot cropped to more (the whole
 *  viewer window) keeps its chrome, so it is a screenshot like any other: one per scheme. */
export const isPicture = (x: Shot): boolean => !!x.viewer && x.crop.join() === 'css:canvas'
export const shotThemes = (set: ShotSet, x: Shot): ColourScheme[] => (isPicture(x) ? set.themes.slice(0, 1) : set.themes)
/** The composed image a page or the app shows, in one scheme (a picture's one file serves every scheme).
 *  A picture of the image and a whole-window `overview` are JPEG: both are mostly image pixels, and an
 *  overview's text is not meant to be read; a UI screenshot is a PNG, its text sharp. */
export const imageFile = (x: Shot, theme: ColourScheme): string =>
  isPicture(x) ? `${x.id}.jpg` : x.overview ? shotFile(x.id, theme).replace(/\.png$/, '.jpg') : shotFile(x.id, theme)
/** A poster's set: its images stand on their own on a wall, so no control in them may be cut
 *  (figure.ts → cutControls), and each carries the version it was captured at. */
export const isPoster = (set: ShotSet): boolean => set.page.startsWith('posters/')
/** The folder a set's images are composed into, relative to the repository. */
export const imageDir = (set: ShotSet): string => (isPoster(set) ? 'user-docs/posters/img' : 'user-docs/images')
/** An image file's key in `user-docs/images/images.json` (its width in CSS px, written by compose.mjs). */
export const imageStem = (file: string): string => file.replace(/\.(png|jpg)$/, '')

/** The image files a set puts in user-docs/images/. A shot that sits `beside` another has none of its
 *  own: compose draws it into that shot's image, so the two are one figure that scales as one (two
 *  inline images wrap under each other on a narrow page). */
export const setImages = (set: ShotSet): string[] =>
  set.shots.filter(x => !x.beside).flatMap(x => shotThemes(set, x).map(t => imageFile(x, t)))

/** Whether `--only <id>` (a shot or set id; empty = everything) picks shot `x` of `set`. A shot and the
 *  one it sits beside are one image, so picking either picks both: capture (doc-shots) and compose
 *  (doc-images) must agree, or `--only` captures one half and composes it with a stale or missing other. */
export const shotPicked = (set: ShotSet, x: Shot, only: string): boolean =>
  !only || only === set.id || x.id === only || x.beside === only || set.shots.some(o => o.beside === x.id && o.id === only)

export interface ShotIssue { set: string; problem: string }

/** What capture refuses before it starts. Pure, so it is unit-testable. */
export function checkShotSets(sets: ShotSet[]): ShotIssue[] {
  const issues: ShotIssue[] = []
  const ids = new Set<string>(), shotIds = new Set<string>()
  for (const set of sets) {
    const bad = (problem: string) => issues.push({ set: set.id, problem })
    if (ids.has(set.id)) bad('duplicate id')
    ids.add(set.id)
    if (!/^[a-z0-9-]+$/.test(set.id)) bad('id must be kebab-case')
    const fx = set.fixture ?? {}
    if (!set.themes?.length) bad('names no colour scheme (themes): every shot sets one explicitly')
    for (const t of set.themes ?? []) if (!COLOUR_SCHEMES.some(c => c.value === t)) bad(`"${t}" is not a colour scheme`)
    if (new Set(set.themes).size !== set.themes?.length) bad('a colour scheme is listed twice')
    if (set.page === 'app' && COLOUR_SCHEMES.some(c => !set.themes?.includes(c.value)))
      bad('an app set is captured in every colour scheme, so the app shows its user\'s and never mixes them')
    // a gate's facts are keyed by image + gateKey (no parent): two gates sharing one would overwrite each other's numbers
    for (const [proj, p] of Object.entries(fx.projects ?? {})) {
      const keys = new Set<string>()
      for (const g of p.gates ?? []) {
        const k = `${g.image}.${gateKey(g)}`
        if (keys.has(k)) bad(`project "${proj}": two gates on image "${g.image}" share the fact name "${gateKey(g)}" (rename one)`)
        keys.add(k)
      }
    }
    for (const x of set.shots) {
      if (shotIds.has(x.id)) bad(`shot id "${x.id}" is used twice`)
      shotIds.add(x.id)
      if (x.crop.length === 0) bad(`shot "${x.id}" has nothing to crop to`)
      if (isPicture(x) && x.point)
        bad(`shot "${x.id}" is a picture of the image: it points at nothing, so no app chrome (which has a scheme) is in it`)
      if (x.beside && !set.shots.some(o => o.id === x.beside && o !== x && !o.beside))
        bad(`shot "${x.id}" sits beside "${x.beside}", which is not another shot of its set (or itself sits beside one)`)
      if (x.viewer?.volume && x.viewer.plane !== undefined) bad(`shot "${x.id}" is in 3D, which has no plane to pick`)
      if (x.viewer?.volume && x.viewer.lens) bad(`shot "${x.id}" is in 3D, and the lens is 2D only`)
      if (x.heroRow && (x.beside || set.shots[0] === x)) bad(`shot "${x.id}" is marked heroRow but is the first shot or sits beside one: the first shot is in the top row already`)
      if (x.profile && x.profile !== 'default' && !fx.profiles?.some(p => p.name === x.profile))
        bad(`shot "${x.id}" runs as profile "${x.profile}", which the fixture does not create`)
      if (x.project && !fx.projects?.[x.project]) bad(`shot "${x.id}" opens project "${x.project}", which the fixture does not copy`)
      if (x.image && !(x.project && fx.projects?.[x.project]?.images[x.image]))
        bad(`shot "${x.id}" focuses image "${x.image}", which its fixture project does not copy`)
      for (const a of shotAnchors(x))
        if (!/^(css:.+|nav:\/.*|[a-zA-Z][\w-]*\.[\w.-]+)(@@\d+)?$/.test(a))
          bad(`shot "${x.id}": "${a}" is not an anchor (data-guide id, nav:/route or css:…)`)
      for (const text of [...(x.expect ?? []).flatMap(e => e.text ?? []), ...(x.caption ? [x.caption] : [])]) for (const m of text.matchAll(FACT_TOKEN)) {
        const [tok, proj, img, what, stat] = m
        const p = fx.projects?.[proj]
        if (!p?.images[img]) bad(`${tok}: the fixture copies no image "${img}" in project "${proj}"`)
        else if (stat === 'tracks' ? !p.gates?.some(g => g.image === img && g.segmentation === what)
          : stat ? !p.gates?.some(g => g.image === img && gateKey(g) === what) : !IMAGE_FACTS.includes(what))
          bad(`shot "${x.id}": ${tok} is not a fact the fixture measures (${IMAGE_FACTS.join(', ')}, <gate>.count / .pct, or <segmentation>.tracks)`)
      }
    }
  }
  return issues
}

/** `text` with its fact tokens filled from a fixture run's measurements (`<set>.facts.json`, keyed
 *  `project.image.fact`); a token it has no number for is listed in `missing` and printed as "?". */
export function fillFacts(text: string, facts: Record<string, number | string>): { text: string; missing: string[] } {
  const missing: string[] = []
  const out = text.replace(FACT_TOKEN, (tok, ...g: string[]) => {
    const v = facts[g.slice(0, 4).filter(Boolean).join('.')]
    if (v === undefined) { missing.push(tok); return '?' }
    return String(v)
  })
  return { text: out, missing }
}

/** Every anchor a shot uses (actions' `text:` targets are not anchors and are left out). */
export function shotAnchors(x: Shot): Anchor[] {
  const out: Anchor[] = [...x.crop, ...(x.marks ?? []), ...(x.masks ?? []), ...(x.recorded ?? []), ...(x.expect ?? []).map(e => e.anchor)]
  if (x.point) out.push(x.point.anchor)
  for (const a of x.actions ?? []) {
    const t = 'click' in a ? a.click : 'fill' in a ? a.fill : 'hover' in a ? a.hover : 'waitFor' in a ? a.waitFor : 'scroll' in a ? a.scroll : 'open' in a ? a.open : 'unpress' in a ? a.unpress : 'select' in a ? a.select : 'fold' in a ? a.fold : null
    if (t && !t.startsWith('text:')) out.push(t)
  }
  return out
}

/** The data-guide ids among `anchors` (no `css:`, no `nav:`, no `@@n`) — what the test looks up in the source. */
export function guideIds(anchors: Anchor[]): string[] {
  return [...new Set(anchors.filter(a => !a.startsWith('css:') && !a.startsWith('nav:')).map(a => a.replace(/@@\d+$/, '')))]
}
