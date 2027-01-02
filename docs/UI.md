# Cecelia UI Guide

Frontend conventions, component catalog, and how to add new UI features. Purely Vue/CSS — the
language boundary and WS protocol are in `ARCHITECTURE.md`.

> **This file is large — read a slice, not the whole thing.** `grep -n '^#\{2,3\} ' docs/UI.md`
> gives you the section index with line numbers, then `sed -n 'START,ENDp' docs/UI.md` reads just the
> one you need. See the routing table below to pick the section.

**The two MANDATORY lookups now live in their own files** (they are read on every frontend task, so
they are not buried in here):

| Mandatory before you… | Read |
|---|---|
| render **any** button, toggle, slider, dialog, popover, tabs, chips, empty state, spinner, badge, collapsible | [`docs/ui/PRIMITIVES.md`](ui/PRIMITIVES.md) — the UX primitive catalog |
| write **any** user-facing text: labels, tooltips, tips, empty states, QC findings | [`docs/ui/COPY.md`](ui/COPY.md) — copy budgets + tooltip coverage |

Both are enforced by tests, so skipping them fails the build.

## Section routing — the rest of this file

| Looking for | Section |
|---|---|
| Colours, radii, font sizes, fixed dimensions | **Design tokens** |
| Which side a tooltip goes on | **Tooltip placement** |
| Buttons · inputs · toggles · chips | **Button utilities** · **Form controls** |
| Modals · confirms · deletes · popovers | **Modals & dialogs** |
| Floating windows, legends | **Floating panels** · **View legend** |
| Building a new module page (route, sidebar, layout) | **Adding a new module page** |
| The image table, task runner, sidebar, viewer | **ImageTable** · **TaskRunner** · **AppSidebar** · **Viewer window controls** |
| Adding a plot to a page or the board | **Adding a plot or visualization panel** |
| Floating/draggable plot panels, tile & cascade | **Shared canvas shell** |
| Making a plot option survive navigation | **Persisting view state — the three scopes** |
| Keeping a plot fresh after a task | **Data freshness — task-refresh** |
| The chain whiteboard | **Chain whiteboard** |

**Neighbouring docs — this one does not restate them.** `docs/PLOTS.md` (plot-spec schema, chart
types), `docs/ANALYSIS.md` (the Analysis board: tabs, plates, export), `docs/POPULATION.md` (gating
model + the gating plot stack's internals), `docs/MODULES.md` (task JSON + param widgets),
`docs/todo/UX_PRIMITIVES_PLAN.md` (unification status).

---

## Design tokens

All tokens live in `frontend/src/style.css` on `:root` (so body-appended overlays reach them). Colour tokens split into scheme-following and fixed — see *Colour schemes* below.

| Token | Value | Use |
|-------|-------|-----|
| `--cc-bg` | `#121212` | Page background — near-neutral dark with a trace of warmth (`GUI_CLARITY_PLAN.md` Decision 15) |
| `--cc-surface-1` | `#1a1918` | Sidebar, panels |
| `--cc-surface-2` | `#23211f` | Hover states, inset boxes |
| `--cc-text` | `#ece8e3` | Primary text |
| `--cc-text-dim` | `#938d86` | Secondary text, labels |
| `--cc-border` | `#312e2b` | All borders |
| `--cc-border-hover` | `#4a4642` | A hovered border or scrollbar thumb — one step up from `--cc-border` |
| `--cc-accent` | `#a78bfa` | Active elements, buttons, links |
| `--cc-accent-strong` | `#7c3aed` | Deeper violet — the border of an engaged/active control |
| `--cc-accent-fill` | `#7659cf` | Deep lavender — a SOLID surface under white text: picked chips, `-on-solid` (white 5.12:1) |
| `--cc-primary-fill` / `--cc-on-primary` | `#FCC172` / `#1a1410` | Saffron — the primary action (`.cc-btn-primary`: Run, Open, Create), dark text 11:1. Saffron only ever means go |
| `--cc-next-fill` | `#D27A98` | Plum — the page's Next button (`.cc-btn-next`), dark text 6.4:1 |
| `--cc-stage-data` / `-populations` / `-explore` / `-analysis` | `#CEA966` / `#E9A587` / `#B98A93` / `#F5EFD0` | Stage colour: the sidebar group heading and the active page's bar only (`navGroups.stageTint`) |
| `--cc-accent-soft` | `#c4b5fd` | Pale violet — text on an accent-tinted surface |
| `--cc-accent-tint` / `-tint-2` | `#2d1b69` / `#3b2382` | The tinted "option is on" surface, and its hover step (`.cc-btn-on-tint`) |
| `--cc-selected` | `var(--cc-text)` | Selection/active highlight for BOXES (panels, cards, timeline keyframes, table rows) — neutral, by contrast not hue; distinct from `--cc-accent` (form controls) and every state colour |
| `--cc-warn` | `#f59e0b` | Amber that is *not* a severity — a decorative/identity hue (a chain node's colour, a keyframe badge) |
| `--cc-danger` | `#f54a49` | The **destructive-action** tone for text and outlines (a delete button's hover) — an action, not a status |
| `--cc-danger-fill` | `#b33a3a` | Muted red — a SOLID destructive surface under white text: `.cc-btn-danger`, armed delete / quit (white 5.86:1) |
| `--cc-sev-ok` | `#61c28e` | Severity **ok** (QC/traffic-light). Colour-blind-safe status palette |
| `--cc-sev-warn` | `#ef9d14` | Severity **warn** — any *status indicator* saying "heads up" (a validation warning, a stale-data strip, an advisory axis flag) |
| `--cc-sev-fail` | `#f64a3c` | Severity **fail** — any *status indicator* saying "this is broken" (an invalid field, an error dot, a failed task) |

| `--cc-mono` | system monospace stack | Log output, code |

**Scales and fixed sizes.** Never write a raw `rem`/`px` for these — `cssScenarios.test.ts` fails the build.

| Token | Value | Use |
|-------|-------|-----|
| `--cc-radius-xs` `-sm` `-md` `-lg` `-pill` | `0.2` `0.3` `0.4` `0.5rem` `999px` | chips/swatches · buttons/inputs · cards/panels/dialogs · large dialogs · pills |
| `--cc-fs-3xs` `-2xs` `-xs` `-sm` `-md` `-lg` | `0.56` `0.62` `0.68` `0.75` `0.82` `0.9rem` | ≈9 · 10 · 11 · 12px · body · 14px |
| `--cc-header-h` · `--cc-sidebar-w` · `--cc-runner-w` | `40px` · `190px` · `280px` | Header · sidebar · TaskRunner panel |
| `--cc-console-bar-h` · `--cc-console-open-h` | `30px` · `210px` | Console collapsed · expanded |
| `--cc-space-3xs` `-2xs` `-xs` `-sm` `-md` `-lg` `-xl` `-2xl` | `2` `4` `6` `8` `12` `16` `24` `32px` | padding · margin · gap. No 10px step: round to 8 or 12 at the site |
| `--cc-bar-pad` · `--cc-head-pad` · `--cc-section-pad` · `--cc-page-pad` | `8/12` · `6/8` · `6/16` · `16/24px` | page bars (SetBar, action bar) · small panel heads (floating, canvas) · collapsible section header · page outer padding (ModulePage). The shared shells use only these (`cssScenarios.test.ts` → *raw spacing*) |

### Toast notifications (transient foreground feedback)

`components/ToastHost.vue` is mounted once in `App.vue`; call `useToast()` (`composables/useToast.ts`)
anywhere, including stores and plain modules. Hovering a toast pauses its life. **Do not add a second notification system.** Toast is for a foreground action
the user just triggered and is waiting on (a cohort check, a longer save) — NOT for background
scheduler progress (that's the task manager) nor for every lab-log entry (those badge). Severity maps
to the traffic-light scale: `info` (in progress) · `success` (done, all-clear) · `warn` (done, findings)
· `error` (failed). First consumer: `CohortCheckButton.vue`.
An action whose effect isn't on screen where it was clicked (it changed other images, or it refused)
says its outcome with `useAnnounce(source)` — the log line and the toast in one call.

The four notification surfaces — pick the one that fits, don't invent a fifth:
- **Toast** — transient, auto-dismiss; a foreground op in progress / just done.
- **Badge** — persistent "needs attention" (unseen lab-log entry, QC warning) until acknowledged.
- **Lab log entry** — durable record, kept across sessions.
- **Traffic light** — per-image summary state in the image table, always current.
- **Scale column** — the image's calibration (`0.5 µm · 30s`), or **not set** in severity amber when
  it has none. Always present, sortable, and sorted so the uncalibrated images come FIRST — finding
  them is the reason to sort it. Clicking "not set" opens the physical-size editor, the same dialog
  the warning triangle opens. An image with no pixel size cannot run anything that measures in
  microns (`requires.scale`, `docs/MODULES.md`), and that state is DERIVED from the metadata — never
  the exclusion flag, which is a user's choice and carries a user's note.

### Severity (QC / traffic-light) — colour is never the only cue

`--cc-sev-ok`/`-warn`/`-fail` are the ONE severity palette (colour-blind-safe). Import the mapping from
`frontend/src/lib/severity.ts` (`SEVERITY`, `worstSeverity`, `severityFor`); the lab-log glyph counterpart
is `qc.jl` `severity_symbol` (✅/⚠️/❌, never 🟢🟡🔴). **Never render a severity as colour alone** — always
pair the hue with a shape-distinct icon + label. See `docs/todo/QC_OBSERVER_PLAN.md`.

**Which amber/red? The split is status vs not.** If the colour states *the condition of something*
(valid/invalid, fresh/stale, ok/warn/fail) it is a severity → `--cc-sev-*`; opting out silently costs
colour-blind separation. If it is a destructive **action**'s tone (a delete button) or a decorative
identity hue (a chain node), it is not a severity → `--cc-warn`/`--cc-danger`.

---

## Hard requirements

**Tooltips: every control a user *sets*, and every icon-only button, carries a `v-tooltip`.** The
side is **not** a matter of taste — it follows the target's width, and `.left`/`.right` on a target
that fills its column puts the tooltip outside the panel. See *Tooltip placement* below. A button
with a visible caption does **not** need one. CellProfiler is the reference for *density*, one line
each. The exact scope, what counts as coverage, and the ratchet are in [`docs/ui/COPY.md`](ui/COPY.md) → *Tooltip coverage* —
**that section is the rule; this is the pointer.** Don't restate it here.

All errors go to `useLogStore().error(msg, { source, detail })`.
Task failures must never be silent — errors must reach the console bar visible to the user.

## The console

One component — `components/ErrorConsole.vue` over the `log` store — mounted in two places: the docked
bar at the bottom of the app shell, and (with the `fill` prop) full-window in the standalone **console
window**. Do not build a second console. The window is a `bare` route (`/console`, `meta.bare` →
`App.vue` renders it without the shell) opened from the docked console bar's pop-out (↗) button
through **`lib/popout.ts`** (`openPopoutWindow`) — the one place that builds the hash URL, names the
window so a second click re-focuses it rather than stacking copies, and knows which routes are
popouts; the Task Manager's ↗ needs the same three (see *The Task Manager in its own window*). Being
a separate browser window it's a fresh app instance with its own WS — and, deliberately, without the
shell's background workers (`isPopoutWindow()`).

**It shows every producer in the app, not just the backend.** That was not always true — see
`docs/ARCHITECTURE.md` → *The log rail* for the server half and for what used to be discarded.

| Chip | What it carries | `source` values |
|---|---|---|
| **App** | this browser: user actions, fetch failures, Vue render errors, unhandled rejections | the ~19 fine-grained UI tags (`manageImages`, `gating`, `movies`, …), `ws`, `frontend` |
| **Backend** | the Julia server's own `@info`/`@warn`/`@error` | `backend` |
| **Tasks** | a failed task or chain step (the full run log stays in the task drawer) | `task`, `chain` |
| **Viewer** · **Preview** · **Runner** · **Notebooks** | each child process's stdout/stderr | `napari`, `preview`, `runner`, `notebooks` |

Four rules, all of them load-bearing:

1. **`source` is a closed set on the server side.** `SERVER_LOG_SOURCES` in `utils/logFilter.ts`
   mirrors `LOG_SOURCES` in `app/src/log_stream.jl`, asserted by the *"log sources agree across
   languages"* testset. A frontend call site may still use any tag it likes — unknown tags group under
   **App**, so a new panel needs no change here to be reachable.
2. **The child chips are OFF by default, and an error is never hidden by a chip.** The bridge prints a
   line per label layer; that is narration, not news. Switching a child off stops the narration, and
   its errors still appear. A console that can silently withhold a stacktrace is the thing this design
   exists to prevent (`isVisible`, `utils/logFilter.ts`).
3. **Autoscroll follows only while you are at the bottom.** Scrolling up pauses it; scrolling back
   resumes. Unconditional jump-to-bottom was fine when the console was quiet and is unusable now.
4. **Backfill is the store's job, on every mount and every reconnect.** `log.backfill()` →
   `GET /api/logs/recent?since=<seq>`. The docked console never used to do this, so the console
   actually in front of you started blank on every page load while the pop-out showed history.

Filtering, grouping, gap detection and the copy format are pure functions in `utils/logFilter.ts`
(unit-tested) — the SFC only renders. The search box uses the one list-search rule
(`utils/textQuery.ts`: every word must appear, in any order) over message, source and the stacktrace.

## Settings — who sees which section

Settings mixes four scopes; each section belongs to exactly one. **Machine** sections change things
for every user of the box and are shown only when `appControl.canManageMachine` is true (today: the
active profile is peanut/`default` — a visibility gate, not security; a single-profile install sees
everything): Software updates (and the header update badge, the What's-new update card, in-app
install/restart), Storage defaults, Custom modules, Plugins, Server (HTTPS, CPU threads), Shared
workstation, HPC (cluster site), Developer, Debug console. **Project** sections are for everyone:
Project, Storage (scan / reclaim / versions of the open project), Data patches. **Person** settings
live in Preferences, not here — Preferences → Kiwi carries the Cecelia MCP registration (the active
profile's Claude config). **Status** is for everyone: System (services + Quit), Other MCP
connections, Diagnostics.

Gate a new machine section with `v-if="appCtl.canManageMachine"` on the `<section>` — never per
item, never a second predicate. A guide step about a gated control carries
`onlyIf: c => c.canManageMachine` (`GuideStep.onlyIf`, applied by `guideStepsFor` when the guide
starts). Design + decisions: [`docs/todo/SETTINGS_SCOPE_PLAN.md`](todo/SETTINGS_SCOPE_PLAN.md).

## Settings layout

Settings and Preferences are the same shape: a modal on `components/SettingsShell.vue` — category
list left, the chosen category's content right (one named slot per category id; only the shown one
renders, so a pane's fetches run when it is opened). **Preferences** (`PreferencesModal.vue`) is the
active profile's choices; **Settings** (`SettingsModal.vue`) is the project and the machine. Both are
mounted once in `App.vue` and opened through `lib/preferencesOpen.ts` / `lib/settingsOpen.ts`
(`openSettings(pane?)` — Settings reopens on the last pane). The sidebar footer opens Settings; the
old `/settings` URL still does, over the welcome page.

A category is listed only where its content applies (machine panes for `canManageMachine`, Server
when TLS/threads loaded, Shared workstation, Other MCP connections) — the shell falls back to the
first category if the remembered one is hidden. Diagnostics (with WebGPU and Packages), Data patches,
Developer and the Debug console sit together under **Troubleshooting**. A guide step that points
inside a pane (`settings.storageScan`, `settings.viewProfile`) reveals through
`lib/guides/settingsSteps.ts`: open Settings first (`sidebar.settings`), then the pane's nav button
(`settings.storage`, `settings.interface` — a category's `guide` id). Only the topmost `BaseModal`
answers Escape, so closing a dialog opened from a pane (Packages, the layout builder, Preferences from
Settings → HPC) leaves Settings open.

## Settings → System (service control panel)

`SettingsModal.vue` has a **System** pane: one row per runtime component (Application / Viewer /
Notebooks) with a status pill (Running / Starting… / Stopped, polled every ~4 s from the existing
`/api/{napari,notebooks}/status` endpoints — ephemeral UI state, a plain `ref`, NOT persisted) and
start/stop/restart buttons that reuse the existing control endpoints, plus a
global **Quit** (`POST /api/app/shutdown`, behind a two-click `ConfirmButton` — see *No native browser
dialogs* below). (The pop-out **console window** is
launched from the docked console bar, not this panel.) Status→verb/label mapping is the pure,
unit-tested `utils/serviceStatus.ts`. Backend self-restart is planned (see
`docs/todo/SERVICE_PANEL_PLAN.md`, Phase 3).

Two launch-time preferences sit in their own **Server** section (machine scope — shown only when `canManageMachine`): **Serve over HTTPS + HTTP/2** (greyed out
while off — it only switches HTTPS off; `docs/INSTALL.md` → *HTTPS + HTTP/2*) and **Use
all CPU cores** (`/api/config/threads`, default on). The second shows what is running — `Running: Auto
(16 threads)` when the launcher picked the count — and, when the setting no longer matches the launch,
"Restart Cecelia to apply" with a **Restart now** that reuses `appCtl.restartBackend` (shown only when
the server is supervised; no new shutdown path). Locked under the pixi dev/prod tasks, which always run
`-t auto`.

## Settings → HPC and Preferences → HPC

`components/HpcSettings.vue`, mounted twice by who owns the fields (`docs/todo/HPC_PLAN.md` →
Decision 9). `scope="machine"` on Settings: the cluster (scheduler, host, port), **This project** (an account override, shown only with
a project open) and the **Cluster environment** row with Install on cluster. `scope="user"` in the
Preferences dialog: a read-only "Cluster: host:port · scheduler" line, the login (username, SSH key),
remote folder, email, then a CPU-jobs / GPU-jobs grid for queue, account, QoS, directives and
preamble. Both surfaces open with one line saying what HPC is for (many or large images), and the job grid sits under one line pointing to the cluster's support team for these names. Every empty field shows a
grey generic `e.g.` example (`cpu,long`, `proj1234`, `module load cuda/12`; directives follow the chosen
scheduler) — never a real site's values. Both have Test connection; when it is disabled the reason shows beside it, naming the other surface when the missing
field lives there. Settings also has a small ghost **Your HPC settings** button there that opens Preferences on the HPC
pane (`openPreferences('hpc')`). A successful save flashes **Saved** in that row (`useSavedFlash`). Settings re-reads when Preferences closes. Each field saves on
`@change` from its own `useFieldDraft` (`useHpcDrafts`), so a save reply never wipes another field
being typed in; a refused value shows the backend's message and snaps back. The key
picker is `FileBrowser` in file mode opened at `~/.ssh` (`startPath`). **Test connection** runs on the
saved settings and lists one line per check — host-key fingerprint (marked when newly trusted), remote
folder, scheduler version — or the one brief error. On Windows the section is one line saying it is not
available yet (Q8). The jobs-in-flight limit is the `hpc` pool slider in `PoolThrottle`, not here.

---

## Button utilities

Global classes in `style.css`. `.cc-btn` is always the base, plus modifiers on **four independent
axes** — compose them; never re-declare a button in a component's scoped `<style>`.

| Axis | Modifiers |
|---|---|
| Tone | `-primary` · `-ghost` · `-bare` (transparent, dim-until-hover) · `-danger` · `-danger-ghost` |
| Density | `-micro` · `-dense` · `-lg` |
| Shape | `-icon` (fixed square, so a toolbar row aligns regardless of glyph width) |
| State | `-on` (+ `-on-tint` washed / `-on-solid` filled) for an engaged toggle button |

**White text sits on a fill token.** `-primary` is the exception: saffron `--cc-primary-fill` under dark `--cc-on-primary`. `-on-solid`, picked chips and any hand-rolled filled control use `--cc-accent-fill` (deep lavender — the accent's own hue darkened, white 5.12:1); `-danger` and armed destructive buttons use `--cc-danger-fill` (muted red, 5.86:1). White on `--cc-accent` (2.72:1) or `--cc-danger` (3.76:1) fails WCAG AA. Guarded by `utils/accentContrast.test.ts`.

`.cc-btn-group` joins a strip of them. All support `:disabled` (opacity 0.35) and `v-tooltip`. In a **mixed** group — an icon-only member beside a labelled one — `style.css` lets the `-icon` square stretch to the group's height: the square is a fixed 1.5rem while a labelled member sizes to padding + line-height, ~1px taller, and the pixel of background missing under the square reads as a smaller, offset glyph (six groups had it). Don't re-fix it per site.

```html
<button class="cc-btn cc-btn-ghost" @click="…">Apply</button>
<button class="cc-btn cc-btn-primary" @click="…"><i class="pi pi-plus" /> Add images</button>
<button class="cc-btn cc-btn-danger" @click="…">Delete project</button>          <!-- standalone -->
<button class="cc-btn cc-btn-danger-ghost" @click="…">Delete</button>            <!-- inline in a bar -->
<button class="cc-btn cc-btn-bare cc-btn-icon" v-tooltip="'Settings'"><i class="pi pi-cog" /></button>
```

**Never hand-roll `.btn-sm` / `.btn-primary` / `.btn-danger` in scoped CSS.** A class that *looks*
shared but is re-declared per file drifts (the danger colour was `#b91c1c` in one place and `#7f1d1d44`
in three; disabled opacity varied 0.35/0.4/0.55), and a page that used the class without its own copy
rendered a raw browser button. `cssScenarios.test.ts` now fails on an icon-only `<button>` that skips
`.cc-btn`.

## Form controls

`style.css` styles **all native form controls app-wide** — bare `<select>`, `<input type="text|
number|search|…">`, `<textarea>` get the consistent surface/border/rounded look, accent
focus ring, a custom `<select>` chevron (the native arrow is hidden via `appearance:none`), and
accent-tinted `range`/`checkbox`/`radio`. **Do not re-declare background/border/border-radius/
padding/outline on inputs in component styles** — it diverges from the rest of the app (this was
the "old-school inputs look inconsistent" bug). Keep only layout in scoped styles (width, flex,
`min-width`) plus state modifiers (`.input-error`, `[readonly]`, `:disabled`, `.mono`). If a
`<select>` sets `background:` (shorthand) it will wipe the chevron — use `background-color`.

### On/off toggles — `CcToggle`

`components/CcToggle.vue` is the ONE boolean on/off switch. Use it for an **immediate boolean
OPTION** — a setting that applies the moment you flip it (autoplay, loop, show-legend, title card,
dark theme, "pool to groups", …). It's a styled `<input type="checkbox">` under the hood, so it
works with `v-model` (or `:model-value` + `@update:model-value` when you also run a side-effect
handler), keyboard focus, and `disabled`. Label via the `label` prop or the default slot (slot wins);
add a tooltip at the call site with `v-tooltip`. It renders its own `<label>`, so **don't nest it
inside another `<label>`** — for a label-left / control-right settings row, make the row a `<div>` and
drop in a label-less `<CcToggle>` (see `PlotOptions`/`SummaryPanel` `.po-row`/`.sp-pop-row`).

**When NOT to use it — keep a native `<input type="checkbox">`:** a multi-SELECT list or a value
staged as part of a form (image / channel / feature / measure pickers, "select all", per-row
selection). A column of sliding switches reads worse and misuses the on/off affordance. So the rule
is: **toggle = one immediate option; checkbox = selection from a list.** Don't hand-roll another.

### Suggesting what you already use — `SuggestInput`

`components/SuggestInput.vue` is the ONE control for a field whose value the user invents but
usually repeats. Type freely; what already exists is offered **on focus, and narrowed as you type**.
Callers today:

| surface | offers | why it matters |
|---|---|---|
| task params (`valueNameInput` + `namespace`) | names in that namespace | re-running onto an existing label set vs creating a third one |
| Metadata → *Assign value* | values already used for that attribute | attribute values are the **grouping axis**: a typo does not error, it invents a cohort group |
| Movies → row tag editor | `tagsInUse` (`separator=","`) | matches what the bulk panel's `ChipSelect` already offered |

Its twin is a strict `<select>` (`valueNameSelection` in a task spec), right where the value must
already exist and wrong where a new one is legal — you could never enter it.

**Not for a field whose value must be UNIQUE.** Population names, notebook names and model renames all
reject a duplicate, so offering the existing ones suggests something guaranteed to fail. `markExisting`
(an accent border when the text matches) is the affordance there, not a list.

> **Do not "simplify" this back to a native `<datalist>`.** It is the obvious implementation and it
> was the first one. A `<datalist>` popup is browser **chrome**: it renders at the browser's own UI
> font (~16px), ignores every `--cc-*` token, and next to a `0.82rem` input the options are roughly
> twice the size of the field they belong to. No selector reaches it — not a scoped rule, not a
> global one. The escalation to a real popover was paid for by seeing it on screen, not anticipated.

`groups` (`{ title, options }[]`, in place of `options`) puts a heading over each kind of value when
one box offers two — the image search's names and uids. Empty groups drop out; the arrow keys walk one
list across the headings.

Built on `TeleportPopover`, so it inherits teleporting, positioning, theme tokens, outside-click and
Escape, and owns only the list and the keys. Three behaviours worth knowing before changing it:

- **Opens on focus, showing everything already in use.** It opened on typing at first, to keep an
  untouched form clear of a popover nobody asked for — which gets the question backwards: *"what did I
  call the other one?"* is exactly what you cannot answer if the list appears only once you can spell
  it. Focus shows all (an empty query filters nothing), the first keystroke narrows, and a field with
  no history opens nothing and behaves like a plain input.
- **Nothing is highlighted after a keystroke** (`moveHighlight` returns `-1`). You are naming something
  NEW until an arrow key says otherwise, so Enter must not silently accept a suggestion.
- **Rows accept on `mousedown`, not `click`** — the input's `@blur` closes the popover first, so a
  `click` handler would never fire.
- **A multi-value field (`separator`) drops what is already in the box** (`withoutChosen`), so the
  same tag cannot be added twice from the list and it gets shorter as you pick. The token at the
  CARET is exempt — it is what you are typing, not something you chose.
- **Accepting with Enter must not also fire the caller's own Enter handler.** Several callers commit
  on Enter (the movie tag cell saves and closes; Metadata assigns the value), and a caller's listener
  is a SIBLING on the same input — so `stopPropagation` does not reach it and `stopImmediatePropagation`
  is required, plus a one-shot swallow of the following `keyup`. `v-bind="$attrs"` is therefore bound
  LAST, so this component's listeners run first.
- **`separator` makes it multi-value** (tags): suggestions complete the token at the caret, so
  accepting one does not replace the tags already typed.
- **It exposes `focus()`** — a `ref` to a component is not the `<input>`, so an inline-edit helper
  calling `el.focus()` would silently do nothing.

### Selection chips / segmented controls — `ChipSelect`

`components/ChipSelect.vue` is the ONE canonical inline selector — use it for any pill/capsule or
segmented button-row that picks from a set. Two variants: `variant="pill"` (wrapping
capsules, the default) and `variant="segmented"` (a joined control). `multiple` for multi-select
(`modelValue` is an ordered `string[]`; single-select is a `string`); add `reorderable` (pill only)
for drag-to-reorder. Per-option `icon` / `tip` / `disabled` / `badge` (a count) / `accent` (a
semantic colour — rendered as a readable tint). Pure logic in `utils/chipSelect.ts` (tested).

`select-all` (multiple only, opt-in) prepends an **All** chip that fills the selection or empties a
full one, with an `n/total` badge so "how many are on?" stops being a counting exercise on a long
channel list. It is dashed, because it acts *on* the set rather than being a member of it. The rule
worth knowing: from a **partial** selection it CLEARS by default, or COMPLETES if the user turned off
Preferences → Interface → *'All' toggles clear first* (`settings.bulkToggleClearsFirst`). Every bulk
toggle in the app — table header checkboxes, All rows, the viewer's every-channel / every-population
eyes, thumbnails — takes its direction from one function, `bulkTurnsOn` (`utils/tableSelection.ts`),
so they cannot disagree. Disabled options are excluded from both the
tally and the fill, or the toggle strands at partial with no way to reach all. Every chip multi-select
in the task-param form turns it on (`ParamRenderer`: `chipSelect`, `channelSelection`,
`labelPropsColsSelection`, multi `popSelection`); on a grouped list each group gets its own All.

**Long lists collapse.** A pill list with more than `collapseAbove` options (default
`CHIP_COLLAPSE_ABOVE` = 12; `0` = never) shows only the picked chips, a dashed **+N more** chip that
expands to everything, and a filter box that narrows by label / value / path (every word must match — `utils/textQuery.ts`, the one list-search rule). Every long chip list
gets this for free — no per-caller flag. **Hierarchical options** (`path: string[]` on each option —
population pickers set it via `groupPopulations`) lay out as an indented tree: one line per parent,
its leaf children inline after a `›`, each chip showing only its own segment with the full label in
the tooltip. Layout and filtering are `chipTree` / `visibleChips` in `utils/chipSelect.ts` (tested).

Active colour is `--cc-accent`. **Don't** use it for: independent-boolean toolbars that also fire
actions or open dropdowns (e.g. `ModuleLayout`'s filter-toggle bar, gate arrange/nav clusters),
colour-swatch grids (`PopulationManager` palette, `SwatchSelect`), the cluster-assignment matrix
(cross-population-exclusive + integral solid colour), or reorderable tab strips (`TabbedCanvas`).

### Continuous controls — the effect is coalesced, never per event (mandatory)

A slider is a **burst source**. `<input type="range">` emits an event per pixel of travel, so a short
drag is 20–60 events, and a drag handle or a wheel gesture is the same shape. Writing a value 60 times
costs nothing. Doing anything *slow* 60 times reads as a bug, always the same way: **the thing you are
dragging keeps moving for seconds after you let go**, working through requests you already superseded.

**The rule.** A continuous control's `@input` may write state. Any effect beyond that — a request, a
napari command, a full chart rebuild — must be one of:

| | Use | When |
|---|---|---|
| **Coalesced — a request** | `utils/debouncedLatest.ts` | Someone is waiting for the answer (a preview, a plot fetch, a live napari push). One run per burst, never two in flight, and the running call gets `isCurrent()` so a superseded reply can't land — false as soon as a newer request is QUEUED, not only once one has started, so work with several awaits in it can give up partway. The call also gets an `AbortSignal`, aborted once a newer request is due (its window elapsed) or on `cancel()` — pass it to `apiFetch`/`getJson`/`postJson` (`{ signal }`) so a superseded fetch stops instead of holding the queue until its reply; an abort never reaches `onError`. Every scheduler callback takes the signal or is listed with why it has no request to stop (`utils/continuousControls.test.ts` → *a scheduled request hands on its signal*). On `/api/plot_data` the server stops too, at its next image (`docs/API.md` → *A client that has gone*). Keep the wait SHORT (~80 ms) for something judged by watching — this is coalescing, not deferral. **For a scrub — a slider whose user wants to see intermediate positions during the drag — set `maxWait` (~200 ms) too**: trailing debounce alone never fires until the drag stops, so planes wouldn't go past. Same one-at-a-time and `isCurrent()` guarantees; only the START cadence changes. |
| **Coalesced — a paint** | `utils/rafCoalesce.ts` | The effect is pure drawing (`PlotChart`, `useCanvasZoom`). The frame is the right unit: the last value before the browser paints is the only one worth drawing, and there is no result to keep. `peek()` exposes the pending value so steps within one frame compound instead of cancelling. |
| **Coalesced — a write** | `utils/debouncedSave.ts` | Write-behind autosave (boards, canvases, animations). Nothing waits on it, but a RESTORE writes the same state a user edit does — `duringRestore()` suppresses the echo for a window derived from the debounce, so the two can't drift apart. |
| **On release** | `@change` instead of `@input` | The effect is expensive and there is nothing to see mid-drag. `@input` still writes the value so the readout tracks the thumb; `@change` fires once, on release. See `PoolThrottle` and the napari-dots slider in `PopulationManager`. |

Three helpers rather than one because the three differ in what happens to superseded work: a request
keeps a result and must discard the stale one, a paint has no result at all, and a write has no result
but does have a restore to defend against. **Do not hand-roll a fourth** `setTimeout` + sequence-token
pair — that is what these were extracted from.

**Put the coalescing at the SINK, not at each call site.** The case that taught it: the napari bridge's
live pushes (`pushZView`, `pushLabelContour`), each with one scheduler at the one module that POSTed them,
so a second call site could not reintroduce the spam. Those pushes went with napari; the rule holds for
the next live endpoint. Same reflex as every other cross-cutting helper here: one
way to do it, and the second way is the bug. A slider three components away from the sink can't be
audited by reading either file — only the sink can hold the guarantee.

Enforced by `utils/continuousControls.test.ts`: it scans every SFC for range inputs, and a handler that
*calls* something (rather than writing a value or emitting) must name where its effect lands. (It also pinned the napari
live endpoints to their one owner; that check went when the endpoints did.) It cannot follow an `emit` into the parent — which is
exactly how the z-slider bug got in — so the sink-side rule above is the part that actually holds.

**A `ResizeObserver` callback may MEASURE, never write layout.** Same rule, structural version: a
callback that resizes an observed element during delivery is what the browser reports as
`ResizeObserver loop completed with undelivered notifications` — and it reports it after the FIRST
write, so a settle guard (`> 1px`) bounds the loop but never silences the message. Two fixes, by shape:
a plot that renders into its host uses `composables/usePlotResize.ts` (rAF + skip a render the size did
not ask for); a box that sizes ITSELF schedules the write through `rafCoalesce` (`CanvasPanel`'s square
panels — the gating plot panels — did it inline and that was the rail's mystery error). In DEV,
`utils/roLoopTrace.ts` wraps the constructor and names the observer that did it, ours or a dependency's.
Exemptions live in `continuousControls.test.ts` with a reason each, and a reason has to be about the
WRITE, not about looping.

**"It measures, it writes nothing" is the reason that fools you.** An observer reports the CONTENT box,
so sizing a CHILD from the measurement is a write to the parent's box whenever a scrollbar is involved:
grow the child past an `overflow: auto` box, a scrollbar appears, and the box the observer reports
shrinks — while the BORDER box never moves. The Movies player's zoom did exactly that, and it stayed
anonymous through a release because the trace compared border boxes only; it now measures the inner box
too and says "a scrollbar appeared or went". So the rule for a *measuring* callback: if the measurement
sizes anything inside the observed element, coalesce it like any other write. Both conditional
exemptions are pinned to their callback LINE, not to prose.

**Say that a slow result is coming.** A control whose effect is coalesced looks broken if nothing
changes for 200 ms. Pair it with the delayed spinner + stale dimming (see *Plot loading state* below).

---

## Tooltip placement — the side follows the target, not taste

**The rule.** A target that fills its column takes `.top` if it is a label or a row heading, `.bottom`
if it is the control. A narrow target — an icon button, a chip, a radio, a checkbox — keeps
`.left`/`.right`. Never write a bare `v-tooltip`. Enforced by `misplacedTooltips` in
`utils/uiCopy.ts`, ratcheted to zero.

**Why, from the positioner** (`directives/tooltip.ts` → `utils/anchorPosition.ts`) — this is not a style
preference, it is what the positioning does:

- It flips and clamps against the **viewport and nothing else**. It has no idea a panel exists.
- So on a target that spans its panel, sideways placement lands the tooltip *outside that panel by
  construction* — over the next column — and it counts as in bounds, because it is still on screen.
- `.top`/`.bottom` **centre the tip on the target horizontally**, so on a wide target it stays inside
  the target's own span, i.e. inside the panel. They also never cover the target. The sideways pair
  instead **centres vertically** on the target, so a two-line tip on a one-line row spills over the
  rows above and below.
- A **bare** `v-tooltip` is not "no opinion": no modifier means `right`, the same sideways placement.
- When the preferred side does not fit, the tip flips in PrimeVue's old order (top ↔ bottom;
  left → right → top → bottom; right → left → top → bottom), so a tip lands where it always did.

**Which of top/bottom.** Point the tooltip *away from the row's own content*: a label names the
control under it, so it takes `.top`; a control is named by the label above it, so it takes `.bottom`.
Either way the thing you were reading stays visible while the tip is up.

**This was 123 sites** before the rule existed (2026-08-22), because the requirement above used to say
"place it where it reads best — there is no default side". 26 were in `PlotOptions.vue` alone, where
every row tip landed on the plot it described; the one that surfaced it was a param label in
`ParamRenderer.vue`, whose `.param-row` is `flex-direction: column`, so the label is full panel width
and `.left` threw its tooltip onto the task list.

**Do not reach for a nudge to the other side** when a tooltip is in the way — that is the hand-rolled
fix this rule replaced, and it just moves the overlap. Two related failures have their own detectors,
because neither is about placement: `duplicateTooltips` (a control repeating its heading's tip) and
`nestedTooltips` (a tipped control inside a tipped row, so hovering fires both). All three live in
`utils/uiCopy.ts` — see [`docs/ui/COPY.md`](ui/COPY.md) → *Tooltip coverage* for the presence half.

**Placement is only half of it — the width has to be measured on the right element.** The
positioner measures the `.cc-tooltip` *root*. A `max-width` on the inner `.cc-tooltip-text` does not
widen the box it measures — the text just overflows it, and every placement is off by the difference.
With PrimeVue (whose Aura preset capped the root at 200px) that put a 280px `.left` tip 80px *past* its
target's left edge, completely hiding the module pages' CSV button under its own tooltip (2026-08-22).
**Size `.cc-tooltip`, never `.cc-tooltip-text`** — including per-tooltip overrides, which anchor on
the root (`.cc-tooltip.qc-tip`). Enforced by *tooltip sizing* in `utils/cssScenarios.test.ts`.

**`InlineNote` has no placement knob**, deliberately: it is fixed at `.bottom`, because a note
annotates the control above it. It used to take a `placement` prop that passed `position` inside the
tooltip *value* object — which PrimeVue reads only off `options.arg`, never off the value — so all
seven call sites that set one were silently getting the `alignRight` default.

---

## Icons — one meaning per glyph, and the glossary is the reference

`frontend/src/lib/iconLegend.ts` is THE list of what every glyph in this app means, grouped by family.
**Consult it before choosing an icon**: find the meaning you need and use its glyph, or — if the meaning
is genuinely new — add an entry saying what it means. Users read the same list from the **key** in the
header (Help ▾ → What the icons mean, rendered by `IconLegendDialog.vue`).

It cannot rot, because `iconLegend.test.ts` scans every glyph actually rendered under `frontend/src`
(comments stripped) and fails when one is **missing from the list**, or **listed and rendered nowhere**.
A new icon therefore fails the suite until somebody says what it means.

**The glyphs are Lucide** (ISC, https://lucide.dev/icons), vendored: each legend entry names its
Lucide glyph (`lucide: 'trash-2'`, `fill: true` for the few solid shapes), and `pixi run icons`
(`scripts/vendor_icons.mjs`) writes `frontend/src/icons.css` — one CSS mask per `pi-*` class, in
`@layer cc-base` with a 1rem baseline. So an icon is still `<i class="pi pi-trash">` and still takes
`color` and `font-size` like the old icon font. The glyph is painted on the `<i>`'s `::before`, so a background, padding or radius on the `<i>` (a badge's backing disc) sits behind it, as with the font. The `pi-*` names are PrimeIcons' (the set before,
retired with PrimeVue — `docs/todo/PRIMEVUE_RETIRE_PLAN.md`), kept so no call site changed. The test
also fails when `icons.css` drifts from the legend, or two meanings map to one Lucide glyph.

Two rules, both learned the hard way in the 2026-08-17 audit (126 glyphs, ~600 uses):

- **One meaning per glyph.** `pi-replay` meant both "run it again" (task re-run, notebook restore) *and*
  "cancel" (the canvas confirm pairs' Keep button, now `pi-undo`). `pi-sliders-h` meant both "Settings"
  and "browser viewer controls" — 40 px apart in the same sidebar; Settings is now `pi-cog`. A cog
  labelled "Run history" is now `pi-history`.
- **One glyph per meaning.** The busy state was split almost exactly 50/50 between `pi-spin pi-cog` (29
  uses) and `pi-spin pi-spinner` (28) with nothing choosing between them; it is now **always
  `pi-spin pi-spinner`**, which frees `pi-cog` to mean only settings/options. `pi-spin` is a *modifier*,
  not a glyph. "Edit" was split between `pi-pencil` and `pi-file-edit`; it is `pi-pencil`.

## Colour schemes — what a scheme overrides, and what it must not

A colour scheme is one block of token values on `:root` (e.g. `:root[data-theme="light"] { … }`); no
component changes. That holds because **component CSS contains no colour literals** —
`findColourLiterals` in `utils/cssScenarios.test.ts` fails on any hex / `rgb()` / `white` / `black` in a
`<style>` block or an inline `style=`. Every colour reads a token from one of two groups in `style.css`:

- **Scheme-following** — a scheme gives each a new value: surfaces and text (`--cc-bg`, `--cc-surface-*`,
  `--cc-text*`, `--cc-border*`), the accent/stage/primary families, `--cc-shadow` / `--cc-shadow-soft` /
  `--cc-backdrop`, `--cc-wash` / `--cc-wash-strong` (hover washes — white on dark, so a light scheme
  makes them dark), and `--cc-ink-*` (a hue that reads *as text* on the scheme's surfaces: red, amber,
  green, blue, cyan — a light scheme darkens each). `--cc-tint-*` are `color-mix()`es of
  `--cc-danger` / `--cc-warn` / `--cc-sev-ok` / `--cc-dot-info`, so they follow for free.
- **Fixed** — a scheme leaves them alone, because what is underneath is not the page: `--cc-hud-*`
  (chips, halos and marks over microscopy pixels and plot canvases, which are dark in any scheme —
  severity on a chip is `--cc-hud-fail` / `--cc-hud-warn`, never `--cc-sev-*`, which darken in light),
  `--cc-media-bg`, `--cc-on-solid` / `--cc-on-bright` (ink on a filled control — the fill decides),
  `--cc-paper*` (an exported or printed figure is white), `--cc-swatch-edge`, `--cc-claude-mark`.

`.cc-light` re-inks a subtree onto paper for an export — put it on the capture host; it is not a scheme.
Plot figures keep their own dark/paper pair (`plots/overlays.ts` → `plotTheme`) — a per-plot option,
not the app's scheme. JS that must *compute* with a scheme colour (contrast for module tags) reads it
live with `tokenColour()` (`utils/colour.ts`), so it follows too. A colour that is not the app's to
theme (a data ramp, a figure ground, an external asset's paper) carries `/* COLOUR-OK: reason */`.

Two schemes ship: **Light** (the default — `DEFAULT_COLOUR_SCHEME`; `:root[data-theme="light"]`
in `style.css`, its contrast figures in the block's comment) and **Dark** (no attribute — `style.css` is
dark-first). A profile that already stored a scheme keeps it. The user switches with one click from the
avatar menu (the item names the scheme it goes to) or picks in Preferences → Interface → Appearance; it
is a per-user choice, so it lives with the profile's preferences, not on the machine-wide Settings page. It is kept per profile (`colourScheme` in `stores/settings.ts`) and put on
`<html>` by `main.ts` before the first paint (`utils/colourScheme.ts`). The light severity hues are
chosen for AA contrast and pass the CVD check below.

**Text colours read on every ground, and a test holds them there.** `utils/schemeContrast.test.ts`
requires every coloured-text token ≥ 4.5:1 (WCAG AA) on `--cc-bg`, `--cc-surface-1` and `--cc-surface-2`,
and every fill against its ink, in each scheme. In the light scheme this and the colour-blind check pull
against each other (both want room on a dark-enough ground); the light state colours are the nearest set
that satisfies both. The Next button's text is the fixed dark `--cc-on-primary`, not `--cc-bg`.

**State colours are colour-blind safe, and a test holds them there.** `utils/cvd.test.ts` reads each
scheme's values from `style.css` and requires every pair within the severity set (ok / warn / fail /
`--cc-active`), the status ink (red / amber / green / blue), `--cc-warn` vs `--cc-danger`, and the
identity hues against the states (accent, Kiwi), to be ≥ ΔE 8 under protan- and deuteranopia and ≥ 15 for normal vision (Machado 2009 simulation,
OKLab ΔE — `utils/cvd.ts`, cross-checked against the dataviz validator). Labelled category ink (cyan)
is held to the 6 floor. Failing pairs kept on purpose are listed with their reason in `ACCEPTED`
(Kiwi ↔ ok-green; accent ↔ active in light). The four stage colours always sit beside their name and are
not in the check. The status dots alias the severity set, so there is one "ok" colour.

**Colours drawn from script.** Canvas and SVG built in TypeScript can't read CSS, so the CSS guard can't
see them. Chrome there reads the scheme through `tokenColour(name, fallback)` (`utils/colour.ts`), an inline
`var(--cc-*)` style, or `plotTheme(dark)` for plot ink/ground; a colour that is rightly fixed (a data
palette, an export ground, a mark over the image) is a named constant in one home — `plots/fixedColours.ts`
(paper, over-image, track tones, neutral fallbacks) or a palette file — never a literal at the call site.
`findScriptColourLiterals` allows literals only in those homes (`cssScenarios.test.ts`); `COLOUR-OK:`
marks a computed one (a ramp stop). **Plots follow the app scheme** on screen (`usePlotDark()` →
`plotTheme`); every export — PNG, SVG, board PDF — is light. There is no per-plot dark/light option.
New populations take `POPULATION_PALETTE` (`plots/plot.ts` = `population` in `palettes.json` = the Julia
list): 12 colours, each ≥ 3:1 on the dark plot ground and black images and ≥ 2:1 on white exports (3:1 on
both ends forces garish high-chroma hues); the first 6 near the agents-pane Tol bright badges. Colour-blind
safe to 8 — protan, deutan and tritan — the last 4 at the labelled floor (a pop's name is the second cue).

**Few hues, not one per thing.** The palette was cut so the check can hold: one AI colour (`--cc-kiwi`,
Kiwi and Claude Code alike; Claude's mark *on data* stays the annotation magenta) — except where the two sit side by side
(the `ClaudeWaysIn.vue` cards, the Claude Code column of Kiwi's `?` table), where Claude Code wears its clay (`--cc-claude`) so the pair reads as two tools, and the Viewer
launcher and the Checks cluster frame are neutral — their icon and label carry them — and so is selection
(`--cc-selected` = the text colour). A new surface
reuses a role's colour; a new hue must join a group in `cvd.test.ts`. There is no orange ink: on a light ground, at
text contrast, it cannot be told from amber — the clay is the one exception, and only because those places
are labelled and carry no state (its severity pairs are accepted in `cvd.test.ts`).

Adding a scheme: an entry in `COLOUR_SCHEMES` and one `:root[data-theme=…]` block overriding the scheme-following tokens, and the contrast checks each token's comment records (white on
`--cc-accent-fill` ≥ 4.5:1, ink on surfaces, …). The legend (`lib/colorLegend.ts`) resolves its
swatches live, so it shows the active scheme.

## Colours — one meaning per token, and the glossary is the reference

Sibling to the icon glossary. `frontend/src/lib/colorLegend.ts` is THE list of what every colour this
app assigns a meaning to — the severity trio, the accent family, surfaces + ink, the qualitative
palettes and the heat ramp — grouped by family. **Consult it before hard-coding a new hex or picking
a palette**: find the meaning you need and use its token, or — if the meaning is genuinely new — add
an entry saying what it means. Users read the same list from the **palette** in the header
(`pi-palette`, beside the icon key, rendered by `ColorLegendDialog.vue`).

It cannot rot, because `colorLegend.test.ts` scans two sources:
- every colour `--cc-*` token declared on `:root` in `style.css` must be listed (and every listed
  `--cc-*` token must still be declared);
- every palette, the heat ramp, and every entry in `trackColorModes` in `palettes.json` must be
  listed (and every listed one must exist in the JSON).

Two rules, mirroring the icon rules:

- **One meaning per token.** `--cc-warn` (legacy) and `--cc-sev-warn` (canonical severity) look
  similar and cover overlapping ground, but each has its own line and its own use site.
- **One token per meaning.** If a new surface wants "the app talking to you", it uses `--cc-guide`
  and does not introduce a second whitish variable. Same rule that got applied to `pi-palette` for
  icons — one glyph, one thing.

**Severity is the special case.** Colour is never the sole cue on QC state: the severity trio pairs
with the icon-glossary shapes (`pi-check-circle` / `pi-exclamation-triangle` / `pi-times-circle`)
routed through `lib/severity.ts`. See *Severity (QC / traffic-light)* above.

**Palette + track modes are the shared spec.** `palettes.json` is read by both the browser look and
the Julia offline movie renderer (`api/src/overlay_author.jl`), pinned by a parity test on each
side. Editing the JSON is the edit — a colour changes in a browser look AND in a rendered movie
without touching `.ts` or `.jl`. See `docs/todo/VIEWER_PARITY_PLAN.md`.

## Modals & dialogs — always use `BaseModal`

**Every centred modal/dialog is built on `frontend/src/components/BaseModal.vue`. Never hand-roll an
overlay (`position:fixed; inset:0`)** — that copy-paste produced four near-identical shells before this
existed. There is no component library to reach for (PrimeVue was retired — `docs/todo/PRIMEVUE_RETIRE_PLAN.md`).

`BaseModal` provides the dimmed overlay, the centred surface box, the header (icon + title + ✕), and
close-on-✕ / click-outside / **Escape**. You provide the content via slots.

- **Props:** `title` (string), `icon` (an icon class, e.g. `pi-box`), `width` (CSS, default
  `480px`), `height` (optional fixed CSS height; omit to size to content, capped at `90vh`).
- **Slots:** default = the scrolling **body**; `#footer` = pinned action row; `#toolbar` = a pinned row
  under the header (search bars, tabs, breadcrumbs); `#title` = override the whole title area (e.g. to
  add an info-dot tooltip). The body scrolls; header/toolbar/footer stay pinned.
- **Emits:** `close` — the host owns visibility (`v-if` + `@close`).

Minimal dialog — copy this:

```vue
<script setup lang="ts">
import BaseModal from './BaseModal.vue'
const emit = defineEmits<{ (e: 'close'): void }>()
</script>

<template>
  <BaseModal title="My dialog" icon="pi-cog" width="520px" @close="emit('close')">
    <div style="padding: 1rem">…body…</div>            <!-- scrolls -->
    <template #footer>
      <span style="flex:1" />                            <!-- push buttons right -->
      <button class="cc-btn cc-btn-ghost cc-btn-dense" @click="emit('close')">Cancel</button>
      <button class="cc-btn cc-btn-primary cc-btn-dense" @click="…">Save</button>
    </template>
  </BaseModal>
</template>
```

Host it with `v-if`: `<MyDialog v-if="show" @close="show = false" />`. Put dialog-specific CSS in the
child's scoped `<style>`; the shell (overlay/box/header/footer) is BaseModal's — don't restyle it.
Working examples: `PackagesDialog.vue` (toolbar + body), `PhysicalSizeDialog.vue` (`#title` slot +
footer), `FileBrowser.vue` (toolbar + footer), `ClaudeOverviewDialog.vue` (a static how-to — content
from `lib/claudeOverview.ts`, opened by the `?` button in Kiwi), `ImageMetadataDialog.vue`
(read-only "everything we know about this image" — original source file path + dimensions/calibration/
channels/files/attrs, opened by the info icon on every `ImageTable` row). *(An in-canvas overlay
like `GateOverlay` is a different thing — that's `position:absolute` inside a plot, not a modal.)*

### No native browser dialogs — use `ConfirmButton` for confirms

**Never use `window.confirm` / `alert` / `prompt`.** Native dialogs look out of place (OS-styled, not
our theme), block the JS thread, and can't be positioned or styled. For a destructive-action confirm,
use **`frontend/src/components/ConfirmButton.vue`** — a logic-only wrapper with a **scoped slot**: the
first click arms it and the **same button flips in place** — danger fill + `pi-exclamation-triangle`,
**same label** (so it never changes width under the cursor), and the armed tooltip says what the second
click does; `@confirm` fires only on the second click. **There is
no Cancel button and no Confirm + Cancel pair** — two buttons sprouting next to the trigger read as two
new choices and confused users. Walking away is the cancel: it auto-disarms on an outside click or
after a timeout.

**The host renders the button** (via the slot props `{ armed, arm, confirm, press }` — `press` arms when
idle and confirms when armed; `arm`/`confirm` are for hosts that do work on arming, like Quit counting
running tasks or Prune's dry run), NOT the
component — this is deliberate: a child component's rendered DOM does **not** receive a parent's
*scoped* CSS, so if `ConfirmButton` rendered the button, host `.footer-btn` / `.btn-danger` styling
wouldn't reach it (this bit us once — the Quit button rendered unstyled). Rendering the buttons in the
host keeps them in the host's style scope. The wrapper is `display:contents`, so the buttons lay out as
if direct children of the host.

```vue
<ConfirmButton @confirm="doClear" v-slot="{ armed, press }">
  <button class="cc-btn cc-btn-dense" :class="armed ? 'cc-btn-danger' : 'cc-btn-ghost'" @click="press"
          v-tooltip.bottom="armed ? 'Click again — delete every reply' : 'Delete every reply'">
    <i class="pi" :class="armed ? 'pi-exclamation-triangle' : 'pi-trash'" /> Clear replies
  </button>
</ConfirmButton>
```

`needsConfirm=false` makes `arm` fire immediately with no arm step (e.g. closing an already-empty
board). Used by the sidebar/Settings **Quit** and the board close in `TabbedCanvas`. For a bigger
modal decision (not a single button), use `BaseModal`.

#### Delete affordance — `ConfirmDeleteButton` (the app-wide standard)

For a **destructive icon delete** (label set, population, attribute, notebook, chain, node, …) use
**`frontend/src/components/ConfirmDeleteButton.vue`** — the ONE delete affordance. It's a single icon
button that arms on the first click (**trash → warning triangle, solid danger fill**) and fires
`@confirm` on the second (the pattern D picked as the standard). It **wraps**
`ConfirmButton` for the arm/confirm/dismiss logic and renders its own self-contained chrome (`.cc-del`)
— self-styled *because* it must look identical everywhere (and hosts' scoped `.opt-btn`/`.pm-icon`/
`.wb-btn` classes can't reach a button rendered inside it anyway). Don't hand-roll a per-site
icon-flip or a Confirm+Cancel pair for deletes; that inconsistency is exactly what this replaced.

```vue
<ConfirmDeleteButton title="Delete population"
                     armed-title="Click again to delete this population"
                     @confirm="deletePop(path)" />
```

Props: `title` / `armedTitle` (tooltips), `disabled`, `needsConfirm`, `autoDismissMs`; default slot →
a text label beside the icon (e.g. "Delete set"). Tooltip position is the directive's default + its
out-of-bounds flip (a `tip` prop can't drive position — dynamic directive modifiers aren't possible).
For a host with a **hover-reveal** row action, target the inner button with `:deep(.cc-del)`. Whole-set deletion (`SetBar`) names the set in its armed tooltip — it is still the
same single flip-in-place button, not a Confirm + Cancel pair.

### Coord-fixed plots — 1:1 square

Plots whose axes must stay isotropic (the cluster **UMAP**, the **gating** scatter) render as a
**1:1 square**, so the embedding/flow cloud never warps and HTML overlays (centroid labels, facet
titles, gate labels) line up with the canvas dots.

- **`components/plots/SquarePlot.vue`** — the shared square *primitive*: a container-query box sized to
  `min(100cqw, 100cqh)`, centred. Use it to square a plot whose canvas fills the box with no internal
  padding (UMAP wraps its plot in it).
- **Gating** can't use `SquarePlot`: (a) its axis labels live in the capture box's asymmetric padding
  and the PNG export reads `.panel-plot`'s `offsetLeft/Top` (zoom-immune), so a positioned wrapper /
  squaring the *outer* box would break the export or leave the *dots* rectangular; (b) `SquarePlot`'s
  container-query needs a **definite parent height**, which the montage tiles (content-driven height)
  don't have. So `GateScatterCell` squares **`.panel-plot`** with **`aspect-ratio: 1`** — ONE method
  across both gating contexts (the gate module page *and* the montage tiles).
- **`CanvasPanel :square="true"`** — the shared **resize-box** logic: snaps a *free-floating* panel's
  height to its width on resize so the square plot fills it with no blank space. The resize GESTURE
  itself produces the square (`utils/panelResize.ts` → `squareRect`: the grabbed axis drives the side,
  a corner follows whichever axis moved further); a snap applied a frame after the drag fought every
  pointermove of an N/S drag and made the plot flicker. `enforceSquare` only settles an odd saved size. Used identically by the
  gate plot + pairs panels (pass it directly) and the UMAP (opts in via `interactiveViews.ts` →
  `square: true`, forwarded by `InteractivePanel`). No-op when docked (the board grid owns slot size) or
  collapsed. This is the "same 1:1 resize box for gating and UMAP".

---

## Floating panels — `FloatingPanel`

**A floating, draggable, resizable, collapsible box that floats above the app content
(`position: fixed`).** Use it for tool controls that should be reachable on any page rather than
pinned into the sidebar. `frontend/src/components/FloatingPanel.vue` is generic; e.g. the **Lab log**,
mounted in `App.vue` and toggled by a persisted setting:

```vue
<FloatingPanel v-if="settings.labLogPanelOpen" title="Lab log" icon="pi-book" storage-key="lablog"
               @close="settings.labLogPanelOpen = false">
  <LabLogPanel />
</FloatingPanel>
```

- **Parent owns visibility** (`v-if` + `@close`); the panel owns position/size/collapsed/maximised,
  persisted per `storageKey` under `cc.floating.<storageKey>` (reopens where you left it). Drag by the
  header, resize from the bottom-right grip, collapse to header-only, **maximise** (button, or
  double-click the header). Maximised fills the width and everything below the app header; the panel
  neither drags nor resizes in that state, and `x/y/w/h` keep the restore geometry so un-maximising
  returns it where it was, even across a reload.
- **The top bound is the app header, not zero** — `utils/panelBounds.ts`. Panels stack from
  `PANEL_Z_BASE` = 60 and `AppHeader` is `z-index: 100`, so a panel dragged above the header's bottom
  edge is not merely hidden: the header paints over it and eats its pointer events. The first thing to
  disappear is the panel's own header, which is the only handle you can drag it back by — so the panel
  became **unrecoverable without clearing localStorage**. The bound was `0` in two places (the drag path
  and the mount/resize path); both are now one call, and a panel saved in the bad position self-heals on
  next mount. **Don't reintroduce a bare `0`, and don't inline the maths a third time** — the pure
  version is unit-tested (`panelBounds.test.ts`).
- **Stacking** — panels start at z-index 60 (above content and the right panel, below
  modals/console) and are ordered **most-recently-touched on top**: opening a panel or pressing
  anywhere inside it raises it above its siblings, so two open panels no longer stack by DOM
  declaration order. The ordering lives in [`utils/panelStack.ts`](../frontend/src/utils/panelStack.ts)
  (`PANEL_Z_BASE` + one step per open panel, always well below the modal layer); `FloatingPanel`
  binds the result inline, so don't reintroduce a flat `z-index` in its stylesheet.
  **While a module page's plot canvas is maximised** (`.is-plots-maximised`, z 200, covers the header
  and sidebar) the whole stack lifts to `PANEL_Z_LIFTED` = 210, and the header's launchers
  (`HeaderLaunchers.vue`) appear in the maximised set row — so Viewer / Lab log / Help / Kiwi stay
  openable and on top there.
  Point-out marks (`PointerBubble`, Kiwi's and Claude's "look here") on page content sit at
  `PANEL_Z_BASE - 1` — under every panel, so an open Kiwi / Viewer / Lab log covers them; a mark on
  something inside a panel stays above the panels, or its own panel would hide it.
- Rationale: the viewer controls grew (populations, tracks, colour-by + legend) and crowded the left
  nav; a floating panel frees the nav and lets you place the controls beside the napari window.

## View legend — `ViewLegend` + `utils/viewLegend`

The shared **legend backbone** for describing what a napari view shows as colour swatches — image
**channels** (by colormap), **populations**, and a categorical **colour-by**. One model, many consumers
(the analysis-board image strip, the animation page, later movie overlays), so a colour reads the same
everywhere.

- **`utils/viewLegend.ts`** (pure, unit-tested) — `LegendItem`/`LegendSection` types; `channelLegend(layers)`
  (visible single-hue channel layers → swatches, via `napariColormap.ts`); `viewLegendSections({channels,
  populations, colourBy})` (drops empty groups, stable channel→pop→colour-by order).
- **`components/ViewLegend.vue`** — presentational: renders `LegendSection[]` as grouped swatches.
  Style-light (text inherits `color`, sizes with parent `font-size`), so each host styles it via its
  container (e.g. the image-strip overlay makes it white-on-dark). Section headings show only when there
  is more than one section.

The viewer panel's **colour-by** legend is deliberately NOT this component — it's an *editor*
(recolourable swatches), not a static legend.

## Pinia array reactivity

Use `splice()` to mutate arrays in place inside setup stores.
**Do not** replace the ref (`store.items = store.items.filter(...)`) — Vue loses reactivity.

---

## Adding a new module page

A module page is the full screen that opens when the user clicks a sidebar item.
The standard layout is: **image panel** (left) + **right panel** (task runner, metadata editor, or a custom panel), the right panel running the page's full height. The image panel opens with the **set row** — `SetBar inline` (set, recipe, and on Manage images the New / Rename / Delete icons), the counts, the checks, the row filters and a **⋯ menu** (CSV export, the processed-with filter, maximise, copy set ID) — then the **result line** (`utils/resultLine.ts`: the last run on this page and its outcome, from the run logs, with a link to Tasks) carrying the page's `#actions` (Correct labels / tracks, Import's copy / move / remove). Then the image table and the plots. Layout spec: `docs/todo/GUI_LAYOUT_PLAN.md` (M3).
A custom right panel builds its blocks from `.cc-panel-section` (divider between sections, eyebrow heading via `.cc-panel-heading`), the same as TaskRunner — never bordered boxes (`docs/ui/PRIMITIVES.md` → right-panel section). Sections run edge to edge: the panel root has no padding or gap of its own.

**Convention — attributes + filtering.** Every module page **except Import** must show
attribute columns and allow filtering by them: pass `:show-attrs="true" :show-filter="true"`
to `ModuleLayout`. Import is the only exception (images are imported there, before attrs
exist) — it uses `:show-filter="false"`. Metadata shows attrs but omits the filter (it's
where attrs are edited). Pages that operate on a single image (e.g. gating) add
`:single-select="true"` — this is independent of attrs/filter and composes with them.

### 1 — Create the Vue file

Use `ModuleLayout` (see below). The minimal template is:

```vue
<!-- frontend/src/modules/SegmentModule.vue -->
<script setup lang="ts">
import ModuleLayout from '../components/ModuleLayout.vue'
import TaskRunner from '../tasks/TaskRunner.vue'
import { useTaskDefs } from '../composables/useTaskDefs'

const { defs, reload } = useTaskDefs('segment')   // category = the task JSON's fun_name prefix
</script>

<template>
  <ModuleLayout module="segment" :show-attrs="true" :show-filter="true">
    <template #right="{ selectedUids, selectedNames }">
      <TaskRunner :defs="defs" :on-reload-defs="reload" module="segment"
        :selected-uids="selectedUids" :selected-names="selectedNames" />
    </template>
  </ModuleLayout>
</template>
```

**Props to consider:**

| Prop | Default | When to change |
|------|---------|----------------|
| `module` | — | Always set; passed to ImageTable for per-module column config |
| `allow-manage` | `false` | `true` for Import (New/Rename/Delete set controls visible) |
| `show-attrs` | `false` | `true` for modules where attr columns (treatment, genotype…) are useful |
| `show-filter` | `true` | `false` for Import and other modules where filtering doesn't apply |
| `no-set-hint` | `"Select a set…"` | Custom empty-state message |

**Slots:**

- `#actions="{ hasSet, setUid, selectedUids, selectUids }"` — items injected into the action bar before the image count (e.g. "Add images" button). `hasSet` is `true` when a set is active — use it to disable the button. The selection is passed in so a bar item can **act on it** (Import's Copy / Move / Delete, see *File operations*); `selectUids([])` clears it afterwards.
- `#right="{ setUid, selectedUids, selectedNames }"` — the right-hand panel. All three slot props are computed inside `ModuleLayout`; the module page does not need its own refs for them.
- `#plots="{ setUid, selectedUids, selectedNames, selectUids, orderedUids }"` — **the module's plot canvas.** `ModuleLayout` wraps it in ONE consistent, collapse-persisted `CollapsibleSection` (label via the `plotsLabel` prop, default `'Plots'`). **Do not wrap it yourself** — this is what makes every module page's plot canvas collapse the same way. This is the canonical place for the summary/gating/cluster canvas. `selectUids(uids)` drives the table selection from the canvas; `orderedUids` is the visible image list in table order (filtered/hide-excluded applied) — used by the gating prev/next (`«`/`»`) buttons to step selection through the list; stepping keeps the current segmentation (value_name), so one vn can be gated across a batch.
- `#below-table="{ setUid, selectedUids, selectedNames, selectUids }"` — extra *custom* content below the plots (rare). Wrap each piece in `<CollapsibleSection>` yourself; multiple sections supported.

If you need the active set in the module page itself (e.g. Import's file-browser guard), import `useProjectStore` and call `project.activeSet()` directly.

### Adding the plot canvas below the image table

Put the canvas in the `#plots` slot — nothing else. `ModuleLayout` gives it a consistent, collapsible, **collapse-persisted** section (per module, under `cc-plots-open:<module>`); pass `plots-label` to rename the header:

```vue
<ModuleLayout module="behaviourAnalysis" :show-attrs="true" plots-label="Plots">
  <template #plots="{ selectedUids }">
    <SummaryCanvas :image-uids="selectedUids" module="behaviourAnalysis" />
  </template>
</ModuleLayout>
```

Every module page uses this same slot, so the plot canvas collapses identically everywhere — don't hand-wrap a `CollapsibleSection` in the module (that's exactly the divergence this replaced: SegmentModule once rendered its canvas un-collapsible). The image table itself is in a `CollapsibleSection` ("Images") managed by `ModuleLayout`; all sections scroll together and the panel collapses horizontally with the ‹/› button.

`CollapsibleSection` props:
- `label` — section heading (uppercased in the toggle bar)
- `defaultOpen` — whether open on mount (default: `true`)
- `maxHeight` — CSS `max-height` for the body (default: `'320px'`; pass `'none'` to allow full growth). With `'none'` the body is `overflow-y: visible` (not a scroll container) so a `position: sticky` descendant sticks to the outer page scroll instead of a box that never scrolls.
- `storageKey` — when set, the open/closed state persists in localStorage under this key (the `#plots` wrapper uses this so a collapsed canvas stays collapsed across navigation)
- `sticky` — the toggle bar pins to the top of the enclosing scroll box while the body scrolls under it, so a long section collapses without scrolling back up. Needs `maxHeight="none"`. ModuleLayout's "Images" section sets it. The bar's height goes to the body as `--cc-sticky-above`, so a SelectionTable `stickyHeader` inside stops below the bar — even inside a `fit="content"` wrapper, whose `overflow-x` traps CSS sticky (the header is then lifted by hand, `utils/stickyHead.ts`).

### Two-half side panels — `usePaneExpand` + `PaneExpandBar`

A recurring **scenario**, not a widget: a right-hand panel made of two halves that, on a laptop screen,
don't fit together. Every panel that has this shape uses the same primitive:

| Panel | Top half | Bottom half | Storage key |
|---|---|---|---|
| `tasks/TaskRunner.vue` (every module page) | function + params + run + pool | the module's task list | `cc-taskrunner-pane-v2` |
| `modules/batchmovies/BatchMoviesPanel.vue` | the movie config | the batch's task list | `cc-batchmovies-pane` |
| `modules/animation/AnimationPanel.vue` | the animation controls | the module's task list | `cc-animation-pane` |

**One half at a time, never both** — `top` (the default) or `bottom`, persisted per panel. A split view
used to exist; with long param lists it left neither half usable. A click on the showing half's button
flips to the other, so there is no state the user can't click out of; a stored `split` reads as the
default. The top half stands in for the hidden list with **`tasks/TaskSummaryLine.vue`** under its
action button — "2 running or queued" / "Last run 3m ago · 4 done", and a **Tasks** link that switches
to the list (GUI_LAYOUT_PLAN M4). The recipe is the mode on the root plus one CSS rule per half:

```ts
const { pane, toggle } = usePaneExpand('cc-mypanel-pane')
```
```vue
<div class="mypanel" :class="'pane-' + pane">
  <PaneExpandBar :pane="pane" top-label="movie config" bottom-label="task list"
                 top-icon="pi-cog" bottom-icon="pi-bars" @toggle="toggle" />
  …
```
```css
.mypanel.pane-bottom > .my-config { display: none; }   /* list showing → hide the top half */
.mypanel.pane-top    > .my-tasks  { display: none; }
```

- **A rule per half, not a guard per element.** A half is usually several sibling elements, so
  `v-show` on each means a section added later is silently left visible — the rule matches by class and
  covers it. Give a single-component half a plain wrapper div (`BatchMoviesPanel`'s `.bm-tasks`) rather
  than reaching into the child's root from scoped CSS.
- **Never `v-if`.** Unmounting a config half discards whatever its children have fetched (population
  lists, model lists) and refetches on the way back. `display: none` keeps them alive.
- **The bar owns the tooltip wording**, so every panel phrases the action identically; the consumer only
  names its halves (lower-case, short — they go straight into "Show the …").
- **Growth is the consumer's** — the primitive decides what's visible, not how the survivor uses the
  space. `TaskRunner`'s `params-section` grows to fill the runner (`flex: 1`, no cap); the movie panels
  scroll themselves (`.bm` / `.ap`), and their task wrappers take `min-height: 0` since the list is alone.
- Anything in **neither** half stays visible in every mode — `BatchMoviesPanel`'s restore notice sits
  above the bar for that reason.
- **The bar's default slot is a readout for the hidden half.** `TaskRunner` shows `3 running · 1 queued`
  there while the task list is hidden (and nothing when it's showing, which would just restate the list).
  One line, `.cc-readout`, no new row — the bar is already paid for.

### Collapsible side panels — `CollapsiblePanel`

The panel *around* those halves. A right-hand panel with a full-height handle on its left edge that
folds the content away, and a drag strip that resizes it. `components/CollapsiblePanel.vue`:

```vue
<CollapsiblePanel storage-key="cc.movies.width" label="movie list" :default-width="320">
  …content…
</CollapsiblePanel>
```

- **Collapse is ONE shared flag** — `settings.rightPanelCollapsed`. Folding the panel away on one page
  folds it on all of them, which is what module pages have always done; a new panel joins that rule
  rather than teaching the user a second one. Don't add a per-panel collapse key.
- **Width is per panel** (`storageKey` → localStorage). Panels hold different things, so one shared
  width would be wrong for all of them. `defaultWidth: null` (the default) sizes to content until the
  user drags — that is how module pages behave when they don't set `rightDefaultWidth`.
- `label` is what the panel holds, lower-case, and goes straight into "Show/Hide …".
- **`v-show`, never `v-if`** for the content — same reason as the two-half rule above.
- The drag half is `composables/usePanelResize.ts`, which `TaskRunner`/`MetadataPanel` still use
  directly (they resize but don't collapse). Bind its `widthStyle`, not `width`: an auto-width panel
  has no number, and every consumer would otherwise spell the same null check.

**Popovers — use `TeleportPopover`, don't hand-roll an absolute one.** Any ⚙/dropdown popover that
lives inside a panel (canvas, table, plot) WILL be clipped by the panel's `overflow`/scroll/transform.
`TeleportPopover` (`components/TeleportPopover.vue`) teleports to `<body>` so it escapes all of that,
positions `fixed` from an anchor element, re-anchors on scroll/resize, carries the `.cc-dark` theme
tokens, and dismisses on outside-click/Escape. Usage: `<TeleportPopover v-model="open" :anchor="btnEl"
placement="bottom-end">…</TeleportPopover>` where `btnEl` is a template ref on the trigger. The
popover owns only the shell (surface/border/shadow/position); the slot supplies the content + its own
inner styling. It clamps to the viewport and flips above when there's no room below. Reuse this rather
than another absolute/fixed popover that will clip or need its own dismiss/positioning logic — it is
the single implementation, used by the image-strip settings, the image-table run-log cog, the board
grid-size + custom-plate popovers, the summary-plot options, the gating-strategy options, and the
gate-pairs channel picker.

### 2 — Register the route

`frontend/src/main.ts` — **lazy-load the component** (see *Route-level code splitting* below); do **not**
add a static `import` at the top:
```ts
{ path: '/segment', component: () => import('./modules/SegmentModule.vue'), meta: { label: 'Segment' } },
```

#### Route-level code splitting

Every module page uses `component: () => import('./modules/…')` so each becomes its own chunk fetched on
navigation, not part of the initial `index` bundle. This matters: eagerly importing all pages once put
the whole app (Chain whiteboard + `@vue-flow`, the plot stack, every modal) into a single ~1.2 MB chunk
at boot; lazy routes cut the **initial** JS to ~240 KB (~54 KB gzip, an ~87% drop). A new page **must**
follow the lazy form — a static top-of-file `import X from './modules/X.vue'` silently pulls that page
(and its deps) back into the boot bundle.

Same rule for a **heavy library used on one screen**: dynamic-import it at the call site rather than at
module top, so it splits into its own on-demand chunk. Precedents: `@observablehq/plot`
(`await import('@observablehq/plot')` in `PlotChart`/cluster panels) and `pdf-lib`
(`await import('pdf-lib')` inside `plots/pdf.ts`'s export function — loads only when the user exports).

### Kept-alive pages — a page with plots goes in `KEPT_ALIVE_PAGES`

Every page with plots is kept alive across navigation (`App.vue` → `KEPT_ALIVE_PAGES`, a `<KeepAlive
include>` by SFC name). Leaving the page and coming back shows its plots as they were, with no refetch.
Before this, every page switch unmounted every plot and refetched it. The cache is keyed by project, so
switching project drops every kept page, and `max` evicts the least-recently-visited page. **A new
page with plots goes in the list.**

A kept page is hidden, not unmounted. `composables/useKeepAlive.ts` is what keeps a hidden page
inert. Most of it is automatic; three things are yours:

- **Reactive work is paused automatically.** One app-wide mixin (`keepAlivePause`) pauses each
  hidden component's effect scope. A watcher whose source changed while the page was hidden runs
  **once** on return, with the latest value. That is what stops a hidden page refetching on every
  image click, task finish or gate edit. The catch: intermediate values are dropped. A watcher that
  must see a *transition* (a→b→a) watches a monotonic counter instead, like `ws.connects`.
- **Window listeners go through `useWindowListener`.** A raw listener added in `onMounted` keeps
  firing while the page is hidden. Ctrl+Z in a hidden page's population manager would undo on a
  tree you are not looking at. Ratcheted by `utils/keepAlive.test.ts`.
- **Timers go through `useActiveInterval`; ResizeObservers skip a detached element**
  (`observeBoxChanges`, or `usePlotResize`, which already guards). A hidden page reads 0×0.
  Drawing then blanks the plot, and persisting a size then saves 0×0.
- **Non-reactive callbacks** (a WS handler) defer with `useWhenVisible`. **Teleported content** is
  not moved out with its page, so close it in `onDeactivated` (`TeleportPopover` does this itself).
- **Each canvas owns its gating store** (`provideGatingStore` — see *Gating canvas* below), so no
  page can move another's population tree while it is hidden. Returning to Gate, Track or a cluster
  page is as instant as any other.

### 3 — Add the sidebar entry

`frontend/src/components/AppSidebar.vue`, inside the relevant `groups` array:
```ts
{
  to:               '/segment',
  label:            'Segment',
  icon:             'pi-th-large',
  tip:              'Run cell segmentation.',
  requiresProject:  true,
  // disabled: true, soon: true,   ← add while not yet implemented
}
```

`requiresProject: true` greys the item and shows a lock badge when no project is open.

### 4 — Add the task category (backend)

See `CLAUDE.md` (Adding a new Python task) for the Julia + Python side.
The frontend never maintains a copy of task definitions — they're fetched from `/api/tasks/definitions?category=segment`.

> **Tracking page** (`frontend/src/modules/TrackingModule.vue`, route `/track`) is a plain
> `ModuleLayout` + `TaskRunner` page in the Analysis group **after Gate**. It uses the
> `popSelection` param widget (added to `ParamRenderer.vue`): a dropdown listing
> `NONE (whole segmentation)` plus the flow population paths for the selected image +
> chosen segmentation (fetched from `/api/gating/pop-tree`). The widget reads its sibling
> `valueName` value and the selected image via the extended `ParamContext`
> (`{ images, projectUid, values }` from `TaskRunner`). It emits a population path string;
> the Julia handler resolves membership. See `docs/MODULES.md` (Param types) and
> `docs/TRACKING.md`.

---

## Onboarding — setup wizard, hidden gestures, empty states

New-user UX (see `docs/todo/ONBOARDING_PLAN.md`):

- **First-launch setup wizard** — `frontend/src/modules/SetupModule.vue`, a `bare` route `/setup`
  (full-window, no shell). The boot guard in `main.ts` (`router.beforeEach`) asks the backend once via
  `appControl.refreshStartup()` (reads `/api/diagnostics` `setupRequired`); while setup is required
  every route redirects to `/setup`, and once done `/setup` bounces back to `/import`. The wizard
  picks a projects dir (`GET /api/setup/defaults`, live `GET /api/setup/validate`, `POST
  /api/setup/init`); the backend writes `custom.toml` (`Cecelia.set_projects_dir!`).
- **Hidden gestures need a visible surface** (`docs/todo/CONTEXTUAL_HINTS_PLAN.md`). The rule:

  > **Every gesture or bulk action has a visible surface:** a label, a menu entry, an inline gesture
  > line, or a row in a shortcuts table. A tooltip alone is not one.

  "Gesture" means modifier-click, double-click, right-click, a key, a drag, or one action that acts on
  many. An ordinary button is named by its tooltip and is not covered. Put the surface where the
  gesture happens, and show it only in the state it applies to (a gate's edit gestures while a gate is
  selected), so the page at rest does not grow. One short line, per [`docs/ui/COPY.md`](ui/COPY.md).
  Always use `.cc-gesture-line`: Preferences → Interface → *Show gesture hints* (`settings.gestureLines`)
  hides every one of them through that class, for users who know the gestures.

  **There are no pop-up hints, and that is the intended state.** `HintCallout.vue` and `ModuleLayout`'s
  `hint` / `hint-key` props were deleted with zero callers (2026-11-25). The `ONBOARDING_PLAN.md` P4 set was retired on 2026-08-13: each was a static sentence fired on first
  visit whatever the state, and most were ordering or prerequisites. Those are **state** questions:
  `lib/guides/prereqs.ts` answers them live in the guide picker, and QC answers them per image after a
  run. A fact about a button belongs next to the button; the gating draw affordance lives in the gating
  guide's *Pick a shape* step and in the gate panel's inline line. A signal-fired hint system is
  designed in the plan, deferred, and built only if visible surfaces fail.
- **Empty states** — exactly two, and they already exist: `ProjectPanel.vue` (`.pp-empty.cc-empty`,
  no projects) and `ImageTable.vue` (`.cc-empty.cc-empty-lg`, no images). Extend the copy there;
  don't add a parallel component. These are the ONE carve-out from [`docs/ui/COPY.md`](ui/COPY.md): that
  budget exists because prose on a page you use daily is noise forever, which doesn't apply to a
  state a user sees once, before they know the app reads CZI. Everywhere else the budget holds.

  **The carve-out has a shape, not a blank cheque** — both existing states already fit it, so match
  them rather than inventing a third form:

  > a **title** (`No images yet`) · **at most two short lines** of orientation · **one CTA button**.

  Anything past that is the thing the budget exists to stop. The carve-out is for the *first-run*
  states above only: a "no populations yet" or "no results yet" empty state is an ordinary one and
  gets the one-line budget.
- **Shutdown** — reuse the existing sidebar-footer Quit (bottom-left) / Settings control
  (`appControl.quit()`); do **not** add another. Onboarding only *points at* it via the hint.
- **Log out** — the sidebar-footer Log out beside Quit (`appControl.logOutUser()`): logs the active
  profile out of Claude (never peanut — its login is terminal claude's), then reloads into the profile
  picker (forced even with one profile). Ends a
  person's session without stopping Cecelia; it refuses, with a toast, if the Claude logout failed.

## Guides — bubble walkthroughs (Help ▾ → Guides)

The in-app answer to "can you send me a screencast": **Help ▾ → Guides** in the header opens
`GuidesDialog.vue` (on the active set's next step, `GuideNextStep.vue`; every guide behind "Browse all guides"), and starting a guide puts a bubble beside the real control, on the user's own data.
The header's jump search also starts one: "capture movie" finds *Record a movie* through its title and
`keywords` (`GuideDef.keywords` — words a user would type that the title lacks; `utils/jumpSearch.ts`).
Design + locked decisions: `docs/todo/GUIDE_SYSTEM_PLAN.md`.

**The one rule: a guide POINTS AND OBSERVES.** It never clicks, selects, navigates or runs anything.
There is no action field in the step type, so a guide cannot start a 12-minute segmentation on the
wrong image. A step that needs another page anchors to the *sidebar nav item* and waits for the click —
which is how navigating gets taught rather than done for you.

| Piece | Where |
|---|---|
| Catalogue (register a new guide here) | `frontend/src/lib/guides/index.ts` |
| Step / prereq / gate types | `lib/guides/types.ts` |
| Prerequisite registry | `lib/guides/prereqs.ts` |
| **The builder for "run a function" pages** | `lib/guides/moduleTask.ts` — `moduleTaskGuide()` for a whole page guide, `taskRunSteps()` for just the run-a-task block when a guide needs it mid-sequence (the import guide's convert phase) |
| Runtime (which guide, which step, what it waits for) | `stores/guide.ts` |
| Bubble + ring | `components/GuideBubble.vue` — chrome is `--cc-guide` (whitish), the same accent as the lab-log panel. Both the ring and the placement use `visibleRect()`, the anchor intersected with every clipping ancestor: `getBoundingClientRect()` ignores clipping, so a control taller than the panel scrolling it would otherwise be framed mostly off-panel. The compass MARK (dialog title) uses the same token, so the mark and the surface it opens read as one thing. Deliberately not `--cc-accent`: purple is form/control chrome, so a purple ring round a purple button reads as part of the control rather than as a pointer at it |
| Picker | `components/GuidesDialog.vue`, open flag in `lib/guideOpen.ts` |
| Anchor resolution / reachability | `utils/guideAnchor.ts` |
| Positioning (shared with `TeleportPopover`) | `utils/anchorPosition.ts` |

**Adding a guide.** If the page is a `ModuleLayout` + `TaskRunner` one, it is a
`moduleTaskGuide({…})` call — **do not hand-write the standard steps** (pick set → tick images →
choose function → set params → Run → watch the rail). Those steps live in two shared components and
five anchors, so drift correct / segment / track / cluster / behaviour are ~15 lines each. Writing the
fourth by hand is how a pattern becomes four variants. A page with a genuinely different shape (the
gating canvas, the notebook server, the chain whiteboard) gets its own `GuideDef` file.

**A guide that runs a task PART-WAY through splices in `taskRunSteps()`** rather than restating those
steps. The import guide is the case: "Add images" only registers rows (`POST /api/images/register`), and
converting them to OME-Zarr is an ordinary task run (`importImages.omezarr`) the user dispatches through
the same furniture — so the guide is file-picking, then the shared block, then "now it says done".
`withSet: false` drops the set step when the guide has already covered it; `selectTitle`/`selectText`
reword the selection step for the context; `funHint` explains why THIS function and not the
near-identically named neighbour in the dropdown; `withPreview` inserts a "preview it first" step
before Run (only for a task the backend declares `task_previewable` — a composite inherits it from any
step, which is how segment+measure qualifies — pinned by the Julia testset *a guide's preview step names a
previewable task*), with `previewHint` saying what that preview is for. Every call registers itself in `TASK_RUN_USES`, which is what
the selection-scope ratchet iterates.

**Anchors are `data-guide="<area>.<control>"` attributes**, namespaced, added to the markup at the
control. **One id may match several live elements** — every gating plot panel carries its own axis
controls, every table row its own eye — so `resolveAnchor` ranks them via `rankAnchorCandidates`
(visible → inside `.panel.active` → unoccluded, DOM order on a tie) instead of taking the first. Two
schemes:

- `data-guide="task.run"` → `[data-guide="task.run"]`
- `nav:/segment` → `a[href="#/segment"]` — the sidebar is data-driven, so **nav items need no attribute**

`lib/guides/guides.test.ts` asserts **every anchor id in the catalogue exists in the source**, and that
every `nav:`/`route` names a real route in `main.ts`. That ratchet is the point: a renamed button
otherwise breaks a guide silently, for the one user being onboarded, who will not report it. A missing
anchor at runtime degrades to a centred card with the same copy — never a dead-end.

**How a step completes** (`Next` is always available regardless — a gate makes the bubble confirm the
action, it never traps anyone):

| Gate | Use it for |
|---|---|
| `when(ctx)` | anything observable in a store — an image is selected, this image has labels. **Prefer this.** |
| `clickAnchor` | a control with no observable end state. Fragile by nature (a `v-for` re-render swaps the node), so only when `when` can't answer |
| `awaitTask({fun, label})` | park on a long run: the bubble becomes a spinner on the task rail and picks up on `done`; `failed`/`cancelled` gets its own state |
| `reveal({needed, anchor, text})` | the target is unreachable OR does not apply yet. **Pass an ARRAY when a control can be unusable for unrelated reasons** — the runtime shows the first cause whose `needed` is true, so each gets its own advice. `TaskRunner`'s Run button has three: the right panel is folded (→ panel handle), the runner's pane half is collapsed (→ pane toggles), the control isn't in the DOM yet (→ whatever creates it). A step with no cause matching but a present-yet-hidden anchor falls back to the last declared cause, so an unforeseen way of hiding a control still gives advice |

**The route is polled, not just listened for.** vue-router navigates a hash history with
`history.pushState`, which fires no `hashchange` — a listener-only version sits at the boot path
forever and every routed step reports "you are on another page". `routePathFromHash` is re-read on the
poll (and on `hashchange`/`popstate`, and when a guide starts).

**Auto-advance is armed per step.** It fires only when a gate becomes satisfied *while its step is
showing*; a step already satisfied on arrival shows a tick and waits for `Next`. Watching for a
false→true transition on the gate alone compares the new step's gate against the old step's, which let
the guide walk itself through everything the user had already done.

Predicates see a flat `GuideCtx` snapshot, never a store directly — a step that imports a store is a
step that can mutate one. `ctx.anchorValue(id)` covers controls that report to no store (`TaskRunner`'s
function `<select>`); `anchorExists` / `anchorReachable` separate "not in the DOM yet" from "hidden by
something", which need different advice. All three are DOM reads, so the store runs a ~250ms poll while
a guide is open.

**Prerequisites are shown, never enforced.** Each guide declares them from `PREREQ`; the picker checks
them live and offers the guide that fixes a miss. Start stays enabled — the user may know something we
can't see. Every predicate must be answerable from `CciaImage` + its `runLog` with **no request**, or it
belongs in the guide's prose instead — **and must reuse the canonical predicate** (`isImported` from
`utils/inclusion.ts`, `funsRun` from `utils/runLog.ts`), never a second answer to the same question. A
hand-rolled `status === 'done'` reported "no imported images" for a project full of them, because
`status` is the transient conversion-job state and not the record of the outcome.

**A guide's prose is an ASSERTION about the app, and the ratchets cannot check it.** They verify that
anchors and routes and fun names exist, that scopes match and that copy fits the budget — not that a
sentence is true. Every content bug in this system so far has been an invented fact (conversion is
automatic; cellpose measures; `status` means imported; there is one kind of clustering). So: **look up
each claim before writing it**, and prefer the canonical predicate (`isImported`, `funsRun`) over a
plausible-looking one.

**A prereq asks about STATE, so never answer it from provenance.** The run log
(`funsRun`) says which runs *this app executed*; it is silent about data that arrived any other way.
`tracked` shipped as a scan for `tracking.*` and told a project migrated from the R version — tracks on
disk, already clustered — that it "needs a tracked image". Prereqs now read what exists
(`trackValueNames`, `gatedValueNames`, `labels`, `filepaths` via `isImported`); `runLog` is for showing history, not for
gating. Second time this substitution bit, after `status` for imported. Two structural halves of that discipline are enforced — `funName`/`taskKey` must
be a real matching pair, and teaching the bare half of a composite must be declared in
`app/test/suite.jl` with a reason (see *a guide teaching a composite's bare half is declared*).

**Two boundaries to keep in mind when writing steps:**

- **The viewer is a separate window.** A step marked `window: 'viewer'` (`lib/guides/types.ts`) is
  shown there by a mirror (`lib/guides/remote.ts`, `stores/guideMirror.ts`) while the main window
  points at the header's Viewer chip; gates still run in the main window. Viewer anchors:
  `viewer.back`, `viewer.share`, `viewer.recordMovie`, `viewer.movieSection`, `viewer.record`,
  `viewer.onImage`, `viewer.toggleLabels`, `viewer.toggleTracks`. napari is out of reach: a guide
  stops at the control that puts something there and *describes* what to look for.
- **No demo data.** Guides run on real projects, which is what the prerequisite system makes honest.
  Guides are not a substitute for the first-launch wizard and shouldn't grow into one.

### Recipes — "what are you trying to do?" (the second axis over the same guides)

The guides are indexed on ONE axis: *where in the pipeline am I* (the picker's Start / Data /
Populations / … groups, mirroring the sidebar). A **recipe** is the other axis — *which pipeline is
mine*: an ordered list of existing guides with a one-line reason attached to each. `GuidesDialog` opens on
the active set's recipe and its next step (`GuideNextStep.vue`); the recipe chips, map and accordion are
behind "Browse all guides". Catalogue: `lib/guides/recipes.ts`. Design:
`docs/todo/WORKFLOW_RECIPES_PLAN.md`.

**The reasons are the product.** `segmentGuide` cannot say "too dim for cellpose? segment by motion" — it
is the cellpose guide. A recipe is the one place where "for this data, that tool, and here is why" gets
said once, instead of as a tip on every affected control. So a `why` states the FORK, not a summary of
the step, and `whenThisIsYou` is a recognition test ("a time-lapse of cells moving in tissue") rather than a description.

**A recipe adds no runtime.** Starting a step starts the ordinary guide with the ordinary bubble;
`RecipeStep.guide` is a `GuideDef` id and `guides.test.ts` fails on one that does not resolve. Per-row
readiness is `guide.prereqsMet()` over the steps' own prereqs — including the derived "your view
profile hides this page" miss — so there is nothing recipe-specific to check.

**A scenario we have not written is a REQUEST, not a stub.** A `wanted: true` entry is a title plus a
link to the `recipe_request.yml` issue form (`recipeRequestUrl()` in `lib/links.ts` — outward URLs live
there, never inline in an SFC), because the forks in a real recipe come from measuring real data: the
intravital one is only writable because `SEG_QUALITY_PLAN.md` measured this lab's own movies. What the
request asks for is what we cannot guess — what they image, what they want out of it, and an example
image. The ask is stated ONCE above the request links, not as a sentence per row.

Copy budget: `whenThisIsYou` ≤100 chars, each `why` ≤110, both enforced in `guides.test.ts`. A number
appears only where it has been measured, and the plan cites where.

**Called "recipe", not "scenario", in the code** — `utils/cssScenarios.ts` and *pick a scenario, then a
size* already own that word here, and one grep should not return both concepts. The picker heading is
the user-facing wording and is a copy decision, not a rename of the type.

**Task names do not belong in `recipes.ts`.** `app/test/suite.jl` reads every non-test `.ts` in
`lib/guides/` as one blob and pairs the `funName`/`taskKey` literals in it against the Julia registry —
a task name pasted into a recipe would be counted as a guide's. A recipe names guides; the guides name
tasks. Pinned from the recipes side too, in `guides.test.ts`.

### Maturity — how far to trust each feature (Help ▾ → Feature maturity)

A guide teaches one feature, so it carries that feature's **maturity record** (`GuideDef.maturity`,
type `Maturity` in `lib/guides/types.ts`): a tier, what it was tested on, who checked it by hand or where
that check is written down, the tests that would catch a wrong result (`evidence`: path + test name +
a "fails if…" line), the 1–3 item checklist to the next tier, and the data that would help (`needs`,
`datasetAsk` → a `lib/callForDatasets.ts` id). The records live in ONE file, `lib/guides/maturityRecords.ts`
(`GUIDE_MATURITY`, keyed by guide id), so a promotion PR edits one place; a feature with no guide gets
the same record in `lib/guides/unguided.ts`. Design and the scale: `docs/todo/FEATURE_MATURITY_PLAN.md`.

- **Tiers:** Experimental · Beta · Tested (Stable reserved). **Coming soon is never written in a record**
  — it is the task JSON `comingSoon` flag or the nav item's `soon`, and the map derives it. **Exempt**
  features (no scientific result: the tour, profiles, blackboard, Movies, Tasks) get no badge and no row.
- **One badge:** `ComingSoonBadge` with a `tier` prop renders the tier dot + its word (no pill); its
  words and dot are `lib/guides/tiers.ts` (`TIER_LABEL`, `TIER_TIP` — what the user should do — on
  hover, `chipDot`). Without `tier` it is still the "Coming soon" pill. Never a second badge.
- **Where it shows:** a `.cc-dot`, one tone per tier (Experimental warn, Beta info, Tested ok, Coming
  soon idle; exempt none — `chipDot`), on every guide row and recipe step in the Guides dialog. The
  **Feature maturity** dialog (`components/MaturityDialog.vue`: the legend, `TIER_LEGEND`, then
  `components/MaturityMap.vue`) lists every non-exempt feature by group, guides first, unguided ones
  marked "no guide", expandable to the record. "Share your data"
  opens the call-for-datasets modal at its ask. `user-docs/README.md` has a Maturity column.
- **Enforced by `utils/maturity.test.ts`** (logic in `utils/maturity.ts`): every sidebar page and every
  task JSON under `app/src/tasks/` is tiered exactly once — by a guide (its page, the funs it runs,
  its record's `covers`), by an unguided record's `covers`, by a Coming soon flag, or as a step of a
  covered composite; a flagged feature has no record; every evidence path and test name exists, and a
  Tested record's tests are not `@test_skip`/`@test_broken`/`skip`/`xfail`/`it.skip`; every
  `datasetAsk` exists; testedOn ≤70, failsIf/next ≤110, needs ≤90 chars.
- **On the pages (P2):** the sidebar's row for the open page carries its maturity (`components/MaturityIndicator.vue`,
  one mount for every page — pages have no shared header of their own); other rows show the dot only
  for Experimental pages (`AppSidebar.vue`, GUI_LAYOUT_PLAN M2). Every tiered page shows its
  tier's dot alone (`ComingSoonBadge … dot`, `chipDot`'s colours; the tooltip names it) — Beta included,
  so an unmarked page never reads as "fine". It opens the Feature maturity dialog on that feature's row (`lib/maturityOpen.ts` →
  `openMaturityRow`; `MaturityMap` opens the row, then scrolls to it). Exempt pages and
  non-sidebar routes show nothing. In the task picker (`TaskRunner`) an Experimental task's option reads
  `… · Experimental` (a native `<option>` holds text only) and the picked one gets the SAME
  `MaturityIndicator` as the page's sidebar row — its dot plus the bug — so a function and a page look alike.
  Logic: `pageMaturity` / `taskMaturity` / `taskOptionSuffix` in `utils/maturity.ts`.
- **"Something wrong?"** (`components/ReportProblemButton.vue`, `pi-bug`) beside the page's badge or
  link, beside a picked task's badge, and in every expanded Maturity row: a popover that opens a
  prefilled bug form (`lib/links.ts` → `problemReportUrl`) — feature, tier, page, version
  (`appCtl.updateCurrent`), OS (the server's pixi platform, `utils/systemEnvs.ts`) and the last task's
  name + status. **The last task's settings go in only on a toggle in that popover**, off every time
  it opens (never remembered): GitHub is public and settings carry paths and project names. The URL
  stays under 7,500 chars — settings are cut at 2,000, then left out with a note.
- **Only the maintainer promotes** (plan Decision 6). An agent may add evidence and tick `next` items,
  and argue for a tier in its PR; the tier line itself changes on the maintainer's review.

### The orientation tour — the one guide with no prerequisites

`lib/guides/tour.ts` (**Find your way around**, group `Start`, first in the picker) is the exception to
everything above, on purpose. Every other guide teaches a pipeline step and therefore needs data; this
one points **only at chrome** — the header, the sidebar CTAs, the console, three panels in Settings —
so it works on a first launch with an empty project, which is exactly when it runs. `prereqs: []`, and
`guides.test.ts` pins both that and the absence of any data-dependent anchor family (`images.`, `set.`,
`board.`, `popmanager.`, `viewer.`, …) in its steps. **Do not add a step to it that points at an image
table, a set or a plot** — the moment one does, the tour breaks for the person it was written for.

It has three ways in, and they are deliberately not three implementations:

| Entry | Where | Behaviour |
|---|---|---|
| Help ▾ → Guides, like any guide | `HelpMenu.vue` | listed first in the picker |
| "Show me" on the **about Cecelia** card | `lib/tips.ts` → `guideId` | the existing tip↔guide link (D7); no new plumbing |
| **Automatic, once ever** | `App.vue` | starts when the What's New dialog is closed for the first time |

The first-launch trigger needs no new persisted flag: `settings.tipsLastShown` is `''` until the daily
launch tip has fired once, ever, so reading it *before* the date stamp is the first-launch signal.
App.vue watches `isWhatsNewOpen` rather than the dialog's `@close` emit, because `WhatNewCard`'s
"Show me" closes the dialog itself — hanging off the emit would leave the flag unconsumed and the tour
would ambush the user days later, the next time they closed What's New from the header. Two guards:
`setupRequired === false` (the `/setup` route is `bare` — no header or sidebar to tour) and
`!guide.active` (don't replace a guide the user explicitly asked for).

**Pointing at a control that only sometimes exists is an anchor bug, not a `reveal` case.** The Settings
storage step anchors on **Scan storage**, not on "Free up space": the latter is behind
`v-if="storage.reclaimable.length"`, so it does not exist until a scan has run and never exists on a
project with nothing to reclaim. `reveal` is for a target that is unreachable *right now*; a target
that may never render needs a different anchor.

**Two mutually-exclusive elements may share one anchor id.** `console.bar` is on both the collapsed
`.console-bar` and the open `.console-panel` toolbar in `ErrorConsole.vue`. Only one is ever in the DOM,
so resolution cannot pick wrong — and anchoring only the collapsed bar would leave the tour pointing at
nothing for anyone who already had the console open.

### The header's Help menu and outward links

One worded **Help ▾** (`components/HelpMenu.vue`) holds what used to be six header icons, in two groups:
**Learn** (Guides, Feature maturity, the icon key, the colour key, What's new, Posters on the site) and **Get help** (GitHub issues,
the Zulip chat, Call for datasets). The links are `<a target="_blank">` items in the shared
`.cc-actions-menu`. The rest of the header: the project crumb on the left, then, right-aligned, the **jump search** (`JumpSearch.vue`, Ctrl K:
pages, guides, task functions, images; nothing found → an "Ask Kiwi" row), the viewer chip, the lab-log button, **Ask Kiwi** and the avatar
menu (`components/ProfileMenu.vue`: switch profile, Preferences, Restart backend (dev), Log out, Quit).
Launchers sit right of the spacer, never after the crumb: a long project name must not move them.
The version and the connection sit at the right end of the console bar; the connection shows only when
it drops. Layout spec: `docs/todo/GUI_LAYOUT_PLAN.md`.

Every outward URL lives in **`lib/links.ts`** — `CECELIA_REPO_URL`, `CECELIA_ISSUES_URL` (the list, for
a browse-first entry point), `CECELIA_NEW_ISSUE_URL` (the form, for a "report this" action),
`CECELIA_RELEASES_URL`, `CECELIA_POSTERS_URL`, `CECELIA_CHAT_URL`. There were three hardcoded `github.com/schienstockd/cecelia`
literals across the frontend before it and the header was about to add two more; a repo rename is
pending (`docs/SHIPPING.md` → *Repo swap*) and should be one edit, not a grep. `lib/links.ts` is string
constants only — anything that *asks* GitHub something (the update check) stays in
`stores/appControl.ts`.

**Call for Datasets** (the megaphone, `CallForDatasetsModal.vue` over `lib/callForDatasets.ts`): two
sections, *Help us build* and *Help us test*, one accordion row per ask across both
(`useSingleOpenSection('cc.callForDatasets.openAsk')`, not persisted; the MaturityMap row shape).
Collapsed: `title` + the one-phrase why (`oneLiner`). Open: a small schematic where one helps (`fig` →
`DatasetAskFigure.vue`, the same hand-drawn token-stroked inline SVG as `ClaudeWaysIn.vue`), the
data in one line (`need`), a ghost **Open an issue** button and a small **Plan** link (`planUrl`). The
long text — `blurb` and the full `sceneryHint` — goes to the issue body and Claude's `get_guide`, never
the modal; the copy budgets are pinned in `callForDatasets.test.ts`. `?ask=<id>` (and
`openCallForDatasets(id)`) opens that row and scrolls to it.

A What's New tip card can carry `guideId` to render a **"Show me"** button that starts the matching
guide — so a topic is described once (tip = the summary, guide = the click-through) instead of twice.

## Explainer sketches + tips (What's New modal)

The tip-of-the-day / release-notes cards (`components/WhatNewCard.vue`, content in `lib/tips.ts` +
`lib/whatsNew.ts`) render an animated sketch through `<SketchCanvas>` from **feijoa** — a sibling
sketchbook repo (`github:schienstockd/feijoa`), consumed as a git dependency. A card points at one by id
(`sketchAnimation: { id: 'claude_mcp' }`); an id the catalogue doesn't have falls through to a grey
"Animation coming soon" placeholder.

**Adding a sketch is a TWO-repo change, and skipping the second half fails invisibly:**

1. Author it in feijoa (`~/cc-workspace/feijoa/src/sketches/<name>.ts`), register it in
   `src/sketches/index.ts` (map + `sketchList` + named export), `npm run typecheck`, **push `main`**.
2. In cecelia: `npm update feijoa` in `frontend/`, and **commit the changed `package-lock.json`**.

Step 2 is the one that gets forgotten. `frontend/package.json` declares the branch
(`github:schienstockd/feijoa#main`) but the **lock pins a commit sha**, and that's what installs — Linux
CI and `release.yml` run `npm ci` (which also trips on lockfile drift), the installers run `npm install`
and keep the locked sha. Meanwhile **dev resolves feijoa through the sibling-checkout Vite alias in
`vite.config.ts`**, so a new sketch renders perfectly on your machine while every release build shows the
grey placeholder. Verify with `ls frontend/node_modules/feijoa/src/sketches/` after the update, not by
looking at the dev server.

Tip copy follows [`docs/ui/COPY.md`](ui/COPY.md): a one-paragraph description plus 2-4 imperative steps. The
sketch carries the explanation; the card is not the place for prose.

Rationale + the sketch-act format: `docs/todo/SKETCH_ENGINE_PLAN.md`.

## Filtering rows by attribute — `AttrFilterPanel`

`frontend/src/components/AttrFilterPanel.vue` + `frontend/src/utils/attrFilter.ts`

A chip row per attribute key, then **Reset / Invert**. Two surfaces use it: the image table's
Filter dropdown (`ModuleLayout`) and the Movies list. It was the image table's alone and inline; nothing
about it is about images, so it takes `:rows` — anything carrying an `attr` bag — and a `noun` for its
tooltips. It renders **nothing** when the rows have no attributes (and the host passes no `#lead`
slot), so a host can place it unguarded. `#lead` is a host's own first row in the same shell — the
image table's search box.

- **Live, debounced — no Apply button.** A chip click updates the draft at once (the chip lights) and
  the panel applies it once the clicks pause (`APPLY_WAIT`, 250 ms). There used to be an Apply button,
  on the theory that narrowing per click hides the rows the next chip comes from; it never could, since
  both hosts derive the chips from the UNFILTERED rows. What it did buy was ONE list re-render per burst
  of clicks, and the debounce keeps that. The re-render is the whole cost — measured on the image table
  (headless Chromium, dev build, loaded 32-core box): narrowing 100 / 500 / 2000 images ≈ 20 / 70 /
  400 ms, bringing rows back ≈ 90 / 280 / 1500 ms (~1–2 ms per row mounted). `AttrFilterState` still
  carries `draft` + `applied`, plus `invert`.
- **ALL keys, ANY value within a key** — a row is "control AND 4h", and picking two values of one
  attribute means either. A missing attribute reads as `''`, which is what makes the "never annotated"
  chip (rendered `—`) work. `invert` flips the whole verdict, not each clause.
- The host owns **whether it is open** (its own Filter button, in its own button idiom) and where the
  state lives — in memory per page for the image table (reset on a set switch), `cc.movies.attrFilter`
  for Movies.
- `#actions` is a host's own toggles after Invert. The image table puts **Select shown** there: while
  on, the selection is every image the filters leave shown (`visibleUids` through `dropExcluded`
  unless `canSelectExcluded(module)`), re-picked whenever what is shown changes, so a
  manual tick stands until the next filter change. The re-pick waits until what is shown has been
  still for `SELECT_SHOWN_WAIT` (1 s, `utils/attrFilter.ts`) — every selection change refetches each
  plot on the page, and a filter built in a few steps would otherwise fetch for each half-built one;
  switching the toggle on selects at once. Persisted per module (`cc-select-shown:<module>`);
  absent on single-select pages.

### Image search — the Filter pane's first row

`ModuleLayout` puts a `SuggestInput` in `AttrFilterPanel`'s `#lead`: the one list-search rule
(`matchesQuery` — every word, case-insensitive substring) over the image **name and uid**
(`utils/imageTable.ts` `matchesImageSearch`; same answer as the header's jump search), suggestions from
`imageSearchSuggestions` — a *Names* and an *IDs* group (SuggestInput `groups`), each under its
heading because one flat list of short names and 6-character uids read as one mixed column. Capped at
30 in total so focusing on a 2000-image set doesn't render 4000 buttons; the cap is shared (each group
gets half, and either takes what the other leaves), so a set with many names still offers its uids. The box updates per key; the table follows after the same `APPLY_WAIT` pause. Not
persisted — a lookup, not a standing view. The Filter button now shows on every set (search needs no
attributes). Two guards keep a keystroke from re-rendering the table when nothing changed: a filter
that keeps every image yields `undefined` (no filter), and both `filteredUids` and `ImageTable`'s rows
keep their previous array when the contents are equal — a new array re-renders the table even if
no row came or went. The table renders only the rows near the viewport (SelectionTable `windowed`,
`utils/rowWindow.ts`): with all 2000 in the DOM, any change anywhere on the page cost ~80–130 ms a
frame (the browser re-laying and re-painting every row — no Vue component re-rendered), and clearing
a filter took ~2.4 s to mount them back; windowed, both take a frame or two at 500 and 2000 images.
- The panel shell is `.cc-filter-panel` / `-rows` / `-row` / `-key` / `-chips` in `style.css`, shared
  with `ModuleLayout`'s *Processed with* row, which is the same scenario.

---

## Movies player — what happens when a movie ends

`frontend/src/modules/MoviesModule.vue`

**At end** is ONE segmented control (`ChipSelect`) with three states — **Stop** · **Loop** · **Next** —
not a Loop toggle beside an Advance toggle. They are mutually exclusive outcomes of the same moment, so
two booleans could ask for both. `Loop` is the `<video>` element's own attribute; `Next` selects the
following row and plays it **whatever Autoplay says** (Autoplay is about picking a movie by hand). The
chain STOPS at the end of the list rather than wrapping, and stops if the playing movie is filtered
out — neither is a reason to jump back to the top of a list the user narrowed.

*Next* means the next movie **as shown** — filtered and sorted — so the page owns the sort
(`v-model:sort`, the ImageTable pattern) and orders the rows itself with the shared `sortRows`, rather
than the table sorting privately where nothing else can read the order. Persisted under the same
`cc.movies.sort` key the table used (`parseSortState`), so an existing sort survives. The setting is
`settings.moviesEndMode`, which migrates the `cc.moviesLoop` boolean it replaced.

---

## Movies list — the Details columns

`frontend/src/modules/MoviesModule.vue`

A **Details** toggle adds the SOURCE IMAGE's channels and attributes as columns beside each movie, the
same shape the image table's own attribute view has. Off by default: they say nothing until a project
has attributes, and the list lives in a side panel where every column costs width.

- **Which image a movie is of** is banked in the registry (`imageUid`, `api/src/movies_api.jl`), and
  resolved from the FILENAME for everything recorded before that — a batch file terminates with the uid,
  a viewer file starts with the image name (`utils/movies.ts` → `resolveMovieImageUid`). Two images that
  share a name resolve to nothing rather than to a guess.
- **The channel columns are slots**, so column *N* means the same thing on every row. The `image` /
  `in movie` picker switches what fills them: the image's own channels, or only the ones that movie
  shows (`channels`, banked by the recorder). A blank cell in `in movie` mode is information.
- The table scrolls inside the card, not the card itself, and the Movie column is pinned — with Details
  on the table is wider than the panel.

---

## ModuleLayout component

`frontend/src/components/ModuleLayout.vue`

Owns the full two-column layout, SetBar, image selection state, attr filtering, and the `filteredUids` / `selectedUids` / `selectedNames` derived state. Module pages receive these as slot props — they do not need their own refs.

**Selection is remembered across navigation.** The run-table checkbox selection is persisted in the project store (`getImageSelection`/`setImageSelection`, keyed by `${module}|${setUid}`), so leaving a module page and coming back restores it. `ImageTable` is the writer (seeds from the store on mount / set switch, commits on every toggle); `ModuleLayout` reads it to initialise `selectedUids` and to restore on set switch. Keying by module name keeps each page's selection its own (e.g. gating's single-select doesn't bleed into segment). It's in-memory/session-scoped and cleared on project load/close. This is generic — every module page gets it for free via `ModuleLayout`.

With `show-filter="true"` (the default) the Filter button shows on every set: its pane always has the name/uid search row, then attribute chips when the set has `attr` values. The *Processed with* row (⋯ menu) is offered only when the set has a run history.

**Two filter families in the one dropdown:**
- **Search + attributes** — a name/uid search box, then chips per attr key/value (Reset/Invert; applied live after a pause). The shared `AttrFilterPanel` (above),
  not this component's own; `ModuleLayout` holds the state and decides what it narrows.
- **Processed with** — a function picker + an *ever* / *last run* mode, to narrow the list to the images a given function has been run on. This answers "which images have I already denoised/segmented?" It is **derived** from each image's automatic run log (`CciaImage.runLog`) via the pure helpers in `frontend/src/utils/runLog.ts` (`wasProcessedWith`, `funsRunAcross`) — there is deliberately **no** separate persisted status attribute to keep in sync; the run log is the single source of truth. Only functions that have actually been run across the set are offered, and both modes ignore **failed** runs (a failed run left no output). The same run log backs the **run tag** shown beside each image's UID in `ImageTable` — a task-manager-style module pill for the image's last **successful** run (`lastSuccessfulRun` + `taskDefs.labelFor`, coloured from the shared `frontend/src/utils/taskModule.ts` palette that also colours the task manager) — and the per-row run-history cog popover. The row filters and the processed-with pick persist per module (`profileStorage`); the search and the attribute chips are in memory and reset on a set switch.

**Collapsible chrome (free up working space).** Two persisted toggles, both in the `settings` store (`localStorage`):
- **Left nav** — the `pi-bars` button in `AppHeader` toggles `settings.sidebarCollapsed`; `AppSidebar` `v-show`s its `<nav>` off, so the main canvas reclaims the full width. (The `v-show` lives on the `<nav>`, not on the `<AppSidebar>` element — the component has two root nodes, so a component-level `v-show` has no single root to bind and silently no-ops.)
- **Right panel** — `ModuleLayout` wraps the `#right` slot (TaskRunner / MetadataPanel / custom) with a thin always-visible left-edge handle (`pi-angle-double-*`) that toggles `settings.rightPanelCollapsed`. Collapsed → only the handle remains; the function/tasks panel folds away to the right. Every module page gets this for free.

Both default expanded and persist across sessions/navigation.

**Left-panel collapse — two axes.** *Horizontal* (‹/›) shrinks the whole left panel to a 2.4rem strip.
*Vertical* collapses each section inside it: the image table ("Images") and the module's `#plots` slot,
each a `CollapsibleSection`. Both the plots wrapper (`cc-plots-open:<module>`) and any section given a
`storageKey` persist their open/closed state in localStorage; a section without one is transient. The
panel body scrolls when the sections together exceed the height.

---

## ImageTable component

`frontend/src/components/ImageTable.vue`

| Prop | Type | Notes |
|------|------|-------|
| `setUid` | `string` | Required. Drives the image list from the project store. |
| `module` | `string?` | Selects per-module column config (status column label, etc.) |
| `show-attrs` | `bool` | Show attr columns. Default: `false`. |
| `filter-uids` | `string[]?` | When set, only these UIDs are shown. Managed by `ModuleLayout`. |

Emits `selectionChange(uids: string[])`. `ModuleLayout` handles this internally.

### On Cleanup and Segment, Status says what is left to check

`RunCheckCell.vue` wraps the badge: a page that is done names the newest result not yet checked and how many
are, and a click opens the list to tick them in, one line per output, each with who and when. Any other status
(Active, Queued, Failed, …) keeps the badge below, with one line under it. A tick lapses when the output is
written again, when something it was made from is replaced, or when a later run of it stops half-way. Rules:
`app/src/run_checks.jl`; wording: `utils/checkedRuns.ts`; design: `docs/todo/CHECKED_TICK_PLAN.md`.

### The module status badge rolls up N runs, it does not pick one

With `module` set the table shows a per-module status column — and an image routinely has **several**
tasks in that module: a failed run, its re-run, a second value name. One cell, so the set is reduced by
`rollupTaskStatus` (`lib/taskStatus.ts`, the five-state twin of `worstSeverity`):

- **Live beats terminal, and running beats queued.** A run in flight is the state you can still act on.
- **Among terminal states the most recent run wins** (`finishedAt`, then `seq`) — *not* a severity order.
  A failure surfaces anyway, because until you re-run it *is* the latest outcome; but ranking `failed`
  above `done` outright would leave a successful re-run badged Failed for the rest of the session, which
  is the more misleading of the two errors. Severity only breaks a tie between runs finishing in the
  same second.

It previously took `forModule(...).find(t => t.imageUid === img.uid)` — whichever row sat first in the
store array, i.e. insertion order, which `adopt()` reshuffles on every reconnect. With more than one run
the badge's tooltip lists them all (status · label → output value name), because the badge cannot say
*which* run failed and that is the question that sends you to the Tasks page.

**File operations live in the action bar, not in the rows.** Copy / Move / Delete act on the whole
checkbox **selection** and are rendered by `components/ImageFileActions.vue` in the Manage images page's
`#actions` slot — next to *Add images*, where a file manager puts them. Two rules follow:

- **They are Import-only.** Creating, re-filing and removing images is import-time curation; no other
  module page mounts `ImageFileActions`, so an analysis page cannot delete or move an image. **Crop to
  new image…** stays in the row's ⋯ menu (it needs the one image you clicked) but is likewise gated to
  `module === 'import'` — it creates an image too.
- **The ⋯ menu is per-image only.** Metadata, physical size, crop, copy UID, include/exclude, run
  history — anything that applies to *one* row. An action that reads "do this to the images I ticked"
  belongs in the action bar. That split is what keeps the menu short; it previously held Copy and Move
  as well, each one image at a time.

Every dialog takes the *selection*: `CopyDialog.vue` (`images: CciaImage[]`) dispatches one
`editImages.copyImage` task per image, and Move walks `/api/images/move` per image (both routes are
per-image).

### Deleting is one modal with four scopes

**There are exactly two places that delete image data**, and that is a deliberate ceiling
(`docs/todo/IMAGE_DELETE_PLAN.md`): the Manage images page's **Delete** modal (`DeleteImagesDialog.vue`) for
anything per-image, and **Settings → Storage** for the automatic whole-project reclaim. It used to be
five, spread across four screens.

The modal offers four scopes, radio-selected because they answer different questions and must not be
silently combinable. Each maps to one route, and `ImageFileActions.vue` runs it over the selection:

| Scope | Deletes | Route |
|---|---|---|
| Whole images | the image stores **and** everything derived | `/api/images/delete` |
| Versions | specific image versions + which one stays active | `/api/images/version/remove` |
| Label sets | specific segmentations + their measurements | `/api/images/labels/delete` |
| All analysis | everything derived, keeping the images | `/api/images/analysis/reset` |

Three rules that are easy to get wrong in a template live in the pure, tested
`utils/imageDelete.ts` — **use it, don't re-derive them**:

- Names are offered as the **union** across the selection, each chip badged `k/n` when only some
  images carry it, and skipped for the images that don't. An intersection hides the name entirely:
  select three images where two carry `B` and one doesn't, and `B` becomes undeletable until you
  re-select. The badge is what keeps the skip visible rather than silent.
- `default` is removed **last**, so `remove_image_version!`'s safe-primary un-import lands at the end
  of the loop rather than mid-way.
- The version that stays active is resolved **per image** (`resolveNewActive(own, removing, preferred,
  current)`). With a union list the user's pick may not exist on every image, and writing it into
  `_active` there would leave `ccid.json` naming a version that was never registered. For the same
  reason the "becomes un-imported" warning counts *images*, not the selection.

**One conflict blocks; a skip only warns.** The distinction is whether the user's stated intent can be
honoured:

- **Blocking** (`activeMismatches` → confirm greyed): an image keeps a version but *not* the one chosen
  to stay active. Substituting another version per image would look like it worked while quietly
  leaving that image on something the user didn't choose, so the modal says which count is affected and
  waits. An image that loses *every* version is **not** a conflict — it has no active to set, and that
  un-import is a legitimate outcome, warned about separately.
- **Non-blocking** (`partialNames` → a note): a version or label set that simply isn't on every selected
  image. It is applied where present and skipped elsewhere, which is the whole point of union
  semantics; the chip badge plus the note make the skip visible.

The versions scope **pre-selects every non-active version** — once a corrected version exists, the raw
import and the intermediates are what you no longer need.

Deleting a label set takes its **companions**: the registered labels zarr, the branch-label zarr, and
every `labelProps/` sidecar derived from that name (`{vn}__tracks.h5ad`, `{vn}__branch.h5ad`,
`{vn}.clustfeatures.json`, …). Prefix-driven (`{vn}.` / `{vn}__`) so a companion added later is swept
too, and so value_name `B` can't eat `B2.h5ad` — every `labelProps/` filename is built from the props
path (`img_label_props_path` / `img_track_props_path` / `img_branch_props_path`, and clustfeatures via
an extension swap), so the prefix rule is exhaustive by construction rather than by inspection.

**What a label-set delete deliberately does NOT take:** `gating/{vn}.json` — gate polygons are user
work, not output, so re-running the segmentation under the same name brings the strategy back. And
`spatialGraph/{suffix}.h5ad` / `spatialStats/{suffix}.json`, which are keyed by **run suffix, not
value_name** (the graph pools across segmentations), so there is no per-value_name file to take.

The modal **collects a plan and emits it**; the execution, the `k/N` readout and the toast stay in
`ImageFileActions`. Its own footer button carries the arm/confirm, so no scope is ever one click from
deleting. Two surfaces were removed once it covered them: the viewer does not delete
a label set (the viewer shows and hides layers; it does not curate the disk), and the
`importImages.remove` **task** is `hidden` from the module page — see *MODULES.md → hidden tasks*; it
stays registered, REPL-runnable and valid as a chain node.

**Progress on a bulk action comes from one of two places, never neither.** Copy goes over the **task
rail**, so the task console, the progress bar and the universal toast are free — but a batch must use
`taskStore.addMany(items, toastLabel)`, not N × `add()`, or `lastStarted` fires one "running in the
background" toast *per image*. Move and Delete are plain HTTP loops with no rail entry, so they report
themselves: a `k/N` `.cc-readout` beside the buttons while the loop runs, plus a `useToast()` line at
the end (and on partial failure, "k of N — see the log"). A destructive loop with no visible counter is
indistinguishable from a hang; `rm -r` on a multi-GB zarr is seconds per image. The "existing set OR new set by name" destination — the dropdown plus its collision check —
is the shared `utils/setDestination.ts` (`resolveSetDestination`/`destinationParams`), used by both;
don't re-validate it inline.

**Metadata warning icon.** A row shows a `pi-exclamation-triangle` next to the image name when
`metadataWarning(img)` (`frontend/src/lib/imageMetadataWarnings.ts` — the single source of truth,
shared with `PhysicalSizeDialog`'s inline warning so the two never disagree) flags missing/suspect
physical size or time-interval metadata. This includes `physicalSizeZCorrected` (the import-time
ImageJ-TIFF Z-spacing auto-fix, `omezarr.jl`) — an auto-corrected value stays flagged for human
confirmation even when it now looks plausible, since the source tag it was derived from (the
file's own ImageJ `spacing`/`unit`) isn't independently verifiable and has been observed to be a
placeholder rather than a real per-slice calibration on real data. Clicking the icon opens
`PhysicalSizeDialog.vue` right there (own local `physSizeDialogUid` ref — no page navigation),
focused on that image with the current checkbox selection carried in as the target set for
Apply/Fill-flagged. Shown on every module page — the icon isn't gated behind `showAttrs`/`module`.

**Frozen left columns.** The table lives in a `.table-scroll` (`overflow-x: auto`) wrapper; the
checkbox, viewer-eye, and **name** columns are `position: sticky` at fixed left offsets (0 / 36 / 68px)
so the image identity stays put while the channel/attr columns scroll (Excel-style freeze). Frozen
cells carry an opaque per-row background (`--row-bg`, set for hover/selected) so scrolled columns pass
under them; the header row sits above the body via `z-index`.

**Dimension columns.** A **Z** column (z-slice count) shows only when some image in the set is a
z-stack (`sizeZ > 1`); a **Duration** column (timelapse span = `(sizeT − 1) × timeIncrement`, formatted
via `utils/imageTable.ts → timelapseDuration`) shows only when some image is a timelapse (`sizeT > 1`)
— so 2D single-timepoint sets aren't cluttered with empty columns. All fields come straight from the
`CciaImage` payload (`sizeZ`/`sizeT`/`timeIncrement`/`timeIncrementUnit`).

**Excluded images are selectable on the import + metadata pages only** (`module === 'import' |
'metadata'` → `canSelectExcluded`): you curate/edit metadata there, including on excluded images, so
their checkboxes are enabled and select-all includes them. Everywhere else the selection stays the
runnable (included) subset (`includedUids`).

**CSV export** lives in `ModuleLayout`'s table-tools bar (next to Filter/Excluded): `exportCsv` →
`utils/imageTable.ts → imageTableCsvRows` (pure, tested) → `rowsToCsv`/`downloadBlob`
(`plots/export.ts`). It exports **every** image including excluded ones (flagged `Excluded` + the
`Exclusion note`), one aligned column per channel (`Channel 1…N`, value = the channel name) plus
Z/frames/duration/pixel-size and one column per attr, headed by `attrCsvHeaders` (`utils/attrFilter.ts`)
— the rule every CSV export shares with the summary-plot CSV: the bare attribute name, `attr_<name>` only
where it clashes case-insensitively with one of the table's own columns (`name` vs `Name`). Until
2026-09-30 every attribute column here was `attr:<name>`.

**QC badge.** Separate from the metadata warning (which is import-metadata-specific), a row shows a
`pi-flag` **QC** badge when `qcSummary(img)` (`frontend/src/lib/qc.ts`) finds any QC finding on the
image. QC is the general "we processed this, but the output looks off" layer: the **backend** computes
findings per (task, output) into `1/{uid}/qc/{funName}/{valueName}.json` (see ARCHITECTURE → *QC
sidecars* and `docs/todo/QC_PLAN.md`); `qc.ts` only aggregates + formats them. It's **advisory** —
never blocks. `warn` findings tint amber; `info` are neutral. (MetadataPanel + chain-whiteboard
surfaces are later phases.)

The badge hover lists the findings **grouped by the task that raised them**, each group headed by the
shared `.cc-module-tag` pill (`qcTooltipHtml` + `groupByTask` in `lib/qc.ts`, labelled via
`taskDefs.labelFor` and tinted via `taskModule.moduleTagStyle`) — the same pill as the task manager's
row and the image table's run tag, so "which step" reads identically in all three places. An image
routinely carries findings from several steps at once — `p6t4mC` has one each from import, drift and AF
— and the flat list named none of them, so there was no way to tell which step to go back to. Two
consequences worth knowing before touching it:
- It is the **one structured tooltip in the app**: v-tooltip's object form with `escape: false` and a
  `class: 'qc-tip'` that scopes the block layout away from the ~200 phrase tooltips. A tooltip cannot
  render a badge otherwise. Every interpolated string is escaped in `qcTooltipHtml` — that is not
  optional, and a new field rendered there must go through `esc` too.
- The plain-text `QcSummary.long` is still produced (and still what MCP/lab-log style consumers would
  want), but it is **not** what the tooltip shows: `.cc-tooltip-text` sets no `white-space`, so its
  `\n`s collapsed and three findings rendered as one run-on paragraph.

**Include / exclude an image.** Any image can be excluded from further processing/analysis — the
systematic successor to the old R app's `Include=Y/N` keyword (`CciaImage.included`, default `true`;
optional free-text `note`). The rule lives in ONE place — `frontend/src/utils/inclusion.ts`
(`isExcluded`/`isIncluded`/`includedUids`), so graying, select-all, and run-selection all agree.
- **Greyed, not hidden.** Excluded rows render dimmed (`.cc-row-excluded`) with a persistent `pi-ban`
  **Excluded** badge (its tooltip shows the note), an editable note line under the UID, and an
  always-visible include/exclude toggle (`.incl-toggle`). Every other row shows the toggle on hover.
- **Unselectable.** Excluded images can't be checkbox-selected — dropped from select-all, "select
  flagged", and the remembered selection on reseed. Since every run (single task *and* chain) builds
  from the selection, this makes exclusion honored everywhere. `ChainModule`'s run picker (a `SelectionTable`)
  mirrors it (dimmed via `disabledIds` + `.cc-row-excluded`, auto-select-all uses the included subset).
- **Hard-skipped in the backend too.** Belt-and-suspenders for run paths that bypass the checkboxes
  (chain resume, REPL): `_drop_excluded` (`api/src/sockets.jl`) filters excluded uids before dispatch
  and logs each skip — and records it: a chain run in run.json `excluded_images`, a single task as a
  `skipped` entry in the dropped image's `runlog.json` (`docs/SCHEDULER.md` → *Template vs run record*). Set via `POST /api/images/inclusion/set`; `project.setInclusion` reflects it live.
- **Hide-excluded toggle.** One of the row filters below (default: show excluded rows, greyed).

**Row filters — add one by adding a table row, not a component.** The on/off toggles next to the
**Filter** button that hide image-table rows (**Excluded** / **Imported** / **Scored**) are declared
as data in `frontend/src/utils/rowFilters.ts` (`ROW_FILTERS`) and rendered by ONE `v-for` in
`ModuleLayout`. Each entry supplies its id, label, both icons, the `hides(img)` predicate, its count,
whether the button is worth showing at all, and a two-state tooltip. `ModuleLayout` holds a single
`rowFilterActive` bag, persisted per module under `cc-hide-<id>:<module>`.
**Do not hand-write a new toggle** — that is how this became three near-identical blocks of ref +
watch + computed + template. Add a `RowFilterDef`; the persistence, the button, the count and the
`filteredUids` clause all follow. Active filters AND together, and combine with the attribute and
processed-with filters.
**An ON filter is always drawn** (`rowFilterShown`) — `visible` only decides whether to OFFER an off
one. A filter persists, so what offered it can vanish while it is on (unstar every image, restart: the
saved Scored filter hid the whole set and its button was gone). And when the set has images but the
filters hide all of them, the image table says so — "All N images hidden by filters" + **Show all**
(every row, attribute and processed-with filter off) — never the "No images yet / Import" first-run state.

**Rating.** One button per row (`CciaImage.rating`, `imageRating`/`IMAGE_RATINGS` in
`utils/inclusion.ts`, drawn by `CcCycleButton`) cycles **not rated → good (star) → use with care (half
star, warn colour)**, any number per set. "Use with care" is the step short of excluding: keep the
image, but doubt it. The rating drives the **Scored** row filter — one button stepping off → good only (★) → use-with-care only (half star) → off, a `RowFilterDef` with `modes` — and **nothing else**: no
effect on selection, runs, or processing. (It replaced a set-level single "reference image" nomination that an import-time
intensity window was derived from; that whole mechanism is gone — see `docs/FUTURE.md`.)

**Attribute extraction — regex + builder** (`MetadataPanel.vue` → *Extract via regex*). Pulls an
attr value out of each image's filename (or original path) with a JavaScript regex: the first
capture group `()` is used if present, else the whole match (`extractWith` in
`frontend/src/utils/regexBuilder.ts` — the single extractor, so the live preview equals the applied
result). The field's tooltip carries a brief example for people who don't know regex. There is **one** regex
input with **one** live preview (`regexSample → regexPreview` against the first target image); a
collapsible **Builder** with two modes — **Split into fields** (separator × 1st/2nd/3rd or
3rd-/2nd-last/last field × drop-extension, `buildFieldRegex`) and **Around a marker** (extract a token *preceded/followed by*
context via lookbehind/lookahead, `buildLookaroundRegex`). Each context side is a **literal text +
a class that varies** (so "M" `+ number` → `(?<=M\d+)` anchors M1b/M2a/M4f without hardcoding the
mouse number → `b`/`a`/`f`); the extract token is a class or a raw custom pattern. Both modes write
straight into that same field on any change, so it's a way to construct the visible regex, not a
second input.
The user then watches the preview and can hand-edit the pattern. The pure builder/extract logic
lives in the util (Vitest-covered); the component only wires refs.

*The **Original path** source is `oriPath` — `meta.ori_path`, the location the image was imported
from — resolved by `regexSampleFor`, never `filepath`.* `filepath` is the converted store inside the
project (`ccidImage.ome.zarr`, or `ccidDriftCorrected.ome.zarr` once a processed version is active),
which is the same uninformative name for every image; matching against it made the option useless.
The point of the path source is the **upstream folders** people organise by — `…/20260714/M1b-MERTK.ori`
→ the imaging date. That is what the from-the-end field positions and the `/ folder` separator are
for: an absolute path has a variable number of leading folders, so the containing folder is only
reachable as the *2nd-last* field. The folder separator is the **class `[/\]`** — either character
splits — because a Windows `ori_path` can be a drive letter, a UNC share, or (the browse route and
Julia's `joinpath` disagreeing) mixed. `stripExt` applies to the **last field only**, the one an
extension can be on; anywhere else it would mangle a legitimately dotted token such as a
`2026.07.16` date folder, so the *no ext* toggle is hidden for the other positions. Images with no
recorded `ori_path` fall back to the name, and the preview shows the string actually matched.

**Saved attribute rules** (`utils/attrRules.ts`, stored on the set as `meta.attr_rules`). Every write by a
rule — *Extract via regex* → Apply, *From a table*, and the design dialog's rules and table on confirm —
also saves the rule on the set, replacing the one before for that attribute; a rename or delete of the
attribute carries it along. Images that **join the set later** (import, a move, a conversion settling)
get their blank attributes filled from the rules once, by a watcher in the project store, with a log
line saying what was filled. A value already there is never overwritten, and an image a rule has `seen`
is not filled again. An image made from another (crop, copy, projection, bin, registration; `derivedFrom`
in the image payload, read off the task's `*_source_uid` meta) carries its source's attributes, so only
an attribute it never had is filled: a value cleared on the source stays clear on it. A fill checks the live rules before each write, so
a rule changed or forgotten while it runs is not written from or saved over. The rule's images are all the set's images when it
is saved — applied to a selection, the rest were left out on purpose. Picking an attribute shows its rule
under the picker (`From name: ^M(\d)`), with *Fill blanks* (every blank image of the set, seen or not)
and × to forget it; picking one derived by a regex also reopens that regex in *Extract via regex*.

**Attributes from a table** (`MetadataPanel.vue` → *Attributes* → *From a table*, and the design dialog's
Rules → *From a table*; `components/AttrTableDialog.vue` over the pure `utils/attrTable.ts`). For when the
mouse / donor / tissue list lives in a spreadsheet rather than in the file names (the regex above). Paste a
range, or drop / choose a CSV or TSV — **an Excel sheet is saved as CSV first** (File → Save as → CSV UTF-8);
`.xlsx` is not read. The parser takes RFC 4180 quoting (delimiters and line breaks inside `"…"`, `""` for a
quote), a UTF-8 BOM, `\r\n` / `\n` / `\r` line ends, and sniffs the delimiter (`,` tab `;` — `;` is what a
comma-decimal locale writes as CSV; a tab wins a tie, since a pasted range is tab-separated). The first row
is the header.
- **Matching.** One column is the key: the image **name** (exact, else without its extension — `Core A1`
  finds `Core A1.oir`), the **original path** (`oriPath`, whole or its tail at a folder boundary, `\` and `/`
  alike) or the image **ID**. The column and kind matching the most rows to exactly one image are picked
  (a header like `uID` / `path` / `Name` breaks a tie); the user can change both. A row naming two images
  (a repeated name) or an image an earlier row already took is listed and skipped, never guessed.
- **Columns.** Every other column is an attribute. Not used: a blank or repeated header, and — when the
  table is the image table's own CSV export — its own columns (Name, Channels, Pixel size X, …, read off
  `imageTableCsvRows` so they cannot drift). `attr_X` becomes `X` when `X` clashes, case-insensitively, with
  another header: the inverse of `attrCsvHeaders`, so **export → edit in a spreadsheet → import** writes only
  what was edited.
- **Values.** Compared trimmed, because the attr routes store them trimmed (`_norm_attr`). A **blank cell
  leaves the image's value as it is** (a table cannot clear a value). Values that differ only by case or
  inner spacing (`Liver` / `liver`, `day 3` / `day  3`) are **reported, not merged** — the server merges
  only leading/trailing whitespace — across the table and the set's current values; so is a new column
  whose name differs only by case from an existing one.
- **Before a table: the layout guide.** The empty dialog shows how to lay the table out — an example built
  from the set's first three images (its own attributes as columns, or illustrative *Mouse* / *Treatment*
  when it has none), with the role of each column marked, and four one-line rules. *Copy template* puts the
  whole set on the clipboard tab-separated (a `Name` column + one column per existing attribute, current
  values filled in — `templateTable` / `toDelimited`), ready to paste into a spreadsheet, fill and paste
  back; *Download* gives the same as CSV. Pasted back unchanged it is a no-op.
- **Read as.** Once parsed, the raw table's first four rows with each column's role over its header
  (`columnRoles`): *Image · Name* for the key, the attribute it writes (*· new* when created), or *Not
  used · reason* (struck through), plus the delimiter and row/column counts — Prism's import preview.
  Clicking a column header makes it the image column (the *Match by* select does the same).
- **Preview, then Apply.** A compact table of the matched rows (overwrites amber, the old value on hover)
  and one line each for: rows matching no image, images with no row, overwrites, case variants, new
  columns, unused columns. Apply creates the new columns on every image of the set (`attr/create`) and then
  writes each attribute's changed cells in one `attr/set` call (`imageAttrApi.writeImportPlan`, shared by both dialogs) — `attr/set` is already the bulk form (many
  images, one attribute), so there is no extra route. The store is updated from the reply.
- **In the design dialog** the dialog runs in `use` mode: the values go into the design's table and grid
  preview (`/api/sets/experiment-design/preview`'s `attrs` override) and are written only on Confirm, before
  the rules — a rule for the same attribute has the last word, as in the preview. No store of its own: a
  table is a way in to `img.attr` (`docs/todo/GALAXY_LESSONS_PLAN.md`, L5).

**Physical size & timing editor** (`frontend/src/components/PhysicalSizeDialog.vue`) is a modal,
not a sidebar section — the first version crammed six fields + long explanatory paragraphs into
the 280px `MetadataPanel` sidebar and was unreadable. Built on the shared `BaseModal` shell (see
*Modals & dialogs* above). Explanatory text lives in tooltips
(the header's `pi-info-circle`, per-field labels, button tooltips), not inline paragraphs.
Actions all write only the toggled fields (X/Y/Z/Δt chips — untick what's already correct so a fix
to one axis doesn't also rewrite ones that are fine): **Apply** (to the selection it was opened
with, or just the focused image if none), **Copy to selected** (the other selected images),
**Fill flagged** (only the *other* selected images that currently show a warning — the
batch-fix-from-a-known-good-reference workflow). Also reachable via an "Open editor" button in
`MetadataPanel`'s sidebar (no specific image clicked — focuses the first selected/set image)
alongside a flagged-count badge for the set. When a target already has processed versions or
segmentations, a second (informational) line via `downstreamArtifactsNote` reminds that those were
built with the current calibration and must be re-run — corrections/measurements read pixel size
from the zarr, not this dialog, so an edit doesn't reach them retroactively.

**Name-column header buttons** (`ImageTable.vue`, next to "Name"): a `pi-exclamation-triangle`
toggle to select/deselect every currently-flagged image in one click (`selectFlagged`, amber when
active, shown on every module page), and a `pi-sync` **"Resync flagged from file"** button
(`resyncFlagged` → `POST /api/images/meta/resync`), shown only on `module === 'metadata' | 'import'`
(same gating as the page-icon "open editor" button), for images that were imported *before*
physical-size/timing `meta` was tracked at all. Their OME-ZARR is already correct, so this
re-derives `meta` straight from the `"default"` (original bioformats2raw) zarr, deliberately never
whichever version is currently `active` — drift/cellpose-correct outputs carry no OME calibration
metadata at all, see docs/ARCHITECTURE.md → *OME-ZARR dual-format* — rather than asking the user to type
known-good values back in or re-import. Both header buttons operate on `flaggedUids`, not the
checkbox selection.

**Inline cell editing** (`ImageTable.vue`). Attribute cells, **channel-name** cells, and the
exclusion **note** are all click-to-edit through ONE generic core (`startEdit`/`commitEdit`/
`cancelEdit`/`focusEditInput`, keyed `${uid}:${namespacedKey}`) — each field only supplies a
`save*(val)` persister (`saveAttr` → `attr/set`, `saveChannel` → `channelnames`, `saveNote` →
`inclusion/set`). Add a new editable cell by reusing the core + a saver, never a second edit
lifecycle. Channel edits replace one index in the image's name list and re-send the whole list
(the endpoint is list-valued); a cell is editable only up to the image's channel count
(`channelEditable`). This is why the metadata panel's channel section has no "copy to all" button —
naming is done per-cell in the table (bulk-assign-to-selection via the textarea remains).

**Attribute + channel editing is Metadata-page-only.** The attr/channel columns are *shown*
read-only on every page that sets `show-attrs` (so you can see the metadata in context), but they're
only *editable* where `ModuleLayout` is given `:editable-meta="true"` — i.e. `MetadataModule`. This
keeps metadata a single place to change (no accidental edits from the segment/track/cluster pages).
The exclusion note + include/exclude toggle stay editable everywhere (excluding an image from
processing is a per-page action, not metadata).

---

## TaskRunner component

`frontend/src/tasks/TaskRunner.vue`

Fetches task definitions for a category, renders parameter forms, and submits tasks over WebSocket.
Always rendered in the `#right` slot of `ModuleLayout`.

**Right-sidebar resize** is a shared composable — `usePanelResize` (`frontend/src/composables/
usePanelResize.ts`): a left-edge drag handle, min/max clamp, and (with a `storageKey`) width
persisted to localStorage. Used by both `TaskRunner` (`cc-taskrunner-width`) and `MetadataPanel`
(`cc-metadata-width`) so the behaviour isn't reimplemented per panel — add a resizable panel by
calling it, not by copying the drag math. (MetadataPanel wraps a non-scrolling outer element around
its scrolling body so the handle stays put while the panel scrolls.)

| Prop | Type | Notes |
|------|------|-------|
| `defs` | `TaskDef[]` | From `useTaskDefs('categoryName')` |
| `module` | `string` | Passed through to task dispatch |
| `selected-uids` | `string[]` | Images the task will run on |
| `selected-names` | `string[]` | Display names matching `selectedUids` |

Task definitions are loaded once per session via `useTaskDefs`, which calls `GET /api/tasks/definitions?category=X`.

`PoolThrottle` has **three hosts**, one component: the Task Manager toolbar, every module page's
runner (in the pool row), and the Chain page. Not Settings — it lived there because the popover was
once the only host, and a second surface for the same sliders is a place for them to disagree. Don't
add a fourth and don't copy the sliders.

**Threads per task** comes FIRST in the popover, above the pool sliders. It is two rows where the
pools are four cells with live occupancy and bars, so below them it sat under the fold of a
`max-height: 100vh` popover on a short window — present, scrollable and invisible, which is how it got
reported as "only on the module page". The short section goes first so both are reachable. One
slider for `CECELIA_TASK_WORKERS` — how WIDE one task may go, as opposed to how many run at once.
`GET`/`POST /api/tasks/threads[/set]`. Two things the pool sliders do not have: the readout reads
`auto · 8` when the number is derived from the core count rather than configured (a bare `8` reads as
a choice someone made, and the derived one follows the hardware), and a **Reset to auto** button that
clears the setting rather than writing the derived number down. The tooltip says the change lands on
the next task started, because the value reaches a task as an env var set at spawn. Formatting logic
is in `utils/threadBudget.ts` (`threadReadout`/`threadTip`/`clampWorkers`), tested there.

**Loading a param set from somewhere else** (`stores/paramHandoff.ts`): the flow-model vault's row has
a sliders icon — *"Load these settings into the Train form"* — because a model's manifest is very
nearly the form that produced it (13 of the 17 controls under the same key). The vault is on the
canvas and the form is in the module column, so the set travels through a one-shot store rather than
props. `TaskRunner` applies it via `resolveInitialParams`, saves it as a draft (it is now an un-run
edit) and shows a dismissible note saying where the settings came from and which fields the source
could not supply. The note clears on the first edit, since it describes where the form STARTED.

This is deliberately separate from the `valueNameInput` restore below, which reads this project's run
log: that cannot answer for a model trained elsewhere or fetched from a vault, which is the case a
published model is. Mapping quirks live in `utils/flowModelParams.ts` — the temporal scales are
stringified for `chipSelect`, the metric set is rebuilt from `droppedMetrics` against the options the
form offers NOW (so a newly-added metric defaults to in), channels come from the joined `channelName`
rather than the recorded indices (which mean nothing on another image), and `modelName`/`overwrite` are
never filled in, because targeting the model you were admiring is the opposite of the intent.

**Pool dropdown**: a `<select>` populated from `GET /api/pools`. On task switch, automatically
selects the pool matching the task def's `resource_pool` field. The chosen pool name is sent as
`poolName` in the `task:run` WS message, which `handle_task_run` in `sockets.jl` passes to
`run_task` as the `pool_name` override kwarg. The old concurrent-task slider
(`task:setLimit` / `tasksLimit`) has been removed entirely.

**The two task surfaces render through one list and one row mapper.** The `/tasks` manager
(`TasksModule.vue`) is a `SelectionTable` in `single` mode — a row IS selected, and what it selects is
what the log pane shows — so its selected-row highlight is the table's own `--cc-selected`
rather than the purple left rule it hand-rolled for a long time (`--cc-accent` is form-control chrome;
see `docs/todo/TASK_LIST_UNIFICATION_PLAN.md` for the dating). Both surfaces flatten `TaskEntry` to
row fields through **`utils/taskRows.ts`**, because `SelectionTable` renders `row[key]` and sorts by
row FIELDS — including the raw `elapsedMs` behind the formatted `elapsed`, since `4m 12s` sorts before
`59s` as text. Where the two lists genuinely differ they differ in their `#cell-*` slots (the manager
prefixes the image with a foreign-project label, the sidebar shows a uid chip), never in a second copy
of the derivation.

**Where a task runs is shown on both surfaces**, as `.cc-pool-tag` (server icon + pool name, the same
tag the chain board's nodes wear): a sortable **Pool** column in the manager, and a tag at the end of
the title row in the sidebar. It is the scheduler's EFFECTIVE pool (`docs/SCHEDULER.md` → *Resource
pools*), so a requested pool that isn't configured reads `cpu`, which is where it actually ran. Blank on
history rows from run-log entries written before the pool was recorded: unknown, never a guessed `cpu`.
The manager's toolbar is two rows: title, search and the icon buttons (View, throttle, pop-out) on top;
the FILTERS under it, status then **pool** as two segmented groups (so they combine: failed AND gpu).
History / This project / Auto-follow sit in the **View** popover: they are persisted preferences, not
per-lookup filters, and the button lights while any is off its default. The options are the pools the in-scope rows name (`taskPoolOptions`), not `/api/pools`,
so no chip filters to nothing. Hidden only when no row names a pool; a single pool still filters (it hides
older history rows that recorded none).

The per-module sidebar (`TaskList.vue`, also hosted by `BatchMoviesPanel` and `AnimationPanel`) is the
same table in `none` mode — a row there isn't selected, the buttons act — with two differences that
follow from the panel being ~280px wide:

- **the log expands in place**, through `#row-detail`, instead of into a side pane. `isExpanded` is
  only ever "the user opened this row": the running-task bar is its **own column**, not a second
  tenant of the detail row, so the predicate keeps meaning what it says.
- **`fit="content"` + `overflow-x`** on its own wrapper, so the columns can outgrow the panel and be
  dragged, rather than the panel being pushed wider (the containment `.task-list` needed as a card
  stack, for the same reason).

Its per-status row tint comes from `TASK_STATUS[...].tone` via `rowClass` + `:deep()` (the
`ImageTable` `.cc-row-excluded` precedent) — that `tone` field exists precisely so a component tints its
own chrome from the same tokens as the status light, rather than the raw hexes the card stack carried.

**The Task Manager in its own window.** The `/tasks` toolbar has a pop-out (↗) beside the throttle,
the same idiom as the console's: `modules/TasksView.vue` is a `bare` route (`/tasks-window`) that
mounts the SAME `TasksModule` full-window, with `standalone` set so it doesn't offer to pop out the
window you are in. One task manager, two mount points — do not build a second.

Two things are NOT the same as the console's, and both are load-bearing:

- **The popup has to be told which project, and then kept on it.** Cecelia has no "reopen the last
  project on load" — `/` is a neutral welcome page — so a popup starts with nothing open, and this list
  is scoped to the open project: with no project the window opens empty, `ws.adoptInFlight()` declines
  (no image names to resolve rows against) and none of the work already running appears. So the window
  reads **`lib/openProjectChannel.ts`** at mount, falling back to the `?project=<uid>` seeded into its
  URL when it was opened (the answer on a first ever run, before the channel has been written), and
  **follows switches made in the main window** thereafter — a popped-out list quietly scoped to the
  project you just left, still labelled as if it were current, is worse than an empty one. Not a
  toggle: turning OFF the manager's own *This project* is how you watch across projects. Both paths go
  through the ordinary `projectMeta.openProject`, so following costs a real project load in that window
  per switch. Two windows on one project is a state the app already supports; the boards'
  optimistic-concurrency check exists for exactly it.

  **The loads are serialised** through `utils/debouncedLatest.ts`, and that is not a nicety:
  `openProject` awaits a fetch before it writes anything, so two overlapping calls resolve
  LAST-RESPONDED rather than last-requested — switch A→B faster than A's response returns and the popup
  lands on A while the app is on B, silently and for good, since nothing re-checks afterwards. The
  window is most exposed at mount, with its first load already in flight. The shared scheduler queues a
  request that arrives during a run instead of racing it; don't replace it with a bare `await`.

  **The window names its project, in the toolbar and in `document.title`, and re-titles when it
  follows.** On `/tasks` the sidebar already says which project is open; the pop-out has no header and
  no sidebar, so without this the list silently rebuilds itself around a different project with nothing
  on screen to say why. It is also the only always-on evidence that following works at all — a bare
  route does not mount the docked console, so a log line would go nowhere visible, whereas the OS
  window title is readable without opening anything.

  The channel is `localStorage` + the `storage` event rather than a `BroadcastChannel`, for the one
  reason that decides it: the event carries state that PERSISTS, so a window that reloads or opens late
  reads the current answer from the same key it would have received an event about. Two things in there
  are load-bearing and easy to undo by accident — the publish watch is **not `immediate`** (every window
  boots with `current` null, so publishing on boot would have each new window announce "no project
  open", and a reload of the main window would drag an open pop-out to nothing), and the `storage` event
  **never fires in the window that wrote it**, so the publisher can't hear itself and the follower's own
  publish bounces back as an event every reader no-ops on.
- **A popout does not run the shell's background workers.** It is a second full app instance with its
  own WS, so everything `App.vue` starts, it starts again — and three of those act on the backend or
  on shared state rather than on the window: the viewer overlay restore (two requests per
  image open), the lab-log auto-capture (two captures per finished task) and the tip of the day
  (stamped as shown by a window whose bare route never renders the dialog). `lib/popout.ts`
  `isPopoutWindow()` gates all three. It answers synchronously — App.vue's setup runs before the first
  navigation resolves, so it reads the window, never the router — and it covers the three popout routes
  only: `/setup` is bare too, but it *becomes* the main window when the wizard finishes.
- **The window NAME is the popout's identity; the hash is only where it happens to be.**
  `POPOUT_WINDOW_NAMES` maps each popout route to the name the opener gives its window
  (`cecelia-console`, `cecelia-tasks`, `cecelia-viewer`), and `openPopoutWindow` takes the ROUTE and looks the name up —
  a popout route can't be opened into the wrong window, or an unnamed one, from a call site. Two things
  read the name back:
  - `App.vue`'s `bare` is `popout || route.meta.bare`, and the first half is the load-bearing one.
    `route.meta` exists only once the first navigation resolves, and that navigation awaits the boot
    guard's `refreshStartup()` fetch *plus* the route's lazy chunk — so before this, a popup painted
    the **entire app shell** first and swapped it out (measured on a warm dev server: header + sidebar
    from ~230ms to ~285ms; a cold boot or a slow backend holds that frame for a second or more). What
    it looks like is the app "greyed out": every module locked, no project, an empty task list, in a
    1100×700 window that was never meant to have one.
  - the boot guard in `main.ts` sends a popout that resolves to any other route back to its own
    (`popoutRouteOfWindow()`), because such a window cannot fix itself: the Task Manager popup on
    `/tasks` is `TasksModule` with `standalone` false, so nothing seeds its project and nothing follows
    the main window's switches — an empty list, permanently. The name survives what the hash does not
    (a reload, a restored session, a stale dev bundle whose router had no such route yet). Skipped
    while `setupRequired`, so it and the `/setup` redirect can't bounce a window between them.

### The volume viewer in its own window

**A third popout, and the only one with no docked twin.** `modules/ViewerWindow.vue` is a `bare` route
(`/viewer-window`, window `cecelia-viewer`) opened from the image table's eye — an in-browser WebGPU MIP
raycast of the image napari is showing, so the two can be looked at side by side while the browser side
catches up. It has no docked half because napari occupies that slot until it is removed; the plan and
the measurements behind it are [`docs/todo/WEB_VIEWER_PLAN.md`](todo/WEB_VIEWER_PLAN.md).

Three things differ from the other two popouts, each for a stated reason:

- **It does not follow the main window.** The Task Manager follows because a list scoped to the project
  you just left is worse than an empty one. This window is a *comparison* surface: a view being measured
  against napari must not move because someone clicked another image row. So the image travels in the
  URL (`?project=&image=&valueName=&name=`) and stays there; clicking ↗ again re-seeds the same window.
- **Contrast is not persisted locally, which is the opposite of the usual rule.** Every user-settable
  option on a module page must live in persisted view state, because a bare `ref()` silently RESETS and
  the option vanishes. Here the server answers contrast — the legacy viewer's own saved props file when the image
  has one, otherwise a percentile of one mid-stack plane — so the reset *is* the correct value, and a
  local copy would be a second source of truth for a window napari also writes. The two options that
  genuinely belong to this window (raycast `steps`, wire `compress`) are in the settings store and do
  persist. Who owns contrast after napari is gone is a decision, not an implementation detail.
- **The GPU it got is asserted, not assumed.** `requestAdapter({})` returns the INTEGRATED GPU, and
  Firefox blanks every `adapter.info` field, so there is no name to read. `powerPreference:
  'high-performance'` plus a `maxTextureDimension3D > 2048` check is the usable tell (discrete reports
  16384), and the panel says *Integrated GPU* when it fails. This is the browser-side twin of the PRIME
  trap in `app/src/napari.jl:55-59` — the cost of getting it wrong is ~6× the frame time, silently.

**2D is the default, and it is what makes a timecourse work.** The window opens on a single z plane for
anything with a z axis, with a 2D/3D switch and a plane slider; 3D is the max projection through the
whole stack. This is not a lesser mode — on `Dml3RG` (37 z, 4 ch, 181 t) a plane timepoint is 8.8 MB and
~13 ms of server read against 326 MB and ~400 ms, and the whole movie is **1.59 GB at one plane against
59 GB at full depth**, so it fits in the VRAM budget and the second pass through it is all cache hits.
Both views come out of ONE shader: a plane is a volume one deep seen face-on with `steps = 1`, which
samples the box midpoint — exactly that plane. What 2D does need is **orthographic** projection, because
under perspective a flat plane foreshortens towards the edges, which is wrong for a view people measure
on; the two share a framing convention so the toggle does not jump. **Z controls:** 3D has a **Depth**
range (↶ resets it to the whole stack); the **±** button at the end of the Z row swaps it for `plane ± n` —
in 2D a top-down MIP of the neighbouring planes, in 3D the same box rotatable, moved by the Plane slider.
**Side by side** (the header's panel icon, next to Back) puts the viewer on the right half of the screen; clicked again it goes back where it was. Dragged away by hand in between, the window is no longer side by side: the next click places it again, and the new spot becomes the way back. A page can place only a window the app opened, so the main window is snapped left by the user with the system's tiling keys (`snapKeys`: Super / Win / macOS Fn+Control + ←), where it folds its menu and panel to fit. On native Wayland the page can resize the viewer but not move it; when a placement doesn't land, a toast names the keys to snap it right. `lib/popout.ts::toggleSideBySide`.

**How it looks** (`VwLookBox.vue`) holds what was the docked sidebar, floating top right under the overview, level with *On the image*, as tall as its content, and folding like it (WHAT is drawn there, HOW it looks here; GUI_LAYOUT_PLAN → *Narrow windows*). Its top row stays visible folded; the sections fold. **Controls:** one top row (GUI_LAYOUT_PLAN V3): **View / Select / Edit** as three icon-only segments
(hand / pointer / pencil, the name leads each tooltip — worded chips wrapped 2D/3D onto a second row on a
narrow panel) (what a click does —
Select is the same knob as the pop manager's pointer button, same glyph; **Edit** is the reserved slot for the redesigned
correction tools: a Coming soon banner under the header, an empty panel, nothing edits, not persisted), **2D / 3D**, reset view ⟳, **turn 90°** anticlockwise / clockwise (plus a **90°/180°/270°** button, shown only while turned, that straightens) and **⚙**. ⚙ holds renderer, cache,
quality, 3D projection, the **corner** overlay (overview in 2D, XYZ axes in 3D)
and the **Debug** switch, which shows the Debug section (off by default, `cc.vw.debug`). The overview / axes
sit top right (80 px tall); both floating boxes start under them, level. The cache maps (tile / brick residency) are
in the Debug section, off by default — a renderer diagnostic, not on the image.
**Turn** (`rotateView` → `rotateQuarter`, `utils/volumeViewer.ts`) is `OrbitCamera.roll`, quarter turns only,
applied last in every shader's camera (`camera()` / `tileNdc`), so 2D and 3D, overlays and picking all turn
together; quarter turns keep every screen rectangle an image rectangle (`viewerPick.ts`). Reset view keeps the turn (the angle button straightens); the AI landscape's per-tile counts are asked on the
image-aligned grid (`imageTileGrid`) and mapped back onto the screen tiles (`screenTileIds`, `utils/landscape.ts`);
it persists with the camera and records: `angles[2]` of the view state (degrees), read by
`render_animation_run.py` (`view_camera`) and the Julia crop (`view_quarters`, `movie_render.jl`).
**Shortcuts** sits at the panel's foot (and in the header's Help ▾).
**Playback bar** (V2, `VwPlaybackBar` + `VwTimeControls`): time, z and level float on the image,
bottom centre, just above the strip where the scale bar and the status chips sit. Two rows on one grid
— buttons, buttons, slider, readout, chip, fold — so they line up. The bar fits its content (readouts
sized from the image's maxima, fixed chip widths) and keeps that size while values change; a bar with
only Level is just the chip: play, loop, the scrubber (the cache is painted on its own track: filled = cached, faint =
loading), t, an Fps chip; then z, the ± chip, the plane slider (Depth range in 3D), its readout, Level.
Fps and the ± width open in popovers rather than widening the bar. An image without time or z drops
that row. The chevron folds it to a pill — play, t, and z with its step buttons (a readout for a 3D
depth range) — over a read-only hairline of the cache and where t is (or where the planes sit in the
stack); remembered per profile (`cc.vw.playbackBar`); playback carries on while folded.
**Console row** (`VwConsoleRow`): loading, the level on screen, the renderer, the integrated-GPU warning
and the cache budget, in a strip at the window's foot; errors that break the view stay on the image.
`loadedPlanes` (`utils/volumeViewer.ts`) is the one resolver of which planes are SHOWN; the window is
off on the 2D tile path. The view state publishes them (`dims.zRange`), so a recording draws the same planes
(Match viewer, keyframes, Fill from view → a batch's **max** / 3D range) and restoring a keyframe puts
the window or Depth back (`zControlsForLoaded`). What the renderer HOLDS is `heldPlanes`: the same,
except that a window keeps `2n+1` planes at a stack end where the shown window clips, and the shader
draws only the shown ones (`setShownPlanes` → the `zwin` uniform, `voxelAt` in `mip_common.wgsl` /
`brick_common.wgsl`). So moving the plane never changes the texture shape: it re-points the held block
(`setZPlane`, a refetch of the planes only — no texture or atlas rebuild) or, near an end where the
block stops moving, just redraws. Changing the mode, the window width or the Depth range drops
every cached texture (different shape, different pixels) and refetches — ~4 s for a plane movie, ~90 s
for the volume, which is why 2D is the default rather than something you opt into.

**The timecourse is a VRAM cache, and the scheduling split is the design.** One `r16uint` texture per
cached timepoint under a budget (a visible setting, because the right number is the user's card:
a timepoint of the real target is 351 MB), evicted least-recently-used, never evicting the frame on
screen — dropping that destroys the texture the next draw binds, which reads as an intermittent black
frame under memory pressure. Two canonical schedulers, one per half: the **paint** goes through
`usePlotResize` (`redraw()` for a camera/contrast/timepoint change, `schedule()` for a resize, where the
size guard breaks the observe-render-observe loop), the **prefetch** through `debouncedLatest`. The
second is not tidiness — a scrubber fires per pixel of travel and *each position wants a different
prefetch window*, so a hand-rolled version starts a fetch before it can notice it was superseded, and
dragging across 100 timepoints puts 100 concurrent volume fetches (400 requests) in flight.

Two more shapes that look like polish and are not. Showing and fetching are **separate calls** —
awaiting the window fill before painting makes playback advance once per fill (seconds) instead of once
per frame. And playback **waits** for an uncached frame rather than skipping to whatever is resident:
skipping holds the frame rate by silently dropping timepoints, and nothing on screen would say data went
past unseen.

The pure half — URL building, the slab shape guard, LUT resampling, orbit maths, percentile contrast
(`utils/volumeViewer.ts`) and the cache's decisions (`utils/volumeCache.ts`: capacity, prefetch window,
eviction, strip bucketing, playback advance) — is unit-tested; see `docs/inventory/FRONTEND.md`.

**There is no VRAM setting, and that is the fix rather than an omission.** It used to be a megabytes
slider; setting it too high lost the GPU device. The question had no answerable form — WebGPU exposes no
free-VRAM figure, so neither the user nor the app can compute a safe budget. Instead every timepoint
texture is allocated inside a `pushErrorScope('out-of-memory')`, so a failed allocation is a scoped error
rather than a lost device: the cache holds at whatever fitted and reports *(GPU limit)*. The control that
remains asks how many **timepoints** stay instant, which is the outcome, and defaults to all of them.

**The channel colour picker is `SwatchSelect` + `CHANNEL_COLORMAP_OPTIONS`** — the same control the
batch-movie panel uses for channel colormaps, not the population manager's arbitrary-hex popover. Both
are "pick a colour"; this is the one whose domain matches, because a channel renders in a napari
COLORMAP and that round-trips to a name the server and napari both understand where a free hex would not.
A two-stop black→colour LUT is exact for these (every channel colormap is a verified linear ramp from
black), which is why the perceptual and `I *` maps are deliberately not offered.

**The window reports its own cache numbers**, and that is deliberate. The audit's headline "sub-millisecond
scrubbing" was measured on a 31-timepoint movie at capacity 63 — eviction was structurally impossible, so
it describes a fully-resident movie and not a bounded cache. The panel shows resident/capacity, hits,
misses and the last miss's wall time so the shipped cache is characterised from real use instead of
inheriting a number from a different configuration. See `docs/todo/WEB_VIEWER_PLAN.md` → P2.

### The Task Manager shows the project's history, not just the session's

The manager's list was built from WS frames THIS tab received plus the backend's in-flight snapshot on
connect — both of them about *now*. So a window opened after the work finished had nothing to show: an
empty manager for a project with hundreds of runs in it. The pop-out window is where that became
impossible to ignore, but a reload of the main window always had the same hole.

The history was never missing. Every run opens and closes an entry in its image's run log
(`app/src/run_log.jl` → `CciaImage.runLog`), which ships to the frontend **with the project** and is
already the source of truth for the image table's run tag and its per-image history popover
(`utils/runLog.ts`). **`utils/taskHistoryRows.ts`** turns those entries into the same `TaskEntry` rows
the live half produces, so there is one list, one row mapper and one log pane — and clicking a run from
three weeks ago fetches its real output from `{img}/logs/{fun}.log` through the backfill that already
existed for adopted rows. Toggle: **History** in the toolbar's View popover (`settings.tasksShowHistory`), **off by default** — the two are
different questions (*what is happening* vs *what has been done*) and the session view is the one
you want while you are running things, so the manager keeps the meaning it has always had.

A history row's id is its run's `taskId` only for the **first** entry carrying it — a set-level run
writes one id into every image it touched, and the id is the table's row key (duplicate keys cloned
rows on re-sort and left them behind when History went off). With history the list is long, so the
toolbar has a **Search** box (image name/uid, task, fun, module; every word must match).

They are kept distinguishable by `TaskEntry.history`, and that flag is doing real work in four places:

- **`forModule()` excludes them** — the ONE chokepoint for both the per-module task sidebar and the
  image table's per-image status badge, so neither surface inherits the project's whole history from a
  change that was about the manager. `clearFinished()` skips them for the same reason: clearing a row
  that lives on disk deletes nothing and it is back on the next hydrate. Because that exclusion is
  SILENT — a wrongly-flagged row would vanish from the sidebar and stop contributing to the badge, with
  nothing on screen to say so — **`setStatus` clears the flag when a history row goes `running` or
  `queued`**. It can: a history row is keyed by the run's own scheduler id, so a relaunch under that id
  lands its frames on it. The guard makes "a live task invisible on the page that started it"
  unreachable by construction rather than by argument.
- **Re-run is withheld** (`taskRerun.ts`). A history row is a *record of* a run, not a handle on one.
  Only the entries written by the modern `open_run_log!`/`close_run_log!` pair carry the `taskId` a
  re-run would launch under — measured at ~16% of the entries across this developer's own projects —
  so offering it would put the button on one row in six for no visible reason, and offering it on the
  rest would launch a task the list then has no row for (`setStatus` no-ops on an unknown id).
- **Dismiss is hidden**, same argument.
- **Cancel is withheld** (`canCancelTask` in `taskRerun.ts`), even on a history row still at `running`.
  Such an entry is usually a run whose process died with the backend; a live run has its own row, which
  the history row is dropped in favour of. A Cancel there reached nothing while looking like it worked.
- **`seq` is 0 and the `#N` is not rendered.** That counter numbers this session's work; handing 300
  archived runs a number each would push the next real task to #301 and mean nothing.

Two fields are genuinely sparse and **degrade rather than lie**: `finishedAt` (~12% of entries — no
elapsed, and `taskRow` already renders a blank Time and sorts blanks last, which reads as "not
recorded" rather than "instant"), and `taskId`, which is the dedup key against a live row. `taskId` is
sparse overall but present on exactly the runs that CAN collide — a run finishing in this session is
written by the same modern path — so the dedup is exact where it matters and vacuous where it cannot
apply. Rows are re-read wholesale on each hydrate (project, toggle, sets arriving) rather than
accumulated: the source is a file, not a stream.

**Task list scoping.** `useTaskStore().forModule(module, projectUid?)` and `clearFinished(module,
projectUid?)` take an optional `projectUid` — `TaskList.vue`/`TaskRunner.vue` always pass the
current project's uid so switching projects doesn't leave a previous project's (e.g. cancelled)
tasks visible in the module sidebar. `TaskEntry.projectUid` is what makes the filter possible; it's
stamped on every entry at `add()`/`addFromChainEvent()`.

The global `/tasks` manager (`TasksModule.vue`) used to omit it, as the cross-project view. It was
reported as a bug and it was one: the store is never cleared on project open (a run keeps reporting
into the tab that launched it, and `runningTasks.ts` adopts the backend's in-flight set on connect),
so after a switch the manager listed the previous project's runs with **nothing on a row to say so**
— a Smoothing run from the project you just left sitting above the training run you were watching.
It now scopes to the open project by default (`settings.tasksThisProjectOnly`, a toggle in its
toolbar), and the rule lives in `utils/taskScope.ts` because it has two exceptions worth pinning:

- a row with **no** project (`projectUid: ''`) is never hidden — a project *import* has none yet, and
  it is the job that creates one;
- an **export** names a project that is usually not the open one, dispatched from the project panel
  against any project on disk. That is a genuine cross-project row, which is why the scope is a
  toggle and not a rule — with it off, a foreign row is labelled with its project's name.

**A task frame only writes into its OWN project.** `task:result` does more than update a row: for a
task that produces a new image (`cropImage`/`copyImage` report `newImageUid` + `setUid`) it folds the
image into the project store so it appears without a reload. That was unconditional, and a task
outlives the switch that leaves it running — so one finishing in the project you just left would
`ensureSet` **its** set into the project you just opened and add its image to it. Foreign images in
the image table, indistinguishable from your own, until the next project load wiped them. The frame's
`projectUid` is now checked against the open one (`utils/taskScope.frameTargetsOpenProject`); a frame
that names no project still writes, since it is unattributable and refusing would drop legitimate
updates. `project.loadedProjectUid` records which project the loaded sets came from, and `App.vue`
logs a named mismatch if the two ever disagree again — the store previously held no clue at all, so
"the table is showing another project" had nothing to report itself with.

**Cancel all** — a `pi-times-circle` button next to "Clear finished" in the Tasks section header,
shown only when the current module+project has running/queued tasks. Cancels every one of them via
the same per-task path as the individual cancel button (`task:cancel`/`chain:cancel` over WS,
deduping so a multi-node chain run only sends one `chain:cancel`).

**A task cancel is not optimistic.** Pressing Cancel sets `TaskEntry.cancelling` — the button turns
into a disabled spinner ("Cancelling…") — and the row keeps its real status until the backend's own
`cancelled` (or other terminal) frame arrives. If no part of the backend was running the task, its
`task:cancel:ack {found: false}` withdraws the flag and `cancelAcked` writes the reason into the row's
log (client-side: a backend `task:log` for a dead id would mint a zombie row in the task console). If
neither arrives within `CANCEL_ACK_TIMEOUT_MS` (10 s — a dropped frame), the outcome poll in
`stores/ws.ts` asks `/api/tasks` and `cancelTimedOut` takes the row's status from there
(`expiredCancels` in `utils/runningTasks.ts`), so a still-live task gets its Cancel button back.
**Re-run mints a fresh task id** for the row (`restart()`), so the old run's late frames can't pin it. Chain cancel
(`cancelChainRun`) is still optimistic. Backend side: `docs/SCHEDULER.md` → *Task cancel is
acknowledged, and duplicate runs are refused*.

---

## Adding a plot or visualization panel

**First: is it a summary plot?** If the data is server-aggregated, you do not write a component at all —
drop a `app/src/plotDefinitions/<id>.json` and it appears in every "+ Plot" picker. See `docs/PLOTS.md`
→ *Hosting — ONE way*. The rest of this section is for the cases that need their own component.

**Where it goes.** Left column (`#plots` slot — `ModuleLayout` wraps it in the shared collapsible
section) for canvases that belong beside the image list; `#right` slot for a panel alongside or instead
of `TaskRunner`. Both slots hand you `setUid` / `selectedUids` / `selectedNames`, so a panel needs no
refs of its own. Reserve `#below-table` for rare extra custom content. Fetch over REST in
`onMounted`/`watch`, or subscribe with `ws.on` (see *WS events*).

Plot libraries in use — **two renderers, split by job**:
- **2D canvas** (no library) — **per-cell dot plots**: the gating scatter and the UMAP. Every point is
  drawn coloured by its LOCAL density (`plots/density.ts` `pointDensities` → the blue-heat ramp in
  `plots/flowColors.ts`) — that per-point colouring is the FlowJo/OMIQ look; contours come from
  **d3-contour** (`plots/contour.ts`). `PlotLayers` draws dots-or-contours plus population overlays and
  `GateScatterCell` composites it with `GateOverlay`. There is **no WebGL**: regl-scatterplot was
  removed (it survives only as an unused `package.json` entry). A 2D canvas suffices because the cloud
  is non-interactive, and export re-renders the same content at any scale instead of screen-grabbing a
  GPU buffer. See *Gating page* and `docs/PLOTS.md` §0.
- **Observable Plot** (`@observablehq/plot`, SVG) — **summary charts**: histogram, box/violin/beeswarm,
  bar, frequency/stacked, and (roadmap) heatmaps/tiled maps via `Plot.cell`/`Plot.raster`. Used
  wherever the data is **server-aggregated** (tiny payloads) and the ggplot `theme_classic` look /
  beeswarm / resize matter more than raw point throughput. See "Analysis-plot canvas (summary plots,
  Observable Plot)" and `docs/PLOTS.md` §0.

Why two: a per-point renderer is needed to draw every cell and sketch gates on it; an SVG
grammar-of-graphics library gives the cleaner publication look for pre-aggregated summaries. Never add
or swap a charting library without updating `docs/PLOTS.md` §0 (which owns the rationale) and this list.

### Plot loading state — delayed spinner

Heavy plots (a slow `/api/plot_data`, a big point fetch) must show they're working — a blank
panel reads as "frozen". But a spinner that flashes on every quick plot is worse noise. So the rule:
**a delayed spinner, never an immediate one.**

- `composables/useDelayedLoading.ts` — `useDelayedLoading(loadingRef, delayMs = 350)` → a `show` ref
  that flips true ONLY if loading stays true past the threshold, and clears instantly when it ends.
  Fast/cheap plots finish before 350 ms, so they never flash it; only genuinely heavy loads reveal it.
  Use `toRef(props, 'loading')` when the loading state is a prop.
- `components/plots/PlotSpinner.vue` — the shared wheel overlay. Put it inside a `position: relative`
  container: `<PlotSpinner v-if="showSpinner" label="Loading…" />`. It's `pointer-events: none`, so it
  never blocks the plot underneath, and honours `prefers-reduced-motion`.

Do **not** hand-roll per-plot "…" text or an immediate spinner. **Small/embedded plots stay out**: the
gate montage tiles (compact `GateScatterCell`, rendered by `GateMontage`) keep an unobtrusive dot, not a
wheel per tile — gate the overlay on `!compact` (or equivalent). Wired today in `SummaryPanel`, the
full-size `GateScatterCell` (Gate page), and both flow plots (via `useFlowPlanes`, which owns the
decision so the two cannot disagree); `ClusterMapView` has its own empty-state wheel. New heavy plots: reuse
these two primitives.

**A redraw with no request needs the wheel too.** Rotate 90°, a palette or a font size redraws a
summary plot entirely in the browser — no loading flag, and the synchronous Observable Plot build
blocks the page, so a wheel switched on inside it never paints. `PlotChart` therefore learns from its
previous draw (`utils/slowPaint.ts`): if that took ≥ 200 ms, the next one first shows the wheel
("Redrawing…") and dims the old chart, waits two frames so that paints, then draws. The wheel's CSS
rotation is composited, so it keeps turning during the draw. A host already showing its own wheel
passes `hostBusy` so the two don't stack (`SummaryPanel`). Fast plots never cross the threshold.
A view that draws its own Plot through `usePlotResize` opts in with `usePlotResize(host, render,
{ slowPaint: true })` and shows `<PlotSpinner v-else-if="redrawing" label="Redrawing…" />` on the
returned `redrawing`, plus a stale dim on its host (`TrackPathsView`, `TrackDiagnosticsView`); a small
one is listed with its reason in `composables/usePlotResize.test.ts`, which fails on an unlisted one.

**A slow plot should also say its content is STALE.** The flow plots dim the planes while a render is
queued or running (`.planes-stale`, tied to the same delayed flag as the wheel). Without it a slow
render is indistinguishable from a control that did nothing — which is how a debounced slider reads as
broken. Gate it on the delayed flag, never on raw loading, or it flickers on every drag.

**Gate scatters — one renderer, three hosts.** `components/plots/GateScatterCell.vue` is the ONE
scatter+gate body (2D-canvas dots + contour/pop-colour layer + gate overlay). The interactive Gate page
(`GatePlotPanel`, `mode` = rectangle/polygon) and every read-only montage tile (`mode="off"`) share it.
**Render modes** via the shared `RenderModeToggle.vue`: `points` (per-point pseudocolour), `contour`
(rings only — the fast path, dot pass skipped), `outliers` (rings + dots for the sparse tail, FlowJo /
old-R "contour ± outliers"). The maths is the pure, unit-tested `plots/density.ts` + `plots/contour.ts`.

Montages go through `components/plots/GateMontage.vue` — a grid of `GateScatterCell` tiles owning the
per-tile fetch (`plotmeta`/`plotdata`/`stats`), transpose reuse, optional coloured population overlays
and PNG/PDF export. Two tile producers: `GatingStrategyView` (tree-derived, responsive wrap) and
`GatePairsPanel` (a `ggpairs` matrix, `cols` set). A tile's `role` is `scatter` (fetch + render, the
default — so tree-derived defs need no role), `diagonal` (a labelled name cell, no fetch) or `corr` (an
upper-triangle Pearson-r cell reusing its mirror's points, no fetch). In matrix mode tiles get
`hideAxisLabels`, since the diagonal already names each channel. **Add a new gate-montage view by
building `PanelDef[]` and rendering `<GateMontage>` — never a second gate renderer.**

The gate scatter's axis chrome is HTML (tick labels + rotated axis names), so it doesn't inherit
Plot's `style.fontSize`. It takes an explicit **`fontSize`** prop (default 11) exposed as the
`--gate-font` CSS var and used by the tick/axis-name rules (so the vis **Font size** slider works on
the board's gating-strategy plot); `GatingStrategyView` forwards `vis.fontSize` through `GateMontage`.
Gate `%` labels (`GateOverlay.drawGateLabel`) are clamped to the plot box on **both** axes — vertical
fallback (above→below→inside) plus a horizontal clamp on the centred text — so a gate at the edge
doesn't clip the trailing `…%`.

### Generic plot-integration interface (reuse across surfaces)

A plot is defined **once** and appears on any surface — module page, **Analysis board**, and (future)
the **chain whiteboard** (`docs/SCHEDULER.md`) — via a flag. **No per-plot host wiring.** This is how you
"drop a plot onto the board" without touching `LayoutCanvas`/`ClusterPlots`.

**The contract a plot component must honour:**
- **Self-contained**: renders from a standard prop bag + persisted `state`, and **seeds its own defaults**
  (e.g. `ClusterHeatmapPanel` seeds `features` from the run — never rely on the host to seed). Persist
  every user-settable option in `state` (see "Persisting view state").
- **Standard bag**: `projectUid, setUid, imageUids, vis, state` (+ for cluster plots `popType, suffix,
  shownPops`; + panel chrome `index, active, docked, persistKey`).
- **Export hooks** for the board's PDF/CSV: `exportImage()` → a plot-only **light-theme** PNG (every export is
  light; on screen a plot follows the app scheme), and `getCsv()` → the shown data. (Interactive views may instead expose
  `exportFormats`/`exportAs`.)

**Two registries carry the surface "checkboxes":**
- `components/canvas/interactiveViews.ts` — interactive VIEWS (hosted by `InteractivePanel`), page flags
  `clusterPage` / `opticalFlowPage`, board flag `analysisBoard`, `category` + `sketch` (the `+ Plot…`
  picker's group and schematic — `docs/PLOTS.md` → *The `+ Plot…` picker*), the plugin flag `pluginPage`, the `rail` the plot
  needs, an optional `initialState()` seed for a new panel's state bag, and — for a view that slices by
  population — `popTypes`, the population FAMILIES it offers (same shape as a summary spec's
  `dataSource.popTypes`, read by the same `plots/popTypes.ts` functions, so the rail lists the family
  the ACTIVE plot can draw). See `docs/ANALYSIS.md` → *The rail*.
  A view that declares `popTypes` must also OFFER the family in its own controls — `PopFamilySelect` bound
  to `usePopFamily`, which is the one resolution shared by the control and the request. A read-only copy of
  that resolution pins the panel to whichever family the registry lists first, and every population the
  user ticks under a different one is then filtered out of the request with no error anywhere
  (`docs/TRACKING.md` → *Which picker, and why not the gating tree*).
- `modules/cluster/clusterPanels.ts` — summary-family cluster PANELS (wrap `CanvasPanel`), flags
  `analysisBoard` / `trackOnly` / `needsCols`, plus a `props(ctx)` mapper so the host binds panel-specific
  props generically.

**Hosts render from the registries**: each builds its `+Plot` picker (`PlotPicker.vue`, the one picker) by filtering on its own flag and
renders every slot with one generic `<component :is v-bind>`. So adding a plot to a surface = write the
component to the contract + one registry line + tick the flag. The cluster page (`ClusterPlots.vue`), the
Model Training page (`modelTraining/ModelPlots.vue`) and the board (`LayoutCanvas.vue`) do this identically —
there is no "cluster page way" and "board way", and a future chain-whiteboard host consumes the same
registries rather than re-wiring plots per node.

**RULE: a host names no view key.** Build the picker with `pageViews(flag)` / `boardViews()`; never
a local key list. The board once filtered a hardcoded `ANALYSIS_VIEWS`/`IMAGE_VIEWS` array, which made
the flag a lie — `flowModel` set `analysisBoard: true` and never appeared, with nothing failing.
`interactiveViews.test.ts` now fails if any view id shows up as a literal in `LayoutCanvas.vue`.

**`pluginPage` is the one flag a PLUGIN can tick.** A plugin names a view by its stable id in
`plugin.json` → `contributions.views`, and `SummaryCanvas` offers it under **Interactive** on that
plugin's custom module page (`docs/CUSTOM_MODULES.md`; PLUGINS_PLAN Decision 11). This is why the flag
is an opt-in rather than "any registered id": that page renders the summary canvas's own population
picker and no other rail, so a plugin-nameable view must be self-contained (`rail: 'none'`, ratcheted),
and `trackScheme` MUTATES — a manifest must not be able to request it. Ticking it makes that view's
**id** public: rename it and installed plugins get a "Plot not available here" notice instead of a plot.

**`docked` is the contract's chrome switch** — a panel reads it to hide what only makes sense
free-floating (its own Export dropdown), since the board exports via PDF/CSV instead. Details:
`docs/ANALYSIS.md` → *`docked` — the chrome switch*.

**Exception — the gating page (`gate/GatingPlots.vue`) is intentionally NOT registry-hosted.** It is a
single, *write-capable* gate-drawing workspace (`GatePlotPanel` draws/edits gates), not a multi-type
read-only plot host — the opposite of the board contract. The board hosts gating **read-only** via
`GatingStrategyView` (an interactive-registry view, `analysisBoard: true`). Don't try to fold the
gate-drawing surface into the registry.

See **`docs/ANALYSIS.md`** for the Analysis board itself (tabs, comic-plate layout, persistence keys,
the read-only cluster manager, and PDF/CSV export incl. the shared hi-res raster path).

### Auto-hide panel controls (plot fills the whole box)

`CanvasPanel` gives its **plot the whole box** and overlays the control surfaces, revealing them only on
hover (or when pinned). This is why a board plot — and its PDF export — fills its slot instead of being
squashed by a stack of dropdowns (the squashed plot exported as a clipped sliver; see `docs/ANALYSIS.md`).

- **Default ON** (`autoHide` prop, default `true`). The `#actions` (top) and `#footer` (bottom) slots
  render as absolute overlay strips over the body; a **pin** toggle (`pi-thumbtack`, next to the drag
  icon) keeps them visible. Pin/collapse are transient local refs (chrome preferences), not persisted.
- **Interactive views whose toolbar lives INSIDE the body** (`GatingStrategyView` `.gs-bar`, `ClusterMapView`
  `.uv-ctrl` — which carries the cluster-label **and** population-legend toggles, each persisted per
  panel in `state`, `ImageStripView` `.is-bar`, `FlowMetricsView` `.fmv-ctrl`) opt in by tagging that bar `.cc-panel-controls` **and** giving
  their root `position: relative` — the global rule in `style.css` (`.panel:hover`/`.panel.controls-pinned`)
  then auto-hides it by the same trigger. One mechanism for every control surface; don't add a second.
- **Opt OUT with `:auto-hide="false"`** where you interact with the plot constantly and controls popping
  over it would fight the tools — the gate-**drawing** panels (`GatePlotPanel`/`GatePairsPanel`) do this,
  so their render-mode / gate tools stay in flow.
- **Capture safety**: a `.capturing` ancestor (set on the board grid during export) force-hides every
  `.cc-panel-controls`, so a pinned/hovered strip never leaks into a snapshot.

### Canvas zoom (fit-to-view)

Every plot canvas — the Analysis board's fixed grid AND **all** free-floating module canvases
(`SummaryCanvas`, `GatingPlots`, `ClusterPlots`) — shares one visual zoom, so a big workspace fits the
screen without hiding the sidebar. `composables/useCanvasZoom.ts` owns the `zoom` ref + `fitWidth`/`fitHeight`;
`components/canvas/CanvasZoomControl.vue` is the shared slider/fit/% control. It's a **CSS
`transform: scale`** — purely visual: it never resizes a plot's own canvas or changes what's exported
(the export re-renders at full logical resolution; the board neutralises the zoom during PDF capture).

- **Fixed-grid board**: the grid scales inside a `.lc-zoom` footprint (sized to the scaled dims so the
  viewport scrolls); auto-fits width on first render if the board would overflow.
- **Free-floating canvases**: the panels scale inside a `.sc-zoom`/`.gp-zoom`/`.cp-zoom` layer; the
  population manager sits OUTSIDE it so the control panel stays full-size. Because panels are dragged in
  screen px, the host `provide()`s the zoom under `CANVAS_ZOOM_KEY` and `CanvasPanel` injects it into
  `useFloatingPanel`, which divides drag deltas by the zoom (else a panel moves `zoom`× too fast).
  - **Workspace grows on zoom-out** (`composables/useCanvasWorkspace.ts`): the zoom layer is sized to
    `viewport / min(zoom, 1)`, so zooming OUT enlarges the *logical* workspace (Tile spreads into it, a
    panel can be dragged across it) instead of shrinking everything into the top-left and wasting the
    page — the layer is the panels' `offsetParent`, so `useFloatingPanel`'s clamp uses the enlarged size.
    At ≥ 100% it stays viewport-sized (zoom-in inspects). "Fit" fits the actual plot bounding box
    (`useCanvasPanels.contentBounds`), not the zoom-dependent workspace.
  - **…and grows TALLER with its plots**: the workspace is also at least as tall as the lowest panel
    (`contentBounds.h` + 16px), so a Tile grid that needs more rows than fit — or a panel dragged down —
    extends the workspace instead of spilling out of it. **Only the height grows**; the width stays
    viewport-derived, since Tile takes its columns from the width and a horizontal scrollbar on a plot
    workspace is worse than a narrower grid. Each host (`FloatingCanvasHost`) has THREE layers:
    `.floating-canvas` (`position: relative` — the rail's offsetParent) → `.floating-canvas-scroll`
    (`inset: 0` — the measured viewport; scrolls SIDEWAYS only, when zoomed in past the width) →
    `.floating-canvas-zoom` (the workspace, `transform: scale`). Zooming out and growing compose: both are
    logical px, so a grown height is expressed in the same units as the zoom-expanded base.
  - **…and the canvas box grows with it** (`hostStyle`, a min-height on `.floating-canvas`): the PAGE
    scrolls to a low panel; the canvas has no vertical scroller of its own. It used to — a fixed 70vh box
    scrolling inside a page that scrolls too, so a panel past the box's bottom edge read as cut off. The
    base is the box's height *before* growth (`floorHeight`): measuring the grown box would ratchet (it
    never shrinks back) and Tile would lay out into the grown height.

**Zoom shortcuts** (all canvases, wired once in `useCanvasZoom`): **shift + mouse-wheel** over the canvas
zooms; **shift +/-** steps; **shift + 0** resets. Keys are ignored while typing in an input.

### Arrange + close: one button group, every canvas

`components/canvas/CanvasArrangeButtons.vue` is the toolbar group every free-floating plot canvas
renders — **Tile · Cascade · Close all** — emitting to `useCanvasPanels`' `arrangeGrid` /
`arrangeCascade` / `removeAll`. The Tile/Cascade pair had been copied verbatim into all four hosts
(`SummaryCanvas`, `GatingPlots`, `ClusterPlots`, `FlowPlots`); the rest of each toolbar legitimately
differs, so only this group is shared. A host that drives `useCanvasPanels` but renders its own
arrange buttons fails the *every canvas host offers Close all* testset — the point being that a bulk
close a user asks for on one page has to appear on all of them.

**Snap** (the magnet, beside Cascade; on by default) — while it is on, a dragged panel's edges snap to the other
panels' (touching or lined up, only with a neighbour that overlaps on the other axis) and to the
canvas's left/top edges, within `SNAP_PX` (`utils/panelSnap.ts::snapPosition`). Per canvas, persisted in
its `shared` bag by `useFloatingCanvas`, which provides it to every `CanvasPanel` (`CANVAS_SNAP_KEY`;
the drag reads the other `[data-snap-panel]` roots). Moves only — a resize does not snap.

**Tile has two modes, because panels differ in whether they accept the size they are given**
(`utils/tileGrid.ts`). Free-form panels (summary, cluster, flow) get `fill`: a near-square grid whose
cells divide the workspace exactly. The GATING pages get `square` (`useCanvasPanels(..., {
squareCells: true })`), because every plot panel there is `CanvasPanel :square` — it snaps its own
height to its width. For those, a cell wider than it is tall is a trap: the panel adopts the cell's
width, squares itself to width + chrome a frame later, and overflows the row it was just placed in.
Three plots in a 1600×800 workspace tiled 2×2 (cell 788×388) came out ~878 tall — 2.3× their row, the
"Tile makes the plots super tall" report. Square mode asks the other question — *which column count
gives the biggest square?* — and those three go 3 across at 522. The panel then has the last word:
`CanvasPanel` fits its square INSIDE the cell using the chrome it actually measures (the gate pages
keep their axis selectors in flow, so no shared estimate fits both panel kinds). A cell below the
The fit applies to **Tile only** (`ArrangeCmd.cell`): a cascaded window has no row below it to
overflow, so clamping it there would shrink the plot for nothing.

**Neither mode crams — the grid flows DOWN and the workspace grows.** When a cell would fall below the
readable floor (`MIN_TILE_W` 300 / `MIN_TILE_H` 260), Tile keeps the floor, takes its columns from the
WIDTH alone, and lets the extra rows go below the fold: 12 gating plots become 5 across × 3 down at
260px, and the page scrolls. It never overflows sideways. The workspace then extends to hold them
(next bullet), so the bottom rows are reachable both by scrolling and by dragging a panel into the new
room. **Tile is always sized from the VIEWPORT** (`tileBox`, i.e. `useCanvasWorkspace`'s
`workspaceBase`), never from the grown workspace — feeding a content-derived height back into the
layout that produced it is how you get a Tile that lays out differently the second time you press it.
There is a test for exactly that property.

**Close all arms first.** It is destructive and unrecoverable (panel state + persisted geometry), so
it goes through `ConfirmButton` like `TabbedCanvas`'s "Close board" — including `needs-confirm` being
false when the canvas is already empty, since a confirmation protecting nothing is just a click.
`removeAll` is scoped to the canvas's **current key**, so other images'/segmentations' canvases keep
their panels, and it drops each panel's persisted geometry exactly as `remove` does. A host that
wraps `remove` with extra per-panel cleanup must wrap `removeAll` too — `SummaryCanvas` does, to clear
the id-keyed `readouts` map.

### Show/hide the population manager

The floating manager (`PopulationManager` on gate/tracking + cluster pages, `SeriesPicker` on summary
pages, `ModelVault` on the model-training page) has a **toggle** next to the arrange-windows icons on
**every** module canvas that has one (`SummaryCanvas`, `GatingPlots`, `ClusterPlots`, `ModelPlots`),
persisted per canvas in the `shared` bag (`shared.showManager`, default shown). Wrap the manager
`v-if="showManager"`. One key name across all four — the training canvas called it `showVault` until the
rail work showed that was the same switch under a second name. The icon names the CONTENTS
(`pi-sitemap` for populations, `pi-database` for the model vault). `ModelVault` also carries a **kind
chip row** (optical-flow / denoise) that switches which vault is being browsed — one manager, one
refresh path, one delete/rename path.

**The vault is per install, so its list is scoped like the Task Manager's.** Default: your models from
the open project. A View popover (`pi-eye`, lit when off its default) holds **Other users** / **Other
projects** (`settings.vaultOtherUsers` / `vaultOtherProjects`, per profile), and a search box filters
by name, channel, user or project. A User / Project column appears only when its toggle is on — with it
off every row would repeat the same value. Who and where also show on row hover and in the details
modal's **Origin** group. A model with no recorded creator or project is never scoped out: that is every
model trained before the stamp. Rule + tests: `utils/vaultScope.ts`; the stamp is
`Cecelia.vault_origin_stamp` (`createdBy` + `project` in the manifest), resolved per row by
`vault_model_origin` (`api/src/vault_api.jl`), which recovers an older model's project from its source
image uids.

**A task form's vault picker follows the same scope.** A `select` whose `optionsFrom` names a vault
(`coastalModels`, `denoiseModels` — `vaultKindForSource`) renders as `VaultModelSelect`: options headed
**This project** / other project names / **Origin not recorded**, another user's model suffixed with
who trained it, and the same `pi-eye` View button (`VaultViewButton`, bound to the same settings — one
preference, not two). Options with no vault row (`None`, a model this chain will train) sit above the
headings. Hiding is a view only: validation still accepts every option, and the selected model stays
listed even out of scope. Rule + tests: `vaultPickerLayout` in `utils/vaultScope.ts`.

A training task's **model name** box (`valueNameInput` over a vault — `flowModels`, `denoiseModels`)
is `VaultNameInput`: the same scope and View button on its suggestions. Only suggestions narrow — the
vault is global, so a name an out-of-scope model holds is still accented as existing (`existingOptions`
on `SuggestInput`). Rule + tests: `vaultNamesInScope`.

The **Analysis board** has no such toggle: its rail is always shown and swaps by the active slot's
`rail` (`docs/ANALYSIS.md` → *The rail*).

---

## WS events — frontend side

Subscribe in `onMounted`, unsubscribe in `onUnmounted`:

```ts
import { ws } from '../ws'

onMounted(() => {
  ws.on('task:status', (data) => { ... })
})
onUnmounted(() => {
  ws.off('task:status')
})
```

For task results, the `task:result` message updates `img.filepaths[valueName]` in the Pinia project store automatically (handled in `ws.ts`). Panels that need to re-fetch when a task changes data should use **`useDataRefresh`** (see *Data freshness* below), not a hand-rolled watch.

Full WS message-type reference is in `ARCHITECTURE.md`.

### A dropped terminal frame is recovered, not tolerated

**Every frame reaches listeners through one function — `dispatch(data)` in `stores/ws.ts`.** `onmessage`
just parses and calls it. That matters because a task's terminal frame (`task:status` done/failed, or
`chain:node:done`/`failed` for a whiteboard node) is the ONE frame carrying its outcome, and the server
drops frames for a slow client **by design** (per-client drop-on-full queue — `docs/API.md`). Lose it and
the store pinned the task at `running` forever *and* silently skipped everything hanging off completion:
the image status, `bumpDataVersion` (so plots never auto-refresh), `refreshImageMeta`, the viewer reload,
the observer's completion watch. Five listeners, one missing frame.

So while this tab has work in flight, the ws store polls `GET /api/tasks/recent` (the rail's banked terminal
frames — every producer, jobs and batch movies included) and **re-emits the frame that went missing**
through that same `dispatch`. The reconstruction lives in `utils/taskReconcile.ts`. Rules worth keeping:

- **Rebuild the carrier the socket would have used**, not a stand-in: a chain run emits no `task:status`
  at all, so a chain node is recovered as `chain:node:*`. Swapping carriers would be a behaviour change.
- **A chain row is keyed by a synthetic `runId::nodeId::imageUid`**, so matching goes through
  `backendTaskId` (the `taskId` the chain frames carry) while addressing uses the store id.
- **Only act on an outcome the server can NAME.** A task that vanished without one (the backend restarted
  under us) is left alone — never guess a completion.
- **A late real frame for a recovered task is swallowed** (`recovered` set, keyed by scheduler task id):
  re-running the side effects would refetch plots, reload napari, and double-count an observer attempt.
- Adding a new completion listener needs none of this — subscribe with `ws.on` as usual and a recovered
  frame reaches you like any other. Do **not** add a second poller; `taskReconcile.ts` owns
  `/api/tasks/recent` and `utils/runningTasks.ts` owns `/api/tasks`.

### …and work that started before this tab did is adopted, not ignored

The other half of the same problem. The `tasks` store is built purely from WS events **this tab**
received, and nothing ever asked what was already running — so a page reload mid-run (or a second tab, or
the app opened on another machine) showed an **empty** task list while the backend segmented 20 images,
and each terminal frame then landed on a row that didn't exist (`setStatus` matches by id and returns
early). The tasks never appeared, not even as they finished — while the plots refreshed anyway, because
`bumpDataVersion` keys off the frame's `imageUid` rather than a row.

So on every (re)connect — and again when a project loads, since the socket usually opens first — the ws
store fetches `GET /api/tasks` and adopts the in-flight set (`adoptableTasks` in `utils/runningTasks.ts`,
the module that already owns that endpoint). Adopted rows show a true elapsed (the snapshot carries
`started_at`), take live progress/log frames from then on, and **can be cancelled** — `task:cancel` goes
by the scheduler's own id.

- **They support Re-run, because the snapshot carries the params the run was submitted with**
  (`list_tasks()` → `GET /api/tasks`). `rerun()` sends `params`, so without them the button would
  silently relaunch the task with the JSON spec's defaults — which is why the row is only offered Re-run
  once they are known. A snapshot that carries none (a backend predating the field, or a param set that
  can't be written as JSON — the route publishes `null` rather than a partial one) sets `paramsUnknown`
  on the row, which withholds the button. **No badge marks that**: it needs a backend older than the
  field to happen at all, and a permanent icon on every adopted row to explain a case nobody meets is
  the kind of standing UI noise [`docs/ui/COPY.md`](ui/COPY.md) exists to prevent.
- **One predicate decides it — `canRerunTask` (`utils/taskRerun.ts`).** Both surfaces that draw the
  button (the per-module `TaskList`, the `/tasks` manager) call it. They had their own copies and had
  already drifted: the manager offered Re-run on a **chain node**, whose `params` are `{}` because chain
  rows are built from `chain:node:*` frames — so the click relaunched the node standalone on defaults.
- **The log backfills from disk on first open** (`utils/taskLogBackfill.ts`). The scheduler tees every line
  to `{img._dir}/logs/{fun_name}.log`, so the output from before this tab connected is not lost — but that
  file is CUMULATIVE (one per image+fun, appended by every run), so the fetch passes the task's
  `started_at` as `since` AND the NEXT same-fun run's start as `until` (when one exists — history rows
  compute it in `utils/taskHistoryRows.ts` as `TaskEntry.logSliceUntil`); the server slices half-open
  `since ≤ ts < until`. Without `until` the slice runs to EOF, which is correct for a live task and any
  run with no successor; with it, an older history row shows only its own run rather than dragging every
  later run's output in too. Slicing is server-side because the file's stamps are local time and the
  server is the process whose clock wrote them (`_tasklog_slice`). Fetched lazily, on the click that
  opens the log — twenty adopted rows must not fire twenty requests for output nobody asked to see.
  No `started_at` (a queued task, an older backend) → no fetch, because the unsliced file would show a
  previous run's output as this row's.
  **Gated on `logSynced`, never on "the log looks empty".** The empty test was the original gate and it
  silently stopped working: a backend restart adopts rows that are *already producing output*, live lines
  land within the second, and by the time the user clicked the row it was non-empty — so opening a
  two-hour run after a restart showed only its last few minutes. A still-running row re-syncs on each
  open (the file has grown since), and the log header carries a **Reload log from disk** button for any
  row with a start, so a run *this tab* launched and then lost the backend under can also be read whole.
- **A known row's STATUS is reconciled even though the row itself is skipped** (`staleInFlightStatuses`).
  Adoption skips a row the tab already has because its entry is richer — but richer is not current: a task
  admitted to a pool slot while the socket was down never delivered its `queued → running` frame, and
  nothing else revisits it, so the row sat at Queued for the rest of the run (and the image table read
  "some active, some queued" with nothing actually queued). Deliberately **one** transition,
  `queued → running`: an ended row belongs to the outcome poll and a cancelled one is sticky by the
  user's choice, so repairing only the transition with no other owner keeps this from becoming a second,
  competing source of truth.
- **Chain nodes are adopted under the key their own frames use** (`runId::nodeId::imageUid`), so the next
  `chain:node:*` frame updates that row instead of adding a second one — which is why `list_tasks()`
  reports `chain_node_id`. A node with no node id is skipped: a **set-scope** node bypasses `run_task`, so
  it has no record at all. (The chain *board* recovers a reloaded run separately and more completely, from
  the run's own persisted state via `/api/chains/run` — it has every node, not just the in-flight ones.
  This is only the task list's copy.)
- **Also skipped**: a row this tab already tracks (its own entry is richer — matched on the scheduler id,
  which for a chain row lives on `backendTaskId`), an image the loaded project doesn't have (the snapshot
  carries no `projectUid`, so it may be another project's work), and anything not `queued`/`running`.
- **It does NOT copy the console's retire-on-miss rule.** `api/task_console.jl` drops a row that vanishes
  from the snapshot and tallies it "ended", because it may never see the terminal frame; the browser has
  the outcome poll above and recovers the *real* outcome instead of guessing.
- `runningTaskCount()` still counts the **whole** snapshot, including the rows adoption drops — "is the
  backend busy?" is a different question from "what can this tab show?", and a quit must warn about a
  chain node mid-write.

### Task elapsed time — the backend's timestamps, one formatter, one clock

**A task's start and end come from the backend, not from when this tab received a frame.** `task:status`
and `chain:node:*` carry `startedAt`/`finishedAt`, and the recovered frames carry the outcome row's
(`docs/API.md` → *Elapsed time is served, not guessed*). `stores/ws.ts` parses them with `parseRailTime`
and passes them to `tasks.setStatus(id, status, { startedAt, finishedAt })`, which **prefers them over
stamping `new Date()`** — a recovered terminal frame arrives seconds or minutes late, so stamping arrival
inflated every recovered task's duration by the poll delay. `new Date()` remains the fallback for a
producer whose start the backend never noted.

Two shared pieces, and a new elapsed counter must use both rather than hand-rolling a fourth copy (there
were three, and they had already drifted in what they printed):

| Need | Use |
|---|---|
| parse / format / compute an elapsed | `utils/taskElapsed.ts` — `parseRailTime`, `formatTaskDuration`, `taskElapsed(startedAt, finishedAt, now)` |
| a reactive `now` that ticks | `composables/useNowTick()` — ONE shared 1s interval, reference-counted, released with the component scope |

`useNowTick` exists because each counter owning a `setInterval` means N timers on N phases (two counters
on screen disagreeing by up to a second) and N chances to leak one. The counting logic lives in
`utils/nowTick.ts` so it is testable without mounting a component. Consumers today: `tasks/TaskList.vue`,
`modules/TasksModule.vue`, `components/ChainLiveNode.vue`.

Known gap: the `tasks` store is built from WS events only, so a tab opened mid-run has no row for work
already in flight — nothing to time. Rebuilding rows from `GET /api/tasks` would be a separate change.

---

## Data freshness — task-refresh (no per-plot reload buttons)

A task can rewrite data **in place** (same `value_name` / clustering `suffix`), so `img.filepaths`
doesn't change and a plot keyed on it never re-fetches. Rather than give every plot a manual reload
button, plots auto-refresh off a **targeted, per-image version signal**:

- `stores/project.ts` holds `dataVersion: Record<imageUid, number>`. On a successful task (`ws.ts`,
  `task:status == 'done'`) it bumps the touched image(s) — `bumpDataVersion(uid)`. A **set/combined**
  task reports all its members in the status message's `imageUids` (the backend sends the member list,
  not just the representative — see `api/src/sockets.jl`), so every member is bumped.
- Plots subscribe with the **one primitive**, `composables/useDataRefresh.ts`:
  ```ts
  useDataRefresh(() => props.imageUids, load)   // refetch only when a task touches one of THESE images
  ```
  It watches `project.dataVersionFor(theirImages)` and calls the reload fn only when an image *that plot
  shows* changed — never on unrelated tasks. Used by `useSummaryData`, `ClusterMapView`, the cluster panels
  (heatmap / HMM) and `GatingStrategyView`. **Do not** re-import the store and hand-weave a `dataVersion`
  watch in a new plot — call `useDataRefresh`.
- Gated by the global **`autoRefreshOnTask`** setting (Preferences → Interface, on by default). Because
  `useDataRefresh` is the single chokepoint, that one toggle governs every plot; off → plots refresh on
  the next input change, or on returning to the page (activation of a kept-alive page).
- **Channel renames are not tasks** — a rename is a POST, so the data version never bumps. A surface that
  copies `channelNames` out of a response also calls `composables/useImageMetaRefresh.ts`
  (`useImageMetaRefresh(() => uids, reloadLabels)`, not gated by `autoRefreshOnTask` — labels only).
  Ratchet: `composables/imageMetaRefreshCoverage.test.ts`.

This mirrors the older gate path (`gating:pop-tree` → `reloadToken`) and the old R app's success-time
`retrieveState`. The **image viewer** refresh is a separate, data-vs-image path.

---

## AppSidebar

`frontend/src/components/AppSidebar.vue`

All nav group headings are collapsible buttons. Clicking a heading toggles the group open/closed;
a chevron icon (`pi-chevron-down` / `pi-chevron-right`) reflects the current state.

The **browser viewer controls** are NOT in the sidebar — the sidebar only carries a launcher that
brings the viewer window forward. They live in that window; see *Viewer window controls* below.

### The nav catalogue lives outside the SFC

`frontend/src/lib/navGroups.ts` holds `NAV_GROUPS` (the static groups, in pipeline order),
`customNavGroup(categories)` and `allNavGroups(categories)`. **Add a page there, not in the SFC** —
three surfaces read the same list and must agree: the sidebar renders it, the view-profile editor
offers it (you can only curate pages that exist), and the guide picker checks a guide's pages against
it. Route paths must match `frontend/src/main.ts` — **pinned by `lib/navGroups.test.ts`**, which reads
the router's route table as source and fails both ways: a catalogue path the router cannot route, and a
routed page missing from the menu without an entry in that test's stated-exception list.

### View profiles — a curated sidebar

A **view profile** is a named, ordered SUBSET of the nav catalogue, so someone doing narrow work
(gating + behaviour on already-segmented data) isn't navigating 20 items. Definitions are drop-in
files (`<config_dir>/view-profiles/<id>.json`, served by `GET /api/profiles`); the *selection* is per user
(`settings.viewProfile`, `cc.viewProfile`). Built in the GUI — Settings → Interface → **View profile** is a
`ChipSelect` of the profiles plus "All pages", and **Edit** opens `ViewProfileEditor.vue`: one
reorderable `ChipSelect` per sidebar group, where the selection is the pages and the chip order is
their order, with `selectAll` for all/none and `ConfirmDeleteButton` for delete.

- Filtering is pure and tested: `utils/viewProfiles.ts` (`applyProfile`, `unknownPaths`,
  `hiddenGuideRoutes`). The sidebar renders `shownGroups`, never `allGroups`.
- **It is decluttering, NOT access control.** A hidden page still opens by URL, and no route guard
  consults a profile. Never treat a profile as a permission.
- The active profile shows as a badge under the project name in the sidebar, **only when it is not
  "All pages"** — a badge for the default state is noise forever. It is its own row below `.proj-info`,
  never a second line inside it: that row centres the folder icon and the ⋯ button against the name, so
  growing it moves all three.
- **`/` is the welcome page** (`modules/WelcomeModule.vue`), NOT a redirect. A `redirect` on the `/`
  record resolves before any guard — i.e. before the profile list has arrived — so a profile-derived
  landing page bounced on a cold boot. No page is privileged as "the start". It is one step at a
  time: with no project open (or after its "← Projects" button) it lists recent projects, with a
  spinner naming the project while it loads; with one open, only the active set's recipe (picked
  there, stored per set) and one Start / Continue button to the earliest step that has run on only some of the
  set's images, else the step after the furthest one that has run on it (`recipeProgress`; `GUI_CLARITY_PLAN.md` Decisions 13, 16).
- **A set's recipe drives the sidebar's flow and names each page's next step.** `utils/setRecipe.ts`
  (`resolveSetRecipe`, `suggestRecipe`, `pageCoverage`), saved through
  `composables/useSetRecipe.ts` (`POST /api/sets/recipe`). The sidebar is one view: an icon row of
  **places** (`ICON_ROW_ROUTES`: Workbench, Analysis board, Notebooks, Blackboard, Movies & figures,
  Chains; Tasks is a header launcher with a running dot), then the recipe's name as its picker
  (`SetRecipePicker titled`), the confirmed recipe one row per page with n/N while a row is part-done
  and the next arrow (`pi-arrow-right`, on the place's icon when the next step is one), then every other
  page, flat, folded under *Other pages* (`utils/flowRail.ts`). Clicking a row opens its page on the
  step's function (`rowFunction`, written through `rememberTaskFn`; the link stays the bare route).
  With no recipe the page list is the menu, unfolded. A suggestion from the axes changes
  nothing until it is picked. `docs/todo/FLOW_RAIL_PLAN.md`.
  The picker sits in the set row (`SetRecipePicker.vue`) as the recipe's own icon (from
  `lib/guides/recipes.ts`) with a menu, never its spelled-out title: the row is on every page and
  the title was too wide. An unconfirmed suggestion shows dimmed with a dot. The next step is the
  flow's arrow; the right panel's Next button was dropped (FLOW_RAIL_PLAN decision N).
- A guide whose steps visit hidden pages gets one **derived prereq** in the picker
  (`stores/guide.ts` → `profilePrereq`) — an amber "needs pages your view profile hides (…)" line,
  counted in "N missing", with **Start still working**. Derived from the guide's own `steps`, so a new
  guide is covered without declaring anything. **Only a page the menu offers can be hidden**:
  `hiddenGuideRoutes` takes the profile-filtered paths AND the unfiltered catalogue, because a route in
  neither (`/settings` from the sidebar footer, `/` the welcome page, `/console` the popout) is chrome
  a profile was never able to list. Measuring against the filtered list alone made the orientation
  tour — whose last steps walk `/settings` — read "1 missing" for everybody on a first launch, with no
  profile chosen. And a step names its page **two ways** — `route`, and a `nav:/movies` anchor, which
  points at the sidebar ROW for a page: `guideRoutes` reads both, since two guides ("Record a movie",
  "Build an animation") name Movies only that way and were silently unflagged. Pinned in
  `guides.test.ts`: with no profile active, no guide is flagged; drop Movies and both are.
- A listed path the app no longer has is dropped from the menu and named in Settings — a profile that
  quietly shrinks gives the user nothing to act on.

Full design: `docs/todo/VIEW_PROFILES_PLAN.md`.

### Nav item reference

```ts
interface NavItem {
  to:               string      // Vue Router path
  label:            string      // sidebar label
  icon:             string      // icon class e.g. 'pi-th-large'
  tip:              string      // tooltip text (required)
  disabled?:        boolean     // grey out the link entirely
  soon?:            boolean     // adds a "soon" badge
  requiresProject?: boolean     // grey + lock when no project open
}
```

Icons: pick from `lib/iconLegend.ts` (see *Icons* above) — use the `pi-*` name, prefix with `pi` in the class list: `['pi', item.icon]`.

---

## Comparing models in the preview

Tick other models under *Compare in preview* (`TaskPreviewControls.vue`, shown when the task's preview
has a model picker with more than one choice) and the task preview runs each of them on the same region
with the same settings. Pure logic: `utils/modelCompare.ts`; requests: `stores/taskPreview.ts`; the
viewer's side: `composables/useVwCompare.ts` + `components/viewerWindow/VwCompare*.vue`.

- **What runs.** One `/api/preview/run` per model, one at a time. The form's own params go first: that is
  the ordinary preview, and the reference. Each other model replaces the model of every **base** pass
  (`withModel`); a nucleus pass keeps its own. At most `COMPARE_MAX` (4) models. A model that fails
  (weights still downloading, a checkpoint that does not load) fails in its own pane only.
- **Which models are offered.** Those of the form model's `backend`, the pixi env that runs them: the
  preview worker lives in one env, and switching would restart it for every model.
- **What is matched.** The worker keeps the reference mask under the comparison's id and matches the
  others to it (`python/cecelia/utils/label_compare.py`): the same cell is an overlap (IoU) above 0.5.
  *Extra* = cells the form's model does not have; *missing* = its cells the other model lacks. This is a
  difference between models, not an accuracy: nothing here is ground truth.
- **What is drawn.** Outlines, not masks (the mask is hidden while comparing). *Side by side*: the
  viewer's canvas is the first pane, and each other pane is a copy of its frame with that model's
  outlines, so pan, zoom, contrast and channels are shared by construction. *Overlay*: one image, the
  form's outlines plus each other model's extra cells in its own colour. Layout and *Highlight
  differences*
  persist per profile (`viewerCompareLayout`, `viewerCompareDiff`).
- **When it shows.** 2D only, and outlines only on the plane and timepoint they were computed for
  (`outlinesApply`). The comparison is session-only and crosses to the viewer window like the preview's
  mask (`viewerStore.modelCompare`); *Use this model* and *Close compare* go back the same way
  (`compareAction`), so the form stays the one owner of its params.

---

## Viewer window controls

The viewer's controls live in its own window (`modules/ViewerWindow.vue`); the main window has no
viewer panel. Design: [`docs/todo/VIEWER_ON_THE_IMAGE_PLAN.md`](todo/VIEWER_ON_THE_IMAGE_PLAN.md).

- **WHAT is shown** — the "On the image" overlay (`components/viewerWindow/VwOnImageOverlay.vue`):
  segmentation rows (mask eye, one at a time; tracks; label-file chips; ⚡ live-preview rows via
  `composables/useLivePreview.ts`), population types, track ribbons, **Colour**, clear
  highlights. Rows/bags from `utils/viewer/segRows.ts`, colour-by columns from
  `utils/viewer/colourByColumns.ts`.
- **One colour pick** — *Colour* (per set, `settings.getColourBy`) is the only "colour by" in the viewer:
  Populations (default), a **track clustering** (the track table's `clusters.*` runs, their own group
  first, broadcast to cells — `ColourByColumns.trackClusters`), a lens score, a cell measure or a marker.
  The list (`colourByGroups`) uses the measure pickers' families (`measureGroups`) and splits the regions
  one group per run — *Region*, then each population *nearby* (`spatial.comp.<pop>.<run>`).
  Points, mask and ribbons all follow it; a clustering with cluster populations draws the populations'
  colours, listed by name in the Populations legend (`docs/POPULATION.md` → *Colouring by a categorical
  measure*). The mask: *Cell ids* (Segmentation section) or as the points
  (`maskColourFor` — a track clustering on a time-lapse draws the track-cluster pops by their eyes, a
  column with no population on paints every cell, else the shown pops shaded by the column). The
  ribbons: *Ribbons* (Tracks section) — *as cells* (each step as its cell's point: the column, else its
  sub-population, `ribbonColourMode`), population, dominant sub-population, track, speed, source. The
  Populations section shows the column's legend, not a second picker. Batch movies offer the same
  *Colour* and *Cell ids*.
- **HOW it looks** — the right sidebar sections (`components/viewerWindow/Vw*Section.vue`).
- **Version** — the provenance chip in `VwHeader.vue` (a picker when the image has several).
- **Share ▾** (`VwHeader.vue`) — Save image, Save as figure (one click, the frame on screen, turned as the view is, `utils/viewFigure.ts`), Record movie… (`QuickMovie.vue` in a popover), Draw and
  note (AI on only).
- **Edit** (interaction mode, one plane) — two strips, **Cells** and **Tracks**, with one log, one undo / redo and one *Update measures*.
  Two bars under the header: `VwEditBar.vue` (strip, Undo / Redo, `VwUpdateMeasures.vue` with its questions in a popover at the button, *Done*) and
  `VwEditRow.vue` (what is selected, its tools and actions, the flags), one row down to a 900 px window (`VwEditRow.browser.test.ts`). The image has the hint line and under
  it what the last edit did, until the frame changes. The side panel keeps *Fill cells*, *Keep neighbours intact* and the channels. `useVwEditMode.ts` puts
  the bars' values together (`bar`, `row`, `updateBox`). Tools are off from the press of *Update measures* until its run ends.
  *Cells* corrects the shown mask: Select, Draw, Paint, Erase, Split, Fill planes between, Merge, Delete.
  Each edit is saved to the mask's log and drawn at once; the mask store is not rewritten
  (`api/src/label_edits_api.jl`). Edit's letter keys work only while it is on, and leaving the single plane
  leaves Edit. *Update measures* writes the edits into the mask and its table
  (`composables/useVwMeasureUpdate.ts`, task `segment.update_measures`, `docs/SEGMENTATION.md` → *Update
  measures*); it asks for the measure settings only when the last measure is not on record. Layout:
  `docs/todo/correction-draw/mock.html`.
  While Edit is on the mask is drawn as outlines, so the image under a cell shows; *Fill cells* fills it (`contour`, `useVwEditMode.ts`; movies
  and stills keep the view's own setting). Until the mask or its tracks have arrived the hint line says *Loading…*, and a click made meanwhile is kept
  and picks when they are there, unless the frame was changed since or a brush is the tool. The first read of the whole mask (`open`) holds up edits, not clicks. The server compiles the routes this
  needs in the background when it starts (`_compile_viewer_routes`, `api/src/server.jl`).
  *Tracks* (movies only; `composables/useVwTrackEdit.ts`, keys and behaviour `docs/todo/track-direct/mock.html`): click a cell to select
  its track (Select, on when no tool is; Link and Draw cell go off once used, or by a second press), then Link (`L`), Break here (`B`), Draw cell (`D`, joins the track where it has no cell), Take out cell, Remove track.
  A click on a cell in no track offers *Start a track*, and *Add to track N* for the track selected before the click; it says why not when that
  track has a cell in this frame. It works before the track's first cell too, where Link refuses, and the track keeps its id and mother
  (`composables/useVwTrackAdd.ts`).
  It is drawn past solid, future dashed, white with a dark edge; the other tracks are thin and dimmed. Before a Link that takes a mother away, or leaves
  the track beside its own daughters, is saved the hint line says so (Draw and *Add to track* too, for a mother past her division), and after one that cut off an end the row offers it to the other track (`isJointOutline`: *Split outline* is there at a touch flag, on the frames where both cells are in one outline, and at a two-in-one flag's cell). Every request sends the stamp of
  the tracks drawn. When the server names others, the selection is dropped and the new ones are loaded first, and an edit
  (a drawn outline too) pressed while another window's was still loading is refused, so no click acts on tracks nobody has seen. Outside the strip the waiting edits lie on everything drawn or counted from the tracks (dots,
  ribbons, colour by track, *tracked* counts: `storedLayers` in `composables/useVwOverlayLook.ts`). Measured values stay as stored until *Update measures*: the
  classes tracks are coloured by (dominant sub-population) and the landscape tiles' track counts; a movie shows neither
  outline nor track edits before it. Track ids shown from the timeline or a plot are of the stored tracks and light those
  cells (`storedTrack`). The timeline draws the stored tracks and says so while edits wait
  (`composables/useWaitingEdits.ts`). Edits made on tracks since replaced can only be removed (*Remove track edits*). Which task
  *Update measures* starts comes with the state (`updateFun`, `utils/viewer/trackEdit.ts`).
  At the row's end: how many **flags** are left, Previous / Next (`,` / `.`) and *Fine*, which *Flag again* or Undo takes back until the next step or edit (`composables/useVwTrackFlags.ts`;
  it is not in the log). What a flag is about stands on the image, in the viewer's own words (`flagText`, `flagTip`); the timeline has the server's. A gap or touch opens on the second track's first cell with Link from the first, a jump on the first frame
  after it (then `B`), two cells in one outline on that cell with *Split outline*, a new cell with its outline and the two buttons above. The Track page's *Correct tracks* and the
  timeline's *Correct* open the window on this strip (`edit` in `utils/viewerWindow.ts`), *Correct* on the picked track at its cell nearest in time (`track`). After each edit the flags are looked for again beside the edit queue; an answer counts only
  for the `seq` and `stamp` the state names, and Previous / Next wait for it. The place in the list is kept by the flag's cells
  or tracks (`movePlace`, `utils/viewer/trackFlags.ts`). *Update measures* first says how many flags would be lost
  (`unfinished`), with *Update anyway* and *Go back*; with none it starts at once, and a scan that fails or hangs can be passed over.
- **⚙ Advanced** — Remember (`viewerAutoSaveLayerProps`) and Re-read from disk.
- **Auto-update on task results** — `composables/useViewerAutoUpdate.ts`, mounted once in `App.vue`
  (main window), so it runs whether or not the viewer is open.

**Getting there**: the image table's eye opens the window; the header's Viewer chip (`AppHeader.vue`)
and its copy in the maximised set row (`HeaderLaunchers.vue`) bring it forward or reopen it on the last image
(`composables/useViewerLauncher.ts` → `raiseViewerWindow`). The viewer's ← back returns to the main
window.

### Channel lens

A circle on the pointer that draws **its own channel set** over the 2D view, so a multiplex slide
(60 markers) keeps a quiet context — DAPI, a structure marker — while the lens shows the panel being
read. The focus+context idea is Scope2Screen's (Jessup, Krueger et al., IEEE TVCG 2022,
doi:10.1109/TVCG.2021.3114786); no code is taken from it.

- **Switching it on**: the lens chip beside Readout in the overlay strip (`VwOverlayToggles.vue`,
  `settings.viewerLens`). The two pointer tools are exclusive — the one just switched on wins
  (`pointerToolChips`). 2D only, like the readout. Its radius is on the tissue, in µm, so it grows
  as you zoom in, like the population dots (`settings.viewerLensRadiusUm`; 0 = the image's default).
  The switch and the radius are **per image**, saved with its view (`viewerProps.ts` → `lens`), not
  preferences: a lens switched on in one image does not follow the pointer into the next, at a radius
  sized for a different scale. The Annotations slider spans 1% to half of the image's short side,
  starting at a tenth, capped at 10 µm / 500 µm / 100 µm (`LENS_UM_CAPS` — a whole slide no longer
  gets 60 µm to 3 mm), in round steps (`lensRadiusRangeUm`); a radius set in px (a ref, a lens
  figure) snaps to them (`lensRadiusUm`). A pending view left in storage longer than a handoff takes
  (`freshSeed`, 2 min) is dropped when a viewer starts, so a lens meant for another window never pins
  itself into one opened later.
  Alt+wheel over the image moves it 10% a notch (`lensRadiusWheel`).
- **Pinning**: a click (no drag) pins the lens to the tissue (`lensPin`, level-0 px; `lensScreenAt`
  places it through the camera, so a pan or zoom carries it); a click unpins it back onto the
  pointer. A pin is kept with the image's viewer props (`webgpu.lensPin`, `utils/viewerProps.ts`), so a
  reload brings it back while the lens is on. Pinned, the chip holds still and takes clicks: unpin, **@ Kiwi** (the view's Kiwi ref
  carries the lens and its channels by name — `viewerRefFor`, schema `viewer.lens`; clicking that ref
  reopens the viewer centred on the lens, zoomed so it fits the radius slider, and pins it again with
  those channels — `pointTarget` → `pendingViewState.lens` → `lensFocusView` + `placeLens`; 2D only)
  and **Draw and note** (a capture to Kiwi
  and/or the paired Claude session, the DrawSurface switches). Select mode keeps the click for picking.
- **Readiness line**: the chip counts the layers DRAWN, not what was run, so a missing Regions /
  Track clusters group gets one dim line saying which (`lensReadiness`, `utils/viewer/lensReadiness.ts`,
  from `/api/viewer/pop-types` + `spec.popVisible`): *not drawn* — "Regions not shown · Show" (turns the
  layer on) — or *not run* — "No regions · Cluster regions" (opens that task's form in the main window,
  `openTaskInMainWindow`; never starts it). Track clusters only on a time-lapse — a still never counts
  them. The MCP / Kiwi lens report carries the same as `missingLayers`. Clickable once pinned.
- **Find similar** (pinned chip): runs `clustRegions.lensQuery` on the image's region run (a picker
  when there are several) — every cell of the run's images gets a score column, `spatial.lens.lensN`,
  how alike its neighbourhood mix is to the lens's, above the run's average cell (0 = no more than the
  average cell, 1 = identical) — and the view is coloured by it. A filter population on the column keeps "places like this". Disabled without a
  region run. The run picker, when there is one, sits on its own row above the button. `composables/useVwLensQuery.ts`, `utils/viewer/lensQuery.ts`; `docs/todo/LENS_QUERY_PLAN.md`.
  The score is drawn on a **fixed scale, 0–1** (Julia `fixed_colour_range`, read by `_cb_scale_of`, so
  viewer and movie agree): one colour is one score on every image and every lens, and an image with no
  matches stays dark. A lens across two tissues warns (QC `lensQuery.mixed_lens`): its averaged mix
  matches the boundary between them, not either.
- **Lens figures**: each Find similar also saves a still of the lens to **Movies & figures** — cropped to
  the lens (`lensFigureSpec`: its diameter, outlined by the spec's `circles`), tagged `lens`, the figure
  spec carrying the viewer's recorded `look`, whose mask, populations and tracks it draws on the merge row (FIGURES_PLAN → Overlays) — and its
  registry entry carries the lens (`lens`: image, x/y/r, frame, region run, score column, the run's
  images, and the **look** toggled at the click — `LensLook`: the view, the segmentation shown, population
  types and eyes, tracks, graphs; `_clean_lens`, `api/src/movies_api.jl`). Movies & figures is where a
  lens is renamed, tagged, starred, put on the board. **Open** (there, or Go to here — shown only on the image the lens was drawn on) restores the view and
  the look and re-pins the lens (`lensOpenPending` → `pendingViewState.lens` → `applyLensLook`); it never
  turns scores on. **Delete** removes the figure and its score column on every image it scored
  (`_drop_lens_scores!`, the `lensScores` run kind).
- **Stale lenses**: each scored table records the region run its scores read (`{vn}.lensscores.json`,
  `write_lens_record!`: the run's `at` stamp + features). When Cluster regions is re-run under that suffix,
  on another basis or the same one, or deleted, the lens keeps its column (a filter population on it keeps
  working). The Lenses section then says **stale** (tooltip: why; the listing's `lens.stale`), and so does the
  Runs tab label (`lens_score_stale`). Find similar again refreshes it. A lens scored before records existed
  shows nothing: there is nothing to compare.
- **Lenses** section (panel, `VwLensesSection.vue`, shown once a lens figure has scores on this image —
  `lensFiguresFor`): per lens its name (the figure's display name, else `lensN` — click to rename, the same
  display name Movies & figures sets), **Show scores** (colour by its column; off = no colour-by), Go to
  (centred on the lens: the saved view's channels and zoom, re-centred by `lensFocusView`), delete. The chip only says `✓ lensN` once its figure is saved.
  Scores land wherever *Colour* does — the dots; the mask unless *Cell ids*; ribbons on *as cells*,
  track-cluster ribbons included. Unscored cells (no value — e.g. untracked) draw `NO_VALUE_HEX`, a dark grey below the
  ramp's floor, so they never outshine a low score; a movie draws the same (`NO_VALUE_COLOUR`).
- **On a time-lapse** the chip counts the frame on screen (cells inside at that frame; tracks with a cell
  inside at that frame), like everything it draws — or, with the pinned chip's **this frame / all frames**
  switch, every frame (`lensAllFrames`, `t` -1 to `lensPopCounts`: cells inside at any frame, cell-frames
  for the track-cluster group). Find similar follows it (all frames = the lens's cells from every frame,
  `lensT` -1). Per image, saved with the lens (`viewerProps.ts` → `lens.allFrames`).
- **For Claude**: `get_viewer_screenshot` answers a `lens` beside the view — where, pinned or not, its
  channels, the cells and populations inside (the chip's numbers, `trackClusters` and `regions` as
  their own groups); `set_viewer_view` `{lens: {x, y,
  r, channels}}` pins one, `{lens: false}` switches it off (`placeLens`, `lensRadiusUm`).
- **Its channels**: while the lens is on, each channel card has an aperture button — in the lens or
  not, independent of the eye (`ViewerChannel.lens`); its place is kept while the lens is off, so
  nothing shifts. *Every channel in the lens* is in the section's ⋯ menu. Saved
  with the image's viewer props, like visibility.
- **No channel picked = a spotlight**: the lens shows the view as it is and everything outside it
  dims (`LENS_DIM`, the ROI spotlight's on-screen level), points and tracks included. Decided in the
  shader from the picks, so the viewer and a recording cannot disagree.
- **The chip beside it** names what it draws (its channels one per row, the first `LENS_CHIP_CHANNELS`
  then *+n more*, which a pinned chip opens; or *Spotlight*) and counts what it holds:
  the cells inside, and each drawn population's count and share of them — the fullest first (`lensPopCounts`,
  `lensChipPops`). Centroids on the frame and planes the markers are drawn on, so the numbers match
  the points; a segmentation's cells counted once across its pop types. Below, one group per source
  so each share column means one thing (`lensChipCounts`): **track clusters** (*n tracks* — the
  clustered tracks' cells inside on this frame, one per track; each cluster's share of them, a hidden
  cluster still in the total), counted as drawn — the ribbons' eyes and colours
  (`trackclustPayloads`, `trackSourceColours`) while the Track-cluster ribbons are on, else the mask's
  when it draws the track clusters (`maskColourFor`); then **regions** (the `region` pop type's populations, on
  with its switch — shares of the same cells as the cell pops; left off when none is inside). Viewer only — a recording
  draws the lens, not the chip. Scope2Screen's lens shows a cell-type summary the same way.
- **Drawing**: `shaders/lens.wgsl`, included by every pass that draws the 2D view (tile, flat,
  brick, their point and track passes, and the movie host's): per channel the `ch[c].w` lane says "picked for the lens", the
  `lens` uniform is centre + radius + rim in framebuffer px. The tile atlas holds only the channels it
  fetched, so the fetch set is visible ∪ lens while the lens is on (`lensFetchChannels`).
- **Screen in the viewer, tissue in a recording.** The lens follows the pointer — a pan slides the
  image under it — and stays where the pointer left the canvas. The published view state carries it
  pinned to the tissue (`lensForRecording`: L0 px centre + radius), because a movie crops to the image
  and picks its own size. Record, the compare grid, stills and animations draw it (keyframes tween its
  centre); a **batch** does not — a spot on one image's tissue means nothing on another's. Pure
  logic: `utils/viewer/channelLens.ts` (tested); server: `lens_state` (`movie_render.jl`).

---

## Task definition fields — resource_pool

The TypeScript type `TaskDef` has `resource_pool?: string` (optional string). Every task JSON
in `app/src/tasks/<category>/<name>.json` should include this field:

```json
{ "resource_pool": "cpu" }     // general CPU compute — most tasks
{ "resource_pool": "gpu" }     // the GPU — cellpose family (limit 1)
{ "resource_pool": "io" }      // local disk — import/convert/crop
{ "resource_pool": "hpc" }     // jobs dispatched to the HPC cluster (no tasks yet)
```

The `tasksLimit` field and the concurrent-task slider have been removed. `TaskDef` no longer
has a `tasksLimit` field. The pool dropdown in `TaskRunner.vue` reads `resource_pool` and
pre-selects the matching pool from `/api/pools`.

---

## Chain whiteboard

Route `/chain` → `frontend/src/modules/ChainModule.vue`.

The whiteboard is the visual authoring tool for chain templates. It reads and writes the same `chains/<name>.json` format that `run_chain` and `save_chain_template!` use from the REPL — one format, **three** authoring paths: the whiteboard, the REPL, and Claude via the MCP `create_chain`. The whiteboard overwrites (`POST /api/chains/save`, the user saving their own canvas) while the MCP route is create-only, but **both are validated** — save used to write verbatim, and an unwired start dot went through it unnoticed (`docs/API.md` → `/api/chains/save`). **Nothing but the whiteboard can start a run.** See `docs/SCHEDULER.md` → *Who may author a template, and who may run one*.

The action row is **two `.cc-btn-group` strips** — chain-file actions (New / Rename / Delete) and canvas actions (Start dot / Tidy / Reload / Save). Seven free-floating icon buttons did not fit the narrow palette, and the grouping says which belong together. Two things made the last button in each strip sit visibly apart: Save carried `cc-btn-dense-save`, a class that exists nowhere (so it missed `.cc-btn-icon.cc-btn-dense`'s 1.25rem square and rendered full size), and `ConfirmDeleteButton` is the one group member that is not a `.cc-btn` — it keeps `.cc-del` because it owns its armed/danger states, and on its own that brings a radius, a transparent border and no background. `style.css` now composes `.cc-btn-group > button.cc-del` into the strip (element+class, so it outspecifies the component's scoped rule whatever order the sheets land in), squaring it only when it is icon-only so a labelled delete still sizes to its text. **A new group member that is not a `.cc-btn` needs the same treatment** — the group's joining rules key off `.cc-btn`.

**Selection, framing.** The config panel follows Vue Flow's selection (the node highlight), never a `node-click` toggle — a click with any mouse travel is a drag to Vue Flow, so a click-driven panel diverged from the highlight. Every chain load fits the chain on screen, and the toolbar's **Fit** button (`pi-reset-view`) does the same after panning away. `applyTemplate` waits a tick between clearing and adding: node ids repeat across chains (`__start__` always), and a same-tick swap reuses the old element without re-measuring its handles, so edges drew from the node's corner.

**Node positions and Tidy.** `positions` is whiteboard-only sidecar data, so a template authored elsewhere (the REPL, or Claude via the MCP `create_chain`) has none. `applyTemplate` then lays the DAG out via `layoutDag` (`utils/dagLayout.ts`) instead of stacking every node in one row, which hid a fan-out — and reviewing the graph is the whole safety model for an authored chain. Per-node fallback, so a partially-positioned file still places what it knows.

**The start dot is laid out WITH the graph.** It is not a template node, so `layoutDag` never sees it — and its fallback position used to be a hardcoded constant. The two were then placed by unrelated mechanisms, and with `EDITOR_GRID.originY` at 120 against the dot's y of 40 an authored chain always opened with the dot parked in the corner and a long dashed swoop to the first task. It reads as *"the start node is not connected"* — the one thing a reviewer must be able to see at a glance — and it was wrong: the edge was there all along. `startDotPosition` (`utils/startDot.ts`) now places it one depth step left of its first target, on the same row. A persisted `positions['__start__']` still wins, so a dot the user moved stays put.

**Tidy** (`pi-sitemap`) re-runs that layout on demand, via a `TeleportPopover` listing `LAYOUT_VARIANTS` — direction (left-to-right / top-to-bottom) × spacing (normal / compact), flat, so every combination is one click with no hidden state. A popover of *actions*, deliberately not a `ChipSelect` — each row fires and none persists as a selection. Compact trims the two axes **asymmetrically**: a task node is up to ~182px wide, so the flow axis has little room and most of the saving comes from the across-axis (a uniform scale factor would have overlapped horizontally). Unlike the automatic path it **overwrites** existing positions, so it stays a button the user presses; it doesn't save, so ↻ restores the previous arrangement until they hit Save. `utils/dagLayout.ts` is the ONE geometry — the Live tab's run grid uses the same `layerLanes`.

**A model this chain will train.** A `model` select is enumerated from the global vault server-side (`_inject_dynamic_options!` → `list_coastal_models`), which is right everywhere except inside a chain that trains the model it then segments with: at author time the vault has nothing to offer, so the wiring could not be expressed at all — the user picked "None" and the run failed at the segment step with *"No optical-flow model selected"*. `withChainProducedModels` (`utils/chainModelOptions.ts`) extends any select declaring `field: "models"` with what an **upstream** node produces, labelled *"(trained in this chain)"* so a name with no file behind it does not read as an available model. Appended, never replacing, and never duplicating a real vault entry. Ancestors only — a model trained later, or on a branch that has not joined, would wire a run that cannot work. The server accepts the same forward reference (`_chain_produced_names`, `docs/SCHEDULER.md`); **neither half is any use alone** — validation must accept it and the picker must offer it.

`ChainModule` is kept alive (`App.vue` → `KEPT_ALIVE_PAGES`, see *Kept-alive pages*), so navigating to other pages and back does **not** reset unsaved edits. Edits clear only on an explicit reload (↻ button), a chain switch, or a project switch.

**Next step from a drag.** Dragging from an output dot onto empty canvas opens a `SearchSelect` there:
steps with an input for that output first (*Uses …*), then every other by page, because an edge can also
carry order alone (`utils/chainNextStep.ts`). A pick adds the step, the edge and the prefilled input as one
undo step. Vue Flow ends EVERY connection drag with `connectEnd`, joined or not, so the handler checks
that nothing connected and that the release was on the empty pane. `screenToFlowCoordinate` takes client
coordinates: it subtracts the canvas's own offset.

### Layout — Edit tab

The Edit tab is built from the module-page shells (GUI clarity slice 9): both side panes are
`CollapsiblePanel`s, the right one is the same shared right panel as every module page (and folds with
it), node config uses `.cc-panel-section`, the image picker is `SelectionTable`, and Run is `.cc-btn-run`
at the bottom of the right panel — where Run sits on every module page.

```
Left (CollapsiblePanel side=left)  Center (flex)             Right (CollapsiblePanel, shared fold)
─────────────────────────────────  ──────────────────────    ─────────────────────────────────────
Chain selector                     @vue-flow/core canvas     Node config (on a node click)
[New|From past runs|Rename|Delete] Node palette drop target  - Scope / barrier / pool / version
[Start dot|Tidy|Fit|Reload|Save]   No chain open → .cc-empty - ParamRenderer for params
Module functions (fills)             with "New chain" and    ─────────────────────────
  by page, then group, draggable     "From past runs"        Run (pinned at the bottom)
Plots (coming soon)                                          - Set selector
                                                             - SelectionTable image picker
                                                             - Run chain (.cc-btn-run)
```

The ↻ Reload button explicitly discards unsaved edits and reloads the chain from disk. Save (💾) writes the current canvas state to disk.

The **Run** section is pinned at the bottom of the right panel, under the node config. Select a set, check/uncheck individual images, then click "Run chain". Images default to all-selected when you switch sets. The run table auto-seeds from the first available set on project open.

The canvas uses `v-show` (not `v-if`) so VueFlow's state is preserved when switching to the Live tab and back.

### Layout — Live tab

A `SplitPage` with no list: the run toolbar (`#toolbar`) above the live canvas — the same frame and bar as Tasks and Blackboard.

The Live tab shows real-time status of chain nodes received via WebSocket. Each `chain:node:*`
event upserts a task in the task store (keyed `runId::nodeId::imageUid`). The Live canvas renders
these as a grid: one row per `nodeId`, one column per `imageUid`.

**Run selector**: a dropdown showing `"chainName / runId"` for each known run. Auto-switches to
the newest run when a new `chain:run:started` event arrives.

**Loading**: while the run list or a run is on its way and nothing is drawn, the canvas shows `PlotSpinner` (see *Plot loading state*). "No runs yet", "No nodes for this run yet" and the "could not be loaded" lines appear only once the request has ended. The Edit tab does the same for the chain list. After *Run chain* or a replay no run is selected until the new one's first event: the canvas and the selector say it is starting, or why it did not start.

**Queued vs running**: the backend emits `chain:node:queued` when a node is submitted to its pool
and `chain:node:running` only when a worker actually starts it. A node waiting for a (e.g. GPU)
slot shows as `:queued` with no elapsed time; it flips to `:running` at the real start. With a
`gpu = 1` pool and three images, the grid shows one running and two queued — not three running.

**Elapsed timer**: `ChainLiveNode.vue` ticks elapsed time via a local `setInterval` using
`startedAt` / `finishedAt` passed as epoch milliseconds. `startedAt` is stamped on the `running`
event (real slot acquisition), so each node's elapsed reflects its own duration. A `new Date()`
call inside a Vue `computed` is not reactive and would freeze — use `setInterval` + a
`ref(Date.now())` tick instead.

**Node labels**: `ChainLiveNode.vue` shows the human-friendly `label`, resolved in `ws.ts` from the
task-defs store (`useTaskDefsStore().labelFor(fn)`) before calling `taskStore.addFromChainEvent`,
falling back to `fn.split('.').pop()` only if defs haven't loaded yet.

**Cancel**: a `chain:node:failed` event with `status === 'cancelled'` maps to a `cancelled` entry
(not `failed`). `setStatus` makes user-initiated `cancelled` sticky, so a late backend event can't
flip a cancelled task back to running/done/green.

**Resume / resume-from-here**: the Live toolbar has a **Resume** button (`resumeRun`) that re-runs
the selected run — WS `chain:run` with `runId` (no `chain`/`imageUids` needed; the backend restores
them from the run). By default it re-runs only failed / unfinished / params-changed nodes (see
`docs/SCHEDULER.md` → *Resume*). Clicking a **task node** picks it as the **start node**
(`restartNodeId`, a chain-template node id); the button then sends `startNode` too, force-re-running
that node **and everything downstream** even if `:done` — so it's obvious *where* a resume begins.
The picked node (solid accent + "resume from" badge) and its descendants (`rerunNodeIds`, dashed
accent) are highlighted; a ✕ clears the pick. Resume is disabled while the run is busy (`resumeBusy`
— any node running/queued/waiting). A resumed run **merges** live status over the persisted snapshot
(`selectedRunTasks`), so skipped `:done` nodes stay on the graph while the re-run section updates
live, rather than the graph collapsing to only the re-run nodes.

**Re-run with these settings** (`replayRun`, the ↻ beside Resume): a NEW run of the selected run's
frozen template + recorded overrides, on its images — WS `chain:run` with `fromRun`. The current
template is not read, so editing the chain since does not change it (`docs/SCHEDULER.md` → *Replay*).

**Manual steps** (`docs/SCHEDULER.md` → *Manual steps*): a node parked for the user shows `waiting`
(amber, `pi-pause`) with a **Continue** button on the node, tooltip = the spec's `manual.prompt`, and
an **Open** button when the spec's `manual.open` names a page (label + icon from that page's nav item,
`navItemFor`): it selects the image in that page's per-module selection and navigates there. On an
image-scope step it continues that image; on a set-scope step, the whole set. The toolbar adds
**Continue N** while anything waits (`continueAll`). Both send `chain:continue` (`utils/chainManual.ts`);
a refused continue (the step's check failed) is logged as a warning naming the image and the reason, and
the node stays waiting. A waiting row in the Task Manager can be cancelled like any chain row. On the
Edit canvas a manual step carries a `pi-pause` mark, and its Scope select has no *incremental*.

The tab badge shows the count of steps waiting for you, else of currently-running nodes.

**Chain from history** (`pi-history` beside *Create*; `ChainFromHistoryModal.vue`, logic in
`utils/chainFromHistory.ts`): select a set (starts on the Run panel's) and exemplar images in it →
**Suggest** (`GET /api/chains/suggest`). The suggestion is shown as **Steps**, one row per task
(`groupSteps`): a step with one version is a toggle; a step whose versions are alternatives (two region
clusterings) is a select — newest preselected, or *Leave out*; a step whose versions are a real fork
(`multi`: each writes a label set, or runs per population — segmentations, tracking frags/cells) is a
checkbox per version, all kept by default (`defaultKeep`). Every change re-suggests with `keep`. Then a
value per param the exemplars disagree on, *Reuse trained models*, one line each for gate steps and
reused models, and the runs not repeated folded per reason under a collapsed **Left out (N)**
(`groupLeftOut`). **Open in whiteboard** creates the chain and saves it if it validates; the name
defaults to one no chain has (`uniqueChainName`), and a name that exists blocks Open with a note — it
never overwrites a chain.

**Export CSV** (beside *Suggest*, same selected images, no suggestion needed) downloads the Methods
parameter table (`GET /api/chains/history-params` → `history_params_table`, `historyParamsCsv`): one
row per step grouped as the suggestion groups them, only params that differ from the task spec's
default, the images' spread where they disagree (`value (n images)`), never resolved. Unlike the chain,
nothing is left out — an import, a crop or a training step is a row with a note, and a run logged
before params were recorded says so. Select every image in the set for a paper.

**Pre-flight on Run**: Run first posts `/api/chains/preflight` (`utils/chainPreflight.ts` groups the
answer per image, failures first). Nothing found → the run starts as before; anything found → a
*Before this run* dialog lists it (`InlineNote` per problem) with **Cancel** / **Run anyway**. A failed
pre-flight request never blocks a run.

### Node types

| VueFlow type | Julia scope | Visual cue |
|---|---|---|
| `"task"` | `"image"` or `"incremental"` | Purple accent border, solid (image) or dashed (incremental) |
| `"picnic"` | `"set"` | Amber/orange border, ◆ badge, barrier policy shown |
| `"start"` | (not a task) | UML initial node — a filled dot; drag + link to the first task(s). Moveable, source-only |
| `"live"` | (live view only) | Status-colored header bar; grey=queued, blue=running, amber=waiting (+ Continue), green=done, red=failed, grey=cancelled |

Custom node components: `ChainTaskNode.vue`, `ChainStartNode.vue`, `ChainPicnicNode.vue`, `ChainLiveNode.vue`.

**Start dot (UML initial node).** A moveable dot (reserved id `__start__`, one per chain) marking where a
run begins — added by the toolbar button and **by default on a new chain** (which then centers/zooms on
it so it's obviously visible). You link it to the task(s) a run should start from; **only tasks reachable
from it run**, the rest stay in the editor as drafts (backend `_prune_to_start`, `docs/SCHEDULER.md`). So
drop it mid-chain to run just the later tasks, or link it to one branch and leave another as a draft. It's
not a task: excluded from `nodes` on save and recorded as `startTargets` (the linked node ids); its
position persists under `positions['__start__']`. No start dot / unlinked ⇒ `startTargets` empty ⇒ run the
whole chain (backward-compatible). The config panel shows only a hint for it (no scope/params).

### Chain JSON format

The whiteboard sends the standard `{name, nodes[], edges[]}` template format plus optional `positions:
{nodeId: {x, y}}` and `startTargets: string[]` (the UML start-dot links) fields. The backend preserves all
fields verbatim (the scheduler ignores unknown fields when loading). Positions are purely a whiteboard
concern; `startTargets` drives which subgraph a run executes (`_prune_to_start`).

### Per-node param form

`ParamRenderer.vue` is the shared param-rendering component (the "DynamicWidget" referenced in design docs). The whiteboard config panel uses it directly — the same component used in `TaskRunner`. Don't build a second param-form implementation for the whiteboard.

### API endpoints

| Method | Path | Purpose |
|---|---|---|
| `GET` | `/api/chains?projectUid=X` | List template names |
| `GET` | `/api/chains/get?projectUid=X&name=Y` | Fetch template JSON |
| `POST` | `/api/chains/save` `{projectUid, template}` | Write template JSON |

### Chain → task store bridge

Chain events flow: `_update_node_state!` (Julia) → `subscribe_chain_events!` subscriber in `server.jl` → `broadcast_ws` → `ws.ts` `chain:node:*` handler → `taskStore.addFromChainEvent(...)`.

The synthetic task ID is `runId::nodeId::imageUid` — stable across updates so the same entry is updated in place. Chain tasks appear in `TaskList` with a purple `pi-sitemap` badge. The rerun button is suppressed for chain tasks (they're driven by `run_chain`, not the task queue).

`addFromChainEvent` stores `label` from `opts.label` (which may be empty — the backend events
don't include a `label` field yet). Fallback is `fn.split('.').pop()`.

**Cancel from TaskList**: when `t.chainRunId` is set, the cancel button sends `chain:cancel {runId}`
over WS and calls `cancelChainRun(runId)` in the task store (which marks all tasks with that
`chainRunId` as `:cancelled`). Without `chainRunId`, the standard `task:cancel {taskId}` path
is used. Tooltip text adjusts: "Stop chain run" vs "Cancel task".

**Cancel status stickiness**: `stores/tasks.ts` `setStatus` guards against overwriting a
user-initiated `'cancelled'` status with any other status. Processes that don't die immediately
and finish naturally won't flip the task back to green.

### Adding a new node to the canvas

Drag from the left palette. On drop, the node is added at the drop position with default param values from the task definition. The node type defaults to `"task"` (image scope); change scope in the config panel to convert to a picnic node.

### REPL ↔ whiteboard round-trip

A chain built in the REPL with `make_chain` / `save_chain_template!` opens on the whiteboard unchanged (nodes positioned in order, left to right). A chain saved from the whiteboard runs correctly with `run_chain(proj, uids; chain="name")` — the extra `positions` field is ignored by the scheduler.

---

## Analysis-plot canvas (summary plots, Observable Plot)

The summary-plot surface — distributions/frequencies of cell & track measures — built on the shared
canvas shell (see *Shared canvas shell*). **Charting library: Observable Plot
(`@observablehq/plot`)** — chosen over Vega-Lite (jitter/resize/look walls) and Plotly (removed); see
`docs/PLOTS.md` §0 for the rationale. All plot data is **server-aggregated** (`POST /api/plot_data`
→ histogram bins / frequency counts / box stats / downsampled raw points), so Vue never receives raw
cells and payloads stay tiny — see `docs/API.md` and `docs/ARCHITECTURE.md` (layer boundary:
aggregation is a PACKAGE function, the route is thin, rendering is frontend-only).

- **`components/plots/PlotChart.vue`** — renders with Observable Plot (lazy-imported). Props: `data`
  (the `/api/plot_data` response) + `opts` (`BuildOpts`); it calls `plots/plot.ts`'s
  `buildPlotOptions(Plot, data, opts)` to get a `Plot.plot()` options object, injects the panel's
  width/height, and appends the node. Resize is trivial (no Vega signal graph): a `ResizeObserver` on
  the host just re-renders with the new size. Exposes `toImageURL('png'|'svg')` — SVG serialises the
  node (native), PNG rasterises it at the DPR-aware `EXPORT_SCALE`. The summaries counterpart of the 2D-canvas dot plots.

  Dots with an identity select: click one (again to clear), Shift/Ctrl/⌘-click adds or removes, drag
  lassoes, Shift-drag a rectangle; around no dots clears, under 4 px does nothing. The chart only emits;
  `SummaryPanel.selectDots` writes the linked selection and the viewer's outline, and *Clear selection · N*
  / Esc / leaving the page are `LinkedSelectionClear.vue`, in the toolbar of `SummaryCanvas` and
  `TabbedCanvas`. Leaving spares a mark from Claude.

> **The Analysis board itself is documented in `docs/ANALYSIS.md`** — tabs, the three stores
> (`analysisTabs` / `analysisLayout` / `canvasPanels`), plate layout, persistence keys, and export. A
> stale summary lived here and had already drifted (it credited `canvasPanels` with the layout and
> called persistence a manual Save; `analysisLayout` owns the layout and autosaves). One owner: that doc.

These canvas components are **generic** (`components/canvas/`, NOT under a module) so every module
page — and the Analysis board — reuses them unchanged:
- **`components/canvas/SummaryPanel.vue`** — one summary plot, wrapping `CanvasPanel`. Layout: the
  **controls row** (`#actions`) holds a **measure dropdown** (from the spec's `measureOptions`) and a
  **chart-type dropdown** (from `chartTypes`, shown when >1); the secondary options — **Split by**
  (groupBy, discovered from obs columns) and the per-chart param (histogram → bins; bar → error metric;
  frequency → proportion) — live in a **⚙ options popover** so the bar never clips at min width. The
  **footer** (`#footer`) holds the utility actions: a **duplicate** button (clones the panel's full
  state so you can change one thing) and the **export** dropdown. Fetches `/api/plot_data`, then passes
  `result` + a `BuildOpts` to `PlotChart`. Chart
  types (by measure type): numeric → `histogram`, `boxplot` (+ beeswarm raw-point overlay that sits on
  the box by construction), `violin` (client-side KDE), `bar` (mean ± selectable SD/SEM/95% CI),
  `strip`/beeswarm; categorical → `frequency`, `stacked`, `stacked100`. An **export** dropdown saves
  the shown plot as **CSV** (the aggregated data, via `plotDataToCsv`), **PNG** or **SVG** (`PlotChart`
  exposes `toImageURL`). Visual properties come from the host via the `vis` prop (`VisProps`). See
  `docs/PLOTS.md`.
- **`components/canvas/SeriesPicker.vue`** — the summary canvas's **read-only** population picker
  (distinct from the gating `PopulationManager`, which is single-tree + mutating). Lists the
  populations available across the selected images, **grouped by segmentation** (`value_name`), from
  `GET /api/plots/populations`. Eye-selecting a population makes it a plot series; because the list
  spans segmentations, populations from **different segmentations** can be overlaid on one plot.
  Selection is keyed by `tkey(valueName, pop)` (`plots/series.ts`). A footer **global/local scope**
  toggle and an **Options** box (log scale, legend, point size/opacity — `VisProps`) both obey that
  scope: global = one value shared by every plot, local = the active plot only (mirrors the gating
  manager's plot-options model). Switching global → local copies the global values into every plot
  first, so nothing redraws differently and a local edit starts from what was on screen — every host
  routes its scope control through `scopeSetter` (`utils/scopeSwitch.ts`).
- **`components/canvas/CanvasSidePanel.vue`** — the **shared chrome** for a canvas SIDE PANEL, the box
  beside the plots that manages what they show: the draggable/collapsible container + top-right
  placement (`useFloatingPanel`), the header (`icon` · `title` · `count` · collapse), and two **opt-in**
  plot-only parts — the global/local **scope footer** (pass `scope`) and the `PlotOptions` block (pass
  `vis`). `SeriesPicker`, `PopulationManager` and `FlowModelVault` wrap it; the differing LIST is the
  default slot, host-specific controls (the gating manager's gate/viewer options) go in `#options`, and
  `width` sets the starting width for a table-shaped list — applied **once on mount, never as a bound
  `:style`**: CSS `resize` works by writing `style.width` on the element, so a reactive width binding
  re-applies the prop on the next render and the box snaps back mid-drag. **Resizable by the corner** (CSS `resize`,
  the same idiom as `CanvasPanel` — never a hand-rolled grip): the box clips, the LIST is the one
  flexible row and scrolls, so dragging taller shows more rows rather than more empty box; capped at
  `90vh` so a long list can't run off the canvas, and docked mode keeps the list's own `60vh` cap
  because it has no box height to fill. Size and position are **not** persisted yet (unlike
  `CanvasPanel`, which does it via `persistKey` + the `canvasPanels` geom store).
  Slotted rows keep their own component's scoped CSS; the shell owns only the chrome. **Was `PopulationPanelShell`** until the model vault showed the chrome was
  never population-specific — a manager of non-plot-series things simply omits the `vis` block (`scope`
  is passed by all three: a model is picked per plot exactly as a highlight set is).
  **Use this, not `FloatingPanel`, for anything scoped to a canvas**: `FloatingPanel` is the app's
  viewport window layer (Viewer, Lab log), so a canvas manager put there fights them for the corner.
  **CSS prefix = owning component**, because scoped styles mean a slotted row carries the CONSUMER's
  scope id and nothing in the shell can reach it: `csp-` (shell, root `.canvas-side-panel`), `pm-`
  (`PopulationManager`), `pick-` (`SeriesPicker`), `vault-` (`FlowModelVault`). All four were `pm-`
  when the shell *was* the population manager, which made four components read as one.
- **`components/canvas/canvasManager.ts`** — the **role contract** a host may rely on from any manager:
  `CanvasManagerChrome` (`scope`, `docked`) + `update:scope`, and `RailKind` — which manager a PLOT
  needs (`'pops' | 'clusterPops' | 'flowModels' | 'none'`), declared on the plot's registry entry and
  resolved by the host. The **selection is deliberately not in the contract**: the three managers
  disagree on arity and emit shape (`SeriesPicker` holds `string[]` + a 3-arg `toggle`;
  `PopulationManager` a `string` parent plus a separate `highlighted[]`; `FlowModelVault` a `string` +
  `update:selected`), so hoisting one `selected` would misdescribe two of them. See
  `docs/todo/CANVAS_MANAGER_RAIL_PLAN.md`.
- **`components/canvas/PlotOptions.vue`** — the **shared** `VisProps` styling controls (collapsible
  Layout / Points / Colours / Labels sub-sections; props `vis`, emits `update:vis`). Embedded by BOTH
  `SeriesPicker` (summary canvas) and `PopulationManager` (gating / cluster canvas), so the styling
  knobs live in ONE place. `PopulationManager` renders it only when the host passes a `vis` bag (the
  cluster canvas does; the gate canvas doesn't) — the "add plot styling to the pop manager" keyword.
  The universal Analysis board (`/analysis`) gets the same controls for free. **Only the rows the
  active plot reacts to are shown** — `plots/plotControls.ts` `visControlsFor({chartType, trend})`
  declares them per chart kind, `SummaryPanel` reports them on its readout (`PlotReadout.controls`),
  and a section with no rows left disappears. `plotControls.test.ts` flips every setting on every
  chart kind and fails when the table and the renderer disagree — a new chart type, or a builder that
  starts reading a setting, is answered there. **Interactive views and cluster panels** (UMAP, HMM,
  track plots, gating strategy …) aren't built by `buildPlotOptions`, so each declares `visControls`
  on its registry entry (`interactiveViews.ts` / `clusterPanels.ts`; absent = none) and the host
  turns it into the rail's readout (`declaredReadout(registeredControls(kind))`).
  `plots/visControlsDeclared.test.ts` scans each view's source and fails when it reads a key it
  doesn't declare, or declares one it never reads. A plot offering no row gets no settings toggle at
  all (`hasAnyOption`). A hidden setting keeps its value — under Global scope it still drives the
  plots that use it — so a builder must ignore it rather than announce it as overridden.
- **`plots/export.ts`** — the ONE plot-export module: PNG/SVG rasterise, CSV, and the true-vector SVG
  builders. Two capture paths, because they solve different problems: `elementToImageURL` wraps a
  style-inlined clone in an SVG `<foreignObject>` (catches an HTML overlay legend alongside the `<svg>`),
  while `plotHostToImageURL` composites every `<canvas>` then the overlay on top — canvas pixels can't
  go through `foreignObject`. Two DPR-aware scales: `EXPORT_SCALE` (vector) and the higher `RASTER_SCALE`,
  where every stacked canvas **re-renders its content at export scale** rather than being upscaled, so a
  dot plot exports crisp and cannot clip. Full API + the two subtleties
  that bit us (clearing ancestor backgrounds in the overlay pass; capturing the axis-margin wrapper, not
  the inner plot box) are indexed in `docs/inventory/FRONTEND.md` → *Plot export*; board figure export is `docs/ANALYSIS.md`.
- **`plots/overlays.ts`** — the **shared** themed legend / title overlays (`legendOverlay`,
  `titleOverlay`). Canvas plots render a BARE `<svg>` and float the legend/title as absolute overlays
  with the theme ink — Observable Plot's inline `legend: true` wraps the chart in a `<figure>` whose
  swatch legend sits on a white ground (light-grey text → invisible on the dark theme) and eats layout
  height (clips the axis). Used by `PlotChart` AND the cluster HMM panels; the host must be
  `position: relative` and ship the `.plot-legend-overlay` / `.plot-title-overlay` scoped CSS.
- **`components/canvas/SummaryCanvas.vue`** — the workspace (`useCanvasPanels` + `CanvasPanel` +
  `SeriesPicker`). The **"+ Plot" picker** lists plot types from the registry
  (`GET /api/plots/definitions?module=…`). **Series come from the picker's eye-selection** — each is
  a `{valueName, pop}` target, sent to `/api/plot_data` as `series:[…]`. A **"compare" selector**
  (shown when a set is active **and >1 image is selected**) switches the **data source**: *this
  image* / *per image* (one series per selected image) / *pooled* — orthogonal to the chart type, so
  any chart works with any scope. Per-image series are coloured by image (stable palette); else by
  population colour. Has its own populations fetch + selection state (not the gating store), but
  **subscribes to `gating:pop-tree`** so gate edits (gate page, napari, other clients) live-refresh the
  population list and re-pull the panels' data. Series are keyed by every varying dimension (image ·
  segmentation · pop) so populations sharing a path across segmentations get **separate** boxes/bars
  (no overlap).
- **`modules/BehaviourModule.vue`** — route `/behaviour`, sidebar "Behaviour". Minimal page (full
  HMM/behaviour pipeline later): `ModuleLayout module="behaviourAnalysis"` (**multi-select** —
  unlike gating's single-select — so several images can be compared) + `SummaryCanvas` below the
  table. Doubles as the clean test ground for the canvas. **Comparison plots live here, not in the
  Tracking module** (Tracking hosts the interactive track-gating canvas only).

**Data source ⊥ chart type.** The plot spec defines the **data source** (popType, granularity,
`measureOptions`) and the **chart types valid for it** (`chartTypes`); the user picks the chart type
in the panel and the data scope (single/cross-image) in the canvas. The two compose freely.

**Plot specs** live in `app/src/plotDefinitions/*.json` (one data source per file) and are served like
task defs, so adding a plot type is a JSON drop with no UI code. Schema + the current set:
`docs/PLOTS.md`.

## Gating page (2D-canvas scatter + gate overlay)

`frontend/src/modules/GatingModule.vue` — route `/gate`. Pick ONE image in the table; the
gating workspace renders **below the table** (`#plots` slot, wide left column),
mirroring the old `flowPlotManager` layout. `gate/GatingPlots.vue` is the container:
page-level **segmentation (value_name) select** + a **"+ Plot" button** + **Tile/Cascade** window-
arrange icons (ImageJ-style: grid vs staggered), and a full-height **`.gp-canvas`** workspace
(`min-height: 80vh`) holding **free-floating, draggable, resizable** `gate/GatePlotPanel.vue` boxes
plus the floating `components/canvas/PopulationManager.vue`. Arrange works by pushing an `arrange`
command (`{x,y,w,h,seq}`) to each panel — position is otherwise drag-controlled and size
resize-controlled, so the command sets both imperatively (the `seq` bump forces re-apply). Plots
are an array keyed by stable id (no fixed count); per-plot state (displayed parent, local
highlight) lives in `GatingPlots` keyed by id. State otherwise lives in the canvas's gating store,
`stores/gating.ts` (tree, columns, stats, CRUD, the `gating:pop-tree` WS push and the reconnect resync;
`valueName` self-heals to a real segmentation). API: `docs/API.md` gating routes.

**Duplicate and "All gates".** Every gate plot (scatter, pairs, track view) has a footer **Duplicate**
(`useCanvasPanels.duplicate` + a deep copy of the panel state). **All gates** lays out one drawable gate
plot per gate group — a parent × gate channel pair, siblings drawn together sharing one plot — depth-first
then tiled (`utils/gateHierarchy.ts` `gateGroups`, the same grouping the board's Gating strategy montage
uses). It is its own canvas (`<ckey>:tree`), so turning it off brings back the user's plots; the page's
settings bag (scope, ticks, line width, …) stays on `<ckey>` for both. The plots follow the tree live
(a new gate group adds a plot, a deleted one removes it; a removed plot's settings are stashed for its
return); plots the user adds there are never removed. **Two or more global ticks** (viewer selections
excluded) narrow it to the gating paths of the ticked pops (`groupsToward`); one tick is just colour,
per-plot scope never narrows, and a manual-apply page narrows on Apply. **Show all** keeps the ticks
and shows every gate until the tick set changes (`shared.allGatesShowAll`, `tickSignature`).

**One gating store per canvas, owned by it.** The three canvases that work on a population tree —
`GatingPlots` (Gate + Track pages), `ClusterPlots` (the three cluster pages) and `LayoutCanvas` (the
Analysis board's cluster slots) — each call `provideGatingStore(popType)` and use the returned store
directly. That includes their own composables: `useClusterContext` takes it as `g`, because `inject`
cannot see a `provide` made by the same component. Everything below them calls `useGatingStore()`.
The store is a page-owned `reactive()`, not a Pinia store, so it pauses and is disposed with its
page (*Kept-alive pages*). Every store subscribes to the `gating:pop-tree` push for its own document,
so two canvases on the same document (a cluster page and the board) stay in step through the
server — milliseconds, and never both on screen. It used to be one app-wide store that each page
rebound to its own document. That made returning to a page a full reload, and every page carried
guards against the store "flipping under us". **Never re-share it; never add a pop-type guard.** A
new canvas on a population tree is a fourth owner. Enforced by
`utils/gatingStoreOwnership.test.ts`. The z-slice picker scope is a preference, not a document, and
lives in the settings store (`pickZMode` / `pickZWindow`).

**Dot size lives with the other plot options, not on the plot.** The manager's Options box gained a
**Dot size** slider beside *Line width* — the plot twin of its *Viewer dots* slider, scoped global/local
like every option there. The board's gating tiles reuse the panel's existing *Point size* instead of
growing a second control. See `docs/PLOTS.md` → *Dot RADIUS is a user knob*.

**Each plot's controls are four rows: X, Y, `colour`, `pop`.** `colour` is the FlowJo-style
colour-by-parameter — a third measure painted onto the dots (default `density`, the local-density
pseudocolour), with its own scale select and the shared amber auto-override marker, and a colour bar on
the plot. It paints in the two per-event modes (`points` and `binned`), so its scale select disables in
contour/outlier modes; picking a measure also adds a fourth **binned** chip to the render-mode toggle
(mean of the measure per cell — for when overlapping dots read as speckle). Every
row is persisted in the panel's `ui` bag like the axes. The **channel-pairs matrix** has the same
`colour` row (one measure for the whole matrix, one colour bar above the grid), and the board's read-only
**gating-strategy** view has it in its ⚙ options — so a colour-by figure can be built where figures are
built, not only on the Gate page. Model + decisions: `docs/POPULATION.md` → *Colour by a third measure*.

**Track-property gating reuses the SAME canvas (`popType` prop) — no clone.** `GatingPlots` takes a
`popType` prop (`'flow'` default | `'track'`); `TrackingModule.vue` (route `/track`) renders it in
its `#plots` slot as `<GatingPlots :image-uid pop-type="track" />` (active when exactly one
image is selected, alongside the task runner in `#right`). `popType` only changes (a) the data source
the store/API read — flow cells vs the per-track table, handled server-side (`docs/API.md` →
`popType=track`) — and (b) the napari overlay: flow shows the cell-selection brush (linked brushing)
+ Points layers, track shows a **"Tracks"** button (`g.showTracks()` → napari Tracks layers via
`POST /api/napari/show-tracks`). `GatePlotPanel` and `PopulationManager` are shared unchanged; two
small popType-driven touches: panels default the axis transform to **linear** for track (motility is
continuous, not logicle-scaled), and the manager hides its **"Viewer dots"** point-size option for
track (tracks are ribbons, not points — `popType` prop). The store gained `cellMeasures` /
`trackAggregates` (track `/channels` fields, for building `{measure}.{agg}` axes) and
`showTracks` / `refreshViewer` (the latter routes the per-pop visibility re-push to Tracks vs Points
by `popType`).

## Interactive vs summary plots

Two plot families share the canvas shell; the distinction matters for where a new plot type plugs in:

- **Summary** — server-aggregated (`POST /api/plot_data`), drawn by the ONE generic `PlotChart`
  (Observable Plot). Histogram, bar, boxplot, **heatmap/matrix**, frequency. Add one = drop a
  plot-def JSON (`app/src/plotDefinitions/`); no UI code. Hosted by `SummaryPanel`.
- **Interactive** — client-side 2D-canvas point clouds with per-point interaction, each with its own
  data endpoint + rendering. Gating scatter, **UMAP**. These can't be a single generic renderer, so
  they live in a **registry** of self-contained view components:
  **`components/canvas/interactiveViews.ts`** → `INTERACTIVE_VIEWS = { clusterMap: { label, component } }`.
  A view (e.g. **`components/plots/ClusterMapView.vue`**) fetches + renders + owns its controls; the generic
  **`components/canvas/InteractivePanel.vue`** wraps any view in `CanvasPanel` and spreads the plot
  `context` (project/images/popType/suffix) + the panel's persisted `state` onto it. **Adding an
  interactive plot = one `XView.vue` + one registry line** — no panel/canvas changes. (Shared infra,
  so the future universal canvas reuses it.)

## Cluster pages (UMAP + heatmap on the shared canvas)

`ClusterCellsModule` (`/clust-cells`, popType `clust`) and `ClusterTracksModule` (`/clust-tracks`,
`trackclust`) — one page per granularity, mirroring the gate/track split. Each is `ModuleLayout`
(multi-select; clustering is set-scope) + `TaskRunner` + a `#plots`-slot `modules/cluster/ClusterPlots.vue`
canvas, the cluster analogue of `GatingPlots` (`useCanvasPanels` keyed `clust:${popType}` + "+ Plot" +
Tile/Cascade). The picker lists every `INTERACTIVE_VIEWS` entry plus the summary **Heatmap**, routed by
family — interactive → `InteractivePanel`, summary → `ClusterHeatmapPanel`.

UI conventions specific to these pages:

- **`suffix` is page-level** — a dropdown of the discovered `clusters.{suffix}` runs, one at a time like
  a segmentation, persisted in the canvas `shared` bag.
- **Heatmap features are exactly what the run clustered on**, read from the `{props}.clustfeatures.json`
  sidecar via `GET /api/gating/channels`; channel rows aggregate by RAW name and relabel via `nameMap`.
- **The population manager is the shared, pop_type-agnostic one.** A cluster pop has no gate — it is a
  filter on `clusters.{suffix}` — so in cluster mode the manager shows "Add population" plus ONE shared
  **cluster strip**: each chip coloured by the pop holding it, a click puts it into the *selected* row (click the row again, or the header ✕, to deselect)
  (moving it out of any other pop — a cluster lives in at most one), the hovered row — else the selected one — lights its chips.
  Rows are one line with a cluster count; strip clicks undo/redo (`docs/POPULATION.md` → *Undo / redo*). Writes mirror across the run's images (`mirrorUids`); a banner names selected
  images outside the run, with a "Select clustered images" button driving `selectUids`.
- **Highlight → overlays.** The manager's per-pop eye feeds `shownPops`: UMAP recolours from cached codes
  (no refetch), the heatmap switches its columns from clusters to populations. Scope (global/local) works
  as on the gating canvas.
- **HMM behaviour plots (track clustering only)** — `ClusterHmmStatesPanel` (100%-stacked state
  frequencies) and `ClusterHmmTransitionsPanel` (from→to dot grid). Categorical behaviour, so they are
  filtered out of the heatmap's numeric features.

The clustering model behind all of this — run membership (`partOf`), co-clustered value_names, the
per-run sidecar, set-pooled aggregation — is `docs/POPULATION.md` and `docs/todo/CLUSTERING_PLAN.md`.


---

## Shared canvas shell

Reused by the gating, track-gating, summary and universal canvases — the floating-panel mechanics are
factored out of the gating page so every module canvas reuses them unchanged:
- **`composables/useFloatingPanel.ts`** — drag-to-move + clamp-to-`offsetParent` + Tile/Cascade
  `arrange` handling for any floating panel (one implementation; was duplicated in the plot panel
  and the manager).
- **`components/canvas/CanvasPanel.vue`** — the generic panel chrome, stacked in rows: a **title row**
  (the whole row is the drag handle, like `PopulationManager`; holds title + collapse + remove —
  buttons `@mousedown.stop` so they don't drag), an optional **controls row** (`#actions` slot, which
  `flex-wrap`s so it never clips at min width), the **body** (default slot), and an optional **footer
  row** (`#footer` slot, for utility actions). `resize:both`, active border. `GatePlotPanel` and
  `SummaryPanel` wrap their content in it.
  **Window buttons** (free-floating panels only, not docked): **Maximise** (or double-click the title
  row) teleports the panel into the canvas's outer box (`CANVAS_HOST_KEY`), filling its width and the
  page scroller's visible height at 1:1, `position: sticky` so it stays in view; toggling restores the
  untouched inline size and position. Transient. **Minimise** sets `minimised` on the panel item
  (persisted; Tile/Cascade skip it) and hides the panel in place — `visibility: hidden`, size kept, so
  the plot and its exporter keep working. **The tray** (`components/canvas/CanvasTray.vue`, placed
  after `CanvasZoomControl` in each host's toolbar, so minimising never pushes the canvas down) lists
  them on ONE row: yours, then Claude's after a ✦ (`createdBy`, or a title Claude started with ✦), each
  most recently minimised first; when both groups have plots each keeps a chip on the row. Fixed-width
  chips, titles cut in the middle (the end is what tells plots apart). What doesn't fit goes behind
  "+N": a list that keeps its rows while open, and whose search covers every minimised plot. A chip
  click restores — to its own spot, or the nearest clear one if a plot was put there since (an
  overlap that was already there, a cascade, doesn't count). × closes through the panel's own remove;
  a close from the tray can be undone for 10 s (`useFlash`). Rules: `utils/canvasTray.ts`.
  No collapse: minimise to the tray does that job.
- **`composables/useCanvasPanels.ts`** — the workspace logic: the panels array (`{id, arrange,
  state}` with host-owned per-panel `state`), `add`/`remove`/`arrangeGrid`/`arrangeCascade`, the
  active panel, and a per-canvas **`shared`** bag for canvas-level options. **Takes a `key`** (e.g.
  `summary:behaviourAnalysis`, `gate:flow`); everything lives in the **`canvasPanels` store** under
  that key, so open plots **persist across navigation** (re-binds the same panels instead of starting
  empty). Cleared on project open/close. ⚠️ **Seed default panels only when the canvas is empty**
  (`if (panels.value.length === 0) add()`) — an unconditional `add()` in `onMounted` stacks duplicates
  every remount (the Gate↔Tracking 2→4→6 bug).

---

## Stores are HMR-aware — one line per store, and it is not optional

Every Pinia store ends with

```ts
if (import.meta.hot) import.meta.hot.accept(acceptHMRUpdate(useThingStore, import.meta.hot))
```

A setup-store instance is **not** replaced when its module hot-reloads — it keeps the shape it had at
page load. So adding a field to a store and saving leaves the *component* reloaded into the version that
reads the new field, while the live store still lacks it, and the page dies on code that is correct in
the source:

```
UI error (render function): can't access property "length", $setup.customModules.clashes is undefined
```

`clashes` is `ref([])` and cannot be undefined from a cold load, which is exactly what makes this
expensive: nothing is wrong, a reload fixes it, so it reads as a ghost. `acceptHMRUpdate` must be called
in the store's OWN module (it needs that module's `import.meta.hot`), so it is per-file boilerplate and
will be forgotten — `stores/hmr.test.ts` fails when a store lacks the line, or names a different store
in it (registering A's updater in B corrupts A and leaves B stale).

Dev-only, like the proxy note below: nothing in a production build reaches either.

## The dev proxy is quiet when the backend is down

`vite.config.ts` wraps Vite's own logger (`createLogger()`) and turns `ECONNREFUSED`/`ECONNRESET` proxy
stacks into one line; the predicate is `utils/devProxyNoise.ts`, unit-tested. `pixi run dev` supervises
the backend and Settings → System Restart stops and starts it, so every session has windows where :8080
is not listening — and `TaskRunner.vue` polls `/api/runner/status` on a timer from every module page,
so the default handler printed a Node stack per poll into the same terminal the log rail writes to.
Noise on a normal action teaches you to ignore the log, and then a real proxy error goes unread.
Anything that is not those two codes still prints in full, and Vite still answers the request (502 for
`/api`, socket end for `/ws`), so a client `catch` runs when it should.

**Why the logger and not a proxy `error` listener.** The first version attached one via
`server.proxy.configure` and could not work: `proxyMiddleware` calls `opts.configure(proxy)` and only
*then* attaches its own logging listener, so ours ran first and Vite's still printed. Node calls every
listener; no ordering suppresses a sibling. It also only ever covered `http proxy error` — `/ws` has
two more spellings (`ws proxy error:`, `ws proxy socket error:`), and the socket one does not even
contain the substring `proxy error`.

## Persisting view state — the three scopes (important; read before adding any plot option)

Every user-settable option MUST live in a persisted bag, or it silently resets on remount (a plain
`ref()` in a canvas/panel component does NOT survive navigation). There are three scopes, all backed
by the `canvasPanels` store and keyed per canvas.

**The canvas key embeds the object it belongs to (module pages)** — `summary:{module}:{setUid}`,
`gate:{popType}:{imageUid}:{valueName}` (per segmentation too), `clust:{popType}:{setUid}`,
`flow:model:{imageUid}`. **A new prefix must be added to `MODULE_PREFIXES` in
`stores/canvasPanels.ts`** or the canvas works but never persists.

> **Which object — set or image?** Ask what the canvas is *about*, not which one is selected.
> **Gating is per image**: a gate belongs to one (image, value_name), so `gate:` is image-keyed.
> **Summary plots are per SET**: the plots are cross-image by design — per-image / pooled /
> by-attribute is precisely what the `compare` control chooses — so the layout must not be image-keyed
> as well. `summary:` was image-keyed until 2026-08-15, which tied the SAVED LAYOUT to whichever image
> happened to be **first in the selection**: re-ticking silently swapped your whole canvas, and ticking
> five images showed the first one's. Both halves of that were invisible. Canvases saved under the old
> per-image keys are not ported — there is no honest merge from N per-image layouts into one.
> Pinned by the *summary canvas is set-scoped, gating canvas is image-scoped* testset.
>
> The matching data-side default: `compareMode` seeds to **`per_image`**, not `image` (which means
> "the first selected image only"). `canCompare` already gates it on more than one image being
> selected, so a single-image page is unchanged.
`useCanvasPanels` takes a **reactive** key
(Ref/getter) and rebinds to that object's own entry when the selection changes — so each image keeps
its own plots/selections instead of the old single shared-per-module entry being pruned. Add
`imageUid` (or set/value_name) to a NEW canvas's key the same way. The `/analysis` board keeps its own
`analysis:{projectUid}:tab:{id}` key (persisted separately — see below).

**Persistence is per-image AND survives reload** (debounced autosave). The store groups the
module-page entries (`summary:`/`gate:`/`clust:` keys) BY OBJECT and writes each with its object at
**`{proj}/1/{objUid}/moduleCanvases.json`** (like `ccid.json`/`labelProps` — locality, and it's
removed when the object is deleted), ~400 ms after any change (off the interaction path — no
perceptible lag). The object is the image (summary/gate) or set (clust) the canvas is scoped to,
parsed from the canvas key's 3rd segment. `api_projects_load` reassembles the per-object files into
one keyed map; `projectMeta.openProject` restores it after `loadFromApi`'s clear. The board still
persists separately to `settings/analysisBoards.json` (manual Save). Nothing to wire per page.

The three scopes:

1. **Per-panel** (chart type, measure, bins, error metric, …) → the panel's own `state` object
   (`CanvasItem.state`). `SummaryPanel` receives it as the `ui` prop and reads/writes it via computed
   get/set; each field falls back to the spec default until the user changes it.
2. **Per-canvas / global-scope** (the global selection, vis props, compare mode, scope toggle;
   gating's highlight set, line width, …) → the per-canvas **`shared`** bag.
3. **Geometry** (drag position + size) → the `geom` record, keyed `${canvasKey}:${panelId}`
   (`CanvasPanel` writes it on drag/resize; restored on mount).

**The mechanism: `composables/useViewState.ts` (Shiny-`reactiveValues`-style).** Pass it the `shared`
bag `Ref` + a `defaults` literal; it seeds missing keys and returns one ref per option, so **every
option declared in `defaults` persists automatically — there is nothing to wire per-field**. The
convention is therefore forget-proof: *put every option in the `defaults` object*; that single step is
all that's needed. Do **not** introduce a bare `ref()` for a user option in a canvas component. The
returned refs track the bag's **identity**, so when the per-image key rebinds `shared` to another
image's entry, global-scope state follows the image too (no remount / per-page code needed).

```ts
const { compareMode, scope, sel: gSel, vis: gVis } = useViewState(shared, {
  compareMode: 'image' as 'image' | 'per_image' | 'summarised',
  scope: 'global' as 'global' | 'local',
  sel: [] as string[],
  vis: defaultVis() as VisProps,
})   // each is a Ref backed by the persisted bag; setting .value persists across navigation
```
Used by `SummaryCanvas` and `GatingPlots`. In-memory/session-scoped (survives in-app navigation, not
a hard browser reload — same as the panels); cleared on project open/close.
- **`components/canvas/PopulationManager.vue`** — the shared, pop_type-agnostic manager (renders
  whatever `g.popType` the store holds — flow/live/clust; not flow-only). Plot-options (gate labels,
  line width, axis) are passed in by the host canvas since they belong to the plot panels.

Each **`GatePlotPanel`** is `position:absolute`, **dragged by its title** (clamped on-screen like
the manager) and **resized from its corner** (`resize:both`; the plot area is `flex:1` and the
canvas layers re-render via `ResizeObserver`). Self-contained (own X/Y column + transform in a
menu on each **axis name**, the parent population as a **breadcrumb** above the plot, the overlays as its
**legend** — `docs/POPULATION.md` → *The gating plot's controls*; **render mode**, gate mode) with a **"−"** in the
header to remove it. New gates are added under that panel's selected parent population. Click a
panel to make it **active** (orange border); the active panel follows the population you select in
the manager (sets it as the displayed parent).

Plot stack — two superimposed 2D canvases, both mapping data→pixel through the same `viewExtents`
so they stay aligned (`xMin`→left, `xMax`→right, `yMax`→top). There is no third (WebGL) layer any more:
- **`components/plots/PlotLayers.vue`** — the base. In `points` mode it draws every cell coloured by
  its local density; in `contour`/`outliers` mode it draws d3-contour rings (plus the sparse tail).
  Also draws the **population-colour overlay** (per-pop dots or contours). Bucketing points by colour
  keeps `fillStyle` writes to ~64 rather than one per point.
- **`components/plots/GateOverlay.vue`** — canvas2D (top). **Draws** new **rectangle** (drag)
  and **polygon** (click vertices, double-click/click-near-start to close; Esc cancels) gates,
  and **edits** existing ones: move / resize rectangles (corner + edge handles), drag polygon
  vertices, double-click an edge to insert a vertex, right-click a vertex to delete. Live local
  redraw while dragging; persists (`pop/set-gate`) only on release. Emits `draw`/`edit` only on
  explicit user completion — programmatic repaint never emits, so no re-entrancy loop (the old
  Plotly `flowNumGateUpdates` guard is unneeded). **A click is not a gate**: mousedown seeds the drag
  end at the drag start, so a release that never moved used to emit a ZERO-AREA rectangle — a
  population with no cells and an outline too thin to see ("I drew a gate and it fell to zero;
  redrawing is fine"). The draw tool stays armed after each gate, so any stray click on the plot did
  it. Under `MIN_DRAG_PX` (3px, `plots/gateGeometry.ts`) the release is swallowed — not cancelled, so
  a mis-click doesn't disarm the tool either — and a polygon closed on the spot or drawn in a straight
  line is rejected the same way (`isDegeneratePolygon`).

**Render modes** (mirror old `cciaConf fcs.gating.plotTypes`): `points` = FlowJo *pseudocolour*
(density-coloured points); `contour` = density contours over faint points. Highlighting
populations in their colours (the **eye** in the manager) overlays on top of either mode.

Workflow: pick X/Y columns + per-axis transform (linear/log/asinh/logicle) → click a parent
population in the manager (sets it as the active plot's parent) → draw a gate → name it → it's
POSTed (`pop/add`), recomputed server-side, and appears in the manager with count + %-of-parent.
Edit a gate by dragging its handles → `pop/set-gate` on release. An outline or corner grabs on hover; a gate's
**body** moves it only once the gate is **selected** — a click (not a drag) inside it, the smallest gate there
winning (`gateAt`, `plots/gateGeometry.ts`); a click inside no gate, a press outside the plot, or Esc deselects.
Before this, a body grabbed every press, so gates that fill the plot left no way to deselect and no empty space
to pan or wheel-zoom in. A click on a grab zone is not an edit (no `set-gate`, no undo step). A handle's grab zone is 10 px, capped at a quarter of the gate's shorter on-screen side so a small
gate's body still moves it, and the handles are drawn at that size (`handleRadius`, `utils/drawGeometry.ts`; `hitGateShape`,
`plots/gateGeometry.ts`). The manager (draggable,
clamped on-screen, collapsible) does recolour (`pop/update`), inline rename (`pop/rename`),
delete (`pop/delete`, cascades), and per-plot colour **highlight** (see below).

**A population row keeps only what you toggle while reading it** — colour, highlight, napari
visibility — and everything episodic is one **⋯ menu** (`.cc-actions-menu`, the same list the image
table's row menu renders): *Show the gate's plot*, **Hide gate / Show gate** (the outline only, never
the colour eye — a hidden one gets a muted eye-slash on its row; [`POPULATION.md`](POPULATION.md) →
*Hiding a gate*), rectangle ⇄ polygon, **Move under…**, *Delete N
below it* (`pop/delete` + `childrenOnly`, so the pop survives and it is ONE undo step) and *Delete
population*. The panel is ~250px, so every icon parked beside a row came out of the name and the
count — five of them was already one row's worth of controls per population. Destructive items arm in
place (`ConfirmButton`), they don't open a dialog.

**Move under…** re-parents the population and its whole subtree (`pop/move`). It reuses the SAME
popover rather than opening a second one — the choice is a list of populations, which is what a menu
already renders — and offers root plus every pop except the moved one's own subtree (a cycle) and its
current parent. This is a MEMBERSHIP edit, not a cosmetic one: a pop's cells are its gate ∩ its
parent's, so lifting `/qc/B` out to `/B` re-derives it against all cells. The same select is now live
while editing a filter population (it used to read "delete & recreate to move"). Gates, children and
colours survive — the alternative was deleting the branch and redrawing every gate in it.

**Multi-selection.** Ctrl/⌘-click and shift-click pick several rows — the same file-manager rule as
every `SelectionTable` (`fileManagerPick`, `utils/tableSelection.ts`), so nobody learns a second one. A
plain click is unchanged (it picks the row the plots show) and restarts the selection there; a modified
click only grows or shrinks the selection and leaves the plots alone. Picked rows carry the house
selection mark (`--cc-selected` left rule); a "N selected ✕" line (and Esc) clears it. The ⋯ menu of a
**selected** row acts on the whole selection, the menu of any other row on that row alone (as in a file
manager). A selected child of a selected parent travels with the parent (`selectionRoots`, the client
twin of Julia `selection_roots`). Which actions reach more than one population
(`MULTI_ACTIONS`, `utils/popSelection.ts`):

| Action | Many? | Why |
|---|---|---|
| Move under… | yes | one `pop/move` with `paths` — one save, one undo step; targets exclude every selected subtree |
| Delete population | yes | one `pop/delete` with `paths`; refused as a whole if a combined pop that stays would lose a term |
| Combine with… | yes | the selection seeds the form's terms, under their shared parent (else all cells) |
| Add to Kiwi | yes | one reference per population, client-side only |
| Add tracked cells | yes | one `pop/add` with `under` — a `tracked` child under every selected flow pop that lacks one, each in its parent's colour; one undo step |
| Delete N below it | no | "below a selection" holding a parent and its child is ambiguous (keep the child, or prune it?) |
| Rename | no | a name is one population's; one name on many collides under a shared parent |
| Rectangle ⇄ polygon | no | per-gate geometry, and only one direction is lossless — each needs its own look |
| Show the gate's plot | no | opens one plot |
| Colour swatch, highlight eye, viewer eye (row) | no | immediate per-row toggles; the *All populations* row is their bulk form |

Single-only items stay in the menu, `aria-disabled` with *One population at a time* as their tooltip
(not `disabled`: a disabled button shows no tooltip), so the menu doesn't change shape under the
cursor. Transient (viewer) pops and read-only surfaces take no part in the selection.

**Combine populations** — the two questions no single 2D gate can draw: *"cells positive for nuc-GFP
**or** mem-TOM"* and *"mem-TOM+ **and** nuc-GFP+ **but not** CD169+"*. The manager's second
pop-defining form (beside *New filter population*, and reachable per-row as ⋯ → *Combine with…*, which
seeds the form with that population): name + colour + parent, an *any of* / *all of* selector, and one
row per term — `is` / `is not` and the population. It creates an ordinary `Population` whose membership
is a set operation over the others (`pop/add` with `boolean`; `docs/POPULATION.md` → *Boolean
(combined) populations*), so it shows counts, highlights, and gets gated under like any other. Combined
pops are **badged** (`pi-link`, as filter pops are badged `pi-filter`), and the badge is the edit
affordance with the combination itself as its tooltip — the only way to read a definition from a list
of names. Deleting a population a combination uses is refused with both names, since a reference is a
path; renaming or moving one rewrites the reference instead.

### Gating plot — rendering & UX hacks

Moved to **`docs/POPULATION.md`** → *Gating plot — rendering & UX hacks*: the client-side density and
contour maths, gate hit-testing without stealing pointer events, and cross-plot propagation. Those are
gating-model internals rather than UI conventions. **Read them before touching `PlotLayers` /
`GateOverlay`.**

## Auto-overridden settings — never silent

When the app cannot honour a chosen option and substitutes another, it says so. Silently substituting
leaves the user looking at a plot that disagrees with its own controls, with no way to tell whether the
setting is broken or the data made it impossible.

One mechanism — `frontend/src/plots/autoOverride.ts`:

1. Build an `AutoOverride` (`{ setting, from, to, why }`) **where the substitution is decided** — nothing
   downstream knows the reason.
2. Mark the affected control with the shared **`.cc-auto-override`** utility (amber, `style.css`).
3. Use **`overrideTooltip(o, fallback)`** for its hover text, so the explanation can't be left out. Where
   there is no single control to mark, `overrideNote([...])` gives a one-line footer for the panel.

Today's overrides:

| Where | Substitution | Decided by |
|---|---|---|
| Gate plot / gate pairs | axis transform → `linear` when the measure's range can't take logicle | the server (`plotmeta` reports the transform it USED) |
| Any summary plot | x tick labels → rotated when they wouldn't fit their bands | `needsXRotation` (measured label widths vs the panel width) |

This replaced two ad-hoc copies. `GatePlotPanel` and `GatePairsPanel` each did their own
preferred-vs-used comparison with their own amber class and their own wording — and `GatePlotPanel`'s
transform select was tooltipped just "Axis transform", so the amber announced that *something* had
happened without ever saying what. A third case (auto-rotation) was the point at which a third variant
stopped being acceptable.

### Notices about a render — `PlotNotice`

An auto-override is one kind of message; the other is a **caution or observation about what was just
drawn** — it will be heavy, or it came back partly empty. That is not an override (nothing was
substituted) and not an error (no request failed), and it had three shapes before it had one:
`GatePairsPanel`'s tinted `.pairs-warn` banner, `SummaryPanel`'s `.sp-foot-note` chip (amber with a
triangle for overrides, muted and icon-less for empty series — the two disagreed on whether a notice
has an icon), and the Flow views' bare `.cc-muted-warn` paragraphs.

**`components/canvas/PlotNotice.vue` is the one affordance.** Two variants, because the placements are
genuinely different: `chip` sits inline in the panel's chrome row, `banner` is a full-width tinted bar
above the plot for something you should see *before* waiting for the render. Tone is `warn` (amber +
triangle) or `muted`. The text says WHAT, the tooltip says what to DO — the same split
`overrideTooltip` uses. Add a notice here rather than a fourth span. (The Flow views' `error`
paragraphs are deliberately left alone: a failed request is a different thing.)

**The predicates are pure and live in `plots/renderLoad.ts`** (`facetLoad`, `explodeLoad`, with their
thresholds as named exports; the pairs matrix keeps `estimateMatrixLoad` beside its own geometry).
A load predicate **never blocks** — it feeds a notice and the user decides. A threshold is a guess
about someone else's screen and data, and silently refusing to draw what was asked for is worse than
drawing something slow.

Today's notices: **faceting into more than `FACET_PANELS_HEAVY` panels** (each becomes a sliver, which
defeats the comparison faceting is for), and **"Show series" about to add more than
`EXPLODE_PLOTS_HEAVY` plots** (unlike facet panels these are real canvas plots that each fetch their
own data and persist until closed).

**A marked control SHOWS the effective value and WRITES the preference** (`effectiveOf`). This is the
half that's easy to miss: an ambered control still displaying the value that was *not* used reads as
"your setting is being ignored". The gating transform selects have always done it — the select's getter
reads the transform the server USED, its setter writes the user's preference — and the rotate toggle sat
at *off* beside a rotated plot until it did the same. The control is then effectively stuck while the
override holds, which is correct (the plot really is rotated) and lifts on its own when the cause does:
a wider panel, shorter labels, a compatible measure. In **Global** vis scope the amber reflects the
ACTIVE plot while the toggle governs every plot — same convention as the stats-test readout beside it.

**Mark the CONTROL, not just the plot.** The notice reaches two places, and both matter: the affected
control in the population picker goes amber with `overrideTooltip` (so the toggle never sits at *off*
beside a rotated plot), and the panel shows a short footer note. Both read the same
`PlotReadout` — `{ stats, overrides }`, threaded as **one object** through
`SummaryPanel → host → SeriesPicker → CanvasSidePanel → PlotOptions`. Parallel props are how the
first attempt failed: the override was emitted and the toggle never heard about it.

**A panel notice belongs in the panel CHROME.** `.sp-body` is `overflow: hidden` with a `height: 100%`
chart in it, so a sibling rendered after the chart is pushed out of view — the first version of these
notes was emitted correctly and simply never seen. Put them in the `#footer` slot.

**Auto-rotation is a decision, not a guess.** Each of `n` categories gets an equal band of the plotting
area, so a label wider than its band must collide with its neighbour; `needsXRotation` measures the
widest label with the same canvas text metric the axis margins use. It needs the panel width, which the
option builders don't have — `PlotChart` passes `plotWidth` (the same value it hands `Plot.plot`), and
the builder reports the outcome back on `_autoRotatedX` → `@auto-override` → the panel's note.

**Rotated labels get room for their length, not a fixed margin.** `rotatedXLayout`
(`plots/axisLabelFit.ts`) sizes the bottom margin from the longest label's drop (`w·sinθ`) and the left
margin from the first label's overhang (`w·cosθ` less how far in its tick sits), each capped at a share
of the panel (`plotHeight`/`plotWidth` from PlotChart). A label past the cap is shortened with
`fitLabel(…, 'middle')`, so both the image and the population survive. The builder records the full labels on
`_tickTitles`, and PlotChart adds them as hover titles on the shortened ticks. **Facet headers** (`fx`,
the series/image names when faceted) go through the same path: `facetHeaderMaxPx` caps each at one facet
band, `fitFacetHeaders` (plot.ts) shortens past it into `_tickTitles.fx`. Exports rebuild through the
same builder, so they match the screen.
