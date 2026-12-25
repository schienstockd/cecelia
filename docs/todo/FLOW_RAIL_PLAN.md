# Flow rail: the set's recipe as the sidebar

**Status:** built, 2026-12-09, on `flow-rail` (stages 1–4; every decision taken).
**Mocks:** `~/Downloads/TMP/flow_rail_mock_v2.png` (local, not committed).
**Builds on:** GUI_CLARITY_PLAN Decisions 13 (recipe per set) and 16 (recipe lights pages, never hides);
JOURNEY_WORKFLOW_REVIEW (journey bar held, so this keeps the sidebar slot).
**Supersedes:** GUI_LAYOUT_PLAN M5 (the Next footer on pages with no task panel): `NextStep` is dropped
(decision N).

## Problem

Watching people use the app, Dominik included: they hesitate about where to go next. The recipe exists
per set and `NextStep` names one page, but the sidebar works against both:

1. **Order.** The sidebar is the catalogue by group, and recipes cross groups (intravital goes
   Segment → Gate → Track → Behaviour → Cluster tracks: Data → Populations → Explore → Populations).
2. **No progress.** No row says what's done for this set. `recipeProgress` already knows (Welcome's
   Continue and the Guides dialog read it), but the sidebar doesn't show it.
3. **Noise.** Dimming off-recipe pages still leaves ~24 rows on screen.
4. **One button.** `NextStep` sits at the bottom of the right panel and names one page, only when the
   current page is on the recipe.

## Design

One menu, top to bottom (2026-12-09: the Flow / All pages tabs were dropped for a single view):

1. **Places** (`PLACE_ROUTES` in `lib/navGroups.ts`): project-wide pages you go to, not steps you work
   through on a set's images, so they never appear as rail rows or in the page list. Workbench,
   Analysis board, Notebooks, Blackboard, Movies & figures and Chains are an icon row
   (`ICON_ROW_ROUTES`); Tasks is monitoring, so it sits in the header beside the lab log, with a dot
   while anything runs. When the recipe's next step is a place (every recipe ends on Chains; few-marker and multiplex reach the board first), its
   icon carries the next arrow instead of a row.
2. **The rail**, under the recipe's name (the name is the recipe picker): the active set's recipe in
   order, one row per page. Consecutive steps on the same page fold into that row. The row is one line:
   dot, page, and n/N only while the row is part-done or not started (done everywhere = the green dot
   alone; on Cleanup and Segment a green tick once every listed run there is checked, with at least one on
   each image: `docs/todo/CHECKED_TICK_PLAN.md`). Its tooltip gives the reason; an optional row is dimmed and says "Optional" there.
   (Dropped as too crowded, 2026-12-09: step subtitles, group headings, a count on finished rows.)
   An optional step on a page the rail has already shown attaches to the row before it as a sub-step
   (the cellpose → flow model → segment by motion fork sits under Segment). So each page appears once
   on the main path. Rail rows carry no maturity dot: their dot is progress.
3. **Other pages:** every page that is neither a rail row nor a place, after the view profile's
   filter, as a flat list in catalogue order with each row's stage colour, folded to one line
   ("Other pages · 9 ▸"). This includes pages another recipe uses (Spatial under in vitro), so the
   menu lights the recipe and hides nothing (Decision 16). With no recipe (or no set, or no project)
   there is no rail, and the list shows with no fold. Arriving on a listed page, or a guide pointing at
   one, opens the fold. Only the open page's row carries its maturity dot.

**Next** is one mark everywhere: the arrow (`pi-arrow-right`, as on the Next button), after a row's
label or on a place's icon; the tooltip starts "Next:".

- **Row label = the sidebar page name**, the same word the page list uses.
- **Coverage per row:** n/N images, using one scheme (all = green, some = amber, none = empty circle,
  optional = dimmed). "Next" is the arrow, not a colour. It comes from the
  same coverage the counts show (see *What "done" means*), and `recipeProgress` reads that coverage
  too, so the rail, Welcome and the Guides dialog always agree, and a green 12/12 row is never "next".
- **Never a gate.** Every row is clickable whatever earlier steps say; nothing is greyed.
- **View profiles:** the profile filters the places and the page list. A recipe page the profile hides
  stays on the rail, since the recipe is about the data and the profile is about who's driving; a page
  you've hidden is still reachable by URL anyway.
- **Maturity:** the open page's row in the page list shows the tier dot only; "Something wrong?" is on
  the function heading (TaskRunner) and in the maturity dialog the dot opens.
- **Guides:** rows and icons link to the bare page path, so `a[href="#/gate"]` finds the rail row, the
  icon or the list row alike.

## What "done" means (honest limits)

Coverage is counted per image, from **state first, run log second**. The store warns that the run log
doesn't say whether an image is tracked: a migrated project has tracks with no `tracking.*` entry.
- **State on `CciaImage`** (local, free; `STATE_DONE` in `utils/setRecipe.ts`): Manage images =
  `isImported`, Segment = `isSegmented`, Gate = `gatedValueNames` (decision G: a cell-gate map with a
  population the user made below the root; a task's `_` pops don't count), Track = `hasMeasuredTracks`,
  Spatial = `hasNeighbourGraph`, Cluster regions = `regionSuffixes`.
- **Run log** (`taskLanding` page per successful fun) for the rest, e.g. Cleanup, Behaviour, Model
  training, Cluster cells / tracks (a migrated, already-clustered project shows these as 0/N until a
  state field exists for them).
- **No source:** Metadata (a pixel size is no sign it was checked: import writes 1 µm/px when the file
  has none), the Analysis board and Chains (places, off the rail). Metadata shows no count.

A page with a **stale** output on an image (`stale_outputs_for`: an input its run recorded was replaced, or
a gate it read moved) is not done on that image: its row turns amber, says so in its tooltip and opens on the
stale function, and "next" goes back to it, also when it is stale on all. Limits:
- "Next" names required steps only. When an optional step is stale and a required one was made from it (AF,
  then Segment), it names Segment, though the optional step has to be run again first; that row is amber.
- An output nobody uses any more counts too: its page stays amber until it is run again or deleted.
- What reads populations (Gate, Cluster cells, the neighbour graph) doesn't record the segmentation behind
  them, so it stays done after a new segmentation. So does a run from before inputs were recorded.

`pageCoverage` counts per page and image; `ranPagesOf` / `partialPagesOf` are built on it.
`recipeProgress` still takes those page sets: next = the earliest required step whose page has run but
is not done on every image, else the required step after the furthest one whose page is done on any image
(clamped to the last step). A no-source step is never skipped, so right after import Metadata is next,
and once the furthest step is the last with a source, next stays on the step after it: on few-marker
and multiplex that is the board (it can't record "done"), so Chains is reached only by its icon.
Welcome's Continue and `GuideNextStep` read the same function, which is why the three agree.

Page-level counts also mean steps on one page share one count. A set that has run drift shows Cleanup
as done though AF hasn't run (AF is optional everywhere). More serious: Spatial counts as done from a
neighbour graph or any `spatialAnalysis.*` run, so on live structures, whose required step there is
Cell contacts (meshes), a set with only a neighbour graph shows Spatial done and contacts are never
"next". Accepted for now; the fix is per-step coverage (a step's function in the run log, state where
the page has one).

## Stages

1. **Rail on local state + run log** (this branch): a per-image coverage helper, `recipeProgress` on it
   (Welcome + Guides dialog follow), `flowRows(recipe, set)` pure + tests over all five recipes;
   the rail, the places row and the page list in `AppSidebar.vue` (one view, no tabs); opening the
   list for guide anchors.
2. **Gate coverage** (decision G): built.
3. **Rows open the step's function** (decision F). Built on `flow-rail` once #2853 named every step's
   function: `rowFunction` in `utils/flowRail.ts` (the row's own-page steps, the first required one
   not yet run on every image, then optional ones), written through `rememberTaskFn` on click. That
   write now also notifies this window: before, a kept-alive page (Segment, Spatial, …) ignored a
   pre-selection made in the same window, for Kiwi chips and jump search too.
4. **`NextStep` dropped** (decision N): the rail's next arrow replaces the right panel's Next button.

## Decisions for Dominik

- **G. Decided (2026-12-09): Gate gets a count.** "Gated" per image = a cell-gate map
  (`gating/{vn}.json`) with a population below the root, listed in the image payload as
  `gatedValueNames` (`img_gated_value_names`, read-only, inside every image listing: one `isfile` per
  segmentation in `label_props` via `gating_value_names`, plus one small JSON read per cell-gate map;
  a map whose segmentation is gone doesn't count). Not measured on a large project yet.
- **F. Decided (2026-12-09): a row opens its page with the step's function picked.** It works for every
  page with a function list, not only Cleanup. It reuses `taskHome` / `rememberTaskFn` (as Kiwi's task chips and the Task
  Manager do): the pick is stored, and the link stays the bare page path, so `nav:` anchors still match.
  A row with several steps picks the first one not done on every image. Pages without a function list
  just open. Every step names its function since #2853 (`stepFunction`); built, see stage 3.
- **R. Done (#2853): recipe copy.** Gate is "what the user needs", not debris removal: the Gate reasons
  now say why gating sits there ("You track what you gate…", "Gate the populations the spatial steps
  compare…"), with debris as an example at most.
- **N. Decided (2026-12-09): drop `NextStep`.** The rail's arrow is the one next step.
