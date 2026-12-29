> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. No
> `docs/todo/*_PLAN.md` exists for it yet; the sibling lens brief's plan is `docs/todo/LENS_QUERY_PLAN.md`
> (#2392, open when this was written, merged since).
>
> **Outcome:** not run as of archiving (2026-11-20, `origin/main` 92c8ad029). A static draft of the
> schematic exists outside the repo (`lens_readiness_schematic_v3_static.png`: a static image and a lens
> on the left; Channels, Cells and Phenotypes "Ready", Spatial context and Neighbour interactions
> "Missing: run …"; behaviour hidden). Read against main, these premises had moved or need checking first:
> - **The layer table overstates what the lens reads.** On main the chip counts only the population,
>   track-cluster and region-cluster layers drawn in the viewer (`lensChipCounts` in
>   `frontend/src/utils/viewer/channelLens.ts`), plus the lens's own channels. It reads no neighbour
>   graph and no contacts, so "Neighbour interactions" and "Contact dynamics" are not lens layers yet.
>   "Phenotypes" is two sources in the code: gated populations and cell clusters.
> - **"Inline lens logic in `ViewerWindow.vue`."** True on main (~150 lens mentions). #2392 moves it into
>   `composables/useVwLens.ts` and `components/viewerWindow/VwLensChip.vue`; readiness would go beside those.
> - **`CHANNEL_LENS_POPULATIONS_PROMPT.md`** is archived in #2392, with its plan in `LENS_QUERY_PLAN.md`
>   (lens query P1 ran on one image). D's "one model for readiness and the lens signature" should be
>   checked against `region_lens_features` there.
> - **`GUIDE_SCREENSHOTS_PROMPT.md`** is archived; current design is `docs/todo/GUIDE_SCREENSHOTS_PLAN.md`.

# LENS_CONTEXT_LAYERS_PROMPT

Design audit. **Do not implement.** Produce a plan I can accept, cut or redirect.

## Context

The channel lens (commit `dc6103b`, branch `feat/channel-lens`) lets you place a circle on the 2D viewer and read what is inside it: its own channel set, a spotlight, and per-population cell counts. I am also considering lens populations, multiple lenses, a lens plot type and lens-as-ROI-query. Those are covered in `CHANNEL_LENS_POPULATIONS_PROMPT.md`. This prompt is about something earlier: whether users can understand the lens at all.

**The problem.** A lens combines everything that has been measured in its region, and it can only report what has been measured. Which analysis steps have been run on an image decides what the lens can show. Users do not know that:
- lenses exist,
- what a lens reads (channels, cells, phenotypes, regions, neighbour graph, tracks, behaviour, interactions),
- which analysis steps a lens depends on (e.g. region clustering, neighbour graph, tracking).

So a lens may look broken or empty when it is only missing an upstream step. We need a way to put the lens in context: a schematic, and readiness shown where the lens is used.

**These are ideas, not decisions.** If the answer to a question below is "this isn't worth building", say so.

Read first:
- the lens code and the commit message of `dc6103b`
- the layers the lens can currently read, and the population and cell table model
- how Cecelia knows which analysis steps have been run on an image (task history, task outputs, QC state)
- where users currently learn about features: in-app guides, `user-docs/`, the guide screenshots work (`GUIDE_SCREENSHOTS_PROMPT.md`), the tutorial and docshots engine
- `docs/inventory/FRONTEND.md`, `docs/ui/PRIMITIVES.md`

## The layer model (starting hypothesis)

What a lens can read, and what each layer needs:

| Layer | Needs | Image type |
|---|---|---|
| Channels (raw intensity) | nothing | static and live |
| Cells | segmentation | static and live |
| Phenotypes | gating or clustering | static and live |
| Spatial context (regions) | region clustering | static and live |
| Neighbour interactions | neighbour graph, neighbour-type counts | static and live |
| Behaviour | tracking, behaviour clusters | live only |
| Contact dynamics | tracks and neighbour graph | live only |

Check this against the real pipeline. Correct it, split or merge rows, rename them to match Cecelia's own terms.

## Rules I want tested

1. **Hide what cannot exist.** A layer that does not apply to the image type (behaviour on a static image) is hidden automatically, not shown greyed out.
2. **Dim what could exist but has not been run.** A layer that applies but has no data yet is shown dimmed, with the step that would produce it ("no tracks: run Track").
3. **Missing is not zero.** A missing layer must never be filled with zeros or empty values in anything the lens computes (counts, plots, signatures, ROI queries). It is left out, and the output says so.
4. **Provenance.** Layers such as phenotypes and regions come from a particular run with particular parameters. The lens should show which run each layer comes from. A lens or lens population built on one run must not silently apply to an image analysed with a different run.
5. **Comparisons need matching layers.** Comparing or matching lenses across images is only valid for layers both images have. The UI should say which layers a comparison used.

Challenge any of these. Say if one is wrong, redundant, or too costly for what it gives.

## Questions to answer

**A. Readiness detection**
- How can the frontend know, per image, which layers exist and from which run? Is there already a single source of truth, or does this need a new readiness endpoint or state?
- How are static and live images told apart, and what about images that are both?
- How does readiness update when a task finishes while the viewer is open?
- What does "stale" mean (e.g. segmentation re-run after phenotypes were gated), and should the lens flag it?

**B. Where readiness shows**
- The lens chip: list what the lens can see, dim what it can't, give the step to run. Where does it fit without crowding the viewer, and without adding to the inline lens logic in `ViewerWindow.vue`?
- Should dimmed items be actionable (a button that opens or starts the missing task), or only informative?
- Should Kiwi and the MCP tools be able to read lens readiness, so Claude can say "this lens can't see behaviour because there are no tracks"? What is the minimal shape for that?

**C. The schematic**
- A single schematic: tissue and lens on one side, the stack of measurement layers on the other, each layer tied to the step that produces it. The idea is that a user sees at once what a lens is and what it needs.
- Where should it live: in-app guide, a lens help popover, the docs, the tutorial series, or several? Which is the cheapest place that actually reaches users?
- Static drawing, or generated from the real layer model so it cannot drift from the code? Compare the cost of each, and say whether the guide screenshots / docshots engine can produce it.
- Should the in-app version reflect the current image (lit and dimmed layers for the image in front of the user), or stay generic?
- Keep it to one screen. Say what you would cut.

**C2. Discoverability**
- How does a user first learn that lenses exist? Compare: a first-use hint, an entry in the viewer toolbar, a mention in the guide for the relevant analysis steps, Kiwi mentioning it when relevant. Which are worth the clutter?
- What is the smallest change that makes an unexplained empty lens stop looking like a bug?

**D. Fit with the rest of the lens work**
- Which of rules 1 to 5 must hold before lens populations, multiple lenses, the lens plot or the ROI query are built, and which can wait?
- Does the layer model double as the feature list for the lens signature in `CHANNEL_LENS_POPULATIONS_PROMPT.md`, so one model serves both? If so, say where the single definition should live.
- Is the schematic itself a useful probe? If users cannot follow it, that is evidence the lens is too complex, and the right response is cutting layers rather than explaining them.

## Validate first

Before building anything:
1. **Is the layer model right?** List, for two or three real images (one static, one live, one with regions run and one without), which layers exist and from which run. Check the table above against them.
2. **Can readiness be derived cheaply?** Show the data source and how long it takes to compute for a large image.
3. **Does the schematic land?** Say how to check this with a minimal test (a static draft shown to one or two people who have not used the lens, asking what the lens would show them on an image they know). Define pass and fail.
4. **Does a dimmed layer with a step name help?** Compare with a lens that simply shows less.

For each: the test, the data, the pass/fail criterion, the cost. Recommend stopping after a failed test and say what that makes pointless.

## Constraints

- Follow the convention docs. Readiness logic belongs in a `useVw*` composable or backend state, not inline in `ViewerWindow.vue`. Reuse existing primitives; flag anything new.
- The lens has not been checked live in full (pin, chip buttons, channel menu). Do not assume that behaviour is settled.
- 0.3.0 hardening: weigh this against the feature freeze. In, out, or post-freeze?
- Documentation and guides already exist. Prefer extending them to adding a new surface.

## Deliverable

One markdown plan:
1. Recommendation in a few lines: build, test first, defer or cut, for readiness, schematic and discoverability separately.
2. The corrected layer model, as a table.
3. The validation plan with pass/fail criteria, before any build steps.
4. For what passes: where each piece lives, the data source, and ordered steps small enough for one PR each, prerequisites first.
5. Risks and open questions, most important first.
6. What you would not build, and why.

Be direct. If the lens is better served by cutting layers than by explaining them, say so.
