> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was asked at the
> time. It is not a description of how the code works now, and not instructions to re-run. The site
> it plans around has shipped as [`site/index.html`](../../site/index.html) (see
> [`site/README.md`](../../site/README.md), #3148).
>
> **Outcome (as of archiving, 2026-12-19):** not run yet; no `docs/todo/DEMO_CLIPS_PLAN.md` exists.
> Cut down before running from a broader first draft (8–10 clips, a recording pipeline built for
> re-takes, and outreach on Bluesky, forum.image.sc, LinkedIn and Julia Discourse). Outreach is now
> Bluesky and the site only.

# DEMO_CLIPS_PROMPT

## Goal

Plan (a) three short demo clips of Claude co-driving Cecelia and (b) outreach on two channels only:
the GitHub Pages site (`site/index.html`) and the maintainer's own Bluesky account. The aim is to
recruit testers. No forum.image.sc, LinkedIn, X or Julia Discourse.

Output: `docs/todo/DEMO_CLIPS_PLAN.md`, under about 350 lines. Plan only: do not record, post, or
change app code, except to list what would need fixing.

## Why clips

- The R/Shiny announcement got no takers. A post alone gives nobody a reason to invest 30 minutes.
- The hook is visible in 10 seconds: an AI proposes, a human decides, and the record shows who did what.
- The pitch is "hand off and still check", so every clip ends on the record or a claim check.

## Constraints

- 20 to 40 seconds each, one task per clip. Feeds autoplay muted, so every clip has captions, and
  each caption says what Claude did and what the human decided.
- **Data:** any data in the maintainer's projects may be shown. Prefer the two projects behind the
  README and site screenshots (`user-docs/shots/readme.ts`): the PhenoCycler human small intestine
  (HuBMAP HBM666.MCZF.973) and the two-photon time-lapse of three T cell subsets. The clips then match
  Fig. 1 and read as one story with the site. Say if either cannot carry a clip, and what would.
- Do not cherry-pick. Clip 2 shows Claude slightly wrong and the human correcting it.
- Do not invent features. Cite the file, PR or commit behind every claim; mark anything uncertain
  "unverified". If a step is not stable enough to record, say so.
- AI help is optional and can be off in a fresh install (the site says "Optional AI help"). Check the
  default, and say what a viewer must do to reproduce a clip.

## The three clips

1. **Lead — clusters become a population, and the cells light up on the tissue.** Leiden clusters on
   the UMAP; Claude reads the marker profiles and names likely cell types; the human accepts one as a
   population; it lights up on the image; the record shows it came from cluster X. (#2294, #2297)
2. **Gating, with a correction.** Ask "find the CD8 T cells"; Claude proposes a gate that is slightly
   off; the human adjusts or rejects it; the record shows who proposed, who changed it, and that a
   rejected gate was never applied. (#1856, `52ea3c96c`)
3. **Segment again, and the record flags what depends on it.** Re-segment with a bigger diameter; the
   gate and clusters made from the old cells are flagged until checked. This is the real-app version
   of the site's interactive record demo: it backs the demo up, it does not replace it.

If the code makes one of these weak (slow, fragile, or not visual), swap in a better candidate
(e.g. Claude adding a comparison to the Workbench, `docs/todo/WORKBENCH_PLAN.md`) and say why.

## Task

1. **Check each clip against the code.** For every step, the file/PR that implements it, a stability
   rating (ready / fragile / not ready), and what it needs to record cleanly.
2. **Clip cards.** Title and one-line pitch, shot list with timings and caption text, starting state
   (project, image, what must already exist), what Claude does vs. what the human decides, end frame.
3. **Placement.** Hero: one muted looping clip with a poster frame, next to or in place of Fig. 1.
   Sidekicks section: the co-driving clip(s). README: one MP4 or GIF. The record section keeps its
   interactive demo. Technical notes for Pages: `<video autoplay muted loop playsinline>` with poster,
   H.264 MP4 (WebM optional), lazy loading below the fold, a size budget per clip and for the page,
   captions burned in plus a text fallback.
4. **Recording, kept light.** Fixed window size and theme, the starting state for each take, OBS
   settings, and the `ffmpeg` lines for trim, caption burn-in, MP4/GIF and poster. Clips are cheap and
   dated: re-record one only when it looks wrong, so do not script takes or plan per-release
   re-recording. A pre-publish check that no private paths, usernames, tokens or prompts are on screen.
5. **Prerequisites.** What must be fixed in the app before recording (rough UI, slow steps, missing
   state), ranked by impact on the clips.
6. **What a tester needs after watching.** The install line, how to turn AI help on, and what data
   they can try it on. Note that a shareable example project is a separate problem from the clip
   data, and say what the smallest one would be.
7. **The site as the hub.** Every Bluesky post carries one link with one purpose. Propose: a
   "Try it / help test" call to action with its feedback route (a GitHub issue template, and what a
   record export gives us); Open Graph card metadata (title, description, preview image) so links
   render well on Bluesky; and whether any analytics is worth it on static Pages (none is a valid
   answer). Static, client-side only.
8. **Bluesky.** One account, the maintainer's own. Do not repeat a plain announcement: recruit named
   people for a small task.
   - *Post types*, 2 drafts each, in the maintainer's voice, terse, no hype: tool clip posts (one
     clip, a caption saying what Claude did and what the human decided, a link); workflow posts (how
     the maintainer checks agent-written analysis code against real images, with a real correction
     story, closing on a question like "how do you verify AI-written analysis code?"); tester calls
     ("run one recipe on your own image, 30 minutes, tell me where you got stuck"); progress posts
     credited to testers. Many bioimage analysts already build with AI, so workflow posts reach the
     same people as tool posts.
   - *Cadence*: a 4–6 week calendar at about 2 posts a week, what is pinned, and what triggers each
     next step.
   - *Targeting*: kinds of accounts to follow, reply to or tag (facility heads, tool developers,
     people discussing AI-assisted analysis). Do not name individuals from memory; say how to find them.
   - *Success*: testers who finish a run, install failures reported, issues opened, replies to
     workflow posts. Not followers. A small 6-week target (e.g. 5 testers who complete a run).
   - *Risks*: overclaiming (say "not yet independently tested" plainly), private data or prompts on
     screen, going broad before the first 5–10 testers have found the install problems.
   - *What would delay posting*: e.g. install fails on a clean machine, or a clip shows a bug.

## Deliverable format

- One markdown file, `docs/todo/DEMO_CLIPS_PLAN.md`, under about 350 lines.
- Start with a 5-line summary, then: per-clip code check, clip cards, placement, recording,
  prerequisites, tester path, site as hub, Bluesky plan with draft posts.
- Cite file paths, PRs and commits for every feature claim; mark uncertain ones "unverified".
