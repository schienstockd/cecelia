# Demo clips and a working blog: what goes wrong building Cecelia with agents, and on real data

**Status:** planning, revision 2 (2026-12-20), branch `docs/demo-clips-plan-v2`. Nothing recorded or posted.
Briefs: [`../archive/DEMO_CLIPS_PROMPT.md`](../archive/DEMO_CLIPS_PROMPT.md) (v1, plan #3155) and
[`../archive/DEMO_CLIPS_PROMPT_v2.md`](../archive/DEMO_CLIPS_PROMPT_v2.md) (this revision).
Depends on #3179 (adds the v2 brief; its link breaks until that merges). Changes from v1 are marked **[v2]**. Everything unmarked was verified for v1 and is kept as is.

## Summary

1. **[v2]** The outreach plan becomes a working blog on Bluesky (`@cecelia-imaging`): a diary of building
   Cecelia with agents and of using agents on real microscopy data, including what goes wrong. The site is the
   reference, not a funnel. Testers are asked directly, as a separate quiet track (§9).
2. **[v2]** Posts come from a counted failure table (§2), mined from 4–20 Dec, not from favourites. The checks
   miss most in three patterns: problems only use finds, misread asks, and silent wrong numbers.
3. **[v2]** Two clips, filmed from real sessions with a capture brief instead of a shot list (§5): the gate
   with a correction, and segment-again staleness. The cluster-populations clip and the Workbench reserve are
   dropped (D5).
4. **[v2]** Staged: Stage 1 needs no new infrastructure (§4); Stage 2 follows events and footage (§7);
   Stage 3 is built only on a stated trigger (§7).
5. D1's site wording and the Open Graph tags shipped in #3156. The gate stamp D1 deferred is still unbuilt.

## Goal [v2]

Document the work in the open, so that people building or checking agent-written scientific software can
see what happened, with links to the evidence. Testers are an outcome, not the target. Not a campaign: no
post calendar, no tester or follower targets.

**Bio (decided 2026-12-20):** "Building Cecelia, a cell-cell interaction analyser, with AI agents. Also using
agents on our own microscopy data. Notes as I go."

## Decisions

- D1. **Decided (2026-12-19), wording shipped in #3156:** the site no longer says re-segmenting flags gates
  (`site/index.html:500`, `:766-767`: gates "are not flagged yet, so check them yourself"). The
  gate-drawn-on-segmentation stamp waits. The segment-again clip shows stale *runs* only.
- D2. **Decided (2026-12-19):** record on `mjphFQ` itself, no copy. It is also the source of the
  `HUBMAP_INTESTINE` docshots fixture (`user-docs/shots/fixtures.ts:45-50`), which rebuilds its 11 cluster
  populations by name for the README lens shot. So: back up `mjphFQ` before the first take and restore it
  after recording; never rename one of those 11.
- D3. **[v2] Changed:** hero clip = the gate clip (was clip 1, now dropped by D5). README = a poster still of
  it linking to the site, outside the generated `docshots` block (a GIF would break the image caps, see D4).
- D4. **Settled by the Posters page (2026-12-22):** site clips and their stills live in `user-docs/movies/` ([`TUTORIAL_MOVIES_PLAN.md`](TUTORIAL_MOVIES_PLAN.md) Decision 5), listed in its
  `index.ts`, and `scripts/docshots/site.mjs` copies them; the limits below hold. Clips on the main page need adding to that
  script. What follows, and the copying in §6, is the earlier proposal. Where the clip files live. The pre-push hook checks every branch push: it refuses a video outside
  `IMAGE_DIRS` and any file over 2 MiB, unless a person clears the path for that push with
  `CECELIA_PUSH_ALLOW` (`scripts/pre_push_check.py:23-24`, `:76-91`). Videos are not in `IMAGE_EXTS`, so
  the CI image test and its 2 MB total skip them (`python/cecelia/effectiveness/repo_images.py:12`).
  Options: (a) clips in `user-docs/images/site/` at ≤ 2 MiB each, copied by `pages.yml` to `_site/assets/site/`:
  no code change, the cost is history size in a public repo; (b) an asset branch: still needs
  `CECELIA_PUSH_ALLOW`, plus a fetch step and trigger in `pages.yml` (it checks out and triggers on `main`
  only, `.github/workflows/pages.yml:7-8`, `:33`). Recommended: (a), with the §6 budget held to 2 MiB.
  Posters go in `user-docs/images/site/` too, ≤ 120 kB each; the 2 MB image total
  (`test_repo_images_convention.py:13-16`) is shared with doc screenshots, so raise it on purpose in the same
  PR rather than filling it. A subfolder, because `docShots.test.ts:22` fails on any top-level
  `user-docs/images/*.{png,jpg}` that no shot set composes.
- D5. **[v2] Decided (2026-12-20):** two clips: the gate with a correction (Claude proposes, the maintainer
  decides; a correction only if the take has one) and segment-again staleness (the D1 story, pattern 4).
  Neither shows a software defect: they show the checking, which is what the blog is about. Cluster populations and the
  Workbench reserve are dropped; their code check stays in §5 in case a real session produces the footage.
- D6. **[v2] Decided (2026-12-20):** the account is `@cecelia-imaging`, not the maintainer's personal one.

## Principles [v2]

- Post what actually happened. Never prompt Claude to make a mistake or stage a failure.
- Point at evidence (a PR, an issue, a finding id, the record), not at the landing page.
- Capture first, decide later: record real sessions with an intent, not a script.
- Real durations, marked cuts, no unmarked speed-ups, wrong turns kept. No agent result presented as a
  biological finding.
- Analysis posts answer: *What Claude did / What I decided / What I checked / Still unverified.*
- First person, plain, terse. No taglines. Numbers carry a date and a source. No posting schedule.
- Bluesky posts are capped at 300 characters: the drafts below fit; the evidence goes in a link card, not the text.

## 1. Prior art [v2]

Opened 2026-12-20 (links re-checked the same day). Bluesky post search needs a login, so it was not searched;
public author feeds were read.

- Running logs are rare. Of the 8 seed items, only Blankenburg's 31 daily posts (recap:
  [Dynatrace](https://www.dynatrace.com/news/blog/10-things-i-learned-writing-49000-words-about-vibe-coding))
  and [Simon Willison](https://simonwillison.net) are running logs. The rest are one-off retrospectives or
  company reports ([Anthropic](https://www.anthropic.com/research/long-running-claude),
  [OpenAI](https://openai.com/index/scientific-computing-agentic-ai/)).
- Best model: [Connell, "What broke"](https://www.andrewconnell.com/articles/ai-coding-agent-mistakes-lessons-learned/):
  a table of failure, why it looked fine, how it was found, and the guardrail, saying when there is none yet.
  [Meiklejohn](https://christophermeiklejohn.com/ai/claude/2026/02/17/building-a-social-app-in-a-week-with-claude-code.html)
  gives denominators against himself (2 of 27 sessions fully met their goal).
- Science: [Matsen group](https://matsen.fredhutch.org/agentic.html) (computational biology: advice, no
  numbers; Bluesky used for announcements); [Sage Bionetworks](https://blog.synapse.org/sagebio-blog-blog/2026/03/accelerating-open-science-at-sage-bionetworks-with-claude-code)
  (60–80% of early sessions failed; discloses API credits). Both are one-offs.
- Bioimage: agent tools and papers (napari-mcp, Agentic-J), but no diary or Bluesky account about building a
  microscopy tool with agents was found. Two searches came back empty: "not found", not "does not exist".
- Avoid: self-estimated time savings, tutorial drift, burst-and-announce posting. 6 of 8 seeds have no privacy
  section.
- **Gap:** a running diary of one long-lived scientific tool, with agents used on the data as well as the
  code, where the checks leave dated, citable traces and scientific validity is checked, not just code.
- Check by hand on Bluesky: "claude code" microscopy, "claude code" napari, agentic coding bioinformatics;
  #ClaudeCode #BioimageAnalysis #Microscopy #napari #RSE; who reposts the Matsen agent series.

## 2. Failure patterns [v2]

**Window:** 2026-12-04 (v0.2.14) to 2026-12-20. Sources: the findings log and recital reviewers, the weekly
judge (12-08, 12-15), the nightly fixer, `gh` (316 PRs merged, 129 issues), and Claude Code transcripts.
The findings log's last row in the window is 19 Dec, so its figures read 4–19 Dec.
**All counts are approximate and unverified:** one agent per source, one label per item, by keyword and
title. The maintainer checked a random sample of 10 classified items (seed 20261220) and accepted it on
2026-12-20; the miners were unsure on 2 of 10 (findings), 27 of 170 (GitHub) and 4 transcript items.
*Before commit* = a recital reviewer caught it. *Reached main* = an issue or fix PR after merge.
*Corrections* = places in the transcripts where the maintainer corrected or stopped an agent (cited by
session in the local notes only, never published).

| # | Pattern | Before commit | Reached main | Corrections | Evidence | Guardrail after it | Post |
|---|---|---|---|---|---|---|---|
| 1 | **Passes every check, found only by using it** | — | 46 agent-found issues, 20 agent-tool gaps, 12 render defects | ~35 | #3138 (3 of 3 recipe runs hit the documented call's error); #3157–#3159 → #3162, #3163, #3167; #2985 (open) | #2967 agent-found intake; co-drive runs as a standing check (#3153, #3164, #3171) | yes |
| 2 | **Fixed in one place, the twin left broken** | 109 (fanout) | 26; 71 fanout findings shipped knowingly | — | fanout-90466ff0 + 4 twins (12-05), 3 more on 12-07; #3034/#3110 (offset on 1 of 5 surfaces); #2854 | #2916: shape search in the fix brief | yes |
| 3 | **Rebuilt what already exists** | 174 (convention, plan) | few | — | conv-8a4855bb (#2891); plan-16f6814c (#2817); judge, findings shipped in the last 30 days: 15 rule breaks (12-08 pass), 22 (12-15; 17 in new code), against 161 and 218 caught before commit | #2894 reuse hook; judge rule PRs #2847, #2998 | yes |
| 4 | **Claims that aren't true** (plans, docs, site, quoted numbers) | 176 (plan) | 3 misquoted numbers | ~13 | #2815 ("about 27,000" read off the next row); #2818 (659,597 quoted, 649,181 right); D1 → #3156 | plan review; claim tests (#2815, #2818); plan post-mortem #3107 | yes (D1) |
| 5 | **Misread the ask** ("I meant…") | — | — | ~28 | session cites in the local notes | none (memory notes only) | yes, paraphrased |
| 6 | **Silent wrong number on a realistic input** | 39 (result review) | 19 | ~2 | #3128 → #3178 (biopsy under 0.5% of the plane read as whole slide); #3001; #2812 (3D shape in voxels) | result reviewer; downstream harness #3051–#3089 | yes |
| 7 | **Tests that don't test** | 68 (29 false positive) | 30 (judge mutation runs on main) | — | tv-713619fe (#2968, 7 of 20 mutants survive); #3006; #3068 (tests faked the log) | repro gate, loosened in #2916; #3068 | yes |
| 8 | **The checking machinery breaks** | — | 23; 8 regression pairs | — | #2981 → #2990 (apostrophe); #2863 → #2869 (main red); #3119 (24 bugs bounced on cancelled macOS jobs) | #3068, #3119, #3123, #3125, #2808 | yes |
| 9 | **Found but not fixed** (left in a PR note) | — | 48 of the last 400 PR bodies (#2967) | ~23 | backfill #2971–#2989 | #2967 + `pr_leftovers` hook | yes |
| 10 | **Failure that looks like success** (swallowed error) | 56 | some | — | result-bb759b25; plan-4d6748d0 (#2968) | none | later |
| 11 | Plan design that doesn't hold | 239 | — | ~27 | plan-42cd3377; plan-d33eb21a (#2942) | plan review | weak |

Smaller: stale state (~22), legacy data formats (7), debug history in comments (21). Ranked by what the checks miss, then by count. Patterns 1, 5 and 6 are the misses no pre-commit check covers.

**Hold** (not featured in any post until fixed; §8). The finding text is already public in the committed
rollup (`docs/ai-assist/EFFECTIVENESS.md`) and the issues are public, so holding means not amplifying, not
secrecy: #2958, `register_images` imports any file on disk (open);
three findings and the request-ledger scrubber advisories on sandbox reach (slugs in the local log);
the celltrackR GPL-2 licence question (open). An agent that said it could not read the projects folder
is held until it is clear whether that was the agent or a sandbox setting.

Mining scripts and notes stayed local (scratchpad), so the counts cannot be re-run from the repo
(unverified beyond the 10-item check). Re-mine before quoting a number in a post.

## 3. Material that already exists [v2]

Figures for 4–19 Dec, from the findings log (`docs/ai-assist/EFFECTIVENESS.md` via `pixi run audit-rollup`),
`judge-runs/` and the fixer log. Recount at posting.

- **Recital console:** 894 findings from 5 reviewers (plan 481, convention 155, fanout 126, test value 68,
  result 64). 737 fixed before commit, 45 shipped with the finding, 32 false positive, 78 untagged now.
  Plus 1,356 advisories, about 85 a day.
- **Weekly judge** (`docs/ai-assist/WEEKLY_JUDGE.md`): about $27 a pass (12-08, 12-15); 528 and 493 bugs in
  the record; decide queue 19 → 9. The maintainer overturned its `fix` twice.
- **Nightly fixer** (`docs/todo/NIGHT_SCHEDULER_PLAN.md`, #3119, #3122, #3125): 112 fixed in 98 PRs, 93 left,
  13 not real. Spend only partly logged.
- **Throughput:** 316 PRs merged (`gh`), 53% fix PRs, median 3.1 h from open to merge. 2 GitHub reviews in
  320 PRs: review happens before the commit.
- **Cost and noise:** recital ran 1,024 times on 235 commits (up to 33 on one); reviewers ran in sequence,
  about 27 h in total, until #3066 ran them at once. The test-value check is 43% false positive and used
  24 machine-hours. 15% of findings came from the fixer's own branches.
- **Single items:** the D1 catch (#3156); the #2294 reservations; the 403 `not_claude_made` refusal on an edited
  gate (`52ea3c96c`); the pre-push hook (`scripts/pre_push_check.py`); the request ledger
  (`docs/requests/README.md`); the site's #built section.

## 4. Stage 1: start now, no new infrastructure [v2]

**Pinned post** (268 characters; the bio says who, this says what the account is and is not):
> What this is: a working log of building an image analysis tool with AI agents, and of using them on real
> microscopy data. Failures included.
> What it is not: evidence the method works. Cecelia is not independently tested yet.
> Numbers are dated and link to their source. [card → site #built]

**Console post** [image: the recital console, after the §8 check]. The linked rollup has no window option
and covers everything since 27 Sep, so the numbers come from the render committed on posting day, with its
date range (the 4–19 Dec figures in §3 cannot be found by a reader there):
> Since [start]: reviewer agents raised [n] findings on Claude's commits. [a] fixed before the commit,
> [b] shipped knowingly, [c] false alarms, [d] not looked at yet. The noisiest check was wrong [x]% of the time.
> [→ docs/ai-assist/EFFECTIVENESS.md]

**D1 post** [image: the site's old and new "Out of date" line]:
> Claude wrote the project site. It said that segmenting again flags the gates drawn on the old cells.
> Checked against the code: it flags clusterings, not gates. The site now says so (#3156). The gate flag
> itself isn't built yet. [→ #3156]

**Capture habit.** OBS replay buffer always on while working (the last 2 min saved on one hotkey), saved to
one fixed folder; a console screenshot when a number moves. No sorting at capture time.

**Privacy check** (§8) before every post.

## 5. Capture briefs [v2: replace the scripted clip cards]

Shared start state: project `mjphFQ`, image `2dR91B`, light theme, AI on, a Claude Code session already
paired, backup taken (D2). **Site clips** may be lightly edited (trim, marked cuts, captions after) and
say so in the caption. **Blog clips** stay close to raw. A take is unusable only if the UI is outdated or
a bug hides the point; otherwise keep it, wrong turns included.

### Gate with a correction (D5)

**Intent:** Claude proposes a CD8 gate; the maintainer decides whether it holds, and the record shows both.
**Start:** gating page, `qc` parent, `af_CD3` × `af_CD8`. Ask once, in your own words.
**Watch for and keep:** Claude's wait; the plots and edge crops it reads; any wrong turn; the maintainer's
real reason for changing the gate, said out loud or written down at the time.
**Usable take:** the maintainer actually changed the gate for a reason, or decided not to. If every take is
right, post that it was right; do not stage an error.
**Use:** site hero (D3) and #sidekicks; blog post "Claude drew the gate, I moved it" (pattern 1).

| Step | Code | Rating | Needs |
|---|---|---|---|
| "find the CD8 T cells" → Claude reads the axes | `gate_plot`, `gate_histogram`, `gate_stats` (`mcp/cecelia_mcp/gating_views.py`, `582852ae2` in #1856) | ready | `af_CD3`, `af_CD8` under `qc` on `2dR91B` |
| Claude previews before writing | `dryRun` on every write; `gate_examples` crops just inside/outside the edge (#1856) | ready, **not visible to the viewer** | a dry run shows only in the terminal (counts), not in the GUI |
| Claude writes a ✦ gate | `add_gate` → `/pop/add-gate`, appears live (`gating:pop-tree`) | ready | — |
| The maintainer moves its edge | GUI edit stamps `updatedBy` (`52ea3c96c`) | ready | — |
| The record: who proposed, who changed it | ✦ tooltip "Proposed by Claude · edited by [profile]" (`authorStamp.ts:54`); every change in `gating/<vn>.history.jsonl` with its author (`docs/POPULATION.md:150-158`) | ready (tooltip); history has **no UI** (`POPULATION.md:171`) | — |
| Claude can no longer move it | `set-own-gate` → 403 `not_claude_made` once a person edited it (`52ea3c96c`) | ready | optional end beat |

A rejected dry run leaves no trace on screen, so "a rejected gate was never applied" cannot be shown in the GUI.
Say "the tooltip", not "the history" (no history UI).

### Segment again, and the record flags what depends on it (D1, D5)

**Intent:** after a re-segmentation, show what the record flags as out of date, and what it does not (gates).
**Start:** Segment page, `cellDiameter` 10 → 14. The person runs it (the autonomous server refuses a run that
replaces an output). About 10 min on `2dR91B` (run log): a marked cut.
**Watch for and keep:** the QC dot and its hover text; Claude's list when asked what is out of date; the
gate *not* being flagged, said in the caption as the site says it.
**Usable take:** the stale runs show. If it reads weak (a dot changing colour), keep it for the blog only.
**Use:** site #record ("the same thing in the app"); the D1 follow-up post. Restore `mjphFQ` after (D2).

| Step | Code | Rating | Needs |
|---|---|---|---|
| Runs made from the old cells are flagged | `stale_outputs_for` (`app/src/correction_staleness.jl:292`, `fcbddd1ab` #2051) → image table QC dot + Run panel note (`frontend/src/lib/staleOutputs.ts`, `4365fbe1f` #2098); "Stale: … was re-run" (`staleOutputs.ts:63`) | ready | — |
| Claude lists what is out of date | `get_analysis_lineage` carries `stale` per image (#2051) | ready | one prompt |
| The gate is flagged | **not built.** A gate does not record which segmentation it was drawn on (`docs/POPULATION.md:178`); gating QC flags only empty gates or cohort outliers (`app/src/qc_gating.jl:1-17`) | not ready | D1 |
| Cluster populations flagged | the stale icon fires on a *re-clustering* (`runAt`, #2294), not a re-segmentation; the cell table is rewritten, so they probably empty (unverified) | fragile | — |

### Dropped by D5, kept for reference

*Cluster populations:* `get_cluster_summary` profiles (`mcp/cecelia_mcp/server.py:1071-1100`) →
`add_cluster_pops` (`ef3f89ccd`, #2294; fragile: dry take first) → rename stamps `updatedBy`
(`authorStamp.ts:45-55`). Run `tissues_af` has no populations yet; `add-cluster-pops` refuses the whole write on
one taken name (409, `api/src/gating_api.jl:1988`); viewer recolouring without a reload is unverified.
*Workbench reserve:* `add_to_canvas` (`server.py:751`, #3077) → board (#3083). Data: `TKufLV` (T cells) has no
CD8 marker and took 27 min to segment, so it cannot carry these clips; it stays as site Fig. 1.

## 6. Recording and placement (kept from v1)

- **Instance:** dev instance on slot ≥ 1 with its own config dir, never slot 0. Profile `demo` (it shows in
  "edited by …"). AI on: Preferences → Kiwi → AI features.
- **Window:** OBS canvas 1920×1080; browser 1280×1080 left at 100% zoom; terminal 640×1080 right, light theme,
  16 pt, prompt `$ `. `wmctrl -r <title> -e 0,0,0,1280,1080` pins each window.
- **Claude Code:** start the session before recording; its "Start in terminal" line carries
  `CLAUDE_CONFIG_DIR=<profile dir>`, a home path (`app/src/ai/agent_runner.jl:564-577`). Hide the status line,
  cost, account and cwd. A fresh session per clip.
- **OBS:** 30 fps, x264 CRF 18 (or NVENC CQP 18), MKV remuxed to MP4, no audio.

```bash
ffmpeg -ss 4 -to 58 -i raw.mkv -c:v libx264 -crf 16 -an trim.mp4                  # trim (re-encode: exact cuts)
ffmpeg -i trim.mp4 -vf "select='not(between(t,12,52))',setpts=N/FRAME_RATE/TB" -an cut.mp4   # drop a wait
ffmpeg -i cut.mp4 -vf "scale=1280:-2,subtitles=gate.srt:force_style='FontName=DejaVu Sans,FontSize=22,\
BorderStyle=3,Outline=1,Shadow=0,MarginV=28'" -c:v libx264 -crf 24 -preset slow -profile:v high \
  -pix_fmt yuv420p -movflags +faststart -an gate.mp4                                  # captions + web MP4
ffmpeg -ss 17 -to 31 -i cut.mp4 -vf scale=1280:-2 -c:v libx264 -crf 26 -preset slow \
  -pix_fmt yuv420p -movflags +faststart -an hero.mp4            # hero loop: re-encoded (exact cut), no captions
ffmpeg -sseof -1 -i gate.mp4 -frames:v 1 -q:v 3 gate.jpg                            # poster: last frame
ffmpeg -sseof -1 -i hero.mp4 -frames:v 1 -q:v 3 hero.jpg                            # hero poster
```

**Placement.** Hero (`site/index.html` hero): the gate clip **[v2, D3]** as a 10–15 s loop with its last
frame as poster; Fig. 1 moves below, unchanged, keeping its HuBMAP citation. `#sidekicks`: the full gate clip.
`#record`: the segment-again clip under the interactive demo. README: the gate clip's poster, outside the
docshots block (`README.md:19-21`). Pages wiring: `.github/workflows/pages.yml` copies only listed assets
(`:9-14`, `:36-39`); add `user-docs/images/site/` to the copy and to `on.push.paths`, and update
`site/README.md`.

```html
<video muted loop playsinline preload="none" poster="assets/site/gate.jpg" width="1280" height="720"
       aria-describedby="gate-text">
  <source src="assets/site/gate.mp4" type="video/mp4">
</video>
<p id="gate-text" class="figcap">Claude proposed a CD8 gate (✦). [what the maintainer did, from the take]. The record shows both. Edited: cuts marked. Data: [HuBMAP citation + DOI from the fixture record].</p>
```

**[v2]** MP4 only (H.264 plays everywhere; WebM re-encoding costs text sharpness and repo size). No `autoplay`
below the fold (it overrides `preload`): JS calls `.play()` in view; `prefers-reduced-motion` gets the poster.
The hero uses `preload="metadata"` and the same JS path (no `autoplay` attribute). Budget: hero ≤ 1.5 MB, each clip ≤ 2 MiB (D4), posters ≤ 120 kB, the first
screen ≤ 3 MB. Captions burned in; the `<p>` is the text fallback. Every clip and clip post credits HuBMAP from the
record's `.citation`/`.doi`, never typed (`user-docs/shots/fixtures.ts:42-44`).

## 7. Stage 2 and Stage 3 [v2]

**Stage 2: as events and footage arrive.** Each from the §2 ranking, drafted only when the event is fresh
enough to check. Budget about 15 min a post, from the capture folder. Site clips need D4's wiring first.

| From | Format | Draft | Evidence |
|---|---|---|---|
| P1 | screenshot of the issue list | Every check passed. Then an agent used the tool for real and hit 3 gaps in one run. Since then I run agents on real tasks each week as a check. What finds your bugs: tests or use? | #3157–#3159, #3153 |
| clip | gate clip | Claude drew the CD8 gate. I moved it because [real reason from the take] (or: I checked the edge cells and kept it). The tooltip says who did what. | clip; `52ea3c96c` |
| P2 | text + the fanout finding | One stale-reply bug fixed. A reviewer agent found the same bug in 4 more places; 3 more turned up two days later. Fixes now start with a search for the same shape. | fanout-90466ff0, #2916 |
| P3 | text | A reviewer flags Claude when it rebuilds a helper that already exists. The 15 Dec weekly pass found 17 flagged ones shipped anyway, across 10 sessions. As of 20 Dec: 8 shipped knowingly, 4 marked false alarms, 5 with no recorded decision. | #2998 (17, 10 sessions); the 17 ids and the dated split go in a comment on #2998 (§8 hold grep run on them first), linked as a card |
| P6 | analysis post (4 lines) | What Claude did / What I decided / What I checked / Still unverified, on the small-biopsy mask: a tissue under 0.5% of the scan read as the whole slide, no error. | #3128, #3178 |
| P7 | text | The test-value check mutates the code and expects a test to fail. In [window] [x]% of its findings were false alarms. Still worth it? (Figure from the rollup rendered on posting day, as the console post.) | #2916, EFFECTIVENESS.md |
| P8 | text | The overnight fixer counted cancelled macOS jobs as failures and handed 24 bugs back to me. The guardrails need guardrails. | #3119 |
| P9 | text | Claude used to write "out of scope, left as is" in PR notes: 48 of 400 PRs. Nobody tracked them. Now each one is filed as an issue, and a hook blocks a note with no issue number. | #2967 |
| P5 | question, no data | About 28 times in two weeks I had to say "I meant the other one". Nothing checks that an agent understood which thing was meant. How do you catch that? | none public |

**Stage 3: only on a trigger.** Not planned in detail.

| Item | Cost (estimate, unverified) | Trigger |
|---|---|---|
| A per-window findings summary | the log is already public (`docs/ai-assist/EFFECTIVENESS.md`, `pixi run audit-rollup`, paths shown as `<path>`); missing is a window option, ~half a day | a post needs numbers for a window a reader can check |
| "How this is built and checked" page | exists: `docs/PROVENANCE.md`, the site's #built, `AGENT_RECORD.md`; link them | — |
| Script that drafts posts from repo state | ~1 day; risks a campaign voice | posting weekly for a month and drafting takes over 15 min |
| Site clips (D3, D4 wiring) | ~half a day once footage exists | a usable gate take |
| Open Graph metadata | done (#3156) | — |

## 8. Privacy and safety [v2: extended]

- Never on screen or in text: home path, username, hostname, a project uid other than `mjphFQ`
  and its images (public HuBMAP data), session id, token,
  `CLAUDE_CONFIG_DIR`, org, account or enterprise config.
- No other sessions, prompts, memory or CLAUDE.md the maintainer would not publish. Transcripts are
  paraphrased, never quoted, and never cited by session id.
- Data on screen: `mjphFQ` (public HuBMAP data, `user-docs/shots/fixtures.ts:40-46`) and, of the lab's data,
  only the T cell render already public as Fig. 1. "Our own microscopy data" in the bio means describing work on it, not showing it, until a
  dataset is cleared. Tester images need the tester's permission.
- **Security findings:** hold until fixed. In the findings log, grep the text for
  `vault|sandbox|deny list|scrub|leak|secret|token|any file|outside the project|traversal|arbitrary`
  (bare `key` matches almost everything); an item stays held unless its newest tag is `fixed_pre_commit` or the
  judge shows it `gone` or `fixed`. For issues, hold while open.
- Redact by blurring or cropping only the sensitive field; do not tidy the rest.
- Clips: frame by frame at 4×; screenshots zoomed. Check: the profile in tooltips is `demo`; captions match
  what happened; `ls -l user-docs/images/site/` is within budget.

## 9. What a tester needs (quiet track, kept from v1)

Named testers are asked directly, not through posts. The site's #test section (#3156) carries the ask.
1. Install: the one line on the site (`curl -LsSf …/install.sh | sh`; PowerShell `irm … | iex`). NVIDIA GPU
   or a Mac (`docs/INSTALL.md:11`).
2. AI is off by default (`app/src/ai/ai_switch.jl:21`); a shared workstation can lock it off
   (`app/src/config/shared_workstation.jl:28`). To reproduce a clip: Claude Code installed, Preferences →
   Kiwi → AI features, Kiwi → account → Log in, Kiwi → Chat → Start in terminal
   (`docs/ai-assist/OBSERVER-SETUP.md:8-40`). Needs a Claude account with Claude Code access.
3. Data: their own images through a recipe (`frontend/src/lib/guides/recipes.ts`); every step works without AI.

(2026-12-22: now planned in [`TUTORIAL_MOVIES_PLAN.md`](TUTORIAL_MOVIES_PLAN.md).)
A shareable example project is a separate problem: a crop of `2dR91B` around one follicle (`cropImage`),
segmented and clustered, exported as a `.ccbundle` on a release. About 100–300 MB (unverified); check
HuBMAP's terms for derived data first (unverified). No analytics: the release download count, repo Traffic
and issues are enough.

## 10. Risks and measures [v2]

| Risk | Measure |
|---|---|
| Read as proof the method works | the pinned status line; "not independently tested" on any tool post; agent results never presented as findings |
| Stale numbers | every number dated and sourced; recount before posting (§2, §3) |
| Overexposure: a hold item or private path slips out | §8 check before every post; hold list in §2 |
| Reflects badly on a collaborator or another tool | describe our own failures only; name another tool only to credit it |
| The blog crowds out the work | 15 min a post from captured material; no schedule, so a quiet week costs nothing |
| Openness invites scrutiny before the gate stamp exists | the site already says gates are not flagged (D1); the segment-again clip says so too |

**What counts:** replies from people describing their own setup, what the maintainer learns from them, and
testers who arrive on their own. Not follower counts, not tester targets.

**Removed from v1 [v2]:** the cadence table, the 5-tester target, the targeting list, the timed captions.
