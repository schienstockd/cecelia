# Demo clips and outreach: three co-driving clips, the site as the hub, Bluesky

**Status:** planning (2026-12-19), branch `docs/demo-clips-plan`. Nothing recorded or posted.
Brief: [`../archive/DEMO_CLIPS_PROMPT.md`](../archive/DEMO_CLIPS_PROMPT.md).

## Summary

1. Clips 1 (cluster populations) and 2 (gate with a correction) are backed by built code (#2294, #2297, #1856,
   `52ea3c96c`) and can be recorded on the HuBMAP intestine project once a dry take passes.
2. Clip 3 does not match the site: after re-segmenting, cluster and spatial runs are flagged stale (#2051,
   #2098), but a gate is not. The site says it is (`site/index.html:491`); D1: fix the wording, the stamp waits.
3. The T cell time-lapse cannot carry clips 1–3 (no CD8 channel, 27-min segmentation, lab data). It stays as Fig. 1.
4. AI is off in a fresh install (`app/src/ai/ai_switch.jl:21`). A viewer needs three steps and a Claude account.
5. Outreach: OG card, a tester CTA and a tester issue form on the site, then about 2 Bluesky posts a week for
   6 weeks. The target is 5 testers who finish a run.

## Goal

Recruit the first 5–10 testers. Clips show what a post alone cannot: Claude proposes, the maintainer decides,
and the record shows who did what. Channels: `site/index.html` and the maintainer's own Bluesky account only.

## Decisions

- D1. **Decided (2026-12-19):** change the site's "gates … get flagged" claim (`site/index.html:491`, `:708`, `:733`,
  `:735`, `:739-742`, `:758`, `:773`) in the site PR; the gate-drawn-on-segmentation stamp waits. Clip 3 shows stale *runs* only. See
  *Clip check → 3*.
- D2. **Decided (2026-12-19):** record on `mjphFQ` itself, no copy. It is also the source of the
  `HUBMAP_INTESTINE` docshots fixture (`user-docs/shots/fixtures.ts:45-50`), which rebuilds its 11 cluster
  populations by name for the README lens shot. So: back up `mjphFQ` before the first take and restore it
  after recording; never rename one of those 11 (clip 1 renames a population Claude made on `tissues_af`,
  not one of them).
- D3. Hero clip = clip 1. README = a poster still of clip 1 linking to the site, outside the generated
  `docshots` block (a GIF would break the image caps, see D4).
- D4. Where the clip files live. The pre-push hook checks every branch push: it refuses a video outside
  `IMAGE_DIRS` and any file over 2 MiB, unless a person clears the path for that push with
  `CECELIA_PUSH_ALLOW` (`scripts/pre_push_check.py:23-24`, `:76-91`). Videos are not in `IMAGE_EXTS`, so
  the CI image test and its 2 MB total skip them (`python/cecelia/effectiveness/repo_images.py:12`).
  Options: (a) clips in `user-docs/images/site/` at ≤ 2 MiB each, copied by `pages.yml` to `_site/assets/site/`:
  no code change, the cost is history size in a public repo; (b) an asset branch: still needs
  `CECELIA_PUSH_ALLOW`, plus a fetch step and trigger in `pages.yml` (it checks out and triggers on `main`
  only, `.github/workflows/pages.yml:7-8`, `:33`). Recommended: (a), with the §3 budget held to 2 MiB.
  Posters and the OG card go in `user-docs/images/site/` too, ≤ 120 kB each: the folder's images total
  about 1.14 MB today, so the 2 MB image total leaves about 860 kB. That cap exists to catch doc-screenshot
  growth (`test_repo_images_convention.py:13-16`); site images use up the same room, so raise it on purpose
  in the same PR rather than filling it.
  A subfolder, because `docShots.test.ts:22` fails on any top-level `user-docs/images/*.{png,jpg}` that no
  shot set composes; `image_allowed` and the size test still cover the subfolder.

## 1. Clip check against the code

Data. Both Fig. 1 projects exist locally: HuBMAP intestine `mjphFQ` / image `2dR91B` and T cells `RFtn9f` /
`TKufLV` (`user-docs/shots/fixtures.ts:29-50`). `2dR91B`: 60 channels including CD3, CD4, CD8 and CD45
(`ccid.json` `imChannelNames`), 171,845 cells (`tasks/segment_counts.json`). Its run log: `segment.cellposeMeasure`
with `cellDiameter: 10` (10 min), `clustPops.cluster` runs `tissues` (res 0.8, 1 h 36 min), `lymphoid_mixed`,
and `tissues_af` (59 AF-corrected markers, res 1.2, 2 h 19 min). The 11 cluster populations already there
(✦, Claude-made) are on `tissues`. **`tissues_af` has none, so clip 1 can use it without deleting anything.**
`TKufLV`: channels AF, P14-ubiTom, gBT-uGFP, OTI-CTV, no CD8 marker, and segmentation took 27 min. All three
subsets are CD8 TCR-transgenic lines, so "find the CD8 T cells" means nothing on it. Its gates and track
clusters already exist. It could carry a behaviour variant of clip 1 (Claude-named track clusters as
ribbons) later. The `doc-fixture` copy (`scripts/agent_eval/app_project.py:112-117`) does not fit here: it
copies no run log and no gates, so staleness (clip 3) and cluster profiles have nothing to read. Record on
`mjphFQ` itself (D2).

### Clip 1: clusters become a population and light up on the tissue (lead)

| Step | Code | Rating | Needs |
|---|---|---|---|
| Leiden clusters + UMAP on the cluster page | `app/src/tasks/clustPops/cluster.json:62` (`createUmap`); run `tissues_af` exists | ready | open `/cluster` with run `tissues_af` |
| Claude reads the marker profiles | `get_cluster_summary` → `profiles` (z per feature per cluster), `mcp/cecelia_mcp/server.py:1071-1100` | ready | one prompt |
| Claude names likely types and writes them as ✦ populations | `add_cluster_pops` → `POST /api/gating/pop/add-cluster-pops`, `ef3f89ccd` (#2294); guidance says "propose, never assert" (`server.py:1098`) | fragile | dry take first. The #2294 commit lists "not seen in the app" as reservation 1, but the 11 ✦ populations on `tissues` show the route worked on this image |
| The maintainer keeps one (renames it) | GUI rename stamps `updatedBy`; tooltip "Proposed by Claude · edited by …" (`frontend/src/utils/authorStamp.ts:45-55`, `52ea3c96c`) | ready | — |
| It lights up on the tissue | viewer colours masks by population (`maskColour: 'pops'`, `user-docs/shots/readme.ts`); tree pushed live over `gating:pop-tree` (`api/src/gating_api.jl:336`, `frontend/src/stores/gating.ts:569`) | fragile | the viewer recolouring without a reload is unverified |
| The record shows it came from cluster X | cluster mode lists the population as ticked cluster IDs (`frontend/src/components/canvas/PopulationManager.vue:253`); ✦ badge `:882` | ready | — |

There is **no accept step**. A ✦ population is written straight away, and the person keeps, edits or deletes
it (`docs/POPULATION.md:181-207`). In the clip, "accepts" means the maintainer renames it, which makes it theirs.

### Clip 2: gating, with a correction

| Step | Code | Rating | Needs |
|---|---|---|---|
| "find the CD8 T cells" → Claude reads the axes | `gate_plot`, `gate_histogram`, `gate_stats` (`mcp/cecelia_mcp/gating_views.py`, `582852ae2` in #1856) | ready | `af_CD3`, `af_CD8` under `qc` on `2dR91B` |
| Claude previews before writing | `dryRun` on every write; `gate_examples` crops just inside/outside the edge (#1856) | ready, **not visible to the viewer** | a dry run shows only in the terminal (counts), not in the GUI |
| Claude writes a ✦ gate | `add_gate` → `/pop/add-gate`, appears live (`gating:pop-tree`) | ready | — |
| The maintainer moves its edge | GUI edit stamps `updatedBy` (`52ea3c96c`) | ready | — |
| The record: who proposed, who changed it | ✦ tooltip "Proposed by Claude · edited by <profile>" (`authorStamp.ts:54`); every change in `gating/<vn>.history.jsonl` with its author (`docs/POPULATION.md:150-158`) | ready (tooltip); history has **no UI** (`POPULATION.md:171`) | — |
| Claude can no longer move it | `set-own-gate` → 403 `not_claude_made` once a person edited it (`52ea3c96c`) | ready | optional end beat: ask Claude to nudge it and show the refusal |

Lead correction: "a rejected gate was never applied" cannot be shown in the GUI. A rejected dry run leaves no
trace on screen, and the co-drive record counts it as a look (`582852ae2`, `pixi run codrive-record`), which is
a maintainer-side script. Show the edit and the tooltip, plus the refusal if it reads well.
Honesty rule: do not tell Claude to make a mistake. Record the real ask. Clip 2 needs a take in which the
maintainer actually changes the gate, for a reason the maintainer states in the caption (for example, CD8-dim
intraepithelial cells). If every take is right, use the reserve clip below and do not stage an error.

### Clip 3: segment again, and the record flags what depends on it

| Step | Code | Rating | Needs |
|---|---|---|---|
| The maintainer re-segments with `cellDiameter` 14 (was 10) | Segment page; the autonomous server refuses a run that replaces an output, so the person runs it | slow | about 10 min on `2dR91B` (run log), cut in the edit |
| Runs made from the old cells are flagged | `stale_outputs_for` (`app/src/correction_staleness.jl:292`, `fcbddd1ab` #2051) → image table QC dot + Run panel note (`frontend/src/lib/staleOutputs.ts`, `4365fbe1f` #2098); text "Stale: … was re-run" (`staleOutputs.ts:63`) | ready | — |
| Claude lists what is out of date | `get_analysis_lineage` carries `stale` per image (#2051) | ready | one prompt |
| The gate is flagged | **not built.** A gate does not record which segmentation it was drawn on (`docs/POPULATION.md:178`). Gating QC flags a gate only when it comes out empty or as a cohort outlier, and only after "Check cohort consistency" (`app/src/qc_gating.jl:1-17`) | not ready | D1 |
| Cluster populations flagged | the stale icon fires on a *re-clustering* (`runAt`, #2294), not on a re-segmentation; the cell table is rewritten, so the cluster populations probably empty (unverified) | fragile | — |
| "Old masks kept" (site, `:735`) | contradicted: `cells` is overwritten in place (`POPULATION.md:174-176`) | site claim wrong | D1, same fix |

**Swap rule.** Per D1, clip 3 shows only stale runs and drops "gates get flagged". If it still
reads weak (a dot changing colour), use the reserve clip. Reserve: *Claude adds a comparison to the Workbench*.
It calls `add_to_canvas` (`mcp/cecelia_mcp/server.py:751`, `040ae5f5f` #3077; the brief's `add_to_workbench` is
now this tool), the plot appears on the person's canvas, the person sends it to a board (#3083), and the
board names its source. Fast and visual. See `docs/todo/WORKBENCH_PLAN.md`.

## 2. Clip cards

All clips: project `mjphFQ`, image `2dR91B`, light
theme, AI on, and a Claude Code session already paired (started before recording, see §4).
Every caption says what Claude did and what the maintainer decided. A cut is marked by a caption.

**Clip 1 · "Claude names the clusters. I decide which name stays."** 30–35 s. End frame: the follicles lit up,
with the ✦ tooltip "Proposed by Claude · edited by …".

| t (s) | Shot | Caption |
|---|---|---|
| 0–4 | cluster page: UMAP + heatmap, run `tissues_af` | 35 clusters, 59 markers, no names yet |
| 4–10 | terminal: "group these clusters into cell types, with names not already in the tree" | I ask Claude to group the clusters |
| 10–17 | terminal reply, then ✦ rows appear in the population manager | Claude reads the marker profiles and proposes 11 groups (✦) [cut: 40 s of reading] |
| 17–24 | maintainer renames Claude's B-cell group to "B follicle" | I check CD20 and keep one, under my own name |
| 24–31 | viewer: masks coloured by population, follicles light up | It lights up on the tissue |
| 31–35 | tooltip + ticked cluster IDs | The record: Claude proposed it from clusters 7 and 12, and I edited it |

The cluster IDs and the group count above are placeholders. Take them from the take.

**Clip 2 · "Claude drew the CD8 gate. I moved it."** 30–40 s. End frame: the edited gate, the tooltip, and the
refusal line in the terminal (optional).

| t | Shot | Caption |
|---|---|---|
| 0–5 | gating page, `qc` parent, af_CD3 × af_CD8 | I ask Claude for the CD8 T cells |
| 5–14 | terminal: Claude checks the plot and the edge cells, then writes a ✦ gate | Claude reads the plot, checks cells at the edge and proposes a gate (✦) [cut] |
| 14–24 | maintainer drags the lower edge | Too loose: it takes in CD8-dim cells. I tighten it (the real reason, from the take) |
| 24–32 | hover the ✦ | The record: proposed by Claude, edited by me |
| 32–38 | terminal: "nudge it back" → refused | Claude can't move a gate I've changed |

**Clip 3 · "Segment again, and the record says what is out of date."** 30–40 s, after the site wording fix (D1); restore `mjphFQ` after it (D2).

| t | Shot | Caption |
|---|---|---|
| 0–6 | Segment page, diameter 10 → 14 µm, Run | I segment again with a bigger diameter |
| 6–10 | progress bar → done | [cut: 10 min] |
| 10–20 | image table: the QC dot turns amber; hover shows the stale clustering | The clusters were made from the old cells, and the record flags them |
| 20–32 | terminal: "what is out of date?" → list | Claude reads the record and lists what to re-run. Re-running is my call |

## 3. Placement

- **Hero** (`site/index.html:386-393`): put clip 1 in the right column in place of the two stills, as a
  10–15 s loop (the rename → light-up stretch) with the clip's last frame as poster. Fig. 1 moves to just
  below the hero, unchanged, so its HuBMAP citation stays.
- **Sidekicks** (`#sidekicks`, `:514-545`): clip 2 under the Claude Code card. Add clip 3, or the
  Workbench reserve, as a second clip. Both below the fold.
- **Record** (`#record`, `:440-497`): keeps its interactive demo. Clip 3, once the site wording is fixed (D1), sits under it
  as "the same thing in the app".
- **README**: clip 1's poster (≤ 120 kB, `user-docs/images/site/`) linking to the site's hero, under the
  docshots block. That block is generated and test-enforced (`README.md:19-21`), so the still goes outside it.
- **Pages wiring**: `.github/workflows/pages.yml` copies only listed assets and deploys only when a listed
  path changes (`:9-14`, `:36-39`). Add `mkdir -p _site/assets/site` plus a copy of `user-docs/images/site/`,
  add that folder to `on.push.paths`, and update `site/README.md` (its asset list and local-preview step).

Markup (below-fold clips; the hero drops `loading`/`preload="none"` and uses `preload="metadata"`):

```html
<video autoplay muted loop playsinline preload="none" poster="assets/site/clip2.jpg" width="1280" height="720"
       aria-describedby="clip2-text">
  <source src="assets/site/clip2.webm" type="video/webm"><source src="assets/site/clip2.mp4" type="video/mp4">
</video>
<p id="clip2-text" class="figcap">Claude proposed a CD8 gate (✦). I tightened it. The record shows both.</p>
```

Start below-fold clips with an IntersectionObserver (play only in view), and respect
`prefers-reduced-motion` (no autoplay, poster only). Budget: hero loop ≤ 1.5 MB, each clip ≤ 2 MiB (the push cap, D4)
(720p H.264, about 30 s), posters ≤ 120 KB, everything the page loads before scrolling ≤ 3 MB. Captions are
burned in, the `<p>` is the text fallback, and an optional `<track kind="captions">` VTT helps search and
screen readers.

## 4. Recording (kept light)

- **Instance**: a dev instance on slot ≥ 1 with its own config dir, never slot 0, pointed at the projects dir holding `mjphFQ`.
  Profile named `demo` (it shows in "edited by …"). AI on through Preferences → Kiwi → AI features.
- **Window**: OBS canvas 1920×1080. Browser 1280×1080 on the left, browser zoom 100%, app light theme.
  Terminal 640×1080 on the right, light theme, 16 pt font, prompt `$ `.
  `wmctrl -r <title> -e 0,0,0,1280,1080` pins each window.
- **Claude Code**: start the session *before* recording. The "Start in terminal" line contains
  `CLAUDE_CONFIG_DIR=<profile dir>`, a home path (`app/src/ai/agent_runner.jl:564-577`). Hide the status
  line and anything that shows cost, account or cwd. Use a fresh session per clip, so the only text on
  screen is the clip's own ask.
- **OBS**: 30 fps, x264 CRF 18 (or NVENC CQP 18), MKV with remux to MP4, no audio track.
- **Takes**: record the whole exchange, cut in the edit. Re-record a clip only when it looks wrong
  (outdated UI or a bug on screen). No scripted takes, no per-release re-recording.

```bash
ffmpeg -ss 4 -to 58 -i raw.mkv -c:v libx264 -crf 16 -an trim.mp4                  # trim (re-encode: exact cuts)
ffmpeg -i trim.mp4 -vf "select='not(between(t,12,52))',setpts=N/FRAME_RATE/TB" -an cut.mp4   # drop a wait
ffmpeg -i cut.mp4 -vf "scale=1280:-2,subtitles=clip1.srt:force_style='FontName=DejaVu Sans,FontSize=22,\
BorderStyle=3,Outline=1,Shadow=0,MarginV=28'" -c:v libx264 -crf 24 -preset slow -profile:v high \
  -pix_fmt yuv420p -movflags +faststart -an clip1.mp4                                 # captions + web MP4
ffmpeg -i clip1.mp4 -c:v libvpx-vp9 -crf 36 -b:v 0 -an clip1.webm                    # optional WebM
ffmpeg -ss 17 -to 31 -i clip1.mp4 -c copy hero.mp4                                    # hero loop
ffmpeg -sseof -1 -i clip1.mp4 -frames:v 1 -q:v 3 clip1.jpg                          # poster: last frame
```

**Pre-publish check** (every clip and poster, frame by frame at 4× speed):
- no home path, username, hostname, project uid, session id, token or `CLAUDE_CONFIG_DIR` visible
- no prompt on screen other than the clip's own ask: no CLAUDE.md, memory or other sessions
- no lab data other than the two Fig. 1 projects; the HuBMAP citation is on the page beside the clip
- the profile name in the tooltip is `demo`
- the captions match what happened (cluster IDs, counts)
- `ls -l user-docs/images/site/` is within budget

## 5. Prerequisites, ranked by impact on the clips

1. **D1: the site's gate-flagging claim** (`site/index.html:491`, `:735`, `:739-742`, `:758`, `:773`). Clip 3 would
   contradict it, and "old masks are kept" (`:735`) is wrong for label sets. Fixed in the site PR (D1),
   including the demo's gate row and its note (`:708`, `:733`).
2. **Dry take of clips 1 and 2.** Clip 1's prompt asks Claude for names that do not clash with the 11
   fixture populations: all cluster populations share one tree, and `add-cluster-pops` refuses the whole
   write on one taken name (409, `api/src/gating_api.jl:1931-1935`). It also checks that `add_cluster_pops` and `add_gate` show up live
   in the population manager and the viewer, and that the viewer recolours without a reload (unverified).
3. **Claude latency.** A turn takes tens of seconds (not measured for these prompts). Mark cuts in the
   captions; never speed them up unmarked.
4. **The site says "turn it on in Settings"** (`:542`). The toggle is in Preferences → Kiwi
   (`frontend/src/components/PreferencesModal.vue:494-501`). Fix the word.
5. **No history UI for gates** (`POPULATION.md:171`). "Who changed it" is the tooltip only. Acceptable, but
   say "the tooltip" in captions, not "the history".

## 6. What a tester needs after watching

1. Install: the one line on the site (`site/index.html:668-672`):
   `curl -LsSf https://raw.githubusercontent.com/schienstockd/cecelia/main/install.sh | sh`
   (PowerShell `irm … | iex` on Windows). NVIDIA GPU or a Mac (`docs/INSTALL.md:11`).
2. AI is **off by default**: `AI_PROFILE_DEFAULT = Ref(false)` (`app/src/ai/ai_switch.jl:21`), and a shared
   workstation can lock it off too (`app/src/config/shared_workstation.jl:28`). To reproduce a clip:
   install Claude Code. Then, in Cecelia: Preferences → Kiwi → **AI features** on (an opt-in dialog,
   `AiOptInDialog.vue`); Kiwi → account → **Log in**; Kiwi → Chat → **Start in terminal**
   (`docs/ai-assist/OBSERVER-SETUP.md:8-40`). This needs a Claude account with Claude Code access.
3. Data: their own images, through a recipe (`frontend/src/lib/guides/recipes.ts`: few-marker,
   multiplex, intravital, live structures, in vitro migration). Without AI, every step still works.

**A shareable example project is a separate problem.** The clip data is a 2.5 GB, 60-channel section and the
T cell movie is lab data. Smallest useful example: a crop of `2dR91B` around one follicle (`cropImage`,
`app/src/tasks/editImages/cropImage.jl`), segmented and clustered on the crop, exported as a `.ccbundle` and
attached to a release. Size about 100–300 MB (unverified). Check HuBMAP's terms for redistributing
derived data first (unverified).

## 7. The site as the hub

Each post links to one place: the page, a section anchor, or the tester form. Never a list of links.

- **CTA** "Help test it: 30 minutes, one recipe, your own image". A new `#test` section after `#install`,
  plus a hero button. A failure goes to the existing `bug_report.yml` (it already has version, OS,
  install method and logs, and `report_issue` prefills it). A short new `tester_report.yml` only for what
  the bug form cannot hold: a finished run, the recipe used, AI on/off, "where did you get stuck?".
- **What a record export gives us.** The run log gives the exact settings, version and inputs of the run
  that failed. The `report_issue` draft (#2313, `d4453e98b`) already attaches version, OS, params and log
  tail, with paths redacted, and never posts. Ask testers who use AI to let Claude draft the report. A
  full project `.ccbundle` carries pixels, so do not ask for it.
- **Open Graph** (none yet; `site/index.html:3-9` has only `description`): `og:title` "Cecelia: image
  analysis you can hand off and still check", `og:description` (one line plus "Not yet independently
  tested."), `og:image` absolute URL to `assets/site/og-card.jpg` (1200×630, the clip 1 end frame with the
  title), `og:type` website, `twitter:card` summary_large_image. Check with Bluesky's composer preview.
- **Analytics: none.** Pages is static, and a tracker would cost trust with the people we are asking. Use
  what GitHub already counts: the `cecelia.tar.gz` download count on releases (`install.sh:140`; it also
  counts updates), repo Traffic (14 days), and tester-form issues.

## 8. Bluesky

One account, the maintainer's own. The R/Shiny announcement got no takers, so each post asks a named group
for a small task. Pin the tester call; re-pin when a progress post lands. **Image-first (decided
2026-12-19):** every post leads with a still or a clip frame of real data and keeps the text to the lines
below; the `[image: …]` tag names what each carries. Not copied from feeds like napari's: volume, event
photos, holiday posts (they need a team and a community).

**Tool clip posts**
> Claude grouped 35 clusters of a human intestine section into cell types and marked each ✦. I kept one,
> renamed it, and it lit up on the tissue. The record says Claude proposed it from which clusters, and that I
> edited it. 30 s, no sound needed. [link → #sidekicks] [image: clip 1, the follicles lit up]

> I asked Claude for the CD8 T cells. Its gate took in CD8-dim cells, so I tightened it. Now it says
> "proposed by Claude, edited by me", and Claude can't move it back. [link → #sidekicks] [image: clip 2, the edited ✦ gate on CD3 × CD8]

**Workflow posts**
> How I check analysis code Claude wrote: every number is tied to the run that made it, and I look at the
> cells, not the summary. Last month a gate Claude drew looked right on the plot and was wrong at the edge.
> I caught it on crops of the edge cells. How do you verify AI-written analysis code? [link → #built]
> [image: the `gate_examples` edge-cell crops from that gate]

> Cecelia is almost entirely Claude-written. Tests didn't catch the bugs that mattered; looking at real
> images did. Each fix records what I saw. What's your check before you trust an agent's pipeline? [→ #built]
> [image: a cell overlay where the fix was seen]

(Swap in the real correction story; the edge-cells one is an example, not a claim.)

**Tester calls**
> Looking for 5 people with their own microscopy data: run one recipe in Cecelia on one image, 30 minutes,
> then tell me where you got stuck. Linux, Windows or Mac with a GPU. Not yet independently tested, which is
> the point. [link → tester form] [image: Fig. 1 left, the lens on the intestine]

> Facility staff: I'd like one install report from a machine I've never touched. One line to install, no
> admin rights. If it breaks, the report is what I need. [link → #test] [image: the site's install block]

**Progress posts (credited, with permission)**
> Thanks to a tester for the first outside install report. It failed on <X>. Fixed in <version>. 1 of 5. [image: the fixed step]

> 3 testers have finished a run. What they changed: <two concrete fixes>. Two places left. [link → form] [image: a tester's result, with permission]

**Picture of the week (optional, no ask).** One image (a render, an overlay or a track plot) and one line.
**Release post.** One screenshot of what changed, reusing the release's What's new shot
(`FEATURE_CARDS[].shot`, `frontend/src/lib/whatsNew.ts:86`). **Tester images.** Once testers have finished
runs, repost their images with permission. **Blocker:** picture of the week and the release post wait on
"are fixtures publishable?" (open in `docs/archive/GUIDES_SHOWCASES_PLAN.md` §6); today's What's new shot
renders the spleen fixture (`user-docs/shots/in-app.ts:22-23`). Until then the clearly safe source is the
HuBMAP project `mjphFQ`, plus the T cell render already public as Fig. 1 right (that image only, not the
rest of `RFtn9f`); tester images need the tester's own permission.

**Cadence (6 weeks, about 2 a week)**

| Week | Posts | Trigger to move on |
|---|---|---|
| 0 | none: site CTA, form, OG card, clips 1–2 live | install passes on one clean machine outside the lab |
| 1 | clip 1; workflow post 1 | — |
| 2 | tester call 1 (pinned); clip 2 | — |
| 3 | workflow post 2; replies only | first tester report in |
| 4 | progress 1; tester call 2 (facilities) | the first reports' install problems fixed |
| 5 | clip 3 or Workbench reserve; progress 2 | ≥ 3 runs finished |
| 6 | progress 3; review against the targets | go wider only after 5–10 testers |

**Targeting.** Follow, reply to and tag kinds of accounts, not names from memory: imaging-facility heads and
staff; developers of segmentation, tracking and viewer tools; people posting about AI-assisted analysis code;
labs posting multiplex or intravital images. Find them in Bluesky search ("bioimage analysis", "imaging
facility", "multiplex imaging", "intravital"), in microscopy feeds and starter packs, and among the people who
reply to those posts. Reply with substance first. Tag at most 1–2 people per post, and only when the task fits them.

**Revisit at week 3** if no tester call has been taken up (only then consider surveying other projects' feeds).

**Success (6 weeks).** 5 testers finish a run (target). Also count: install failures reported, issues
opened through the tester form, and replies to the workflow posts. Followers do not count.

**Risks.** Overclaiming: every tool post or its reply says "not yet independently tested", as the site does
(`site/index.html:383`). Private data or prompts on screen: the §4 check. Going broad before the first 5–10
testers have found the install problems. Clip 3 contradicting the site (D1).

**What delays posting.** The install fails on a clean machine; a clip shows a bug or an outdated UI; the
site wording fix (D1) is not merged (delays clip 3 only); the tester form or OG card is not live.
