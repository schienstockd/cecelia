# Posters — one look, one build, one page that holds them all

**Status:** P1 built (2026-12-22) on `feat/posters-p1`: the shell and poster 1, accepted by the maintainer. Posters 2–7 built (2026-12-22; 3, 6 and 7 come out with 0.2.15), and P3, the Posters page. Poster 8 built (2026-12-29) and poster 9 (2026-12-31); they come out with 0.2.16. Poster 9 shows a jump in red from *Track diagnostics* (#3630), so it depends on that. P4: posters A and B built (2026-12-23); A comes out with 0.2.15. Their older
versions and six mock-ups exist on the maintainer's machine (`~/Downloads/TMP/training-directions/`).
Poster 6 needed the Workbench rounds (#3234), merged.

## Goal

A3–A1 posters that show a person how to do something in Cecelia, made from real screens, all in one look,
collected on a public page that new ones join. Making the next poster should mean writing its content, not
rebuilding the layout, the screenshots and the arrows.

Prompted by the maintainer, 2026-12-22: settle the strategy first so it stays consistent, "because if that
works we could produce more posters going forward and have them all in one place".

## The collection

| # | Poster | What the reader is asking | State |
|---|---|---|---|
| 1 | Every page works the same way | How do I get around and run something? | built: `user-docs/posters/around.ts` |
| 2 | Find the cells, then follow them | Are the outlines and tracks right, and what do I change? | built: `user-docs/posters/find-follow.ts` |
| 3 | Which cells are these? | How do I gate, and when do I cluster? | built: `user-docs/posters/gating.ts`; out from 0.2.15 |
| 4 | Who lives next to whom? | What is a neighbour, a region, a contact? | built: `user-docs/posters/spatial.ts` |
| 5 | How do they behave? | Movement states or track clusters? | built: `user-docs/posters/behaviour.ts` |
| 6 | How does a question become a figure? | Workbench (working something through, discussion) or analysis board (the final figures)? | built: `user-docs/posters/workbench.ts`; out from 0.2.15 |
| 7 | What goes in the paper? | What does the board give me: figure, legend, methods, tables? | built: `user-docs/posters/paper.ts`; out from 0.2.15 |
| 8 | Did I miss something? | Is there something in my data I haven't thought of? | built: `user-docs/posters/leads.ts`; out from 0.2.16. A made-up study (`scripts/docshots/leads_study.jl`) checked by the app's own Find leads; Claude's part is scripted and the seed chosen (Decision 3) |
| 9 | Fix it by hand | How do I correct a cell or a track by hand, and which mistakes does tracking get over by itself? | built: `user-docs/posters/correct.ts`; out from 0.2.16 |
| A | One record in the middle | How do the parts of the app connect? | built: `user-docs/posters/overview.ts`; out from 0.2.15 |
| B | How is a change to Cecelia checked? | Who checks what Claude writes, and what happens to what they find? | built: `user-docs/posters/recital.ts`; under *How it is built* |

## What exists (read on `origin/main` 0a5f6eb7e)

| Piece | Where | What it gives this plan |
|---|---|---|
| Declared screenshots | `user-docs/shots/` (`spec.ts` `Shot`, `ShotSet`), `scripts/docshots/{capture,compose}.mjs`, `frontend/src/utils/docShots.test.ts` | Shots from an isolated instance at 2×, cropped to named anchors. The capture fails when an anchor is missing or a label changed. CI already checks that every `data-guide` id named by a set in `SHOT_SETS` exists in the app source |
| Fixture copies | `scripts/docshots/fixture.mjs`; `scripts/agent_eval/app_project.py` `build(results=True, gates=True)` | Images with segmentation, cell table (cluster columns included) and QC; gating, cluster and region populations, ROI sets and analysis boards with uids renamed. `fixture.mjs` uses only `--with-results`; the `gates` half has no flag in `app_project.py`'s own CLI. Run history comes with `--history` (`shown_run_log`), and a set's chains are made through the app. **Not copied:** Workbench. Image data is copied, not linked |
| Print to PDF | `scripts/docshots/pdf.mjs`; `.github/workflows/release.yml` | User-docs pages → A4 PDF through Chromium, never committed; each release ships them as `cecelia-manuals.zip`. The stamp is the version at **print** time |
| Public site | `site/index.html`, `.github/workflows/pages.yml` | One static page, published on push to `main`; images are copied in at publish time |
| Image rules | `python/cecelia/tests/test_repo_images_convention.py`, `cecelia/effectiveness/repo_images.py` | Images only in listed folders; `user-docs/images/` at most 350 kB a file, 2 MB in all |
| Help menu | `frontend/src/components/HelpMenu.vue` | *Learn* group, the in-app place for a link |
| Poster draft tooling (local, not in the repo) | `chapter-mocks/_src/` | Page shell, card helpers, an arrow layer that anchors to cards and reports a label on a card or off the page, an overflow check, stand-in drawings |

**What the booklets decision means here** (`docs/archive/BOOKLETS_PLAN.md`). D9 ended the booklets because each
reader had a better surface: the app, or a page on GitHub. A poster is read on a wall by someone not at a
computer, which neither serves. In a workshop the reader does have the app open; there a poster answers *which way
do I go*, on one sheet the trainer can point at, and the in-app guides answer *where do I click*. D8 is the harder objection: showcases were dropped because preparing honest
examples, "then recapturing as the app changes", costs too much. The answer here is that captures are declared and
rerun by script, a poster shows a few screens rather than a full walkthrough, and one that goes stale and is not worth
recapturing is taken off the page (Decision 10). The stop rule ends the build
if poster 1 is turned down twice, and limits the upkeep afterwards.

A post about a poster goes through the account and privacy checks in `DEMO_CLIPS_PLAN.md`; Decision 8 is the image clearance its §8 asks for, for posters. That plan also plans edits to `pages.yml` and `site/README.md`; whichever comes second rebases on the first.

## Decisions (2026-12-22; 1, 9 and 11–13 are the maintainer's answers, the rest proposed)

1. **Home: a Posters page on the project site**, `https://schienstockd.github.io/cecelia/posters/`, in two groups:
   **Using Cecelia** (1–9 and A) and **How it is built** (B). It explains the principles of both use and
   development. One tile per poster: a thumbnail, the question it answers, A1 and A3 PDF. Linked from the site's nav, from
   `user-docs/README.md`, and from the app's **Help → Learn → Posters**. Not a second help system: the in-app
   guides stay the place for step-by-step, and a poster may name a guide.
2. **Source in `user-docs/posters/`.** One content file per poster, one shared shell (`shell.ts`: type sizes,
   cards, arrows, header, footer strip). A poster file holds text, shot ids and its arrow list. No CSS in a poster file;
   a poster that needs a new element adds it to the shell.
3. **Real screens only, through the docshots engine.** Each poster has a `ShotSet`. Drawings are allowed for an
   idea (what a gate does, what "neighbour" means, how to read a kind of plot, a typical cell), and where no good screen exists (maintainer, 2026-12-22), in the shared strokes of `drawings.ts`. Never for app UI, and never presented as data: the footer names them. What a state in the app means may be drawn (poster 6's three verdicts, as the badge a judged round shows). Mock-ups
   may use stand-ins; a published poster may not. Poster B is not about the app and has no screens and no `ShotSet`: its terminal output is
   set as text, real, shortened and dated. Poster A's Claude Code card is a drawing of a terminal, which is not the app: the card and the footer say so.
   Poster 8's screens show a made-up study, as no lab result was one to teach with: allowed when the app itself computed what is shown, and the
   footer says what is made up, what was scripted, and that the study was picked for its outcome.
4. **No control is cut in half.** A shot shows the whole window, or is cropped so that every control in it is
   whole. The capture records the box of every visible button, input and tab, and whether its scroll container
   or panel clips it. Compose, which knows the final crop, then fails a poster shot when the crop edge passes through a
   control, when a clipped control lies inside the crop, or when a control named in `Shot.expect` (its `text`
   becomes optional) is not inside it. Posters show shots with `contain`, never `cover`.
5. **Topics are things a person tries to do**, worded as they would say them. Not how Cecelia works inside. B is the
   exception and sits under *How it is built*.
6. **Mock first, then build.** A new poster starts as a mock-up with stand-ins. The maintainer picks and corrects
   it before any capture.
7. **Only what the app does well.** Unreleased features are left out or marked *coming*; a feature marked
   Experimental in the app says so on the poster. Correcting outlines and tracks by hand was left off until the viewer's Edit mode; since then it is poster 9.
8. **Lab images may be shown** (maintainer, 2026-12-22: all images in the projects can be shown outside).
   Names of people, file paths and other projects' names stay out of every crop. Public data is credited in the
   footer from the source recorded on the image (`citation` / `doi` facts).
9. **PDFs and thumbnails are built when the site is published, not committed, and again for each release**, where the A3 and A1
   PDFs go into `cecelia-manuals.zip` beside the run sheet, so a facility can print them. Screens cannot be captured in CI
   (no lab data, no display for the viewer), so the crops are committed under `user-docs/posters/img/` with
   their own limits: 350 kB a file, 1 MB a poster. Raw captures stay local.
10. **Stale posters are visible.** The version the screens were captured at, and the newest `main` commit in that checkout, are committed beside the
    crops, and the PDF and tile print *that*, never the version at build time. A screen taken on `main` past a release says *after* that version. Poster A's were taken
    for 0.2.15 before its tag, with the version set by hand (the release waits for it), so they say 0.2.15; retake them if a shown part changes before the tag. Registering a poster's
    `ShotSet` in `SHOT_SETS` gives it the existing CI check on anchors. A changed screen that keeps its anchors is found by
    the next capture, not by CI. A stale poster is recaptured or taken off the page.
11. **Mostly for workshops**, with someone there to answer. A poster gives the choice and the next step and leaves the rest to the
    person beside the reader.
12. **Each poster has its own address** (`posters/<id>/`) with its picture as the link preview, so it can be shared in a Bluesky
    post. No posting schedule; the maintainer writes the posts.
13. **Posters 3 and 6 are captured last**, once gate overlays (PRs #3225, #3229) and the Workbench rounds (#3227 and its
    follow-ups on threads and kept figures) have merged. A poster that shows something no
    release has yet names the first version that ships it (`Poster.from`; 3, 6, 7 and A: `0.2.15`; 8 and 9: `0.2.16`; poster 7's Export menu looks different before it). It can merge any time: the site shows it once that
    version is released, and the release zip has it from that version on. That is for a poster about the new thing; one that only shows it in passing (poster 1's sidebar)
    says so in its footer. `from` holds the whole poster back, so do not retake a published one with something unreleased before that release.

## The look (the shell enforces it)

- A1 landscape, cream page, white cards, one lime highlight in the title. The title is a question or a plain claim.
- Smallest text that must be read: 27 px on the 3200 px page (about 7 mm on A1), 24 px inside a drawing. A3 is a handout, read in the hand.
- Colours come from `frontend/src/plots/palettes.json`: Okabe-Ito for made-up cell groups, the app's own population colours for its populations, states and clusters.
  Magnitudes in one hue; above/below chance in red/blue, as the app draws it. The shell does not check colours; look.
- An arrow says what happens next, in words. Cards that are alternatives join with a dotted *or*.
- Each poster about using the app ends with the green strip that starts **Check it on the image** (or **on the movie**, **on the figure**; poster 8, whose lead can't be settled on the image, **on new samples**).
- Where an arrow's colour means something its label does not say, the poster has a legend, top right (poster B: who acts; dashed is Claude changing code; poster A: dashed is AI, green Kiwi and rust Claude Code).
- No screen is used on two posters unless it is the point of both. The viewer window belongs to poster 1. Poster A's Workbench crop is one panel of poster 6's screen, as it stands for the Workbench in both.

## Phases

- **P1 — poster 1, end to end.** **Checkpoint: the maintainer looks at it printed or at full size.** Nothing else
  starts before that. It needs:
  - the shell and the arrow layer moved into the repo;
  - the existing fixture route (`--with-results`, gates rebuilt with `fromSource`, tracks adopted), plus the two things
    poster 1 needs that it lacks: a chain template and run history (`shown_run_log`). Run entries are
    copied without any field that names a person or machine, and without their gate uids: the app then matches a gate by
    path and hash, so a gate unchanged since the run is not called stale. A gate edited on the source after the run
    is rebuilt as it is now, and the app calls the run's results stale, as it does on the source. List in the
    fixture every gate a copied run read: the app reports an unlisted one as removed. The chain is saved afresh through the app, so it
    carries no one's name. The Workbench conversation and the analysis board of posters 6 and 7 are
    in the fixture too (`tcell-board.ts`), made through the app's routes: Claude's parts are marked as Claude's. Its three pictures and
    its answers are committed, not measured again, so a retake does not renew them (`tcell-board.ts` says when to redraw);
  - image data copied, not linked: linking would need the lab projects mounted read-only for the instance (a pixel-size
    edit rewrites the store's metadata), and poster 1's four movies are 14 GB, deleted once the shots are taken
    and copied again by `doc-fixture` for the next retake (machine time, outside the one-hour limit below);
  - the crop checks of Decision 4;
  - an image folder per shot set: `compose.mjs`, `images.json`, `docShots.test.ts` and `IMAGE_DIRS`
    (`repo_images.py`) all assume `user-docs/images/`.
- **P2 — the other five, in parallel** (2, 4 and 5 after the checkpoint; 3 and 6 last, Decision 13). One agent per poster, each owning only its content file and its shot
  set. The instance is shared, so one capture runs at a time and each shot starts in a fresh browser context;
  shell changes go through the lead session. The lead looks at every poster at full size before the maintainer does.
- **P3 — the Posters page.** Built (2026-12-22): `scripts/docshots/site.mjs`, `user-docs/posters/{page,release}.ts`, `site/README.md`. Site page and one page per poster with its link preview, PDF and thumbnail build in `pages.yml`, the
  same PDFs in `release.yml`'s manuals zip, `user-docs/posters/**` and the shell added to the paths that republish the site, links from the site, the user docs
  and the Help menu. Above the posters it shows short movies made elsewhere (`user-docs/movies/`: file, still, credit, and which posters cover the same steps).
- **P4 — A and B move in**, redrawn in the shell. A is built (2026-12-23): its screens are
  tight crops of the T cell project (`shots/poster-overview.ts`), one per part of the app. A part whose screen would be too small to read has none
  (Blackboard, Lab log, Notebooks, custom modules; Claude Code is a drawing). The shell got nested boxes (`nest`), a framed group and `Arrow.labelOn`. B is built (2026-12-23): `Poster.group`
  puts it under *How it is built*, and the shell got what it lacked (arrow legend, dashed arrows, loops above and below, terminal
  text, rows, bars and numbers in a card). It has no screens, so `Poster.asOf`, the day its text was
  checked, dates it instead of a capture (Decision 10); its footer gives the frame's and the counts' own dates. It is redone by hand
  (the head of `recital.ts` says from what), at each release (`docs/RELEASING.md`).

P3 can ship with whichever posters are done. The page also gets a group of short movies above the posters
(maintainer, 2026-12-22): [`TUTORIAL_MOVIES_PLAN.md`](TUTORIAL_MOVIES_PLAN.md) → Decision 4.

### What an agent gets in P2

The mock-up, the list of cards that become screens (agreed with the maintainer before the agents start), the shell, poster 1 as the worked example, this plan, and the list of facts already checked against
the app for its topic. It returns the poster, the shots it could not get, and every claim it could not verify in the
code or on screen. It does not change the mock-up's story; a disagreement goes back to the lead.

## Stop rule

P1 is the test, and it can fail in two ways:

- **The shell fails:** poster 1 needs its own layout code outside the shell. Fix the shell and redo poster 1. After two
  rounds, drop the shell: finished posters stay hand-made, their PDFs go out with a release, and the Posters page
  links to those.
- **The poster fails:** the layout holds, but the maintainer would not hang it. That is content or screens; go back to
  the mock-up. It says nothing about the shell. If poster 1 is turned down twice, 2–6 are not built.

**The cost limit (D8).** Posters 1, 6, 7, 8 and A are mostly app screens and go out of date fastest; 2–5 are mostly about choosing a
method, and 9 has one screen, which it needs. No poster waits for this test; it decides what is kept up afterwards. Which cards become screens and which stay drawings is
agreed with the maintainer per poster, before capture. Before the first release tag after poster 1
is accepted, its shots are rerun (a step in `docs/RELEASING.md`, added in P1 and repeated at every release: a poster found stale is left out of that release's zip). If the release changed nothing inside them, the test moves to the next
one. If repairing the shots takes more than one hour of session time, or any of the maintainer's beyond looking at
the result, posters 1, 6, 7, 8 and A are cut down to fewer screens, and
in 2–5 a screen that breaks is not repaired: a plot that explains how to read something may become a drawing, and any other card is
dropped (the exception to Decision 10).

## Where they get used

Prompted by a Gemini review the maintainer shared (2026-12-22). Workshops are the main use (Decision 11); the rest are ideas.

- **Workshops:** A3 copies of 1–5 and 9 beside the keyboard; A on the wall for "pick one box, follow its arrows".
- **From the page it is about:** a link to the poster in the Gate, Spatial and Behaviour pages' existing guides. Not a
  pop-up on first open: that would be one more thing in the way. A guide step has no link field today (`lib/guides/types.ts`), so this needs a small change.
- **Talks and papers:** A as the overview figure. B explains how Cecelia is developed.
- **Later, if the posters are used:** cards on the Posters page that link to the matching guide.

Also suggested there and left out: a demo project with a one-page checklist, and turning the green strips into in-app checks. Both are
features of their own. The segmentation and tracking poster it asks for is poster 2; the automated captures are P1.

## Not in this plan

Slides, new movies (the page shows the ones it is given), translations, a printed booklet, posters for a single lab's workflow.
