# Tutorial movies — a short movie, the data in it, one place to find both

**Status:** in progress (2026-12-22) · branch `docs/tutorial-movies-plan`. Both movies are final and may go public; both
example projects are packed on the maintainer's machine. Left: the page (P1) and the two Zenodo records (P4). Nothing is published.
Depends on: branch `feat/posters-p2` (worktree `cecelia-posters-p2`) for the Posters page (`POSTERS_PLAN.md` P3, not built).

## Goal

Someone new sees, in about 20 seconds, what they would do in Cecelia and how little time it takes. Then they
download the same data and do it themselves. One movie per kind of data, all in one place, each next to its poster.

Prompted by the maintainer, 2026-12-22: a small ready-to-go tutorial like the previous R version had, with "a small
20 s clip to show: here is the data, here is what you can do, and it doesn't take long"; then "something similar for
the multiplex", with "a parked plan and a spot for these movies".

## The collection

| Movie | Data | Steps shown | Ends on | State |
|---|---|---|---|---|
| **T cells** (`tcell`) | Three cropped two-photon movies of naive T cells, plus a raw one to try | steady the movie, find cells, draw gates, track | *Check their behaviour* | 28 s, final |
| **Multiplex** (`multiplex`) | One crop of the public HuBMAP intestine section, 60 markers | find cells, group by markers, name the groups, find regions | *Check who lives where* | 36 s, final |

The T cell movie's point is that naive T cells move roughly alike. It does not end on a difference, and neither
movie states a conclusion.

## How this differs from the plans next to it

- [`DEMO_CLIPS_PLAN.md`](DEMO_CLIPS_PLAN.md) films real sessions for the blog, to show the checking. These are staged
  walk-throughs for learners. It dropped a cluster-populations clip (its D5); the multiplex movie here is not that
  clip: no agent is in it. Shared: its file limits (D4) and its privacy checks (§8), except that the T cell example is lab data
  and needs the clearance in Decision 7. Its §9 leaves "a shareable example project" open; this plan takes it over.
- [`POSTERS_PLAN.md`](POSTERS_PLAN.md) lists video as not in its scope. A poster gives the choice between methods; a
  movie shows one path through. They share a page, not a build.

## Decisions (2026-12-22; 1–4 are the maintainer's, the rest proposed)

1. **What a movie looks like** (maintainer, from three rounds on the T cell one):
   - each step shows the setting being picked and its result side by side, not a cursor on Run;
   - gates are seen being drawn;
   - cells have outlines, not filled shapes;
   - the movie inside the clip plays at one speed throughout;
   - it ends on "check …", not on a stated result.
2. **Example projects are downloaded from Zenodo** (maintainer), one record per example. A `.ccbundle` is a folder and
   Zenodo holds files, so the download is a `.tar` of it. Import does not take a `.tar` today (it checks for a folder), so
   P4 teaches it to; until a *release* has that, *Get the data* says to unpack it first, with the way to do that on Windows
   (the site publishes from `main`, installs come from releases).
3. **The T cell example is naive T cells that move alike** (maintainer). Not a comparison that finds something.
4. **The spot is the Posters page** (maintainer), `…/cecelia/posters/`. Proposed: a group above the posters, **See it done**. One tile per
   movie: it plays there, with its length, *Get the data* (Zenodo) and the matching posters. T cells goes with posters 2,
   3 and 5; multiplex with 3 and 4. Each movie also has its own address (`posters/<movie>/`) with a still as link preview.
   Not a separate Movies page: two movies do not fill one, and the reader has the same question.
5. **Files live in `user-docs/movies/`**: `<movie>.mp4` and `<movie>.jpg` (its still). At most 2 MiB a movie, because the
   pre-push check refuses more (`scripts/pre_push_check.py`). Measured on the T cell movie: 2.0 MB at 1280×720 and
   15 frames a second, with text, outlines and tracks still clear. The larger master goes into the Zenodo record.
   The folder is added to `IMAGE_DIRS` (`python/cecelia/effectiveness/repo_images.py`), or the push is refused. Its
   stills stay under 120 kB each. The size test (`test_repo_images_convention.py`) looks only at `user-docs/images/`, so P1 extends it. This is the one home for site videos: the blog clips
   go here too, not in `user-docs/images/site/` (`DEMO_CLIPS_PLAN.md` D4 a).
   A retake adds up to 2 MiB to the history for good, so a movie is committed only once the maintainer has accepted it.
6. **Real runs, honest times.** Every step is run through the app on the example data, and "sped up: took …" is the time
   the app recorded, with the machine named on the page. What is staged (cursor drawn on, waits cut) is said there too.
7. **Nothing is published without these.**
   - T cells: the movie is cleared by the maintainer, with its credit shown. The data has two authors, the maintainer and their
     former supervisor, and goes out under CC BY 4.0 (maintainer).
   - Multiplex: HuBMAP's public data is CC BY 4.0 (checked). The credit, the dataset's DOI, HuBMAP's acknowledgement sentence and
     a note that it was cropped are shown with the movie and the download. The dataset is cited from the recorded data source, never typed.
     That record sits on the source *set*, so it is copied to the example's set and checked there.
   - **Both downloads cleaned and searched.** A crop keeps the original file's path, and export copies project files as they
     are, so a download would carry a username and home folders under a permanent DOI. P4 strips the source paths,
     host, session and microscope-user fields, then packs with neutral owners (`tar` stamps the account name on every file). Then the
     final file is unpacked *with the image and label archives inside it*, and names, text, metadata (OME-XML) and tables are
     searched for usernames, home paths, host names, experimenters and other projects' names. It is uploaded only when that finds nothing.
8. **Steps marked Experimental in the app say so in the movie.** Poster 4's footer says most spatial steps are. The T cell
   movie's last plot, time in each movement state, is one too, and is labelled.

## The multiplex movie

### Data

Source: project `mjphFQ`, image `2dR91B`, HuBMAP HBM666.MCZF.973 (Stanford TMC): human small intestine, PhenoCycler,
60 named markers, 171,845 cells segmented, clustered and with regions. It is read only; the example is a copy.

**The full project is too slow to repeat.** From the run logs: segmenting this section took 10 min. Clustering and regions
were only run on all eight pieces together (659,597 cells): 96 min to 2 h 19 min, and 44 and 60 min. This section alone was
never timed; a similar one (154,132 cells) clustered in about 15 min. The crop has a sixth of this section's cells and is also a
smaller download. Measured on it: finding cells 1 min 20 s, grouping 1 min 23 s, neighbours 22 s, regions 6 s.

**So: one square, 3072 × 3072 px (1.56 mm), all 60 markers.** Around y 512–3584, x 6656–9728 there are about 28,000 cells,
7,900 of them in the B cell cluster, with crypts and stroma in the same view. About 570 MB of pixels, perhaps 200 MB
stored (from the full section's ratio; not measured). Cropped with `editImages.cropImage`.

### Story (36 s)

Steps 1, 2 and 4 show the real run: the choices clicked, Run, and the time it took.

| | Caption | Left | Right |
|---|---|---|---|
| 0 | Sixty markers, one piece of gut | – | markers fade in, three at a time |
| 1 | Find every cell | nucleus and cell channels picked | outlines appear |
| 2 | Group them by their markers | markers picked | heatmap of groups × markers fills in |
| 3 | Name the groups | a name typed on a group | that group lights up on the tissue, then the next |
| 4 | Find the regions | neighbours, then regions | tissue coloured by region |
| 5 | Check who lives where | – | the lens moves over the tissue and counts the cells under it |

A still image has no motion of its own, so the movement comes from markers changing, groups lighting up and the lens.

### What had to be true first (all met)

- **The names must be right.** The source project's cluster names were set by an agent (`createdBy` on the populations),
  and one ("CD3-PGP95, CD45 low") has 7 cells in this section. Clusters are found again on the crop, and the
  maintainer names them, or corrects a proposal, from the heatmap and the tissue.
- **The regions must be recognisable**: follicle, crypts and muscle or stroma as separate regions.
- **It must be quick.** Each step under 5 min on the maintainer's machine.

## Phases

- **P1 — the spot.** Both movies, `user-docs/movies/` in the copy step and the trigger paths
  of `pages.yml`, the *See it done* group and the movie's page. Built with
  or after `POSTERS_PLAN.md` P3, which creates the page. The movie can go up before the data does, with *Get the data* left out.
- **P2 — multiplex data (done).** Crop, segment, group, regions, through the app, in an isolated instance. Record the times.
  **Checkpoint: the maintainer names the groups and says whether the regions make sense.** Nothing is filmed before that.
- **P3 — multiplex movie (done).** Rough cut, the maintainer's notes, final.
- **P4 — the two Zenodo records**, after Decision 7. Both packages are built, cleaned and searched; each imports.
  Each names its source and licence. Still to do: the T cell record's DOI, once Zenodo reserves it, then pack that one again. The `.tar` import (Decision 2). Then *Get the data* goes live, with the unpack note until a release has the import. One more link, in the app:
  Help → Learn, beside the posters.
- **P5 — the recorder into the repo**, only if a third movie is wanted or one has to be refilmed after a release. Today it
  is about 320 lines of throwaway scripts outside the repo. The docshots engine (`scripts/docshots/`) already starts an isolated
  instance and opens pages; `movie_io.movie_writer` is the one `.mp4` writer. New
  would be stepping through time or views, and the layout of a frame.

## Stop rules

- **P2, a step takes over 5 min:** try the 2048 px square (1.04 mm; about 13,500 cells) once. If finding cells or grouping them is
  still over, the example ships with that step already done and the movie starts after it, saying so. If only regions are, they are dropped.
- **P2, the maintainer does not recognise the regions:** try other neighbours or another spot once. If that fails, the movie stops
  at step 3 and ends on *Check what they are*. Regions stay with poster 4.
- **P3:** if the maintainer turns the cut down twice for its story, it is dropped and the data is published without it.
- **Going stale:** a movie shows the version it was filmed at. If a release changes a page in it so that a learner could
  not follow, it is refilmed or taken down.

## Open for the maintainer

1. Whether these T cells should be tracked as moving in 3D. The three finished movies carry the warning
   "Motion dimensionality uncertain", which a new user will see. It is raised
   because they were tracked on *auto*; tracking them again with 2D or 3D set should clear it. Which one is right is the question.

## Not in this plan

Narration, long tutorials, posting on Bluesky (`DEMO_CLIPS_PLAN.md`), a movie per module page.
