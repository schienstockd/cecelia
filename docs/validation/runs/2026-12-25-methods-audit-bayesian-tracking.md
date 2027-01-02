# Methods audit · `tracking.bayesian_tracking` · 2026-12-25

**Plan:** [`METHODS_CODE_AUDIT_PLAN.md`](../../todo/METHODS_CODE_AUDIT_PLAN.md) P2 (btrack, the linking half of
`bayesian_track_measures`; the measures half is [its own entry](2026-12-24-methods-audit-track-measures.md)).
**Code:** claims read at `38ada7a9a`; #3407, merged during the audit, corrected the gap wording (rows 2, 8, 16).
The hashes below are of the PR that adds this entry.
**Verdict:** units, axes, defaults and the citation are right. The limits the text named are not the limits that
decide a track. A cell well under the maximum speed can be lost (#3405), a missed frame ends a moving cell's track
in 2D (#3403), and the allowed gap does not limit gaps (#3393). The sentence now says so, and says when a division
is recorded. Ten form tips are rewritten from btrack's source. No track changes in this PR. Behaviour below Methods
resolution is in [`docs/TRACKING.md`](../../TRACKING.md) → *What decides a link, a join and a division*.

btrack is 0.7.0. Its wheel ships its C++ source, which has no differences from the v0.7.0 tag on GitHub. Planted-cell
checks ran at the form's defaults; the ones worth keeping are tests.

## Inputs (hashed — `python scripts/methods_audit_stale.py` re-checks them)

The btrack line is the floor in `pixi.toml` (`>=0.7`), not the 0.7.0 in the lock file, so a newer btrack does not
make this entry stale. `test_tracking_methods_claims.py` and `test_tracking_max_lost.py` fail when its behaviour changes.

```methods-audit
task: tracking.bayesian_tracking
bc049f73ea40  app/src/tasks/tracking/bayesian_tracking.json#methodsText
fab09bddd76a  app/src/tasks/tracking/bayesian_tracking.json#purpose
44066e8fbbe0  app/src/tasks/tracking/bayesian_tracking.json#useWhen
57ae73b6ade7  app/src/tasks/tracking/bayesian_tracking.json#notWhen
86bc1bc4bb0f  app/src/tasks/tracking/bayesian_tracking.json#citations
8ce1be3819fa  app/src/tasks/tracking/bayesian_tracking.json#requires
452e265160aa  app/src/tasks/tracking/bayesian_tracking.json#params.label
f47f72344180  app/src/tasks/tracking/bayesian_tracking.json#params.default
2632fa526825  app/src/tasks/tracking/bayesian_tracking.json#params.unit
b8bcb8aff1b9  app/src/tasks/tracking/bayesian_tracking.json#params.tip
7b8c868c3af6  app/src/tasks/tracking/bayesian_tracking.json#params.max
838b40c84620  app/src/tasks/tracking/bayesian_tracking.json#params.timeAs
bc20f9fd929a  app/src/tasks/tracking/bayesian_tracking.json#params.minFrames
12be114e41a1  app/src/tasks/tracking/bayesian_tracking.json#params.maxFrames
d8e19e26977b  app/src/tasks/tracking/bayesian_tracking.json#params.floorKey
940d6c5d63e8  app/src/tasks/tracking/bayesian_tracking.json#params.emptyText
ac5730964631  app/src/tasks/tracking/bayesian_track_measures.json#methodsText
4f53cda18c2b  app/src/tasks/tracking/bayesian_track_measures.json#citations
bf32a34df042  app/src/tasks/tracking/cell_config.json#TrackerConfig
7d051f210e63  pixi.toml#pypi-dependencies.btrack
17801edce3d8  app/src/tasks/tracking/bayesian_tracking.jl:parse_bayesian_tracking_params
343eb8c89936  app/src/tasks/tracking/bayesian_tracking.jl:_run_task
18043ef4fa79  app/src/tasks/tracking/bayesian_tracking.jl:_tracking_qc!
3447d3349018  app/src/tasks/tracking/bayesian_tracking_steps.jl:_tracking_targets
a17c38818420  app/src/tasks/tracking/bayesian_tracking_steps.jl:_at_interval
e20a849c3f23  app/src/tasks/tracking/bayesian_tracking_steps.jl:_btrack_run
58c5d77cdcd2  app/src/tasks/tracking/bayesian_tracking_steps.jl:_after_write_back!
6f11bb31467b  app/src/tasks/task/time_params.jl:time_param_frames
954a5da7dc50  app/src/tasks/task/time_params.jl:speed_param_distance
6eab25f08f1d  app/src/model/image.jl:img_physical_sizes
132aeabaf0f7  app/src/model/image.jl:frames_in
5cd617463968  app/src/tasks/tracking/bayesian_tracking_run.py:run
c59a29a3e702  python/cecelia/utils/tracking_utils.py:MAX_JOINS_PER_TRACKLET
b8ad947e733d  python/cecelia/utils/tracking_utils.py:MIN_DIST_THRESH
bb9a8662bf66  python/cecelia/utils/tracking_utils.py:BayesianTrackingUtils.__init__
0f795414355d  python/cecelia/utils/tracking_utils.py:BayesianTrackingUtils.track_objects
92c561f5c8ad  python/cecelia/utils/tracking_utils.py:BayesianTrackingUtils._centroids_from_view
365e333b542a  python/cecelia/utils/tracking_utils.py:BayesianTrackingUtils._btrack_config
97a6868c4157  python/cecelia/utils/tracking_utils.py:BayesianTrackingUtils._track
31ce1513da9a  python/cecelia/utils/tracking_utils.py:BayesianTrackingUtils._link_every_frame
34300525236c  python/cecelia/utils/tracking_utils.py:BayesianTrackingUtils._check_join_load
36848cf2b2cd  python/cecelia/utils/tracking_utils.py:BayesianTrackingUtils._write_back
66f66142b010  python/cecelia/utils/tracking_utils.py:merge_track_lineage
089e40321542  python/cecelia/utils/tracking_utils.py:tracklet_ends
3d94e66b2b21  python/cecelia/utils/tracking_utils.py:join_counts
5e5e61d46ef2  python/cecelia/utils/tracking_utils.py:join_candidates
588bd4610d94  python/cecelia/utils/tracking_utils.py:suggest_dist_thresh
dcdb9be3fbed  python/cecelia/utils/tracking_utils.py:is_stale_track_measure
5f10d0122b1e  python/cecelia/utils/label_props_utils.py:scale_centroids
```

## Claims

Status: **match**, **drift**, **unstated**, **stated elsewhere**, as in the
[`afCorrect` entry](2026-12-21-methods-audit-af-correct.md). `tu` = `python/cecelia/utils/tracking_utils.py`;
`tracker.cc`, `hypothesis.cc`, `pdf.cc` and `tracklet.h` are btrack's `src/` and `include/`. Tests named without a file are in
`python/cecelia/tests/test_tracking_methods_claims.py`.

### C1 — the spec as it stood

| # | Claim | Code | Status | Action / evidence |
|---|---|---|---|---|
| 1 | Methods: "maximum speed" | a link must also beat "lost": steady cells link at 17 µm per frame and not at 18, at a search radius of 20, 40 or 80 (`pdf.cc:46`) | **drift** | text and tip; **filed #3405**; **new:** `a_fast_cell_is_lost_below_the_maximum_speed` |
| 2 | Methods: "gaps of up to" the allowed gap | `tracklet.h:64`: always 5 missed frames | **drift** | fixed by #3407; behaviour #3393; `test_tracking_max_lost.py` |
| 3 | Methods: "tracks of at least" the minimum duration | `tu` `_track`/`track_objects`: detections counted after joining | match | `time_params.jl` |
| 4 | `purpose`, `useWhen`, `notWhen`: links cells across frames, each population on its own | one btrack run per population | match | `one run tracks several populations, each under its own track_source` |
| 5 | `requires`: a time axis, pixel size, frame interval | centroids scaled to µm, times to frames | match | `test_tracking_units.py` |
| 6 | Citation doi:10.3389/fcomp.2021.734559, also for the composite | the btrack paper; a composite cites its steps | match | checked against Crossref 2026-12-25 |
| 7 | Max speed tip: "× the frame interval is the search radius" | true, but row 1 | **drift** | tip rewritten |
| 8 | Allowed gap tip: "Longest a track may go unseen" | as row 2 | **drift** | fixed by #3407 |
| 9 | Accuracy tip: "Match window … at most 1" | not a window that accepts or rejects: the score is the chance of lying in it | **drift** | tip; **new:** `accuracy_and_prob_to_assign_link_longer_steps` |
| 10 | Prob. to assign tip: "Probability of assigning"; maximum 1.0 | sets btrack's probability of *not* assigning, (1 − p) × 0.0999; at 1.0 that is 0, which btrack refuses (`tracker.cc:94`) and the process aborts | **drift** | tip; **filed #3437**, below |
| 11 | Time threshold tip: "what gaps end up being" | gaps from linking can be longer | **drift** | fixed by #3407 |
| 12 | Segmentation miss rate tip: "a cell is undetected in a frame" | chance of a *false* track, rate to the power of its length (`hypothesis.cc:487`) | **drift** | tip |
| 13 | Lambda branch tip: "branching-events rate" | the scale in the division score, unused with branching off | **drift** | tip |
| 14 | Theta dist tip: "Distance at which a join becomes unlikely" | caps the distance from the edge in the start and end scores; higher joins more | **drift** | tip; **new:** `a_larger_theta_dist_joins_more` |
| 15 | Tips of Track branching, Distance threshold, Lambda time, Theta time | true, but don't say what the setting does | match (4) | tips rewritten; **new:** `JoiningTest`, `BranchingTest` |
| 16 | Tips of the segmentation, populations, minimum duration, minimum search radius, three noise settings, Lambda link, Lambda dist | as they say | match (9) | `time_params.jl`, `test_tracking_noise_params.py` |

***Prob. to assign* at 1.** Twelve frames of three still cells: at 0.99 btrack returns the tracks; at 1 the process
dies on a failed assertion (exit 134) while tracking, whatever the cells are, because the motion model was never
set. The form still offers 1: a lower maximum would make a saved form or chain holding 1 be refused, so that choice
is left to #3437 and the tip warns.
**Since fixed (#3437):** the probability of not assigning is never under 0.0001, so 1 runs, and the tip no longer warns;
`prob_to_assign_of_1_tracks`. The two hashes that changed were re-checked against the text.

**Since fixed (#3393, #3404):** a track is cut where more frames are missed than *Allowed gap*, and joins stay within it;
the sentence (from 0.2.16) and tips say so (rows 2, 8, 11; `AllowedGapTest`).
Every frame is linked (row 21; `every_frame_is_linked`).
2D tracks are linked over missed frames (#3403, row 18; `linking_bridges_a_missed_frame_in_2d_too`), and the 2D
sentence is kept only for runs before 0.2.16. The hashes that changed were re-checked against the text.

### C2 — behaviour no text stated, now in the `methodsText`

| # | Behaviour | Code | Status | Test (C3) |
|---|---|---|---|---|
| 17 | Constant-velocity motion model on centroids, each population separately; a cell far from its predicted position is lost | `cell_config.json`, `pdf.cc:46` | unstated → text | as row 1 |
| 18 | In 2D, only joining bridges a moving cell's missed frames | `tu:200` gives z = 0, and `tracker.cc:405` drops a track predicted outside that flat volume | unstated → text; **filed #3403** | **new:** `only_joining_bridges_a_missed_frame_in_2d` |
| 19 | With branching on, two later starts within the joining limits can be a division, whatever their distance or direction | `hypothesis.cc:702`: 0.951 at the default | unstated → text | **new:** `BranchingTest`, `Methods report — tracking states divisions only when they were on, in both tasks` |

The joining limits, also unstated, were added by #3407.

### Stated elsewhere (Decision 7) — all in `TRACKING.md` → *What decides a link, a join and a division*

| # | Behaviour | Code |
|---|---|---|
| 20 | What the search radius is measured from; a detection beyond it whose best track is still open belongs to no track that frame (radius under about 17 µm) | `tracker.cc:689` |
| 21 | The last frame is not linked in movies of 3, 103, 203, … frames (**filed #3404**) | `tracker.cc:385`, `tu` `step_size=100` |
| 22 | When a join is made: d / λ_link under (e₁ + e₂) / λ_dist; the gap's length is not in it | `hypothesis.cc:498`, `:514` |
| 23 | "Edge" is the outermost detections, not the image border | `tracker.cc` volume from the objects |
| 24 | No track is removed as a false positive; the minimum counts detections; a daughter of a removed parent keeps none | `tu` `track_objects` |
| 25 | Same input, same tracks | GLPK, no time limit |

### Drift in docs — fixed here (no output changes)

| # | Text | Said | Code does |
|---|---|---|---|
| 26 | `TRACKING.md`, `track_state` | "5 = alive" | 5 is btrack's *null* label; it is the only value |
| 27 | Poster *Find and follow*, "One cell, many tracks" | raise Allowed gap or Max speed | neither helps a moving cell in 2D or one past 17 µm per frame; the joining settings can |
| 28 | QC finding `tracking.duration_bias`, poster card *Can I trust the tracks?* | fast cells have short tracks because they leave | linking breaks fast cells' tracks too |
| 29 | `track_correction.jl` comment on `track_state` | a classification, constant within a track | as row 26 |

**Counts.** C1, 28 claims: 18 match, 10 drift (3 of them fixed by #3407). Unstated → text: 3. Stated elsewhere: 6. Doc
drift: 4. Filed: #3403, #3404, #3405, #3437; #3260, #3261 (both fixed) and #3393 were filed before. New tests: 20 Python, one
Julia testset.

**Can the tests fail?** Ten changes, one at a time: Lambda link, Theta dist, Lambda dist, both thresholds, accuracy and
Prob. to assign ignored or altered, branching dropped, a z range added to a 2D run, and *Prob. to
assign* 1 mapped above 0. Each failed at least one of the tests above.

## Hypotheses — every drift call, kept or not (Decision 5)

| # | Hypothesis | Raised by | Outcome |
|---|---|---|---|
| H1 | Cells under the maximum speed are lost | audit | **held** — planted cells, and up to 600 others around them make no difference; #3405 |
| H2 | The allowed gap is not enforced | #3393, checked here | **held** — row 2 |
| H3 | 2D runs lose moving cells after one missed frame | audit | **held** — simulated movie at 15 s: 158 of 209 gaps bridged and 108 tracks, against 183 and 94 with a z range; at 60 s, 0 against 69; #3403 |
| H4 | The last frame can be left out | audit | **held** — planted movies of 3, 103 and 203 frames; #3404 |
| H5 | *Prob. to assign* 1.0 is meaningless | audit | **held** — aborts; row 10, #3437. The audit's first fix, a maximum of 0.99, was dropped: it would refuse saved forms |
| H6 | A division needs daughters on opposite sides, or near | audit | **dropped** — neither is in the score; row 19 |
| H7 | Raising *Distance threshold* joins more | audit | **dropped** — at the default Theta dist it adds no joins past 10 µm; row 22. It does with a larger Lambda link, and adds divisions with branching on (H13) |
| H8 | Detections beyond the search radius are lost | audit | **held, not filed** — 0.1–0.7% of detections in 5 s simulations; row 20 |
| H9 | Coordinates or Z spacing are in the wrong unit | audit | **dropped** — µm throughout; row 5 |
| H10 | Results depend on machine speed or chance | audit | **dropped** — two runs, 1591 of 1591 links the same. Shuffling the cells' order changes 6, but the cell table's order is fixed |
| H11 | A form setting still does nothing | audit | **dropped** for all but Lambda branch with branching off, which the tip now says |
| H12 | Tracks near the movie's start and end are joined less | audit, read in the code | **not shown** — the one planted probe did not reach it; `TRACKING.md` gives it from the source |
| H13 | The audit's own new tip: past 2 × Theta dist, *Distance threshold* adds nothing | commit result review (`result-ed9cb4e8`, reproduced) | **audit wrong** — untrue with branching on or a larger Lambda link; tip and `TRACKING.md` corrected, `test_tracking_dist_thresh_tip.py` |
| H14 | The *Track cells* guide repeats the Max speed claim without its limit | commit fanout review (`fanout-7495c27e`) | **held; missed by the audit** — guide corrected |
| H15 | The audit's own Max speed tip and guide line: the limit is 17 µm per frame | commit result review (`result-f41acfed`, reproduced) | **audit wrong** — only for a steady cell. Of 120 random walks per step length, all stayed whole at 9 µm per frame, 88% at 10, 46% at 11, none at 12. Tips, guide and `TRACKING.md` say so; `test_tracking_turning_cells_tip.py` |
| H16 | The audit's own advice: raising *Distance threshold* and *Theta dist* joins more | commit result review (`result-ed9cb4e8`, second case, reproduced) | **audit wrong** for thin stacks — at 10 µm deep nothing joins pieces 12 µm apart; tip and `TRACKING.md` say so |
| H17 | The poster's *Allowed gap* advice reconnects tracks | commit result review (`result-002a6aab`, reproduced) | **dropped from the poster** — true in 3D, never in 2D; `test_tracking_2d_gap_advice.py` |
| H18 | A QC finding, a poster card, the search-radius note and a code comment repeat claims corrected here | commit fanout review (`fanout-c9cf389a`, `fanout-62d3a89f`, `fanout-67fa4900`, `fanout-90a50d19`) | **held; missed by the audit** — rows 28 and 29, and the note's tooltip |
| H19 | The audit's own corrected Max speed tip gives fixed limits | commit result review, second case of `result-f41acfed`, reproduced | **audit wrong** — they hold at the default Accuracy and Prob. to assign; tip, guide and `TRACKING.md` say so |
| H20 | The audit's own line: from 20 µm deep, raising both settings joins the pieces | commit result review (`result-fb18a319`, reproduced) | **audit wrong** — only near mid-depth; line corrected, `test_tracking_join_near_z_face.py` |
| H21 | The diagnostics table repeats the one-cause wording of row 28 | commit fanout review (`fanout-24f0855e`) | **held; missed by the audit** — corrected |
| H22 | The thin-stack and Z-face tests fail on macOS, so joining differs there | CI (run 51809054578) | **dropped for joining, held for linking** — macOS gave one track at a *Distance threshold* of 10, too short for a 12 µm join: linking bridged the 4 missed frames. The tests now leave 7, which linking can't bridge; #3462 |
