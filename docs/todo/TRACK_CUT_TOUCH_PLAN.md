# Tracks broken by cut or touching cells

**Status:** P0 run, P2 and P3 built (2026-12-24). P1 not built: P0 found the rule safe but weak, and below 50% restored
the maintainer decides (*P0 result*).
**Origin:** probe of a neutrophil tracking paper ([doi:10.3389/fbinf.2026.1748364](https://doi.org/10.3389/fbinf.2026.1748364)),
row in [`../ai-assist/EXTERNAL_AUDITS.md`](../ai-assist/EXTERNAL_AUDITS.md). Its idea is that two
tracks may share one object while cells touch. Checking whether that matters here found a second,
more common break.

## Goal

Fewer tracks that end while the cell is still in view, for two causes:

- **Cut cell.** Segmentation cuts one cell in two for a frame. btrack ends the track on one piece and
  starts a new one on the other piece, in the same frame.
- **Touching cells.** Two cells are segmented as one object for some frames. One track keeps the
  object, the other ends, and a new track starts when the cells separate.

## What exists

| Piece | Where | Why it misses these |
|---|---|---|
| btrack's join step | `python/cecelia/utils/tracking_utils.py` (`_track`, `_check_join_load`) | offers a track end only starts 1 or more frames later |
| Flagged list, `gap` → `track.join` | `find_track_issues`, `app/src/tracking/track_correction.jl` | same: `for dt in 1:Int(gap_frames)`; 3 frames by default, set by the panel's "gap frames" |
| `track.join` | `_join_tracks!`, same file | refuses two tracks that share a frame; that rule stays |
| `label.merge` | `app/src/label_correction.jl` | fixes a cut mask by hand, once somebody has found it; the fallback if P0 stops the automatic repair |
| `seg.merged` / `seg.fragmented` | `app/src/qc/segment.jl` | one verdict per image from object sizes, no tracks |

## Measured (2026-12-24)

Read-only, on the 16 tracked movies of the "T cells" project (10,031 tracks, 10 s frames, three T cell
types in three colours, **each type tracked as its own population**).

| Measure | Result |
|---|---|
| A track ends as a tracked neighbour within 15 µm gains at least half its volume | 1,483 ends: 51% of ends with such a neighbour, 9% where the track continues |
| Excess over chance, matched for cell volume | 1,048, 13% of the 7,820 ends away from the image edge and the last frame |
| Of the 1,483, the other track started in that same frame | 746 (50%) |
| Of the 1,483, a new track splits off the same neighbour within 20 frames | 255 |
| 30 random events of the 1,483, sorted by eye **by Claude, not checked by the maintainer** | 14 cut, 9 touching, 7 unclear |

A candidate rule for cut cells, over every end that has a start in the same frame within 15 µm:

| Rule | Handovers | Same colour before and after, where the colour is clear |
|---|---|---|
| all | 983 | 94.5% of 876 |
| volume kept (both pieces add up to the cell before and after, within ×1.5) | 662 | 98.7% of 620 |
| volume kept, and within 10 µm | 553 | 99.6% of 521 |
| different cells that are neighbours (chance) | | 41% |

**The colour column overstates the rule.** Each colour was tracked separately, so two cells of one type
that swap tracks also match. It was also measured on finished tracks, all at least 5 frames long, while the
repair would run on btrack's unfiltered output.

**All types tracked together** (the maintainer's suggestion, 2026-12-24) removes both problems. All three
types sit in one segmentation, so the same 16 movies were re-tracked in memory with no population picked (same
settings, `noiseProcessing` 1 because the stored 100 had no effect when they were first tracked), scored before
`minTimepoints`. A wrong join can now cross types and show up.

| Rule | Same-frame handovers | Clear colour | Colour changes | Right, corrected for chance |
|---|---|---|---|---|
| the first version of the rule: volume kept, one cell diameter, one partner | 1,570 | 1,231 | 12 | 98.4% (about 97.6–99.1, bootstrap over movies) |
| of these, both tracks at least 5 frames | 843 | 654 | 10 | 97.4% |
| volume kept, within 10 µm | 1,484 | 1,146 | 6 | 99.1% |
| any handover within 20 µm, no rule | 6,600 | 3,957 | 582 | 75% |

Chance is 41%: clearly separate cells (15–30 µm apart) match in colour 40–42% of the time. Closer pairs
match more often (94% under 6 µm) because many are two pieces of one cell, so they are no baseline.
Limits: ×1.5 was chosen on these movies; joins between long tracks, which matter most, are the
weakest row; and this says nothing about how many cuts are missed.

**Which movies can test the rule** (2026-12-24, one crowded 70 µm crop over five frames per movie, looked at
by Claude, plus the change in cell count from frame to frame). Bad masks would test the segmentation, not the rule.

| Movies | Segmentation | Use |
|---|---|---|
| "T cells", 16 | most cells outlined well, some bright debris; count changes 2.8–7.2% per frame. `VNvvA8` and `jcRERt` dropped: most of what is outlined in view is debris, or masks that come and go | 14 |
| "unimelb 3P spleen", 8 | masks on noise, unclear edges, too few cells, or failed drift correction; count typically changes 10–34% per frame | no |
| MERTK `fXgbTl`, 31 frames | `default` mostly sensible; `memTom` and `flowTom` poor | a reported extra only |
| MERTK, four more movies (`hAiGuB`, `UMq4v3`, `Dml3RG`, `x4E5HU`; 71–181 frames) | masks not looked at; count changes 0.8–5.4% per frame | not decided: look first, a candidate second dataset |

## Decisions (proposed 2026-12-24)

1. **Cut cells are repaired during tracking, behind a toggle.** `rejoinCutCells` on
   `tracking.bayesian_tracking`, label "Rejoin cut cells", beside "Track branching". Not a separate task:
   the repair has to run before `minTimepoints` drops short tracks, and nobody should have to know
   to run a second step.
2. **Off by default, even if P0 passes.** The evidence comes from one kind of data, so the user turns it on for data
   like it. The default can change once a second well-segmented dataset passes P0. Old runs and old chains
   keep today's tracks: replay fills a missing setting from today's specs (`_apply_spec_defaults`;
   `docs/SCHEDULER.md` → *Replay*), and that value is `false`. A later switch to on would reach replays too, so
   it needs `absentDefault: false` and a *Read this first* entry in `CHANGELOG.md` then.
3. **Track ids change, masks do not.** In the shared frame the old track keeps the larger piece, the
   smaller piece becomes untracked (`NaN`), and the new track's later cells take the old track's id. Lineage
   follows: parent and root of the absorbed cells, and of any daughters of the absorbed track, are remapped. No
   re-measure of the segmentation. The cost is one position per repair taken from a part of the cell.
4. **The rule is relative to the cell, never a fixed µm.** Volume kept on both sides, and pieces no further
   apart than 0.8 of a cell diameter (from the volume in the frame before, voxel count × voxel size). One whole
   diameter failed P0. Constants in code, not settings.
   More than one possible partner, or no frame before or after to compare with → no repair.
5. **Touching cells are never repaired automatically.** They go to the Flagged list on the track timeline and
   the user confirms. Which cell is which after they separate is a guess: where colour tells, about half changed places.
6. **A touching repair is a gap, not a shared object.** The lost track is joined to the one that appears at the
   separation (`track.join`, which already allows a gap). No position is invented, and one `track_id`
   per cell stays true. The remaining track keeps the merged object; the flag names those frames,
   because size and shape are wrong there.
7. **Every repair is counted and findable.** The run log and the task's QC say how many cut cells were
   rejoined, out of how many tracks, and the Methods sentence says it was on. A rejoined track can be split
   again by hand with `track.split`.
8. **Colour is a check, not an input.** The rule must work on single-colour movies.

Not doing: a two-tracks-per-object model, the paper's trained tracker, changes to btrack, or cuts lasting
more than one frame (count them in P0 first).

## Phases

**P0 — is the cut-cell rule right? No product code.** Script in `scripts/agent_eval/`, result as one dated entry in
`docs/validation/runs/`. Freeze the rule (Decision 4) first. Score btrack's output **before** the
`minTimepoints` filter, re-tracked in a scratch copy.

Movies: the "T cells" project only. Look through all 16 first and decide which are dropped (done by Claude; the
sheets are with the maintainer) (masks on debris or background, or several cells in one mask, in most of the view). Write the
dropped ones and the reason down before scoring. Then split the rest at random, about half for the test and half held
back, **by mouse and date**: the 16 cover only 8 such pairs, and some are repeat recordings of one field.
Fix the split before scoring. ×1.5 was chosen on all 16, so the
held-back half is unseen by P0 but not by the rule; the planted events are new, the movies are not. MERTK
`default` is run and reported, and decides nothing. Try `score_tracking`
(`scripts/agent_eval/score.py`) for the scoring before writing another.
- **Planted cuts:** cut one cell in two for one frame and re-track. Of the cuts that break a track, how many
  does the rule restore? Report isolated cells and crowded ones separately; the bar is on both together, half each.
- **Planted coincidences:** one cell's last frame is the frame where a neighbour within one diameter is first
  detected, and the neighbour is first segmented small and then grows, so the volumes can pass the ×1.5 test.
  Any join **the rule** makes is wrong; joins by btrack itself are not counted. Report how many cases reached the
  volume and distance tests, because a case the rule never looks at proves nothing. At least 100 must reach them.
- **Look at the 12 colour changes** in the table above, and at 20 joins between long tracks.

*Pass, both:* at least 80% of track-breaking cuts restored; at most 5% of the coincidences that reach the
tests joined.
*Fail:* tighten the rule once and score it on the held-back movies.
*Stop:* more than 20% of coincidences joined, or still more than 5% after tightening. The toggle is not built. Cut
cells then go to the Flagged list (P2), with `label.merge` then `track.join` as the fix.
*Safe but misses cuts:* a second score that joins at most 5% but restores less than 80% is still built, with the
restored share in `docs/TRACKING.md`. A missed cut only leaves today's track. Below 50%, ask the maintainer whether
it is worth building.

The colour result is a prior check, not a gate: it was run on the movies the rule was built on, and no other project
here has several types in one segmentation. If the rule changes, rerun it; a result below 97.6%, the
low end of its interval, counts as a wrong-join failure.

**P0 result (2026-12-24)**, `scripts/agent_eval/cut_cells.py`; full numbers in
[`../validation/runs/2026-12-24-cut-and-touching-cells.md`](../validation/runs/2026-12-24-cut-and-touching-cells.md).

| | Broken cuts restored (needs 80%) | Coincidences joined (at most 5%) |
|---|---|---|
| pieces up to one cell diameter apart, test half (9 movies) | 21% of 667 | 11.6% of 562 |
| tightened to 0.8 of a cell diameter, held-back half (5 movies) | 17% of 379 | 2.6% of 305 |

*Safe but misses cuts*, and below 50%, so P1 waits for the maintainer. Two reasons, both on the test half: in 52% of
broken cuts btrack carries the old track on to another object, so no track ends and the rule has nothing to
see; and T cell volumes change by more than ×1.5 between frames often enough that the volume test turns away real cuts.
Dropping the volume test altogether would restore 36% at most, with 71% of coincidences joined. A better
repair has to act before linking: find the two pieces, treat them as one cell, and track again. That is a new design.
The colour check, rerun on the 14 movies with the tightened rule: 920 of 926 joins keep their colour, 98.9%
corrected for chance as above (needs 97.6%). Not done: the MERTK extra, and the look at the 12 colour changes and 20 long joins.

**P1 — cut cells.** A pure function in `tracking_utils.py` called in `track_objects` between `_track` and the
`minTimepoints` filter; it needs the volume column beside the centroids, read by name. The
cell diameter shares its formula with `object_stats` (`segmentation_utils.py`: sphere in 3D, circle in 2D); an
uncalibrated image compares in pixels, as tracking already does there. Then
the param in `bayesian_tracking.json`, `BayesianTrackingParams` and `_btrack_run` (the `bayesian_track_measures`
composite takes it from its step), the QC count, the Methods sentence in both specs, and `docs/TRACKING.md`.
The param's `tip` and `docs/TRACKING.md` say what it was tested on (T cells with good outlines, 10 s frames). Tests:
planted cut, planted coincidence, two possible partners, toggle off gives identical tracks, lineage after a
repair, a replay without the setting gives today's tracks. Divisions: with "Track branching" on, a start whose
parent is the ending track is a daughter and is left alone.

**P2 — touching cells on the timeline. Built.** A `touch` kind in `find_track_issues`: both tracks exist before, one
ends as the other gains at least half its volume, and a track starts within 10 frames as that object shrinks
again, centroids within 1.25 mean cell diameters. The op is `track.join` across the gap. Volumes come from
`add_cell_volumes!`; a table without `area` gets no touch flags. On the 16 movies' stored tracks: 239 flags for 10,031
tracks, about 15 a movie. Same-frame handovers of cut cells are not flagged; that would be the fallback if the
maintainer drops P1.

**P3 — the swap choice. Built with P2,** because the trigger (more than 1 in 10 swapped) was met before release: of
76 flags where the two cells have different colours, the plain join was right in 35 and the cells had changed
places in 39. No list of ops was needed: a `track.swap` edit (two tracks trade their cells from a frame on),
applied to the two tracks that separate, makes the same join right. It was a button of its own beside Join
and Split; since `TRACK_DIRECT_PLAN.md` T5 it is Link and *Give the end back* in the viewer. The flag's hover text names the
tracks and the frame.

## Open

- Is an automatic repair that restores 17% worth a toggle? The retrack design above was tried and not built: it keeps 64–77% of
  cut cells on one track instead of 56%, but at least one join in seven makes one cell of two
  (`docs/validation/runs/2026-12-31-one-cell-tracked-twice.md`).
- Do the 7 unclear events sort into either kind? Not needed for P0.
- Did a repair change a result anyone reads? P1 reports track count, median duration and mean speed before
  and after on the 16 movies, so the effect of turning it on is known before release.
