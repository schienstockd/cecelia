# One cell tracked twice · 2026-12-31

Prompted by the maintainer: the most frequent mistake is a cell cut into several labels, then tracked several times. Run by
Claude Opus 5.6. Flag: `docs/TRACKING.md` → *One cell tracked twice*.

## 1. What tracking does by itself

A made-up cell (3 µm a frame, 3D, default settings at 15 s a frame), 60 random paths each.

| The cell is | For | Ends as one track |
|---|---|---|
| missed | 1, 2, 3 frames | 60, 60, 59 of 60 |
| missed | 4, 5 frames | 38, 0 of 60 |
| in two pieces | 1, 2, 3, 4 frames | 58, 59, 58, 56 of 60 |
| in two pieces | 5 frames or more | 0 of 60: the extra track is long enough to be kept |

Real cells fare worse: a cut of one frame broke 667 of 1,619 tracks (`2026-12-24-cut-and-touching-cells.md`).

## 2. The flag

**Command:** `pixi run python scripts/agent_eval/twice_tracked.py --project <dir> --value-name Tcells --drop <2 uids>`

**Data:** the 14 movies of `2026-12-24-cut-and-touching-cells.md`, three T cell types tracked together, 18,125 tracks. Two tracks
of different colour are two cells. "Corrected" takes off the 41% that match by chance. The limits were chosen on
all 14, so the halves show that the result is steady, not that it holds on new data.

| Rule | Flags | Clear colour | Same colour | Corrected (test / held half) |
|---|---|---|---|---|
| `find_duplicate_tracks` (whole-track direction, closest frame) | 37 | 18 | 56% | 25% / 25% |
| under 0.8 diameters in 5 frames and half of the shared | 341 | 214 | 80% | 67% / 66% |
| **… and 80% of the shared (built)** | 116 | 83 | 83% | 73% / 66% |

Fifteen flags of the half rule looked at by Claude, six of them with usable masks in the T cell movies: three were two cells that pass, near for about
60% of the time, which is why 80% was taken. The other three stay together throughout, and may be one cell or two.

**How often, on stored tracks:** 35 flags for 10,031 tracks in the T cell project, 6 of them where the later track goes on
for more than 3 frames after the other ends (removing it would lose the cell from there, so the flag proposes a break and a link); 1 to 6 per 100 tracks in five
segmentations of one MERTK movie; 24 per 100 in one movie of another project. So it depends on the segmentation.

**Verdict:** fit to ask, not to apply. Same colour does not prove one cell, so the share that is right is at most the one above.

## 3. Joining the pieces before linking

The repair `TRACK_CUT_TOUCH_PLAN.md` left open: two outlines of one frame become one cell when together they match one whole cell in the
frame before or after (volume within ×1.5, centre within 0.4 diameters), then track. Same movies, 698 cells cut in two for one frame,
435,666 cells in all. A one-off script, not kept.

| Pieces up to, whole cell seen | Cut cell stays one track | Other pairs joined | Same colour (corrected) |
|---|---|---|---|
| no joining | 56% | 0 | |
| 0.6 diameters, before and after | 64% | 8,807 | 91% (85%) |
| 0.6 diameters, before or after | 71% | 19,709 | 86% (77%) |
| 0.8 diameters, before or after | 77% | 41,746 | 81% (67%) |

**Verdict:** better than rejoining tracks afterwards, not safe: at least one join in seven makes one cell of two. And it needs a
whole cell next to the cut in time, so it can't help the cell that stays in pieces, which is the one a person has to mend. Not built.
That one has to be put right in the segmentation.
