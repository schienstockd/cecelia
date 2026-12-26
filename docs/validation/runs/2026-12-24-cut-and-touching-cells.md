# Cut and touching cells · 2026-12-24

Plan: [`TRACK_CUT_TOUCH_PLAN.md`](../../todo/TRACK_CUT_TOUCH_PLAN.md) → P0, P2. Run by Claude Opus 5.6.

**Data:** 14 movies of one lab project (identifiers withheld), 180 frames at 10 s, three T cell types in
three colours in one segmentation, tracked together in memory. Two of 16 were dropped first for poor masks,
by Claude's eye. Split by mouse and date at a fixed seed: 9 movies for the test, 5 held back. The rule's ×1.5
volume limit had been chosen on all 16 earlier, so the held-back movies are new to this check, not to the rule.

## 1. Rejoining the track of a cell cut in two for one frame

**Command:** `pixi run python scripts/agent_eval/cut_cells.py --project <dir> --value-name Tcells --half test|held --drop <2 uids>`

- **Cuts:** real masks cut across the long axis, the smaller piece 15–50% of the voxels, half with a neighbour within two diameters.
- **Coincidences:** of two touching cells of different colour, one is made to end in the frame the other starts.
  Sizes in that frame are drawn from the movie's own track ends and starts. Any join is wrong.

| Rule | Half | Cuts | Broke the track | Restored (alone / crowded) | Coincidences the rule looked at | Joined |
|---|---|---|---|---|---|---|
| ×1.5 volume, 1.0 diameter | test | 1,619 | 667 | 21.3% (21.9 / 20.7) | 562 | 11.6% |
| ×1.5 volume, 1.0 diameter | held | 897 | 379 | 18.5% (21.4 / 15.5) | 305 | 7.5% |
| ×1.5 volume, 0.8 diameter | held | 897 | 379 | 16.6% (19.3 / 13.9) | 305 | 2.6% |

The 0.8 was picked on the test half (18.9% restored, 3.6% joined there) and scored once on the held half.

**Why so few:** in 52% of broken cuts on the test half (346 of 667) btrack carries the old track on to another object, so
nothing ends for the rule to see. With no volume limit it would restore at most 36% and join 71% of coincidences.

**With nothing planted** (`--colour` instead of `--half`, all 14 movies): of the joins the rule makes between tracks of
clear colour, 8 of 1,050 change colour at 1.0 diameter and 6 of 926 at 0.8. Corrected for a chance match of 41%,
that is 98.7% and 98.9% right (needs 97.6%).

**Verdict:** rarely joins the wrong tracks, but restores too few to pass (80% needed). Not built.

## 2. The timeline's touching-cells flag (`find_track_issues`, kind `touch`)

Run through the shipped Julia function. Colour is only the check; the flag does not use it.

| | |
|---|---|
| Flags on tracks of the 14 movies (at least 5 frames, all types together) | 601 for 17,698 tracks |
| Flags on the stored tracks of all 16 movies, as the page scans them | 239 for 10,031 tracks |
| Two cells of different colour, all three tracks clearly coloured | 76 |
| … the proposed join is right as it stands | 35 (46%) |
| … the cells changed places, right after a swap | 39 (51%) |

Ten random flags looked at by Claude: about six are two cells merging and separating, the others look like one
cell in pieces. Not checked by the maintainer. The distance and frame limits were chosen on these movies.

**Verdict:** fit to propose, not to apply. Which cell is which is a coin flip, so the flag has to offer the swap.
