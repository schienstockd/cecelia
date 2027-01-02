# Two cells in one outline · 2027-01-02

Asked by the maintainer: can a sudden change in a cell's size find the cells to correct by hand? Run by Claude Opus 5.6.
Flag: `docs/TRACKING.md` → *Two cells in one outline*.

**Data:** 16 two-photon movies of T cells, one project, one segmentation, about 150,000 tracked cells with enough frames around
them. Size is compared with the median of the same track in the 4 frames before and after. "Neighbour" = a cell close by whose size
explains the change, there in the next or last frame and gone in this one (or, for a cell that shrank, new in this one).

**How judged:** strips of three frames with the outlines, looked at by Claude without knowing which rule had picked them. The
maintainer has looked at six examples. Scripts were one-off and not kept.

## 1. Finding the rule (80 strips)

| The cell | Wrong | Unclear | Fine |
|---|---|---|---|
| grew ≥ 1.6×, alone | 3 | 5 | 8 |
| grew ≥ 1.6×, a neighbour gone | 9 | 3 | 4 |
| shrank to ≤ 0.62×, alone | 2 | 3 | 11 |
| shrank to ≤ 0.62×, a new neighbour | 4 | 4 | 8 |
| changed little | 2 | 0 | 14 |

These limits flag 841 cells a movie, too many to look at.

## 2. Stricter limits, on 40 new strips

| The cell | Wrong | Unclear | Fine |
|---|---|---|---|
| **grew ≥ 2.5×, a neighbour gone (the rule)** | 14 | 2 | 2 |
| shrank to ≤ 0.35×, a new neighbour | 1 | 5 | 8 |
| changed little | 0 | 3 | 5 |

## 3. After the code review

The review found two faults: only the first and last frame of a longer merge were flagged, and a neighbour counted as gone when its
track broke but its cell was still drawn. With both mended the rule gives 9 to 29 flags a movie (279 in all, 225 before), 9 of them in a
touch that has its own flag. It keeps 16 of the 18 judged above, 13 of the 14 wrong ones. Of the flags that changed, looked at the same way
(the last row knowing what it was):

| Flags | Wrong | Unclear | Fine |
|---|---|---|---|
| new: the frames in between (14 of 39) | 7 | 3 | 4 |
| new: only a small piece of the neighbour is left (14) | 7 | 4 | 3 |

A first version also dropped every cell with anything at the neighbour's place: 5 of 10 dropped ones were two in one. So what is there
has to be at least half the neighbour's size, and not a cell tracked beside it before.

**Verdict:** fit to ask, not to apply. How many merged cells it misses was not measured; between 1.6× and 2.5× there are more. A cut cell
can't be found by size: most that shrink beside a new neighbour are two cells coming apart again. Other tissues and
segmentations were not tried.
