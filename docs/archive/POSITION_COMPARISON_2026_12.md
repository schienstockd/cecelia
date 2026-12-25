> **ARCHIVED — not authoritative, do not act on this.** A frozen record of what was measured on
> 25 Dec 2026. Current verdicts are the tool rows in
> [`docs/ai-assist/EXTERNAL_AUDITS.md`](../ai-assist/EXTERNAL_AUDITS.md) → *Registry*.
> **Outcome:** two faults in our own Methods text fixed (#3260, #3261, PR #3407); one behaviour
> question open (#3393). No measurement of ours was wrong.

# Cecelia against the stack a user would combine: December 2026

The question: does Cecelia do "measure, group, track and compare, with a record" as well as the
tools someone would otherwise chain together? How it was run:
`docs/ai-assist/EXTERNAL_AUDITS.md` → *How a Position comparison is run*. All tools got the same cell
labels, so differences come from tracking, measuring, comparing and recording, not from segmentation.

## The short answer

- **Measuring:** Cecelia, QuPath and CellProfiler give the same numbers.
- **Tracking:** Cecelia and TrackMate get about the same share of links right. Cecelia keeps one
  cell in one track longer; the cost is more points from a neighbouring cell than TrackMate at its own
  default.
- **Comparing:** CellTracksColab's default test treats every track as a sample. On these videos that
  turns p = 0.99 into p = 0.001. Cecelia compares per video and says when there are too few.
- **Record:** Cecelia's covers the whole chain. TrackMate's and CellProfiler's files are complete for
  their own step, and nothing records the hand-offs between tools.

Not shown: that Cecelia is easier or faster (nobody worked through the GUIs), anything about
segmentation, or cell types against a pathologist's call.

## 1. Time-lapse: Cecelia against TrackMate, then CellTracksColab

**Data.** Leukocyte Tracking Database ([doi:10.1038/sdata.2018.129](https://doi.org/10.1038/sdata.2018.129),
CC0): two-photon videos LTDB012, LTDB014 and LTDB017, two cell populations each, 15 s per frame, with
consensus tracks drawn by experts. LTDB007 was left out before any result: both its populations are in
one channel.

**Runs.** Cellpose (cpsam_v2, 10 µm) in Cecelia 0.2.15, commit `49310210d`, stock tracking settings.
TrackMate 8.1.6 (Fiji "latest"), label-image detector and LAP tracker without splits or merges, stock except the linking
distance: 20 µm (Cecelia's default speed × 15 s) and 15 (TrackMate's own default), plus 20 with a
4-frame gap. CellTracksColab 1.1.5 on TrackMate's CSV export.

**Scored against the experts** (a cell counts as found within 5 µm). *Links*: share of the experts'
frame-to-frame links reproduced. *Identity*: share of an expert track's points held by one tool track
(ID recall, Ristani 2016). *Foreign*: share of a track's points that belong to another cell.

| Video, population | Cells found | Links: Cecelia / TM 20 / TM 15 | Identity: Cecelia / TM 20 / TM 15 / TM 20 gap 4 | Foreign: Cecelia / TM 20 / TM 15 / TM 20 gap 4 |
|---|---|---|---|---|
| LTDB012 a (4 expert tracks) | 0.69 | 0.52 / 0.50 / 0.51 | **0.55** / 0.49 / 0.50 / 0.52 | 0 / 0 / 0 / 0 |
| LTDB012 b | 0.43 | 0.23 / 0.25 / 0.25 | **0.23** / 0.20 / 0.19 / 0.21 | 0.016 / 0.006 / 0.006 / 0.012 |
| LTDB014 a | 0.83 | 0.73 / 0.75 / 0.75 | 0.66 / 0.66 / 0.67 / **0.68** | 0.056 / 0.038 / 0.035 / 0.048 |
| LTDB014 b | 0.88 | 0.78 / 0.76 / 0.76 | **0.73** / 0.56 / 0.61 / 0.57 | 0.037 / 0.028 / 0.015 / 0.061 |
| LTDB017 a | 0.77 | 0.64 / 0.64 / 0.65 | **0.54** / 0.40 / 0.42 / 0.42 | 0.088 / 0.043 / 0.024 / 0.054 |
| LTDB017 b | 0.85 | 0.67 / 0.68 / 0.70 | **0.60** / 0.38 / 0.41 / 0.42 | 0.063 / 0.058 / 0.036 / 0.074 |

Links differ by 0.03 at most. Cecelia holds identity best in five of six and is level in the sixth.
TrackMate at 15 µm has fewer foreign points wherever there are any. Giving TrackMate Cecelia's gap
allowance closes little of the identity difference. Both tools were run stock; neither was tuned.

**The comparison** (population a against b, the video as the sample, n = 3):

| Tracks | Test | Mean speed, p |
|---|---|---|
| Experts, ≥ 5 points | per video, Welch | 0.53 |
| Cecelia | per video: its default (Mann-Whitney) / Welch | 0.70 / 0.90 |
| TrackMate → CellTracksColab | per repeat, its t-test (15 µm / 20 µm) | 0.99 / 0.94 |
| TrackMate → CellTracksColab | its default, a randomisation test on pooled tracks | **0.001 / 0.001** |

Three videos can't show that there is *no* difference. They do show how much the choice of sample
decides: pooling the experts' own tracks also gives p < 0.0001. Directionality gives the same picture
(per repeat 0.93 / 0.90, pooled 0.001). Cecelia adds its own note: with n = 3 a rank test can't go
below p = 0.1.

| Join | Cecelia | TrackMate → CellTracksColab |
|---|---|---|
| Files | None between steps | Label image out, then two CSVs per video, sorted into Condition/Repeat folders |
| Identity | Same cell and track IDs throughout | CSV keeps them. XML names a video by file name only, so equal names in two repeats merge their tracks (`xml_loader.py:447`; 12 made-up tracks became 3) |
| Units | From the image: µm, z-step, interval | Re-entered in TrackMate; CellTracksColab reports speed in µm/s |
| Statistical unit | Declared in the design, default test per image | Depends on the test: default pools tracks, t-test uses repeats |
| Record | Every step in one log. One segmentation (183 frames) and both trackings of a video, re-run from the log alone, came back identical: every voxel, every track | TrackMate's XML keeps version, calibration and settings. CellTracksColab saves no versions or calibration, and its randomisation test has no seed (p 0.361, then 0.349) |
| Effort | not scored | not scored |

**TrackMate version matters.** 7.14.0, shipped in stable Fiji, puts objects from a 3D label image in
the wrong place (a sum over the object's voxels divided by its bounding box), so only 3% of the experts'
points matched. 8.1.6 is right, and every number above uses it.

## 2. Fixed tissue: Cecelia against QuPath and CellProfiler

**Data.** A crop (3072 × 3072 px, 0.507 µm) of a HuBMAP small-intestine multiplex section
([HBM666.MCZF.973](https://doi.org/10.35079/HBM666.MCZF.973), CC BY 4.0), 28,479 cells, DAPI and seven
markers. The results published here are in whole or in part based upon data generated by the NIH
HuBMAP Program: https://hubmapconsortium.org. A plain numpy calculation is the referee.

| | Cecelia 0.2.14 | QuPath 0.7.1 | CellProfiler 4.2.9 |
|---|---|---|---|
| Cell area | same | same | same |
| Mean per marker | same (≤ 0.00002 grey levels) | same (≤ 0.00001) | same, reported ÷ 255 |
| Positive cells, one shared Otsu threshold per marker | 0 changed | 0 changed | 0 changed |

| Join | Cecelia | QuPath | CellProfiler |
|---|---|---|---|
| Files | None | Image and labels in, table out for clustering (it has none) | Image and labels in, table out for grouping |
| Identity | Label = cell ID | Label kept as the object's name | **Renumbered 1 to n** where the label image has gaps; the mapping is not written out |
| Units | µm | µm from the image | pixels |
| Statistical unit | One section, not tested | One section, not tested | One section, not tested |
| Record | Every step logged | Thresholds saved in the project. A *scripted* import, measurement and classification left no history step; the script is then the record, and by their docs GUI commands do log | Whole pipeline, version and a checksum of each input in every output |
| Effort | not scored | not scored | not scored |

Clustering was not compared: it would have been scanpy on identical numbers, which is what Cecelia runs.

## 3. What this turned up in Cecelia

| Finding | Kind | Where it went |
|---|---|---|
| The tracking Methods sentence gave a gap limit the tracks don't keep | Our record | #3260, fixed in PR #3407 |
| Tracking a whole segmentation, the default, got no Methods sentence at all | Our record | #3261, fixed in PR #3407 |
| btrack ignores the gap limit we hand it and always allows 5 missed frames | Behaviour, from btrack | #3393, open: a fix changes results |

No gap in measuring, grouping, tracking or comparing was found that the README's scope covers. Out of
scope, and theirs: whole-slide viewing and annotation (QuPath), screening plates (CellProfiler), manual
lineage editing (TrackMate, Mastodon).

**Not run:** Imaris (no licence here; its automatic tracks for these videos are not published as data)
and Mastodon (lineage tracking, not in either stack).
