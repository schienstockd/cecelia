# Clustering steps — what each does beyond its Methods sentence

Cluster cells, tracks and regions. Each task's `methodsText` says what a paper's Methods needs; this file
holds the behaviour a methods audit found that a user debugging a result might need
(`docs/todo/METHODS_CODE_AUDIT_PLAN.md` → Decision 7). The audit entries under
`docs/validation/runs/*-methods-audit-*.md` point here. What a run writes: [`DATAMODEL.md`](DATAMODEL.md) →
*Clustering output*. Cluster populations: [`POPULATION.md`](POPULATION.md).

## Shared engine (`python/cecelia/utils/clustering_utils.py`)

| Helper | Cells | Tracks | Regions |
|---|---|---|---|
| `find_populations` (transform → rescale → neighbour graph → Leiden → UMAP) | yes | yes | only through the next row, without transform or rescale |
| Repeated rows (`_repeated_rows`, `_cluster_distinct`) | from 15 copies, weighted (`_copy_weights`) | same | from 2 copies, unweighted (`find_populations_on_distinct_rows`) |
| `umap_rows` | no | no | k-means runs |
| `behaviour_axes` | no | yes | no |
| `split_back_and_write`, `cluster_seg_stats` | yes | yes | yes |
| Julia: `unclustered_images`, `write_cluster_qc!`, `cluster_qc_findings`, `_CLUSTER_SEED`, `_write_clust_features!` | yes | yes | yes |
| Julia: `cluster_transform_cols` | yes | yes | no |

Motif discovery uses only the seed and the split note (*One large group*, below). "Row" below is a cell or a track.

- **Rows left out.** A row with NaN or infinity in any clustered measure gets no cluster and no UMAP
  position; the log gives the count. Percentiles come from the remaining rows. The run stops when no row
  remains, and when the log has no value for a measured number (−1 or less): "Only these" keeps the log off
  that measure.
- **Reversed log.** The maximum is taken per measure over all pooled rows, left-out ones included.
- **Log base.** With *Per channel*, the rescale cancels it: Ln, Log2 and Log10 give the same clusters. It
  matters when only some measures are logged and the axis is *Per cell* or *No normalisation*.
- **Percentile rescale.** Percentiles are per measure over all pooled images, so one very bright image
  sets the range for all. When a measure's two percentiles are equal (over 99.8% of rows hold one
  value, say), its minimum and maximum are used instead.
- **A constant measure** has no effect on the clusters with *Per channel* or *No normalisation*. With *Per cell* it adds to
  every row's sum, so it changes the other measures and the clusters.
- **Normalise to median** has no effect for a positive median, stops the run at a median of 0, and flips a
  measure with a negative one, so the percentile cap falls on its other end and the clusters change: #3347.
- **Per cell (total)** is meant for intensities or counts in one unit: the sum adds areas and angles
  too. A row that sums to 0 is left as it is. *Max fraction* leaves a measure out of the sum for every
  row once it exceeds the fraction in one, and still clusters on it. If that leaves no measure, nothing is
  divided.
- **Neighbour graph.** scanpy counts the row itself among the 15 (`N_NEIGHBORS`), so each has 14 others. With
  fewer than 15 rows the number drops to half the rows plus one. From 8,192 rows the search is approximate.
- **Repeated rows.** Once some set of values (after rescaling) occurs in 15 rows or more, the graph holds each distinct
  set once, for the whole run, and every row takes its set's cluster and UMAP position. So identical
  cells or tracks always share a cluster. The usual causes: contact flags, HMM states, cells that are 0 in every
  measure, or a single clustered measure (the rows above the top percentile are all 1). The log says "clustering
  the distinct rows". Two effects:
  - *Rare states can merge.* Sets of values held by fewer than 15 rows each can land in one cluster beside common
    ones, however different they are: with one-hot states in 3,000, 3,000, 14, 14 and 14 cells, the three rare states share a
    cluster at resolution 1; with 15 cells each they don't (#3387).
  - *Close values can stay apart.* Sets held by 15 rows or more each tend to form their own cluster at resolution 1. A
    lower resolution merges them.
- **One large group can split into several**, in cells, tracks and regions, and the forms say so. With three planted
  groups, one holding 90%, resolution 1 gave 6 to 8 regions, 15 to 17 clusters of cells on continuous measures and about 50 of tracks on state shares.
  k-means cut the large region too, even with the right number. A lower resolution often helps for regions (0.3 gave 3 back), but not always, and too low
  a one merges real groups. Motif classes split too, more often with more windows: one pattern in 90% of them split in 1 of 6 runs
  with 100 windows and 4 of 4 with 1000. The heatmap can't settle which clusters are one
  group: its colours and printed values are scaled across the run's clusters, so a dim rare group can look like the large one, and
  pieces of one group can look different (#2834).
- **Too few rows.** With one to three distinct rows each is its own cluster, without a UMAP position.
- **State and cluster codes** picked as a measure are read as numbers: state 3 is further from 1 than 2 is.
- **Leiden** runs in `leidenalg` (`RBConfigurationVertexPartition`, edge weights on) until it stops
  improving. The seed is 0 for the graph, Leiden and the UMAP; the run log's `env` holds it.
- **PAGA** changes only where the UMAP starts, never the clusters. It is left out when *Calculate UMAP* is off, with 15 or
  fewer distinct rows, and when no two clusters are linked (one cluster, say).
- **GPU.** If `rapids_singlecell` and a CUDA card are present the graph, Leiden and UMAP run there, and PAGA is
  ignored; a run with repeated rows (above) stays on the CPU. It isn't in the shipped environment; the run log's `env.device` says which ran.

## Cluster cells (`clustPops.cluster`)

The method is the task's `methodsText` (`cluster.json`). Below it:

- **Which cells.** The populations are read when the run starts. A population missing from an image is
  skipped there without a message; an image with none of them is skipped with a `[WARN]` and counts as
  skipped in the run log. A cell in several picked populations counts once. The same cell in two
  segmentations is two objects and counts twice.
- **Which measures.** Every picked measure is used, or the run stops: a channel is matched by name on each
  image, ignoring case, and an image or segmentation without it (or with the name twice) is named in the error.
- **No batch correction.** An image that is brighter throughout can form its own clusters. QC flags an image whose
  cells all land in one cluster while the run found several (`clustering.image_one_cluster`), not a partial
  shift.

Pinned by `python/cecelia/tests/test_clustering_methods_text.py`, `test_clustering_utils.py`,
`test_clustering_transform_measured.py`, `test_clustering_repeated_rows_mixing.py`, `test_cluster_pops_runner.py`, and in Julia by
`app/test/suite/gate_manual.jl` (channels by name) and `harness_phenotypes.jl` (planted cell types).

## Cluster tracks (`clustTracks.cluster`)

The method is the task's `methodsText` (`cluster.json`). Below it:

- **Which tracks.** A picked cell population brings every track with a cell in it, and the whole track:
  its measures, length and state shares cover all its cells, not only those in the population. A track in several
  picked populations counts once.
- **Minimum track length** counts a track's cells, so frames bridged by a gap don't count.
- **Per-cell measures.** Six values per track enter the clustering (mean, median, sum, SD, 5th and 95th
  percentiles), so one per-cell measure weighs as much as six whole-track ones, and the sum grows with track length.
  Cells without a value are skipped. A track of one cell has no SD, so it is left out.
- **States and codes.** Text, and whole-number columns with up to 20 different values that aren't shape or intensity
  measures, enter as one share per value. That is decided per image. The share is of all the track's cells, those without a
  state included: the first frames of a track have no HMM state, so a short track's shares sum to less. A state that
  never occurs on an image is a share of 0 there. For motifs, a track too short for the window, never looked at, is 0 too. Contact and aggregate flags count as numbers.
- **Population shares.** A picked population that is missing on an image stops the run.
- **Bouts.** A contact or HMM state picked under *Bouts* enters as number of bouts, mean and longest bout in minutes, per
  state ([`TRACKING.md`](TRACKING.md) → *Bouts*). A track never in it is 0 in all three; a track it was not measured on is left out.
- **Missing measures.** A measure that one image lacks leaves out all its tracks; the log gives the count. A picked
  measure that no image has stops the run, and the log names it.
- **Images without the segmentation.** An image whose tracks aren't in the picked populations is skipped with a
  `[WARN]`; one that lacks the picked segmentation altogether stops the run.
- **Diffusion axes and path.** Computed in every run, from the graph the clusters use (ten components, two are kept). With
  repeated rows that is the graph of distinct rows, without their weights. With 11 or fewer distinct tracks
  there are none. The axes are named after, and oriented by, the values before scaling (Spearman). The path runs from 0 to 1; tracks in
  a part of the graph that isn't linked to its start have none. In that case the first axis mostly
  separates the parts.

Pinned by `app/test/suite/harness_behaviour.jl` (planted movement types, minimum length), `tracking_hmm.jl` (what a track's values are),
`track_classes.jl` (population shares), `python/cecelia/tests/test_clustering_methods_text.py` and `test_clustering_utils.py`.

## Cluster regions (`clustRegions.cluster`)

The method is the task's `methodsText` (`cluster.json`). The graph it reads: [`SPATIAL.md`](SPATIAL.md) → *Neighbour graph*.

- **Which cells.** Every cell in the graph counts as a neighbour, but only cells of the picked populations get a region.
  A picked cell that isn't in the graph gets none, without a message; an image where that is all of them stops the
  run. A cell in several picked populations counts once, as the most deeply nested one (across kinds, such as a gate and a cluster, as the first picked). The same population in two
  segmentations is two populations.
- **The cell itself** isn't in its own neighbourhood on a cell graph. A window counts all its cells.
- **Count other cells** off: the shares are of the picked populations only, so a cell among mostly other
  cells looks like one among picked cells, and a cell with only other cells around it gets no region.
- **Cells without neighbours** in the counted populations have no neighbourhood, so they get no region. Their shares
  and local diversity are 0. The log says how many. Cells of small frames are among them (#3388). When no cell has a
  neighbour, the run stops.
- **Each distinct neighbourhood enters Leiden once**, so the rare mixes at the edge of a region weigh as much as its
  common ones, and a region that holds most cells can split (*Shared engine*). Keeping the cell counts in the graph split
  it more at resolution 1, in each of the five weightings tried. k-means counts every cell, track or window.
- **k-means** is the best of 10 starts, with seed 0.
- **Whole track.** Only the frames in which the track's cell is in a picked population count, and only those cells carry
  the track's region and shares. Neighbours are counted over these frames before the shares are taken, so a
  frame with more neighbours weighs more.
- **Windows.** A window's cell number is per frame, corrected for the part outside the image, and divided by the largest
  one of the run, so it weighs as much as one population's share. Windows without cells are left out. *Blended* assigns
  a cell by the nearest windows in shares and number, not in space, so it can take a region that no window around it has; QC records how often.
- **UMAP.** One point per cell, track or window, held by the first cell that has its region.
- **Limits.** Over 200 regions, nothing is written.

Pinned by `python/cecelia/tests/test_clustering_methods_text.py`, `test_spatial_utils.py`, `test_cluster_regions_runner.py`,
`test_window_blend.py`, `test_window_density_field_edge.py` and `test_window_density_movie_length.py`.
