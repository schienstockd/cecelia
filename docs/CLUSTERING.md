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

Motif discovery uses the seed only. "Row" below is a cell or a track.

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
