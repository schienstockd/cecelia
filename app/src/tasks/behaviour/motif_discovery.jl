# ── behaviour.motif_discovery — sub-track motif discovery (P1 POC) ───────────────
#
# Set-scope task (docs/todo/MOTIF_DISCOVERY_PLAN.md P1): pools the selected tracked
# populations' per-cell stream (speed, angle, HMM state) across every image in the set, hands
# the pooled frame to `motif_discovery_run.py` which runs STUMPY multivariate matrix profile
# within each track (Yeh et al. 2017 / Law 2019 JOSS), takes the top-K matrix-profile positions as motif
# instances, clusters them with DTW-precomputed k-NN + Leiden into motif classes, and writes three
# per-cell obs columns + one per-track obs column back to each image's labelProps.
#
# Per-cell obs (in `{value_name}.h5ad`):
#   • motif.class       — categorical string ("Motif 1", "Motif 2", …), span-broadcast over
#                         each instance's window; overlap = highest-confidence wins
#                         (MOTIF_DISCOVERY_PLAN Decision 9).
#   • motif.distance    — Float32 DTW distance from the instance's window to its class medoid
#                         (lower = more confident); span-broadcast.
#   • motif.instance_id — Int per-run instance UID so overlapping structure remains answerable
#                         off the sidecar.
#
# Per-track obs (in `{value_name}__tracks.h5ad`):
#   • motif.sequence    — categorical string, the class of every labelled cell of the track, ordered
#                         by t: one entry per frame, not per instance (#3402).
#
# Columns are unsuffixed — matches the HMM convention (`live.cell.hmm.state.movement` in every
# `{vn}.h5ad`). The h5ad file's own value_name already carries the pop namespace, so a per-vn
# column suffix would be redundant and would prevent B and T pops co-plotting on one axis. The
# per-run manifest keyed by suffix is still on the `{props}.motiffeatures.json` sidecar.
#
# Python leg computes pairwise subsequence DTW via `dtaidistance.dtw_ndim` on top-K windows
# and feeds the K×K matrix to Leiden as a precomputed distance metric (Decision 4). No `motifs`
# pop_type wiring here (Decision 1) — this task only banks obs columns.
#
# Task aggregator, split along the responsibility axis (docs/MAINTAINABILITY.md → *Split rule*).
# The `MotifDiscovery` singleton lives here so every sub-file's dispatch has the type:
#
#   motif_discovery/translate.jl — `MotifDiscoveryParams`, the HMM-state column pick, the
#                                  temporal-column lookup and the params handed to Python.
#   motif_discovery/outputs.jl   — the obs column names (`MOTIF_*_COL`, legacy suffixed names)
#                                  what a run writes (`task_written_columns`) and the
#                                  `{props}.motiffeatures.json` sidecar writer.
#   motif_discovery/run.jl       — `parse_motif_discovery_params` and `_run_task`.

using DataFrames: nrow, DataFrame, groupby, sort
import Dates

struct MotifDiscovery <: CciaTask end
register_builtin_task!("behaviour.motif_discovery", MotifDiscovery(); spec = joinpath(@__DIR__, "motif_discovery.json"))

include(joinpath(@__DIR__, "motif_discovery", "translate.jl"))
include(joinpath(@__DIR__, "motif_discovery", "outputs.jl"))
include(joinpath(@__DIR__, "motif_discovery", "run.jl"))
