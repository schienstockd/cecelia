# The QC of the cell-table run families a rebuilt table can lose. A re-measure writes `vn`'s cell table
# from scratch, so every run whose columns it dropped — and the correction composite's restore did not
# bring back — loses its QC here, through the one pruner (`prune_stale_run_qc!`, qc/run_qc_prune.jl).
# The run deletes (analysis_runs.jl) call the per-family prunes for one family.

"""`clustRegions.lensQuery` QC on `vn` (bare `vn` only), once no lens score column is left on it."""
prune_stale_lens_qc!(img, vn::AbstractString; on_log = _ -> nothing) =
    prune_stale_bare_qc!(img, vn, ("clustRegions.lensQuery",), c -> startswith(c, LENS_SCORE_PREFIX); on_log)

# What the tracking steps bank under the bare `vn`, about the tracks on its cell table, and the
# assumed-scale warnings of the runs that made or measured them (composites under their own name).
const _TRACKING_QC_FUNS = ("tracking.bayesian_tracking", "tracking.track_measures", "tracking.correct",
    "tracking.update_tracks",
    ("calibration.tracking." * f for f in ("bayesian_tracking", "track_measures", "correct",
                                           "bayesian_track_measures", "correct_measures"))...)

"""
    prune_stale_cell_run_qc!(img, vn; on_log) -> nothing

Every run family's QC on `vn` whose columns its cell table no longer carries: cell clusters and
regions, HMM, aggregates, contacts, lens scores, motifs, tracks. A standalone re-measure calls it, and the
correction composite's restore once it knows which columns came back.
"""
function prune_stale_cell_run_qc!(img, vn::AbstractString; on_log = _ -> nothing)
    prune_stale_cluster_qc!(img, vn; on_log)
    prune_stale_hmm_qc!(img, vn; on_log)
    prune_stale_aggregate_qc!(img, vn; on_log)
    prune_stale_contact_qc!(img, vn; on_log)
    prune_stale_lens_qc!(img, vn; on_log)
    prune_stale_motif_qc!(img, vn; on_log)
    prune_stale_bare_qc!(img, vn, _TRACKING_QC_FUNS, ==("track_id"); on_log)
    nothing
end
