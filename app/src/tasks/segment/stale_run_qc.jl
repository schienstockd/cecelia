# The QC of the cell-table run families a rebuilt table can lose. A re-measure writes `vn`'s cell table
# from scratch, so every run whose columns it dropped — and the correction composite's restore did not
# bring back — loses its QC here, through the one pruner (`prune_stale_run_qc!`, qc/run_qc_prune.jl).
# The run deletes (analysis_runs.jl) call the per-family prunes for one family.

_aggregate_run_of(c) = (m = match(_AGGREGATE_RE, c); m === nothing ? nothing : something(m.captures[2], ""))
const _AGGREGATE_QC_FAMILY = (; table_path = img_label_props_path,
                                live = (cols, k) -> any(c -> _aggregate_run_of(c) == k, cols),
                                any_live = cols -> any(c -> _aggregate_run_of(c) == "", cols))

"""
    prune_stale_aggregate_qc!(img, vn; on_log) -> nothing

Aggregate QC on `vn` whose run is gone: a named run's `aggregate_qc_key(vn, name)` record once its
`{pt}.cell.is.aggregate#{name}` column is, and the bare-`vn` record (banked by unnamed runs, before
runs had names) with the last unnamed run.
"""
prune_stale_aggregate_qc!(img, vn::AbstractString; on_log = _ -> nothing) =
    prune_stale_run_qc!(img, vn, _AGGREGATE_QC_FUNS, _AGGREGATE_QC_FAMILY; on_log)

"""Both contact routes' QC on `vn` (bare `vn` only), once no contact column is left on it."""
prune_stale_contact_qc!(img, vn::AbstractString; on_log = _ -> nothing) =
    prune_stale_bare_qc!(img, vn, _CONTACT_QC_FUNS, c -> match(_CONTACT_RE, c) !== nothing; on_log)

"""`clustRegions.lensQuery` QC on `vn` (bare `vn` only), once no lens score column is left on it."""
prune_stale_lens_qc!(img, vn::AbstractString; on_log = _ -> nothing) =
    prune_stale_bare_qc!(img, vn, ("clustRegions.lensQuery",), c -> startswith(c, LENS_SCORE_PREFIX); on_log)

# What the tracking steps bank under the bare `vn`, about the tracks on its cell table, and the
# assumed-scale warnings of the runs that made or measured them (composites under their own name).
const _TRACKING_QC_FUNS = ("tracking.bayesian_tracking", "tracking.track_measures", "tracking.correct",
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
    prune_stale_bare_qc!(img, vn, ("behaviour.motif_discovery",), ==(MOTIF_CLASS_COL); on_log)
    prune_stale_bare_qc!(img, vn, _TRACKING_QC_FUNS, ==("track_id"); on_log)
    nothing
end
