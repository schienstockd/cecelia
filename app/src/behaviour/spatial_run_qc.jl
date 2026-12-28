# The QC of the aggregate and contact runs of a segmentation whose columns are gone, through the one pruner
# (`prune_stale_run_qc!`, qc/run_qc_prune.jl). Here, below the tasks: a change of the tracks ends such runs too
# (`prune_stale_track_runs!`), as a run delete (analysis_runs.jl) and a re-measure (tasks/segment/stale_run_qc.jl) do.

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
