# ── behaviour.hmm_states fit records: `{props}.hmmfit.json`, keyed by colName ───────────────────
#
# What one `behaviour.hmm_states` run was fitted on and how well it fit
# (docs/todo/HMM_FIT_QUALITY_PLAN.md). The task (hmm_states.jl) writes a record into every
# segmentation the run decoded, like clustering's clustfeatures. `logLik` is of the PREPROCESSED
# observations, so the preprocessing is recorded beside it: two runs compare only when pops,
# measures, filter and normalisation match. This file holds the sidecar's path, its reader, and the
# housekeeping that drops records whose state column is gone.

hmm_fit_path(props_path::AbstractString) = props_sidecar_path(props_path, "hmmfit")

"""
    prune_stale_hmmfit!(props_path; on_log) -> Vector{String}

Drop the fit records (`{props}.hmmfit.json`) whose `live.cell.hmm.state.<colName>` column is no
longer on `props_path`, returning the dropped keys. Every path that drops HMM state columns calls it:
re-measure, re-track, track correction, track-set delete (all but the first drop every `live.cell.*`
via `is_stale_track_measure`). A record left behind would be read as the fit of any later column of that name some other
route brings back — `_hmm_profile_fit` and `_hmm_fit_summary` don't check the column.
"""
function prune_stale_hmmfit!(props_path::AbstractString; on_log = _ -> nothing)::Vector{String}
    sidecar = hmm_fit_path(props_path)
    raw = read_props_sidecar(sidecar)
    (isempty(raw) || !isfile(props_path)) && return String[]
    cols  = Set(col_names(label_props(props_path); data_type = :obs))
    stale = sort!([k for k in keys(raw) if !((_HMM_STATE_PREFIX * k) in cols)])
    isempty(stale) && return stale
    on_log("[INFO] $(basename(props_path)) no longer carries HMM run(s) $(join(stale, ", ")) — " *
           "dropping their fit records")
    drop_props_sidecar_keys!(sidecar, raw, stale)
    stale
end

const _HMM_QC_FUNS = ("behaviour.hmm_states", "behaviour.hmm_transitions")

"""
    prune_stale_hmm_qc!(img, vn; on_log) -> nothing

Remove the HMM QC (`behaviour.hmm_states` / `behaviour.hmm_transitions`) on segmentation `vn` that no
longer has a run: each per-run `{vn}.{colName}` record whose state and transition columns are both gone
from `vn`'s table, and the legacy bare-`vn` record (banked before QC was keyed per run, by whichever run
finished last) once no HMM column remains. The QC counterpart of `prune_stale_hmmfit!`: every path that
drops HMM columns for good calls both — an HMM run delete, a track-set delete, a re-track write-back, a
track correction, the correction composite's restore. A record whose stem is another segmentation's
name, or one of its runs (`B.x` / `B.x.r1` beside `B`), belongs to that segmentation, not to `vn`.
"""
function prune_stale_hmm_qc!(img, vn::AbstractString; on_log = _ -> nothing)
    # read here, not through analysis_runs.jl's `_run_obs_cols`/`_run_segs`: that file is a layer above
    p    = img_label_props_path(img, vn)
    cols = isfile(p) ? Set(col_names(label_props(p); data_type = :obs)) : Set{String}()
    # segmentations whose names extend `vn.` — their records share the `vn.` prefix
    segs   = String.(img_value_names(img))
    longer = filter(s -> startswith(s, "$vn."), segs)
    theirs(stem) = any(s -> stem == s || startswith(stem, "$s."), longer)
    # …and `vn` itself may extend a shorter one (`B.x` beside `B`): `B.x.json` / `B.x.r1.json` can be
    # B's runs `x` / `x.r1`. The name can't tell, so a record a shorter segmentation's live run could own stays.
    shorter = filter(s -> startswith(vn, "$s."), segs)
    function owned_by_shorter(stem)
        for s in shorter
            q  = img_label_props_path(img, s)
            isfile(q) || continue
            sc = col_names(label_props(q); data_type = :obs)
            k  = stem[ncodeunits(s)+2:end]
            ((_HMM_STATE_PREFIX * k) in sc || (_HMM_TRANS_PREFIX * k) in sc) && return true
        end
        false
    end
    live(k) = (_HMM_STATE_PREFIX * k) in cols || (_HMM_TRANS_PREFIX * k) in cols
    for fun in _HMM_QC_FUNS
        dir = qc_fun_dir(img, fun)
        isdir(dir) || continue
        for f in readdir(dir)
            (endswith(f, ".json") && startswith(f, "$vn.")) || continue
            stem = f[1:end-5]
            (stem == vn || theirs(stem)) && continue   # `B.json` itself is the legacy record, below
            (live(stem[ncodeunits(vn)+2:end]) || owned_by_shorter(stem)) || _rm_if(joinpath(dir, f); on_log)
        end
    end
    any(c -> startswith(c, _HMM_STATE_PREFIX) || startswith(c, _HMM_TRANS_PREFIX), cols) && return nothing
    owned_by_shorter(vn) && return nothing
    for fun in _HMM_QC_FUNS
        _rm_if(qc_path(img, fun, vn); on_log)
    end
    nothing
end

"""
    hmm_fit_entry(props_path, col_name) -> Union{Nothing,Dict{String,Any}}

THE reader for one HMM run's fit record (`col_name` = the run's `colName`, i.e. the suffix of
`live.cell.hmm.state.<colName>`). `nothing` for runs fitted before the record existed.
"""
function hmm_fit_entry(props_path::AbstractString, col_name::AbstractString)
    e = get(read_props_sidecar(hmm_fit_path(props_path)), String(col_name), nothing)
    e isa AbstractDict ? Dict{String,Any}(String(k) => v for (k, v) in e) : nothing
end
