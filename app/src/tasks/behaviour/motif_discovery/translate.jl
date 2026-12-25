# Features (MOTIF_DISCOVERY_PLAN §P1): speed, angle + ONE HMM state column — whatever
# `behaviour.hmm_states` wrote (`live.cell.hmm.state.<colName>`, colName default "default").
const _MOTIF_MOTION_COLS = String["live.cell.speed", "live.cell.angle"]

# The HMM state column: the one picked, else the only one in `available` (the seg's obs columns).
# `(col, nothing)` or `(nothing, error)`. Prefix + scan are `analysis_runs.jl`'s.
function _motif_hmm_col(picked::Vector{String}, available::Vector{String})
    length(picked) > 1 && return (nothing, "pick ONE HMM state column (got $(picked))")
    length(picked) == 1 && return (only(picked), nothing)
    found = sort([_HMM_STATE_PREFIX * s for s in _obs_suffixes(available, _HMM_STATE_PREFIX)])
    isempty(found) && return (nothing, "no HMM state column — run HMM states first")
    length(found) > 1 && return (nothing, "several HMM state columns $(found) — pick one under HMM state")
    (only(found), nothing)
end

# Typed shape of what `_run_task(::MotifDiscovery, …)` reads from `params`.
Base.@kwdef struct MotifDiscoveryParams
    pops::Vector{String}   = String[]
    hmmState::Vector{String} = String[]   # empty → the only `live.cell.hmm.state.*` column present
    windowSize::Int        = 8          # detections, from `windowMin` at the images' interval (`_motif_window`)
    topK::Int              = 100
    numClasses::Int        = 3
    resolutionLocked::Bool = false
end

# The one window every image shares, in detections, with its log line — or `(nothing, error)`. The images'
# windows are ranked and grouped together, so a window in minutes needs one frame interval (within 1%); one
# saved in frames ran over any mix and still does.
function _motif_window(task, params::AbstractDict, intervals::AbstractVector{<:Real})
    lo, hi = extrema(intervals)
    in_minutes = !haskey(params, string(_spec_param(task, "windowMin")["framesKey"]))
    in_minutes && hi > lo * 1.01 &&
        return (nothing, "images have different frame intervals ($(_interval_label(lo)) to $(_interval_label(hi))) — run each interval on its own")
    r = time_param_frames(task, "windowMin", params, lo)
    (r.frames, r.note)
end

_motif_pops(params)::Vector{String} = _str_list(params, "pops")

# ── Julia → Python: pass columns inline as arrays (POC size ~3k rows; JSON is cheap here).
# NaN → nothing so JSON is well-formed; Python re-hydrates as NaN.
function _motif_task_params(df, p::MotifDiscoveryParams, suffix, feature_cols, tcol, hmm_col)
    _nanless(v) = ismissing(v) ? nothing : (v isa AbstractFloat && isnan(v) ? nothing : v)
    Dict{String,Any}(
        "suffix"       => suffix,
        "windowSize"   => p.windowSize,
        "topK"         => p.topK,
        "numClasses"   => p.numClasses,
        "resolution"   => 0.5,
        "featureCols"  => feature_cols,
        "timeCol"      => tcol,
        "uIDs"         => String[string(x) for x in df.uID],
        "valueNames"   => String[string(x) for x in df.value_name],
        "labels"       => Int[Int(x) for x in df.label],
        "trackIds"     => [_nanless(x) for x in df.track_id],
        "ts"           => [_nanless(x) for x in df[!, tcol]],
        "speed"        => [_nanless(x) for x in df[!, "live.cell.speed"]],
        "angle"        => [_nanless(x) for x in df[!, "live.cell.angle"]],
        "hmmState"     => [_nanless(x) for x in df[!, hmm_col]],
        "randomState"  => _CLUSTER_SEED)
end

# First temporal column on the pop-referenced segmentation(s). Motif discovery needs a timecourse.
function _motif_temporal(imgs, pops, default_vn::AbstractString)
    for vn in collect(keys(_group_pops_by_value_name(pops, default_vn)))
        p = img_label_props_path(imgs[1], vn)
        isfile(p) || continue
        tc = temporal_columns(label_props(p))
        isempty(tc) || return (vn, first(tc))
    end
    (nothing, nothing)
end
